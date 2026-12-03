# =============================================================================
# FLAME core: from microRNAs to their target genes
# =============================================================================
# Start from microRNAs (e.g. differentially expressed miRNAs) and get the genes
# they regulate, from one of two sources:
#   mirevidence  experimentally supported targets (TarBase v9 + miRTarBase, via
#                the miREvidence API: core-mirevidence.R), the default when the
#                server has its token;
#   mirdb        predicted targets (miRDB v6, MirTarget scores > 80, MSigDB C3
#                via msigdbr); for mouse and other species msigdbr maps the human
#                predictions by orthology.
# The target genes (all of them, or only those targeted by several of the
# miRNAs) become a gene list for enrichment.
# =============================================================================

MIRNA_MAX <- max(1L, as.integer(Sys.getenv("FLAME_MAX_MIRNAS", "2000")))   # microRNAs per search
.mirna_cache <- new.env()

#' Normalise a miRNA name: "hsa-miR-21-5p" / "MIR21" / "let-7a" -> "mir-21-5p" / "mir-21" / "let-7a"
mirna_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^[a-z]{3,4}-(?=(mir|let))", "", x, perl = TRUE)        # species prefix (hsa-, mmu-, rno-…)
  x <- sub("^mir-?", "mir-", x)
  x <- sub("^let-?", "let-", x)
  x <- sub("-?(5p|3p)$", "-\\1", x)
  x
}

#' miRNA -> target genes index for an organism (cached)
mirna_index <- function(taxid = 9606L) {
  species <- MSIGDB_SPECIES[[as.character(taxid)]]
  if (is.null(species)) stop("microRNA targets are available for the organisms MSigDB covers (human, mouse, rat, zebrafish, fly, worm, yeast and others).")
  if (!is.null(.mirna_cache[[species]])) return(.mirna_cache[[species]])
  raw <- as.data.frame(suppressMessages(msigdbr::msigdbr(species = species, collection = "C3", subcollection = "MIR:MIRDB")))
  if (!nrow(raw)) stop("No microRNA target sets are available for this organism.")
  sets <- split(as.character(raw$gene_symbol), raw$gs_name)
  desc <- tapply(as.character(raw$gs_description), raw$gs_name, `[`, 1)
  members <- lapply(names(sets), function(s) {
    toks <- regmatches(desc[[s]], gregexpr("[a-z]{3}-(miR|let)-[0-9A-Za-z-]+", desc[[s]]))[[1]]
    toks <- sub("-$", "", toks)
    if (!length(toks)) toks <- tolower(gsub("_", "-", s))
    unique(mirna_key(toks))
  })
  long <- data.frame(key = unlist(members), set = rep(names(sets), lengths(members)), stringsAsFactors = FALSE)
  idx <- list(species = species, sets = lapply(sets, unique), long = long, orthology = species != "Homo sapiens")
  .mirna_cache[[species]] <- idx
  idx
}

#' The target sources this server offers, the default first. It never waits on the network: miREvidence
#' is offered when the server has its token and was not found down in the last minutes (mirevidence_status).
mirna_sources <- function() {
  st <- if (mirevidence_available()) mirevidence_status() else list(ok = FALSE, reason = "notoken")
  up <- mirevidence_available() && (is.null(st) || isTRUE(st$ok))
  ev <- list(id = "mirevidence", label = "Experimentally supported (miREvidence: TarBase v9 + miRTarBase)", available = up,
             evidence = as.list(MIREVIDENCE_EVIDENCE), note = if (!up) MIREVIDENCE_DOWN_TEXT[[st$reason]] else NULL)
  db <- list(id = "mirdb", label = "Predicted (miRDB v6, MirTarget score > 80)", available = TRUE)
  list(sources = if (ev$available) list(ev, db) else list(db, ev), default = if (ev$available) "mirevidence" else "mirdb", maxMirnas = MIRNA_MAX)
}

#' Target genes of a set of miRNAs.
#' Input names without an arm (miR-21) match both -5p and -3p.
#' source: "mirevidence" (experimentally supported) or "mirdb" (predicted); NULL = the server's default.
#' evidence (miREvidence): "all", "strong" or "direct" (see MIREVIDENCE_EVIDENCE).
mirna_targets <- function(text, taxid = 9606L, minMirnas = 1L, source = NULL, evidence = "strong") {
  ids <- unique(trimws(unlist(strsplit(paste(as.character(text), collapse = "\n"), "[\r\n,;\t ]+"))))
  ids <- ids[nzchar(ids)]
  if (!length(ids)) stop("Paste microRNA names, e.g. hsa-miR-21-5p, one per line.")
  if (length(ids) > MIRNA_MAX) stop(sprintf("At most %s microRNAs at a time.", format(MIRNA_MAX, big.mark = ",")))
  source <- as.character(source %||% mirna_sources()$default)[1]
  if (identical(source, "mirevidence")) {
    # miREvidence down, token refused or organism not covered: the miRDB predictions, with a note, so Flame never stalls.
    return(tryCatch(mirevidence_targets(ids, taxid, minMirnas, as.character(evidence %||% "strong")[1]),
      mirevidence_down = function(e) {
        r <- .mirdb_targets(ids, taxid, minMirnas)
        r$fallback <- paste(conditionMessage(e), "Showing the predicted targets from miRDB instead.")
        r
      }))
  }
  .mirdb_targets(ids, taxid, minMirnas)
}

# Predicted targets (miRDB via MSigDB).
.mirdb_targets <- function(ids, taxid, minMirnas) {
  idx <- mirna_index(taxid)
  per <- lapply(ids, function(id) {
    k <- mirna_key(id)
    keys <- if (any(idx$long$key == k) || grepl("-(5p|3p)$", k)) k else paste0(k, c("-5p", "-3p"))
    rows <- idx$long[idx$long$key %in% keys, , drop = FALSE]   # the mature miRNAs matched and their miRDB sets
    hit <- unique(rows$set)
    genes <- unique(unlist(idx$sets[hit]))
    list(input = id, matched = as.list(hit), targets = length(genes), genes = genes, rows = rows)
  })
  ok <- vapply(per, function(p) p$targets > 0, logical(1))
  if (!any(ok)) stop("None of the microRNAs were found in miRDB. Use miRBase names such as hsa-miR-21-5p or hsa-let-7a-5p.")
  # Gene -> the inputs that hit it (to pick one input's targets) and the distinct mature miRNAs (what is counted,
  # so two spellings of one microRNA count once, while two microRNAs that share a miRDB set count twice).
  pairs <- do.call(rbind, lapply(per[ok], function(p) {
    s <- p$rows$set
    data.frame(gene = unlist(idx$sets[s], use.names = FALSE), mature = rep(sub("^mir-", "miR-", p$rows$key), lengths(idx$sets[s])),
               mirna = p$input, stringsAsFactors = FALSE)
  }))
  byGene <- lapply(split(pairs$mirna, pairs$gene), unique)
  sets <- lapply(split(pairs$mature, pairs$gene), unique)
  n <- lengths(sets)[names(byGene)]
  o <- order(-n, names(byGene))
  genes <- lapply(o, function(i) { g <- names(byGene)[i]; list(gene = g, mirnas = as.list(byGene[[g]]), matched = as.list(sets[[g]]), count = n[[i]]) })
  minMirnas <- max(1L, as.integer(minMirnas))
  list(
    organismTaxId = as.integer(taxid), orthology = idx$orthology, sourceId = "mirdb",
    mirnas = lapply(per, function(p) list(input = p$input, matched = p$matched, targets = p$targets)),
    unmatched = as.list(vapply(per[!ok], `[[`, "", "input")),
    genes = genes, totalTargets = length(byGene),
    selected = as.list(names(byGene)[n >= minMirnas]), minMirnas = minMirnas,
    source = "miRDB v6.0 predictions (MirTarget score > 80) from MSigDB C3 MIR:MIRDB"
  )
}
