# =============================================================================
# FLAME core: transcription factors of a fly gene list through RcisTarget
# =============================================================================
# RcisTarget (Aibar et al. 2017, Nat Methods 14:1083) looks for DNA motifs that
# are over-represented around the genes of a list: every motif ranks all genes of
# the genome by how strongly it is found near them, and a motif is enriched when
# the list's genes sit high in its ranking (area under the recovery curve, AUC,
# turned into a normalised enrichment score, NES). The motifs are linked to the
# transcription factors that bind them, either directly or through orthology
# (high confidence) or through similar motifs (low confidence).
# It works on the organism's own genes, so a Drosophila list needs no mapping to
# human orthologs (ChEA3 is human only).
#
# Databases: cisTarget v10 (Aerts lab, https://resources.aertslab.org/cistarget/),
# downloaded on first use and kept in FLAME_CACHE_DIR/cistarget.
# =============================================================================

CISTARGET_BASE <- "https://resources.aertslab.org/cistarget/"
CISTARGET_DBS <- list(
  "7227" = list(
    species = "Drosophila melanogaster", genome = "dm6",
    rankings = "databases/drosophila_melanogaster/dm6/flybase_r6.02/mc_v10_clust/gene_based/dm6_v10_clust.genes_vs_motifs.rankings.feather",
    annotations = "motif2tf/motifs-v10nr_clust-nr.flybase-m0.001-o0.0.tbl",
    orgdb = "org.Dm.eg.db")
)
CISTARGET_CITE <- paste("Aibar S et al. SCENIC: single-cell regulatory network inference and clustering. Nat Methods 2017;14:1083-1086.",
                        "Databases: cisTarget v10 (Aerts lab).")
CISTARGET_MAX_GENES <- 3000L
CISTARGET_NES <- 3            # motifs with NES >= 3 are enriched (the RcisTarget default)
CISTARGET_TOP_MOTIFS <- 200L  # motifs kept in the result's motif table (the note says how many there are)
CISTARGET_TOP_LOW <- 100L     # low-confidence factors kept; every high-confidence factor is

#' Organisms RcisTarget covers in Flame (NCBI taxonomy IDs).
cistarget_organisms <- function() as.integer(names(CISTARGET_DBS))

# One database file, downloaded once into the cache (written to a temporary name first, so an
# interrupted download is never mistaken for a finished one).
.cistarget_file <- function(rel) {
  dest <- file.path(flame_cache_dir("cistarget"), basename(rel))
  if (file.exists(dest) && file.size(dest) > 0) return(dest)
  # A name of its own: two workers may download the same file at the same time.
  tmp <- tempfile(paste0(basename(rel), "-"), tmpdir = dirname(dest), fileext = ".part")
  on.exit(unlink(tmp), add = TRUE)
  r <- tryCatch(httr::GET(paste0(CISTARGET_BASE, rel), httr::write_disk(tmp, overwrite = TRUE), httr::timeout(900)),
                error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200 || !file.exists(tmp) || file.size(tmp) == 0)
    stop("The cisTarget database could not be downloaded from resources.aertslab.org. Please try again later.", call. = FALSE)
  # Shorter than the server announced: the connection broke off.
  h <- httr::headers(r)
  size <- if (is.null(h[["content-encoding"]])) suppressWarnings(as.numeric(h[["content-length"]] %||% NA)) else NA
  if (!is.na(size) && size != file.size(tmp)) stop("The download of the cisTarget database was cut off. Please try again.", call. = FALSE)
  # The rename replaces the file in one step, so a worker reading it never sees half of it.
  if (!suppressWarnings(file.rename(tmp, dest)) && !file.exists(dest))
    stop("The cisTarget database could not be saved on this server.", call. = FALSE)
  dest
}

# Rankings and motif annotations of one organism, read once per worker.
.cistarget_cache <- new.env()
.cistarget_db <- function(taxid) {
  key <- as.character(taxid)
  db <- CISTARGET_DBS[[key]]
  if (is.null(db)) stop("RcisTarget in Flame covers Drosophila melanogaster. For human lists use ChEA3.", call. = FALSE)
  if (is.null(.cistarget_cache[[key]])) {
    for (p in c("RcisTarget", "arrow")) if (!requireNamespace(p, quietly = TRUE)) stop("RcisTarget is not installed on this server (R package ", p, ").", call. = FALSE)
    flame_progress(0.05, "Loading the cisTarget motif database (downloaded once, about 45 MB)")
    # (arrow warns that read_feather, which RcisTarget uses, is deprecated; harmless)
    rk <- suppressWarnings(suppressMessages(RcisTarget::importRankings(.cistarget_file(db$rankings))))
    flame_progress(0.15, "Loading the motif annotations")
    an <- RcisTarget::importAnnotations(.cistarget_file(db$annotations))
    .cistarget_cache[[key]] <- list(rankings = rk, annotations = an, genes = colnames(RcisTarget::getRanking(rk))[-1])
  }
  .cistarget_cache[[key]]
}

# The list's entries as gene names of the database. A name in the database is taken as it is; any other
# entry (FlyBase ID FBgn…, CG number, a newer or older symbol, Entrez ID) goes through the organism's
# OrgDb to its gene and from there to whichever of the gene's symbols and synonyms the database uses
# (the dm6 database is FlyBase r6.02, and many genes were renamed since).
# Returns the database names (unique, in list order), the entries matched to each, and those not found.
.cistarget_genes <- function(ids, dbGenes, orgdb) {
  ids <- unique(trimws(as.character(unlist(ids))))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  out <- setNames(rep(NA_character_, length(ids)), ids)
  out[ids %in% dbGenes] <- ids[ids %in% dbGenes]
  # The same name in another case (e.g. "BCD" for bcd); only when exactly one name of the database fits.
  low <- tolower(dbGenes); dupl <- low[duplicated(low)]
  need <- is.na(out) & !tolower(ids) %in% dupl
  hit <- match(tolower(ids[need]), low)
  out[need] <- dbGenes[hit]
  need <- names(out)[is.na(out)]
  if (length(need) && requireNamespace(orgdb, quietly = TRUE)) {
    od <- getExportedValue(orgdb, orgdb)
    kts <- intersect(c("FLYBASE", "FLYBASECG", "SYMBOL", "ENTREZID", "ALIAS"), AnnotationDbi::keytypes(od))
    eg <- setNames(rep(NA_character_, length(need)), need)
    for (kt in kts) {
      left <- names(eg)[is.na(eg)]
      if (!length(left)) break
      m <- tryCatch(suppressMessages(AnnotationDbi::select(od, keys = left, keytype = kt, columns = "ENTREZID")), error = function(e) NULL)
      if (is.null(m) || !nrow(m)) next
      m <- m[!is.na(m$ENTREZID), , drop = FALSE]
      # An alias shared by several genes says nothing about which one is meant.
      one <- names(which(table(m[[kt]]) == 1))
      m <- m[m[[kt]] %in% one, , drop = FALSE]
      eg[m[[kt]]] <- m$ENTREZID
    }
    eg <- eg[!is.na(eg)]
    if (length(eg)) {
      nm <- tryCatch(suppressMessages(AnnotationDbi::select(od, keys = unique(unname(eg)), keytype = "ENTREZID", columns = c("SYMBOL", "ALIAS"))),
                     error = function(e) NULL)
      if (!is.null(nm) && nrow(nm)) {
        cand <- lapply(split(nm, nm$ENTREZID), function(d) {
          s <- unique(c(d$SYMBOL, d$ALIAS))           # current symbol first, then synonyms
          s[!is.na(s) & s %in% dbGenes]
        })
        for (i in names(eg)) {
          c1 <- cand[[eg[[i]]]]
          if (length(c1)) out[[i]] <- c1[[1]]
        }
      }
    }
  }
  found <- out[!is.na(out)]
  list(genes = unique(unname(found)), from = found, missing = names(out)[is.na(out)], total = length(ids))
}

# "Antp; Ubx (directAnnotation). l(2)k10201 (inferredBy_Orthology). " -> c("Antp", "Ubx", "l(2)k10201")
.cistarget_tfs <- function(x) {
  x <- as.character(x %||% "")
  if (is.na(x) || !nzchar(trimws(x))) return(character(0))
  # Only the annotation tags go: gene names have brackets of their own, e.g. l(2)k10201, E(spl)m3-HLH.
  tf <- trimws(strsplit(gsub("\\s*\\((directAnnotation|inferredBy_[A-Za-z_]+)\\)\\.?\\s*", ";", x), ";")[[1]])
  unique(tf[nzchar(tf)])
}

#' Transcription factors of a gene list through RcisTarget motif enrichment (fly: dm6).
#' Returns the regulator shape the web app shows (as ChEA3), with method = "rcistarget".
#' Genes are given as the user entered them. Every high-confidence factor is returned, and the first
#' `topLow` of the others; `factorsFound` and `motifsFound` count all of them.
cistarget_tfs <- function(genes, taxid = 7227L, topLow = CISTARGET_TOP_LOW) {
  db <- .cistarget_db(taxid)
  g <- .cistarget_genes(genes, db$genes, CISTARGET_DBS[[as.character(taxid)]]$orgdb)
  if (length(g$genes) < 5)
    stop(sprintf("Only %d of the %d genes of the list were found in the cisTarget database; at least 5 are needed. Use FlyBase IDs (FBgn…) or gene symbols.",
                 length(g$genes), g$total), call. = FALSE)
  # Database name -> the user's own entry (the first, if two entries are the same gene).
  entryOf <- setNames(names(g$from), g$from)
  entryOf <- entryOf[!duplicated(names(entryOf))]
  over <- character(0)
  if (length(g$genes) > CISTARGET_MAX_GENES) { over <- g$genes[-seq_len(CISTARGET_MAX_GENES)]; g$genes <- g$genes[seq_len(CISTARGET_MAX_GENES)] }
  flame_progress(0.3, sprintf("Testing the motifs near %s genes", format(length(g$genes), big.mark = ",")))
  # cisTarget()'s three steps, run one by one: its last step fails (with an unclear message) when no motif is enriched.
  sets <- list(flame = g$genes)
  mt <- suppressWarnings(suppressMessages({
    auc <- RcisTarget::calcAUC(sets, db$rankings, aucMaxRank = ceiling(0.03 * RcisTarget::getNumColsInDB(db$rankings)), nCores = 1, verbose = FALSE)
    RcisTarget::addMotifAnnotation(auc, nesThreshold = CISTARGET_NES, motifAnnot = db$annotations)
  }))
  if (is.null(mt) || !nrow(mt)) stop("No motif is enriched (NES \u2265 3) near the genes of this list, so no transcription factor can be proposed. Lists of 20 to 500 co-regulated genes work best.", call. = FALSE)
  flame_progress(0.7, "Finding the genes of the list behind each motif")
  mt <- suppressWarnings(suppressMessages(RcisTarget::addSignificantGenes(mt, rankings = db$rankings, geneSets = sets, method = "aprox", nCores = 1,
                                                                        maxRank = min(5000L, RcisTarget::getNumColsInDB(db$rankings) - 60L))))
  flame_progress(0.85, "Ranking transcription factors")
  mt <- as.data.frame(mt, stringsAsFactors = FALSE)
  mt <- mt[order(-mt$NES), , drop = FALSE]
  mt$motifRank <- seq_len(nrow(mt))
  mt$high <- lapply(mt$TF_highConf, .cistarget_tfs)
  mt$low <- lapply(mt$TF_lowConf, .cistarget_tfs)
  mt$genesList <- lapply(as.character(mt$enrichedGenes), function(s) { v <- strsplit(s %||% "", ";")[[1]]; unname(entryOf[v[nzchar(v)]]) })

  # One row per factor: its best motif's NES, every enriched motif it is linked to, and the genes of the list
  # those motifs point to. High confidence when at least one of its motifs is annotated directly or by orthology.
  tfs <- unique(c(unlist(mt$high), unlist(mt$low)))
  rows <- lapply(tfs, function(tf) {
    inHigh <- vapply(mt$high, function(v) tf %in% v, TRUE)
    inLow <- vapply(mt$low, function(v) tf %in% v, TRUE)
    sel <- which(inHigh | inLow)
    list(name = tf, score = round(max(mt$NES[sel]), 2), confidence = if (any(inHigh)) "high" else "low",
         libraries = lapply(sel, function(i) list(library = as.character(mt$motif[i]), rank = mt$motifRank[i])),
         overlap = as.list(unique(unlist(mt$genesList[sel]))))
  })
  if (!length(rows)) stop(sprintf("%d motifs are enriched near the genes of this list, but none is linked to a known transcription factor.", nrow(mt)), call. = FALSE)
  # Stronger motif first; among equals, high confidence, then more genes of the list.
  ord <- order(-vapply(rows, `[[`, 0, "score"), vapply(rows, function(r) r$confidence != "high", TRUE), -lengths(lapply(rows, `[[`, "overlap")))
  rows <- rows[ord]
  for (i in seq_along(rows)) rows[[i]]$rank <- i
  # Cut each confidence group on its own: the page shows the high-confidence factors first, and none of them may be missing.
  low <- vapply(rows, function(r) r$confidence != "high", TRUE)
  found <- list(high = sum(!low), low = sum(low))
  rows <- rows[!low | cumsum(low) <= topLow]

  motifs <- lapply(seq_len(min(nrow(mt), CISTARGET_TOP_MOTIFS)), function(i) list(
    rank = mt$motifRank[i], motif = as.character(mt$motif[i]), nes = round(mt$NES[i], 2), auc = signif(mt$AUC[i], 3),
    tfHigh = as.list(mt$high[[i]]), tfLow = as.list(mt$low[[i]]), genes = as.list(mt$genesList[[i]])))

  n <- function(x) format(x, big.mark = ",")
  sp <- CISTARGET_DBS[[as.character(taxid)]]
  renamed <- sum(names(g$from) != g$from)
  note <- c(sprintf("RcisTarget found %s motifs enriched (NES ≥ %s) near the genes of your list in the cisTarget %s database (%s genes) and ranks the transcription factors linked to them by their best motif's NES (higher = stronger).",
                    n(nrow(mt)), CISTARGET_NES, sp$genome, n(length(db$genes))),
            if (renamed) sprintf("%s entries were matched to the database through their FlyBase gene (another symbol, synonym or ID).", n(renamed)),
            if (length(g$missing)) sprintf("%s %s not found in the database and left out.", n(length(g$missing)), if (length(g$missing) == 1) "entry was" else "entries were"),
            if (found$low > topLow) sprintf("Of the %s factors linked only through a similar motif, the first %s are kept.", n(found$low), n(topLow)),
            if (nrow(mt) > CISTARGET_TOP_MOTIFS) sprintf("The Motifs sheet of the Excel file holds the %s strongest of the %s motifs.", n(CISTARGET_TOP_MOTIFS), n(nrow(mt))),
            if (length(over)) sprintf("RcisTarget in Flame takes at most %s genes: %s were left out.", n(CISTARGET_MAX_GENES), n(length(over))))
  list(kind = "tf", tool = "RcisTarget", method = "rcistarget", citation = CISTARGET_CITE, taxid = as.integer(taxid),
       species = sp$species, queried = length(g$genes), total = g$total, dropped = as.list(c(g$missing, unname(entryOf[over]))),
       libraries = list(), scoreLabel = "NES", overlapLabel = "genes of your list",
       regulators = rows, factorsFound = found, motifs = motifs, motifsFound = nrow(mt), note = paste(note, collapse = " "))
}
