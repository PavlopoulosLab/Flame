# =============================================================================
# FLAME core: upstream regulators of a gene list
# =============================================================================
# Transcription factors: ChEA3 (Keenan et al. 2019, Nucleic Acids Res 47:W212)
# integrates TF-target evidence from ChIP-seq (ENCODE, ReMap, literature),
# co-expression (ARCHS4, GTEx) and Enrichr co-occurrence; TFs are ranked by
# their mean rank across these libraries.
# Kinases: KEA3 (Kuleshov et al. 2021, Nucleic Acids Res 49:W304) ranks kinases
# whose substrates or interactors are over-represented in the list.
# Both are human gene-symbol resources (https://maayanlab.cloud).
# =============================================================================

REGULATOR_APIS <- list(
  tf = list(url = "https://maayanlab.cloud/chea3/api/enrich/", name = "ChEA3",
            cite = "Keenan AB et al. ChEA3: transcription factor enrichment analysis by orthogonal omics integration. Nucleic Acids Res 2019;47:W212-W224."),
  kinase = list(url = "https://maayanlab.cloud/kea3/api/enrich/", name = "KEA3",
                cite = "Kuleshov MV et al. KEA3: improved kinase enrichment analysis via data integration. Nucleic Acids Res 2021;49:W304-W316.")
)

REGULATOR_MAX_GENES <- 3000L

# A gene list cleaned for the regulator services (ChEA3, KEA3, X2K): upper-case symbols, at most `cap` of them.
# Returns the genes sent, how many entries the list had (total), every entry left out (dropped: not a symbol,
# or past the cap) and a sentence for the result note that says what was left out and how to query it.
.regulator_genes <- function(genes, tool, cap = REGULATOR_MAX_GENES) {
  all <- unique(toupper(trimws(as.character(unlist(genes)))))
  all <- all[!is.na(all) & nzchar(all)]
  ok <- grepl("^[A-Z0-9][A-Z0-9.-]*$", all)
  valid <- all[ok]; invalid <- all[!ok]
  if (length(valid) < 5) stop("At least 5 gene symbols are needed.")
  sent <- valid[seq_len(min(length(valid), cap))]
  over <- valid[-seq_len(length(sent))]
  n <- function(x) format(x, big.mark = ",")
  note <- c(
    if (length(over)) sprintf("%s takes at most %s genes: the first %s of your %s gene symbols were sent and %s were left out. Split the list to query the rest (20 to 500 genes work best).",
                              tool, n(cap), n(length(sent)), n(length(valid)), n(length(over))),
    if (length(invalid)) sprintf("%s not %s and %s left out (%s%s).",
                                 if (length(invalid) == 1) "1 entry is" else paste(n(length(invalid)), "entries are"),
                                 if (length(invalid) == 1) "a gene symbol" else "gene symbols", if (length(invalid) == 1) "was" else "were",
                                 if (length(invalid) > 5) "e.g. " else "", paste(utils::head(invalid, 5), collapse = ", ")))
  list(genes = sent, total = length(all), dropped = c(invalid, over), note = paste(note, collapse = " "))
}

# Adds what .regulator_genes left out to a result: total entries, the dropped ones, and the note.
.with_dropped <- function(r, g) {
  r$total <- g$total
  r$dropped <- as.list(g$dropped)
  if (nzchar(g$note)) r$note <- paste(r$note, g$note)
  r
}

#' Rank upstream regulators (kind = "tf" or "kinase") of a human gene list.
upstream_regulators <- function(genes, kind = c("tf", "kinase"), top = 60L) {
  kind <- match.arg(kind)
  api <- REGULATOR_APIS[[kind]]
  g <- .regulator_genes(genes, api$name)
  genes <- g$genes
  flame_progress(0.1, sprintf("Sending %d genes to %s", length(genes), api$name))
  resp <- httr::POST(api$url, body = jsonlite::toJSON(list(query_name = "flame", gene_set = genes), auto_unbox = TRUE),
                     httr::content_type_json(), httr::timeout(240))
  if (httr::status_code(resp) != 200) stop(api$name, " did not respond (HTTP ", httr::status_code(resp), "). Please try again later.")
  flame_progress(0.8, "Ranking regulators")
  d <- jsonlite::fromJSON(rawToChar(httr::content(resp, "raw")), simplifyVector = FALSE)
  integ <- d[["Integrated--meanRank"]]
  if (!length(integ)) stop(api$name, " returned no regulators for this list.")
  libs <- setdiff(names(d), c("Integrated--meanRank", "Integrated--topRank"))
  rows <- lapply(utils::head(integ, top), function(r) {
    libRanks <- lapply(strsplit(strsplit(r$Library %||% "", ";")[[1]], ","), function(x) list(library = trimws(x[1]), rank = suppressWarnings(as.integer(x[2]))))
    overlap <- unique(strsplit(r$Overlapping_Genes %||% "", ",")[[1]])
    list(rank = as.integer(r$Rank), name = r$TF, score = suppressWarnings(as.numeric(r$Score)),
         libraries = libRanks, overlap = as.list(overlap[nzchar(overlap)]))
  })
  .with_dropped(list(kind = kind, tool = api$name, citation = api$cite, queried = length(genes), libraries = as.list(libs),
       regulators = rows,
       note = paste0(api$name, " ranks ", if (kind == "tf") "transcription factors" else "kinases",
                     " by their mean rank across ", length(libs), " evidence libraries (lower score = stronger support).")), g)
}


# =============================================================================
# Kinases through X2K (eXpression2Kinases; Clarke et al. 2018, Nucleic Acids Res 46:W171)
# =============================================================================
# X2K infers the kinases upstream of a gene list in three steps: transcription factors whose targets
# are enriched in the list (ChEA), a protein-interaction network that connects those factors
# (Genes2Networks), and kinases whose substrates are enriched in that network (KEA). It suits
# expression signatures, where the kinases themselves rarely change at the RNA level. KEA3 instead
# looks for kinases whose own substrates and partners are in the list.
# API: https://maayanlab.cloud/X2K/api (multipart form; answers JSON, or a redirect with #error=...).

X2K_API <- "https://maayanlab.cloud/X2K/api"
X2K_CITE <- "Clarke DJB et al. eXpression2Kinases (X2K) Web: linking expression signatures to upstream cell signaling networks. Nucleic Acids Res 2018;46:W171-W179."
X2K_OPTIONS <- list(
  "included_organisms" = "both", "TF-target gene background database used for enrichment" = "ChEA & ENCODE Consensus",
  "sort transcription factors by" = "p-value", "min_network_size" = "10", "number of top TFs" = "10", "path_length" = "2",
  "min_number_of_articles_supporting_interaction" = "0", "max_number_of_interactions_per_protein" = "200",
  "max_number_of_interactions_per_article" = "100", "enable_BioGRID" = "True", "enable_IntAct" = "True", "enable_MINT" = "True",
  "enable_ppid" = "True", "enable_Stelzl" = "True", "kinase interactions to include" = "kea 2018", "sort kinases by" = "p-value")

# One X2K answer (the parsed JSON) -> the regulator shape the web app shows, plus the TF step and the network.
x2k_result <- function(d, genes, top = 70L) {
  part <- function(k) { v <- d[[k]]; if (is.character(v)) jsonlite::fromJSON(v, simplifyVector = FALSE) else v }
  kea <- part("KEA")$kinases %||% list()
  chea <- part("ChEA")$tfs %||% list()
  net <- part("X2K")$network %||% list(nodes = list(), interactions = list())
  if (!length(kea)) stop("X2K found no kinases for this list. Lists of a few hundred genes from an experiment work best.")
  num <- function(x) suppressWarnings(as.numeric(x %||% NA))
  kin <- lapply(seq_len(min(length(kea), top)), function(i) {
    k <- kea[[i]]
    list(rank = i, name = as.character(k$name), score = signif(num(k$pvalue), 3), libraries = list(),
         overlap = as.list(unique(as.character(unlist(k$enrichedSubstrates)))))
  })
  tfs <- lapply(seq_along(chea), function(i) {
    t <- chea[[i]]
    list(rank = i, name = as.character(t$simpleName %||% sub("_[A-Z0-9]+$", "", t$name)), source = as.character(t$name),
         pvalue = signif(num(t$pvalue), 3), targets = as.list(intersect(as.character(unlist(t$enrichedTargets)), genes)))
  })
  nodes <- net$nodes %||% list()
  label <- function(n) if (identical(n$type, "tf")) sub("_(ENCODE|CHEA|CHEA2015|CHEA2016|TRANSFAC|JASPAR)$", "", n$name, ignore.case = TRUE) else n$name
  # A protein can be listed twice (e.g. AKT1 as a connecting protein and as a kinase): one node each, kinase or TF first.
  ids <- vapply(nodes, function(n) as.character(n$name %||% ""), "")
  prio <- c(kinase = 1, tf = 2, other = 3)
  rank <- unname(prio[vapply(nodes, function(n) as.character(n$type %||% "other"), "")]); rank[is.na(rank)] <- 3
  keep <- order(match(ids, ids), rank)
  keep <- keep[!duplicated(ids[keep]) & nzchar(ids[keep])]
  list(kind = "kinase", method = "x2k", tool = "X2K", citation = X2K_CITE, queried = length(genes), total = length(genes), dropped = list(),
       libraries = list("ChEA & ENCODE Consensus (transcription factors)", "Genes2Networks: BioGRID, IntAct, MINT, PPID, Stelzl", "KEA 2018 (kinases)"),
       regulators = kin, scoreLabel = "P-value", overlapLabel = "substrates in the network",
       tfs = tfs,
       network = list(
         nodes = lapply(nodes[sort(keep)], function(n) list(id = as.character(n$name), label = as.character(label(n)), type = as.character(n$type %||% "other"))),
         edges = local({
           e <- Filter(Negate(is.null), lapply(net$interactions %||% list(), function(e) {
             s <- as.integer(e$source) + 1L; t <- as.integer(e$target) + 1L   # 0-based positions in nodes
             if (is.na(s) || is.na(t) || s > length(nodes) || t > length(nodes) || s == t) return(NULL)
             list(from = ids[s], to = ids[t])
           }))
           key <- vapply(e, function(x) paste(sort(c(x$from, x$to)), collapse = "\r"), "")
           e[!duplicated(key) & vapply(e, function(x) x$from != x$to, TRUE)]
         })),
       note = paste0("X2K: transcription factors whose targets are enriched in your list (ChEA), a protein-interaction network that ",
                     "connects them (Genes2Networks), and kinases whose substrates are enriched in that network (KEA). ",
                     "Kinases are ranked by P-value; their substrates are proteins of the network, not necessarily genes of your list."))
}

#' Kinases upstream of a human gene list through X2K (ChEA -> Genes2Networks -> KEA).
x2k_kinases <- function(genes, top = 70L) {
  g <- .regulator_genes(genes, "X2K")
  genes <- g$genes
  flame_progress(0.1, sprintf("Sending %d genes to X2K", length(genes)))
  resp <- tryCatch(httr::POST(X2K_API, body = c(X2K_OPTIONS, list(`text-genes` = paste(genes, collapse = "\n"))), encode = "multipart",
                              httr::user_agent("Flame/3.0 (functional enrichment web server)"), httr::timeout(240), httr::config(followlocation = 0L)),
                   error = function(e) stop("X2K could not be reached. Please try again later."))
  code <- httr::status_code(resp)
  if (code %in% c(301L, 302L, 303L, 307L)) {
    why <- utils::URLdecode(sub("^.*#error=", "", httr::headers(resp)$location %||% ""))
    stop("X2K could not analyse this list", if (nzchar(why) && !identical(why, httr::headers(resp)$location)) paste0(" (", why, ")"), ".")
  }
  if (code != 200L) stop("X2K did not respond (HTTP ", code, "). Please try again later.")
  flame_progress(0.8, "Ranking kinases")
  d <- tryCatch(jsonlite::fromJSON(rawToChar(httr::content(resp, "raw")), simplifyVector = FALSE),
                error = function(e) stop("X2K sent an answer Flame could not read. Please try again later."))
  .with_dropped(x2k_result(d, genes, top), g)
}
