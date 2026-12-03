# =============================================================================
# FLAME core: result views as plain data (no Shiny, no htmlwidgets)
# =============================================================================
# The web client renders charts; R only filters, ranks and shapes data.
# Semantics are lifted from the Shiny OutputSession classes:
#   filters       -> OutputSession$applyFiltersFromRequest (output-session-base.R)
#   top/sort      -> OutputSession$applyTopSortLimit
#   heatmap T×G/T×T/G×G and network T×G/T×T/G×G
#                 -> output-session-heatmap.R / output-session-network.R
# =============================================================================

VIEW_IDS <- c("table", "dotplot", "barchart", "scatter",
              "heatmap-tg", "heatmap-tt", "heatmap-gg",
              "network-tg", "network-tt", "network-gg")

NETWORK_LAYOUTS <- c(
  force = "layout_nicely", graphopt = "layout_with_graphopt",
  kk = "layout_with_kk", mds = "layout_with_mds", tree = "layout_as_tree",
  star = "layout_as_star", circle = "layout_in_circle", grid = "layout_on_grid",
  random = "layout_randomly", hierarchical = "layout_as_tree"
)

.num <- function(x) suppressWarnings(as.numeric(as.character(x)))

.split_hits <- function(x) {
  out <- trimws(unlist(strsplit(as.character(x %||% ""), ",\\s*"), use.names = FALSE))
  out[nzchar(out)]
}

#' Apply sidebar filters (sources, search, ranges) to a results data frame
apply_result_filters <- function(data, filters = list()) {
  if (is.null(data) || nrow(data) == 0) return(data)
  filters <- filters %||% list()

  applyRange <- function(df, column, minVal = NULL, maxVal = NULL) {
    if (!column %in% names(df)) return(df)
    vals <- .num(df[[column]])
    keep <- rep(TRUE, length(vals))
    minNum <- .num(minVal %||% NA)
    maxNum <- .num(maxVal %||% NA)
    if (length(minNum) == 1 && is.finite(minNum)) keep <- keep & !is.na(vals) & vals >= minNum
    if (length(maxNum) == 1 && is.finite(maxNum)) keep <- keep & !is.na(vals) & vals <= maxNum
    df[keep, , drop = FALSE]
  }

  sources <- unlist(filters$sources)
  if (!is.null(filters$sources)) data <- data[data$Source %in% sources, , drop = FALSE]

  search <- as.character(filters$search %||% "")
  if (length(search) == 1 && nzchar(search)) {
    # Bound query length to keep the parser cheap on hostile input.
    data <- filterRowsBySearchQuery(data, substr(search, 1, 500),
                                    c("Function", "Term_ID", "Term_ID_noLinks"))
  }

  data <- applyRange(data, "P-value", maxVal = filters$pvalueMax)
  data <- applyRange(data, "Term Size", filters$termSizeMin, filters$termSizeMax)
  data <- applyRange(data, "Intersection Size", filters$intersectionMin, filters$intersectionMax)
  data <- applyRange(data, "Term Coverage %", filters$termCoverageMin, filters$termCoverageMax)
  data
}

#' Sort (descending by metric, ties by term ID) and keep the top N rows.
#' A metric missing on every term (fold enrichment without a background size, NES of an ORA run)
#' ranks by significance instead; attr(, "sortBy") says which ranking was used.
apply_top_sort <- function(data, top = 20L, sortBy = "-log10Pvalue") {
  if (is.null(data) || nrow(data) == 0) return(data)
  sortBy <- as.character(sortBy %||% "-log10Pvalue")[1]
  orderCol <- switch(sortBy,
                     "Term Coverage" = "Term Coverage %",
                     "Gene Ratio" = "Gene Ratio",
                     "Fold Enrichment" = "Fold Enrichment",
                     "NES" = "NES",
                     "-log10Pvalue")
  values <- if (orderCol %in% names(data)) .num(data[[orderCol]]) else NA_real_
  if (orderCol == "NES") values <- abs(values)   # strongest enrichment in either direction
  if (!any(is.finite(values))) { orderCol <- "-log10Pvalue"; values <- .num(data[[orderCol]]) }
  used <- if (orderCol == "-log10Pvalue") "-log10Pvalue" else sortBy
  if (length(values) == nrow(data)) {
    tieBreak <- if ("Term_ID_noLinks" %in% names(data)) as.character(data$Term_ID_noLinks) else seq_len(nrow(data))
    data <- data[order(-values, tieBreak, na.last = TRUE), , drop = FALSE]
  }
  topN <- if (identical(as.character(unlist(top)[1]), "all")) .Machine$integer.max else suppressWarnings(as.integer(unlist(top)[1]))
  if (is.na(topN) || topN < 1L) topN <- 20L
  data <- data[seq_len(min(topN, nrow(data))), , drop = FALSE]
  attr(data, "sortBy") <- used
  data
}

#' Rows as a list of named records for JSON (stable column names)
.records <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(list())
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  rownames(df) <- NULL
  lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
}

.term_rows <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(list())
  out <- data.frame(
    id = as.character(df$Term_ID_noLinks %||% df$Term_ID),
    source = as.character(df$Source),
    name = as.character(df$Function),
    pvalue = .num(df$`P-value`),
    log10p = .num(df$`-log10Pvalue`),
    termSize = .num(df$`Term Size`),
    querySize = .num(df$`Query size`),
    intersection = .num(df$`Intersection Size`),
    geneRatio = .num(df$`Gene Ratio`),
    coverage = .num(df$`Term Coverage %`),
    foldEnrichment = .num(df$`Fold Enrichment`),
    genes = as.character(df$`Positive Hits`),
    link = as.character(df$link %||% NA_character_),
    nes = .num(df$NES %||% NA),
    stringsAsFactors = FALSE
  )
  if ("Represents" %in% names(df)) { out$represents <- as.integer(df$Represents); out$merged <- as.character(df$Merged) }
  .records(out)
}

# ---- Heatmaps ---------------------------------------------------------------

.term_pairs <- function(data) {
  # Long table: one row per (term, gene)
  pairs <- do.call(rbind, lapply(seq_len(nrow(data)), function(i) {
    g <- .split_hits(data$`Positive Hits`[i])
    if (length(g) == 0) return(NULL)
    data.frame(term = as.character(data$Term_ID_noLinks[i]), gene = g, stringsAsFactors = FALSE)
  }))
  if (is.null(pairs)) data.frame(term = character(0), gene = character(0)) else unique(pairs)
}

# Pairwise views (term × term, gene × gene) show at most this many terms, so "all" stays quick to build and send.
PAIRWISE_VIEW_MAX_TERMS <- 200L

# Nonzero cells of a product of a sparse 0/1 incidence matrix (i, j, count), column by column.
.pair_counts <- function(rows, cols, nrow, ncol, byRow = TRUE) {
  M <- Matrix::sparseMatrix(i = rows, j = cols, x = 1, dims = c(nrow, ncol))
  C <- if (byRow) Matrix::tcrossprod(M, M) else Matrix::crossprod(M, M)   # two arguments: a general (not symmetric) matrix
  s <- as.data.frame(Matrix::summary(C))
  s[order(s$j, s$i), , drop = FALSE]
}

#' Term × term similarity: common genes / union of genes × 100 (rounded to 2 dp)
term_similarity_edges <- function(data) {
  pairs <- .term_pairs(data)
  terms <- unique(as.character(data$Term_ID_noLinks))
  if (nrow(pairs) == 0) return(data.frame(source = character(0), target = character(0), common = integer(0), total = integer(0),
                                          similarity = numeric(0), stringsAsFactors = FALSE))
  # Shared genes of every pair of terms in one sparse matrix product (seconds for thousands of terms).
  genes <- unique(pairs$gene)
  ti <- match(pairs$term, terms)
  sz <- tabulate(ti, length(terms))
  s <- .pair_counts(ti, match(pairs$gene, genes), length(terms), length(genes))
  common <- as.integer(round(s$x)); total <- as.integer(sz[s$i] + sz[s$j] - common)
  data.frame(source = terms[s$i], target = terms[s$j], common = common, total = total,
             similarity = round(common / total * 100, 2), stringsAsFactors = FALSE)
}

#' Gene × gene shared functions: number of terms both genes hit
gene_cooccurrence_edges <- function(data) {
  pairs <- .term_pairs(data)
  if (nrow(pairs) == 0) return(data.frame(source = character(0), target = character(0), shared = numeric(0)))
  # Sparse term × gene matrix: shared terms of every gene pair in one product, not a merge of all pairs.
  terms <- unique(pairs$term); genes <- sort(unique(pairs$gene))
  s <- .pair_counts(match(pairs$term, terms), match(pairs$gene, genes), length(terms), length(genes), byRow = FALSE)
  data.frame(source = genes[s$i], target = genes[s$j], shared = as.integer(round(s$x)), stringsAsFactors = FALSE)
}

# ---- Networks ---------------------------------------------------------------

.layout_coords <- function(graph, layout = "force") {
  fn <- NETWORK_LAYOUTS[[layout %||% "force"]] %||% "layout_nicely"
  set.seed(123)
  coords <- tryCatch(do.call(getExportedValue("igraph", fn), list(graph)),
                     error = function(e) igraph::layout_nicely(graph))
  if (nrow(coords) == 0) return(coords)
  # Scale to a stable canvas size for the client.
  scale01 <- function(v) if (diff(range(v)) == 0) rep(0.5, length(v)) else (v - min(v)) / diff(range(v))
  cbind(scale01(coords[, 1]) * 1000, scale01(coords[, 2]) * 1000)
}

.edge_width <- function(w, newMin = 0.1, newMax = 3) {
  if (length(w) == 0) return(numeric(0))
  r <- max(w) - min(w)
  if (r == 0) rep(1, length(w)) else ((w - min(w)) * (newMax - newMin) / r) + newMin
}

.network_payload <- function(nodes, edges, layout) {
  if (nrow(edges) == 0) return(list(nodes = list(), edges = list(), layout = layout))
  graph <- igraph::graph_from_data_frame(edges[, c("from", "to")], directed = FALSE,
                                         vertices = data.frame(name = nodes$id))
  xy <- .layout_coords(graph, layout)
  nodes$x <- xy[, 1]
  nodes$y <- xy[, 2]
  edges$id <- seq_len(nrow(edges))
  edges$width <- .edge_width(edges$weight)
  list(nodes = .records(nodes), edges = .records(edges), layout = layout)
}

#' Redundancy-reduction method chosen in the filters ("genes", "semantic" or "revigo").
reduction_method <- function(filters) {
  m <- as.character(filters$reduceMethod %||% "genes")[1]
  if (m %in% REDUNDANCY_METHODS) m else "genes"
}

#' Similarity cut-off of the redundancy filter (a missing or non-numeric value gives the default).
.reduce_cutoff <- function(filters, method) {
  x <- .num(filters$reduceCutoff %||% NA)[1]
  if (!length(x) || !is.finite(x)) x <- if (method == "genes") 0.5 else 0.7
  x
}

#' REVIGO request a view needs and does not have cached yet (NULL otherwise): lets the
#' API fetch it in a background worker instead of blocking.
revigo_pending <- function(results, filters = list(), taxid = 9606L) {
  filters <- filters %||% list()
  if (!isTRUE(filters$reduce) || reduction_method(filters) != "revigo") return(NULL)
  inp <- revigo_input(apply_result_filters(results, filters))
  if (length(inp$ids) < 2) return(NULL)
  cutoff <- .reduce_cutoff(filters, "revigo")   # as build_view, so both use the same cache key
  measure <- filters$reduceMeasure %||% "SIMREL"
  if (!is.null(revigo_table(inp$ids, inp$pvalues, taxid, cutoff, measure, fetch = FALSE))) return(NULL)
  list(ids = inp$ids, pvalues = inp$pvalues, taxid = taxid, cutoff = cutoff, measure = measure,
       key = revigo_cache_key(inp$ids, inp$pvalues, taxid, cutoff, measure))
}

#' Build the data for one result view
#'
#' @param results Full results data frame for the run (from execute_ora_run)
#' @param view One of VIEW_IDS
#' @param filters Sidebar filters (list; reduce, reduceMethod, reduceCutoff, reduceMeasure)
#' @param top Top N
#' @param sortBy Sort key ("-log10Pvalue", "Term Coverage", "Gene Ratio", "Fold Enrichment")
#' @param settings View settings (labels, layout, similarityCutoff, minShared, orientation)
#' @param taxid Organism of the run (used by REVIGO)
build_view <- function(results, view, filters = list(), top = 20L,
                       sortBy = "-log10Pvalue", settings = list(), taxid = 9606L) {
  if (!view %in% VIEW_IDS) stop("Unknown view: ", view)
  settings <- settings %||% list()
  total <- if (is.null(results)) 0L else nrow(results)
  filtered <- apply_result_filters(results, filters)
  filteredCount <- if (is.null(filtered)) 0L else nrow(filtered)
  # Optional: one representative term per group of overlapping terms (before ranking, so "top N" are N distinct groups).
  reduction <- NULL
  if (isTRUE(filters$reduce) && filteredCount > 1) {
    method <- reduction_method(filters)
    cutoff <- .reduce_cutoff(filters, method)
    measure <- toupper(as.character(filters$reduceMeasure %||% "SIMREL"))[1]
    goTerms <- sum(.is_go_source(as.character(filtered$Source)))
    filtered <- reduce_redundancy(filtered, cutoff, method = method, taxid = taxid, measure = measure)
    if (method == "revigo") cutoff <- .revigo_params(taxid, cutoff, measure)$cutoff
    reduction <- list(before = filteredCount, after = nrow(filtered), cutoff = cutoff, method = method,
                      measure = if (method == "revigo") measure else if (method == "semantic") "Wang" else "Jaccard",
                      untouched = if (method == "genes") 0L else filteredCount - goTerms)
  }
  data <- apply_top_sort(filtered, top, sortBy)
  sortUsed <- attr(data, "sortBy") %||% sortBy   # the ranking used (significance when the metric is missing)
  # Term × term and gene × gene views grow with the square of the terms: cap them.
  topCap <- NULL
  if (view %in% c("heatmap-tt", "heatmap-gg", "network-tt", "network-gg") && !is.null(data) && nrow(data) > PAIRWISE_VIEW_MAX_TERMS) {
    data <- data[seq_len(PAIRWISE_VIEW_MAX_TERMS), , drop = FALSE]
    topCap <- PAIRWISE_VIEW_MAX_TERMS
  }

  meta <- list(view = view, totalCount = total, filteredCount = filteredCount, reduction = reduction,
               shownCount = if (is.null(data)) 0L else nrow(data),
               availableSources = if (total > 0) as.list(sort(unique(as.character(results$Source)))) else list(),
               sortBy = sortUsed, top = top, topCap = topCap)

  if (is.null(data) || nrow(data) == 0) return(c(meta, list(terms = list())))
  terms <- .term_rows(data)

  if (view %in% c("table", "dotplot", "barchart", "scatter")) {
    return(c(meta, list(terms = terms)))
  }

  if (view == "heatmap-tg") {
    pairs <- .term_pairs(data)
    return(c(meta, list(terms = terms, cells = .records(pairs))))
  }
  if (view == "heatmap-tt") {
    # A data frame is sent as the same JSON records, without one R list per cell.
    return(c(meta, list(terms = terms, cells = term_similarity_edges(data))))
  }
  if (view == "heatmap-gg") {
    return(c(meta, list(terms = terms, cells = gene_cooccurrence_edges(data))))
  }

  layout <- as.character(settings$layout %||% "force")
  if (!layout %in% names(NETWORK_LAYOUTS)) layout <- "force"

  if (view == "network-tg") {
    pairs <- .term_pairs(data)
    termIds <- unique(pairs$term)
    genes <- unique(pairs$gene)
    # A gene named like a term (e.g. a regulon "STAT3" with STAT3 among its targets) needs its own node id.
    geneIds <- ifelse(genes %in% termIds, paste0("gene:", genes), genes)
    nodes <- data.frame(
      id = c(termIds, geneIds),
      label = c(termIds, genes),
      kind = c(rep("term", length(termIds)), rep("gene", length(genes))),
      group = c(as.character(data$Source[match(termIds, data$Term_ID_noLinks)]), rep("Gene", length(genes))),
      name = c(as.character(data$Function[match(termIds, data$Term_ID_noLinks)]), genes),
      stringsAsFactors = FALSE
    )
    edges <- data.frame(from = pairs$term, to = geneIds[match(pairs$gene, genes)], weight = 1, stringsAsFactors = FALSE)
    return(c(meta, list(terms = terms, network = .network_payload(nodes, edges, layout))))
  }

  if (view == "network-tt") {
    cutoff <- .num(settings$similarityCutoff %||% 10)
    if (is.na(cutoff)) cutoff <- 10
    e <- term_similarity_edges(data)
    e <- e[e$source < e$target & e$similarity >= cutoff, , drop = FALSE]
    if (nrow(e) == 0) return(c(meta, list(terms = terms, network = list(nodes = list(), edges = list(), layout = layout))))
    ids <- unique(c(e$source, e$target))
    nodes <- data.frame(id = ids, label = ids, kind = "term",
                        group = as.character(data$Source[match(ids, data$Term_ID_noLinks)]),
                        name = as.character(data$Function[match(ids, data$Term_ID_noLinks)]),
                        stringsAsFactors = FALSE)
    edges <- data.frame(from = e$source, to = e$target, weight = e$similarity,
                        common = e$common, total = e$total, stringsAsFactors = FALSE)
    return(c(meta, list(terms = terms, network = .network_payload(nodes, edges, layout))))
  }

  # network-gg
  minShared <- .num(settings$minShared %||% 3)
  if (is.na(minShared)) minShared <- 3
  e <- gene_cooccurrence_edges(data)
  e <- e[e$source < e$target & e$shared >= minShared, , drop = FALSE]
  if (nrow(e) == 0) return(c(meta, list(terms = terms, network = list(nodes = list(), edges = list(), layout = layout))))
  ids <- unique(c(e$source, e$target))
  nodes <- data.frame(id = ids, label = ids, kind = "gene", group = "Gene", name = ids,
                      stringsAsFactors = FALSE)
  edges <- data.frame(from = e$source, to = e$target, weight = e$shared, stringsAsFactors = FALSE)
  c(meta, list(terms = terms, network = .network_payload(nodes, edges, layout)))
}

# ---- NORMA (network annotation viewer) export ------------------------------

NORMA_API_URL <- "https://normaviz.org/api/external"

#' Build a NORMA payload for a network view: edges, groups and node values.
#' Groups: term–gene network -> each term with its genes; gene–gene -> genes
#' grouped by the shown terms; term–term -> terms grouped by annotation source.
norma_payload_for_view <- function(results, view, filters = list(), top = 20L,
                                   sortBy = "-log10Pvalue", settings = list(), name = "Flame network", taxid = 9606L) {
  v <- build_view(results, view, filters, top, sortBy, settings, taxid = taxid)
  net <- v$network
  if (is.null(net) || length(net$edges) == 0) stop("The current view has no edges to send.")
  terms <- v$terms
  # Gene nodes go by their symbol (their id may carry a "gene:" prefix).
  isGene <- vapply(net$nodes, function(n) identical(n$kind, "gene"), TRUE)
  geneLabel <- stats::setNames(vapply(net$nodes[isGene], function(n) as.character(n$label), ""), vapply(net$nodes[isGene], function(n) as.character(n$id), ""))
  label <- function(id) {
    if (id %in% names(geneLabel)) return(unname(geneLabel[[id]]))
    t <- Filter(function(x) identical(x$id, id), terms)
    if (length(t)) paste0(t[[1]]$name, " (", id, ")") else id
  }
  edges <- lapply(net$edges, function(e) list(source = label(e$from), target = label(e$to), weight = e$weight))
  groups <- list()
  if (view == "network-tt") {
    for (t in terms) groups[[t$source]] <- c(groups[[t$source]], label(t$id))
  } else {
    for (t in terms) {
      genes <- .split_hits(t$genes)
      members <- if (view == "network-tg") c(label(t$id), genes) else genes
      key <- substr(t$name, 1, 60)
      if (!is.null(groups[[key]])) key <- paste0(key, " (", t$id, ")")   # same (shortened) name as an earlier term
      groups[[key]] <- unique(members)
    }
  }
  expression <- list()
  for (t in terms) expression[[label(t$id)]] <- round(t$log10p, 3)
  list(name = substr(name, 1, 80), edges = edges, groups = groups,
       expression = if (view == "network-gg") NULL else expression,
       settings = list(layout = "fr", showGroupHulls = TRUE, nodeFillSelect = "groups"))
}

#' A comparison as a NORMA network: the terms are the nodes, linked when they share genes, and
#' each compared run (tool or list) is an annotation group holding the terms it found - so NORMA
#' draws one hull per run and terms found by several runs sit in several hulls.
#' `sources` optionally restricts the export to some annotation sources (e.g. "GO:BP").
norma_payload_for_comparison <- function(cs, filters = list(), top = 30L, sortBy = "-log10Pvalue", sources = NULL,
                                         name = "Flame comparison") {
  # The top `top` terms of each chosen category.
  x <- comparison_terms_by_source(cs, filters, sources, top, sortBy)
  terms <- x$terms
  runs <- x$runs
  sources <- if (length(unlist(sources))) x$sources else character(0)
  lab <- vapply(terms, .term_label, "")
  genes <- lapply(terms, function(t) unique(.split_hits(t$unionHits)))
  # Term-term links: Jaccard index of the genes found for each term (by any run).
  edges <- list()
  n <- length(terms)
  if (n > 1) for (i in seq_len(n - 1)) for (j in (i + 1):n) {
    shared <- length(intersect(genes[[i]], genes[[j]]))
    if (shared < 1) next
    w <- shared / length(union(genes[[i]], genes[[j]]))
    if (w >= 0.1) edges[[length(edges) + 1]] <- list(source = lab[i], target = lab[j], weight = round(w, 3))
  }
  if (!length(edges)) stop("The terms shown do not share genes, so there is no network to send. Show more terms or another category.")
  inNet <- unique(c(vapply(edges, function(e) e$source, ""), vapply(edges, function(e) e$target, "")))
  groups <- list()
  runNames <- compare_export_labels(runs)
  for (k in seq_along(runs)) {
    r <- runs[[k]]
    members <- lab[vapply(terms, function(t) r$id %in% unlist(t$runIds), TRUE)]
    members <- intersect(members, inNet)
    if (length(members)) groups[[runNames[k]]] <- as.list(members)
  }
  expression <- list()
  for (i in seq_len(n)) if (lab[i] %in% inNet) expression[[lab[i]]] <- round(-log10(max(terms[[i]]$combPvalue %||% 1, 1e-300)), 3)
  list(name = substr(paste0(name, if (length(sources)) paste0(" - ", paste(sources, collapse = ", ")) else ""), 1, 80),
       edges = edges, groups = groups, expression = expression,
       settings = list(layout = "fr", showGroupHulls = TRUE, nodeFillSelect = "groups"),
       .info = list(terms = length(inNet), dropped = n - length(inNet), groups = length(groups)))
}

# Both payloads above set nodeFillSelect = "groups": when `expression` values are sent, NORMA would otherwise
# colour nodes by those values, and a node in several groups would not be drawn as a pie chart. The values stay
# available in NORMA (Colors > Node fill > numeric values).

#' Send a payload to NORMA; returns the link that opens it (valid 24 h).
norma_export <- function(payload) {
  resp <- httr::POST(NORMA_API_URL, body = jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null"),
                     httr::content_type_json(), httr::accept_json(), httr::timeout(60))
  if (httr::status_code(resp) != 200) stop("NORMA did not accept the network (HTTP ", httr::status_code(resp), ").")
  out <- jsonlite::fromJSON(rawToChar(httr::content(resp, "raw")))
  if (!is.character(out$url) || !grepl("^https://", out$url)) stop("NORMA returned an unexpected answer.")
  out$url
}

#' The X2K network in NORMA: the interactions (and each transcription factor's targets in the list, as directed
#' "regulates" links), with the main grouping by kind (transcription factors, connecting proteins, kinases, genes
#' of your list) in the same colours as Flame's viewer, two more groupings (each kinase with its substrates, each
#' factor with its targets), node details (kind, P-value, rank) and -log10 P as node values.
norma_payload_for_x2k <- function(r, name = "X2K network", withTargets = TRUE) {
  p <- .x2k_parts(r)
  lab <- function(ids) unname(p$label[ids])
  ppi <- "Protein interaction (Genes2Networks)"; reg <- "Regulates (ChEA)"
  edges <- lapply(seq_len(nrow(p$edges)), function(i) list(source = lab(p$edges$from[i]), target = lab(p$edges$to[i]), type = ppi))
  if (withTargets && nrow(p$targets))
    edges <- c(edges, lapply(seq_len(nrow(p$targets)), function(i) list(source = lab(p$targets$tf[i]), target = p$targets$gene[i], type = reg, directed = TRUE)))
  key <- vapply(edges, function(e) paste(e$type, paste(sort(c(e$source, e$target)), collapse = "\r")), "")
  edges <- edges[!duplicated(key) & vapply(edges, function(e) e$source != e$target, TRUE)]
  inNet <- unique(c(vapply(edges, `[[`, "", "source"), vapply(edges, `[[`, "", "target")))
  desc <- c(tf = "Transcription factors whose targets are enriched in your list (ChEA)",
            other = "Proteins that connect the transcription factors (Genes2Networks)",
            kinase = "Kinases whose substrates are enriched in the network (KEA)",
            gene = "Genes of your list targeted by these transcription factors (ChEA)")
  groups <- list()
  for (t in c("tf", "other", "kinase")) {
    m <- intersect(unique(lab(p$id[p$type == t])), inNet)
    if (length(m)) groups[[length(groups) + 1]] <- list(name = X2K_LAYERS[[t]], members = as.list(m), color = X2K_COLORS[[t]], description = desc[[t]])
  }
  genes <- if (withTargets && nrow(p$targets)) intersect(setdiff(unique(p$targets$gene), lab(p$id)), inNet) else character(0)
  if (length(genes)) groups[[length(groups) + 1]] <- list(name = X2K_LAYERS[["gene"]], members = as.list(genes), color = X2K_COLORS[["gene"]], description = desc[["gene"]])
  subs <- Filter(Negate(is.null), lapply(p$id[p$type == "kinase"], function(kid) {
    k <- p$kinases[[p$label[[kid]]]]
    m <- intersect(unique(c(p$label[[kid]], as.character(unlist(k$overlap)))), inNet)
    if (is.null(k) || length(m) < 2) return(NULL)
    list(name = substr(paste("Substrates of", p$label[[kid]]), 1, 60), members = as.list(m),
         description = sprintf("%s (rank %s, P = %s) and its substrates in the network (KEA)", p$label[[kid]], .x2k_rank(k$rank), .x2k_fmt_p(k$score)))
  }))
  # One group per factor name: X2K can list a factor twice (MYC_CHEA and MYC_ENCODE), and both sets of targets count.
  tgt <- if (withTargets && nrow(p$targets)) Filter(Negate(is.null), lapply(unique(unname(p$label[p$targets$tf])), function(l) {
    tfs <- unique(p$targets$tf[p$label[p$targets$tf] == l])
    m <- intersect(unique(c(l, p$targets$gene[p$targets$tf %in% tfs])), inNet)
    if (length(m) < 2) NULL else list(name = substr(paste("Targets of", l), 1, 60), members = as.list(m),
                                      description = paste0(l, " (", paste(tfs, collapse = ", "), ") and its targets in your list (ChEA)"))
  })) else list()
  annotations <- Filter(function(a) length(a$groups) > 0, list(list(name = "Kinase substrates", groups = subs), list(name = "Transcription factor targets", groups = tgt)))
  # Node details: kind, P-value and rank, shown when a node is clicked and searchable.
  # Nodes that share a label are one node in NORMA: it shows the strongest of them (kinase, then factor, then lowest P).
  nodes <- lapply(inNet, function(n) {
    ids <- names(p$label)[p$label == n]
    if (!length(ids)) return(list(id = n, Kind = "Gene of your list"))
    i <- .x2k_best(p, ids)
    out <- list(id = n, Kind = c(tf = "Transcription factor", other = "Connecting protein", kinase = "Kinase")[[p$type[[i]]]], Details = .x2k_node_details(p, i))
    k <- p$kinases[[n]]
    if (p$type[[i]] == "kinase" && !is.null(k)) {
      if (!is.na(s <- .x2k_num(k$score))) out$`P-value` <- signif(s, 3)
      if (length(r <- suppressWarnings(as.integer(k$rank))) == 1 && !is.na(r)) out$Rank <- r
    }
    out
  })
  # -log10 P per node, the strongest value when several kinases or factors share a label; a missing P is left out.
  expression <- list()
  for (i in p$id[p$type %in% c("kinase", "tf")]) {
    s <- .x2k_p(p, i); l <- p$label[[i]]
    if (!is.na(s)) expression[[l]] <- max(expression[[l]] %||% -Inf, round(-log10(max(s, 1e-300)), 3))
  }
  list(name = substr(name, 1, 80), edges = edges, nodes = nodes, groups = groups, annotations = annotations, expression = expression,
       settings = list(layout = "fr", showGroupHulls = TRUE, nodeFillSelect = "groups", edgeDirection = "data"))
}
