# =============================================================================
# FLAME core: functional themes and word clouds
# =============================================================================
# Enrichment tools report many overlapping terms. Terms that share most of the
# user's genes describe the same biology, so they are grouped into themes:
#   similarity = Jaccard index of the genes each term found (the "kappa"-like
#   overlap used by DAVID / EnrichmentMap), edges for similarity >= cutoff,
#   themes = Louvain communities of that graph (igraph).
# Each theme is named after its most significant term and summarised by
# keywords: words of its term names weighted by significance (also used for the
# word clouds).
# =============================================================================

THEME_STOPWORDS <- c(
  "of", "the", "and", "in", "to", "by", "via", "or", "a", "an", "on", "with", "from", "into", "for", "as", "at",
  "process", "processes", "regulation", "positive", "negative", "cellular", "cell", "cells", "pathway", "pathways",
  "involved", "activity", "response", "signaling", "signalling", "protein", "proteins", "gene", "genes", "binding",
  "complex", "organization", "metabolic", "biosynthetic", "catabolic", "system", "mediated", "dependent", "type",
  "mitotic", "human", "mouse", "rat", "hsa", "mus", "musculus", "homo", "sapiens", "other", "related", "level", "levels", "term",
  "up", "down", "dn", "v1", "v2", "kegg", "reactome", "wikipathways", "hallmark", "go", "class", "family", "member",
  "establishment", "maintenance", "development", "developmental", "structure", "formation")

#' Words of term names weighted by significance (for word clouds)
term_keywords <- function(names, weights, max = 60L) {
  if (!length(names)) return(list())
  toks <- lapply(tolower(names), function(n) {
    w <- unlist(strsplit(gsub("[^a-z0-9\\-]+", " ", n), "\\s+"))
    w <- gsub("^-+|-+$", "", w)
    unique(w[nchar(w) >= 3 & !w %in% THEME_STOPWORDS & !grepl("^[0-9-]+$", w)])
  })
  score <- tapply(rep(weights, lengths(toks)), unlist(toks), sum)
  if (!length(score)) return(list())
  score <- sort(score, decreasing = TRUE)[seq_len(min(max, length(score)))]
  lapply(names(score), function(w) list(word = w, weight = round(unname(score[[w]]), 3)))
}

#' Louvain with a fixed seed: it visits nodes in random order, so without one the same terms
#' give different themes on each call. The caller's random state is put back afterwards.
.louvain_seeded <- function(g, seed = 1L) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()))
  set.seed(seed)
  igraph::cluster_louvain(g, weights = igraph::E(g)$weight)
}

#' Group terms into themes.
#' terms: data.frame with id, name, source, pvalue, genes (comma-separated); optional runs (list column).
term_themes <- function(terms, cutoff = 0.35, maxTerms = 800L) {
  terms <- terms[order(terms$pvalue), , drop = FALSE]
  total <- nrow(terms)  # before the cap, so the UI can say when only the top terms are used
  terms <- utils::head(terms, maxTerms)
  n <- nrow(terms)
  if (!n) return(list(themes = list(), words = list(), termCount = 0L, totalTerms = 0L))
  gl <- lapply(terms$genes, function(g) unique(trimws(unlist(strsplit(g %||% "", ",")))))
  w <- -log10(pmax(terms$pvalue, 1e-300))
  # Pairwise Jaccard similarity via a sparse term x gene incidence matrix.
  allGenes <- unique(unlist(gl))
  inc <- Matrix::sparseMatrix(i = rep(seq_len(n), lengths(gl)), j = match(unlist(gl), allGenes), x = 1, dims = c(n, length(allGenes)))
  inter <- as.matrix(Matrix::tcrossprod(inc))
  sz <- lengths(gl)
  jac <- inter / (outer(sz, sz, "+") - inter)
  jac[!is.finite(jac)] <- 0
  diag(jac) <- 0
  edges <- which(jac >= cutoff & upper.tri(jac), arr.ind = TRUE)
  g <- igraph::make_empty_graph(n, directed = FALSE)
  if (nrow(edges)) g <- igraph::add_edges(g, as.vector(t(edges)), weight = jac[edges])
  memb <- if (igraph::ecount(g)) as.integer(igraph::membership(.louvain_seeded(g))) else seq_len(n)
  groups <- split(seq_len(n), memb)
  groups <- groups[order(vapply(groups, function(ix) min(terms$pvalue[ix]), 0))]
  themes <- lapply(seq_along(groups), function(k) {
    ix <- groups[[k]]
    best <- ix[which.min(terms$pvalue[ix])]
    genes <- unique(unlist(gl[ix]))
    th <- list(
      id = paste0("theme", k), label = terms$name[best], leadTerm = terms$id[best],
      size = length(ix), bestP = terms$pvalue[best], score = round(sum(w[ix]), 2),
      terms = as.list(terms$id[ix]), genes = as.list(genes),
      sources = as.list(table(terms$source[ix])),
      keywords = term_keywords(terms$name[ix], w[ix], 25L),
      cohesion = if (length(ix) > 1) round(mean(jac[ix, ix][upper.tri(jac[ix, ix])]), 3) else 1)
    if ("runs" %in% names(terms)) {
      rr <- unlist(terms$runs[ix])
      th$runs <- lapply(split(seq_along(rr), rr), function(z) list(terms = length(z)))
    }
    th
  })
  list(themes = themes, words = term_keywords(terms$name, w, 80L), termCount = n, totalTerms = total, cutoff = cutoff,
       method = "Terms linked when they share genes (Jaccard >= cutoff), grouped by Louvain community detection.")
}

#' Themes for one run (filtered results)
run_themes <- function(results, filters = list(), cutoff = 0.35) {
  df <- apply_result_filters(results, filters)
  if (is.null(df) || !nrow(df)) stop("No terms match the current filters.")
  terms <- data.frame(id = as.character(df$Term_ID_noLinks %||% df$Term_ID), name = as.character(df$Function),
                      source = as.character(df$Source), pvalue = as.numeric(df$`P-value`),
                      genes = as.character(df$`Positive Hits`), stringsAsFactors = FALSE)
  term_themes(terms, cutoff)
}

#' Themes across compared runs: which runs support each theme
comparison_themes <- function(cs, filters = list(), cutoff = 0.35) {
  filters <- .with_default_runs(cs, filters)
  active <- as.character(unlist(filters[["runs"]]))
  data <- cs$applyComparisonFilters(cs$getResults(), filters)$data
  if (is.null(data) || !nrow(data)) stop("No terms match the current filters.")
  membership <- cs$getRunMembership()
  ids <- as.character(data$Term_ID_noLinks)
  # p-values and genes over the active runs only, so runs switched off do not shape the themes.
  terms <- data.frame(id = ids, name = as.character(data$Function), source = as.character(data$Source),
                      pvalue = cmp_comb_pvalue(cs, data, active),
                      genes = cmp_active_genes(cs, data, active)$all, stringsAsFactors = FALSE)
  terms$pvalue[!is.finite(terms$pvalue)] <- 1
  terms$runs <- lapply(ids, function(t) intersect(membership[[t]] %||% character(0), active))
  out <- term_themes(terms, cutoff)
  out$runs <- lapply(comparison_runs_meta(cs), function(r) r[c("id", "label", "tool", "listName")])
  out$activeRunIds <- as.list(active)
  out
}
