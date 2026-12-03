# =============================================================================
# FLAME core: Arena3D 3.0 export (https://arena3d.org/api/open)
# =============================================================================
# Arena3D stacks networks as layers in 3D. POST /api/open takes edges (with
# source/target layers, optional weight and channel) and node styling, lays the
# network out and returns a link that opens it (valid for one hour).
#   arena3d_open(edges, nodes)                    low-level call
#   arena3d_payload_for_view(results, view, ...)  result networks
#   arena3d_payload_for_comparison(cs, ...)       a Tools layer + one layer per term category
#   arena3d_payload_for_variants(result, ...)     variants → genes → traits
#   arena3d_payload_for_ppi(net, ...)             STRING evidence as channels
# =============================================================================

ARENA3D_OPEN_URL <- "https://arena3d.org/api/open"
ARENA3D_MAX_EDGES <- 10000L

.clip200 <- function(x) substr(gsub("[[:cntrl:]]", " ", as.character(x)), 1, 200)
.hex <- function(x) ifelse(grepl("^#[0-9a-fA-F]{6}$", x %||% ""), x, NA_character_)

#' Build the request body. `edges`: data frame with source, target, source_layer,
#' target_layer, optional weight / channel. `nodes`: data frame with name, layer,
#' optional color, size, url, description.
arena3d_body <- function(edges, nodes = NULL, layout = "Fruchterman-Reingold") {
  if (is.null(edges) || !nrow(edges)) stop("There are no edges to send to Arena3D.")
  cut <- nrow(edges) - ARENA3D_MAX_EDGES
  if (cut > 0) edges <- edges[seq_len(ARENA3D_MAX_EDGES), , drop = FALSE]
  hasChannel <- "channel" %in% names(edges) && all(!is.na(edges$channel) & nzchar(edges$channel))
  e <- lapply(seq_len(nrow(edges)), function(i) {
    out <- list(source = .clip200(edges$source[i]), target = .clip200(edges$target[i]),
                source_layer = .clip200(edges$source_layer[i]), target_layer = .clip200(edges$target_layer[i]))
    if ("weight" %in% names(edges) && is.finite(edges$weight[i])) out$weight <- edges$weight[i]
    if (hasChannel) out$channel <- .clip200(edges$channel[i])
    out
  })
  n <- NULL
  if (!is.null(nodes) && nrow(nodes)) {
    nodes <- nodes[!duplicated(paste(nodes$name, nodes$layer)), , drop = FALSE]
    # Arena3D only accepts styling for nodes that take part in an edge.
    inNet <- unique(c(paste(.clip200(edges$source), .clip200(edges$source_layer)), paste(.clip200(edges$target), .clip200(edges$target_layer))))
    nodes <- nodes[paste(.clip200(nodes$name), .clip200(nodes$layer)) %in% inNet, , drop = FALSE]
    n <- lapply(seq_len(min(nrow(nodes), 20000L)), function(i) {
      out <- list(name = .clip200(nodes$name[i]), layer = .clip200(nodes$layer[i]))
      col <- .hex(nodes$color[i] %||% NA)
      if (!is.na(col)) out$color <- col
      if (!is.null(nodes$size) && is.finite(nodes$size[i])) out$size <- max(0.2, min(5, nodes$size[i]))
      if (!is.null(nodes$url) && !is.na(nodes$url[i]) && grepl("^https?://", nodes$url[i])) out$url <- substr(nodes$url[i], 1, 2000)
      if (!is.null(nodes$description) && !is.na(nodes$description[i])) out$description <- substr(nodes$description[i], 1, 2000)
      out
    })
  }
  out <- list(edges = e, nodes = n, layout = layout, directed = FALSE)
  # Notes for the user (not sent to Arena3D): arena3d_open adds them to its warnings.
  if (cut > 0) out$.warnings <- list(sprintf("Arena3D takes at most %s links, so %s links were left out.",
                                             format(ARENA3D_MAX_EDGES, big.mark = ","), format(cut, big.mark = ",")))
  out
}

#' Send to Arena3D; returns list(url, layers, nodes, edges, warnings)
arena3d_open <- function(body) {
  notes <- body$.warnings; body$.warnings <- NULL
  resp <- httr::POST(ARENA3D_OPEN_URL, body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"),
                     httr::content_type_json(), httr::accept_json(), httr::timeout(90))
  code <- httr::status_code(resp)
  txt <- rawToChar(httr::content(resp, "raw"))
  if (code != 200) {
    detail <- tryCatch(as.character(jsonlite::fromJSON(txt)$detail)[1], error = function(e) NA_character_)
    stop("Arena3D did not accept the network (HTTP ", code, ")",
         if (!is.na(detail)) paste0(": ", substr(gsub("[^[:print:]]", " ", detail), 1, 200)) else "", ".")
  }
  out <- jsonlite::fromJSON(txt)
  if (!is.character(out$url) || !grepl("^https://(www\\.)?arena3d\\.org/", out$url)) stop("Arena3D returned an unexpected answer.")
  list(url = out$url, layers = if (is.character(out$layers)) as.list(out$layers) else out$layers, nodes = out$nodes, edges = out$edges, warnings = c(as.list(notes), as.list(out$warnings %||% list())))
}

.term_label <- function(t) substr(paste0(t$name, " (", t$id, ")"), 1, 200)

#' Result network views as layers: annotation sources (+ a Genes layer)
arena3d_payload_for_view <- function(results, view, filters = list(), top = 20L,
                                     sortBy = "-log10Pvalue", settings = list(), taxid = 9606L) {
  v <- build_view(results, view, filters, top, sortBy, settings, taxid = taxid)
  terms <- v$terms
  if (!length(terms)) stop("The current view has no terms.")
  byId <- stats::setNames(terms, vapply(terms, `[[`, "", "id"))
  col <- function(src) unname(DATASOURCE_COLORS[src] %||% NA)
  if (view == "network-gg") {
    net <- v$network
    if (!length(net$edges)) stop("The current view has no edges.")
    edges <- data.frame(source = vapply(net$edges, `[[`, "", "from"), target = vapply(net$edges, `[[`, "", "to"),
                        source_layer = "Genes", target_layer = "Genes", weight = vapply(net$edges, function(e) as.numeric(e$weight), 0),
                        stringsAsFactors = FALSE)
    nodes <- data.frame(name = unique(c(edges$source, edges$target)), layer = "Genes", color = GENE_NODE_COLOR, stringsAsFactors = FALSE)
    return(arena3d_body(edges, nodes))
  }
  if (view == "network-tt") {
    net <- v$network
    if (!length(net$edges)) stop("The current view has no edges.")
    from <- vapply(net$edges, `[[`, "", "from"); to <- vapply(net$edges, `[[`, "", "to")
    edges <- data.frame(source = vapply(from, function(i) .term_label(byId[[i]]), ""), target = vapply(to, function(i) .term_label(byId[[i]]), ""),
                        source_layer = vapply(from, function(i) byId[[i]]$source, ""), target_layer = vapply(to, function(i) byId[[i]]$source, ""),
                        weight = vapply(net$edges, function(e) as.numeric(e$weight), 0), stringsAsFactors = FALSE)
  } else {
    pairs <- do.call(rbind, lapply(terms, function(t) {
      g <- .split_hits(t$genes)
      if (!length(g)) return(NULL)
      data.frame(source = .term_label(t), target = g, source_layer = t$source, target_layer = "Genes", stringsAsFactors = FALSE)
    }))
    edges <- pairs
  }
  nodes <- do.call(rbind, lapply(terms, function(t) data.frame(
    name = .term_label(t), layer = t$source, color = col(t$source), size = min(3, 0.6 + t$log10p / 10),
    url = t$link %||% NA, description = sprintf("%s · p = %s · %d genes", t$source, signif(t$pvalue, 3), as.integer(t$intersection)),
    stringsAsFactors = FALSE)))
  if (view == "network-tg") {
    genes <- unique(edges$target)
    nodes <- rbind(nodes, data.frame(name = genes, layer = "Genes", color = GENE_NODE_COLOR, size = 1, url = NA, description = NA, stringsAsFactors = FALSE))
  }
  arena3d_body(edges, nodes)
}

#' Comparison: one layer per run (its terms) + a Genes layer; copies of the same
#' term in different runs are linked across layers ("same term" channel).
#' Terms of a comparison, the top `perSource` of each chosen annotation source.
#' Returns list(terms, runs (active only), sources).
comparison_terms_by_source <- function(cs, filters = list(), sources = NULL, perSource = 30L, sortBy = "-log10Pvalue") {
  filters <- filters %||% list()
  base <- comparison_view(cs, "bubble", filters, 1L, sortBy)
  available <- unlist(base$availableSources)
  shown <- unlist(filters$sources); if (!length(shown)) shown <- available
  sources <- as.character(unlist(sources)); sources <- sources[nzchar(sources)]
  sources <- if (length(sources)) intersect(sources, available) else intersect(shown, available)
  if (!length(sources)) stop("Choose at least one term category.")
  perSource <- max(1L, min(as.integer(perSource), 200L))
  terms <- list()
  for (src in sources) {
    f <- filters; f$sources <- list(src)
    terms <- c(terms, comparison_view(cs, "bubble", f, perSource, sortBy)$terms)
  }
  if (!length(terms)) stop("No terms match the current filters.")
  active <- unlist(base$activeRunIds)
  list(terms = terms, runs = Filter(function(r) r$id %in% active, base$runs), sources = sources)
}

#' A comparison as Arena3D layers: a "Tools" layer with the compared runs, one layer per
#' term category (GO:BP, KEGG...) with its terms, and optionally a "Genes" layer.
#' Links: run - term (the run found the term) and term - gene.
#' `layers`: list(tools = TRUE/FALSE, genes = TRUE/FALSE, sources = c("GO:BP", ...)).
arena3d_payload_for_comparison <- function(cs, filters = list(), top = 30L, sortBy = "-log10Pvalue", layers = list()) {
  withTools <- !identical(layers$tools, FALSE)
  withGenes <- isTRUE(layers$genes)
  if (!withTools && !withGenes) stop("Include the Tools layer or the Genes layer: the term layers need something to link to.")
  x <- comparison_terms_by_source(cs, filters, layers$sources, top, sortBy)
  runIds <- vapply(x$runs, `[[`, "", "id")
  labels <- stats::setNames(compare_export_labels(x$runs), runIds)
  edges <- list(); nodes <- list()
  if (withTools) nodes[[1]] <- data.frame(name = unname(labels), layer = "Tools", color = "#f97316", size = 2, url = NA,
                                          description = vapply(x$runs, function(r) paste(r$tool, "-", r$listName), ""), stringsAsFactors = FALSE)
  for (t in x$terms) {
    rs <- intersect(unlist(t$runIds), runIds)
    nodes[[length(nodes) + 1]] <- data.frame(name = .term_label(t), layer = t$source, color = unname(DATASOURCE_COLORS[t$source] %||% NA),
                                             size = 0.8 + 0.4 * length(rs), url = NA,
                                             description = sprintf("%s - combined p = %s - found by %d of %d runs: %s", t$source, signif(t$combPvalue, 3), length(rs), length(runIds), paste(labels[rs], collapse = ", ")),
                                             stringsAsFactors = FALSE)
    if (withTools && length(rs)) edges[[length(edges) + 1]] <- data.frame(source = unname(labels[rs]), target = .term_label(t), source_layer = "Tools",
                                                                          target_layer = t$source, channel = "found by", stringsAsFactors = FALSE)
    if (withGenes) {
      genes <- unique(.split_hits(t$unionHits))
      if (length(genes)) edges[[length(edges) + 1]] <- data.frame(source = .term_label(t), target = genes, source_layer = t$source,
                                                                  target_layer = "Genes", channel = "term-gene", stringsAsFactors = FALSE)
    }
  }
  if (!length(edges)) stop("There are no links to send to Arena3D for this choice of layers.")
  edges <- do.call(rbind, edges)
  nodes <- do.call(rbind, nodes)
  if (withGenes) {
    genes <- unique(edges$target[edges$target_layer == "Genes"])
    nodes <- rbind(nodes, data.frame(name = genes, layer = "Genes", color = GENE_NODE_COLOR, size = 0.8, url = NA, description = NA, stringsAsFactors = FALSE))
  }
  arena3d_body(edges, nodes)
}

#' Variant report: Variants → Genes → Traits (top traits by number of variants)
arena3d_payload_for_variants <- function(result, topTraits = 25L) {
  ann <- result$variants
  traits <- utils::head(vapply(result$summary$traits, `[[`, "", "trait"), topTraits)
  e1 <- do.call(rbind, lapply(seq_len(nrow(ann)), function(i) {
    g <- unique(strsplit(ann$allGenes[i] %||% "", ",")[[1]]); g <- g[nzchar(g) & !is.na(g)]
    if (!length(g)) return(NULL)
    data.frame(source = ann$id[i], target = g, source_layer = "Variants", target_layer = "Genes", channel = "affects gene", stringsAsFactors = FALSE)
  }))
  ph <- result$phenotypes
  e2 <- if (nrow(ph)) {
    ph <- ph[tolower(ph$trait) %in% tolower(traits), , drop = FALSE]
    unique(data.frame(source = ph$variant, target = substr(ph$trait, 1, 200), source_layer = "Variants", target_layer = "Traits",
                      channel = "associated trait", stringsAsFactors = FALSE))
  } else NULL
  edges <- rbind(e1, e2)
  impactCol <- c(HIGH = "#dc2626", MODERATE = "#f97316", LOW = "#eab308", MODIFIER = "#a1a1aa")
  nodes <- rbind(
    data.frame(name = ann$id, layer = "Variants", color = unname(impactCol[as.character(ann$impact)]), size = 1,
               url = ifelse(grepl("^rs[0-9]+$", ann$id), paste0("https://www.ensembl.org/Homo_sapiens/Variation/Explore?v=", ann$id), NA),
               description = paste0(ann$consequence, " · ", ann$impact, ifelse(is.na(ann$clinicalSignificance), "", paste0(" · ClinVar: ", ann$clinicalSignificance))),
               stringsAsFactors = FALSE),
    if (!is.null(e1) && nrow(e1)) data.frame(name = unique(e1$target), layer = "Genes", color = "#f97316", size = 1, url = NA, description = NA, stringsAsFactors = FALSE),
    if (!is.null(e2) && nrow(e2)) data.frame(name = unique(e2$target), layer = "Traits", color = "#e11d48", size = 1.2, url = NA, description = NA, stringsAsFactors = FALSE)
  )
  arena3d_body(edges, nodes)
}

#' STRING network: one layer, evidence types as edge channels
arena3d_payload_for_ppi <- function(net) {
  e <- net$edges
  if (is.null(e) || !nrow(e)) stop("The network has no interactions.")
  ch <- c(escore = "Experiments", dscore = "Databases", tscore = "Text mining", ascore = "Co-expression",
          nscore = "Neighbourhood", fscore = "Gene fusion", pscore = "Co-occurrence")
  # Over Arena3D's limit, keep the strongest interactions whole (every evidence type of each),
  # rather than cutting the stacked channel rows, which would drop the last channels entirely.
  chs <- intersect(names(ch), names(e))
  omitted <- 0L
  if (length(chs)) {
    nch <- rowSums(matrix(vapply(chs, function(k) { v <- as.numeric(e[[k]]) > 0; !is.na(v) & v }, logical(nrow(e))), nrow = nrow(e)))
    if (!any(nch > 0)) nch[] <- 1   # no channel at all: one plain link per interaction
    o <- if (is.null(e$score)) seq_len(nrow(e)) else order(-as.numeric(e$score))
    keep <- o[cumsum(nch[o]) <= ARENA3D_MAX_EDGES]
    omitted <- nrow(e) - length(keep)
    if (omitted > 0) e <- e[sort(keep), , drop = FALSE]
  }
  rows <- list()
  for (k in chs) {
    keep <- as.numeric(e[[k]]) > 0
    if (any(keep)) rows[[k]] <- data.frame(source = e$from[keep], target = e$to[keep], source_layer = "Proteins", target_layer = "Proteins",
                                          weight = as.numeric(e[[k]][keep]), channel = ch[[k]], stringsAsFactors = FALSE)
  }
  edges <- if (length(rows)) do.call(rbind, rows) else data.frame(source = e$from, target = e$to, source_layer = "Proteins",
                                                                target_layer = "Proteins", weight = e$score, stringsAsFactors = FALSE)
  nodes <- data.frame(name = net$nodes$id, layer = "Proteins", color = "#f97316", size = pmin(3, 0.6 + net$nodes$degree / 10),
                      url = NA, description = paste("Query:", net$nodes$query), stringsAsFactors = FALSE)
  body <- arena3d_body(edges, nodes)
  if (omitted > 0) body$.warnings <- c(body$.warnings, list(sprintf("Arena3D takes at most %s links: the %s weakest interactions were left out.",
                                                                    format(ARENA3D_MAX_EDGES, big.mark = ","), format(omitted, big.mark = ","))))
  body
}

# ---- X2K (eXpression2Kinases) network -----------------------------------------
# The X2K result (x2k_result) as typed parts: transcription factors, connecting proteins and kinases of the
# network, the genes of the list each factor targets (ChEA), and the interactions (Genes2Networks).
X2K_LAYERS <- c(tf = "Transcription factors", other = "Connecting proteins", kinase = "Kinases", gene = "Your genes")
# X2K's own colours (the X2K web page), as in the web app; the genes of the list in Flame's orange.
X2K_COLORS <- c(tf = "#FF546D", other = "#d3d3d3", kinase = "#3E8CD6", gene = "#f97316")

.x2k_parts <- function(r) {
  net <- r$network %||% list(nodes = list(), edges = list())
  if (!length(net$edges)) stop("This X2K result has no network to send.")
  nodes <- net$nodes
  id <- vapply(nodes, function(n) as.character(n$id), "")
  label <- stats::setNames(vapply(nodes, function(n) as.character(n$label %||% n$id), ""), id)
  type <- stats::setNames(vapply(nodes, function(n) { t <- as.character(n$type %||% "other"); if (t %in% c("tf", "kinase")) t else "other" }, ""), id)
  kin <- stats::setNames(r$regulators %||% list(), vapply(r$regulators %||% list(), function(k) as.character(k$name), ""))
  tfs <- Filter(function(t) as.character(t$source) %in% id, r$tfs %||% list())          # the factors drawn in the network
  edges <- do.call(rbind, lapply(net$edges, function(e) data.frame(from = as.character(e$from), to = as.character(e$to), stringsAsFactors = FALSE)))
  edges <- edges[edges$from %in% id & edges$to %in% id & edges$from != edges$to, , drop = FALSE]
  targets <- do.call(rbind, c(list(data.frame(tf = character(0), gene = character(0), stringsAsFactors = FALSE)),
    lapply(tfs, function(t) { g <- unique(as.character(unlist(t$targets))); if (length(g)) data.frame(tf = as.character(t$source), gene = g, stringsAsFactors = FALSE) })))
  list(id = id, label = label, type = type, kinases = kin, tfs = tfs, edges = edges, targets = targets)
}

# A stored P-value as one finite number, or NA (X2K may leave it out; JSON null reads back as NULL).
.x2k_num <- function(x) if (is.numeric(x) && length(x) == 1 && is.finite(x)) x else NA_real_
.x2k_fmt_p <- function(x) { x <- .x2k_num(x); if (is.na(x)) "n/a" else format(signif(x, 3)) }
.x2k_rank <- function(x) { x <- suppressWarnings(as.integer(x)); if (length(x) == 1 && !is.na(x)) as.character(x) else "n/a" }

# The P-value of node i: the kinase's (KEA) or the factor's (ChEA); NA for connecting proteins or when missing.
.x2k_p <- function(p, i) {
  t <- p$type[[i]]
  if (t == "kinase") return(.x2k_num((p$kinases[[p$label[[i]]]] %||% p$kinases[[i]])$score))
  if (t == "tf") { tf <- Filter(function(x) identical(as.character(x$source), i), p$tfs); if (length(tf)) return(.x2k_num(tf[[1]]$pvalue)) }
  NA_real_
}

# Of the nodes `ids` (that share a label), the one with the strongest evidence: kinase, then factor, then the lowest P.
.x2k_best <- function(p, ids) {
  if (length(ids) < 2) return(ids)
  ids[order(match(p$type[ids], c("kinase", "tf", "other")), vapply(ids, function(i) .x2k_p(p, i), 0), na.last = TRUE)][1]
}

.x2k_describe <- function(p, i) {
  t <- p$type[[i]]
  if (t == "kinase" && !is.null(k <- p$kinases[[p$label[[i]]]] %||% p$kinases[[i]]))
    return(sprintf("Kinase · rank %s · P = %s · %d substrates in the network (KEA)", .x2k_rank(k$rank), .x2k_fmt_p(k$score), length(unlist(k$overlap))))
  if (t == "tf") {
    tf <- Filter(function(x) identical(as.character(x$source), i), p$tfs)
    if (length(tf)) return(sprintf("Transcription factor (%s) · P = %s · %d target genes in your list (ChEA)", tf[[1]]$source, .x2k_fmt_p(tf[[1]]$pvalue), length(unlist(tf[[1]]$targets))))
    return("Transcription factor (ChEA)")
  }
  if (t == "kinase") return("Kinase (KEA)")
  "Protein connecting the transcription factors (Genes2Networks)"
}

# Details of one drawn node: the factors X2K lists twice under one gene name (MYC_CHEA and MYC_ENCODE) become one
# node, described by the stronger one, with the other named.
.x2k_node_details <- function(p, i) {
  same <- p$id[p$label == p$label[[i]] & p$type == p$type[[i]]]
  best <- .x2k_best(p, same)
  others <- setdiff(same, best)
  paste0(.x2k_describe(p, best), if (length(others)) paste0(" · also listed as ", paste(others, collapse = ", ")))
}

#' The X2K network in Arena3D: one layer each for transcription factors, connecting proteins and kinases, plus
#' a layer with the genes of the list that the factors target.
arena3d_payload_for_x2k <- function(r, withTargets = TRUE) {
  p <- .x2k_parts(r)
  lay <- function(i) unname(X2K_LAYERS[p$type[i]])
  e1 <- data.frame(source = unname(p$label[p$edges$from]), target = unname(p$label[p$edges$to]), source_layer = lay(p$edges$from),
                   target_layer = lay(p$edges$to), channel = "protein interaction (Genes2Networks)", stringsAsFactors = FALSE)
  e2 <- if (withTargets && nrow(p$targets)) data.frame(source = unname(p$label[p$targets$tf]), target = p$targets$gene, source_layer = X2K_LAYERS[["tf"]],
                                                       target_layer = X2K_LAYERS[["gene"]], channel = "regulates (ChEA)", stringsAsFactors = FALSE)
  edges <- rbind(e1, e2)
  edges <- edges[!duplicated(paste(pmin(edges$source, edges$target), pmax(edges$source, edges$target), edges$source_layer, edges$target_layer, edges$channel)), , drop = FALSE]
  score <- function(i) { s <- .x2k_num(p$kinases[[p$label[[i]]]]$score); if (!is.na(s)) min(3, 0.8 + -log10(max(s, 1e-300)) / 4) else if (p$type[[i]] == "other") 0.8 else 1.4 }
  nodes <- rbind(
    data.frame(name = unname(p$label), layer = unname(X2K_LAYERS[p$type]), color = unname(X2K_COLORS[p$type]), size = vapply(p$id, score, 0),
               url = paste0("https://www.genecards.org/cgi-bin/carddisp.pl?gene=", utils::URLencode(unname(p$label), reserved = TRUE)),
               description = vapply(p$id, function(i) .x2k_node_details(p, i), ""), stringsAsFactors = FALSE),
    if (!is.null(e2)) data.frame(name = unique(p$targets$gene), layer = X2K_LAYERS[["gene"]], color = X2K_COLORS[["gene"]], size = 1,
                                 url = paste0("https://www.genecards.org/cgi-bin/carddisp.pl?gene=", utils::URLencode(unique(p$targets$gene), reserved = TRUE)),
                                 description = "Gene of your list targeted by a transcription factor (ChEA)", stringsAsFactors = FALSE))
  arena3d_body(edges, nodes)
}
