# /api/runs — enrichment runs (async), results views, details, exports

#* All runs with status (poll this while any run is queued or running)
#* @get /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    rows <- db_query("SELECT id, ws, seq, display, tool, paradigm, list_id, list_name, bg_list_name, taxid,
                             params_json, status, error, result_count, messages_json, created, finished, name
                      FROM runs WHERE ws = ? ORDER BY seq", list(ws))
    lapply(seq_len(nrow(rows)), function(i) run_row_to_obj(rows[i, ]))
  })
}

#* Start runs: one per selected tool and per selected custom source.
#* Body: { listId, tools:[toolKey], sourceIds:[customSourceId], datasources:[code],
#*        threshold, perTool:{ toolKey: { threshold, correction, backgroundListId } } }
#* @post /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    lstRow <- get_list(ws, as.character(b$listId %||% ""))
    lst <- list_core(lstRow)
    paradigm <- if (identical(toupper(as.character(b$paradigm %||% "ORA")), "GSEA")) ParadigmId$GSEA else ParadigmId$ORA
    if (paradigm == ParadigmId$GSEA && is.null(lst$scores))
      api_abort(400, "GSEA needs a ranked list (IDs with scores). Create one from a volcano table or upload IDs with scores.")
    toolKeys <- unique(tolower(as.character(unlist(b$tools))))
    sourceIds <- unique(as.character(unlist(b$sourceIds)))
    if (length(toolKeys) + length(sourceIds) == 0) api_abort(400, "Select at least one tool or custom source.")

    # Keep the workspace small enough to load back from a session file (and to undo Clear or Replace).
    wsBytes <- workspace_bytes(ws)
    if (wsBytes >= FLAME_LIMITS$maxSessionBytes)
      api_abort(409, sprintf("This workspace already holds about %d MB of results, the most a session file can load back (%d MB). Save a session file and remove some runs first.",
                             round(wsBytes / 1024^2), round(FLAME_LIMITS$maxSessionBytes / 1024^2)))

    perTool <- b$perTool %||% list()
    created <- list(); reused <- list(); skipped <- list()
    # Runs to make. They are inserted only after every lookup and limit check has passed,
    # so a bad source or list ID, or a full workspace, creates no runs at all.
    todo <- list()
    plan_run <- function(...) todo[[length(todo) + 1]] <<- list(...)

    insert_run <- function(toolKey, toolId, params, bgName, runParadigm = ParadigmId$ORA) {
      ids <- next_run_ids(ws, toolKey, toolId)
      db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_id, list_name, bg_list_name,
               taxid, params_json, status, created) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'queued', ?)",
              list(ids$id, ws, ids$seq, ids$display, toolId, runParadigm, lstRow$id, lstRow$name,
                   if (is.null(bgName)) NA else bgName, lstRow$taxid, to_json(params), now_s()))
      ids$id
    }

    for (key in toolKeys) {
      toolId <- getWorkspaceToolIdByKey(key)
      if (is.null(toolId)) { skipped[[length(skipped) + 1]] <- list(tool = key, reason = "Unknown tool."); next }
      if (!tool_supports_organism(toolId, lstRow$taxid)) {
        skipped[[length(skipped) + 1]] <- list(tool = key, reason = sprintf("%s does not support %s.", toolId, .organism_label(lstRow$taxid)))
        next
      }
      if (!paradigm %in% (TOOLS[[toolId]]$paradigms %||% ParadigmId$ORA)) {
        skipped[[length(skipped) + 1]] <- list(tool = key, reason = sprintf("%s does not offer %s.", toolId, paradigm))
        next
      }
      toolMax <- TOOLS[[toolId]]$maxIds
      nIds <- length(from_json(lstRow$ids_json))
      if (!is.null(toolMax) && nIds > toolMax) {
        skipped[[length(skipped) + 1]] <- list(tool = key, reason = sprintf("%s takes lists of up to %s IDs; this list has %s.",
          toolId, format(toolMax, big.mark = ","), format(nIds, big.mark = ",")))
        next
      }
      cfg <- perTool[[key]] %||% list()
      if (paradigm == ParadigmId$GSEA) {
        params <- build_run_params(toolId, lst, b$datasources, cfg$threshold %||% b$threshold %||% 0.05, cfg$correction, NULL)
        if (length(params$datasources) == 0) { skipped[[length(skipped) + 1]] <- .no_sources(key, toolId, lstRow$taxid); next }
        params$paradigm <- ParadigmId$GSEA
        params$listHash <- list_content_hash(lstRow)
        # Reuse only a run of this same list with the same contents (not one edited or re-created under its name).
        existing <- db_query("SELECT id, taxid, params_json FROM runs WHERE ws = ? AND tool = ? AND paradigm = 'GSEA' AND status != 'error' AND COALESCE(result_count, 1) > 0 AND list_id = ?", list(ws, toolId, lstRow$id))
        match <- Filter(function(i) { p <- from_json(existing$params_json[i]); run_params_match(p, params, existing$taxid[i], lstRow$taxid) && identical(p$listHash, params$listHash) }, seq_len(nrow(existing)))
        if (length(match) > 0) { reused[[length(reused) + 1]] <- existing$id[match[[1]]]; next }
        plan_run(key = paste0(key, "-gsea"), toolId = toolId, params = params, bgName = NULL, paradigm = ParadigmId$GSEA,
                 job = list(kind = "gsea", lst = lst, params = params))
        next
      }
      bgRow <- NULL
      if (nzchar(as.character(cfg$backgroundListId %||% ""))) bgRow <- get_list(ws, as.character(cfg$backgroundListId))
      if (!is.null(bgRow) && identical(bgRow$id, lstRow$id)) bgRow <- NULL   # the list itself is no background
      bg <- if (!is.null(bgRow)) list_core(bgRow) else NULL
      params <- build_run_params(toolId, lst, b$datasources, cfg$threshold %||% b$threshold %||% 0.05,
                                 cfg$correction, bg)
      if (length(params$datasources) == 0) { skipped[[length(skipped) + 1]] <- .no_sources(key, toolId, lstRow$taxid); next }
      params$listHash <- list_content_hash(lstRow, if (identical(params$backgroundMode, "custom")) bgRow)

      existing <- db_query("SELECT id, taxid, params_json, status FROM runs WHERE ws = ? AND tool = ? AND paradigm = 'ORA' AND status != 'error' AND COALESCE(result_count, 1) > 0 AND list_id = ?",
                           list(ws, toolId, lstRow$id))
      match <- Filter(function(i) { p <- from_json(existing$params_json[i]); run_params_match(p, params, existing$taxid[i], lstRow$taxid) && identical(p$listHash, params$listHash) },
                      seq_len(nrow(existing)))
      if (length(match) > 0) { reused[[length(reused) + 1]] <- existing$id[match[[1]]]; next }

      plan_run(key = key, toolId = toolId, params = params, bgName = params$backgroundList, paradigm = ParadigmId$ORA,
               job = list(kind = "ora", toolId = toolId, lst = lst, params = params,
                          bg = if (identical(params$backgroundMode, "custom")) bg else NULL))
    }

    # Custom gene sets with a ranked list: GSEA (clusterProfiler/fgsea) on the user's own signatures.
    if (paradigm == ParadigmId$GSEA) {
      for (sid in sourceIds) {
        src <- get_source_sets(ws, sid)
        cfg <- perTool[["custom"]] %||% list()
        corr <- as.character(cfg$correction %||% "BH"); if (!corr %in% c("BH", "bonferroni", "none")) corr <- "BH"
        params <- list(geneListName = lstRow$name, datasources = src$name, threshold = 1, namespace = "ENTREZGENE_ACC",
                       metric = corr, backgroundMode = "genome", customSourceId = sid, paradigm = ParadigmId$GSEA,
                       listHash = list_content_hash(lstRow))
        plan_run(key = "custom-gsea", toolId = paste0("Custom: ", src$name), params = params, bgName = NULL, paradigm = ParadigmId$GSEA,
                 job = list(kind = "gsea", lst = lst, params = params, sets = src$sets))
      }
      sourceIds <- character(0)
    }
    for (sid in sourceIds) {
      src <- get_source_sets(ws, sid)
      cfg <- perTool[["custom"]] %||% list()
      thr <- suppressWarnings(as.numeric(cfg$threshold %||% b$threshold %||% 0.05)); if (is.na(thr) || thr <= 0 || thr > 1) thr <- 0.05
      corr <- as.character(cfg$correction %||% "BH"); if (!corr %in% c("BH", "bonferroni", "none")) corr <- "BH"
      bgRow <- if (nzchar(as.character(cfg$backgroundListId %||% ""))) get_list(ws, as.character(cfg$backgroundListId)) else NULL
      # A background of another organism, or the list itself, is no universe for this list.
      if (!is.null(bgRow) && (!identical(as.integer(bgRow$taxid), as.integer(lstRow$taxid)) || identical(bgRow$id, lstRow$id))) bgRow <- NULL
      params <- list(geneListName = lstRow$name, datasources = src$name, threshold = thr, namespace = "USERINPUT",
                     metric = corr, backgroundMode = if (is.null(bgRow)) "genome" else "custom",
                     backgroundList = if (is.null(bgRow)) NULL else bgRow$name, customSourceId = sid)
      params$listHash <- list_content_hash(lstRow, bgRow)
      plan_run(key = "custom", toolId = paste0("Custom: ", src$name), params = params, bgName = params$backgroundList, paradigm = ParadigmId$ORA,
               job = list(kind = "gmt", lst = lst, sets = src$sets, sourceName = src$name,
                          threshold = thr, correction = corr,
                          bgIds = if (is.null(bgRow)) NULL else from_json(bgRow$ids_json)))
    }

    # Only the runs this request makes count against the limits, not reused or skipped tools.
    if (length(todo) > 0) {
      # A metabolite analysis that has not yet become a run will become one, so it counts too.
      total <- db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list(ws))$n +
        db_query("SELECT COUNT(*) AS n FROM analyses WHERE ws = ? AND type = 'metabolites' AND run_id IS NULL AND status IN ('running', 'complete')", list(ws))$n
      if (total + length(todo) > FLAME_LIMITS$maxRuns)
        api_abort(409, sprintf("A workspace can hold at most %d runs. Remove some runs first.", FLAME_LIMITS$maxRuns))
      if (active_job_count(ws) + length(todo) > FLAME_LIMITS$maxActiveJobs)
        api_abort(429, sprintf("At most %d runs can be queued or running at once in a workspace. Wait for some to finish and try again.", FLAME_LIMITS$maxActiveJobs))
    }
    for (t in todo) {
      runId <- insert_run(t$key, t$toolId, t$params, t$bgName, t$paradigm)
      submit_run(ws, runId, t$job)
      created[[length(created) + 1]] <- runId
    }

    res$status <- if (length(created) > 0) 202 else 200
    list(created = created, reused = reused, skipped = skipped)
  })
}

# A tool that offers none of the chosen sources is skipped, not run on other sources.
.no_sources <- function(key, toolId, taxid) {
  list(tool = key, reason = sprintf("%s offers none of the chosen sources for %s.", toolId, .organism_label(taxid)))
}

# The run's own list: by its id, or by name for runs that have no list id. NULL when it is gone.
.run_list_row <- function(ws, r) {
  byId <- !is.na(r$list_id %||% NA) && nzchar(r$list_id)
  row <- tryCatch(get_list(ws, if (byId) r$list_id else r$list_name), flame_api_error = function(e) NULL)
  if (!is.null(row) || !byId) return(row)
  # The list was deleted and restored (Undo gives it a new id): use the list of that name if it holds what was analysed.
  row <- tryCatch(get_list(ws, r$list_name), flame_api_error = function(e) NULL)
  p <- tryCatch(from_json(r$params_json), error = function(e) list())
  if (is.null(row) || is.null(p$listHash)) return(NULL)
  if (.list_holds_run(ws, row, r)) row else NULL
}

# Whether a list still holds what a run analysed (TRUE when the run has no content hash to check).
.list_holds_run <- function(ws, row, r) {
  p <- tryCatch(from_json(r$params_json), error = function(e) list())
  if (is.null(p$listHash)) return(TRUE)
  bg <- if (identical(p$backgroundMode, "custom") && length(p$backgroundList)) tryCatch(get_list(ws, p$backgroundList), flame_api_error = function(e) NULL)
  identical(list_content_hash(row), p$listHash) || identical(list_content_hash(row, bg), p$listHash)
}

#* One run with status
#* @get /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, { ws <- require_workspace(req); run_row_to_obj(get_run_row(ws, id)) })
}

#* Rename a run. Body: { name } (an empty name goes back to the automatic title, e.g. "g:Profiler (3)").
#* @patch /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    get_run_row(ws, id)
    name <- rename_value(body_of(req), "run name")
    db_exec("UPDATE runs SET name = ? WHERE ws = ? AND id = ?", list(name %||% NA_character_, ws, id))
    # A metabolite analysis that became this run keeps the same title (PATCH /analyses does the reverse).
    db_exec("UPDATE analyses SET name = ? WHERE ws = ? AND run_id = ?", list(name %||% NA_character_, ws, id))
    run_row_to_obj(get_run_row(ws, id))
  })
}

#* Remove a run (cancels it if still running)
#* @delete /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    get_run_row(ws, id)
    cancel_run(ws, id)
    db_exec("DELETE FROM runs WHERE ws = ? AND id = ?", list(ws, id))
    forget_run_cache(ws, id)
    list(ok = TRUE)
  })
}

#* Run details: parameters, sources, input mapping, inputs without hits, messages
#* @get /<id>/details
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    r <- get_run_row(ws, id)
    obj <- run_row_to_obj(r)
    if (!identical(r$status, "complete")) return(c(obj, list(details = NULL)))
    out <- run_output(ws, id)
    ct <- out$conversionTable
    inputs <- if (!is.null(ct)) unique(as.character(ct$input)) else character(0)
    # What the run analysed. An ORA run stores its input size and unmapped IDs, and a custom-set ORA
    # run maps every input. Otherwise use the run's list, unless it was edited since (then only the
    # mapped inputs are known).
    conv <- out$details$conversion
    p <- tryCatch(from_json(r$params_json), error = function(e) list())
    customOra <- !is.null(p$customSourceId) && !identical(r$paradigm, "GSEA")
    lstRow <- if (is.null(conv$inputSize) && is.null(out$inputIds) && !customOra) .run_list_row(ws, r)
    if (!is.null(lstRow) && !.list_holds_run(ws, lstRow, r)) lstRow <- NULL
    lstIds <- if (!is.null(out$inputIds)) as.character(unlist(out$inputIds)) else if (!is.null(lstRow)) from_json(lstRow$ids_json) else inputs
    mapped <- intersect(lstIds, inputs)
    useConv <- is.null(out$inputIds) && !is.null(conv$inputSize)
    c(obj, list(
      details = out$details,
      backgroundSize = out$backgroundSize,
      sourcesWithHits = as.list(if (!is.null(out$results)) sort(unique(as.character(out$results$Source))) else character(0)),
      inputSize = if (useConv) conv$inputSize else length(lstIds),
      mappedCount = if (useConv) conv$convertedSize %||% 0L else length(mapped),
      unmapped = as.list(if (useConv) as.character(unlist(conv$unconvertedInputs)) else setdiff(lstIds, inputs)),
      noHitAnalytes = as.list(out$noHitAnalytes %||% character(0)),
      significantTerms = out$resultCount %||% 0L
    ))
  })
}

#* GSEA enrichment plot data for up to 12 terms of a GSEA run. Body: { terms: [termId, ...] }
#* Returns the ranking (thinned for the ranked-score panel) and, per term, the running
#* enrichment score curve, hit positions, peak and leading edge.
#* @post /<id>/gsea-plot
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    r <- get_run_row(ws, id)
    if (!identical(r$paradigm, "GSEA")) api_abort(400, "Enrichment plots are for GSEA runs.")
    out <- run_output(ws, id)
    rk <- out$gseaRanking
    if (is.null(rk)) api_abort(409, "This run has no stored ranking. Run it again to draw enrichment plots.")
    terms <- utils::head(unique(as.character(unlist(body_of(req)$terms))), 12)
    if (!length(terms)) api_abort(400, "Choose at least one term.")
    resRows <- out$results
    n <- length(rk$scores)
    keep <- unique(round(seq(1, n, length.out = min(n, 1500))))
    zero <- which(diff(sign(rk$scores)) != 0)[1]
    list(
      n = n, scoreType = rk$scoreType,
      metric = list(x = keep, y = round(rk$scores[keep], 4)),
      zeroCross = if (is.na(zero)) NULL else zero,
      terms = Filter(Negate(is.null), lapply(terms, function(t) {
        row <- resRows[resRows$Term_ID == t, , drop = FALSE]
        set <- rk$sets[[t]]
        if (!nrow(row) || !length(set)) return(NULL)
        rs <- gsea_running_score(rk$scores, rk$genes %in% set)
        list(id = t, name = row$Function[1], source = row$Source[1], nes = row$NES[1], es = rs$es,
             padj = row$`P-value`[1], setSize = length(set), x = rs$x, y = rs$y, hits = rs$hits, peak = rs$peak,
             hitGenes = as.list(rk$symbols[rs$hits]),
             leadingEdge = as.list(rk$symbols[rs$leadingEdge]))
      })))
  })
}

#* Data for a result view.
#* Body: { view, filters:{sources, search, pvalueMax, termSizeMin/Max, intersectionMin/Max,
#*        termCoverageMin/Max, reduce, reduceMethod ("genes" | "semantic" | "revigo"),
#*        reduceCutoff, reduceMeasure (REVIGO: SIMREL | LIN | RESNIK | JIANG)},
#*        top, sortBy, settings:{layout, similarityCutoff, minShared} }
#* @post /<id>/view
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    out <- run_output(ws, id)
    taxid <- get_run_row(ws, id)$taxid
    view <- as.character(b$view %||% "table")
    if (!view %in% VIEW_IDS) api_abort(400, "Unknown view.")
    top <- .view_top(b$top)
    filters <- b$filters %||% list()
    build <- function() build_view(out$results, view, filters, top, b$sortBy %||% "-log10Pvalue", b$settings %||% list(), taxid = taxid)
    # REVIGO is a web service: ask it from a background worker so the server keeps answering others.
    pending <- revigo_pending(out$results, filters, taxid)
    if (is.null(pending)) return(build())
    revigo_async(pending, build, res)
  })
}

# "all" terms, as the view shows them (also for the Arena3D and NORMA exports).
.view_top <- function(top) if (identical(top %||% 20L, "all")) .Machine$integer.max else top %||% 20L

# Exports reuse REVIGO's answer for the view on screen; they never ask REVIGO themselves.
.needs_revigo_view <- function(results, filters, taxid) {
  if (!is.null(revigo_pending(results, filters %||% list(), taxid)))
    api_abort(409, "Show this view with REVIGO first, then export it.")
}

#* Open the current view in Arena3D (3D multilayer network, arena3d.org). Same body as /view.
#* Works for network views and for the term–gene heatmap / Sankey (terms by source as layers + genes).
#* @post /<id>/arena3d
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    view <- as.character(b$view %||% "network-tg")
    if (!view %in% c("network-tg", "network-tt", "network-gg", "heatmap-tg")) api_abort(400, "Arena3D export is available for network views.")
    out <- run_output(ws, id)
    taxid <- get_run_row(ws, id)$taxid
    .needs_revigo_view(out$results, b$filters, taxid)
    body <- tryCatch(arena3d_payload_for_view(out$results, view, b$filters %||% list(), .view_top(b$top),
                                              b$sortBy %||% "-log10Pvalue", b$settings %||% list(), taxid = taxid),
                     error = function(e) api_abort(422, conditionMessage(e)))
    # Arena3D is a web service: send the network from the external-service workers.
    fetch_async(res, quote(arena3d_open(body)), list(body = body))
  })
}

#* Open the current network view in NORMA (network annotation viewer). Same body as /view.
#* @post /<id>/norma
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    view <- as.character(b$view %||% "network-tg")
    if (!view %in% c("network-tg", "network-tt", "network-gg")) api_abort(400, "NORMA export is available for network views.")
    r <- get_run_row(ws, id)
    out <- run_output(ws, id)
    .needs_revigo_view(out$results, b$filters, r$taxid)
    payload <- tryCatch(norma_payload_for_view(out$results, view, b$filters %||% list(), .view_top(b$top),
                                               b$sortBy %||% "-log10Pvalue", b$settings %||% list(),
                                               name = custom_name(r) %||% paste(r$tool, r$list_name), taxid = r$taxid),
                        error = function(e) api_abort(422, conditionMessage(e)))
    fetch_async(res, quote(list(url = norma_export(payload))), list(payload = payload))
  })
}

#* Links from one enriched term to pathway databases (KEGG map with the genes
#* coloured, Reactome with genes flagged, WikiPathways, GO, HPO, searches).
#* Body: { termId }
#* @post /<id>/pathway-links
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    termId <- as.character(body_of(req)$termId %||% "")[1]
    r <- get_run_row(ws, id)
    out <- run_output(ws, id)
    df <- out$results
    row <- df[as.character(df$Term_ID_noLinks %||% df$Term_ID) == termId, , drop = FALSE]
    if (!nrow(row)) api_abort(404, "Term not found in this run.")
    genes <- .split_hits(row$`Positive Hits`[1])
    # Some tools report their own IDs (e.g. STRING 9606.ENSP...): map back to the user's IDs.
    ct <- out$conversionTable
    if (!is.null(ct) && nrow(ct) && all(c("input", "target") %in% names(ct))) {
      back <- ct$input[match(genes, ct$target)]
      byName <- if ("name" %in% names(ct)) ct$input[match(genes, ct$name)] else rep(NA_character_, length(genes))
      genes <- unique(ifelse(!is.na(back), back, ifelse(!is.na(byName), byName, sub("^[0-9]+\\.", "", genes))))
    }
    scores <- NULL
    if (!is.na(r$list_id %||% NA)) {
      l <- db_query("SELECT ids_json, scores_json FROM lists WHERE ws = ? AND id = ?", list(ws, r$list_id))
      if (nrow(l) && !is.na(l$scores_json) && nzchar(l$scores_json)) {
        ids <- as.character(unlist(from_json(l$ids_json))); sc <- as.numeric(unlist(from_json(l$scores_json)))
        if (length(ids) == length(sc)) scores <- as.list(stats::setNames(sc, ids)[intersect(genes, ids)])
      }
    }
    pathway_links(list(id = termId, source = row$Source[1], name = row$Function[1]), genes, r$taxid, scores)
  })
}

#* Score and position in the run's own list of every gene in the run's terms.
#* Term genes can be symbols while the list holds Ensembl or Entrez IDs: they are mapped back
#* to the input IDs through the run's ID mapping, as for /pathway-links.
#* @get /<id>/gene-scores
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    r <- get_run_row(ws, id)
    out <- run_output(ws, id)
    params <- from_json(r$params_json) %||% list()
    bgRow <- if (identical(params$backgroundMode, "custom") && !is.null(params$backgroundList))
      tryCatch(get_list(ws, params$backgroundList), flame_api_error = function(e) NULL)
    .gene_scores(out, .run_list_row(ws, r), params, bgRow)
  })
}

# Genes of a run's terms with their input ID, position and score in the list (NA when not found).
# A GSEA run without the list's score uses the score of its stored ranking.
.gene_scores <- function(out, lstRow, params = list(), bgRow = NULL) {
  df <- out$results
  genes <- if (!is.null(df) && nrow(df)) unique(.split_hits(paste(df$`Positive Hits`, collapse = ","))) else character(0)
  input <- genes
  ct <- out$conversionTable
  if (length(genes) && !is.null(ct) && nrow(ct) && all(c("input", "target") %in% names(ct))) {
    back <- as.character(ct$input)[match(genes, ct$target)]
    byName <- if ("name" %in% names(ct)) as.character(ct$input)[match(genes, ct$name)] else rep(NA_character_, length(genes))
    input <- ifelse(!is.na(back), back, ifelse(!is.na(byName), byName, sub("^[0-9]+\\.", "", genes)))
  }
  ids <- if (!is.null(lstRow)) as.character(unlist(from_json(lstRow$ids_json))) else character(0)
  sc <- if (!is.null(lstRow) && !is.na(lstRow$scores_json %||% NA) && nzchar(lstRow$scores_json)) suppressWarnings(as.numeric(unlist(from_json(lstRow$scores_json))))
  if (length(sc) != length(ids)) sc <- NULL
  pos <- match(toupper(input), toupper(ids))
  score <- if (is.null(sc)) rep(NA_real_, length(genes)) else sc[pos]
  rk <- out$gseaRanking
  if (!is.null(rk) && length(genes)) {
    fromRanking <- rk$scores[match(toupper(genes), toupper(rk$symbols))]
    score <- ifelse(is.na(score), fromRanking, score)
  }
  list(
    ranked = !is.null(sc) || !is.null(rk),
    # The list was edited after the run: its positions and scores may not be the ones analysed.
    listChanged = !is.null(lstRow) && !is.null(params$listHash) && !identical(list_content_hash(lstRow, bgRow), params$listHash),
    genes = data.frame(gene = genes, input = input, position = pos, score = as.numeric(score), stringsAsFactors = FALSE)
  )
}

#* Functional themes of a run: overlapping terms grouped by shared genes, with keywords.
#* Body: { filters?, cutoff? }
#* @post /<id>/themes
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    out <- run_output(ws, id)
    cutoff <- suppressWarnings(as.numeric(b$cutoff %||% 0.35)); if (!is.finite(cutoff)) cutoff <- 0.35
    tryCatch(run_themes(out$results, b$filters %||% list(), max(0.05, min(0.95, cutoff))), error = function(e) api_abort(422, conditionMessage(e)))
  })
}
