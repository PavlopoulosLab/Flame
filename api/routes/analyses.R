# /api/analyses — background analyses on a list or input (regulators, drugs,
# network modules, robustness, pathway activity). Poll GET /api/analyses/<id>.

.analysis_genes <- function(ws, b) {
  r <- get_list(ws, as.character(b$listId %||% ""))
  list(ids = as.character(unlist(from_json(r$ids_json))), taxid = r$taxid, name = r$name, row = r)
}

# Metabolite enrichment becomes an ordinary run, so every result view and comparison works.
.finish_metabolites <- function(ws, st) {
  if (!identical(st$type, "metabolites") || !identical(st$status, "complete") || !is.null(st$runId)) return(st)
  out <- run_output_from_json(st$result)
  if (!is.null(out$results)) out$results <- clean_result_links(out$results)
  runId <- import_completed_run(ws, list(tool = "KEGG compounds", toolKey = "metabolites", paradigm = "ORA",
                                         listName = st$meta$name %||% "Metabolites", organismTaxId = st$meta$taxid %||% 9606L,
                                         name = st$name), out)   # a title given while it ran goes to the run
  db_exec("UPDATE analyses SET run_id = ? WHERE ws = ? AND id = ?", list(runId, ws, st$id))
  st$runId <- runId
  st
}

#* Start an analysis. Body: { type, listId?, ... }
#* type: tf | kinase (regulators of a list; kinase takes method = kea3 (default) | x2k;
#*   tf takes method = chea3 (human lists) | rcistarget (fly lists), by default the one for the list's organism)
#* @post /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    type <- as.character(b$type %||% "")
    if (active_job_count(ws) + active_task_count(ws) >= FLAME_LIMITS$maxActiveJobs) api_abort(429, "Too many analyses are running. Please wait.")
    if (db_query("SELECT COUNT(*) AS n FROM analyses WHERE ws = ?", list(ws))$n >= FLAME_LIMITS$maxAnalyses)
      api_abort(409, sprintf("You can keep at most %d analyses. Delete one to add another.", FLAME_LIMITS$maxAnalyses))
    id <- switch(type,
      tf = , kinase = {
        g <- .analysis_genes(ws, b)
        taxid <- as.integer(g$taxid)
        # Kinases: KEA3 (default) or X2K (kinases upstream of the transcription factors of the list).
        # Transcription factors: ChEA3 for human lists, RcisTarget (motif enrichment) for fly lists.
        # (a TF method left out or not one of these follows the list's organism, as before methods existed)
        method <- tolower(as.character(b$method %||% ""))[1]
        if (type == "kinase" && !nzchar(method)) method <- "kea3"
        if (type == "kinase" && !method %in% c("kea3", "x2k")) api_abort(400, "method must be kea3 or x2k.")
        if (type == "tf" && !method %in% c("chea3", "rcistarget")) method <- if (taxid %in% cistarget_organisms()) "rcistarget" else "chea3"
        if (method == "rcistarget") {
          if (!taxid %in% cistarget_organisms())
            api_abort(400, "RcisTarget in Flame covers Drosophila melanogaster lists. For a human list use ChEA3.")
          submit_task(ws, type, "cistarget_tfs", list(genes = g$ids, taxid = taxid), paste("Transcription factors (RcisTarget) of", g$name),
                      b$listId, list(method = "rcistarget", taxid = taxid))
        } else if (!identical(taxid, 9606L)) {
          api_abort(400, if (type == "tf" && taxid %in% cistarget_organisms())
            "ChEA3 uses human gene symbols. For a fly list choose RcisTarget, or map the list to human orthologs first."
            else "Regulator analysis uses human gene symbols; convert or map orthologs to human first.")
        } else if (method == "x2k") {
          submit_task(ws, type, "x2k_kinases", list(genes = g$ids), paste("Kinases (X2K) of", g$name), b$listId, list(method = "x2k"))
        } else {
          label <- paste(if (type == "tf") "Transcription factors" else "Kinases", "of", g$name)
          submit_task(ws, type, "upstream_regulators", list(genes = g$ids, kind = type), label, b$listId)
        }
      },
      drugs = {
        up <- if (nzchar(as.character(b$upListId %||% ""))) .analysis_genes(ws, list(listId = b$upListId)) else NULL
        down <- if (nzchar(as.character(b$downListId %||% ""))) .analysis_genes(ws, list(listId = b$downListId)) else NULL
        if (is.null(up) && is.null(down)) api_abort(400, "Choose a list of up- and/or down-regulated genes.")
        if (any(vapply(list(up, down), function(x) !is.null(x) && !identical(as.integer(x$taxid), 9606L), logical(1))))
          api_abort(400, "Drug signatures (LINCS L1000) are human; map orthologs to human first.")
        label <- paste0(if (identical(b$kind, "crispr")) "CRISPR knock-outs" else "Drugs", " for ",
                        paste(c(if (!is.null(up)) paste(up$name, "(up)"), if (!is.null(down)) paste(down$name, "(down)")), collapse = " / "))
        submit_task(ws, type, "drug_connectivity", list(up = up$ids %||% character(0), down = down$ids %||% character(0),
                                                         kind = if (identical(b$kind, "crispr")) "crispr" else "chemical"),
                    label, as.character(b$upListId %||% b$downListId %||% ""),
                    list(kind = if (identical(b$kind, "crispr")) "crispr" else "chemical", upList = up$name, downList = down$name))
      },
      modules = {
        g <- .analysis_genes(ws, b)
        if (length(g$ids) > 500) api_abort(400, "STRING networks are limited to 500 proteins.")
        score <- suppressWarnings(as.integer(b$score %||% 700L)[1])
        if (is.na(score) || !score %in% c(150L, 400L, 700L, 900L)) api_abort(400, "score must be 150, 400, 700 or 900.")
        nt <- if (identical(b$networkType, "physical")) "physical" else "functional"
        label <- paste("Network modules of", g$name)
        submit_task(ws, type, "ppi_modules", list(ids = g$ids, taxid = g$taxid, score = score, networkType = nt), label, b$listId,
                    list(score = score, networkType = nt))
      },
      robustness = {
        g <- .analysis_genes(ws, b)
        if (is.null(MSIGDB_SPECIES[[as.character(g$taxid)]])) api_abort(400, "Robustness checks use MSigDB gene sets, available for the main model organisms.")
        # MSigDB has no current KEGG sets, so KEGG is left out of the label. It still goes to the worker, which notes it was not tested.
        asked <- as.character(unlist(b$sources %||% c("GO:BP", "REAC")))
        src <- setdiff(intersect(asked, names(TOOLS[[ToolId$CLUSTERPROFILER]]$datasourceCodes)), "KEGG")
        if (!length(src) && "KEGG" %in% asked) api_abort(400, "Robustness checks cannot use KEGG, because MSigDB has no current KEGG sets. Choose GO, Reactome or another source.")
        if (!length(src)) src <- c("GO:BP", "REAC")
        label <- paste0("Robustness of ", g$name, " (", paste(src, collapse = ", "), ")")
        # The same background as the enrichment it checks, unless the request names one.
        bg <- robustness_background(ws, g$row, b$backgroundListId)
        args <- list(ids = g$ids, taxid = g$taxid, sources = c(src, intersect("KEGG", asked)))
        if (!is.null(bg$row)) args <- c(args, list(background = as.character(unlist(from_json(bg$row$ids_json))), backgroundName = bg$row$name))
        submit_task(ws, type, "enrichment_robustness", args, label, b$listId,
                    list(sources = as.list(src), background = bg$row$name, backgroundOrigin = bg$origin, backgroundRun = bg$run))
      },
      metabolites = {
        text <- paste(as.character(unlist(b$text %||% "")), collapse = "\n")
        check_text_size(text)
        # One per line: names such as "1,3-Bisphospho-D-glycerate" hold commas. A single line may still be comma-separated.
        sep <- if (grepl("[\r\n]", trimws(text))) "[\r\n\t]+" else "[\r\n,;\t]+"
        ids <- unique(trimws(unlist(strsplit(text, sep))))
        ids <- ids[nzchar(ids)]
        if (length(ids) < 3) api_abort(400, "Give at least 3 metabolites.")
        if (length(ids) > 3000) api_abort(400, "At most 3,000 metabolites.")
        taxid <- suppressWarnings(as.integer(b$organismTaxId %||% 9606L)); if (is.na(taxid)) taxid <- 9606L
        # The same threshold rule as the enrichment runs: a value outside (0, 1] becomes 0.05.
        thr <- suppressWarnings(as.numeric(b$threshold %||% 0.05)[1]); if (length(thr) == 0 || is.na(thr) || thr <= 0 || thr > 1) thr <- 0.05
        # The finished analysis becomes a run, so it must fit under the runs cap (with those not yet made runs).
        nRuns <- db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list(ws))$n +
          db_query("SELECT COUNT(*) AS n FROM analyses WHERE ws = ? AND type = 'metabolites' AND run_id IS NULL AND status IN ('running', 'complete')", list(ws))$n
        if (nRuns >= FLAME_LIMITS$maxRuns) api_abort(409, sprintf("A workspace can hold at most %d runs. Remove some runs first.", FLAME_LIMITS$maxRuns))
        label <- paste("Metabolite pathways of", clean_name(b$name %||% "Metabolites", "list name"))
        submit_task(ws, type, "metabolite_enrichment", list(ids = ids, taxid = taxid, threshold = thr),
                    label, NULL, list(name = clean_name(b$name %||% "Metabolites", "list name"), taxid = taxid))
      },
      api_abort(400, "Unknown analysis type."))
    res$status <- 202
    list(id = id, type = type, label = task_state(ws, id, withResult = FALSE)$label)
  })
}

#* Analyses of this workspace, newest first (without results)
#* @get /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    ids <- db_query("SELECT id FROM analyses WHERE ws = ? ORDER BY created DESC", list(ws))$id
    lapply(ids, function(k) {
      st <- task_state(ws, k, withResult = FALSE)
      if (identical(st$type, "metabolites") && identical(st$status, "complete") && is.null(st$runId))
        st <- .finish_metabolites(ws, task_state(ws, k))
      st$result <- NULL
      st
    })
  })
}

#* Background a robustness check of a list uses when none is chosen: that of the list's latest enrichment run, else its
#* measured genes, else the whole genome. origin = run | measured | genome.
#* @get /robustness-background
#* @serializer flamejson
function(req, res, listId = "") {
  api_handle(res, {
    ws <- require_workspace(req)
    bg <- robustness_background(ws, get_list(ws, as.character(listId)[1]))
    list(origin = bg$origin, listId = bg$row$id, name = bg$row$name, size = if (!is.null(bg$row)) length(from_json(bg$row$ids_json)),
         run = bg$run, mixed = bg$mixed %||% list())
  })
}

#* Status and result of an analysis
#* @get /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    st <- task_state(ws, id)
    if (is.null(st)) api_abort(404, "Analysis not found.")
    st <- .finish_metabolites(ws, st)
    if (!is.null(st$runId)) st$result <- NULL
    st
  })
}

#* Rename an analysis. Body: { name } (an empty name goes back to the automatic label).
#* @patch /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    if (is.null(task_state(ws, id, withResult = FALSE))) api_abort(404, "Analysis not found.")
    name <- rename_value(body_of(req), "analysis name")
    db_exec("UPDATE analyses SET name = ? WHERE ws = ? AND id = ?", list(name %||% NA_character_, ws, id))
    # A metabolite analysis that became a run: the run, which is what is opened, compared and saved, takes the title.
    st <- task_state(ws, id, withResult = FALSE)
    if (!is.null(st$runId)) db_exec("UPDATE runs SET name = ? WHERE ws = ? AND id = ?", list(name %||% NA_character_, ws, st$runId))
    st
  })
}

#* Delete an analysis (stops it if it is still running)
#* @delete /<id>
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    t <- .flame_tasks[[id]]
    if (!is.null(t) && identical(t$ws, ws)) { try(mirai::stop_mirai(t$m), silent = TRUE); unlink(t$progress); rm(list = id, envir = .flame_tasks) }
    db_exec("DELETE FROM analyses WHERE ws = ? AND id = ?", list(ws, id))
    list(ok = TRUE)
  })
}

# The stored X2K result of an analysis, or a 4xx error.
.x2k_of <- function(ws, id) {
  st <- task_state(ws, id)
  if (is.null(st)) api_abort(404, "Analysis not found.")
  if (!identical(st$status, "complete")) api_abort(409, "The analysis has not finished.")
  r <- st$result
  if (!identical(st$type, "kinase") || !identical(r$method, "x2k")) api_abort(400, "Only X2K kinase results have a network to export.")
  list(r = r, label = st$label)
}

#* Open an X2K network in Arena3D: transcription factors, connecting proteins, kinases and your genes as layers.
#* Body: { targets?: true } (false leaves out the layer of genes of your list).
#* @post /<id>/arena3d
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    x <- .x2k_of(ws, id)
    body <- tryCatch(arena3d_payload_for_x2k(x$r, withTargets = !isFALSE(b$targets)), error = function(e) api_abort(422, conditionMessage(e)))
    fetch_async(res, quote(arena3d_open(body)), list(body = body))
  })
}

#* Open an X2K network in NORMA, grouped by kind (with Flame's colours), by kinase substrates and by factor targets.
#* Body: { targets?: true }.
#* @post /<id>/norma
#* @serializer flamejson
function(req, res, id) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    x <- .x2k_of(ws, id)
    payload <- tryCatch(norma_payload_for_x2k(x$r, name = x$label %||% "X2K network", withTargets = !isFALSE(b$targets)),
                        error = function(e) api_abort(422, conditionMessage(e)))
    fetch_async(res, quote(list(url = norma_export(payload))), list(payload = payload))
  })
}
