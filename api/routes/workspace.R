# /api/workspace — anonymous workspaces (no login). The id is the only key:
# keep it private; anyone holding the link can open the workspace.


#* Create a new workspace. Returns its id; send it as X-Flame-Workspace.
#* @post /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    # New workspaces per hour per client address (FLAME_WORKSPACE_LIMIT, default 200; 0 = no limit).
    # Same address as the rate limit (X-Forwarded-For only from a trusted proxy).
    check_workspace_quota(req, Sys.getenv("FLAME_WORKSPACE_LIMIT", "200"))
    res$status <- 201
    list(id = create_workspace(), retentionDays = FLAME_LIMITS$retentionDays)
  })
}

#* Workspace summary: lists, runs and custom sources, with how many variant annotations and analyses it holds
#* @get /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    w <- db_query("SELECT created, last_seen, email FROM workspaces WHERE id = ?", list(ws))
    # Counts only (GET /variants and GET /analyses list them): the web app reuses a workspace for an example
    # only when nothing at all is in it, a running analysis included.
    n <- db_query("SELECT (SELECT COUNT(*) FROM variant_analyses WHERE ws = ?1) AS v,
                          (SELECT COUNT(*) FROM analyses WHERE ws = ?1) AS a", list(ws))
    lists <- db_query("SELECT * FROM lists WHERE ws = ? ORDER BY created DESC", list(ws))
    runs <- db_query("SELECT id, ws, seq, display, tool, paradigm, list_id, list_name, bg_list_name, taxid,
                             params_json, status, error, result_count, messages_json, created, finished, name
                      FROM runs WHERE ws = ? ORDER BY seq", list(ws))
    sources <- db_query("SELECT id, name, term_count, created FROM sources WHERE ws = ? ORDER BY created", list(ws))
    list(
      id = ws, created = w$created, expires = w$last_seen + FLAME_LIMITS$retentionDays * 86400,
      hasEmail = !is.na(w$email) && nzchar(w$email),
      lists = lapply(seq_len(nrow(lists)), function(i) list_row_to_obj(lists[i, ])),
      runs = lapply(seq_len(nrow(runs)), function(i) run_row_to_obj(runs[i, ])),
      sources = lapply(seq_len(nrow(sources)), function(i) as.list(sources[i, ])),
      variantCount = as.integer(n$v), analysisCount = as.integer(n$a),
      status = workspace_status(ws)
    )
  })
}

#* Session status only (cheap; polled by the workspace header)
#* @get /status
#* @serializer flamejson
function(req, res) {
  api_handle(res, workspace_status(require_workspace(req)))
}

#* Set or clear the optional notification email (used only to say runs finished)
#* @put /email
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    email <- trimws(as.character(body_of(req)$email %||% "")[1])
    if (nzchar(email) && !grepl("^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$", email, perl = TRUE))
      api_abort(400, "That does not look like an email address.")
    # Addresses are not confirmed, so one client may set only so many an hour. Count only when mail can
    # go out and the address really changes.
    smtp <- nzchar(Sys.getenv("FLAME_SMTP_URL", "")) && nzchar(Sys.getenv("FLAME_SMTP_FROM", ""))
    if (smtp && nzchar(email) && !identical(db_query("SELECT email FROM workspaces WHERE id = ?", list(ws))$email[1], email))
      check_email_quota(req)
    db_exec("UPDATE workspaces SET email = ? WHERE id = ?", list(if (nzchar(email)) email else NA, ws))
    list(ok = TRUE, hasEmail = nzchar(email))
  })
}

#* Clear all lists, runs and sources (the workspace link stays valid)
#* @delete /data
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    for (id in db_query("SELECT id FROM runs WHERE ws = ?", list(ws))$id) cancel_run(ws, id)
    delete_workspace_data(ws, keepWorkspace = TRUE)
    forget_run_cache(ws)
    list(ok = TRUE)
  })
}

#* Delete the workspace and everything in it, permanently
#* @delete /
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    for (id in db_query("SELECT id FROM runs WHERE ws = ?", list(ws))$id) cancel_run(ws, id)
    delete_workspace_data(ws, keepWorkspace = FALSE)
    forget_run_cache(ws)
    list(ok = TRUE)
  })
}

.split_arg <- function(x) {
  v <- trimws(unlist(strsplit(paste(as.character(unlist(x %||% "")), collapse = ","), ",")))
  v[nzchar(v)]
}

# A stored name or label from a session file: cleaned and cut to length, never rejected
# (analysis labels such as "Transcription factors of <list name>" can be up to 200 characters).
.import_label <- function(x, default, maxChars) {
  x <- trimws(gsub("[[:cntrl:]]", "", as.character(x %||% "")[1]))
  if (is.na(x) || !nzchar(x)) x <- default
  substr(x, 1, maxChars)
}

#* Export the workspace as a session file (JSON).
#* Query: parts=lists,sources,runs,variants,analyses (default all); runIds=a,b (default all finished runs);
#*        listIds=..., variantIds=... (default all); prefs (client display settings are added by the web app);
#*        snapshot=1 for a copy kept by the web app to undo with (not a save: the status does not change).
#* @get /export
#* @serializer flamejson
function(req, res, parts = "", runIds = "", listIds = "", variantIds = "", snapshot = "") {
  api_handle(res, {
    ws <- require_workspace(req)
    parts <- .split_arg(parts); if (!length(parts)) parts <- c("lists", "sources", "runs", "variants", "analyses")
    want <- function(p) p %in% parts
    pick <- function(df, ids) { ids <- .split_arg(ids); if (length(ids)) df[df$id %in% ids, , drop = FALSE] else df }
    lists <- if (want("lists")) pick(db_query("SELECT * FROM lists WHERE ws = ? ORDER BY created", list(ws)), listIds) else NULL
    sources <- if (want("sources")) db_query("SELECT name, gmt_json FROM sources WHERE ws = ?", list(ws)) else NULL
    runs <- if (want("runs")) pick(db_query("SELECT * FROM runs WHERE ws = ? AND status = 'complete' ORDER BY seq", list(ws)), runIds) else NULL
    vas <- if (want("variants")) pick(db_query("SELECT * FROM variant_analyses WHERE ws = ? AND status = 'complete' ORDER BY created", list(ws)), variantIds) else NULL
    ans <- if (want("analyses")) db_query("SELECT * FROM analyses WHERE ws = ? AND status = 'complete' AND run_id IS NULL ORDER BY created", list(ws)) else NULL
    # A full export marks the workspace as saved, unless it is only an undo snapshot.
    full <- all(c("lists", "sources", "runs", "variants", "analyses") %in% parts) && !length(.split_arg(runIds)) &&
      !length(.split_arg(listIds)) && !length(.split_arg(variantIds))
    snap <- nzchar(as.character(snapshot %||% "")[1])
    if (full && !snap) db_exec("UPDATE workspaces SET last_export = ?, export_fingerprint = ? WHERE id = ?", list(now_s(), workspace_fingerprint(ws), ws))
    res$setHeader("Content-Disposition", "attachment; filename=\"flame-session.json\"")
    n <- function(df) if (is.null(df)) 0L else nrow(df)
    # A snapshot carries the workspace fingerprint, so the web app can tell whether a failed load changed anything.
    c(if (snap) list(fingerprint = workspace_fingerprint(ws)), list(
      format = "flame-session", version = 2L, flameVersion = as.character(utils::packageVersion("flame")),
      exported = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), complete = full,
      contents = list(lists = n(lists), sources = n(sources), runs = n(runs), variants = n(vas), analyses = n(ans)),
      lists = if (n(lists)) lapply(seq_len(nrow(lists)), function(i) list_row_to_obj(lists[i, ], includeIds = TRUE)) else list(),
      sources = if (n(sources)) lapply(seq_len(nrow(sources)), function(i) list(name = sources$name[i], sets = from_json(sources$gmt_json[i]))) else list(),
      runs = if (n(runs)) lapply(seq_len(nrow(runs)), function(i) {
        r <- runs[i, ]
        c(run_row_to_obj(r), list(output = run_output_to_json(run_output(ws, r$id))))
      }) else list(),
      variants = if (n(vas)) lapply(seq_len(nrow(vas)), function(i) {
        v <- vas[i, ]
        result <- unserialize(v$result_blob[[1]])
        result$variants$impact <- as.character(result$variants$impact)
        list(name = v$name, organismTaxId = v$taxid, inputCount = v$input_count, created = v$created, result = result)
      }) else list(),
      analyses = if (n(ans)) lapply(seq_len(nrow(ans)), function(i) {
        a <- ans[i, ]
        # `label` is the title shown (the user's own, if any), so older versions of Flame load it too.
        list(type = a$type, label = custom_name(a) %||% a$label, autoLabel = a$label, name = custom_name(a),
             created = a$created, meta = from_json(a$meta_json) %||% list(),
             result = jsonlite::fromJSON(a$result_json, simplifyVector = FALSE))
      }) else list()
    ))
  })
}

#* Load a session file into this workspace.
#* Query: mode=add (default) | replace (clears this workspace first);
#*        parts=lists,sources,runs,variants,analyses (default all).
#* @post /import
#* @serializer flamejson
function(req, res, mode = "add", parts = "") {
  api_handle(res, {
    ws <- require_workspace(req)
    # Re-parse without simplification so nested lists keep their shape.
    b <- tryCatch(jsonlite::fromJSON(req$postBody, simplifyVector = FALSE),
                  error = function(e) api_abort(400, "The session file is not valid JSON."))
    if (!identical(b$format, "flame-session")) api_abort(400, "This is not a Flame session file.")
    parts <- .split_arg(parts); if (!length(parts)) parts <- c("lists", "sources", "runs", "variants", "analyses")
    replace <- identical(mode, "replace")
    oldRuns <- if (replace) db_query("SELECT id FROM runs WHERE ws = ?", list(ws))$id else character(0)
    added <- list(lists = 0L, runs = 0L, sources = 0L, variants = 0L, analyses = 0L, skipped = list())
    skip <- function(what, why) added$skipped[[length(added$skipped) + 1]] <<- paste0(what, ": ", why)
    listMap <- list()   # the file's lists (by id and by name) to the lists they became, for their runs
    # Imports keep to the same caps as new work: runs, variant analyses and analyses per workspace,
    # and what one session file can load back.
    maxMB <- round(FLAME_LIMITS$maxSessionBytes / 1024^2)
    bytes <- 0; count <- function(sql) db_query(sql, list(ws))$n
    fits <- function(what, b, n = -Inf, cap = FLAME_LIMITS$maxRuns, kind = "runs") {
      if (n >= cap) { skip(what, sprintf("the workspace already holds %d %s", cap, kind)); return(FALSE) }
      if (bytes + b > FLAME_LIMITS$maxSessionBytes) { skip(what, sprintf("the workspace would hold more than %d MB, the most a session file can load back", maxMB)); return(FALSE) }
      bytes <<- bytes + b; TRUE
    }
    import_all <- function() {   # counts go to `added` above (hence <<-)
      if ("lists" %in% parts) for (l in b$lists %||% list()) {
        nl <- tryCatch({
          create_list(ws, l$name, unlist(l$ids), l$organismTaxId %||% 9606L, l$analyteType %||% "GENE", l$idFormat %||% "USERINPUT",
                      l$meta %||% list(), uniquify = TRUE, scores = if (length(l$scores)) unlist(l$scores) else NULL)
        }, flame_api_error = function(e) { skip(paste("List", substr(as.character(l$name %||% "?"), 1, 60)), conditionMessage(e)); NULL })
        if (!is.null(nl)) added$lists <<- added$lists + 1L
        # A list that was not loaded must not hand its runs to an unrelated list of the same name.
        to <- if (is.null(nl)) list(id = NA_character_, name = paste0(substr(as.character(l$name %||% "List")[1], 1, 60), " (not loaded)"))
              else list(id = nl$id, name = nl$name)
        if (length(l$id)) listMap[[paste0("id:", as.character(l$id)[1])]] <<- to
        k <- paste0("name:", as.character(l$name %||% "")[1])
        if (length(l$name) && (!is.null(nl) || is.null(listMap[[k]]))) listMap[[k]] <<- to
      }
      # Links between lists (their background, the ranked list they come from) follow the new list IDs.
      if ("lists" %in% parts) for (l in b$lists %||% list()) {
        to <- listMap[[paste0("id:", as.character(l$id %||% "")[1])]]$id
        if (is.null(to) || is.na(to)) next
        m <- from_json(db_query("SELECT meta_json FROM lists WHERE id = ?", list(to))$meta_json[1]); if (!is.list(m)) next
        for (k in intersect(c("backgroundListId", "sourceListId"), names(m))) { n <- listMap[[paste0("id:", as.character(m[[k]])[1])]]$id; m[[k]] <- if (is.null(n) || is.na(n)) NULL else n }
        db_exec("UPDATE lists SET meta_json = ? WHERE id = ?", list(to_json(m), to))
      }
      if ("sources" %in% parts) for (s in b$sources %||% list()) {
        sets <- lapply(s$sets, function(x) list(id = x$id, name = x$name, genes = unlist(x$genes)))
        ok <- tryCatch({ save_source(ws, s$name, sets, uniquify = TRUE); TRUE },
                       flame_api_error = function(e) { skip(paste("Source", substr(as.character(s$name %||% "?"), 1, 60)), conditionMessage(e)); FALSE })
        if (ok) added$sources <<- added$sources + 1L
      }
      bytes <<- workspace_bytes(ws)   # with the lists and sources just added
      # Session files carry plain JSON only (never R-serialized data, which is
      # unsafe to deserialize from untrusted input).
      if ("runs" %in% parts) for (r in b$runs %||% list()) {
        what <- paste("Run", substr(as.character(r$title %||% r$id %||% "?"), 1, 60))
        out <- tryCatch(run_output_from_json(r$output), error = function(e) NULL)
        if (is.null(out)) { skip(what, "results could not be read"); next }
        # Measured as workspace_bytes() measures runs: the JSON they export to.
        if (!fits(what, nchar(to_json(run_output_to_json(out)), type = "bytes"), count("SELECT COUNT(*) AS n FROM runs WHERE ws = ?"))) next
        import_completed_run(ws, r, out, listMap)
        added$runs <<- added$runs + 1L
      }
      if ("variants" %in% parts) for (v in b$variants %||% list()) {
        result <- tryCatch(variant_result_from_json(v$result), error = function(e) NULL)
        what <- paste("Variant analysis", substr(as.character(v$name %||% "?"), 1, 60))
        if (is.null(result)) { skip(what, "could not be read"); next }
        blob <- serialize(result, NULL)
        if (!fits(what, length(blob), count("SELECT COUNT(*) AS n FROM variant_analyses WHERE ws = ?"), FLAME_LIMITS$maxVariantAnalyses, "variant analyses")) next
        db_exec("INSERT INTO variant_analyses (id, ws, name, taxid, status, input_count, result_blob, created, finished)
                 VALUES (?, ?, ?, ?, 'complete', ?, ?, ?, ?)",
                list(new_object_id(), ws, .import_label(v$name, "Imported analysis", 80), result$organismTaxId,
                     result$inputCount, list(blob), now_s(), now_s()))
        added$variants <<- added$variants + 1L
      }
      # Analyses: plain JSON results of a known type, re-encoded before storing.
      if ("analyses" %in% parts) for (a in b$analyses %||% list()) {
        type <- as.character(a$type %||% "")[1]
        if (!type %in% c("tf", "kinase", "drugs", "modules", "robustness") || !is.list(a$result)) {
          skip(paste("Analysis", substr(as.character(a$label %||% "?"), 1, 60)), "could not be read"); next
        }
        json <- .task_json(a$result)
        if (!fits(paste("Analysis", substr(as.character(a$label %||% "?"), 1, 60)), nchar(json, type = "bytes"),
                  count("SELECT COUNT(*) AS n FROM analyses WHERE ws = ?"), FLAME_LIMITS$maxAnalyses, "analyses")) next
        nm <- .import_label(a$name, "", FLAME_LIMITS$maxNameChars)
        db_exec("INSERT INTO analyses (id, ws, type, label, name, status, result_json, meta_json, created, finished) VALUES (?, ?, ?, ?, ?, 'complete', ?, ?, ?, ?)",
                list(new_object_id(), ws, type, .import_label(a$autoLabel %||% a$label, type, 200), if (nzchar(nm)) nm else NA_character_, json,
                     .task_json(if (is.list(a$meta)) a$meta else list()), now_s(), now_s()))
        added$analyses <<- added$analyses + 1L
      }
    }
    # Replace in one transaction: if the import fails part way, the old contents stay.
    if (replace) {
      DBI::dbWithTransaction(db(), { delete_workspace_data(ws, keepWorkspace = TRUE, stopTasks = FALSE); import_all() })
      stop_workspace_tasks(ws)   # only after the commit, like the runs: a rollback keeps running analyses alive
      for (id in oldRuns) cancel_run(ws, id)
      forget_run_cache(ws)
    } else import_all()
    added
  })
}
