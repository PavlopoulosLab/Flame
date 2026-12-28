# =============================================================================
# API helpers: workspace store (SQLite), limits, errors, JSON.
# Sourced into the global environment by api/run.R before routers are built.
# All SQL is parameterised (never paste user input into SQL).
# =============================================================================

FLAME_LIMITS <- list(
  maxLists        = as.integer(Sys.getenv("FLAME_MAX_LISTS", "30")),
  maxIdsPerList   = MAX_LIST_IDS,           # FLAME_MAX_IDS
  maxRankedIds    = MAX_RANKED_IDS,         # FLAME_MAX_RANKED_IDS
  maxRuns         = as.integer(Sys.getenv("FLAME_MAX_RUNS", "60")),
  maxVariantAnalyses = as.integer(Sys.getenv("FLAME_MAX_VARIANT_ANALYSES", "30")),   # per workspace
  maxAnalyses     = as.integer(Sys.getenv("FLAME_MAX_ANALYSES", "50")),   # regulators, drugs, modules, ... per workspace
  maxActiveJobs   = as.integer(Sys.getenv("FLAME_MAX_ACTIVE_JOBS", "20")),   # queued + running, per workspace
  maxTextBytes    = 1024L * 1024L,          # 1 MB pasted/uploaded text
  maxNameChars    = 80L,
  retentionDays   = as.numeric(Sys.getenv("FLAME_RETENTION_DAYS", "30")),
  maxSources      = 5L,
  maxGmtTerms     = 20000L,
  maxSessionBytes = as.numeric(Sys.getenv("FLAME_MAX_SESSION_MB", "25")) * 1024^2
)

# ---- Errors -----------------------------------------------------------------

api_abort <- function(status, message) {
  cond <- structure(class = c("flame_api_error", "error", "condition"),
                    list(message = message, status = status, call = NULL))
  stop(cond)
}

#' Wrap a route body: converts flame_api_error to a JSON error with status;
#' other errors become 500 without leaking internals.
api_handle <- function(res, expr) {
  tryCatch(expr,
    flame_api_error = function(e) {
      res$status <- e$status
      list(error = e$message)
    },
    error = function(e) {
      message("[api] internal error: ", conditionMessage(e))
      res$status <- 500
      list(error = "Internal error. Please try again; if it persists, report an issue.")
    })
}

# ---- Small utilities --------------------------------------------------------

now_s <- function() as.numeric(Sys.time())
to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
from_json <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) NULL else jsonlite::fromJSON(x, simplifyVector = TRUE)

new_workspace_id <- function() paste(as.character(sodium::random(16)), collapse = "")
valid_workspace_id <- function(x) is.character(x) && length(x) == 1 && grepl("^[0-9a-f]{32}$", x)
new_object_id <- function() paste(as.character(sodium::random(8)), collapse = "")

#' Clean a user-supplied display name (list/run/source names)
clean_name <- function(x, field = "name") {
  x <- as.character(x %||% "")[1]
  x <- trimws(gsub("[[:cntrl:]]", "", x))
  if (!nzchar(x)) api_abort(400, paste0("A ", field, " is required."))
  if (nchar(x) > FLAME_LIMITS$maxNameChars)
    api_abort(400, sprintf("The %s must be at most %d characters.", field, FLAME_LIMITS$maxNameChars))
  x
}

#' Clean analyte IDs: strip, de-duplicate (case-insensitive), validate charset
clean_ids <- function(ids, background = FALSE) {
  ids <- trimws(as.character(unlist(ids)))
  ids <- ids[nzchar(ids) & !is.na(ids)]
  ids <- ids[grepl("^[A-Za-z0-9_.:\\-]+$", ids)]
  ids <- ids[!duplicated(tolower(ids))]
  if (length(ids) == 0) api_abort(400, "No valid IDs were found.")
  # A background (all genes an experiment measured) may be as long as a ranked list.
  if (background && length(ids) > FLAME_LIMITS$maxRankedIds)
    api_abort(400, sprintf("A background list can contain at most %s IDs (got %s).",
                           format(FLAME_LIMITS$maxRankedIds, big.mark = ","), format(length(ids), big.mark = ",")))
  if (!background && length(ids) > FLAME_LIMITS$maxIdsPerList)
    api_abort(400, sprintf("A list can contain at most %s IDs (got %s). Lists with scores (ranked lists) can hold up to %s.",
                           format(FLAME_LIMITS$maxIdsPerList, big.mark = ","), format(length(ids), big.mark = ","),
                           format(FLAME_LIMITS$maxRankedIds, big.mark = ",")))
  ids
}

check_text_size <- function(text) {
  if (!is.null(text) && nchar(text, type = "bytes") > FLAME_LIMITS$maxTextBytes)
    api_abort(413, "Input is larger than the 1 MB limit.")
  invisible(TRUE)
}

# ---- Database ---------------------------------------------------------------

.flame_db <- new.env()

db <- function() {
  con <- .flame_db$con
  if (is.null(con) || !DBI::dbIsValid(con)) {
    path <- Sys.getenv("FLAME_DB", file.path(FLAME_ROOT, "api", "data", "flame.sqlite"))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    schema <- readLines(file.path(FLAME_ROOT, "api", "schema.sql"), warn = FALSE)
    stmts <- strsplit(paste(schema[!grepl("^\\s*--", schema)], collapse = "\n"), ";")[[1]]
    for (s in stmts) if (nzchar(trimws(s))) DBI::dbExecute(con, s)
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
    # Migrations for databases created by earlier versions.
    if (!"scores_json" %in% DBI::dbListFields(con, "lists")) {
      DBI::dbExecute(con, "ALTER TABLE lists ADD COLUMN scores_json TEXT")
    }
    wsFields <- DBI::dbListFields(con, "workspaces")
    if (!"last_export" %in% wsFields) DBI::dbExecute(con, "ALTER TABLE workspaces ADD COLUMN last_export REAL")
    if (!"export_fingerprint" %in% wsFields) DBI::dbExecute(con, "ALTER TABLE workspaces ADD COLUMN export_fingerprint TEXT")
    for (tbl in c("runs", "analyses"))   # the user's own titles
      if (!"name" %in% DBI::dbListFields(con, tbl)) DBI::dbExecute(con, paste("ALTER TABLE", tbl, "ADD COLUMN name TEXT"))
    .flame_db$con <- con
  }
  con
}

db_query <- function(sql, params = list()) DBI::dbGetQuery(db(), sql, params = params)
db_exec <- function(sql, params = list()) DBI::dbExecute(db(), sql, params = params)

# ---- Workspaces -------------------------------------------------------------

# Per-address counters for the current hour: new workspaces and notification addresses (shared by /api and /api/v1).
.flame_ws_creations <- new.env()

# The client address for the rate limits. X-Forwarded-For is set by whoever sends the
# request, so it is only used when the request comes from the reverse proxy on this
# machine (or FLAME_TRUST_PROXY=1), and then its last entry, the one the proxy added.
# Defined here so the route files see it too (plumber.R's router has its own environment).
client_address <- function(req) {
  remote <- req$REMOTE_ADDR %||% "local"
  xff <- req$HTTP_X_FORWARDED_FOR %||% ""
  trusted <- remote %in% c("127.0.0.1", "::1", "::ffff:127.0.0.1") || identical(Sys.getenv("FLAME_TRUST_PROXY"), "1")
  if (!trusted || !nzchar(xff)) return(paste0("ip:", remote))
  hops <- trimws(strsplit(xff, ",")[[1]])
  paste0("ip:", utils::tail(hops[nzchar(hops)], 1) %||% remote)
}

# Counts one more request of this kind from the client's address and returns the count for this hour.
# Counters live for one hour, so no client can reset the others' counters by flooding the table.
count_this_hour <- function(req, kind = "") {
  key <- paste0(kind, client_address(req))
  hour <- floor(now_s() / 3600)
  if (!identical(.flame_ws_creations$.hour, hour)) {
    rm(list = ls(.flame_ws_creations, all.names = TRUE), envir = .flame_ws_creations); .flame_ws_creations$.hour <- hour
  }
  n <- (.flame_ws_creations[[key]] %||% 0) + 1
  .flame_ws_creations[[key]] <- n
  n
}

# New workspaces per hour per client address (`limit` from FLAME_WORKSPACE_LIMIT, default 200; 0 = no limit).
# 200 an hour stops scripts, yet lets a class behind one university address try the examples.
# Every route that creates a workspace calls it (POST /workspace and the legacy entry points).
check_workspace_quota <- function(req, limit) {
  limit <- suppressWarnings(as.numeric(limit)[1]); if (length(limit) == 0 || is.na(limit)) limit <- 200
  if (limit > 0 && count_this_hour(req) > limit)
    api_abort(429, "Too many new workspaces from this address in the last hour. Please reuse your workspace link or try again later.")
  invisible(TRUE)
}

# Notification address changes per hour per client address: FLAME_WORKSPACE_LIMIT when it is set, so every
# workspace a network may create can get its address; 30 when it is not (each address is a possible email).
check_email_quota <- function(req) {
  limit <- suppressWarnings(as.numeric(Sys.getenv("FLAME_WORKSPACE_LIMIT", "30"))[1]); if (is.na(limit)) limit <- 30
  if (limit > 0 && count_this_hour(req, "email ") > limit)
    api_abort(429, "Too many email changes from this network in the last hour. Please try again later.")
  invisible(TRUE)
}

# Results emails sent per recipient, so one address gets at most 3 an hour and 10 a day,
# however many workspaces name it. Call it just before sending: it records the send.
.flame_mail_log <- new.env()
email_notice_allowed <- function(email, now = now_s()) {
  for (k in ls(.flame_mail_log)) if (max(.flame_mail_log[[k]]) < now - 86400) rm(list = k, envir = .flame_mail_log)
  key <- tolower(trimws(email))
  sent <- .flame_mail_log[[key]] %||% numeric(0)
  sent <- sent[sent >= now - 86400]
  if (length(sent) >= 10 || sum(sent >= now - 3600) >= 3) return(FALSE)
  .flame_mail_log[[key]] <- c(sent, now)
  TRUE
}

create_workspace <- function() {
  id <- new_workspace_id()
  db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, ?, ?)", list(id, now_s(), now_s()))
  id
}

#' Resolve the workspace from the X-Flame-Workspace header (404 if unknown/expired)
require_workspace <- function(req) {
  id <- req$HTTP_X_FLAME_WORKSPACE %||% ""
  if (!valid_workspace_id(id)) api_abort(401, "Missing or invalid workspace link.")
  row <- db_query("SELECT id FROM workspaces WHERE id = ?", list(id))
  if (nrow(row) == 0) api_abort(404, "This workspace does not exist or has expired.")
  db_exec("UPDATE workspaces SET last_seen = ? WHERE id = ?", list(now_s(), id))
  id
}

#' A short hash of what the workspace holds (lists, runs, sources, variant
#' analyses). Saved with each export, so the status can say whether anything
#' changed since the last save. Lists count by content (an edit can keep the length), and
#' runs by when they were made (a removed run's id comes back for the next run).
workspace_fingerprint <- function(ws) {
  # The user's own title joins a row only when set, so rows that were never renamed hash exactly as they did
  # before titles existed and workspaces saved then do not turn "changed" (zero rows still give one line).
  named <- function(base, nm) paste0(base, ifelse(nzchar(nm), paste0(" ", nm), ""))
  parts <- c(
    with(db_query("SELECT id, name, ids_json, COALESCE(scores_json, '') AS sc FROM lists WHERE ws = ? ORDER BY id", list(ws)),
         paste("L", id, name, ids_json, sc)),
    with(db_query("SELECT id, status, created, finished, list_name, params_json, COALESCE(name, '') AS nm FROM runs WHERE ws = ? ORDER BY id", list(ws)),
         named(paste("R", id, status, created, finished, list_name, params_json), nm)),
    with(db_query("SELECT id, name FROM sources WHERE ws = ? ORDER BY id", list(ws)), paste("S", id, name)),
    with(db_query("SELECT id, name, status, created FROM variant_analyses WHERE ws = ? ORDER BY id", list(ws)), paste("V", id, name, status, created)),
    with(db_query("SELECT id, label, status, created, COALESCE(name, '') AS nm FROM analyses WHERE ws = ? ORDER BY id", list(ws)), named(paste("A", id, label, status, created), nm))
  )
  substr(sodium::bin2hex(sodium::sha256(charToRaw(enc2utf8(paste(parts, collapse = "\n"))))), 1, 16)
}

.run_json_bytes <- new.env()

#' About how many bytes the workspace takes in a session file. Runs are measured as the JSON
#' they export to (1.3-1.6x their stored size), once per finished run.
workspace_bytes <- function(ws) {
  other <- db_query("SELECT
      COALESCE((SELECT SUM(LENGTH(ids_json) + COALESCE(LENGTH(scores_json), 0)) FROM lists WHERE ws = ?1), 0) +
      COALESCE((SELECT SUM(LENGTH(gmt_json)) FROM sources WHERE ws = ?1), 0) +
      COALESCE((SELECT SUM(COALESCE(LENGTH(result_blob), 0)) FROM variant_analyses WHERE ws = ?1), 0) +
      COALESCE((SELECT SUM(COALESCE(LENGTH(result_json), 0)) FROM analyses WHERE ws = ?1), 0) AS b", list(ws))$b
  runs <- db_query("SELECT id, finished FROM runs WHERE ws = ? AND status = 'complete'", list(ws))
  rb <- vapply(seq_len(nrow(runs)), function(i) {
    key <- paste(ws, runs$id[i], runs$finished[i])
    hit <- .run_json_bytes[[key]]
    if (is.null(hit)) {
      blob <- db_query("SELECT result_blob FROM runs WHERE ws = ? AND id = ?", list(ws, runs$id[i]))$result_blob[[1]]
      hit <- if (is.null(blob) || !length(blob)) 0 else
        tryCatch(as.numeric(nchar(to_json(run_output_to_json(unserialize(blob))), type = "bytes")), error = function(e) 1.6 * length(blob))
      if (length(ls(.run_json_bytes)) > 5000) rm(list = ls(.run_json_bytes), envir = .run_json_bytes)
      .run_json_bytes[[key]] <- hit
    }
    hit
  }, numeric(1))
  as.numeric(other) + sum(rb)
}

#' Session status for the workspace header and the Session dialog
workspace_status <- function(ws) {
  w <- db_query("SELECT created, last_seen, last_export, export_fingerprint FROM workspaces WHERE id = ?", list(ws))
  runs <- db_query("SELECT status, COUNT(*) AS n FROM runs WHERE ws = ? GROUP BY status", list(ws))
  va <- db_query("SELECT status, COUNT(*) AS n FROM variant_analyses WHERE ws = ? GROUP BY status", list(ws))
  an <- db_query("SELECT status, COUNT(*) AS n FROM analyses WHERE ws = ? GROUP BY status", list(ws))
  cnt <- function(df, st) sum(df$n[df$status %in% st])
  bytes <- workspace_bytes(ws)
  fp <- workspace_fingerprint(ws)
  lastExport <- if (is.na(w$last_export)) NULL else w$last_export
  nLists <- db_query("SELECT COUNT(*) AS n FROM lists WHERE ws = ?", list(ws))$n
  nSources <- db_query("SELECT COUNT(*) AS n FROM sources WHERE ws = ?", list(ws))$n
  empty <- nLists + sum(runs$n) + nSources + sum(va$n) + sum(an$n) == 0
  list(
    created = w$created, lastActive = w$last_seen, expires = w$last_seen + FLAME_LIMITS$retentionDays * 86400,
    retentionDays = FLAME_LIMITS$retentionDays, lastSaved = lastExport,
    state = if (empty) "empty" else if (is.null(lastExport)) "unsaved" else if (identical(fp, w$export_fingerprint)) "saved" else "changed",
    counts = list(lists = nLists, maxLists = FLAME_LIMITS$maxLists, sources = nSources,
                  runsComplete = cnt(runs, "complete"), runsActive = cnt(runs, c("queued", "running")), runsFailed = cnt(runs, "error"),
                  variantAnalyses = sum(va$n), variantActive = cnt(va, c("queued", "running")),
                  analyses = sum(an$n), analysesActive = cnt(an, "running")),
    storageBytes = as.numeric(bytes), maxSessionBytes = FLAME_LIMITS$maxSessionBytes,
    fingerprint = fp   # the web app compares it with an undo snapshot's, to tell whether a failed load changed anything
  )
}

# stopTasks = FALSE inside a transaction: stopped workers cannot be rolled back, so the caller stops them after the commit.
delete_workspace_data <- function(ws, keepWorkspace = TRUE, stopTasks = TRUE) {
  db_exec("DELETE FROM runs WHERE ws = ?", list(ws))
  db_exec("DELETE FROM lists WHERE ws = ?", list(ws))
  db_exec("DELETE FROM sources WHERE ws = ?", list(ws))
  db_exec("DELETE FROM variant_analyses WHERE ws = ?", list(ws))
  if (stopTasks) stop_workspace_tasks(ws)
  db_exec("DELETE FROM analyses WHERE ws = ?", list(ws))
  if (!keepWorkspace) db_exec("DELETE FROM workspaces WHERE id = ?", list(ws))
  invisible(TRUE)
}

# Stops the workspace's analyses, and its runs and variant analyses too, so they free their workers.
stop_workspace_tasks <- function(ws) {
  for (k in ls(.flame_tasks)) if (identical(.flame_tasks[[k]]$ws, ws)) {
    try(mirai::stop_mirai(.flame_tasks[[k]]$m), silent = TRUE); rm(list = k, envir = .flame_tasks)
  }
  for (k in ls(.flame_jobs)) if (identical(.flame_jobs[[k]]$ws, ws)) {
    try(mirai::stop_mirai(.flame_jobs[[k]]$m), silent = TRUE); unlink(.flame_jobs[[k]]$progress); rm(list = k, envir = .flame_jobs)
  }
  invisible(TRUE)
}

purge_expired_workspaces <- function() {
  cutoff <- now_s() - FLAME_LIMITS$retentionDays * 86400
  old <- db_query("SELECT id FROM workspaces WHERE last_seen < ?", list(cutoff))
  for (id in old$id) delete_workspace_data(id, keepWorkspace = FALSE)
  if (nrow(old) > 0) message("[api] purged ", nrow(old), " expired workspaces")
  invisible(nrow(old))
}

# ---- Lists ------------------------------------------------------------------

list_row_to_obj <- function(r, includeIds = FALSE) {
  ids <- from_json(r$ids_json)
  org <- ORGANISMS[ORGANISMS$taxid == r$taxid, , drop = FALSE]
  ranked <- !is.null(r$scores_json) && !is.na(r$scores_json) && nzchar(r$scores_json)
  out <- list(
    id = r$id, name = r$name, analyteType = r$analyte, organismTaxId = r$taxid, ranked = ranked,
    organismName = if (nrow(org) > 0) as.character(org$print_name[1]) else as.character(r$taxid),
    idFormat = r$id_format, size = length(ids), created = r$created,
    meta = from_json(r$meta_json) %||% list()
  )
  if (includeIds) {
    out$ids <- as.list(ids)
    if (ranked) out$scores <- as.list(from_json(r$scores_json))
  }
  out
}

get_list <- function(ws, idOrName) {
  r <- db_query("SELECT * FROM lists WHERE ws = ? AND (id = ? OR name = ?)", list(ws, idOrName, idOrName))
  if (nrow(r) == 0) api_abort(404, "List not found.")
  r[1, ]
}

#' Plain list record used by core functions (name, ids, organismTaxId, ...)
list_core <- function(r) {
  scores <- if (!is.null(r$scores_json) && !is.na(r$scores_json) && nzchar(r$scores_json)) from_json(r$scores_json) else NULL
  list(name = r$name, ids = from_json(r$ids_json), scores = scores, organismTaxId = r$taxid,
       analyteType = r$analyte, idFormat = r$id_format)
}

#' Fingerprint of a list's contents (IDs, scores and the background list's IDs), so a run is
#' only reused for exactly the same input, not for a list edited or replaced under the same name.
list_content_hash <- function(r, bg = NULL) {
  sc <- r$scores_json; if (is.null(sc) || is.na(sc)) sc <- ""
  x <- paste(r$ids_json, sc, if (is.null(bg)) "" else bg$ids_json, sep = "\n")
  substr(sodium::bin2hex(sodium::sha256(charToRaw(enc2utf8(x)))), 1, 16)
}

unique_list_name <- function(ws, base) {
  existing <- db_query("SELECT name FROM lists WHERE ws = ?", list(ws))$name
  if (!base %in% existing) return(base)
  i <- 2L
  while (paste0(base, " (", i, ")") %in% existing) i <- i + 1L
  paste0(base, " (", i, ")")
}

# ---- Measured genes of an experiment as the background of its lists -----------
# A list picked from a table of measured genes (volcano plot, 2D plot, expression matrix, ranked list) is tested
# against those genes: against the whole genome, genes that are merely expressed in the sample look enriched.
MEASURED_MIN_GENES <- 2000L   # a shorter table may be a filtered one (e.g. only the significant genes)
MEASURED_MIN_RATIO <- 2       # the table holds at least this many times the genes of the list

.is_background_meta <- function(json) identical(as.character(tryCatch(from_json(json)$role, error = function(e) NULL) %||% "")[1], "background")

#' Why `measured` cannot be the background of `ids`, or NULL when it can.
measured_background_problem <- function(ids, measured) {
  m <- length(measured); have <- mean(tolower(ids) %in% tolower(measured))
  if (m < MEASURED_MIN_GENES) return(sprintf("The table has only %s genes, so it may be a filtered one.", format(m, big.mark = ",")))
  if (m < MEASURED_MIN_RATIO * length(ids)) return("The list holds more than half of the genes of the table, so the table is probably a filtered one.")
  if (have < 0.9) return("Some genes of the list are not in the table.")
  NULL
}

#' ID of the background list with these genes: the one already kept for the same genes and organism, else a new one.
measured_background <- function(ws, measured, taxid, idFormat, name) {
  ids <- clean_ids(measured, background = TRUE); key <- sort(tolower(ids))
  rows <- db_query("SELECT id, ids_json, meta_json FROM lists WHERE ws = ? AND taxid = ?", list(ws, as.integer(taxid)))
  for (i in seq_len(nrow(rows))) if (.is_background_meta(rows$meta_json[i]) && identical(sort(tolower(from_json(rows$ids_json[i]))), key)) return(rows$id[i])
  create_list(ws, substr(paste0("Measured genes: ", name), 1, 80), ids, taxid, "GENE", idFormat, list(source = "measured", role = "background"), uniquify = TRUE)$id
}

create_list <- function(ws, name, ids, taxid = 9606L, analyte = "GENE",
                        idFormat = "USERINPUT", meta = list(), uniquify = FALSE, scores = NULL) {
  name <- clean_name(name, "list name")
  if (!is.null(scores)) {
    # Ranked list: keep ID/score pairs aligned; duplicates keep the first score.
    ids <- trimws(as.character(unlist(ids)))
    scores <- suppressWarnings(as.numeric(unlist(scores)))
    if (length(scores) != length(ids)) api_abort(400, "A ranked list needs one score per ID.")
    ok <- nzchar(ids) & !is.na(ids) & grepl("^[A-Za-z0-9_.:\\-]+$", ids) & is.finite(scores)
    ids <- ids[ok]; scores <- scores[ok]
    keep <- !duplicated(tolower(ids))
    ids <- ids[keep]; scores <- scores[keep]
    if (length(ids) < 15) api_abort(400, "A ranked list needs at least 15 IDs with numeric scores.")
    if (length(ids) > FLAME_LIMITS$maxRankedIds)
      api_abort(400, sprintf("A ranked list can contain at most %s IDs (got %s).", format(FLAME_LIMITS$maxRankedIds, big.mark = ","), format(length(ids), big.mark = ",")))
  } else {
    ids <- clean_ids(ids, background = identical(as.character(meta$role %||% "")[1], "background"))
  }
  # Backgrounds are counted apart, so the one Flame keeps for a table does not take the place of a list to analyse.
  isBg <- identical(as.character(meta$role %||% "")[1], "background")
  n <- sum(vapply(db_query("SELECT meta_json FROM lists WHERE ws = ?", list(ws))$meta_json, .is_background_meta, TRUE) == isBg)
  if (FLAME_LIMITS$maxLists > 0 && n >= FLAME_LIMITS$maxLists)
    api_abort(409, sprintf("You can keep at most %d lists. Delete a list to add another.", FLAME_LIMITS$maxLists))
  if (uniquify) name <- unique_list_name(ws, name)
  if (nrow(db_query("SELECT 1 FROM lists WHERE ws = ? AND name = ?", list(ws, name))) > 0)
    api_abort(409, sprintf("A list named \"%s\" already exists.", name))
  taxid <- suppressWarnings(as.integer(taxid))
  if (is.na(taxid) || !(taxid %in% ORGANISMS$taxid)) api_abort(400, "Unknown organism.")
  idFormat <- normalizeWorkspaceIdFormat(idFormat %||% "USERINPUT")
  id <- new_object_id()
  db_exec("INSERT INTO lists (id, ws, name, analyte, taxid, id_format, ids_json, scores_json, meta_json, created)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    list(id, ws, name, normalizeAnalyteType(analyte), taxid, idFormat,
         to_json(ids), if (is.null(scores)) NA_character_ else to_json(scores), to_json(meta), now_s()))
  list_row_to_obj(db_query("SELECT * FROM lists WHERE id = ?", list(id))[1, ])
}

# ---- Runs -------------------------------------------------------------------

#' Stored run parameters, with `datasources` always a list: read back from JSON, a run with one
#' annotation source (every custom-GMT run, for instance) would otherwise send it as a bare string.
.run_params <- function(json) {
  p <- from_json(json)
  if (is.list(p) && !is.null(p$datasources)) p$datasources <- as.list(as.character(unlist(p$datasources)))
  p
}

#' A run's automatic title, e.g. "g:Profiler (3)" or "clusterProfiler GSEA (2)".
run_auto_title <- function(r) paste0(r$tool, if (identical(r$paradigm, "GSEA")) " GSEA" else "", " (", r$display, ")")

#' The user's own title of a run or analysis (the `name` column), or NULL when there is none.
custom_name <- function(r) {
  x <- r[["name"]]
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) NULL else as.character(x[1])
}

#' A new title from a request body: NULL (back to the automatic one) for a missing or blank name.
rename_value <- function(b, field = "name") {
  if (!"name" %in% names(b)) api_abort(400, "Send a name (an empty name goes back to the automatic one).")
  x <- if (is.null(b$name)) "" else trimws(gsub("[[:cntrl:]]", "", as.character(b$name)[1]))
  if (is.na(x) || !nzchar(x)) NULL else clean_name(x, field)
}

run_row_to_obj <- function(r) {
  org <- ORGANISMS[ORGANISMS$taxid == r$taxid, , drop = FALSE]
  auto <- run_auto_title(r)
  list(
    id = r$id, tool = r$tool, toolKey = getWorkspaceToolKeyById(r$tool) %||% tolower(r$tool),
    displayNumber = r$display, paradigm = r$paradigm,
    title = custom_name(r) %||% auto, autoTitle = auto, name = custom_name(r),
    listId = r$list_id, listName = r$list_name, backgroundList = if (is.na(r$bg_list_name)) NULL else r$bg_list_name,
    organismTaxId = r$taxid,
    organismName = if (nrow(org) > 0) as.character(org$print_name[1]) else as.character(r$taxid),
    params = .run_params(r$params_json),
    status = r$status, error = if (is.na(r$error)) NULL else r$error,
    resultCount = if (is.na(r$result_count)) NULL else r$result_count,
    messages = as.list(from_json(r$messages_json) %||% character(0)),
    created = r$created, finished = if (is.na(r$finished)) NULL else r$finished,
    progress = if (r$status %in% c("queued", "running") && exists("job_progress")) job_progress(r$ws, r$id) else NULL
  )
}

get_run_row <- function(ws, runId) {
  r <- db_query("SELECT * FROM runs WHERE ws = ? AND id = ?", list(ws, runId))
  if (nrow(r) == 0) api_abort(404, "Run not found.")
  r[1, ]
}

.run_cache <- new.env()

#' Deserialize a completed run's output (cached in memory by run id)
run_output <- function(ws, runId) {
  key <- paste(ws, runId)
  hit <- .run_cache[[key]]
  if (!is.null(hit)) return(hit)
  r <- get_run_row(ws, runId)
  if (!identical(r$status, "complete")) api_abort(409, "This run has not finished yet.")
  blob <- r$result_blob[[1]]
  out <- if (is.null(blob) || length(blob) == 0) NULL else unserialize(blob)
  # Runs stored before IDs were mapped back (e.g. STRING protein IDs) are fixed on read.
  if (!is.null(out$results)) out$results <- rollback_hit_ids(out$results, out$conversionTable)
  if (length(ls(.run_cache)) > 200) rm(list = ls(.run_cache), envir = .run_cache)
  .run_cache[[key]] <- out
  out
}

forget_run_cache <- function(ws, runId = NULL) {
  keys <- ls(.run_cache)
  drop <- if (is.null(runId)) keys[startsWith(keys, paste0(ws, " "))] else paste(ws, runId)
  rm(list = intersect(drop, keys), envir = .run_cache)
}

#' Stored run record in the shape build_comparison() expects
run_record <- function(ws, runId) {
  r <- get_run_row(ws, runId)
  out <- run_output(ws, runId)
  list(id = r$id, tool = r$tool, displayNumber = r$display, organism = r$taxid, label = custom_name(r),
       paradigm = r$paradigm, listName = r$list_name, analyteType = "GENE",
       inputIds = out$conversionTable$input %||% character(0),
       params = out$parameters %||% from_json(r$params_json),
       results = out$results, conversionTable = out$conversionTable,
       backgroundSize = out$backgroundSize)
}

#' The genes of one term of a run, as the user's own IDs, with their scores when the run's list is ranked.
#' Some tools report their own IDs (e.g. STRING 9606.ENSP...): they are mapped back through the run's ID mapping.
#' canonical = TRUE matches KEGG and Reactome IDs the way comparisons write them ("map04110" for "KEGG:04110").
#' NULL when the run did not report the term.
run_term_genes <- function(ws, r, termId, canonical = FALSE) {
  out <- run_output(ws, r$id)
  df <- out$results
  if (canonical) df <- canonical_kegg_ids(df)
  if (is.null(df) || !nrow(df)) return(NULL)
  row <- df[as.character(df$Term_ID_noLinks %||% df$Term_ID) == termId, , drop = FALSE]
  if (!nrow(row)) return(NULL)
  genes <- .split_hits(row$`Positive Hits`[1])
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
  list(source = row$Source[1], name = row$Function[1], genes = genes, scores = scores)
}

# ---- JSON serializer used by every route (#* @serializer flamejson) ---------
plumber::register_serializer("flamejson", function(...) {
  plumber::serializer_content_type("application/json; charset=utf-8", function(val) {
    jsonlite::toJSON(val, auto_unbox = TRUE, null = "null", na = "null",
                     digits = NA, force = TRUE, dataframe = "rows")
  })
}, verbose = FALSE)

#' Request body as a list (JSON), never NULL
body_of <- function(req) {
  b <- req$body
  if (is.null(b) || !is.list(b)) list() else b
}

# ---- Session export / import (plain JSON, validated) -------------------------

RESULT_COLUMNS <- c("Source", "Term_ID", "Function", "P-value", "-log10Pvalue", "Term Size",
                    "Query size", "Intersection Size", "Gene Ratio", "Term Coverage %",
                    "Fold Enrichment", "Positive Hits", "Term_ID_noLinks", "link", "NES", "ES")
.NUMERIC_RESULT_COLUMNS <- c("P-value", "-log10Pvalue", "Term Size", "Query size", "Intersection Size",
                             "Gene Ratio", "Term Coverage %", "Fold Enrichment", "NES", "ES")

run_output_to_json <- function(out) {
  if (is.null(out)) return(NULL)
  list(results = out$results, conversionTable = out$conversionTable,
       parameters = out$parameters, backgroundSize = out$backgroundSize,
       noHitAnalytes = as.list(out$noHitAnalytes %||% character(0)),
       inputIds = if (!is.null(out$inputIds)) I(as.character(out$inputIds)),   # the IDs the run analysed (run details)
       messages = as.list(out$messages %||% character(0)),
       # GSEA: the ranking the enrichment plot is drawn from (I() keeps one-item vectors as arrays).
       gseaRanking = if (!is.null(rk <- out$gseaRanking)) list(
         scoreType = rk$scoreType, scores = I(signif(as.numeric(rk$scores), 6)),  # 6 significant digits: enough for the plot, smaller files
         genes = I(as.character(rk$genes)),
         symbols = I(as.character(rk$symbols)), sets = lapply(rk$sets, function(s) I(as.character(s)))))
}

#' A GSEA ranking read back from a session file, or NULL if it does not hold together
.ranking_from_json <- function(x) {
  if (!is.list(x)) return(NULL)
  scores <- suppressWarnings(as.numeric(unlist(x$scores)))
  genes <- as.character(unlist(x$genes)); symbols <- as.character(unlist(x$symbols))
  sets <- x$sets
  if (!length(scores) || !all(is.finite(scores)) || length(genes) != length(scores) || length(symbols) != length(scores)) return(NULL)
  if (!is.list(sets) || (length(sets) && (is.null(names(sets)) || any(!nzchar(names(sets)))))) return(NULL)
  list(genes = genes, scores = scores, symbols = symbols,
       sets = lapply(sets, function(s) as.character(unlist(s))), scoreType = as.character(unlist(x$scoreType))[1])
}

#' Rebuild a run output from JSON, keeping only known columns with safe types
.records_to_df <- function(records) {
  if (is.null(records) || length(records) == 0) return(NULL)
  if (is.data.frame(records)) return(records)
  # digits = NA keeps full precision (the default of 4 decimals turns p = 1.4e-05 into 0).
  jsonlite::fromJSON(jsonlite::toJSON(records, auto_unbox = TRUE, null = "null", na = "null", digits = NA),
                     simplifyVector = TRUE)
}

run_output_from_json <- function(x) {
  if (!is.list(x)) stop("bad run")
  res <- .records_to_df(x$results)
  if (!is.null(res)) {
    res <- as.data.frame(res, stringsAsFactors = FALSE, check.names = FALSE)
    if (!all(c("Source", "Term_ID", "Function", "P-value") %in% names(res))) stop("bad results")
    res <- res[, intersect(RESULT_COLUMNS, names(res)), drop = FALSE]
    for (col in intersect(.NUMERIC_RESULT_COLUMNS, names(res))) res[[col]] <- suppressWarnings(as.numeric(res[[col]]))
    for (col in setdiff(names(res), .NUMERIC_RESULT_COLUMNS)) {
      res[[col]] <- as.character(res[[col]])
    }
    res$Function <- gsub("<[^>]*>", "", res$Function)
    res$Term_ID <- gsub("<[^>]*>", "", res$Term_ID)
    if ("link" %in% names(res)) res$link <- vapply(res$link, safe_link, character(1), USE.NAMES = FALSE)
    if (!"Term_ID_noLinks" %in% names(res)) res$Term_ID_noLinks <- res$Term_ID
  }
  ct <- .records_to_df(x$conversionTable)
  if (!is.null(ct)) {
    ct <- as.data.frame(ct, stringsAsFactors = FALSE)
    ct <- ct[, intersect(c("input", "target", "name"), names(ct)), drop = FALSE]
    for (col in names(ct)) ct[[col]] <- as.character(ct[[col]])
  }
  bg <- suppressWarnings(as.numeric(x$backgroundSize))
  list(status = "complete", resultCount = if (is.null(res)) 0L else nrow(res),
       results = res, parameters = x$parameters, conversionTable = ct,
       backgroundSize = if (length(bg) == 1 && is.finite(bg)) bg else NULL,
       noHitAnalytes = as.character(unlist(x$noHitAnalytes)),
       messages = as.character(unlist(x$messages)),
       inputIds = if (!is.null(x$inputIds)) as.character(unlist(x$inputIds)),
       gseaRanking = .ranking_from_json(x$gseaRanking))
}

next_run_ids <- function(ws, toolKey, toolId) {
  seq <- (db_query("SELECT COALESCE(MAX(seq), 0) AS m FROM runs WHERE ws = ?", list(ws))$m) + 1L
  display <- (db_query("SELECT COALESCE(MAX(display), 0) AS m FROM runs WHERE ws = ? AND tool = ?", list(ws, toolId))$m) + 1L
  list(seq = as.integer(seq), display = as.integer(display), id = paste0(toolKey, "_", seq))
}

#' `listMap`: lists loaded in the same import, by "id:<file id>" and "name:<file name>", each
#' list(id, name) of the list it became (its name may have changed to stay unique).
import_completed_run <- function(ws, r, out, listMap = NULL) {
  toolId <- as.character(r$tool %||% "Imported")[1]
  key <- gsub("[^a-z0-9]", "", tolower(as.character(r$toolKey %||% toolId)[1]))
  if (!nzchar(key)) key <- "run"
  ids <- next_run_ids(ws, key, toolId)
  taxid <- suppressWarnings(as.integer(r$organismTaxId)); if (is.na(taxid)) taxid <- 9606L
  lst <- listMap[[paste0("id:", as.character(r$listId %||% "")[1])]] %||% listMap[[paste0("name:", as.character(r$listName %||% "")[1])]]
  bg <- if (is.null(r$backgroundList)) NA else as.character(r$backgroundList)[1]
  if (!is.na(bg)) bg <- listMap[[paste0("name:", bg)]]$name %||% bg
  # The user's own title, if the file has one (cleaned and cut to length, never rejected).
  nm <- trimws(gsub("[[:cntrl:]]", "", as.character(r$name %||% "")[1]))
  nm <- if (is.na(nm) || !nzchar(nm)) NA_character_ else substr(nm, 1, FLAME_LIMITS$maxNameChars)
  db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_id, list_name, bg_list_name, taxid, params_json,
           status, result_count, result_blob, messages_json, created, finished, name)
           VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'complete', ?, ?, ?, ?, ?, ?)",
          list(ids$id, ws, ids$seq, ids$display, toolId, as.character(r$paradigm %||% "ORA")[1],
               if (is.null(lst)) NA_character_ else lst$id,
               lst$name %||% substr(as.character(r$listName %||% "imported")[1], 1, 80), bg,
               taxid, to_json(out$parameters %||% list()), as.integer(out$resultCount),
               list(serialize(out, NULL)), to_json(as.list(out$messages)), now_s(), now_s(), nm))
  ids$id
}

# ---- Custom GMT sources -----------------------------------------------------

save_source <- function(ws, name, sets, uniquify = FALSE) {
  name <- clean_name(name, "source name")
  n <- db_query("SELECT COUNT(*) AS n FROM sources WHERE ws = ?", list(ws))$n
  if (n >= FLAME_LIMITS$maxSources) api_abort(409, sprintf("You can keep at most %d custom sources.", FLAME_LIMITS$maxSources))
  existing <- db_query("SELECT name FROM sources WHERE ws = ?", list(ws))$name
  if (name %in% existing) {
    if (!uniquify) api_abort(409, sprintf("A source named \"%s\" already exists.", name))
    i <- 2L; while (paste0(name, " (", i, ")") %in% existing) i <- i + 1L
    name <- paste0(name, " (", i, ")")
  }
  sets <- lapply(sets, function(s) list(id = substr(as.character(s$id)[1], 1, 200),
                                        name = substr(as.character(s$name)[1], 1, 300),
                                        genes = as.character(unlist(s$genes))))
  id <- new_object_id()
  db_exec("INSERT INTO sources (id, ws, name, term_count, gmt_json, created) VALUES (?, ?, ?, ?, ?, ?)",
          list(id, ws, name, length(sets), to_json(sets), now_s()))
  list(id = id, name = name, termCount = length(sets))
}

get_source_sets <- function(ws, sourceId) {
  r <- db_query("SELECT name, gmt_json FROM sources WHERE ws = ? AND id = ?", list(ws, sourceId))
  if (nrow(r) == 0) api_abort(404, "Custom source not found.")
  sets <- jsonlite::fromJSON(r$gmt_json, simplifyVector = FALSE)
  list(name = r$name, sets = lapply(sets, function(s) list(id = s$id, name = s$name, genes = unlist(s$genes))))
}

# ---- Background of a robustness check ----------------------------------------
#' The background a robustness check of list `lst` (a row) uses: list(row = background row or NULL for the whole genome,
#' origin = "chosen" | "run" | "measured" | "genome", run = title of the run it comes from, mixed = other backgrounds used).
#' `choice`: "genome", a list ID, or NULL to inherit: the background of the newest finished ORA run of the list as it is
#' now, else the measured genes linked to the list, else the whole genome.
robustness_background <- function(ws, lst, choice = NULL) {
  choice <- as.character(choice %||% "")[1]
  if (identical(choice, "genome")) return(list(row = NULL, origin = "chosen"))
  if (!is.na(choice) && nzchar(choice)) {
    bg <- get_list(ws, choice)
    if (identical(bg$id, lst$id)) api_abort(400, "A list cannot be its own background.")
    if (!identical(as.integer(bg$taxid), as.integer(lst$taxid))) api_abort(400, "The background is of another organism than the list.")
    return(list(row = bg, origin = "chosen"))
  }
  runs <- db_query("SELECT * FROM runs WHERE ws = ? AND list_id = ? AND paradigm = 'ORA' AND status = 'complete' ORDER BY created DESC, seq DESC", list(ws, lst$id))
  # Tools that always use their own background (Enrichr, Reactome) say nothing about the user's choice while another tool does.
  takes <- vapply(runs$tool, function(t) startsWith(t, "Custom: ") || isTRUE(TOOLS[[t]]$supportsBackground), TRUE)
  known <- vapply(runs$tool, function(t) startsWith(t, "Custom: ") || !is.null(TOOLS[[t]]), TRUE)
  runs <- if (any(takes)) runs[takes, , drop = FALSE] else runs[known, , drop = FALSE]
  used <- list()
  for (i in seq_len(nrow(runs))) {
    p <- tryCatch(from_json(runs$params_json[i]), error = function(e) NULL) %||% list()
    title <- run_row_to_obj(runs[i, ])$title
    bg <- NULL
    if (identical(p$backgroundMode, "custom")) {
      # bg_list_name follows a renamed list; the stored parameters keep the old name.
      name <- if (is.na(runs$bg_list_name[i])) as.character(p$backgroundList %||% "")[1] else runs$bg_list_name[i]
      bg <- tryCatch(get_list(ws, name), flame_api_error = function(e) NULL)
      if (is.null(bg)) {
        if (length(used)) next
        api_abort(409, sprintf("The background \"%s\" of %s was deleted. Choose a background for the robustness check.", name, title))
      }
    }
    # The list or its background was edited after this run: it is not a run of what is tested now.
    if (!is.null(p$listHash) && !identical(list_content_hash(lst, bg), p$listHash)) next
    used[[length(used) + 1]] <- list(row = bg, run = title)
  }
  if (length(used)) {
    key <- vapply(used, function(u) u$row$id %||% "genome", "")
    other <- used[!duplicated(key) & key != key[1]]
    return(list(row = used[[1]]$row, origin = "run", run = used[[1]]$run,
                mixed = lapply(other, function(u) list(run = u$run, background = u$row$name %||% "whole genome"))))
  }
  linked <- as.character((from_json(lst$meta_json) %||% list())$backgroundListId %||% "")[1]
  bg <- if (nzchar(linked)) tryCatch(get_list(ws, linked), flame_api_error = function(e) NULL)
  if (!is.null(bg) && identical(as.integer(bg$taxid), as.integer(lst$taxid)) && !identical(bg$id, lst$id)) return(list(row = bg, origin = "measured"))
  list(row = NULL, origin = "genome")
}
