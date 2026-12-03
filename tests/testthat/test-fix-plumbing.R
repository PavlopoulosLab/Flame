# Review 2026-12-03, "plumbing": the saved-state fingerprint of unrenamed workspaces, the workspace summary
# counts that decide whether a workspace is empty, renaming a metabolite run, and the export labels the
# Arena3D / NORMA dialog shows. Throwaway SQLite file; no network, no workers.

.pl_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

.pl_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.pl_call <- function(handler, ws, body = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res, ...)
  list(status = res$status, body = out)
}

.pl_run <- function(e, ws) {
  out <- e$run_output_from_json(list(results = list(list(Source = "GO:BP", Term_ID = "GO:1", Function = "x", `P-value` = 0.01))))
  e$import_completed_run(ws, list(tool = "g:Profiler", toolKey = "gprofiler", listName = "DE", organismTaxId = 9606L), out)
}

# The fingerprint as it was computed before runs and analyses could be renamed.
.pl_old_fingerprint <- function(e, ws) {
  q <- function(sql) e$db_query(sql, list(ws))
  parts <- c(
    with(q("SELECT id, name, ids_json, COALESCE(scores_json, '') AS sc FROM lists WHERE ws = ? ORDER BY id"), paste("L", id, name, ids_json, sc)),
    with(q("SELECT id, status, created, finished, list_name, params_json FROM runs WHERE ws = ? ORDER BY id"),
         paste("R", id, status, created, finished, list_name, params_json)),
    with(q("SELECT id, name FROM sources WHERE ws = ? ORDER BY id"), paste("S", id, name)),
    with(q("SELECT id, name, status, created FROM variant_analyses WHERE ws = ? ORDER BY id"), paste("V", id, name, status, created)),
    with(q("SELECT id, label, status, created FROM analyses WHERE ws = ? ORDER BY id"), paste("A", id, label, status, created))
  )
  substr(sodium::bin2hex(sodium::sha256(charToRaw(enc2utf8(paste(parts, collapse = "\n"))))), 1, 16)
}

test_that("workspaces saved before titles existed keep their fingerprint, so they do not turn 'changed'", {
  e <- .pl_env(); ws <- e$create_workspace()
  expect_identical(e$workspace_fingerprint(ws), .pl_old_fingerprint(e, ws))            # empty: zero rows everywhere
  e$create_list(ws, "DE", c("TP53", "BRCA1"))
  expect_identical(e$workspace_fingerprint(ws), .pl_old_fingerprint(e, ws))            # lists only
  id <- .pl_run(e, ws)
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, result_json, meta_json, created, finished)
             VALUES ('a1', ?, 'kinase', 'Kinases of DE', 'complete', '{}', '{}', 1, 2)", list(ws))
  expect_identical(e$workspace_fingerprint(ws), .pl_old_fingerprint(e, ws))            # runs and analyses, none renamed
  # A saved workspace stays "saved" after the upgrade.
  e$db_exec("UPDATE workspaces SET last_export = ?, export_fingerprint = ? WHERE id = ?", list(e$now_s(), .pl_old_fingerprint(e, ws), ws))
  expect_false(identical(e$workspace_status(ws)$state, "changed"))
  # A title still counts as a change, and clearing it goes back to the same hash.
  f0 <- e$workspace_fingerprint(ws)
  e$db_exec("UPDATE runs SET name = 'Strict GO' WHERE ws = ? AND id = ?", list(ws, id))
  expect_false(identical(f0, e$workspace_fingerprint(ws)))
  e$db_exec("UPDATE runs SET name = NULL WHERE ws = ? AND id = ?", list(ws, id))
  e$db_exec("UPDATE analyses SET name = 'Kinases, up' WHERE ws = ?", list(ws))
  expect_false(identical(f0, e$workspace_fingerprint(ws)))
  e$db_exec("UPDATE analyses SET name = NULL WHERE ws = ?", list(ws))
  expect_identical(e$workspace_fingerprint(ws), f0)
})

test_that("the workspace summary counts variant annotations and analyses, so such a workspace is not 'empty'", {
  e <- .pl_env(); ws <- e$create_workspace()
  h <- .pl_route(e, "workspace.R", "variantCount")
  r <- .pl_call(h, ws)
  expect_equal(r$status, 200L)
  expect_identical(r$body$variantCount, 0L); expect_identical(r$body$analysisCount, 0L)
  expect_length(r$body$lists, 0); expect_length(r$body$runs, 0)
  e$db_exec("INSERT INTO variant_analyses (id, ws, name, taxid, status, created) VALUES ('v1', ?, 'GWAS', 9606, 'complete', 1)", list(ws))
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, meta_json, created) VALUES ('m1', ?, 'metabolites', 'Metabolites of X', 'running', '{}', 1)", list(ws))
  r <- .pl_call(h, ws)
  expect_identical(r$body$variantCount, 1L); expect_identical(r$body$analysisCount, 1L)
  expect_length(r$body$lists, 0); expect_length(r$body$runs, 0)                          # nothing else shows it
  other <- e$create_workspace()
  expect_identical(.pl_call(h, other)$body$variantCount, 0L)                             # counts are per workspace
})

test_that("the OpenAPI document describes the workspace summary counts", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  source(file.path(root, "api", "openapi.R"), local = e)
  expect_match(e$RESPONSE_NOTES[["GET /api/v1/workspace"]], "variantCount")
  expect_match(e$RESPONSE_NOTES[["GET /api/v1/workspace"]], "analysisCount")
})

test_that("renaming a metabolite run renames the analysis it came from too", {
  e <- .pl_env(); ws <- e$create_workspace(); id <- .pl_run(e, ws)
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, run_id, meta_json, created, finished)
             VALUES ('m1', ?, 'metabolites', 'Metabolites of X', 'complete', ?, '{}', 1, 2)", list(ws, id))
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, meta_json, created, finished)
             VALUES ('k1', ?, 'kinase', 'Kinases of X', 'complete', '{}', 1, 2)", list(ws))
  h <- .pl_route(e, "runs.R", "\"run name\"")
  expect_equal(.pl_call(h, ws, list(name = "Prostate"), id = id)$status, 200L)
  expect_equal(e$task_state(ws, "m1", withResult = FALSE)$label, "Prostate")
  expect_true(is.na(e$db_query("SELECT name FROM analyses WHERE ws = ? AND id = 'k1'", list(ws))$name))   # others untouched
  .pl_call(h, ws, list(name = ""), id = id)
  st <- e$task_state(ws, "m1", withResult = FALSE)
  expect_equal(st$label, "Metabolites of X"); expect_null(st$name)
})

test_that("each compared run carries the name the Arena3D / NORMA export gives it", {
  meta <- list(r1 = list(toolName = "g:Profiler", displayNumber = 3L, runLabel = "Βήτα κύτταρα"),
               r2 = list(toolName = "g:Profiler", displayNumber = 1L, runLabel = "Up · g:Profiler (1)"),
               r3 = list(toolName = "Enrichr", displayNumber = 1L, runLabel = "A!"),
               r4 = list(toolName = "STRING", displayNumber = 1L, runLabel = "A?"))
  cs <- list(getRunMetadata = function() meta)
  runs <- comparison_runs_meta(cs)
  ex <- vapply(runs, `[[`, "", "exportLabel")
  expect_equal(ex[1:2], c("gProfiler (3)", "Up  gProfiler (1)"))
  expect_true(all(nzchar(ex))); expect_equal(anyDuplicated(ex), 0L)
  # The exports use these same names, also when only some runs are active (Arena3D and NORMA get runs from the meta).
  expect_identical(compare_export_labels(runs), ex)
  expect_identical(compare_export_labels(runs[c(4, 2)]), ex[c(4, 2)])
  # Runs without exportLabel are still cleaned as before.
  expect_equal(compare_export_labels(list(list(label = "g:Profiler (2)", tool = "g:Profiler", displayNumber = 2L))), "gProfiler (2)")
})
