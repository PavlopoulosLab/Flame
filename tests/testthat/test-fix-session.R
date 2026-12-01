# Session import/export and run reuse (review items H15, H16, H17, H26, H27).
# Loads the API helpers and route handlers against a throwaway SQLite file; no network.

.api_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  e$submit_run <- function(ws, runId, job) invisible(NULL)   # no workers in tests
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

# The route handler in an api/routes file whose body mentions `marker`
.route <- function(e, file, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  list(fn = fns[[1]], env = env)
}

.call <- function(handler, ws, postBody = NULL, body = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  req <- list(HTTP_X_FLAME_WORKSPACE = ws, postBody = postBody, body = body)
  out <- handler(req = req, res = res, ...)
  list(status = res$status, body = out)
}

.session_json <- function(analyses = list(), runs = list(), lists = list()) {
  as.character(jsonlite::toJSON(list(format = "flame-session", version = 2L, lists = lists, sources = list(),
                                     runs = runs, variants = list(), analyses = analyses),
                                auto_unbox = TRUE, null = "null", digits = NA))
}

test_that("H27: importing results keeps full p-value precision", {
  e <- .api_env()
  recs <- lapply(seq_len(3), function(i) list(Source = "GO:BP", Term_ID = paste0("GO:", i), Function = "x",
                                              `P-value` = c(1.39e-05, 4.9e-05, 0.00388534)[i]))
  out <- e$run_output_from_json(list(results = recs))
  expect_equal(out$results$`P-value`, c(1.39e-05, 4.9e-05, 0.00388534))
})

test_that("H15: an analysis label over 80 characters imports instead of aborting", {
  e <- .api_env()
  rt <- .route(e, "workspace.R", "req$postBody"); imp <- rt$fn
  ws <- e$create_workspace()
  e$create_list(ws, "keep me", c("TP53", "MDM2"))
  label <- paste("Transcription factors of", strrep("x", 70))
  body <- .session_json(analyses = list(list(type = "tf", label = label, result = list(rows = list()))))
  r <- .call(imp, ws, postBody = body, mode = "add")
  expect_equal(r$status, 200L)
  expect_equal(r$body$analyses, 1L)
  expect_equal(e$db_query("SELECT label FROM analyses WHERE ws = ?", list(ws))$label, label)
  expect_equal(rt$env$.import_label(paste0("a\001", strrep("b", 300)), "tf", 200), paste0("a", strrep("b", 199)))
  expect_equal(rt$env$.import_label(NULL, "Imported analysis", 80), "Imported analysis")
})

test_that("H26: a replace import that fails part way keeps the old contents", {
  e <- .api_env()
  rt <- .route(e, "workspace.R", "req$postBody")
  ws <- e$create_workspace()
  e$create_list(ws, "old list", c("TP53", "MDM2"))
  rt$env$import_completed_run <- function(...) stop("disk full")   # fails after the wipe
  run <- list(tool = "g:Profiler", organismTaxId = 9606L, output = list(results = list(list(Source = "GO:BP", Term_ID = "GO:1", Function = "x", `P-value` = 0.01))))
  body <- .session_json(runs = list(run), lists = list(list(name = "new list", ids = list("EGFR"))))
  r <- tryCatch(.call(rt$fn, ws, postBody = body, mode = "replace"),
                error = function(err) list(status = 500L))
  expect_false(identical(r$status, 200L))
  expect_equal(e$db_query("SELECT name FROM lists WHERE ws = ?", list(ws))$name, "old list")
  # A running analysis keeps its worker when the replace rolls back.
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, created) VALUES ('a1', ?, 'tf', 'TFs', 'running', ?)", list(ws, e$now_s()))
  assign("a1", list(ws = ws, m = NULL, progress = tempfile()), envir = e$.flame_tasks)
  r <- tryCatch(.call(rt$fn, ws, postBody = body, mode = "replace"), error = function(err) list(status = 500L))
  expect_false(identical(r$status, 200L))
  expect_true(exists("a1", envir = e$.flame_tasks, inherits = FALSE))
  expect_equal(e$db_query("SELECT status FROM analyses WHERE ws = ? AND id = 'a1'", list(ws))$status, "running")   # so task_state() does not call it interrupted
  # A replace that succeeds still swaps the contents, and stops the old analyses.
  rt$env$import_completed_run <- e$import_completed_run
  r <- .call(rt$fn, ws, postBody = body, mode = "replace")
  expect_equal(r$status, 200L)
  expect_equal(e$db_query("SELECT name FROM lists WHERE ws = ?", list(ws))$name, "new list")
  expect_false(exists("a1", envir = e$.flame_tasks, inherits = FALSE))
})

test_that("H16: a run is not reused after its list's contents change or the list is re-created", {
  e <- .api_env()
  post <- .route(e, "runs.R", "insert_run")$fn
  ws <- e$create_workspace()
  genes <- c("TP53", "MDM2", "CDKN1A", "ATM", "CHEK2")
  id <- e$create_list(ws, "DE", genes)
  start <- function() .call(post, ws, body = list(listId = "DE", tools = list("gprofiler"), datasources = list("GO:BP")))
  r1 <- start(); expect_length(r1$body$created, 1)
  r2 <- start(); expect_length(r2$body$reused, 1)                       # same list, same contents
  e$db_exec("UPDATE lists SET ids_json = ? WHERE ws = ? AND name = 'DE'", list(e$to_json(c(genes, "EGFR")), ws))
  r3 <- start(); expect_length(r3$body$created, 1); expect_length(r3$body$reused, 0)
  e$db_exec("DELETE FROM lists WHERE ws = ?", list(ws))
  e$create_list(ws, "DE", c(genes, "EGFR"))                              # same name and contents, new list
  r4 <- start(); expect_length(r4$body$created, 1); expect_length(r4$body$reused, 0)
})

test_that("H17: stored size counts runs as exported JSON, and new runs stop at the session-file limit", {
  e <- .api_env()
  ws <- e$create_workspace()
  e$create_list(ws, "DE", c("TP53", "MDM2", "CDKN1A"))
  set.seed(1)   # many rows of full-precision numbers: about twice as big as JSON as when stored
  df <- fake_results()[rep(1:4, 500), ]; df$`P-value` <- runif(2000) / 1e3; df$`Fold Enrichment` <- runif(2000) * 5
  out <- list(results = df, parameters = list(threshold = 0.05), resultCount = 2000L)
  e$import_completed_run(ws, list(tool = "g:Profiler", toolKey = "gprofiler", listName = "DE", organismTaxId = 9606L), out)
  jsonBytes <- nchar(e$to_json(e$run_output_to_json(out)), type = "bytes")
  expect_gte(e$workspace_status(ws)$storageBytes, jsonBytes)
  post <- .route(e, "runs.R", "insert_run")$fn
  e$FLAME_LIMITS$maxSessionBytes <- jsonBytes
  r <- .call(post, ws, body = list(listId = "DE", tools = list("gprofiler"), datasources = list("GO:BP")))
  expect_equal(r$status, 409)
  expect_match(r$body$error, "session file")
})
