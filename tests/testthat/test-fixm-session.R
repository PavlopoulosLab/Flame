# Workspace creation limit, session status, import caps and links, GSEA ranking in session files
# (review items M69, M72, M74, M97, M103, M104). API helpers and route handlers run against a
# throwaway SQLite file; no network.

.m_env <- function() {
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
.m_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.m_call <- function(handler, ws = NULL, postBody = NULL, body = NULL, req = list(), ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  req <- c(list(HTTP_X_FLAME_WORKSPACE = ws, postBody = postBody, body = body), req)
  out <- handler(req = req, res = res, ...)
  list(status = res$status, body = out)
}

.m_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA,
                                                      force = TRUE, dataframe = "rows"))

.m_session <- function(lists = list(), runs = list(), analyses = list())
  .m_json(list(format = "flame-session", version = 2L, lists = lists, sources = list(), runs = runs,
               variants = list(), analyses = analyses))

.m_run <- function(listName = "DE", listId = NULL, title = "g:Profiler (1)", n = 1L)
  list(tool = "g:Profiler", toolKey = "gprofiler", title = title, listName = listName, listId = listId, organismTaxId = 9606L,
       output = list(results = lapply(seq_len(n), function(i)
         list(Source = "GO:BP", Term_ID = paste0("GO:", i), Function = strrep("x", 50), `P-value` = 0.01))))

test_that("M69: the workspace limit ignores a client's own X-Forwarded-For and cannot be reset by flooding", {
  e <- .m_env()
  post <- .m_route(e, "workspace.R", "FLAME_WORKSPACE_LIMIT")
  withr::local_envvar(FLAME_WORKSPACE_LIMIT = "2", FLAME_TRUST_PROXY = "")
  from <- function(remote, xff = NULL) .m_call(post, req = list(REMOTE_ADDR = remote, HTTP_X_FORWARDED_FOR = xff))$status
  # A fresh made-up X-Forwarded-For per request no longer gives a fresh counter.
  st <- vapply(1:3, function(i) from("203.0.113.5", paste0("10.0.0.", i)), numeric(1))
  expect_equal(st, c(201, 201, 429))
  # Thousands of other addresses do not wipe that client's counter.
  for (i in 1:5100) assign(paste0("ip:198.51.", i %/% 256, ".", i %% 256), 1, envir = e$.flame_ws_creations)
  expect_equal(from("203.0.113.5"), 429)
  # Behind the local proxy, the last X-Forwarded-For entry (added by the proxy) is the client.
  expect_equal(from("127.0.0.1", "1.1.1.1, 192.0.2.7"), 201)
  expect_equal(from("127.0.0.1", "2.2.2.2, 192.0.2.7"), 201)
  expect_equal(from("127.0.0.1", "3.3.3.3, 192.0.2.7"), 429)
  # Counters start afresh with the next hour.
  e$.flame_ws_creations$.hour <- -1
  expect_equal(from("203.0.113.5"), 201)
})

test_that("M74: the saved state notices list edits of the same length and a re-made run with a reused id", {
  e <- .m_env()
  ws <- e$create_workspace()
  e$create_list(ws, "DE", c("TP53", "BRCA1", "EGFR"))
  fp0 <- e$workspace_fingerprint(ws)
  e$db_exec("UPDATE lists SET ids_json = ? WHERE ws = ?", list(e$to_json(c("TP53", "BRCA2", "KRAS")), ws))
  fp1 <- e$workspace_fingerprint(ws)
  expect_false(identical(fp0, fp1))
  ins <- function(created) e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_name, taxid, params_json, status, created, finished)
                                      VALUES ('gprofiler_1', ?, 1, 1, 'g:Profiler', 'ORA', 'DE', 9606, '{}', 'complete', ?, ?)", list(ws, created, created + 5))
  ins(1000)
  fp2 <- e$workspace_fingerprint(ws)
  e$db_exec("DELETE FROM runs WHERE ws = ?", list(ws)); ins(2000)   # removed, then the same tool run again
  expect_false(identical(fp2, e$workspace_fingerprint(ws)))
  expect_identical(e$workspace_status(ws)$fingerprint, e$workspace_fingerprint(ws))
})

test_that("M72: session import keeps to the run cap and the session-size cap", {
  e <- .m_env()
  imp <- .m_route(e, "workspace.R", "req$postBody")
  ws <- e$create_workspace()
  e$FLAME_LIMITS$maxRuns <- 2L
  r <- .m_call(imp, ws, postBody = .m_session(runs = list(.m_run(), .m_run(), .m_run())), mode = "add")
  expect_equal(r$body$runs, 2L)
  expect_length(r$body$skipped, 1)
  expect_match(r$body$skipped[[1]], "already holds 2 runs")
  r <- .m_call(imp, ws, postBody = .m_session(runs = list(.m_run())), mode = "add")   # repeated imports do not add more
  expect_equal(r$body$runs, 0L)
  expect_equal(e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list(ws))$n, 2L)
  # Other analyses have no count cap when made, so a workspace's own file loads them all back (only storage limits them).
  an <- lapply(1:3, function(i) list(type = "tf", label = paste("TFs", i), result = list(rows = list())))
  r <- .m_call(imp, ws, postBody = .m_session(analyses = an), mode = "add")
  expect_equal(r$body$analyses, 3L)
  expect_length(r$body$skipped, 0)
  # Storage: a run that would take the workspace past the session-file limit is skipped.
  e$FLAME_LIMITS$maxRuns <- 60L
  ws2 <- e$create_workspace()
  one <- nchar(e$to_json(e$run_output_to_json(e$run_output_from_json(.m_run(n = 20)$output))), type = "bytes")
  e$FLAME_LIMITS$maxSessionBytes <- 1.5 * one
  r <- .m_call(imp, ws2, postBody = .m_session(runs = list(.m_run(n = 20), .m_run(n = 20), .m_run(n = 20))), mode = "add")
  expect_equal(r$body$runs, 1L)
  expect_match(r$body$skipped[[1]], "session file can load back")
  expect_lte(e$workspace_bytes(ws2), 1.5 * one)
})

test_that("M97: a loaded run links to the list loaded with it, even when that list was renamed", {
  e <- .m_env()
  imp <- .m_route(e, "workspace.R", "req$postBody")
  ws <- e$create_workspace()
  old <- e$create_list(ws, "Example genes", c("TP53", "MDM2", "ATM"))
  lists <- list(list(id = "f1", name = "Example genes", ids = list("EGFR", "KRAS")),
                list(id = "f2", name = "Background", ids = list("EGFR", "KRAS", "BRAF")))
  run <- .m_run(listName = "Example genes", listId = "f1"); run$backgroundList <- "Background"
  e$create_list(ws, "Background", c("A1BG"))
  r <- .m_call(imp, ws, postBody = .m_session(lists = lists, runs = list(run, .m_run(listName = "Example genes"))), mode = "add")
  expect_equal(r$body$runs, 2L)
  new <- e$db_query("SELECT id, name FROM lists WHERE ws = ? AND name = 'Example genes (2)'", list(ws))
  expect_equal(nrow(new), 1L)
  runs <- e$db_query("SELECT list_id, list_name, bg_list_name FROM runs WHERE ws = ? ORDER BY seq", list(ws))
  expect_equal(runs$list_id, rep(new$id, 2))                       # by the file's list id, and by name for older files
  expect_equal(runs$list_name, rep("Example genes (2)", 2))
  expect_equal(runs$bg_list_name[1], "Background (2)")
  expect_false(new$id == old$id)
  # A file list that is not loaded (here: the list limit) does not hand its run to the workspace's own list of that name.
  e$FLAME_LIMITS$maxLists <- 3L
  r <- .m_call(imp, ws, postBody = .m_session(lists = lists[1], runs = list(.m_run(listName = "Example genes", listId = "f1"))), mode = "add")
  expect_equal(r$body$lists, 0L)
  expect_match(r$body$skipped[[1]], "at most 3 lists")
  last <- e$db_query("SELECT list_id, list_name FROM runs WHERE ws = ? ORDER BY seq DESC LIMIT 1", list(ws))
  expect_true(is.na(last$list_id))
  expect_equal(last$list_name, "Example genes (not loaded)")
})

test_that("M103: a GSEA run keeps NES and its ranking through a session file, so the enrichment plot still works", {
  e <- .m_env()
  imp <- .m_route(e, "workspace.R", "req$postBody")
  exp <- .m_route(e, "workspace.R", "Content-Disposition")
  plot <- .m_route(e, "runs.R", "gseaRanking")
  ws <- e$create_workspace()
  genes <- paste0("G", 1:30)
  res <- data.frame(Source = "KEGG", Term_ID = c("map04140", "map00010"), Function = c("Autophagy", "Glycolysis"),
                    `P-value` = c(0.001, 0.04), NES = c(1.81, -1.2), ES = c(0.6, -0.4), check.names = FALSE)
  out <- list(status = "complete", resultCount = 2L, results = res, parameters = list(paradigm = "GSEA"),
              gseaRanking = list(genes = genes, scores = seq(3, -2.8, length.out = 30), symbols = paste0("S", 1:30),
                                 sets = list(map04140 = genes[c(1, 3, 5, 8)], map00010 = "G29"), scoreType = "logFC"))
  e$import_completed_run(ws, list(tool = "clusterProfiler", toolKey = "clusterprofiler-gsea", paradigm = "GSEA",
                                  listName = "ranked", organismTaxId = 9606L), out)
  file <- .m_json(.m_call(exp, ws)$body)
  ws2 <- e$create_workspace()
  expect_equal(.m_call(imp, ws2, postBody = file, mode = "add")$body$runs, 1L)
  id <- e$db_query("SELECT id FROM runs WHERE ws = ?", list(ws2))$id
  back <- e$run_output(ws2, id)
  expect_equal(back$results$NES, c(1.81, -1.2))
  expect_equal(back$results$ES, c(0.6, -0.4))
  expect_equal(back$gseaRanking$genes, genes)
  expect_equal(back$gseaRanking$sets$map00010, "G29")                # one-gene set stays a set
  p <- .m_call(plot, ws2, body = list(terms = list("map04140")), id = id)
  expect_equal(p$status, 200L)
  expect_equal(p$body$terms[[1]]$nes, 1.81)
  # A ranking that does not hold together is dropped, not trusted.
  bad <- jsonlite::fromJSON(file, simplifyVector = FALSE)$runs[[1]]$output
  bad$gseaRanking$scores[[1]] <- "x"
  expect_null(e$run_output_from_json(bad)$gseaRanking)
  bad$gseaRanking <- list(genes = list("a"), scores = list(1, 2), symbols = list("a"), sets = list())
  expect_null(e$run_output_from_json(bad)$gseaRanking)
})

test_that("M104: an undo snapshot does not count as a saved session file", {
  e <- .m_env()
  exp <- .m_route(e, "workspace.R", "Content-Disposition")
  ws <- e$create_workspace()
  e$create_list(ws, "DE", c("TP53", "MDM2"))
  expect_equal(e$workspace_status(ws)$state, "unsaved")
  snap <- .m_call(exp, ws, snapshot = "1")$body
  expect_equal(e$workspace_status(ws)$state, "unsaved")
  expect_null(e$workspace_status(ws)$lastSaved)
  expect_identical(snap$fingerprint, e$workspace_status(ws)$fingerprint)   # lets the web app tell a rolled-back load
  saved <- .m_call(exp, ws)$body
  expect_null(saved$fingerprint)
  expect_equal(e$workspace_status(ws)$state, "saved")
})
