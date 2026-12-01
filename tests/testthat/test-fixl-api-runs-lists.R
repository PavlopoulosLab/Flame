# Review items L63, L65, L69, L70, L116: run details, starting runs (lookups and limits),
# renaming lists and the meta saved with a list. No network: workers are stubbed.

.fl_api_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w"))
  e$require_workspace <- function(req) "w"
  e$submit_run <- function(...) invisible(NULL)
  e
}

# The route handler in an api/routes file whose body mentions `marker`
.fl_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  fns[[1]]
}

.fl_call <- function(handler, body = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = "", body = body), res = res, ...)
  list(status = res$status, body = out)
}

.fl_genes <- c("TP53", "MYC", "EGFR", "BRCA1", "BRCA2", "PTEN", "KRAS", "AKT1", "CDK2", "CDK4",
               "RB1", "MDM2", "ATM", "CHEK2", "ERBB2", "JAK1", "STAT3", "SMAD4", "APC", "VHL")
.fl_nruns <- function(e) e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list("w"))$n

test_that("L63: run details report what the run analysed, not the list as edited later", {
  e <- .fl_api_env()
  lst <- e$create_list("w", "L", .fl_genes[1:5])
  h <- e$list_content_hash(e$get_list("w", lst$id))
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_id, list_name, taxid, params_json, status, created)
             VALUES ('r1', 'w', 1, 1, 'g:Profiler', ?, 'L', 9606, ?, 'complete', 1)",
            list(lst$id, as.character(jsonlite::toJSON(list(listHash = h), auto_unbox = TRUE))))
  # The list is replaced by other IDs after the run (PATCH /lists/<id>).
  e$db_exec("UPDATE lists SET ids_json = ? WHERE id = ?", list(e$to_json(.fl_genes[11:20]), lst$id))
  details <- .fl_route(e, "runs.R", "mappedCount")

  # An ORA run: its own conversion summary (5 inputs, TP53 and MYC mapped).
  e$run_output <- function(ws, id) list(results = NULL,
    conversionTable = data.frame(input = .fl_genes[1:2], target = .fl_genes[1:2]),
    details = list(conversion = list(inputSize = 5L, convertedSize = 2L, unconvertedInputs = .fl_genes[3:5])))
  d <- .fl_call(details, id = "r1")$body
  expect_equal(d$inputSize, 5)
  expect_equal(d$mappedCount, 2)
  expect_equal(unlist(d$unmapped), .fl_genes[3:5])

  # A run without that summary (GSEA, custom sets): the edited list is not used, only the mapped inputs.
  e$run_output <- function(ws, id) list(results = NULL, conversionTable = data.frame(input = .fl_genes[1:2], target = .fl_genes[1:2]))
  d <- .fl_call(details, id = "r1")$body
  expect_equal(d$inputSize, 2)
  expect_equal(d$mappedCount, 2)
  expect_length(d$unmapped, 0)
  # The list still holds what was analysed: it is used, with its unmapped IDs.
  e$db_exec("UPDATE lists SET ids_json = ? WHERE id = ?", list(e$to_json(.fl_genes[1:5]), lst$id))
  d <- .fl_call(details, id = "r1")$body
  expect_equal(d$inputSize, 5)
  expect_equal(unlist(d$unmapped), .fl_genes[3:5])

  # An older custom-set ORA run with no content hash: its mapping holds every input, the edited list is ignored.
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_id, list_name, taxid, params_json, status, created)
             VALUES ('r2', 'w', 2, 2, 'Custom: S', ?, 'L', 9606, '{\"customSourceId\":\"s1\",\"datasources\":\"S\"}', 'complete', 1)", list(lst$id))
  e$db_exec("UPDATE lists SET ids_json = ? WHERE id = ?", list(e$to_json(.fl_genes[11:20]), lst$id))
  e$run_output <- function(ws, id) list(results = NULL, conversionTable = data.frame(input = .fl_genes[1:5], target = .fl_genes[1:5]))
  d <- .fl_call(details, id = "r2")$body
  expect_equal(d$inputSize, 5)
  expect_equal(d$mappedCount, 5)
  expect_length(d$unmapped, 0)

  # New custom-set runs (ORA and GSEA) store a content hash, so a later edit of the list is detected.
  e$get_source_sets <- function(ws, sid) list(name = "S", sets = list(list(id = "S1", name = "set", genes = .fl_genes[1:5])))
  post <- .fl_route(e, "runs.R", "insert_run")
  rk <- e$create_list("w", "R", .fl_genes, scores = seq(10, -9))
  ora <- .fl_call(post, list(listId = lst$id, tools = list(), sourceIds = list("s1")))$body$created[[1]]
  gsea <- .fl_call(post, list(listId = rk$id, paradigm = "GSEA", tools = list(), sourceIds = list("s1")))$body$created[[1]]
  for (id in c(ora, gsea)) expect_false(is.null(e$from_json(e$get_run_row("w", id)$params_json)$listHash))
  e$db_exec("UPDATE runs SET status = 'complete' WHERE id = ?", list(gsea))
  e$db_exec("UPDATE lists SET ids_json = ?, scores_json = ? WHERE id = ?", list(e$to_json(.fl_genes[11:20]), e$to_json(1:10), rk$id))
  e$run_output <- function(ws, id) list(results = NULL, conversionTable = data.frame(input = .fl_genes[1:3], target = .fl_genes[1:3]))
  d <- .fl_call(details, id = gsea)$body
  expect_equal(d$inputSize, 3)
  expect_length(d$unmapped, 0)
})

test_that("L65: an unknown source or background list creates no runs", {
  e <- .fl_api_env()
  lst <- e$create_list("w", "L", .fl_genes[1:10])
  post <- .fl_route(e, "runs.R", "insert_run")
  # A deleted custom source, sent with a tool that would run.
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler"), sourceIds = list("deadbeef"), datasources = list("GO:BP")))
  expect_equal(got$status, 404)
  expect_equal(.fl_nruns(e), 0)
  # A missing background list for the second tool.
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler", "string"), datasources = list("GO:BP"),
                             perTool = list(string = list(backgroundListId = "gone"))))
  expect_equal(got$status, 404)
  expect_equal(.fl_nruns(e), 0)
  # The same with GSEA on a ranked list and custom gene sets.
  rk <- e$create_list("w", "R", .fl_genes, scores = seq(10, -9))
  got <- .fl_call(post, list(listId = rk$id, paradigm = "GSEA", tools = list("clusterprofiler"), sourceIds = list("deadbeef"), datasources = list("GO:BP")))
  expect_equal(got$status, 404)
  expect_equal(.fl_nruns(e), 0)
  # All IDs valid: the runs are made.
  e$get_source_sets <- function(ws, sid) list(name = "S", sets = list(list(id = "S1", name = "set", genes = .fl_genes[1:5])))
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler"), sourceIds = list("s1"), datasources = list("GO:BP")))
  expect_equal(got$status, 202)
  expect_length(got$body$created, 2)
  expect_equal(.fl_nruns(e), 2)
})

test_that("L69: reused and skipped tools do not count against the run limits", {
  e <- .fl_api_env()
  lst <- e$create_list("w", "L", .fl_genes[1:10])
  post <- .fl_route(e, "runs.R", "insert_run")
  body <- list(listId = lst$id, tools = list("gprofiler"), datasources = list("GO:BP"))
  first <- .fl_call(post, body)$body$created[[1]]
  e$FLAME_LIMITS$maxRuns <- 1L
  # The workspace is full, but the request only reuses a run and skips an unknown tool.
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler", "nosuchtool"), datasources = list("GO:BP")))
  expect_equal(got$status, 200)
  expect_equal(got$body$reused[[1]], first)
  expect_equal(got$body$skipped[[1]]$tool, "nosuchtool")
  # A request that would make a new run is refused, and makes none.
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler", "string"), datasources = list("GO:BP")))
  expect_equal(got$status, 409)
  expect_equal(.fl_nruns(e), 1)

  # The same for the active-job limit.
  e$FLAME_LIMITS$maxRuns <- 60L
  e$active_job_count <- function(ws) e$FLAME_LIMITS$maxActiveJobs
  expect_equal(.fl_call(post, body)$status, 200)
  got <- .fl_call(post, list(listId = lst$id, tools = list("string"), datasources = list("GO:BP")))
  expect_equal(got$status, 429)
  expect_equal(.fl_nruns(e), 1)
  # Below the limits, both new runs are made.
  e$active_job_count <- function(ws) 0L
  got <- .fl_call(post, list(listId = lst$id, tools = list("gprofiler", "string", "enrichr"), datasources = list("GO:BP")))
  expect_equal(got$status, 202)
  expect_length(got$body$reused, 1)
  expect_length(got$body$created, 2)
  expect_equal(.fl_nruns(e), 3)
})

test_that("L70: renaming a list renames its own runs, not those of a deleted list of that name", {
  e <- .fl_api_env()
  old <- e$create_list("w", "Up", .fl_genes[1:5])
  ins <- function(id, listId) e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_id, list_name, taxid, params_json, status, created)
                                         VALUES (?, 'w', 1, 1, 'g:Profiler', ?, 'Up', 9606, '{}', 'complete', 1)", list(id, listId))
  ins("r_old", old$id)
  e$db_exec("DELETE FROM lists WHERE id = ?", list(old$id))       # its runs are kept
  new <- e$create_list("w", "Up", .fl_genes[6:10])
  ins("r_new", new$id)
  ins("r_imported", NA_character_)                                # an imported run: no list id
  patch <- .fl_route(e, "lists.R", "UPDATE runs SET list_name")
  got <- .fl_call(patch, list(name = "Up (replicate 2)"), id = new$id)
  expect_equal(got$body$name, "Up (replicate 2)")
  names <- e$db_query("SELECT id, list_name FROM runs WHERE ws = ? ORDER BY id", list("w"))
  expect_equal(setNames(names$list_name, names$id),
               c(r_imported = "Up (replicate 2)", r_new = "Up (replicate 2)", r_old = "Up"))
})

test_that("L116: POST /lists keeps sourceListId and the cut-offs of a ranked split", {
  e <- .fl_api_env()
  post <- .fl_route(e, "lists.R", "sourceLists")
  meta <- function(m) {
    got <- .fl_call(post, list(name = paste("L", sample.int(1e6, 1)), ids = as.list(.fl_genes[1:5]), uniqueName = TRUE, meta = m))
    expect_equal(got$status, 201)
    raw <- e$db_query("SELECT meta_json FROM lists WHERE id = ?", list(got$body$id))$meta_json
    structure(e$from_json(raw), raw = raw)
  }
  m <- meta(list(method = "ranked-split", direction = "up", pairId = "p1", cutoffs = list(score = 1.5, top = 500), sourceListId = "abc123", junk = "x"))
  expect_equal(m$sourceListId, "abc123")
  expect_equal(m$cutoffs, list(score = 1.5, top = 500))
  expect_null(m$junk)
  # A volcano split keeps its two cut-offs as before.
  m <- meta(list(method = "volcano", direction = "down", pairId = "p2", cutoffs = list(log2fc = 1, pvalue = 0.05)))
  expect_equal(m$cutoffs, list(log2fc = 1, pvalue = 0.05))
  # Unsafe characters are removed, other cut-off keys dropped, non-numbers become null.
  m <- meta(list(sourceListId = "<script>ab", cutoffs = list(score = "x", evil = 3)))
  expect_equal(m$sourceListId, "scriptab")
  expect_match(attr(m, "raw"), '"cutoffs":{"score":null}', fixed = TRUE)
})
