# Renaming runs, analyses and variant annotations: PATCH routes, the titles shown, session files,
# comparison labels and the migration of older databases. Throwaway SQLite file; no network, no workers.

.rn_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

# The route handler of an api/routes file whose body mentions `marker`
.rn_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.rn_call <- function(handler, ws, body = NULL, postBody = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body, postBody = postBody), res = res, ...)
  list(status = res$status, body = out)
}

.rn_run <- function(e, ws, tool = "g:Profiler", key = "gprofiler") {
  out <- e$run_output_from_json(list(results = list(list(Source = "GO:BP", Term_ID = "GO:1", Function = "x", `P-value` = 0.01))))
  e$import_completed_run(ws, list(tool = tool, toolKey = key, listName = "DE", organismTaxId = 9606L), out)
}

.rn_analysis <- function(e, ws, id = "a1", label = "Kinases of DE") {
  e$db_exec("INSERT INTO analyses (id, ws, type, label, status, result_json, meta_json, created, finished)
             VALUES (?, ?, 'kinase', ?, 'complete', '{\"rows\":[]}', '{}', 1, 2)", list(id, ws, label))
  id
}

test_that("a run can be given its own title, and an empty one goes back to the automatic title", {
  e <- .rn_env(); ws <- e$create_workspace(); id <- .rn_run(e, ws)
  h <- .rn_route(e, "runs.R", "\"run name\"")
  r0 <- e$run_row_to_obj(e$get_run_row(ws, id))
  expect_equal(r0$title, "g:Profiler (1)"); expect_equal(r0$autoTitle, "g:Profiler (1)"); expect_null(r0$name)

  r <- .rn_call(h, ws, list(name = "  GO,\tstrict threshold  "), id = id)
  expect_equal(r$status, 200L)
  expect_equal(r$body$title, "GO,strict threshold")          # control characters dropped, spaces trimmed
  expect_equal(r$body$name, "GO,strict threshold"); expect_equal(r$body$autoTitle, "g:Profiler (1)")
  expect_equal(e$run_row_to_obj(e$get_run_row(ws, id))$title, "GO,strict threshold")

  for (empty in list("", "   ", NULL)) {
    .rn_call(h, ws, list(name = "x"), id = id)
    r <- .rn_call(h, ws, if (is.null(empty)) list(name = NULL) else list(name = empty), id = id)
    expect_equal(r$status, 200L); expect_equal(r$body$title, "g:Profiler (1)"); expect_null(r$body$name)
  }
  expect_true(is.na(e$db_query("SELECT name FROM runs WHERE ws = ? AND id = ?", list(ws, id))$name))

  expect_equal(.rn_call(h, ws, list(), id = id)$status, 400L)                          # no name field at all
  r <- .rn_call(h, ws, list(name = strrep("a", 81)), id = id)
  expect_equal(r$status, 400L); expect_match(r$body$error, "at most 80")
  expect_equal(.rn_call(h, ws, list(name = "x"), id = "nope")$status, 404L)
  other <- e$create_workspace()
  expect_equal(.rn_call(h, other, list(name = "x"), id = id)$status, 404L)            # another workspace's run
})

test_that("an analysis can be renamed; its label is the new title and autoLabel keeps the automatic one", {
  e <- .rn_env(); ws <- e$create_workspace(); id <- .rn_analysis(e, ws)
  h <- .rn_route(e, "analyses.R", "\"analysis name\"")
  r <- .rn_call(h, ws, list(name = "Kinases, up genes"), id = id)
  expect_equal(r$status, 200L)
  expect_equal(r$body$label, "Kinases, up genes"); expect_equal(r$body$autoLabel, "Kinases of DE"); expect_equal(r$body$name, "Kinases, up genes")
  st <- e$task_state(ws, id)
  expect_equal(st$label, "Kinases, up genes"); expect_equal(st$result, list(rows = list()))
  r <- .rn_call(h, ws, list(name = ""), id = id)
  expect_equal(r$body$label, "Kinases of DE"); expect_null(r$body$name)
  expect_equal(.rn_call(h, ws, list(name = "x"), id = "nope")$status, 404L)
})

test_that("a variant annotation can be renamed but not left without a name", {
  e <- .rn_env(); ws <- e$create_workspace()
  e$db_exec("INSERT INTO variant_analyses (id, ws, name, taxid, status, input_count, created) VALUES ('v1', ?, 'Variants', 9606, 'complete', 3, 1)", list(ws))
  h <- .rn_route(e, "variants.R", "UPDATE variant_analyses SET name")
  r <- .rn_call(h, ws, list(name = "Asthma GWAS hits"), id = "v1")
  expect_equal(r$status, 200L); expect_equal(r$body$name, "Asthma GWAS hits"); expect_equal(r$body$inputCount, 3L)
  expect_equal(e$db_query("SELECT name FROM variant_analyses WHERE ws = ? AND id = 'v1'", list(ws))$name, "Asthma GWAS hits")
  expect_equal(.rn_call(h, ws, list(name = " "), id = "v1")$status, 400L)
  expect_equal(.rn_call(h, ws, list(name = "x"), id = "v9")$status, 404L)
})

test_that("session files keep the titles, and files without them still load", {
  e <- .rn_env(); ws <- e$create_workspace()
  id <- .rn_run(e, ws); .rn_run(e, ws, "Enrichr", "enrichr")
  .rn_analysis(e, ws, "a1"); .rn_analysis(e, ws, "a2", "Transcription factors of DE")
  e$db_exec("UPDATE runs SET name = 'My run' WHERE ws = ? AND id = ?", list(ws, id))
  e$db_exec("UPDATE analyses SET name = 'My kinases' WHERE ws = ? AND id = 'a1'", list(ws))
  exp <- .rn_route(e, "workspace.R", "last_export")
  imp <- .rn_route(e, "workspace.R", "req$postBody")
  file <- .rn_call(exp, ws)$body
  titles <- vapply(file$runs, `[[`, "", "title")
  expect_setequal(titles, c("My run", "Enrichr (1)"))
  a1 <- Filter(function(a) identical(a$autoLabel, "Kinases of DE"), file$analyses)[[1]]
  expect_equal(a1$label, "My kinases"); expect_equal(a1$name, "My kinases")   # older Flame versions read `label`

  ws2 <- e$create_workspace()
  json <- e$to_json(file)
  r <- .rn_call(imp, ws2, postBody = json, mode = "add")
  expect_equal(r$status, 200L); expect_equal(r$body$runs, 2L); expect_equal(r$body$analyses, 2L)
  runs <- e$db_query("SELECT tool, name FROM runs WHERE ws = ? ORDER BY tool", list(ws2))
  expect_equal(runs$name, c(NA, "My run"))
  an <- e$db_query("SELECT label, name FROM analyses WHERE ws = ? ORDER BY label", list(ws2))
  expect_equal(an$label, c("Kinases of DE", "Transcription factors of DE")); expect_equal(an$name, c("My kinases", NA))

  # A file from before renaming: label only, no name.
  ws3 <- e$create_workspace()
  old <- e$to_json(list(format = "flame-session", version = 2L, lists = list(), sources = list(), runs = list(), variants = list(),
                        analyses = list(list(type = "tf", label = "Transcription factors of X", result = list(rows = list())))))
  expect_equal(.rn_call(imp, ws3, postBody = old, mode = "add")$status, 200L)
  st <- e$task_state(ws3, e$db_query("SELECT id FROM analyses WHERE ws = ?", list(ws3))$id)
  expect_equal(st$label, "Transcription factors of X"); expect_null(st$name)
})

test_that("a rename counts as an unsaved change of the workspace", {
  e <- .rn_env(); ws <- e$create_workspace(); id <- .rn_run(e, ws); .rn_analysis(e, ws)
  f0 <- e$workspace_fingerprint(ws)
  e$db_exec("UPDATE runs SET name = 'x' WHERE ws = ? AND id = ?", list(ws, id))
  f1 <- e$workspace_fingerprint(ws); expect_false(identical(f0, f1))
  e$db_exec("UPDATE analyses SET name = 'y' WHERE ws = ?", list(ws))
  expect_false(identical(f1, e$workspace_fingerprint(ws)))
})

test_that("comparisons label a run by its own title, or by tool and number", {
  expect_equal(compare_run_label(list(toolName = "g:Profiler", displayNumber = 3L)), "g:Profiler (3)")
  expect_equal(compare_run_label(list(toolName = "g:Profiler", displayNumber = 3L, runLabel = "Strict GO")), "Strict GO")
  run <- list(id = "r1", tool = "g:Profiler", displayNumber = 2L, organism = 9606L, label = "Strict GO", paradigm = "ORA",
              listName = "DE", inputIds = c("TP53", "MDM2"), params = list(threshold = 0.05),
              results = data.frame(Source = "GO:BP", Term_ID = "GO:1", Function = "x", `P-value` = 0.01, check.names = FALSE))
  expect_equal(.rebuild_session(run)$getParameters()$runLabel, "Strict GO")
  run$label <- NULL
  expect_null(.rebuild_session(run)$getParameters()$runLabel)
})

test_that("an older database gets the name columns", {
  root <- normalizePath(testthat::test_path("..", ".."))
  path <- tempfile(fileext = ".sqlite")
  schema <- readLines(file.path(root, "api", "schema.sql"), warn = FALSE)
  old <- schema[!grepl("^\\s*name\\s+TEXT,\\s+--", schema)]      # the schema before renaming
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  for (s in strsplit(paste(old[!grepl("^\\s*--", old)], collapse = "\n"), ";")[[1]]) if (nzchar(trimws(s))) DBI::dbExecute(con, s)
  expect_false("name" %in% DBI::dbListFields(con, "runs"))
  DBI::dbDisconnect(con)
  withr::local_envvar(FLAME_DB = path)
  e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  expect_true("name" %in% DBI::dbListFields(e$db(), "runs"))
  expect_true("name" %in% DBI::dbListFields(e$db(), "analyses"))
  expect_true("name" %in% DBI::dbListFields(e$db(), "variant_analyses"))   # had one already
})

test_that("the workspace summary and the run list show a run's own title", {
  e <- .rn_env(); ws <- e$create_workspace(); id <- .rn_run(e, ws)
  e$db_exec("UPDATE runs SET name = 'Strict GO' WHERE ws = ? AND id = ?", list(ws, id))
  summary <- .rn_call(.rn_route(e, "workspace.R", "SELECT created, last_seen, email FROM workspaces"), ws)$body
  expect_equal(summary$runs[[1]]$title, "Strict GO"); expect_equal(summary$runs[[1]]$autoTitle, "g:Profiler (1)")
  runs <- .rn_call(.rn_route(e, "runs.R", "FROM runs WHERE ws = ? ORDER BY seq"), ws)$body
  expect_equal(runs[[1]]$title, "Strict GO"); expect_equal(runs[[1]]$name, "Strict GO")
})

test_that("comparison labels are unique and never empty, even for repeated or non-Latin titles", {
  meta <- list(a = list(toolName = "g:Profiler", displayNumber = 1L, runLabel = "Up genes"),
               b = list(toolName = "g:Profiler", displayNumber = 2L, runLabel = "up genes"),
               c = list(toolName = "Enrichr", displayNumber = 1L, runLabel = NULL),
               d = list(toolName = "STRING", displayNumber = 1L, runLabel = "Enrichr (1)"),
               e = list(toolName = "PANTHER", displayNumber = 1L, runLabel = "  "))
  lab <- compare_unique_labels(meta)
  expect_equal(unname(lab), c("Up genes · g:Profiler (1)", "up genes · g:Profiler (2)", "Enrichr (1)", "Enrichr (1) · STRING (1)", "PANTHER (1)"))
  expect_equal(anyDuplicated(tolower(lab)), 0L)
  runs <- list(list(label = "Κινάσες", tool = "g:Profiler", displayNumber = 1L),
               list(label = "A!", tool = "Enrichr", displayNumber = 1L), list(label = "A?", tool = "STRING", displayNumber = 1L))
  ex <- compare_export_labels(runs)
  expect_equal(ex[1], "gProfiler (1)"); expect_true(all(nzchar(ex))); expect_equal(anyDuplicated(ex), 0L)
})

test_that("a metabolite analysis passes its title to the run it became, now and when renamed later", {
  e <- .rn_env(); ws <- e$create_workspace()
  e$db_exec("INSERT INTO analyses (id, ws, type, label, name, status, result_json, meta_json, created, finished)
             VALUES ('m1', ?, 'metabolites', 'Metabolites of X', 'Prostate metabolites', 'complete', ?, '{\"name\":\"X\",\"taxid\":9606}', 1, 2)",
            list(ws, e$.task_json(list(results = list(list(Source = "KEGG", Term_ID = "hsa00010", Function = "Glycolysis", `P-value` = 0.01))))))
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", "analyses.R"))) eval(x, env)
  st <- env$.finish_metabolites(ws, e$task_state(ws, "m1"))
  expect_equal(e$run_row_to_obj(e$get_run_row(ws, st$runId))$title, "Prostate metabolites")
  h <- .rn_route(e, "analyses.R", "\"analysis name\"")
  .rn_call(h, ws, list(name = "Tumour metabolites"), id = "m1")
  expect_equal(e$run_row_to_obj(e$get_run_row(ws, st$runId))$title, "Tumour metabolites")
  .rn_call(h, ws, list(name = ""), id = "m1")
  expect_equal(e$run_row_to_obj(e$get_run_row(ws, st$runId))$title, "KEGG compounds (1)")
})

test_that("a comparison of runs with the same title (with a comma) keeps them apart and counts them right", {
  mk <- function(id, tool, label) {
    r <- fake_results()[0, ]; ids <- c("GO:1", "GO:2"); r <- r[rep(1, 2), ]
    r$Source <- "GO:BP"; r$Term_ID <- ids; r$Term_ID_noLinks <- ids; r$Function <- paste("term", ids)
    r$`P-value` <- c(1e-5, 1e-3); r$`-log10Pvalue` <- -log10(r$`P-value`); r$`Term Size` <- 50
    r$`Intersection Size` <- 3; r$`Positive Hits` <- "A,B,C"; r$link <- NA
    list(id = id, tool = tool, displayNumber = 1, organism = 9606, listName = "L", analyteType = "GENE", label = label,
         inputIds = LETTERS[1:10], params = list(datasources = "GO:BP", threshold = 0.05, metric = "fdr"),
         results = r, conversionTable = data.frame(input = LETTERS, target = LETTERS, name = LETTERS), backgroundSize = 20000L)
  }
  cs <- suppressMessages(build_comparison(list(mk("a_1", "gProfiler", "Up, strict"), mk("b_1", "STRING", "Up, strict"), mk("c_1", "Enrichr", NULL))))
  labels <- vapply(comparison_runs_meta(cs), `[[`, "", "label")
  expect_setequal(labels, c("Up, strict · gProfiler (1)", "Up, strict · STRING (1)", "Enrichr (1)"))
  expect_true(all(vapply(comparison_runs_meta(cs), function(r) r$custom == (r$label != "Enrichr (1)"), TRUE)))
  v <- comparison_view(cs, "bubble", top = "all", sortBy = "-log10Pvalue")
  t1 <- Filter(function(t) t$id == "GO:1", v$terms)[[1]]
  expect_match(t1$tools, "Up, strict · gProfiler (1)", fixed = TRUE)
  expect_equal(max(cs$getResults()$Rank), 3)      # three runs found GO:1, though the titles hold commas
})
