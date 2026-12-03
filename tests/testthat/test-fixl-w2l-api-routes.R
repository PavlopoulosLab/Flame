# Review items L72 (overview-terms rejects an unknown kind), L73 (the STRING score must be 150, 400,
# 700 or 900) and L96 (network modules use the STRING network type that was asked for).
# Route handlers run against a throwaway SQLite file; no network, no workers.

.w2_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

# The route handler in an api/routes file whose body mentions `marker`
.w2_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.w2_call <- function(handler, ws = "", body = NULL) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res)
  list(status = res$status, body = out)
}

.w2_list <- function(e) {
  ws <- e$create_workspace()
  e$create_list(ws, "genes", c("TP53", "MDM2", "CDKN1A"))
  list(ws = ws, lid = e$db_query("SELECT id FROM lists WHERE ws = ?", list(ws))$id)
}

test_that("L73: /utilities/ppi and /ppi/arena3d reject a STRING score STRING does not offer", {
  e <- .w2_env()
  w <- .w2_list(e)
  queued <- NULL
  e$fetch_async <- function(res, expr, args = list(), ...) { queued <<- args; "queued" }
  for (m in c("out <- ppi_network", "arena3d_open")) {
    h <- .w2_route(e, "utilities.R", m)
    for (bad in list(500, 999, "high", 0)) {
      r <- .w2_call(h, w$ws, list(listId = w$lid, score = bad))
      expect_equal(r$status, 400, info = paste(m, bad))
      expect_match(r$body$error, "150, 400, 700 or 900", info = m)
    }
    queued <- NULL
    expect_equal(.w2_call(h, w$ws, list(listId = w$lid, score = 900))$status, 200)
    expect_identical(queued$sc, 900L)
    expect_equal(.w2_call(h, w$ws, list(listId = w$lid))$status, 200)
    expect_identical(queued$sc, 400L)   # the default
  }
})

test_that("L73 and L96: /analyses modules checks the score and passes the network type on", {
  e <- .w2_env()
  w <- .w2_list(e)
  sent <- NULL
  e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { sent <<- list(fn = fn, args = args, meta = meta); "task1" }
  h <- .w2_route(e, "analyses.R", "ppi_modules")
  r <- .w2_call(h, w$ws, list(type = "modules", listId = w$lid, score = 550))
  expect_equal(r$status, 400)
  expect_match(r$body$error, "150, 400, 700 or 900")
  expect_null(sent)

  .w2_call(h, w$ws, list(type = "modules", listId = w$lid, score = 400, networkType = "physical"))
  expect_identical(sent$fn, "ppi_modules")
  expect_identical(sent$args$score, 400L)
  expect_identical(sent$args$networkType, "physical")
  expect_identical(sent$meta$networkType, "physical")

  .w2_call(h, w$ws, list(type = "modules", listId = w$lid))
  expect_identical(sent$args$score, 700L)              # the modules default
  expect_identical(sent$args$networkType, "functional")
})

test_that("L96: ppi_modules fetches the STRING network type it is given", {
  genes <- paste0("G", 1:5)
  p <- utils::combn(genes, 2)
  e <- data.frame(from = p[1, ], to = p[2, ], score = 0.9, stringsAsFactors = FALSE)
  asked <- NULL
  local_mocked_bindings(ppi_network = function(ids, taxid, networkType, networkEdges, score) { asked <<- c(asked, networkType); list(edges = e) },
                        flame_progress = function(...) invisible(NULL))
  local_mocked_bindings(gost = function(...) list(result = NULL), .package = "gprofiler2")
  r <- ppi_modules(genes, 9606L, networkType = "physical")
  expect_identical(asked, "physical")
  expect_match(r$method, "STRING physical network")
  r <- ppi_modules(genes, 9606L)
  expect_identical(asked[2], "functional")
  expect_match(r$method, "STRING functional network")
})

test_that("L72: overview-terms rejects an unknown kind instead of answering for bubble", {
  e <- .w2_env()
  ws <- e$create_workspace()
  h <- .w2_route(e, "comparisons.R", "comparison_overview_terms")
  for (k in list("found", "", NULL)) {
    r <- .w2_call(h, ws, list(runIds = list("a", "b"), kind = k, metric = "termsFound"))
    expect_equal(r$status, 400)
    expect_match(r$body$error, "kind must be bubble or pin")
  }
  # A known kind goes on to the runs (here missing, so not a 400 about the kind).
  r <- .w2_call(h, ws, list(runIds = list("a", "b"), kind = "pin", metric = "consensus"))
  expect_false(grepl("kind must", r$body$error %||% ""))
})
