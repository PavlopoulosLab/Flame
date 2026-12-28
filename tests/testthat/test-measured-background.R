# Lists picked from a table of measured genes are linked to those genes as their background.
.mb_env <- function() {
  root <- normalizePath(testthat::test_path("..", "..")); e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite")); suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w")); e$require_workspace <- function(req) "w"
  env <- new.env(parent = e)
  for (x in parse(file.path(root, "api", "routes", "lists.R"))) { v <- eval(x, env); if (is.function(v) && any(grepl("measuredIds", deparse(body(v)), fixed = TRUE))) e$create_route <- v }
  e$post <- function(...) { res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL); out <- e$create_route(req = list(HTTP_X_FLAME_WORKSPACE = "", body = list(...)), res = res); c(out, list(httpStatus = res$status)) }
  e$n_lists <- function() e$db_query("SELECT COUNT(*) AS n FROM lists WHERE ws = ?", list("w"))$n
  e
}
genes <- function(n) paste0("GENE", seq_len(n))

test_that("the table's genes are kept once and linked to every list picked from it", {
  e <- .mb_env()
  up <- e$post(name = "up", ids = genes(100), organismTaxId = 9606L, meta = list(method = "volcano"), measuredIds = genes(5000), measuredName = "RNA-seq")
  down <- e$post(name = "down", ids = genes(300)[201:300], organismTaxId = 9606L, meta = list(method = "volcano"), measuredIds = rev(genes(5000)), measuredName = "RNA-seq")
  expect_equal(up$httpStatus, 201); expect_equal(up$meta$backgroundListId, down$meta$backgroundListId); expect_equal(e$n_lists(), 3)
  bg <- e$list_row_to_obj(e$get_list("w", up$meta$backgroundListId))
  expect_equal(c(bg$name, bg$meta$role), c("Measured genes: RNA-seq", "background")); expect_equal(bg$size, 5000)
  mouse <- e$post(name = "mouse", ids = genes(100), organismTaxId = 10090L, measuredIds = genes(5000))
  expect_false(mouse$meta$backgroundListId == bg$id)
})

test_that("a table that looks filtered is not used, and the list says why", {
  e <- .mb_env()
  a <- e$post(name = "a", ids = genes(100), organismTaxId = 9606L, measuredIds = genes(500)); expect_null(a$meta$backgroundListId); expect_match(a$meta$backgroundNote, "only 500 genes")
  b <- e$post(name = "b", ids = genes(2000), organismTaxId = 9606L, measuredIds = genes(3000)); expect_null(b$meta$backgroundListId); expect_match(b$meta$backgroundNote, "more than half")
  d <- e$post(name = "d", ids = paste0("X", 1:50), organismTaxId = 9606L, measuredIds = genes(3000)); expect_match(d$meta$backgroundNote, "not in the table")
  expect_equal(e$n_lists(), 3)
})

test_that("lists split from a ranked list use its genes; unknown backgrounds are dropped", {
  e <- .mb_env()
  r <- e$post(name = "ranked", ids = genes(4000), scores = seq(5, -5, length.out = 4000), organismTaxId = 9606L)
  s <- e$post(name = "split", ids = genes(200), organismTaxId = 9606L, meta = list(sourceListId = r$id)); expect_equal(s$meta$backgroundListId, r$id)
  x <- e$post(name = "x", ids = genes(200), organismTaxId = 9606L, meta = list(backgroundListId = "nosuchlist")); expect_null(x$meta$backgroundListId)
})

test_that("backgrounds do not take the place of lists to analyse", {
  e <- .mb_env(); e$FLAME_LIMITS$maxLists <- 2L
  e$post(name = "a", ids = genes(100), organismTaxId = 9606L, measuredIds = genes(5000)); b <- e$post(name = "b", ids = genes(150), organismTaxId = 9606L, measuredIds = genes(5000))
  expect_equal(b$httpStatus, 201); expect_equal(e$n_lists(), 3)
  expect_equal(e$post(name = "c", ids = genes(20), organismTaxId = 9606L)$httpStatus, 409)
})

test_that("choosing a background does not change the default correction", {
  for (t in names(TOOLS)) expect_equal(normalize_tool_metric(t, NULL, TRUE), normalize_tool_metric(t, NULL, FALSE), info = t)
})
