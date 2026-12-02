# Regression tests for the API's analysis-task collector (H18) and the web
# app's Content-Security-Policy (H28). Both live in api/, so they are sourced
# here with the database calls stubbed out; no network or daemons are needed.

api_file <- function(f) testthat::test_path("..", "..", "api", f)

test_that("a crashed analysis worker becomes an error row and leaves the active count (H18)", {
  env <- new.env(parent = asNamespace("flame"))
  sys.source(api_file("jobs.R"), envir = env)
  writes <- list()
  env$db_exec <- function(sql, params = list()) { writes[[length(writes) + 1]] <<- list(sql = sql, params = params); 1L }
  env$now_s <- function() 100
  # A worker killed by the OS (out of memory, connection reset) gives an errorValue.
  crashed <- structure(19L, class = c("errorValue", "try-error"))
  env$.flame_tasks[["t1"]] <- list(ws = "w", m = list(data = crashed), progress = tempfile())
  expect_equal(env$active_task_count("w"), 1)
  expect_true(env$.task_collect("w", "t1"))
  expect_length(writes, 1)
  expect_match(writes[[1]]$sql, "status = 'error'")
  expect_match(writes[[1]]$params[[1]], "stopped unexpectedly")
  expect_null(env$.flame_tasks[["t1"]])
  expect_equal(env$active_task_count("w"), 0)
  # An error raised inside the analysis still reports its own message.
  err <- structure("boom", class = c("miraiError", "errorValue", "try-error"),
                   condition = simpleError("boom"), message = "boom")
  if (!mirai::is_mirai_error(err)) skip("cannot build a miraiError with this mirai version")
  env$.flame_tasks[["t2"]] <- list(ws = "w", m = list(data = err), progress = tempfile())
  expect_true(env$.task_collect("w", "t2"))
  expect_equal(writes[[2]]$params[[1]], "boom")
})

test_that("the production CSP lets Plotly WebGL (regl) compile its draw code (H28)", {
  exprs <- parse(api_file("run.R"))
  def <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("CSP")), as.list(exprs))
  expect_length(def, 1)
  csp <- eval(def[[1]][[3]], baseenv())
  script <- grep("^script-src ", strsplit(csp, ";\\s*")[[1]], value = TRUE)
  expect_length(script, 1)
  expect_match(script, "'unsafe-eval'", fixed = TRUE)
  # The rest of the policy stays strict.
  expect_match(csp, "object-src 'none'", fixed = TRUE)
  expect_match(csp, "frame-ancestors 'none'", fixed = TRUE)
  expect_false(grepl("unsafe-inline", script))
})

test_that("the CSP allows frames only from YouTube's privacy-enhanced domain (Home page video)", {
  exprs <- parse(api_file("run.R"))
  def <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("CSP")), as.list(exprs))
  csp <- eval(def[[1]][[3]], baseenv())
  frame <- grep("^frame-src ", strsplit(csp, ";\\s*")[[1]], value = TRUE)
  expect_identical(frame, "frame-src https://www.youtube-nocookie.com")
  expect_false(grepl("www.youtube.com", csp, fixed = TRUE))
  expect_match(csp, "frame-ancestors 'none'", fixed = TRUE)
})
