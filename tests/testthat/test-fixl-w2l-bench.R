# Second-wave low-severity fixes: Bench Data "Which test?" (normality) step.

test_that("L55: 'Which test?' checks the western log2 ratios that are analysed", {
  e <- example_input("bench_western")
  n <- bench_normality(e$text, e$fileName, helper = "western", loading = "ACTB")
  a <- bench_analyse(e$text, e$fileName, helper = "western", loading = "ACTB")
  # the loading row is not tested; the values are on a log2 scale (no lognormal check, no log suggestion)
  targets <- vapply(n$rows, `[[`, "", "target")
  expect_false("ACTB" %in% targets)
  expect_setequal(targets, vapply(a$targets, `[[`, "", "target"))
  expect_true(n$log)
  expect_false(n$recommendation$log)
  expect_true(all(vapply(n$rows[[1]]$groups, function(g) is.na(g$lognormal), TRUE)))
  # the QQ points are the log2 ratios to the loading row, as .bench_transform computes them
  p <- bench_parse(e$text, e$fileName)
  d <- .bench_transform(p, "western", loading = "ACTB")
  g1 <- n$rows[[1]]$groups[[1]]
  x <- d$y[d$target == targets[1] & d$group == g1$group]
  expect_equal(g1$n, length(x))
  expect_equal(g1$qq$sample, signif(sort(x), 6))
  # without the helper, the raw intensities (and the loading row) are checked, as before
  raw <- bench_normality(e$text, e$fileName)
  expect_true("ACTB" %in% vapply(raw$rows, `[[`, "", "target"))
  expect_false(raw$log)
})

test_that("L55: qPCR -ΔCt values are checked on their own scale; unknown helpers change nothing", {
  q <- example_input("bench_qpcr")
  n <- bench_normality(q$text, q$fileName, helper = "qpcr", refs = c("GAPDH", "ACTB"))
  targets <- vapply(n$rows, `[[`, "", "target")
  expect_false(any(c("GAPDH", "ACTB") %in% targets))
  expect_true(n$log)
  expect_error(bench_normality(q$text, q$fileName, helper = "qpcr"), "reference gene")
  e <- example_input("bench_western")
  expect_error(bench_normality(e$text, e$fileName, helper = "western"), "loading control")
  expect_equal(bench_normality(e$text, e$fileName, helper = "facs"), bench_normality(e$text, e$fileName))
  # a column table has no loading row
  expect_error(bench_normality("A\tB\n1\t2\n2\t3\n3\t4", "c.tsv", helper = "western", loading = "x"), "grouped table")
})

test_that("L55: POST /bench/normality passes helper, refs and loading on", {
  exprs <- parse(testthat::test_path("..", "..", "api", "routes", "inputs.R"))
  fns <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("function")) &&
                  any(grepl("bench_normality(", deparse(x), fixed = TRUE)), as.list(exprs))
  expect_length(fns, 1)
  env <- new.env(parent = asNamespace("flame"))
  env$body_of <- function(req) req$body
  env$.text_arg <- function(b) b$text
  env$.fetch_here <- function(res, expr) expr
  route <- eval(fns[[1]], env)
  e <- example_input("bench_western")
  out <- route(list(body = list(text = e$text, fileName = e$fileName, helper = "western", loading = "ACTB")), NULL)
  expect_equal(out, bench_normality(e$text, e$fileName, helper = "western", loading = "ACTB"))
  expect_true(out$log)
  plain <- route(list(body = list(text = e$text, fileName = e$fileName)), NULL)
  expect_false(plain$log)
})
