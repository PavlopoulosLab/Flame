# A group with the same value in every replicate (a control set to 100): the suggested test must not pool its
# zero spread (Student's t, ordinary ANOVA) and must be one that runs.

test_that("two groups with a constant control: Welch's t is kept (= one-sample t against the constant)", {
  txt <- "Ctrl\tA\n100\t112\n100\t131\n100\t104"
  n <- bench_normality(txt, "c.tsv")
  expect_equal(n$recommendation$test, "t_welch")
  why <- unlist(n$recommendation$why)
  expect_true(any(grepl("every value is the same", why)))
  expect_true(any(grepl("one-sample t test", why)))
  expect_false(any(grepl("ordinary test is used", why)))
  r <- bench_analyse(txt, "c.tsv", test = "t_welch")
  expect_equal(r$targets[[1]]$comparisons[[1]]$p, t.test(c(112, 131, 104), mu = 100)$p.value)
})

test_that("a constant control with n = 2 is recognised as flat, and the suggested test runs", {
  txt <- "Ctrl\tA\tB\n100\t50\t5\n100\t50.5\t40\n\t51\t60\n\t51.5\t95"
  n <- bench_normality(txt, "c.tsv")
  expect_true(n$rows[[1]]$groups[[1]]$flat)
  expect_null(n$rows[[1]]$equalSD)
  expect_equal(n$recommendation$test, "bf_anova")
  r <- bench_analyse(txt, "c.tsv", test = n$recommendation$test)
  expect_null(r$targets[[1]]$error)
  expect_true(length(r$targets[[1]]$comparisons) > 0)
})

test_that("a flat group in one row keeps the unequal-SD evidence of the other rows", {
  set.seed(3)
  g <- function(x) paste(x, collapse = "\t")
  hdr <- paste("Readout", g(paste("Ctrl", 1:6)), g(paste("A", 1:6)), g(paste("B", 1:6)), sep = "\t")
  r1 <- paste("Pct", g(rep(100, 6)), g(c(80, 85, 90, 95, 88, 83)), g(c(60, 70, 65, 75, 68, 62)), sep = "\t")
  r2 <- paste("Raw", g(c(10, 10.2, 9.8, 10.1, 9.9, 10)), g(c(20, 20.5, 19.5, 20.2, 19.8, 20)), g(c(5, 45, 25, 35, 15, 30)), sep = "\t")
  only2 <- bench_normality(paste(hdr, r2, sep = "\n"), "r.tsv")
  expect_equal(only2$recommendation$test, "welch_anova")
  both <- bench_normality(paste(hdr, r1, r2, sep = "\n"), "r.tsv")
  expect_equal(both$recommendation$test, "bf_anova")             # not ordinary ANOVA
  why <- unlist(both$recommendation$why)
  expect_true(any(grepl("SDs differ", why)))
  expect_null(both$rows[[1]]$equalSD)
  expect_false(is.null(both$rows[[2]]$equalSD))
})

test_that("no flat group: the usual Student / Welch choice is unchanged", {
  a <- round(qnorm(ppoints(10)) + 10, 4); b <- round(qnorm(ppoints(10)) * 1.1 + 12, 4)
  n <- bench_normality(paste(c("A\tB", paste(a, b, sep = "\t")), collapse = "\n"), "c.tsv")
  expect_equal(n$recommendation$test, "t_unpaired")
  expect_false(any(vapply(n$rows[[1]]$groups, function(g) g$flat, TRUE)))
})
