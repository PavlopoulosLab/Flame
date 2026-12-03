test_that("NKT example: WT vs KO within each subset, or swapped, the subsets within WT and within KO", {
  e <- example_input("bench_nkt")
  a <- bench_analyse(e$text, e$fileName)
  expect_equal(unlist(a$groups), c("WT", "KO"))
  expect_equal(vapply(a$targets, `[[`, "", "target"), c("NKT1", "NKT2", "NKT17"))
  expect_false(a$swapped)
  s <- bench_analyse(e$text, e$fileName, swap = TRUE, allPairs = TRUE)
  expect_true(s$swapped)
  expect_equal(unlist(s$groups), c("NKT1", "NKT2", "NKT17"))
  expect_equal(vapply(s$targets, `[[`, "", "target"), c("WT", "KO"))
  # every mouse keeps its values: WT 1's NKT2 value is still 11.8, now in group NKT2 of target WT
  wt <- s$targets[[1]]$values
  v <- Filter(function(x) x$sample == "WT 1" && x$group == "NKT2", wt)
  expect_equal(v[[1]]$value, 11.8)
  # NKT1 dominates in WT, so NKT1 vs NKT2 is significant there
  c12 <- Filter(function(c) setequal(c(c$a, c$b), c("NKT1", "NKT2")), s$targets[[1]]$comparisons)[[1]]
  expect_lt(c12$p, 0.001)
})

test_that("swapped: a repeated-measures test pairs the subsets of the same mouse", {
  e <- example_input("bench_nkt")
  p <- .bench_swap(bench_parse(e$text, e$fileName))
  d <- p$data[p$data$target == "KO", ]
  # one pair per mouse, with one value in each of the three subsets
  expect_true(all(table(d$pair) == 3))
  expect_true(all(tapply(d$sample, d$pair, function(x) length(unique(x))) == 1))
  s <- bench_analyse(e$text, e$fileName, swap = TRUE, test = "rm_anova")
  expect_true(s$paired)
})

test_that("swap: refused for column tables, helpers, or a single row; sample groups set by the user still apply", {
  expect_error(bench_analyse("A\tB\n1\t2\n2\t3\n3\t4", "x.tsv", swap = TRUE), "grouped table")
  e <- example_input("bench_western")
  expect_error(bench_analyse(e$text, e$fileName, helper = "western", loading = "ACTB", swap = TRUE), "values that are ready")
  expect_error(bench_analyse("Gene\tA 1\tA 2\tB 1\tB 2\nX\t1\t2\t3\t4", "x.tsv", swap = TRUE), "at least two rows")
  e <- example_input("bench_nkt")
  g <- list(Wildtype = c("WT 1", "WT 2", "WT 3"), Knockout = c("KO 1", "KO 2", "KO 3"))     # WT 4 and KO 4 left out
  s <- bench_analyse(e$text, e$fileName, swap = TRUE, sampleGroups = g)
  expect_equal(vapply(s$targets, `[[`, "", "target"), c("Wildtype", "Knockout"))
  expect_false(any(vapply(s$targets[[1]]$values, `[[`, "", "sample") == "WT 4"))
})

test_that("'Which test?' follows the swap", {
  e <- example_input("bench_nkt")
  n <- bench_normality(e$text, e$fileName, swap = TRUE)
  expect_equal(vapply(n$rows, `[[`, "", "target"), c("WT", "KO"))
  expect_error(bench_normality(e$text, e$fileName, swap = TRUE, helper = "western", loading = "NKT1"), "values that are ready")
})

test_that("normality: Prism's statistics, and a column with no variation", {
  x <- c(2443.8826, 2178.0892, 2056.3825, 1904.4742, 1629.8708, 1839.1264, 1880.8857, 1642.8609)
  expect_equal(round(.norm_anderson(x)$stat, 4), 0.2511); expect_equal(round(.norm_anderson(x)$p, 4), 0.6333)
  expect_equal(round(.norm_dagostino(x)$stat, 4), 0.9682); expect_equal(round(.norm_shapiro(x)$stat, 4), 0.9398)
  expect_equal(round(.norm_lilliefors(x)$stat, 4), 0.1867)
  flat <- .norm_lilliefors(rep(100, 8)); expect_equal(flat$stat, 1); expect_equal(flat$p, 0)
  n <- bench_normality(paste0("0\tA\n", paste(100, round(x), sep = "\t", collapse = "\n")))
  g <- n$rows[[1]]$groups
  expect_equal(g[[1]]$tests$shapiro$status, "invalid"); expect_equal(g[[1]]$tests$ks$stat, 1); expect_equal(g[[2]]$tests$dagostino$status, "ok")
})

test_that("Tukey all pairs gives Prism's q, SE and DF", {
  txt <- "0\tTGF-b\tTGF-bDP\n100\t2443.8826\t443.10741\n100\t2178.0892\t210.61133\n100\t2056.3825\t346.70687\n100\t1904.4742\t262.78896\n100\t1629.8708\t698.22816\n100\t1839.1264\t654.5609\n100\t1880.8857\t352.88186\n100\t1642.8609\t511.81089"
  cm <- bench_analyse(txt, test = "anova", posthoc = "tukey", allPairs = TRUE)$targets[[1]]$comparisons
  expect_equal(length(cm), 3)
  expect_equal(round(cm[[1]]$stat, 2), 27.81); expect_equal(round(cm[[1]]$se, 2), 93.93); expect_equal(cm[[1]]$df, 21); expect_equal(cm[[1]]$statName, "q")
})

test_that("normality: a control with the same value everywhere gets Brown-Forsythe ANOVA, not ordinary or Welch ANOVA", {
  txt <- "0\tTGF-b\tTGF-bDP\n100\t2443.8826\t443.10741\n100\t2178.0892\t210.61133\n100\t2056.3825\t346.70687\n100\t1904.4742\t262.78896\n100\t1629.8708\t698.22816\n100\t1839.1264\t654.5609\n100\t1880.8857\t352.88186\n100\t1642.8609\t511.81089"
  n <- bench_normality(txt)
  expect_equal(n$recommendation$test, "bf_anova")
  expect_null(n$rows[[1]]$equalSD)
  expect_true(n$rows[[1]]$groups[[1]]$flat)
  expect_true(any(grepl("every value is the same", unlist(n$recommendation$why))))
  expect_true(any(grepl("Brown–Forsythe", unlist(n$recommendation$why))))
  expect_null(bench_analyse(txt, test = n$recommendation$test)$targets[[1]]$error)   # the suggested test runs
})
