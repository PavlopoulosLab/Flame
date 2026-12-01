test_that("X3: one-sample tests of several groups are also adjusted across rows", {
  txt <- paste("Gene\tCtrl 1\tCtrl 2\tCtrl 3\tA 1\tA 2\tA 3\tB 1\tB 2\tB 3",
               "G1\t1.0\t1.1\t0.9\t2.0\t2.4\t2.2\t1.5\t1.7\t1.6",
               "G2\t1.0\t1.2\t0.8\t1.1\t1.3\t1.2\t3.0\t3.3\t3.1",
               "G3\t1.0\t0.9\t1.1\t0.9\t1.0\t1.1\t1.2\t1.0\t1.3", sep = "\n")
  r <- bench_analyse(txt, "o.tsv", test = "one_sample_t", hypothetical = 1)
  cmp <- lapply(r$targets, function(t) t$comparisons)
  expect_true(all(vapply(cmp, length, 0L) > 1))                        # several groups per row
  expect_true(all(vapply(r$targets, function(t) is.null(t$omnibus$pAcross), TRUE)))   # no main p per row
  # Each group's test is adjusted over the rows (Holm by default); pRaw keeps the p before.
  pick <- function(g, f) vapply(cmp, function(cs) Filter(function(c) c$a == g, cs)[[1]][[f]], 0)
  for (g in c("A", "B")) expect_equal(pick(g, "p"), stats::p.adjust(pick(g, "pRaw"), "holm"))
  expect_match(r$sentence, "Holm-adjusted across targets")
  expect_match(r$methods, "Holm adjustment across targets")
  # None: no adjustment and no pRaw.
  n <- bench_analyse(txt, "o.tsv", test = "one_sample_t", hypothetical = 1, across = "none")
  expect_null(n$targets[[1]]$comparisons[[1]]$pRaw)
  expect_false(grepl("adjust", n$sentence))
  # A single row: nothing to adjust.
  one <- bench_analyse(paste(strsplit(txt, "\n")[[1]][1:2], collapse = "\n"), "o.tsv", test = "one_sample_t", hypothetical = 1)
  expect_null(one$targets[[1]]$comparisons[[1]]$pRaw)
})

test_that("X3: two-way ANOVA comparisons are still not adjusted across rows", {
  txt <- paste("Gene\tCtrl 1\tCtrl 2\tCtrl 3\tT 1\tT 2\tT 3",
               "G1\t1.0\t1.1\t0.9\t2.0\t2.4\t2.2",
               "G2\t1.0\t1.2\t0.8\t1.1\t1.3\t1.2", sep = "\n")
  r <- bench_analyse(txt, "t.tsv", test = "twoway")
  expect_null(r$targets[[1]]$comparisons[[1]]$pRaw)
  expect_false(grepl("adjust", r$sentence))
})

test_that("X3: the usual case (a main p per row) is unchanged", {
  txt <- paste("Gene\tCtrl 1\tCtrl 2\tCtrl 3\tT 1\tT 2\tT 3",
               "G1\t1.0\t1.1\t0.9\t2.0\t2.4\t2.2",
               "G2\t1.0\t1.2\t0.8\t1.1\t1.3\t1.2", sep = "\n")
  r <- bench_analyse(txt, "t.tsv")
  main <- vapply(r$targets, function(t) t$omnibus$p, 0)
  expect_equal(vapply(r$targets, function(t) t$omnibus$pAcross, 0), stats::p.adjust(main, "holm"))
  expect_equal(vapply(r$targets, function(t) t$comparisons[[1]]$p, 0), stats::p.adjust(main, "holm"))
})

test_that("M65: a grouped layout chosen by the user accepts numeric IDs under any header", {
  txt <- "Probe set\tCtrl 1\tCtrl 2\tTrt 1\tTrt 2\n7157\t1\t1.1\t2\t2.2\n1956\t3\t3.1\t5\t5.5"
  expect_equal(bench_samples(txt, "e.tsv")$layout, "column")           # header not known: auto reads columns
  s <- bench_samples(txt, "e.tsv", layout = "grouped")
  expect_equal(s$layout, "grouped")
  expect_equal(unlist(s$rowNames), c("7157", "1956"))
  p <- bench_parse(txt, "e.tsv", layout = "grouped")
  expect_equal(p$targets, c("7157", "1956"))
  expect_equal(p$groups, c("Ctrl", "Trt"))
  r <- bench_analyse(txt, "e.tsv", layout = "grouped")
  expect_equal(r$layout, "grouped")
  expect_equal(vapply(r$targets, `[[`, "", "target"), c("7157", "1956"))
  n <- bench_normality(txt, "e.tsv", layout = "grouped")
  expect_equal(length(n$rows), 2L)
  # and a column table can still be forced
  expect_equal(bench_samples(txt, "e.tsv", layout = "column")$layout, "column")
})
