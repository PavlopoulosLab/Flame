grid <- function(genes, groups, m) {   # a grouped table: genes in rows, "<group> <rep>" columns
  hdr <- paste(c("Gene", unlist(lapply(names(groups), function(g) paste(g, seq_len(groups[[g]]))))), collapse = "\t")
  paste(c(hdr, vapply(seq_along(genes), function(i) paste(c(genes[i], format(m[i, ], digits = 6)), collapse = "\t"), "")), collapse = "\n")
}

test_that("H11/H12: the ratio paired t test on a log2 scale is the paired t test, not a test on log2(log2(x))", {
  C <- c(1.2, 1.5, 1.9); D <- c(8, 11, 9)
  fc <- "Gene\tCtrl 1\tCtrl 2\tCtrl 3\tDex 1\tDex 2\tDex 3\nFKBP5\t1.2\t1.5\t1.9\t8\t11\t9\nIL6\t1\t1\t1\t0.31\t0.33\t0.28"
  r <- bench_analyse(fc, "f.tsv", log = TRUE, test = "t_ratio", across = "none")
  expect_equal(r$test, "t_paired")
  expect_equal(r$targets[[1]]$comparisons[[1]]$p, t.test(log2(D), log2(C), paired = TRUE)$p.value)
  expect_null(r$targets[[2]]$error)                          # a control fold of 1 (log2 = 0) is fine
  expect_match(r$sentence, "paired t test")
  expect_false(grepl("ratio", r$sentence))
  expect_true(any(grepl("log2 scale already", unlist(r$warnings))))
  # the column table of the report: the ratio paired t test of the raw values = the paired t test of their log2
  ct <- "Ctrl\tDrug\n2\t5\n3\t9\n4\t7\n2.5\t12"
  raw <- bench_analyse(ct, "c.tsv", test = "t_ratio")
  lg <- bench_analyse(ct, "c.tsv", test = "t_ratio", log = TRUE)
  expect_equal(raw$test, "t_ratio")
  expect_equal(lg$targets[[1]]$comparisons[[1]]$p, raw$targets[[1]]$comparisons[[1]]$p)
  expect_equal(lg$targets[[1]]$comparisons[[1]]$p, t.test(log2(c(5, 9, 7, 12)), log2(c(2, 3, 4, 2.5)), paired = TRUE)$p.value)
  # qPCR (tested on ΔCt, already log2)
  q <- "Gene\tC 1\tC 2\tC 3\tT 1\tT 2\tT 3\nGAPDH\t18\t18.2\t18.1\t17.9\t18.3\t18\nIL6\t25\t25.4\t25.1\t22.1\t21.9\t22.6"
  rq <- bench_analyse(q, "q.tsv", helper = "qpcr", refs = list("GAPDH"), test = "t_ratio")
  dct <- c(25, 25.4, 25.1, 22.1, 21.9, 22.6) - c(18, 18.2, 18.1, 17.9, 18.3, 18)
  expect_equal(rq$test, "t_paired")
  expect_equal(rq$targets[[1]]$comparisons[[1]]$p, t.test(-dct[4:6], -dct[1:3], paired = TRUE)$p.value)
})

test_that("H14: comparison p-values and stars are adjusted across targets, as the sentence says", {
  set.seed(11)
  genes <- sprintf("G%02d", 1:20)
  m <- cbind(matrix(rnorm(60, 10), 20), matrix(rnorm(60, 10), 20) + c(3, 2, rep(0, 18)))
  m[18, ] <- c(10, 10.4, 9.7, 11.2, 11.7, 10.9)              # a small raw p that Holm does not keep
  txt <- grid(genes, list(Ctrl = 3, Trt = 3), m)
  raw <- bench_analyse(txt, "g.tsv", across = "none")
  pr <- vapply(raw$targets, function(t) t$comparisons[[1]]$p, 0)
  for (a in c("holm", "bh")) {
    r <- bench_analyse(txt, "g.tsv", across = a)
    p <- vapply(r$targets, function(t) t$comparisons[[1]]$p, 0)
    expect_equal(p, p.adjust(pr, if (a == "bh") "BH" else "holm"))
    expect_equal(vapply(r$targets, function(t) t$comparisons[[1]]$pRaw, 0), pr)
    expect_equal(p, vapply(r$targets, function(t) t$omnibus$pAcross, 0))   # one comparison per target: = the adjusted main p
    expect_equal(vapply(r$targets, function(t) t$comparisons[[1]]$stars, ""), flame:::.stars(p))
    expect_match(r$sentence, "adjusted across targets")
  }
  g18 <- bench_analyse(txt, "g.tsv")$targets[[18]]$comparisons[[1]]
  expect_lt(g18$pRaw, 0.05); expect_gt(g18$p, 0.05); expect_equal(g18$stars, "ns")
  # no correction: p and stars as before, no pRaw
  expect_null(raw$targets[[1]]$comparisons[[1]]$pRaw)
  # three groups: each comparison (same pair) adjusted across the targets
  m3 <- cbind(m, matrix(rnorm(60, 10), 20))
  t3 <- grid(genes, list(Ctrl = 3, Trt = 3, Other = 3), m3)
  r0 <- bench_analyse(t3, "g.tsv", across = "none"); r3 <- bench_analyse(t3, "g.tsv")
  for (j in 1:2) {
    p0 <- vapply(r0$targets, function(t) t$comparisons[[j]]$p, 0)
    expect_equal(vapply(r3$targets, function(t) t$comparisons[[j]]$p, 0), p.adjust(p0, "holm"))
    expect_equal(vapply(r3$targets, function(t) t$comparisons[[j]]$pRaw, 0), p0)
  }
  expect_equal(vapply(r3$targets, function(t) t$omnibus$pAcross, 0), p.adjust(vapply(r0$targets, function(t) t$omnibus$p, 0), "holm"))
  # a single target: nothing to adjust
  one <- bench_analyse(grid("G01", list(Ctrl = 3, Trt = 3), m[1, , drop = FALSE]), "g.tsv")
  expect_null(one$targets[[1]]$comparisons[[1]]$pRaw)
})
