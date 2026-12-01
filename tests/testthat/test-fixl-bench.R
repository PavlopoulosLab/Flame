# Low-severity fixes in Bench Data (code review 2026-12-01): L45, L46, L48, L50, L54.

# Type III F tests computed by hand: sum-to-zero coding, drop each term's columns, compare residual sums of squares.
type3 <- function(y, a, b) {
  a <- factor(a, levels = unique(a)); b <- factor(b, levels = unique(b))
  sumcode <- function(f) { m <- stats::contr.sum(nlevels(f)); m[as.integer(f), , drop = FALSE] }
  A <- sumcode(a); B <- sumcode(b)
  AB <- do.call(cbind, lapply(seq_len(ncol(A)), function(i) A[, i] * B))
  cols <- list(target = A, group = B, `target:group` = AB)
  X <- cbind(1, A, B, AB)
  rss <- function(M) sum(qr.resid(qr(M), y)^2)
  full <- rss(X); dfr <- length(y) - ncol(X)
  sapply(names(cols), function(nm) {
    keep <- cbind(1, do.call(cbind, cols[setdiff(names(cols), nm)]))
    df1 <- ncol(cols[[nm]]); F <- ((rss(keep) - full) / df1) / (full / dfr)
    c(F = F, p = stats::pf(F, df1, dfr, lower.tail = FALSE), df1 = df1, df2 = dfr)
  })
}
eff <- function(r, label) Filter(function(x) x$effect == label, r$anova2)[[1]]

test_that("L45: two-way ANOVA with unequal n uses Type III sums of squares", {
  txt <- "Gene\tC 1\tC 2\tC 3\tT 1\tT 2\tT 3\nA\t1\t2\t3\t4\t5\t6\nB\t2\t3\t4\t6\t7\t\n"
  r <- bench_analyse(txt, "t.tsv", test = "twoway")
  y <- c(1, 2, 3, 4, 5, 6, 2, 3, 4, 6, 7); tg <- rep(c("A", "B"), c(6, 5)); gr <- c(rep(c("C", "T"), each = 3), "C", "C", "C", "T", "T")
  ref <- type3(y, tg, gr)
  expect_equal(eff(r, "Row (gene / readout)")$F, signif(ref["F", "target"], 4))
  expect_equal(eff(r, "Row (gene / readout)")$p, unname(ref["p", "target"]), tolerance = 1e-10)
  expect_equal(eff(r, "Group (treatment)")$p, unname(ref["p", "group"]), tolerance = 1e-10)
  expect_equal(eff(r, "Interaction (row × group)")$p, unname(ref["p", "target:group"]), tolerance = 1e-10)
  expect_equal(eff(r, "Row (gene / readout)")$df2, 7)
  expect_equal(round(eff(r, "Row (gene / readout)")$F, 2), 4.49)        # Type I gave 2.38
  # the order of the rows no longer changes the result
  rB <- bench_analyse("Gene\tC 1\tC 2\tC 3\tT 1\tT 2\tT 3\nB\t2\t3\t4\t6\t7\t\nA\t1\t2\t3\t4\t5\t6\n", "t.tsv", test = "twoway")
  expect_equal(eff(rB, "Row (gene / readout)")$p, eff(r, "Row (gene / readout)")$p, tolerance = 1e-10)
  expect_equal(eff(rB, "Group (treatment)")$p, eff(r, "Group (treatment)")$p, tolerance = 1e-10)
  # three groups, three rows, unequal n
  t3 <- paste("Gene\tC 1\tC 2\tC 3\tD 1\tD 2\tD 3\tE 1\tE 2\tE 3",
              "A\t1\t2\t3.5\t4\t5\t6.2\t2\t2.5\t",
              "B\t2\t3\t4\t6\t7\t\t3\t4.1\t5",
              "X\t5\t4\t6\t\t8\t9.5\t5\t7\t6.6", sep = "\n")
  r3 <- bench_analyse(t3, "t.tsv", test = "twoway")
  x <- read.delim(text = t3, check.names = FALSE)
  long <- data.frame(t = rep(x[[1]], 9), g = rep(c("C", "D", "E"), each = 9), y = unlist(x[-1]))
  long <- long[is.finite(long$y), ]
  ref3 <- type3(long$y, long$t, long$g)
  for (nm in c("target", "group", "target:group")) {
    lab <- c(target = "Row (gene / readout)", group = "Group (treatment)", `target:group` = "Interaction (row × group)")[[nm]]
    expect_equal(eff(r3, lab)$p, unname(ref3["p", nm]), tolerance = 1e-10)
    expect_equal(eff(r3, lab)$df1, unname(ref3["df1", nm]))
  }
  # balanced data: the same as the sequential table
  e <- example_input("bench_elisa")
  r2 <- bench_analyse(e$text, e$fileName, log = TRUE, test = "twoway")
  xe <- read.delim(text = e$text, check.names = FALSE)
  le <- data.frame(target = rep(xe[[1]], 9), group = rep(sub(" [0-9]+$", "", names(xe)[-1]), each = 3), y = log2(unlist(xe[-1])))
  le$group <- factor(le$group, levels = c("Unstimulated", "LPS", "LPS + dexamethasone")); le$target <- factor(le$target, levels = unique(le$target))
  tab <- summary(aov(y ~ target * group, data = le))[[1]]
  expect_equal(eff(r2, "Row (gene / readout)")$p, tab[trimws(rownames(tab)) == "target", "Pr(>F)"], tolerance = 1e-10)
  expect_equal(eff(r2, "Group (treatment)")$p, tab[trimws(rownames(tab)) == "group", "Pr(>F)"], tolerance = 1e-10)
})

test_that("L46: the small-n warning states the right floor and only for exact rank tests", {
  hasFloor <- function(r) any(grepl("cannot reach p < 0.05", unlist(r$warnings)))
  # Kruskal-Wallis 3 x 3 can reach p < 0.05: no claim that it cannot
  kw <- bench_analyse("A\tB\tC\n1\t4\t7\n2\t5\t8\n3\t6\t9", "c.tsv", nonparametric = TRUE)
  expect_equal(kw$test, "kruskal")
  expect_lt(kw$targets[[1]]$omnibus$p, 0.05)
  expect_false(hasFloor(kw))
  expect_true(any(grepl("large-sample approximation", unlist(kw$warnings))))
  fr <- bench_analyse("A\tB\tC\n1\t4\t7\n2\t5\t8\n3\t6\t9", "c.tsv", nonparametric = TRUE, paired = TRUE)
  expect_equal(fr$test, "friedman"); expect_false(hasFloor(fr))
  # Mann-Whitney 3 vs 3: the floor is 0.1, as the exact test gives for complete separation
  mw <- bench_analyse("A\tB\n1\t4\n2\t5\n3\t6", "c.tsv", nonparametric = TRUE)
  floorMW <- wilcox.test(1:3, 4:6)$p.value
  expect_true(any(grepl(sprintf("smallest possible two-sided p is %s", signif(floorMW, 2)), unlist(mw$warnings), fixed = TRUE)))
  # Wilcoxon signed-rank with 3 pairs: 0.25, not 0.10
  wx <- bench_analyse("A\tB\n1\t4\n2\t6\n3\t9", "c.tsv", nonparametric = TRUE, paired = TRUE)
  expect_equal(wx$test, "wilcoxon")
  floorW <- wilcox.test(c(1, 2, 3), c(4, 6, 9), paired = TRUE)$p.value
  expect_equal(floorW, 0.25)
  expect_true(any(grepl("smallest possible two-sided p is 0.25", unlist(wx$warnings), fixed = TRUE)))
  # 5 pairs still cannot reach 0.05 (0.0625)
  wx5 <- bench_analyse("A\tB\n1\t4\n2\t6\n3\t9\n4\t10\n5\t12", "c.tsv", nonparametric = TRUE, paired = TRUE)
  expect_true(any(grepl("smallest possible two-sided p is 0.062", unlist(wx5$warnings), fixed = TRUE)))
  # Different replicates missing in each group: n = 6 and 6 but only 5 complete pairs are tested
  wxm <- bench_analyse("A\tB\n\t2\n3\t\n4\t9\n5\t11\n6\t14\n7\t16\n8\t19", "c.tsv", nonparametric = TRUE, paired = TRUE)
  expect_equal(wxm$targets[[1]]$omnibus$p, wilcox.test(4:8, c(9, 11, 14, 16, 19), paired = TRUE)$p.value)
  expect_true(any(grepl("smallest possible two-sided p is 0.062", unlist(wxm$warnings), fixed = TRUE)))
  wxm4 <- bench_analyse("A\tB\n\t2\n3\t\n4\t9\n5\t11\n6\t14\n7\t16", "c.tsv", nonparametric = TRUE, paired = TRUE)
  expect_true(any(grepl(sprintf("smallest possible two-sided p is %s", signif(wilcox.test(4:7, c(9, 11, 14, 16), paired = TRUE)$p.value, 2)), unlist(wxm4$warnings), fixed = TRUE)))
  # Mann-Whitney 3 vs 5 can reach p < 0.05: no warning
  mw35 <- bench_analyse("A\tB\n1\t4\n2\t5\n3\t6\n\t7\n\t8", "c.tsv", nonparametric = TRUE)
  expect_lt(wilcox.test(1:3, 4:8)$p.value, 0.05)
  expect_false(hasFloor(mw35))
  # one-sample Wilcoxon: a control with no variation is not tested and does not count
  os <- bench_analyse("Ctrl\tT\n100\t50\n100\t60\n100\t70\n100\t55\n100\t65\n100\t58", "c.tsv", test = "one_sample_wilcoxon", hypothetical = 100)
  expect_false(hasFloor(os))
  os3 <- bench_analyse("Ctrl\tT\n100\t50\n100\t60\n100\t70", "c.tsv", test = "one_sample_wilcoxon", hypothetical = 100)
  expect_true(any(grepl("smallest possible two-sided p is 0.25", unlist(os3$warnings), fixed = TRUE)))
})

test_that("L48: the ratio paired t test is explained as a parametric test on log ratios", {
  x <- round(2^(qnorm(ppoints(12)) * 1.5 + 3), 4)
  txt <- paste(c("Control\tTreated", paste(x, x * 4 * 2^(sin(seq_along(x)) / 4), sep = "\t")), collapse = "\n")
  n <- bench_normality(txt, "c.tsv", matched = TRUE)
  expect_equal(n$recommendation$test, "t_ratio")
  why <- unlist(n$recommendation$why)
  expect_false(any(grepl("non-parametric", why)))
  expect_true(any(grepl("ratio paired t test", why)))
  # unmatched: unchanged (log2 scale)
  n2 <- bench_normality(txt, "c.tsv")
  expect_true(n2$recommendation$log)
  expect_true(any(grepl("log2 scale with a parametric test", unlist(n2$recommendation$why))))
})

test_that("L50: a column with no numbers is not a guessed group", {
  txt <- "A\tB\tC\n1\t2\t\n2\t3\t\n1.5\t2.5\t"
  s <- bench_samples(txt, "c.tsv")
  expect_equal(unlist(s$guess), c("A", "B"))
  expect_equal(length(bench_parse(txt, "c.tsv")$groups), length(s$guess))
  expect_equal(unlist(bench_samples("A\tB\tC\n1\t2\t3", "c.tsv")$guess), c("A", "B", "C"))
})

test_that("L54: guessed group names are cut to 60 characters, as when analysed", {
  long <- paste(rep("Treatment with a very long compound name", 2), collapse = " ")  # 81 characters
  txt <- paste(paste("Gene", paste("Vehicle", 1:3, collapse = "\t"), paste(long, 1:3, collapse = "\t"), paste("Dex", 1:3, collapse = "\t"), sep = "\t"),
               "IL6\t1\t1.1\t0.9\t3\t3.2\t2.9\t0.5\t0.4\t0.6", sep = "\n")
  s <- bench_samples(txt, "g.tsv")
  g <- unlist(s$guess)
  expect_true(all(nchar(g) <= 60))
  cut <- substr(long, 1, 60)
  expect_equal(unique(g), c("Vehicle", cut, "Dex"))
  # the client sends these names and the long group as control: the server keeps it as the control
  sg <- split(unlist(s$samples), factor(g, levels = unique(g)))
  r <- bench_analyse(txt, "g.tsv", sampleGroups = lapply(sg, as.list), control = cut)
  expect_equal(r$control, cut)
  expect_setequal(unlist(r$groups), unique(g))
  # a full-length control name is cut the same way
  r2 <- bench_analyse(txt, "g.tsv", sampleGroups = lapply(sg, as.list), control = long)
  expect_equal(r2$control, cut)
  # two names that differ only after 60 characters stay two groups
  a <- paste0(strrep("x", 62), "A"); b <- paste0(strrep("x", 62), "B")
  t2 <- paste(paste("Gene", paste(a, 1:2, collapse = "\t"), paste(b, 1:2, collapse = "\t"), sep = "\t"), "IL6\t1\t2\t3\t4", sep = "\n")
  g2 <- unlist(bench_samples(t2, "g.tsv")$guess)
  expect_equal(length(unique(g2)), 2)
  expect_true(all(nchar(g2) <= 60))
  expect_equal(substr(trimws(unique(g2)), 1, 60), unique(g2))     # unchanged by the server's cut
})
