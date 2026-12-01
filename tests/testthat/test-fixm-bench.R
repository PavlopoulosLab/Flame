test_that("M55: a sample missing one of several reference genes is left out, with a note", {
  q <- paste("Gene\tC 1\tC 2\tC 3\tT 1\tT 2\tT 3",
             "GAPDH\t18\t18\t18\t18\t18\t18",
             "ACTB\t22\t22\t22\t22\t22\tUndetermined",
             "IL6\t25\t25.2\t24.8\t25.1\t24.9\t25", sep = "\n")
  r <- bench_analyse(q, "q.tsv", helper = "qpcr", refs = list("GAPDH", "ACTB"))
  v <- r$targets[[1]]$values
  expect_false("T 3" %in% vapply(v, `[[`, "", "sample"))
  expect_true(all(abs(log2(vapply(v, `[[`, 0, "value"))) < 0.3))          # no artificial 4-fold drop
  expect_true(any(grepl("T 3 (no ACTB)", unlist(r$warnings), fixed = TRUE)))
  # every sample complete: no note
  q2 <- sub("Undetermined", "22", q)
  expect_false(any(grepl("reference gene has no Ct", unlist(bench_analyse(q2, "q.tsv", helper = "qpcr", refs = list("GAPDH", "ACTB"))$warnings))))
})

test_that("M57: when log2 is recommended, the equal-SD check is done on log2 values", {
  x <- round(2^(qnorm(ppoints(12)) * 1.5 + 3), 4)
  txt <- paste(c("Control\tTreated", paste(x, x * 4, sep = "\t")), collapse = "\n")
  n <- bench_normality(txt, "c.tsv")
  expect_true(n$recommendation$log)
  expect_equal(n$recommendation$test, "t_unpaired")
  expect_true(any(grepl("SDs look similar", unlist(n$recommendation$why))))
  expect_false(any(grepl("SDs differ", unlist(n$recommendation$why))))
})

test_that("M59: on a log scale the summary mean is the geometric mean fold change, as in the comparisons", {
  txt <- "Gene\tCtrl 1\tCtrl 2\tCtrl 3\tT 1\tT 2\tT 3\nG1\t1\t2\t0.5\t8\t16\t4"
  r <- bench_analyse(txt, "g.tsv", log = TRUE)
  s <- r$targets[[1]]$summary
  expect_equal(s[[1]]$mean, 1)
  expect_equal(s[[2]]$mean, r$targets[[1]]$comparisons[[1]]$fold)
  expect_equal(s[[2]]$mean, 8)
  expect_equal(s[[2]]$log2Sd, sd(log2(c(8, 16, 4))))
  expect_equal(s[[2]]$log2Sem, sd(log2(c(8, 16, 4))) / sqrt(3))
  # not on a log scale: the arithmetic mean, no log2 fields
  lin <- bench_analyse(txt, "g.tsv")$targets[[1]]$summary
  expect_equal(lin[[2]]$mean, mean(c(8, 16, 4)))
  expect_null(lin[[2]]$log2Sd)
})

test_that("M62: repeated headers ending in a digit keep their full name as the group", {
  txt <- "Gene\tDay 1\tDay 1\tDay 1\tDay 7\tDay 7\tDay 7\nG1\t1\t2\t3\t4\t5\t6\nG2\t2\t3\t4\t5\t6\t7"
  s <- bench_samples(txt, "d.tsv")
  expect_equal(unlist(s$guess), rep(c("Day 1", "Day 7"), each = 3))
  p <- bench_parse(txt, "d.tsv")
  expect_equal(p$groups, c("Day 1", "Day 7"))
  expect_equal(as.vector(table(p$data$group[p$data$target == "G1"])), c(3, 3))
  si <- "Gene\tsiRNA1\tsiRNA1\tsiRNA1\tsiRNA2\tsiRNA2\tsiRNA2\nG1\t1\t2\t3\t4\t5\t6"
  expect_equal(unlist(bench_samples(si, "s.tsv")$guess), rep(c("siRNA1", "siRNA2"), each = 3))
  il <- "Gene\tControl\tControl\tIL6\tIL6\nG1\t1\t2\t3\t4"
  expect_equal(unlist(bench_samples(il, "i.tsv")$guess), c("Control", "Control", "IL6", "IL6"))
  # distinct names still go through the replicate pattern
  ct <- "Gene\tControl 1\tControl 2\tDex 1\tDex 2\nG1\t1\t2\t3\t4"
  expect_equal(unlist(bench_samples(ct, "c.tsv")$guess), c("Control", "Control", "Dex", "Dex"))
})

test_that("M63: Welch ANOVA with a constant group gives a clear message, not a crash", {
  txt <- "Vehicle\tLow\tMid\tHigh\n100\t90\t70\t40\n100\t95\t65\t45\n100\t88\t72\t38\n100\t93\t69\t42"
  r <- bench_analyse(txt, "v.tsv", test = "welch_anova")
  expect_match(r$targets[[1]]$error, "Welch ANOVA needs some spread in every group")
  expect_match(r$targets[[1]]$error, "Vehicle")
  bf <- bench_analyse(txt, "v.tsv", test = "bf_anova")
  expect_null(bf$targets[[1]]$error)
  expect_equal(flame:::.fmt_stat(NaN), "NA")
  expect_equal(flame:::.fmt_stat(Inf), "NA")
  expect_equal(flame:::.fmt_stat(2.5), "2.50")
  # the sentence and methods do not claim a test that never ran
  expect_false(grepl("compared by Welch", r$methods))
  expect_match(r$methods, "No test was run")
  expect_match(r$sentence, "no row could be tested")
  expect_true(any(grepl("No row could be tested", unlist(r$warnings))))
  expect_match(bf$methods, "compared by Brown")
})

test_that("M65: a grouped table keyed by numeric gene IDs is read as grouped", {
  txt <- "Gene\tCtrl 1\tCtrl 2\tTrt 1\tTrt 2\n7157\t1\t1.1\t2\t2.2\n1956\t3\t3.1\t5\t5.5"
  s <- bench_samples(txt, "e.tsv")
  expect_equal(s$layout, "grouped")
  expect_equal(unlist(s$samples), c("Ctrl 1", "Ctrl 2", "Trt 1", "Trt 2"))
  expect_equal(unlist(s$rowNames), c("7157", "1956"))
  r <- bench_analyse(txt, "e.tsv")
  expect_equal(r$layout, "grouped")
  expect_equal(unlist(r$groups), c("Ctrl", "Trt"))
  expect_equal(vapply(r$targets, `[[`, "", "target"), c("7157", "1956"))
  # an ID column with another name
  nc <- sub("^Gene", "NCBI", txt)
  expect_equal(bench_samples(nc, "e.tsv")$layout, "grouped")
  # column tables stay column tables
  expect_equal(bench_samples("Control\tDrug A\tDrug B\n100.0\t71.4\t95.2\n96.8\t65.9\t101.3", "c.tsv")$layout, "column")
  expect_equal(bench_samples("Ctrl\tDrug\n2\t5\n3\t9\n4\t7", "c.tsv")$layout, "column")
  # a first column of counts with dose series after it stays a column table
  dose <- "Vehicle\tDrugA 1\tDrugA 10\tDrugB 1\tDrugB 10\n45\t40\t20\t42\t30\n52\t38\t22\t44\t31\n48\t41\t19\t40\t29"
  expect_equal(bench_samples(dose, "d.tsv")$layout, "column")
  expect_equal(bench_analyse(dose, "d.tsv")$layout, "column")
  for (h in c("Entrez Gene", "NCBI Gene ID", "GeneID", "Ensembl ID", "UniProt")) expect_equal(bench_samples(sub("^Gene", h, txt), "e.tsv")$layout, "grouped")
  expect_equal(bench_samples(sub("^Gene", "Protein A", txt), "e.tsv")$layout, "column")
})
