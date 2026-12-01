# Regression tests for review items M77, M78, M79 and M82 (comparison of runs).

mk_cmp_run <- function(id, tool, ids, p, genes = rep("A,B,C", length(ids)), size = rep(50, length(ids)), src = "GO:BP") {
  r <- fake_results()[0, ]
  r <- r[rep(1, length(ids)), ]
  r$Source <- src; r$Term_ID <- ids; r$Term_ID_noLinks <- ids; r$Function <- paste("term", ids)
  r$`P-value` <- p; r$`-log10Pvalue` <- -log10(pmax(p, 1e-300)); r$`Term Size` <- size
  r$`Intersection Size` <- 3; r$`Positive Hits` <- genes; r$link <- NA
  list(id = id, tool = tool, displayNumber = 1, organism = 9606, listName = "L", analyteType = "GENE",
       inputIds = LETTERS[1:10], params = list(datasources = src, threshold = 0.05, metric = "fdr"),
       results = r, conversionTable = data.frame(input = LETTERS, target = LETTERS, name = LETTERS), backgroundSize = 20000L)
}

# GO:1: p = 0.04 in a_1, p = 1e-20 in c_3 (with other genes). GO:2: p = 1e-3 in a_1 and b_2.
three_runs <- function() {
  list(mk_cmp_run("a_1", "gProfiler", c("GO:1", "GO:2"), c(0.04, 1e-3), c("A1,A2", "B1,B2")),
       mk_cmp_run("b_2", "STRING", c("GO:2", "GO:3"), c(1e-3, 0.5), c("B1,B2", "X1,X2,X3")),
       mk_cmp_run("c_3", "Enrichr", c("GO:1", "GO:3"), c(1e-20, 0.5), c("A1,X1,X2,X3", "X1,X2,X3")))
}
by_id <- function(terms) stats::setNames(terms, vapply(terms, `[[`, "", "id"))

test_that("M77: comparison themes use the p-values and genes of the active runs only", {
  cs <- suppressMessages(build_comparison(three_runs()))
  th <- comparison_themes(cs, list(runs = c("a_1", "b_2")), cutoff = 0.35)
  # GO:2 (p 1e-3 in both active runs) leads, not GO:1 (1e-20 only in the switched-off run).
  expect_equal(th$themes[[1]]$leadTerm, "GO:2")
  g1 <- Filter(function(t) "GO:1" %in% unlist(t$terms), th$themes)[[1]]
  expect_equal(g1$bestP, 0.04)
  # GO:1 keeps only a_1's genes, so it is not linked to GO:3 through c_3's genes.
  expect_setequal(unlist(g1$genes), c("A1", "A2"))
  expect_false("GO:3" %in% unlist(g1$terms))
  # With every run active, c_3's evidence counts again.
  all <- comparison_themes(cs, list(), cutoff = 0.35)
  expect_equal(all$themes[[1]]$leadTerm, "GO:1")
})

test_that("M79: the overview table and the p-value filter use the active runs", {
  cs <- suppressMessages(build_comparison(three_runs()))
  v <- by_id(comparison_view(cs, "overview", list(runs = c("a_1", "b_2")))$terms)
  expect_equal(v[["GO:1"]]$combPvalue, 0.04)
  expect_equal(v[["GO:1"]]$unionHits, "A1, A2")
  expect_equal(v[["GO:1"]]$unionCount, 2L)
  expect_equal(v[["GO:2"]]$intersectionHits, "B1, B2")
  expect_equal(v[["GO:2"]]$combPvalue, stats::pchisq(-2 * 2 * log(1e-3), 4, lower.tail = FALSE))
  # All runs: Fisher over a_1 and c_3; genes of both.
  w <- by_id(comparison_view(cs, "overview")$terms)
  expect_lt(w[["GO:1"]]$combPvalue, 1e-15)
  expect_equal(w[["GO:1"]]$intersectionHits, "A1")
  expect_equal(w[["GO:1"]]$unionCount, 5L)
  # 'Combined p-value at most 0.01' drops GO:1 once c_3 is switched off.
  f <- cs$applyComparisonFilters(cs$getResults(), list(runs = c("a_1", "b_2"), pvalueMax = 0.01))$data
  expect_setequal(f$Term_ID_noLinks, "GO:2")
  f2 <- cs$applyComparisonFilters(cs$getResults(), list(runs = c("a_1", "b_2", "c_3"), pvalueMax = 0.01))$data
  expect_setequal(f2$Term_ID_noLinks, c("GO:1", "GO:2"))
})

test_that("M82: a run with p = 0 gets the strongest heatmap cell, not a blank one", {
  runs <- list(mk_cmp_run("a_1", "WebGestalt", c("GO:1", "GO:2"), c(0, 0.01)),
               mk_cmp_run("b_2", "STRING", c("GO:1", "GO:2"), c(1e-20, 0.01)))
  cs <- suppressMessages(build_comparison(runs))
  hm <- comparison_view(cs, "heatmap", top = 10)
  cell <- Filter(function(c) c$term == "GO:1" && c$run == "a_1", hm$cells)[[1]]
  expect_equal(cell$value, 300)
  tp <- comparison_view(cs, "top", top = 10, settings = list(minAgreement = 1))
  t1 <- by_id(tp$terms)[["GO:1"]]
  expect_equal(t1$cells$a_1$negLog10p, 300)
})

test_that("M78: run-difference tests do not count shared terms in several groups", {
  ids <- paste0("GO:", 1:12)
  sz <- c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120)
  runs <- list(mk_cmp_run("a_1", "gProfiler", ids[c(1:6, 7, 8)], c(1e-6, 1e-5, 1e-4, 1e-3, 1e-2, 0.02, 1e-3, 1e-3), size = sz[c(1:6, 7, 8)]),
               mk_cmp_run("b_2", "STRING", ids[c(1:6, 9, 10)], c(1e-5, 1e-4, 1e-3, 1e-2, 0.02, 0.03, 1e-3, 1e-3), size = sz[c(1:6, 9, 10)]),
               mk_cmp_run("c_3", "Enrichr", ids[c(1:6, 11, 12)], c(1e-4, 1e-3, 1e-2, 0.02, 0.03, 0.04, 1e-3, 1e-3), size = sz[c(1:6, 11, 12)]))
  cs <- suppressMessages(build_comparison(runs))
  st <- comparison_statistics(cs)
  # Term size: only the terms one run found alone (GO:7-12), so the groups are disjoint.
  expect_match(st$tests$termSize$method, "only one run", fixed = TRUE)
  expect_equal(st$tests$termSize$p, stats::kruskal.test(sz[7:12], factor(rep(c("a", "b", "c"), each = 2)))$p.value)
  # Significance: Friedman on the terms every run found (GO:1-6), blocked by term.
  expect_match(st$tests$significance$method, "Friedman", fixed = TRUE)
  L <- -log10(cbind(c(1e-6, 1e-5, 1e-4, 1e-3, 1e-2, 0.02), c(1e-5, 1e-4, 1e-3, 1e-2, 0.02, 0.03), c(1e-4, 1e-3, 1e-2, 0.02, 0.03, 0.04)))
  expect_equal(st$tests$significance$p, stats::friedman.test(L)$p.value)
  # Two runs: the paired Wilcoxon of the pair.
  st2 <- comparison_statistics(cs, list(runs = c("a_1", "b_2")))
  expect_match(st2$tests$significance$method, "Wilcoxon", fixed = TRUE)
  expect_equal(st2$tests$significance$p, st2$pairs[[1]]$wilcoxonP)
})
