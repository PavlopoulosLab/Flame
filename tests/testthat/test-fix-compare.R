mk_fix_run <- function(id, tool, ids, p, src = "GO:BP") {
  r <- fake_results()[0, ]
  r <- r[rep(1, length(ids)), ]
  r$Source <- src; r$Term_ID <- ids; r$Term_ID_noLinks <- ids; r$Function <- paste("term", ids)
  r$`P-value` <- p; r$`-log10Pvalue` <- -log10(p); r$`Term Size` <- 50
  r$`Intersection Size` <- 3; r$`Positive Hits` <- "A,B,C"; r$link <- NA
  list(id = id, tool = tool, displayNumber = 1, organism = 9606, listName = "L", analyteType = "GENE",
       inputIds = LETTERS[1:10], params = list(datasources = src, threshold = 0.05, metric = "fdr"),
       results = r, conversionTable = data.frame(input = LETTERS, target = LETTERS, name = LETTERS), backgroundSize = 20000L)
}

test_that("H22: a run reporting p = 0 strengthens the active-run combined p instead of being dropped", {
  runs <- list(mk_fix_run("a_1", "WebGestalt", c("GO:1", "GO:2"), c(0, 0.01)),
               mk_fix_run("b_2", "STRING", c("GO:1", "GO:2"), c(0.5, 0.01)))
  cs <- suppressMessages(build_comparison(runs))
  v <- comparison_view(cs, "bubble", top = "all", sortBy = "-log10Pvalue")
  ids <- vapply(v$terms, `[[`, "", "id")
  expect_equal(ids[1], "GO:1")
  cp <- stats::setNames(vapply(v$terms, `[[`, 0, "activeCombPvalue"), ids)
  expect_lt(cp[["GO:1"]], 1e-200)
  expect_lt(cp[["GO:1"]], cp[["GO:2"]])
  # A single run with p = 0: a tiny positive value, not NA.
  one <- cmp_comb_pvalue(cs, cs$getResults(), "a_1")
  expect_true(all(is.finite(one) & one > 0))
})

test_that("H23: split top terms with no term at the agreement threshold give an empty array and the threshold", {
  runs <- list(mk_fix_run("a_1", "gProfiler", c("GO:1", "GO:2"), c(1e-4, 1e-3)),
               mk_fix_run("b_2", "STRING", c("GO:2", "GO:3"), c(1e-4, 1e-3)),
               mk_fix_run("c_3", "Enrichr", c("GO:3", "GO:4"), c(1e-4, 1e-3), src = "KEGG"))
  cs <- suppressMessages(build_comparison(runs))
  v <- comparison_view(cs, "top", top = 10, settings = list(minAgreement = 3, splitBySource = TRUE))
  expect_true(is.list(v$terms))
  expect_length(v$terms, 0)
  expect_length(v$panels, 0)
  expect_equal(v$minAgreement, 3L)
  js <- as.character(jsonlite::toJSON(v[c("terms", "panels", "minAgreement")], auto_unbox = TRUE, null = "null", na = "null", force = TRUE))
  expect_match(js, '"terms":[]', fixed = TRUE)
  expect_match(js, '"minAgreement":3', fixed = TRUE)
  # Terms still come through when some do pass.
  v2 <- comparison_view(cs, "top", top = 10, settings = list(minAgreement = 2, splitBySource = TRUE))
  expect_setequal(vapply(v2$terms, `[[`, "", "id"), c("GO:2", "GO:3"))
  expect_equal(v2$minAgreement, 2L)
})
