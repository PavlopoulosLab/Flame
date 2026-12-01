# Fold enrichment uses each term's own background when the tool gives one (g:Profiler: the source's domain size).
test_that("calculateFoldEnrichment takes one background or one per term", {
  mk <- function(x) UnrankedAnalyteList$new(name = "L", analyteType = AnalyteType$GENE, ids = x, organismTaxId = 9606L, idFormat = "ENSG")
  s <- ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L, toolName = ToolId$GPROFILER, organism = 9606L,
                                input = mk(c("TP53", "MDM2")), paradigm = ParadigmId$ORA,
                                parameters = list(datasources = c("GO:BP", "KEGG"), threshold = 0.05, namespace = "Default namespace", metric = "BH"))
  fe <- s$.__enclos_env__$private$calculateFoldEnrichment
  expect_equal(fe(c(3, 3), c(10, 10), c(50, 50), c(18000, 8500)), c((3 / 10) / (50 / 18000), (3 / 10) / (50 / 8500)))
  expect_equal(fe(3, 10, 50, 20000), (3 / 10) / (50 / 20000))
  expect_equal(fe(c(3, 3), c(10, 10), c(50, 50), c(NA, 0)), c(NA_real_, NA_real_))
  expect_equal(fe(c(3, 3), c(10, 10), c(50, 50), numeric(0)), c(NA_real_, NA_real_))
})
