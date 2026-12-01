# Regression tests for review items H5 (Enrichr background size) and H8 (YeastEnrichr KEGG names).

test_that("Enrichr background size is the libraries' gene coverage, not their term count (H5)", {
  local_mocked_bindings(listEnrichrDbs = function() data.frame(
    libraryName = c("GO_Biological_Process_2026", "KEGG_2026", "Other"),
    numTerms = c(5954, 352, 99999), geneCoverage = c(15557, 8110, 30000)), .package = "enrichR")
  bg <- EnrichRORAStrategy$new()$.__enclos_env__$private$getEnrichrBackgroundSize
  expect_equal(bg("Enrichr", "GO_Biological_Process_2026"), 15557)
  expect_equal(bg("Enrichr", c("GO_Biological_Process_2026", "KEGG_2026")), 15557)
  expect_null(bg("YeastEnrichr", "GO_Biological_Process_2026"))
})

test_that("Enrichr background size is NULL (tool default) when gene coverage is missing (H5)", {
  local_mocked_bindings(listEnrichrDbs = function() data.frame(libraryName = "KEGG_2026", numTerms = 352), .package = "enrichR")
  expect_null(EnrichRORAStrategy$new()$.__enclos_env__$private$getEnrichrBackgroundSize("Enrichr", "KEGG_2026"))
})

test_that("YeastEnrichr KEGG terms keep their full names and get real KEGG IDs (H8)", {
  local_mocked_bindings(kegg_pathway_names = function(code) {
    expect_equal(unname(code), "sce")
    data.frame(id = c("sce02010", "sce03010", "sce04111"), name = c("ABC transporters", "Ribosome", "Cell cycle - yeast"))
  })
  s <- EnrichRORAStrategy$new()$.__enclos_env__$private
  df <- data.frame(database = c("KEGG", "KEGG", "KEGG", "KEGG", "GO:BP"),
                   Term = c("ABC transporters", "Ribosome", "Cell cycle - yeast", "Gone pathway", "translation (GO:0006412)"),
                   stringsAsFactors = FALSE)
  r <- s$splitEnrichrTermIds(df, "scerevisiae")
  expect_equal(r$terms[1:4], df$Term[1:4])
  df$Term <- r$terms; df$TermId <- r$ids
  out <- s$lookupMissingIds(df, "scerevisiae")
  expect_equal(out$TermId, c("sce02010", "sce03010", "sce04111", "KEGG:Gone pathway", "GO:0006412"))
  expect_equal(out$Term, c("ABC transporters", "Ribosome", "Cell cycle - yeast", "Gone pathway", "translation"))
})
