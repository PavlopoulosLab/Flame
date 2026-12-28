test_that("Reactome: coverage is counted in entities and fold enrichment is left empty", {
  resp <- function(json) structure(list(url = "https://example.org/x", status_code = 200L, headers = list(`Content-Type` = "text/plain"), content = charToRaw(json)), class = "response")
  testthat::local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = query, name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  testthat::local_mocked_bindings(.package = "httr", POST = function(url, ...) if (grepl("/found/all", url))
    resp('[{"pathway":"R-HSA-383280","entities":[{"id":"NR4A1"},{"id":"NR3C1"}]}]') else
    resp('{"summary":{"token":"T"},"identifiersNotFound":0,"pathways":[{"stId":"R-HSA-383280","name":"Nuclear Receptor transcription pathway","species":{"taxId":"9606"},"entities":{"total":86,"found":11,"ratio":0.00522,"pValue":1e-8,"fdr":1e-5}}]}'))
  l <- list(name = "l", ids = c("NR4A1", "NR3C1", "TP53", "ATM"), organismTaxId = 9606L, analyteType = "GENE")
  r <- execute_ora_run(ToolId$REACTOME, l, build_run_params(ToolId$REACTOME, l, "REAC", 0.05))$results
  expect_equal(r$`Term Coverage %`, round(100 * 11 / 86, 2))     # not 2 genes / 86 entities
  expect_equal(r$`Intersection Size`, 2); expect_equal(r$`Gene Ratio`, 0.5)
  expect_true(is.na(r$`Fold Enrichment`))
})

test_that("a comparison takes term sizes in genes, not Reactome's entities", {
  ids <- c("R-HSA-1", "R-HSA-2"); mk <- function(id, tool, k, size) { r <- mk_cons_run(id, tool, ids[k], 10^-(5 + k)); r$results$Source <- "REAC"; r$results$`Term Size` <- size; r$params$datasources <- "REAC"; r }
  cs <- suppressMessages(build_comparison(list(mk("a_1", "gProfiler", 1, 40), mk("r_2", "Reactome", 1:2, 86))))
  v <- comparison_view(cs, "overview"); size <- stats::setNames(lapply(v$terms, `[[`, "termSize"), vapply(v$terms, `[[`, "", "id"))
  expect_equal(size[["R-HSA-1"]], 40); expect_true(is.na(size[["R-HSA-2"]]))
})
