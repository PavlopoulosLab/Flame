# A refused upload must end as an error, never as the results of the previous list (as enrichR::enrichr does).
fake <- function(code, text = "") structure(list(status_code = as.integer(code), url = "https://example.org/x", content = charToRaw(text), headers = list(`Content-Type` = "text/plain")), class = "response")
TSV <- "Term\tOverlap\tP-value\tAdjusted P-value\tOld P-value\tOld Adjusted P-value\tOdds Ratio\tCombined Score\tGenes\nParkinson's (GO:0000001)\t2/10\t0.001\t0.01\t0\t0\t5\t9\tA;B\n"

test_that("results are asked for by the ID of the uploaded list, and refused requests are repeated", {
  n <- 0; asked <- NULL
  testthat::local_mocked_bindings(.package = "httr",
    POST = function(...) { n <<- n + 1; if (n < 3) fake(429) else fake(200, '{"shortId":"x","userListId":144192955}') },
    GET = function(url, ..., query) { asked <<- query; fake(200, TSV) })
  r <- enrichr_query(c("A", "B"), "GO_X", base = "https://example.org/Enrichr/", wait = c(0, 0, 0))
  expect_equal(n, 3); expect_equal(asked$userListId, "144192955"); expect_equal(asked$backgroundType, "GO_X")
  expect_equal(names(r), "GO_X"); expect_equal(r$GO_X$Adjusted.P.value, 0.01); expect_equal(r$GO_X$Term, "Parkinson's (GO:0000001)")
})

test_that("a refused upload is an error and no results are asked for", {
  got <- FALSE
  testthat::local_mocked_bindings(.package = "httr", POST = function(...) fake(429), GET = function(...) { got <<- TRUE; fake(200, TSV) })
  expect_error(enrichr_query("A", "GO_X", base = "https://example.org/Enrichr/", wait = 0), "too many requests")
  expect_false(got)
})

test_that("a run whose upload is refused fails, and does not show the genes of the run before it", {
  uploads <- 0; session <- NULL   # what Enrichr keeps for this connection, as its cookie-based route does
  row <- function(g) sprintf("Term\tOverlap\tP-value\tAdjusted P-value\tOld P-value\tOld Adjusted P-value\tOdds Ratio\tCombined Score\tGenes\nregulation of cell migration (GO:0030334)\t2/100\t0.0001\t0.001\t0\t0\t5\t50\t%s\n", g)
  testthat::local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = query, name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  testthat::local_mocked_bindings(setEnrichrSite = function(...) invisible(NULL), listEnrichrDbs = function(...) NULL, .package = "enrichR")
  testthat::local_mocked_bindings(ENRICHR_RETRY_WAIT = c(0, 0))
  testthat::local_mocked_bindings(.package = "httr",
    POST = function(url, ..., body) { uploads <<- uploads + 1; if (uploads > 1) return(fake(429)); session <<- gsub("\n", ";", body$list); fake(200, '{"userListId":7}') },
    GET = function(...) fake(200, row(session)))
  run <- function(ids) { l <- list(name = "l", ids = ids, organismTaxId = 9606L, analyteType = "GENE")
    execute_ora_run(ToolId$ENRICHR, l, build_run_params(ToolId$ENRICHR, l, "GO:BP", 0.05)) }
  first <- run(c("TP53", "BRCA1"))
  expect_match(first$results$`Positive Hits`, "TP53")
  expect_error(run(c("INS", "GCG")), "too many requests")
})

test_that("the drug signatures repeat a refused request too", {
  n <- 0; testthat::local_mocked_bindings(ENRICHR_RETRY_WAIT = c(0, 0))
  testthat::local_mocked_bindings(.package = "httr",
    POST = function(...) { n <<- n + 1; if (n == 1) fake(429) else fake(200, '{"userListId":9}') },
    GET = function(...) fake(200, '{"LIB":[[1,"DrugA Up",0.001,2,10,["A","B"],0.01,0,0]]}'))
  r <- .enrichr_enrich(c("A", "B"), "LIB"); expect_equal(n, 2); expect_equal(r$term, "DrugA Up"); expect_equal(r$padj, 0.01)
})
