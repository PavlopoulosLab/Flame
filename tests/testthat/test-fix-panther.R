# Regression tests for PANTHER ORA parsing (review item H3: depleted terms reported as enriched).

panther_response <- function(rows) {
  body <- jsonlite::toJSON(list(results = list(result = rows)), auto_unbox = TRUE)
  structure(list(url = "https://pantherdb.org/x", status_code = 200L, content = charToRaw(as.character(body)),
                 headers = list(`Content-Type` = "application/json")), class = "response")
}

panther_row <- function(id, label, pm, fe, fdr, p = fdr) {
  list(term = list(id = id, label = label), number_in_list = 5L, number_in_reference = 100L,
       expected = 1, fold_enrichment = fe, plus_minus = pm, pValue = p, fdr = fdr)
}

parse_panther <- function(rows, metric = "FDR", threshold = 0.05) {
  s <- PANTHERORAStrategy$new()
  s$.__enclos_env__$private$parseResponses(list("GO:0008150" = panther_response(rows)), metric, threshold)
}

test_that("PANTHER keeps over-represented terms and drops significant depleted ones (H3)", {
  rows <- list(
    panther_row("GO:0000001", "enriched term", "+", 5, 1e-4),
    panther_row("GO:0000002", "depleted smell term", "-", 0.1, 1e-6),
    panther_row("GO:0000003", "not significant", "+", 1.5, 0.5)
  )
  out <- parse_panther(rows)
  expect_equal(out$Term_ID, "GO:0000001")
  expect_equal(out$Source, "GO:BP")
  out_p <- parse_panther(rows, metric = "P-value")
  expect_equal(out_p$Term_ID, "GO:0000001")
})

test_that("PANTHER falls back to fold enrichment > 1 when plus_minus is missing (H3)", {
  rows <- lapply(list(panther_row("GO:0000001", "enriched term", "+", 5, 1e-4),
                      panther_row("GO:0000002", "depleted term", "-", 0.2, 1e-6)),
                 function(r) { r$plus_minus <- NULL; r })
  out <- parse_panther(rows)
  expect_equal(out$Term_ID, "GO:0000001")
})

test_that("PANTHER returns no rows when every significant term is depleted (H3)", {
  out <- parse_panther(list(panther_row("GO:0000002", "depleted term", "-", 0.1, 1e-6),
                            panther_row("GO:0000004", "depleted term 2", "-", 0, 1e-3)))
  expect_equal(nrow(out), 0)
})

# --- PANTHER ID mapping in batches ---------------------------------------------

test_that("a PANTHER batch that fails is asked again, and stops the run if it keeps failing", {
  withr::local_options(flame.panther_retry_wait = 0)
  mk <- function(name, ids) UnrankedAnalyteList$new(name = name, analyteType = AnalyteType$GENE, ids = ids, organismTaxId = 9606L, idFormat = "USERINPUT")
  s <- ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L, toolName = ToolId$PANTHER, organism = 9606L,
                                input = mk("L", "G1"), paradigm = ParadigmId$ORA, background = NULL, parameters = list())
  convert <- s$.__enclos_env__$private$pantherConvert
  reply <- function(x, status = 200L) structure(list(url = "https://pantherdb.org/x", status_code = status, headers = list(`Content-Type` = "application/json"),
                                                     content = charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE)))), class = "response")
  mapped <- function(ids) reply(list(search = list(mapped_genes = list(gene = lapply(ids, function(i) list(mapped_id_list = i, accession = paste0("P_", i), sf_name = i))))))
  ids <- sprintf("G%d", 1:9000)   # three batches
  calls <- 0L
  flaky <- function(url, body, ...) { calls <<- calls + 1L; if (calls == 2L) reply(list(), 500L) else mapped(strsplit(body$geneInputList, ",")[[1]]) }
  testthat::local_mocked_bindings(POST = flaky, .package = "httr")
  expect_equal(convert(ids)$input, ids)
  expect_equal(calls, 4L)

  # The second batch never works: no partial table.
  dead <- function(url, body, ...) { b <- strsplit(body$geneInputList, ",")[[1]]; if ("G4001" %in% b) reply(list(search = list(error = "busy"))) else mapped(b) }
  testthat::local_mocked_bindings(POST = dead, .package = "httr")
  expect_error(convert(ids), "did not answer for 4,000 of the 9,000 IDs")

  # A batch with no gene known to PANTHER is an answer, not a failure.
  none <- function(url, body, ...) { b <- strsplit(body$geneInputList, ",")[[1]]; if ("G4001" %in% b) reply(list(search = list(unmapped_list = list(unmapped = b)))) else mapped(b) }
  testthat::local_mocked_bindings(POST = none, .package = "httr")
  expect_equal(nrow(convert(ids)), 5000)
})
