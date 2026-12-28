# Regression tests for review items M29, M32, M33, M34, M35, M36, M41, M95 and X1
# (run reuse, run parameters, organism and ID-format configuration). No network calls.

human_list <- function(ids = c("TP53", "BRCA1", "EGFR"), taxid = 9606L, name = "L")
  list(name = name, ids = ids, organismTaxId = taxid, analyteType = "gene", idFormat = "USERINPUT")

# A run's parameters as stored after it finished: execute() resolved the namespace, then JSON (api/helpers.R).
stored_params <- function(p, namespace = "USERINPUT") {
  p$namespace <- namespace
  jsonlite::fromJSON(as.character(jsonlite::toJSON(p, auto_unbox = TRUE, null = "null", na = "null", digits = NA)), simplifyVector = TRUE)
}

test_that("a ranked list of more than 20,000 IDs can be an ORA input or background (M29)", {
  big <- c(human_list(paste0("G", 1:25000), name = "volcano"), list(scores = as.numeric(1:25000)))
  expect_equal(.as_analyte_list(big)$size(), 25000)
  expect_true(inherits(.as_analyte_list(big), "UnrankedAnalyteList"))
  # An uploaded background (a plain list, capped at creation by the API) may be as long as a ranked list; no list longer.
  expect_equal(.as_analyte_list(human_list(paste0("G", 1:25000)))$size(), 25000)
  expect_error(.as_analyte_list(human_list(paste0("G", 1:(MAX_RANKED_IDS + 1)))), "Too many items")
  expect_error(.as_analyte_list(c(human_list(paste0("G", 1:(MAX_RANKED_IDS + 1))), list(scores = 1))), "Too many items")
})

test_that("a finished run is reused for the same request (X1, M32)", {
  lst <- human_list()
  new <- build_run_params(ToolId$GPROFILER, lst, c("GO:BP", "KEGG"), 0.05, NULL, NULL)
  expect_true(run_params_match(stored_params(new, "USERINPUT"), new, 9606L, 9606L))
  expect_true(run_params_match(stored_params(new, "ENSP"), new, 9606L, 9606L))
  # A queued run (same params) still matches; two different resolved namespaces do not.
  expect_true(run_params_match(new, new, 9606L, 9606L))
  expect_false(run_params_match(stored_params(new, "ENSG"), stored_params(new, "ENSP"), 9606L, 9606L))
  # Other differences still prevent reuse.
  other <- build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, NULL)
  expect_false(run_params_match(stored_params(new), other, 9606L, 9606L))
  expect_false(run_params_match(stored_params(new), new, 9606L, 10090L))
})

test_that("a run whose ID mapping or tool call failed ends as an error, not as an empty run (M32)", {
  lst <- human_list()
  testthat::local_mocked_bindings(gconvert = function(...) NULL, .package = "gprofiler2")
  p <- build_run_params(ToolId$WEBGESTALT, lst, c("GO:BP"), 0.05, NULL, NULL)
  expect_error(execute_ora_run(ToolId$WEBGESTALT, lst, p), "could not map the list's IDs")

  testthat::local_mocked_bindings(gprofiler_gost = function(...) stop("g:Profiler returned an error (HTTP 503)."))
  p <- build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, NULL)
  expect_error(execute_ora_run(ToolId$GPROFILER, lst, p), "Enrichment failed for gProfiler.*HTTP 503")
})

test_that("a tool outage that the strategy catches itself also ends as an error (M32)", {
  lst <- human_list()
  testthat::local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = query, name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  testthat::local_mocked_bindings(setEnrichrSite = function(...) invisible(NULL), .package = "enrichR")
  testthat::local_mocked_bindings(enrichr_query = function(...) stop("HTTP 502"))
  p <- build_run_params(ToolId$ENRICHR, lst, c("KEGG"), 0.05, NULL, NULL)
  expect_error(execute_ora_run(ToolId$ENRICHR, lst, p), "enrichR strategy error.*HTTP 502")

  # ID mapping works, the enrichment call answers 502.
  fake <- function(url, code, json = "") structure(list(url = url, status_code = code, content = charToRaw(json), headers = list()), class = "response")
  testthat::local_mocked_bindings(POST = function(url, ...) {
    if (grepl("geneinfo", url)) return(fake(url, 200L, '{"search":{"mapped_genes":{"gene":[{"mapped_id_list":"TP53","accession":"HUMAN|P53","sf_name":"TP53"}]}}}'))
    if (grepl("get_string_ids", url)) return(fake(url, 200L, '[{"queryItem":"TP53","stringId":"9606.ENSP1","preferredName":"TP53"}]'))
    fake(url, 502L)
  }, .package = "httr")
  p <- build_run_params(ToolId$PANTHER, lst, c("GO:BP"), 0.05, NULL, NULL)
  expect_error(execute_ora_run(ToolId$PANTHER, lst, p), "Connection to PANTHER failed")
  p <- build_run_params(ToolId$STRING, lst, c("GO:BP"), 0.05, NULL, NULL)
  expect_error(execute_ora_run(ToolId$STRING, lst, p), "Connection to STRING could not be established")

  # A tool's own "no significant results" warning is not a failure.
  testthat::local_mocked_bindings(gprofiler_gost = function(...) { renderWarning("No significant enrichment results found in GeneCodis analysis"); NULL })
  out <- execute_ora_run(ToolId$GPROFILER, lst, build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, NULL))
  expect_equal(c(out$status, out$resultCount), c("complete", "0"))
})

test_that("a run with no significant terms still completes (M32)", {
  testthat::local_mocked_bindings(gprofiler_gost = function(...) NULL)
  lst <- human_list()
  out <- execute_ora_run(ToolId$GPROFILER, lst, build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, NULL))
  expect_equal(out$status, "complete")
  expect_equal(out$resultCount, 0L)
})

test_that("a tool that offers none of the chosen sources gets none, not GO and KEGG (M41)", {
  cells <- c("PANGLAO", "CELLMARKER", "AZIMUTH", "TABULA", "CELLTYPE")
  expect_length(resolve_tool_datasources(ToolId$GPROFILER, 9606L, cells), 0)
  expect_length(build_run_params(ToolId$GPROFILER, human_list(), cells)$datasources, 0)
  # Mouse Enrichr has no literature libraries.
  expect_length(resolve_tool_datasources(ToolId$ENRICHR, 10090L, c("GENESIGDB", "RUMMAGENE")), 0)
  # Tools that do offer some of them get just those; an empty request keeps the defaults.
  expect_equal(resolve_tool_datasources(ToolId$GPROFILER, 9606L, c("GO:BP", "PANGLAO")), "GO:BP")
  expect_setequal(resolve_tool_datasources(ToolId$GPROFILER, 9606L, NULL), DATASOURCES_DEFAULT_SELECTED)
  # Such a run, if submitted, stops with a clear reason instead of running other sources.
  p <- build_run_params(ToolId$GPROFILER, human_list(), cells)
  expect_error(execute_ora_run(ToolId$GPROFILER, human_list(), p), "offers none of the chosen sources")
})

test_that("a background list of another organism is not used (M95)", {
  lst <- human_list()
  mouseBg <- human_list(c("Trp53", "Brca1", "Egfr", "Myc"), taxid = 10090L, name = "mouse bg")
  humanBg <- human_list(c("TP53", "BRCA1", "EGFR", "MYC"), name = "human bg")
  p <- build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, mouseBg)
  expect_equal(p$backgroundMode, "genome")
  expect_null(p$backgroundList)
  p <- build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.05, NULL, humanBg)
  expect_equal(p$backgroundMode, "custom")
  expect_equal(p$backgroundList, "human bg")
})

test_that("pig and wheat use g:Profiler's reference assemblies (M33)", {
  pig <- ORGANISMS[ORGANISMS$taxid == 9823L, ]
  expect_equal(nrow(pig), 1L)
  expect_equal(pig$short_name, "sscrofa")
  expect_equal(pig$print_name, "Sus scrofa (Pig) [NCBI Tax. ID: 9823]")
  expect_equal(ORGANISMS$short_name[ORGANISMS$taxid == 4565L], "taestivum")
  expect_equal(.organism_short_name(9823L), "sscrofa")
})

test_that("GeneCodis sources are filtered for pig and E. coli (M34)", {
  expect_equal(resolve_tool_datasources(ToolId$GENECODIS, 9823L, c("GO:BP", "HP", "OMIM", "WP", "LINCS", "REAC")), c("GO:BP", "REAC"))
  expect_equal(resolve_tool_datasources(ToolId$GENECODIS, 511145L, c("GO:BP", "REAC", "WP", "KEGG")), c("GO:BP", "KEGG"))
  expect_equal(organismDatasourceKey(511145L), "ecoli")
  expect_equal(organismDatasourceKey(9606L), "hsapiens")
  # Human keeps its full list.
  expect_equal(resolve_tool_datasources(ToolId$GENECODIS, 9606L, c("GO:BP", "HP", "WP")), c("GO:BP", "HP", "WP"))
})

test_that("the yeast shortcut is the taxid most tools support (M35)", {
  expect_true(559292L %in% WORKSPACE_COMMON_ORGANISM_TAXIDS)
  expect_false(4932L %in% WORKSPACE_COMMON_ORGANISM_TAXIDS)
  for (tool in c(ToolId$GPROFILER, ToolId$WEBGESTALT, ToolId$ENRICHR, ToolId$PANTHER, ToolId$GENECODIS,
                 ToolId$CLUSTERPROFILER, ToolId$REACTOME))
    expect_true(tool_supports_organism(tool, 559292L), info = tool)
  expect_equal(.organism_short_name(559292L), "scerevisiae")
})

test_that("the common Entrez format is the numeric Entrez Gene ID (M36)", {
  fmt <- function(v) Filter(function(e) identical(e$value, v), WORKSPACE_ID_FORMATS)[[1]]
  expect_true(fmt("ENTREZGENE_ACC")$common)
  expect_equal(fmt("ENTREZGENE_ACC")$label, "Entrez Gene ID")
  expect_equal(fmt("ENTREZGENE_ACC")$example, "7157")
  expect_false(fmt("ENTREZGENE")$common)
  expect_equal(fmt("ENTREZGENE")$label, "Entrez Gene Name")
  expect_equal(fmt("ENTREZGENE")$example, "TP53")
  expect_equal(fmt("UNIPROT_GN")$example, "TP53")
  expect_equal(normalizeWorkspaceIdFormat("ENTREZ"), "ENTREZGENE_ACC")
  expect_equal(getWorkspaceIdFormatLabel("ENTREZGENE_ACC"), "Entrez Gene ID")
})
