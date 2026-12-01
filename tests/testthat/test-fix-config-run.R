# Regression tests for review items H2 (Reactome yeast taxids), H6 (background metric defaults),
# H7 (WebGestalt database codes) and H9 (lists of Entrez Gene numbers). No network calls.

fake_json_response <- function(x) {
  structure(list(url = "https://x", status_code = 200L, content = charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE))),
                 headers = list(`Content-Type` = "application/json")), class = "response")
}

reactome_pathway <- function(stId, taxId) {
  list(stId = stId, name = paste("pathway", stId), species = list(taxId = taxId),
       entities = list(pValue = 1e-6, fdr = 1e-5, total = 20, found = 3, ratio = 0.002))
}

run_reactome <- function(taxid) {
  sent <- new.env()
  testthat::local_mocked_bindings(POST = function(url, query = NULL, body = NULL, ...) {
    if (grepl("/found/all$", url)) return(fake_json_response(list(list(pathway = "R-SCE-1", entities = list(list(id = "CDC28"))))))
    sent$species <- query$species
    fake_json_response(list(summary = list(token = "tok"), identifiersNotFound = 0,
                            pathways = list(reactome_pathway("R-SCE-1", "4932"), reactome_pathway("R-HSA-2", "9606"))))
  }, .package = "httr")
  out <- ReactomeORAStrategy$new()$run(c("CDC28", "CLN1", "CLN2"), taxid, NULL,
                                       list(datasources = "REAC", metric = "fdr", threshold = 0.05))
  list(out = out, species = sent$species)
}

test_that("Reactome asks for and keeps the species taxid for yeast strain taxids (H2)", {
  r <- run_reactome(559292L)
  expect_equal(r$species, "4932")
  expect_equal(r$out$result$Term_ID, "R-SCE-1")
  expect_equal(r$out$result$`Positive Hits`, "CDC28")
  expect_equal(run_reactome(284812L)$species, "4896")
  # Taxids Reactome already uses are sent unchanged.
  expect_equal(run_reactome(4932L)$out$result$Term_ID, "R-SCE-1")
})

test_that("Reactome sends IDs as given for organisms g:Profiler cannot convert for (H2)", {
  expect_equal(getDefaultTargetNamespace(ToolId$REACTOME, 4932L), "USERINPUT")
  expect_equal(getDefaultTargetNamespace(ToolId$REACTOME, 44689L), "USERINPUT")
  expect_equal(getDefaultTargetNamespace(ToolId$REACTOME, 559292L), "ENSG")
  expect_equal(getDefaultTargetNamespace(ToolId$REACTOME, 9606L), "ENSG")
  # Every organism offered for Reactome either has a g:Profiler name or skips conversion.
  for (tx in TOOL_ORGANISMS[[ToolId$REACTOME]]) {
    ns <- getDefaultTargetNamespace(ToolId$REACTOME, tx)
    short <- ORGANISMS$short_name[ORGANISMS$taxid == tx][1]
    expect_true(identical(ns, "USERINPUT") || (!is.na(short) && nzchar(short)), info = as.character(tx))
  }
})

test_that("a custom background keeps the corrected metric the form shows (H6)", {
  lst <- list(name = "L", ids = c("TP53", "BRCA1"), organismTaxId = 9606L, analyteType = "gene")
  bg <- list(name = "BG", ids = c("TP53", "BRCA1", "EGFR"), organismTaxId = 9606L, analyteType = "gene")
  for (tool in c(ToolId$PANTHER, ToolId$STRING, ToolId$WEBGESTALT)) {
    withBg <- build_run_params(tool, lst, NULL, 0.05, NULL, bg)
    expect_equal(withBg$backgroundMode, "custom", info = tool)
    expect_equal(withBg$metric, TOOLS[[tool]]$defaultMetricGenome, info = tool)
  }
  # An explicit choice of uncorrected p-values / Top 100 is still honoured.
  expect_equal(build_run_params(ToolId$PANTHER, lst, NULL, 0.05, "NONE", bg)$metric, "NONE")
  expect_equal(build_run_params(ToolId$STRING, lst, NULL, 0.05, "p_value", bg)$metric, "p_value")
  expect_equal(build_run_params(ToolId$WEBGESTALT, lst, NULL, 0.05, "top", bg)$metric, "top")
  # No tool falls back to an uncorrected metric or Top 100 because of a background.
  for (tool in names(TOOLS)) {
    m <- getDefaultMetric(tool, hasBackground = TRUE)
    expect_false(isTRUE(m %in% c("NONE", "p_value", "top", "none")), info = tool)
  }
})

test_that("WebGestalt database codes exist and DrugBank is not offered (H7)", {
  wg <- TOOLS[[ToolId$WEBGESTALT]]
  expect_equal(wg$datasourceCodes[["WP"]], "pathway_WikiPathways")
  expect_false("DRUGBANK" %in% wg$datasources)
  expect_null(wg$datasourceCodes[["DRUGBANK"]])
  expect_true(all(wg$datasources %in% names(wg$datasourceCodes)))
  expect_equal(resolve_tool_datasources(ToolId$WEBGESTALT, 9606L, c("WP", "DRUGBANK")), "WP")
})

# --- H9: Entrez Gene numbers ------------------------------------------------

entrez_session <- function(tool, ids, idFormat = "ENTREZGENE_ACC", bgIds = NULL) {
  mk <- function(name, x) UnrankedAnalyteList$new(name = name, analyteType = AnalyteType$GENE, ids = x, organismTaxId = 9606L, idFormat = idFormat)
  ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L, toolName = tool, organism = 9606L,
                           input = mk("L", ids), paradigm = ParadigmId$ORA, background = if (!is.null(bgIds)) mk("BG", bgIds),
                           parameters = list(datasources = c("GO:BP"), threshold = 0.05, namespace = "Default namespace",
                                             metric = "BH", backgroundMode = if (is.null(bgIds)) "genome" else "custom"))
}

# gconvert stub: like g:Profiler, it resolves bare numbers only when numeric_ns is given.
mock_gconvert <- function(calls) {
  function(query, organism = "hsapiens", target = "ENSG", numeric_ns = "", mthreshold = Inf, filter_na = TRUE) {
    calls$log[[length(calls$log) + 1]] <- list(query = query, target = target, numeric_ns = numeric_ns)
    if (all(grepl("^[0-9]+$", query)) && !nzchar(numeric_ns)) return(NULL)
    data.frame(input = query, target = paste0(target, "_", query), name = paste0("G", query), stringsAsFactors = FALSE)
  }
}

test_that("Entrez Gene numbers are mapped for WebGestalt, input and background (H9)", {
  calls <- new.env(); calls$log <- list()
  testthat::local_mocked_bindings(gconvert = mock_gconvert(calls), .package = "gprofiler2")
  testthat::local_mocked_bindings(WebGestaltR = function(...) NULL, .package = "WebGestaltR")
  s <- entrez_session(ToolId$WEBGESTALT, c("7157", "672"), bgIds = c("7157", "672", "1956"))
  msgs <- character(0)
  withCallingHandlers(s$execute(), warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_false(any(grepl("Gene conversion failed", msgs)))
  expect_equal(vapply(calls$log, `[[`, "", "numeric_ns"), c("ENTREZGENE_ACC", "ENTREZGENE_ACC"))
  expect_equal(s$getConversionTable()$target, c("ENTREZGENE_ACC_7157", "ENTREZGENE_ACC_672"))
  expect_equal(nrow(s$getBackgroundConversionTable()), 3L)
})

test_that("Entrez Gene numbers reach g:Profiler as Ensembl genes (H9)", {
  calls <- new.env(); calls$log <- list(); sent <- new.env()
  testthat::local_mocked_bindings(gconvert = mock_gconvert(calls), .package = "gprofiler2")
  testthat::local_mocked_bindings(gprofiler_gost = function(query, ...) { sent$query <- query; NULL })
  s <- entrez_session(ToolId$GPROFILER, c("7157", "672"))
  suppressWarnings(s$execute())
  expect_equal(calls$log[[1]]$target, "ENSG")
  expect_equal(calls$log[[1]]$numeric_ns, "ENTREZGENE_ACC")
  expect_equal(sent$query, c("ENSG_7157", "ENSG_672"))
})

test_that("symbol lists and mixed lists are not treated as Entrez numbers (H9)", {
  calls <- new.env(); calls$log <- list(); sent <- new.env()
  testthat::local_mocked_bindings(gconvert = mock_gconvert(calls), .package = "gprofiler2")
  testthat::local_mocked_bindings(gprofiler_gost = function(query, ...) { sent$query <- query; NULL })
  s <- entrez_session(ToolId$GPROFILER, c("TP53", "BRCA1"), idFormat = "USERINPUT")
  suppressWarnings(s$execute())
  expect_length(calls$log, 0)  # g:Profiler reads symbols itself
  expect_equal(sent$query, c("TP53", "BRCA1"))
  priv <- entrez_session(ToolId$WEBGESTALT, c("7157", "TP53"))$.__enclos_env__$private
  expect_equal(priv$numericNs(priv$.input), "")
})
