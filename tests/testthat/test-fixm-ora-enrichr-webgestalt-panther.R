# Regression tests for review items M25, M26, M28, M30, M31 and M40 (ORA session, Enrichr, WebGestalt, PANTHER).

fixm_session <- function(tool = ToolId$GPROFILER, ids = c("TP53", "BRCA1"), bgIds = NULL, organism = 9606L, idFormat = "USERINPUT",
                         namespace = "Default namespace", datasources = c("GO:BP")) {
  mk <- function(name, x) UnrankedAnalyteList$new(name = name, analyteType = AnalyteType$GENE, ids = x, organismTaxId = organism, idFormat = idFormat)
  ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L, toolName = tool, organism = organism,
                           input = mk("L", ids), paradigm = ParadigmId$ORA, background = if (!is.null(bgIds)) mk("BG", bgIds),
                           parameters = list(datasources = datasources, threshold = 0.05, namespace = namespace,
                                             metric = "BH", backgroundMode = if (is.null(bgIds)) "genome" else "custom"))
}

collect_warnings <- function(expr) {
  msgs <- character(0)
  withCallingHandlers(expr, warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") })
  msgs
}

# --- M25: custom background that cannot be mapped ------------------------------

test_that("a background that cannot be mapped stops the run instead of using the genome (M25)", {
  ran <- new.env(); ran$called <- FALSE
  testthat::local_mocked_bindings(gconvert = function(query, ...) {
    if ("BG1" %in% query) return(NULL)  # background maps to nothing
    data.frame(input = query, target = paste0("ENSG_", query), name = query, stringsAsFactors = FALSE)
  }, .package = "gprofiler2")
  testthat::local_mocked_bindings(WebGestaltR = function(...) { ran$called <- TRUE; NULL }, .package = "WebGestaltR")
  s <- fixm_session(ToolId$WEBGESTALT, ids = c("TP53", "BRCA1"), bgIds = c("BG1", "BG2"), idFormat = "ENTREZGENE_ACC")
  msgs <- collect_warnings(s$execute())
  expect_false(ran$called)
  expect_false(s$hasResults())
  expect_true(any(grepl("background list could not be mapped", msgs)))
})

test_that("a mapped background is still sent to the tool (M25)", {
  sent <- new.env()
  testthat::local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = paste0("E_", query), name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  testthat::local_mocked_bindings(WebGestaltR = function(referenceGene = NULL, ...) { sent$bg <- referenceGene; NULL }, .package = "WebGestaltR")
  s <- fixm_session(ToolId$WEBGESTALT, ids = c("TP53"), bgIds = c("BG1", "BG2"), idFormat = "ENTREZGENE_ACC")
  suppressWarnings(s$execute())
  expect_equal(sent$bg, c("E_BG1", "E_BG2"))
})

# --- M26: PANTHER query size -----------------------------------------------------

test_that("PANTHER query size is the mapped input count, not the largest overlap (M26)", {
  rows <- list(list(term = list(id = "P00059", label = "p53 pathway"), number_in_list = 8L, number_in_reference = 100L,
                    fold_enrichment = 5, plus_minus = "+", pValue = 1e-6, fdr = 1e-5),
               list(term = list(id = "P00004", label = "other pathway"), number_in_list = 3L, number_in_reference = 50L,
                    fold_enrichment = 3, plus_minus = "+", pValue = 1e-3, fdr = 1e-2))
  resp <- function(withMapped) {
    res <- list(result = rows)
    if (withMapped) res$input_list <- list(mapped_count = 10L, unmapped_count = 0L)
    body <- jsonlite::toJSON(list(results = res), auto_unbox = TRUE)
    structure(list(url = "https://pantherdb.org/x", status_code = 200L, content = charToRaw(as.character(body)),
                   headers = list(`Content-Type` = "application/json")), class = "response")
  }
  p <- PANTHERORAStrategy$new()$.__enclos_env__$private
  out <- p$parseResponses(list(ANNOT_TYPE_ID_PANTHER_PATHWAY = resp(TRUE)), "FDR", 0.05)
  expect_equal(out$`Query size`, c(10, 10))
  out_old <- p$parseResponses(list(ANNOT_TYPE_ID_PANTHER_PATHWAY = resp(FALSE)), "FDR", 0.05)
  expect_equal(out_old$`Query size`, c(8, 8))  # fallback when the count is missing
})

# --- M28 and M40: WebGestalt values and links -------------------------------------

wg_result <- function(withFDR = TRUE) {
  df <- data.frame(geneSet = c("hsa04110", "GO:0006915", "PA1"), description = c("Cell cycle", "apoptotic process", "glad term"),
                   link = c("http://www.kegg.jp/kegg-bin/show_pathway?hsa04110+1029+7157",
                            "http://amigo.geneontology.org/amigo/term/GO:0006915", "http://glad4u.example/PA1"),
                   size = c(124, 500, 40), overlap = c(5, 6, 3), expect = 1, enrichmentRatio = 5,
                   pValue = c(1e-4, 1e-3, 1e-2), FDR = c(0.04, 0.03, 0.02),
                   overlapId = c("1029;7157", "7157;672", "672"), userId = c("CDKN2A;TP53", "TP53;BRCA1", "BRCA1"),
                   database = c("pathway_KEGG", "geneontology_Biological_Process_noRedundant", "disease_GLAD4U"),
                   stringsAsFactors = FALSE)
  if (!withFDR) df$FDR <- NULL
  df
}

test_that("WebGestalt P-value is the corrected FDR, not the raw p-value (M28)", {
  p <- WebGestaltORAStrategy$new()$.__enclos_env__$private
  out <- p$parseResult(wg_result(), 3L, c("KEGG", "GO:BP", "GLAD4U_DISEASE"), "BH")
  expect_equal(out$`P-value`, c(0.04, 0.03, 0.02))
  # Without an FDR column the p-values are adjusted per database with the chosen method.
  raw <- wg_result(FALSE); raw$database <- "pathway_KEGG"; raw$pValue <- c(0.01, 0.02, 0.03)
  out2 <- p$parseResult(raw, 3L, "KEGG", "bonferroni")
  expect_equal(out2$`P-value`, c(0.03, 0.06, 0.09))
})

test_that("WebGestalt term IDs stay plain and KEGG IDs are mapped cleanly (M40)", {
  p <- WebGestaltORAStrategy$new()$.__enclos_env__$private
  out <- p$parseResult(wg_result(), 3L, c("KEGG", "GO:BP", "GLAD4U_DISEASE"), "BH")
  expect_equal(out$Term_ID, c("map04110", "GO:0006915", "PA1"))
  expect_equal(out$Term_ID_noLinks, out$Term_ID)
  expect_false(any(grepl("<", out$Term_ID)))
})

test_that("WebGestalt runs end with one clean link per term (M40)", {
  testthat::local_mocked_bindings(WebGestaltR = function(...) wg_result(), .package = "WebGestaltR")
  testthat::local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = query, name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  r <- suppressWarnings(execute_ora_run(ToolId$WEBGESTALT,
    list(name = "L", ids = c("CDKN2A", "TP53", "BRCA1"), organism = 9606L, analyteType = "gene", idFormat = "USERINPUT"),
    list(datasources = c("KEGG", "GO:BP", "GLAD4U_DISEASE"), threshold = 0.05, namespace = "USERINPUT", metric = "BH",
         backgroundMode = "custom"),
    backgroundList = list(name = "BG", ids = c("CDKN2A", "TP53", "BRCA1", "EGFR"), organism = 9606L, analyteType = "gene", idFormat = "USERINPUT")))
  res <- r$results
  links <- stats::setNames(res$link, res$Term_ID)
  expect_equal(unname(links["map04110"]), "https://www.kegg.jp/kegg-bin/show_pathway?hsa04110")
  expect_equal(unname(links["GO:0006915"]), "https://www.ebi.ac.uk/QuickGO/term/GO:0006915")
  expect_equal(unname(links["PA1"]), "http://glad4u.example/PA1")  # WebGestalt's own link as fallback
  expect_false("Term_Link" %in% names(res))
  expect_false(any(grepl("<|%3C", res$link)))
})

test_that("database links are built from the plain ID even when Term_ID holds an anchor (M40)", {
  p <- fixm_session()$.__enclos_env__$private
  df <- data.frame(Source = c("GO:BP", "KEGG"), Term_ID = c("<a href='x'>GO:1</a>", "<a href='y'>map04110</a>"),
                   Term_ID_noLinks = c("GO:0000001", "map04110"), stringsAsFactors = FALSE)
  out <- p$attachKEGGLinksToDF(p$attachLinksToDF(df, "GO", "https://www.ebi.ac.uk/QuickGO/term/", stopChar = ":"))
  expect_equal(vapply(out$Term_ID, extractHref, "", USE.NAMES = FALSE),
               c("https://www.ebi.ac.uk/QuickGO/term/GO:0000001", "https://www.kegg.jp/kegg-bin/show_pathway?hsa04110"))
})

# --- M30: p = 0 ---------------------------------------------------------------------

test_that("a p-value of 0 gives a finite -log10 p, the largest in the table (M30)", {
  p <- fixm_session()$.__enclos_env__$private
  df <- data.frame(Source = "GO:BP", Term_ID = c("GO:1", "GO:2"), Function = c("a", "b"), `P-value` = c(0, 1e-10),
                   `Term Size` = 10, `Query size` = 5, `Intersection Size` = 3, `Positive Hits` = "A",
                   check.names = FALSE, stringsAsFactors = FALSE)
  out <- p$transformResultTable(df)
  expect_true(all(is.finite(out$`-log10Pvalue`)))
  expect_gt(out$`-log10Pvalue`[1], out$`-log10Pvalue`[2])
})

# --- M31: upper-cased Enrichr hits -----------------------------------------------------

test_that("no-hit analytes match hits whatever their case (M31)", {
  s <- fixm_session(ToolId$ENRICHR, ids = c("Trp53", "Brca1", "Cdk2", "Gapdh"), organism = 10090L)
  priv <- s$.__enclos_env__$private
  priv$.conversionTable <- data.frame(input = c("Trp53", "Brca1", "Cdk2", "Gapdh"), target = c("Trp53", "Brca1", "Cdk2", "Gapdh"), stringsAsFactors = FALSE)
  priv$.results <- data.frame(Term_ID = c("T1", "T2"), `Positive Hits` = c("TRP53,BRCA1", "CDK2"), check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(s$getNoHitAnalytes(), "Gapdh")
})

test_that("Enrichr hits get back the case of the genes that were sent (M31)", {
  p <- EnrichRORAStrategy$new()$.__enclos_env__$private
  er <- data.frame(Term = c("cell cycle (GO:0007049)", "apoptosis (GO:0006915)"), Overlap = c("2/100", "1/50"),
                   Adjusted.P.value = c(0.001, 0.01), Genes = c("TRP53;BRCA1", "CDK2"), stringsAsFactors = FALSE)
  lib <- TOOLS[[ToolId$ENRICHR]]$organismDatasourceCodes$mmusculus[["GO:BP"]]
  rownames(er) <- paste0(lib, c(".1", ".2"))
  out <- p$parseResult(er, 3L, "mmusculus", c("Trp53", "Brca1", "Cdk2"))
  expect_equal(out$`Positive Hits`, c("Trp53,Brca1", "Cdk2"))
  # Without the input list the hits are left as Enrichr gave them.
  expect_equal(p$parseResult(er, 3L, "mmusculus")$`Positive Hits`, c("TRP53,BRCA1", "CDK2"))
})
