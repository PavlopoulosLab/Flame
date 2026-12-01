# Regression tests for review items L82, L83, L84, L85, L86, L87, L88 and L117 (tool strategies and links).
# No network: HTTP calls and tool packages are stubbed.

fixl_response <- function(text, status = 200L, type = "application/json") {
  structure(list(url = "https://x", status_code = status, content = charToRaw(text),
                 headers = list(`Content-Type` = type)), class = "response")
}

fixl_panther_json <- function(id, label) {
  as.character(jsonlite::toJSON(list(results = list(result = list(list(
    term = list(id = id, label = label), number_in_list = 5L, number_in_reference = 100L,
    expected = 1, fold_enrichment = 5, plus_minus = "+", pValue = 1e-4, fdr = 1e-4)))), auto_unbox = TRUE))
}

fixl_session <- function(tool, organism = 9606L, ids = c("TP53", "BRCA1"), datasources = "GO:BP") {
  ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L, toolName = tool, organism = organism,
    input = UnrankedAnalyteList$new(name = "L", analyteType = AnalyteType$GENE, ids = ids, organismTaxId = organism),
    paradigm = ParadigmId$ORA,
    parameters = list(datasources = datasources, threshold = 0.05, namespace = "Default namespace", metric = "FDR",
                      backgroundMode = "genome"))
}

# --- L82 and L86: PANTHER keeps the datasets that worked ----------------------------

test_that("a PANTHER reply that is not JSON skips that dataset only (L82)", {
  p <- PANTHERORAStrategy$new()$.__enclos_env__$private
  out <- p$parseResponses(list(
    "GO:0008150" = fixl_response("<html><body>Down for maintenance</body></html>", type = "text/html"),
    "ANNOT_TYPE_ID_REACTOME_PATHWAY" = fixl_response(fixl_panther_json("R-HSA-1", "a pathway"))), "FDR", 0.05)
  expect_equal(out$Source, "REAC")
  expect_equal(out$Term_ID, "R-HSA-1")
})

test_that("one failed PANTHER dataset request keeps the results of the others (L86)", {
  local_mocked_bindings(POST = function(url, body = NULL, ...) {
    switch(body$annotDataSet,
           "GO:0008150" = fixl_response("Service unavailable", 503L, "text/plain"),
           "GO:0003674" = stop("Timeout was reached"),
           "ANNOT_TYPE_ID_REACTOME_PATHWAY" = fixl_response(fixl_panther_json("R-HSA-1", "a pathway")))
  }, .package = "httr")
  s <- PANTHERORAStrategy$new()
  params <- list(datasources = c("GO:BP", "GO:MF", "REAC"), metric = "FDR", threshold = 0.05)
  w <- character(0)
  out <- withCallingHandlers(s$run(c("TP53", "BRCA1"), 9606L, NULL, params),
                             warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_equal(out$result$Term_ID, "R-HSA-1")
  expect_true(any(grepl("failed for GO:BP", w)))
  expect_true(any(grepl("failed for GO:MF", w)))
  # Nothing comes back when every dataset fails.
  local_mocked_bindings(POST = function(url, body = NULL, ...) fixl_response("", 500L, "text/plain"), .package = "httr")
  expect_null(suppressWarnings(s$run(c("TP53", "BRCA1"), 9606L, NULL, params)))
})

# --- L83: WebGestalt reference size ---------------------------------------------------

test_that("a failed WebGestalt reference-size request keeps the results (L83)", {
  wg <- data.frame(geneSet = c("hsa04110", "GO:0006915"), description = c("Cell cycle", "apoptotic process"),
                   link = NA_character_, size = c(124, 500), overlap = c(2, 2), expect = 1, enrichmentRatio = 2,
                   pValue = c(1e-4, 1e-3), FDR = c(0.01, 0.02), overlapId = c("1029;7157", "7157;672"),
                   userId = c("CDKN2A;TP53", "TP53;BRCA1"),
                   database = c("pathway_KEGG", "geneontology_Biological_Process_noRedundant"), stringsAsFactors = FALSE)
  local_mocked_bindings(WebGestaltR = function(...) wg, .package = "WebGestaltR")
  # The "internal" method has no https support, so url() fails at once, offline, like a network error.
  withr::local_options(url.method = "internal")
  s <- WebGestaltORAStrategy$new()
  params <- list(datasources = c("KEGG", "GO:BP"), threshold = 0.05, namespace = "USERINPUT", metric = "BH")
  expect_warning(out <- s$run(c("CDKN2A", "TP53", "BRCA1"), 9606L, NULL, params), "reference size could not be fetched")
  expect_equal(nrow(out$result), 2)
  expect_null(out$backgroundSize)
  # No significant terms: no reference request at all.
  local_mocked_bindings(WebGestaltR = function(...) NULL, .package = "WebGestaltR")
  expect_no_warning(expect_null(s$run(c("CDKN2A", "TP53"), 9606L, NULL, params)))
})

# --- L84: run_flame finds the source folder ------------------------------------------

test_that("run_flame finds the Flame source folder, not the installed package path (L84)", {
  root <- normalizePath(testthat::test_path("..", ".."))
  skip_if_not(file.exists(file.path(root, "api", "run.R")))
  withr::local_envvar(FLAME_ROOT = "")
  # An installed package: its folder has no api/.
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "flame")); writeLines("Package: flame", file.path(lib, "flame", "DESCRIPTION"))
  local_mocked_bindings(getFlameRoot = function() file.path(lib, "flame"))
  # From a subfolder of the source tree.
  withr::with_dir(file.path(root, "tests", "testthat"), expect_equal(findFlameSourceRoot(), root))
  # From elsewhere, with FLAME_ROOT.
  elsewhere <- withr::local_tempdir()
  withr::with_dir(elsewhere, {
    expect_null(findFlameSourceRoot())
    expect_error(run_flame(), "Could not find the Flame source folder")
    withr::with_envvar(c(FLAME_ROOT = root), expect_equal(findFlameSourceRoot(), root))
  })
})

# --- L85 and L88: MSigDB links --------------------------------------------------------

fixl_links <- function(tool, organism, df) {
  df$Term_ID_noLinks <- df$Term_ID
  out <- fixl_session(tool, organism)$.__enclos_env__$private$attachDBLinks(df)
  stats::setNames(vapply(out$Term_ID, extractHref, "", USE.NAMES = FALSE), df$Source)
}

test_that("clusterProfiler TF and MIRNA sets link to MSigDB, other tools keep TRANSFAC and miRBase (L85)", {
  cp <- data.frame(Source = c("TF", "MIRNA"), Term_ID = c("TP53_TARGET_GENES", "MIR21_5P"), stringsAsFactors = FALSE)
  links <- fixl_links(ToolId$CLUSTERPROFILER, 9606L, cp)
  expect_equal(unname(links), c("https://www.gsea-msigdb.org/gsea/msigdb/human/geneset/TP53_TARGET_GENES.html",
                                "https://www.gsea-msigdb.org/gsea/msigdb/human/geneset/MIR21_5P.html"))
  gp <- data.frame(Source = c("TF", "MIRNA"), Term_ID = c("TF:M00001_1", "MIRNA:hsa-miR-21-5p"), stringsAsFactors = FALSE)
  links <- fixl_links(ToolId$GPROFILER, 9606L, gp)
  expect_match(links[["TF"]], "gene-regulation.com/.*factor=TF%3AM00001_1|gene-regulation.com/.*factor=TF:M00001_1")
  expect_match(links[["MIRNA"]], "^https://www.mirbase.org/textsearch.shtml\\?q=hsa-miR-21-5p")
  # The source picker names both databases.
  reg <- names(DATASOURCES_PRINT[["Regulatory motifs in DNA"]])
  expect_true(any(grepl("TRANSFAC", reg) & grepl("GTRD", reg)))
  expect_true(any(grepl("miRTarBase", reg) & grepl("miRDB", reg)))
})

test_that("mouse MSigDB sets link to the mouse page, others to the human page (L88)", {
  df <- data.frame(Source = c("POSITIONAL", "CELLTYPE", "HALLMARK", "TF", "ONCOGENIC"),
                   Term_ID = c("chr10A1", "DESCARTES_ORGANOGENESIS_CHONDROCYTES_AND_OSTEOBLASTS", "HALLMARK_APOPTOSIS",
                               "TRP53_TARGET_GENES", "KRAS.DF.V1_UP"), stringsAsFactors = FALSE)
  mouse <- fixl_links(ToolId$CLUSTERPROFILER, 10090L, df)
  expect_equal(unname(mouse), paste0("https://www.gsea-msigdb.org/gsea/msigdb/",
                                     c("mouse", "mouse", "mouse", "mouse", "human"), "/geneset/", df$Term_ID, ".html"))
  # Oncogenic signatures have no mouse collection: human sets mapped by orthology, as msigdb_sets does.
  expect_null(MSIGDB_MOUSE_CODES[["ONCOGENIC"]])
  human <- fixl_links(ToolId$CLUSTERPROFILER, 9606L, df)
  expect_true(all(grepl("/msigdb/human/geneset/", human)))
})

# --- L87: STRING maps every input ----------------------------------------------------

# Like STRING: one row per protein in a request (the last input that names it).
fixl_string_post <- function(calls) {
  proteins <- c(TP53 = "9606.ENSP00000269305", P53 = "9606.ENSP00000269305", ENSG00000141510 = "9606.ENSP00000269305",
                BRCA1 = "9606.ENSP00000418960")
  function(url, body = NULL, ...) {
    if (!grepl("get_string_ids", url)) { calls$enrich <- body$identifiers; return(fixl_response("category\tterm\n", type = "text/plain")) }
    calls$n <- (calls$n %||% 0L) + 1L
    ids <- strsplit(body$identifiers, "%0d", fixed = TRUE)[[1]]
    ids <- ids[ids %in% names(proteins)]
    keep <- ids[!duplicated(proteins[ids], fromLast = TRUE)]
    rows <- lapply(keep, function(i) list(queryItem = i, stringId = proteins[[i]], preferredName = if (grepl("BRCA", i)) "BRCA1" else "TP53"))
    fixl_response(as.character(jsonlite::toJSON(rows, auto_unbox = TRUE)))
  }
}

test_that("STRING mapping keeps inputs that name the same protein (L87)", {
  calls <- new.env()
  local_mocked_bindings(POST = fixl_string_post(calls), .package = "httr")
  ids <- c("TP53", "P53", "BRCA1", "ENSG00000141510", "NOTAGENE")
  ct <- fixl_session(ToolId$STRING, ids = ids)$.__enclos_env__$private$stringConvert(ids)
  expect_setequal(ct$input, c("TP53", "P53", "BRCA1", "ENSG00000141510"))
  expect_equal(unname(ct$target[match(c("TP53", "P53", "ENSG00000141510"), ct$input)]), rep("9606.ENSP00000269305", 3))
  expect_lte(calls$n, 4L)
  # A list without shared proteins needs one request, as before.
  calls$n <- 0L
  ct <- fixl_session(ToolId$STRING)$.__enclos_env__$private$stringConvert(c("TP53", "BRCA1"))
  expect_equal(nrow(ct), 2)
  expect_equal(calls$n, 1L)
})

test_that("STRING enrichment gets each protein once (L87)", {
  calls <- new.env()
  local_mocked_bindings(POST = fixl_string_post(calls), .package = "httr")
  s <- fixl_session(ToolId$STRING, ids = c("TP53", "ENSG00000141510", "BRCA1"))
  suppressWarnings(s$execute())
  expect_setequal(s$.__enclos_env__$private$.conversionTable$input, c("TP53", "ENSG00000141510", "BRCA1"))
  sent <- strsplit(calls$enrich, "%0d", fixed = TRUE)[[1]]
  expect_setequal(sent, c("9606.ENSP00000269305", "9606.ENSP00000418960"))
  expect_equal(length(sent), 2)
})

# --- L117: GSEA run parameters ------------------------------------------------------

test_that("GSEA parameters store namespace and paradigm once (L117)", {
  local_mocked_bindings(gconvert = function(query, ...) data.frame(input = query, target = as.character(seq_along(query)),
                                                                  name = query, stringsAsFactors = FALSE), .package = "gprofiler2")
  local_mocked_bindings(cp_enrich = function(...) list(df = NULL, sets = list(), symbols = character(0), universeSize = 0, notes = character(0)))
  lst <- list(name = "r", ids = paste0("GENE", 1:20), scores = seq(2, -2, length.out = 20), organismTaxId = 9606L,
              analyteType = "GENE", idFormat = "USERINPUT")
  params <- build_run_params(ToolId$CLUSTERPROFILER, list(name = "r", ids = lst$ids, organismTaxId = 9606L, analyteType = "gene"),
                             "GO:BP", 0.05, "BH")
  params$paradigm <- ParadigmId$GSEA
  out <- execute_gsea_run(lst, params)
  p <- out$parameters
  expect_equal(sum(names(p) == "namespace"), 1)
  expect_equal(sum(names(p) == "paradigm"), 1)
  expect_equal(p$namespace, "ENTREZGENE_ACC")
  expect_equal(p$rankedGenes, 20)
  stored <- jsonlite::fromJSON(as.character(jsonlite::toJSON(p, auto_unbox = TRUE, null = "null")))
  expect_false(any(grepl("\\.1$", names(stored))))
  expect_equal(stored$namespace, "ENTREZGENE_ACC")
  # A new request for the same run still reuses it.
  expect_true(run_params_match(stored, params, 9606L, 9606L))
})
