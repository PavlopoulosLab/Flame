# Review item L63: every run stores the IDs it analysed (inputIds), so Run details do not depend
# on the list as it is now. No network: g:Profiler, clusterProfiler and the ORA session are stubbed.

.w2l_genes <- c("TP53", "MYC", "EGFR", "BRCA1", "BRCA2", "PTEN", "KRAS", "AKT1", "CDK2", "CDK4",
                "RB1", "MDM2", "ATM", "CHEK2", "ERBB2", "JAK1", "STAT3", "SMAD4", "APC", "VHL")

test_that("L63: custom-set ORA runs store their input IDs, also those in no set", {
  sets <- list(list(id = "S1", name = "set 1", genes = c("TP53", "MYC", "EGFR")))
  out <- execute_gmt_run(list(name = "L", ids = c("TP53", "MYC", "NOPE")), sets, "My sets", 1, "BH")
  expect_equal(out$inputIds, c("TP53", "MYC", "NOPE"))
  # Also when nothing in the list is in the source (the early return).
  out <- execute_gmt_run(list(name = "L", ids = c("X1", "X2")), sets, "My sets", 1, "BH")
  expect_equal(out$inputIds, c("X1", "X2"))
})

test_that("L63: GSEA runs store their input IDs, also the unmapped ones", {
  local_mocked_bindings(gconvert = function(query, ...) {
    q <- as.character(query)[-1]  # the first ID does not map
    data.frame(input = q, target = as.character(1000 + seq_along(q)), name = q, stringsAsFactors = FALSE)
  }, .package = "gprofiler2")
  local_mocked_bindings(cp_enrich = function(...) list(df = NULL, sets = list(), symbols = character(0), universeSize = 0, notes = character(0)))
  ids <- c("UNMAPPED", .w2l_genes)
  lst <- list(name = "r", ids = ids, scores = seq(2, -2, length.out = length(ids)), organismTaxId = 9606L,
              analyteType = "GENE", idFormat = "USERINPUT")
  out <- execute_gsea_run(lst, list(metric = "BH", threshold = 0.05, datasources = "GO:BP"))
  expect_equal(out$inputIds, ids)
  expect_false("UNMAPPED" %in% out$conversionTable$input)
})

test_that("L63: ORA runs store their input IDs", {
  fake <- list(new = function(...) list(
    execute = function() invisible(NULL), hasResults = function() FALSE,
    getConversionTable = function() data.frame(input = "TP53", target = "ENSG1", name = "TP53"),
    getBackgroundConversionTable = function() NULL, getResults = function() NULL,
    getRunDetailsPayload = function() NULL, getParameters = function() list(),
    getBackgroundSize = function() NULL, getNoHitAnalytes = function() character(0)))
  local_mocked_bindings(ORAEnrichmentSession = fake)
  out <- execute_ora_run(ToolId$GPROFILER, list(name = "L", ids = c("TP53", "NOPE"), organismTaxId = 9606L, analyteType = "GENE"),
                         list(datasources = "GO:BP", threshold = 0.05, backgroundMode = "genome"))
  expect_equal(out$inputIds, c("TP53", "NOPE"))
})

test_that("L63: a run output with inputIds still goes to and from a session file", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  out <- list(status = "complete", results = NULL, parameters = list(threshold = 0.05),
              conversionTable = data.frame(input = "TP53", target = "ENSG1", name = "TP53", stringsAsFactors = FALSE),
              inputIds = c("TP53", "NOPE"), messages = character(0))
  back <- e$run_output_from_json(jsonlite::fromJSON(e$to_json(e$run_output_to_json(out)), simplifyVector = FALSE))
  expect_equal(back$status, "complete")
  expect_equal(back$conversionTable$input, "TP53")
})
