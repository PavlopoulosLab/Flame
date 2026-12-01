# Regression tests for review items M31, M32, M34, M35, M36, M37, M39 and M83 (second wave).
# No network: HTTP calls and g:Orth are stubbed.

w2_response <- function(text, status = 200L) {
  structure(list(url = "https://x", status_code = status, content = charToRaw(text),
                 headers = list(`Content-Type` = "text/plain")), class = "response")
}

w2_session <- function(tool, ids, organism = 9606L) {
  ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L,
    toolName = tool, organism = organism,
    input = UnrankedAnalyteList$new(name = "t", analyteType = AnalyteType$GENE, ids = ids, organismTaxId = organism))
}

test_that("hit rollback matches hits whatever their case (M31)", {
  ct <- data.frame(input = c("ENSMUSG1", "ENSMUSG2"), target = c("Trp53", "Brca1"), stringsAsFactors = FALSE)
  res <- data.frame(Term_ID = c("T1", "T2"), `Positive Hits` = c("TRP53,BRCA1", "Trp53"),
                    check.names = FALSE, stringsAsFactors = FALSE)
  out <- rollback_hit_ids(res, ct)
  expect_equal(out$`Positive Hits`, c("ENSMUSG1,ENSMUSG2", "ENSMUSG1"))
  # Hits already in the user's IDs are left as they are.
  same <- data.frame(input = "Trp53", target = "TRP53", stringsAsFactors = FALSE)
  keep <- data.frame(`Positive Hits` = "Trp53", check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(rollback_hit_ids(keep, same)$`Positive Hits`, "Trp53")
})

test_that("STRING runs record the FDR 0.05 cutoff that STRING applies (M37)", {
  lst <- list(name = "l", ids = c("TP53", "MDM2"), organismTaxId = 9606L, analyteType = "gene")
  expect_equal(build_run_params(ToolId$STRING, lst, c("GO:BP"), 0.1)$threshold, 0.05)
  expect_equal(build_run_params(ToolId$STRING, lst, c("GO:BP"), 0.01)$threshold, 0.01)
  expect_equal(build_run_params(ToolId$GPROFILER, lst, c("GO:BP"), 0.1)$threshold, 0.1)
})

test_that("no-hit analytes also match hits written as gene symbols (M39)", {
  s <- w2_session(ToolId$CLUSTERPROFILER, c("ENSG00000141510", "ENSG00000135679", "ENSG00000124762", "ENSG00000111640"))
  priv <- s$.__enclos_env__$private
  priv$.conversionTable <- data.frame(input = c("ENSG00000141510", "ENSG00000135679", "ENSG00000124762", "ENSG00000111640"),
                                      target = c("7157", "4193", "1026", "2597"),
                                      name = c("TP53", "MDM2", "CDKN1A", "GAPDH"), stringsAsFactors = FALSE)
  priv$.results <- data.frame(Term_ID = "GO:1", `Positive Hits` = "TP53,MDM2,CDKN1A", check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(s$getNoHitAnalytes(), "ENSG00000111640")
})

test_that("yeast S288C is offered for STRING and sent to it as 4932 (M35)", {
  expect_true(tool_supports_organism(ToolId$STRING, 559292L))
  expect_equal(stringSpecies(559292L), 4932L)
  expect_equal(stringSpecies(9606L), 9606L)

  sent <- list()
  local_mocked_bindings(POST = function(url, body = NULL, ...) {
    sent[[length(sent) + 1]] <<- body
    if (grepl("get_string_ids", url)) {
      w2_response('[{"queryItem":"CDC28","stringId":"4932.YBR160W","preferredName":"CDC28"}]')
    } else w2_response("category\tterm\n")
  }, .package = "httr")
  # ID conversion in the run session
  s <- w2_session(ToolId$STRING, "CDC28", 559292L)
  ct <- s$.__enclos_env__$private$stringConvert("CDC28")
  expect_equal(ct$target, "4932.YBR160W")
  # Enrichment request
  STRINGORAStrategy$new()$.__enclos_env__$private$sendRequest("4932.YBR160W", 559292L, NULL)
  expect_equal(vapply(sent, function(b) as.integer(b$species), 1L), c(4932L, 4932L))
})

test_that("the PPI network sends yeast S288C to STRING as 4932 (M35)", {
  got <- new.env()
  local_mocked_bindings(POST = function(url, body = NULL, ...) {
    got$species <- body$species
    w2_response('[{"queryItem":"CDC28","stringId":"4932.YBR160W","preferredName":"CDC28"}]')
  }, .package = "httr")
  local_mocked_bindings(
    string_network_get_data = function(ids, taxid, ...) { got$netTaxid <- taxid; "" },
    string_network_get_link = function(ids, taxid, ...) "")
  ppi_network("CDC28", 559292L)
  expect_equal(as.integer(got$species), 4932L)
  expect_equal(as.integer(got$netTaxid), 4932L)
})

test_that("GeneCodis uses the organism's own source list and no human fallback (M34)", {
  priv <- GeneCodisORAStrategy$new()$.__enclos_env__$private
  # E. coli K-12 has no short name: its alias gives the E. coli list (GO and KEGG).
  ecoli <- priv$mapDatasourcesToAnnotations(c("GO:BP", "REAC", "WP"), organismDatasourceKey(511145L))
  expect_equal(ecoli, "GO_BP")
  # An organism with no list gets GO and KEGG only, never the human sources.
  unknown <- priv$mapDatasourcesToAnnotations(c("GO:BP", "KEGG", "HP", "OMIM", "WP"), NA_character_)
  expect_equal(unknown, c("GO_BP", "KEGG"))
  expect_equal(priv$mapDatasourcesToAnnotations(c("GO:BP", "HP"), NULL), "GO_BP")
  # The run looks the organism up through organismDatasourceKey.
  seen <- new.env()
  local_mocked_bindings(organismDatasourceKey = function(taxid) { seen$taxid <- taxid; "ecoli" })
  s <- GeneCodisORAStrategy$new()
  local_mocked_bindings(POST = function(...) w2_response("x", 500L), .package = "httr")
  suppressWarnings(s$run("thrA", 511145L, NULL, list(datasources = c("GO:BP", "REAC"), threshold = 0.05)))
  expect_equal(seen$taxid, 511145L)
})

test_that("a GeneCodis job POST that fails warns, so the run ends as an error (M32)", {
  local_mocked_bindings(POST = function(...) w2_response("Service Unavailable", 503L), .package = "httr")
  priv <- GeneCodisORAStrategy$new()$.__enclos_env__$private
  expect_warning(out <- priv$sendRequest("TP53", 9606L, NULL, "GO_BP"), "^GeneCodis API error: HTTP 503")
  expect_null(out$job_id)
})

test_that("ortholog search treats numeric IDs tagged ENTREZGENE as Entrez numbers (M36)", {
  got <- new.env()
  local_mocked_bindings(gorth_ids = function(ids, source_organism, target_organism, numeric_ns = "", ...) {
    got$ns <- numeric_ns
    data.frame(input = ids, input_ensg = "E1", ortholog_name = "Trp53", ortholog_ensg = "M1", description = "d")
  })
  find_orthologs("7157", 9606L, 10090L, idFormat = "ENTREZGENE")
  expect_equal(got$ns, "ENTREZGENE_ACC")
  find_orthologs("TP53", 9606L, 10090L, idFormat = "ENTREZGENE")
  expect_equal(got$ns, "")
  find_orthologs("7157", 9606L, 10090L, idFormat = "ENTREZGENE_ACC")
  expect_equal(got$ns, "ENTREZGENE_ACC")
})

test_that("comparison gives old STRING Reactome IDs their R- prefix (M83)", {
  res <- data.frame(Source = c("REAC", "REAC", "GO:BP", "KEGG"),
                    Term_ID_noLinks = c("MMU-1640170", "R-MMU-1640170", "GO:0008150", "mmu04110"),
                    Term_ID = c("MMU-1640170", "R-MMU-1640170", "GO:0008150", "mmu04110"),
                    stringsAsFactors = FALSE)
  out <- canonical_kegg_ids(res)
  expect_equal(out$Term_ID_noLinks, c("R-MMU-1640170", "R-MMU-1640170", "GO:0008150", "map04110"))
  expect_equal(out$Term_ID, out$Term_ID_noLinks)
  # Reactome only: no KEGG rows needed.
  expect_equal(canonical_kegg_ids(res[1, ])$Term_ID_noLinks, "R-MMU-1640170")
})
