# Regression tests for STRING and clusterProfiler review items M27, M37, M38, M83 and X2
# (ranked lists of Entrez Gene numbers). No network: HTTP and g:Profiler are stubbed.

fake_response <- function(text) {
  structure(list(url = "https://x", status_code = 200L, content = charToRaw(text),
                 headers = list(`Content-Type` = "text/plain")), class = "response")
}

string_tsv <- function(category = c("Process", "RCTM", "RCTM", "RCTM"),
                       term = c("GO:0000001", "MMU-1640170", "HSA-69278", "R-HSA-1"),
                       fdr = c(0.001, 0.01, 0.02, 0.03)) {
  df <- data.frame(category = category, term = term, number_of_genes = 2L, number_of_genes_in_background = 100L,
                   ncbiTaxonId = 9606L, inputGenes = "9606.ENSP1,9606.ENSP2", preferredNames = "A,B",
                   p_value = fdr / 10, fdr = fdr, description = paste("term", seq_along(term)))
  paste(utils::capture.output(utils::write.table(df, sep = "\t", quote = FALSE, row.names = FALSE)), collapse = "\n")
}

parse_string <- function(text, inputList, metric = "fdr") {
  s <- STRINGORAStrategy$new()
  s$.__enclos_env__$private$parseResponse(fake_response(text), metric, inputList)
}

test_that("STRING query size is the number of submitted genes, not those in significant terms (M27)", {
  ids <- paste0("9606.ENSP", 1:10)
  out <- parse_string(string_tsv(), c(ids, ids[1]))
  expect_equal(unique(out$`Query size`), 10)
})

test_that("STRING Reactome IDs get the R- prefix for every species (M83)", {
  out <- parse_string(string_tsv(), paste0("9606.ENSP", 1:3))
  expect_equal(out$Term_ID, c("GO:0000001", "R-MMU-1640170", "R-HSA-69278", "R-HSA-1"))
})

test_that("STRING warns that only FDR < 0.05 terms come back (M37)", {
  local_mocked_bindings(POST = function(...) fake_response(string_tsv()), .package = "httr")
  s <- STRINGORAStrategy$new()
  ids <- paste0("9606.ENSP", 1:3)
  run <- function(metric, threshold) s$run(ids, 9606, NULL, list(metric = metric, threshold = threshold, datasources = c("GO:BP", "REAC")))
  expect_warning(run("p_value", 0.05), "FDR below 0.05")
  expect_warning(run("fdr", 0.1), "FDR below 0.05")
  expect_no_warning(out <- run("fdr", 0.05))
  expect_equal(nrow(out$result), 4)
})

cp_ora_frame <- function() {
  data.frame(ID = c("GO:0000001", "hsa04110"), Description = c("go term", "Cell cycle - Homo sapiens (human)"),
             p.adjust = c(1e-4, 1e-3), GeneRatio = c("3/12", "2/9"), BgRatio = c("100/18000", "50/8000"),
             geneID = c("1/2/3", "1/2"), stringsAsFactors = FALSE)
}

test_that("clusterProfiler ORA keeps each term's own query and universe size (M38)", {
  go <- .cp_std(cp_ora_frame()[1, ], "GO:BP", 0.05)
  kegg <- .cp_std(cp_ora_frame()[2, ], "KEGG", 0.05)
  df <- rbind(go, kegg)
  expect_equal(df$n, c(12, 9)); expect_equal(df$N, c(18000, 8000))
  res <- .cp_flame_frame(df, c("1" = "TP53", "2" = "MDM2", "3" = "CDK1"), 13)
  expect_equal(res$`Query size`, c(12, 9))
  expect_equal(res$`Background Size`, c(18000, 8000))
  # Fold enrichment uses the per-term sizes, not the union universe or every input gene.
  s <- ORAEnrichmentSession$new(id = "t", runId = "t", uniqueId = 1L, displayNumber = 1L,
    toolName = ToolId$CLUSTERPROFILER, organism = 9606,
    input = UnrankedAnalyteList$new(name = "t", analyteType = AnalyteType$GENE, ids = "1", organismTaxId = 9606))
  s$.__enclos_env__$private$.backgroundSize <- 20404
  fe <- s$.__enclos_env__$private$transformResultTable(res)
  expect_equal(fe$`Fold Enrichment`, c((3 / 12) / (100 / 18000), (2 / 9) / (50 / 8000)))
  expect_equal(fe$`Gene Ratio`, c(3 / 12, 2 / 9))
  expect_false("Background Size" %in% names(fe))
})

test_that("clusterProfiler ORA strategy passes the per-term sizes through (M38)", {
  local_mocked_bindings(cp_enrich = function(...) list(df = .cp_std(cp_ora_frame(), "GO:BP", 0.05),
    sets = list(), symbols = c("1" = "TP53"), universeSize = 20404, notes = character(0)))
  out <- ClusterProfilerORAStrategy$new()$run(as.character(1:13), 9606, NULL, list(metric = "BH", threshold = 0.05, datasources = "GO:BP"))
  expect_equal(out$result$`Query size`, c(12, 9))
  expect_equal(out$result$`Background Size`, c(18000, 8000))
  expect_equal(out$backgroundSize, 20404)
})

test_that("GSEA frames are unchanged: one query size and no background column (M38)", {
  df <- data.frame(ID = "GO:1", Description = "x", p.adjust = 0.01, setSize = 20, core_enrichment = "1/2",
                   NES = 2, enrichmentScore = 0.5, stringsAsFactors = FALSE)
  res <- .cp_flame_frame(.cp_std(df, "GO:BP", 0.05), c("1" = "A"), 300)
  expect_equal(res$`Query size`, 300)
  expect_false("Background Size" %in% names(res))
})

# g:Profiler stub that, like the real service, resolves bare numbers only with numeric_ns.
gconvert_stub <- function(seen) {
  function(query, organism, target, numeric_ns = "", ...) {
    seen$ns <- c(seen$ns, numeric_ns)
    q <- as.character(query)
    ok <- !grepl("^[0-9]+$", q) | identical(numeric_ns, "ENTREZGENE_ACC")
    if (!any(ok)) return(NULL)
    data.frame(input = q[ok], target = ifelse(grepl("^[0-9]+$", q[ok]), q[ok], as.character(5000 + seq_along(q[ok]))), name = paste0("G", q[ok]),
               stringsAsFactors = FALSE)
  }
}

test_that("GSEA maps a ranked list of bare Entrez Gene numbers (X2)", {
  seen <- new.env()
  local_mocked_bindings(gconvert = gconvert_stub(seen), .package = "gprofiler2")
  local_mocked_bindings(cp_enrich = function(...) list(df = NULL, sets = list(), symbols = character(0), universeSize = 0, notes = character(0)))
  ids <- as.character(1001:1020)
  lst <- list(name = "r", ids = ids, scores = seq(2, -2, length.out = 20), organismTaxId = 9606L,
              analyteType = "GENE", idFormat = "ENTREZGENE_ACC")
  out <- execute_gsea_run(lst, list(metric = "BH", threshold = 0.05, datasources = "GO:BP"))
  expect_equal(seen$ns, "ENTREZGENE_ACC")
  expect_equal(nrow(out$conversionTable), 20)
  # Symbols keep the default namespace.
  seen$ns <- NULL
  lst$ids <- paste0("GENE", 1:20); lst$idFormat <- "USERINPUT"
  execute_gsea_run(lst, list(metric = "BH", threshold = 0.05, datasources = "GO:BP"))
  expect_equal(seen$ns, "")
})

test_that("KEGG coloured maps map Entrez Gene numbers (X2)", {
  seen <- new.env()
  local_mocked_bindings(gconvert = gconvert_stub(seen), .package = "gprofiler2")
  local_mocked_bindings(GET = function(url, ...) fake_response("ncbi-geneid:4193\thsa:4193\nncbi-geneid:983\thsa:983\n"), .package = "httr")
  rm(list = ls(.kegg_cache), envir = .kegg_cache)
  withr::defer(rm(list = ls(.kegg_cache), envir = .kegg_cache))
  out <- kegg_gene_ids(c("4193", "983"), 9606)
  expect_equal(seen$ns, "ENTREZGENE_ACC")
  expect_equal(out, c("4193" = "hsa:4193", "983" = "hsa:983"))
})
