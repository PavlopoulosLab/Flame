# NCBI Gene IDs for organisms without g:Profiler's ENTREZGENE_ACC namespace (D. melanogaster):
# gconvert_entrez (R/func-gconvert.R) and the GSEA run that depends on it.

# g:Profiler as it answers for the fly: nothing under ENTREZGENE_ACC (neither as target nor as
# numeric_ns), the NCBI Gene number under ENTREZGENE.
fly_gconvert <- function(seen) function(query, organism, target, numeric_ns = "", ...) {
  seen$calls <- c(seen$calls, paste(target, numeric_ns))
  if (identical(target, "ENTREZGENE_ACC") || identical(numeric_ns, "ENTREZGENE_ACC")) return(NULL)
  ids <- c(Rel = "41087", dl = "35047", Dif = "35045", "41087" = "41087", "35047" = "35047")
  hit <- query[query %in% names(ids)]
  if (!length(hit)) return(NULL)
  sym <- c(Rel = "Rel", dl = "dl", Dif = "Dif", "41087" = "Rel", "35047" = "dl")
  data.frame(input = hit, target = unname(ids[hit]), name = unname(sym[hit]), stringsAsFactors = FALSE)
}

test_that("gconvert_entrez falls back to ENTREZGENE where ENTREZGENE_ACC maps nothing", {
  seen <- new.env(); seen$calls <- character(0)
  local_mocked_bindings(gconvert = fly_gconvert(seen), .package = "gprofiler2")
  r <- gconvert_entrez(c("Rel", "dl", "nope"), organism = "dmelanogaster")
  expect_equal(r$target, c("41087", "35047")); expect_equal(r$name, c("Rel", "dl"))
  expect_equal(seen$calls, c("ENTREZGENE_ACC ", "ENTREZGENE "))
  # Plain Entrez numbers: numeric_ns follows the same fallback.
  seen$calls <- character(0)
  r <- gconvert_entrez(c("41087", "35047"), organism = "dmelanogaster", numeric_ns = "ENTREZGENE_ACC")
  expect_equal(r$name, c("Rel", "dl")); expect_equal(seen$calls, c("ENTREZGENE_ACC ENTREZGENE_ACC", "ENTREZGENE ENTREZGENE"))
  expect_null(gconvert_entrez("nope", organism = "dmelanogaster"))
})

test_that("gconvert_entrez keeps ENTREZGENE_ACC where it maps, and drops non-numeric ENTREZGENE targets", {
  seen <- new.env(); seen$calls <- character(0)
  local_mocked_bindings(gconvert = function(query, organism, target, numeric_ns = "", ...) {
    seen$calls <- c(seen$calls, target)
    data.frame(input = query, target = if (target == "ENTREZGENE_ACC") "7157" else "TP53", name = "TP53", stringsAsFactors = FALSE)
  }, .package = "gprofiler2")
  expect_equal(gconvert_entrez("TP53", organism = "hsapiens")$target, "7157")
  expect_equal(seen$calls, "ENTREZGENE_ACC")
  # Where ENTREZGENE holds symbols (most organisms), the fallback finds no NCBI Gene number.
  local_mocked_bindings(gconvert = function(query, organism, target, ...)
    if (target == "ENTREZGENE_ACC") NULL else data.frame(input = query, target = "TP53", name = "TP53"), .package = "gprofiler2")
  expect_null(gconvert_entrez("TP53", organism = "hsapiens"))
})

test_that("GSEA on a fly ranked list maps its genes (it stopped with 'could not be mapped')", {
  skip_if_not_installed("clusterProfiler")
  local_mocked_bindings(flame_progress = function(...) invisible(NULL))
  # 40 genes: the three known ones lead the ranking, the rest are invented numeric IDs.
  ids <- c("Rel", "dl", "Dif", as.character(50001:50037))
  local_mocked_bindings(gconvert = function(query, organism, target, numeric_ns = "", ...) {
    if (identical(target, "ENTREZGENE_ACC")) return(NULL)
    data.frame(input = query, target = ifelse(query %in% c("Rel", "dl", "Dif"), c(Rel = "41087", dl = "35047", Dif = "35045")[query], query),
               name = query, stringsAsFactors = FALSE)
  }, .package = "gprofiler2")
  lst <- list(ids = as.list(ids), scores = as.list(seq(40, 1)), organismTaxId = 7227L, idFormat = "SYMBOL")
  sets <- list(list(id = "imd", name = "Imd pathway", genes = c("Rel", "dl", "Dif", "50001", "50002")))
  out <- execute_gsea_run(lst, list(datasources = "mine", metric = "BH", threshold = 1), customSets = sets)
  expect_equal(out$parameters$rankedGenes, 40)
  expect_true(all(c("41087", "35047", "35045") %in% out$conversionTable$target))
  expect_true(any(grepl("5 of 5 genes are in your ranking", out$messages)))
})

test_that("fly symbols map to NCBI Gene IDs through g:Profiler (online)", {
  skip_if(Sys.getenv("FLAME_ONLINE_TESTS") != "true", "set FLAME_ONLINE_TESTS=true to run")
  r <- gconvert_entrez(c("Rel", "dl", "Dif"), organism = "dmelanogaster")
  expect_setequal(r$target, c("41087", "35047", "35045"))
  r <- gconvert_entrez(c("41087", "35047"), organism = "dmelanogaster", numeric_ns = "ENTREZGENE_ACC")
  expect_setequal(r$name, c("Rel", "dl"))
  expect_equal(gconvert_entrez("TP53", organism = "hsapiens")$target, "7157")
})
