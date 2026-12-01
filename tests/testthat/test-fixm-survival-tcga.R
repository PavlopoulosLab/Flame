# Medium review items M56 and M64 (R/core-tcga.R). cBioPortal is stubbed: no network.

.fake_study <- list(list(id = "xx_tcga_pan_can_atlas_2018", code = "XX", name = "Test", samples = 100L, normals = 0L))
.clear_tcga_cache <- function() rm(list = ls(.tcga_cache), envir = .tcga_cache)

test_that("M56: co-expression q-values are BH-adjusted over every gene tested", {
  .clear_tcga_cache(); withr::defer(.clear_tcga_cache())
  # 1000 genes tested: 30 strong, one borderline gene (rho 0.45, p 0.004), 269 weak but above |rho| 0.1,
  # 600 below |rho| 0.1 and 100 not testable (NA). BH over the 300 returned at threshold 0.1 keeps the
  # borderline gene (q = 0.004 * 300 / 31 = 0.039); over all 900 tested it must not (q = 0.116).
  all <- data.frame(geneticEntityId = as.character(1001:2000),
                    spearmansCorrelation = c(rep(0.8, 30), 0.45, rep(0.15, 269), rep(0.05, 600), rep(NA, 100)),
                    pValue = c(rep(1e-10, 30), 0.004, rep(0.2, 269), rep(0.6, 600), rep(NA, 100)), stringsAsFactors = FALSE)
  seen <- NULL
  local_mocked_bindings(tcga_studies = function() .fake_study, .gene_names = function(entrez) rep("", length(entrez)), .package = "flame")
  local_mocked_bindings(.cbio = function(path, body = NULL, query = NULL, ...) {
    if (startsWith(path, "/genes/fetch")) return(data.frame(entrezGeneId = as.integer(unlist(body)), hugoGeneSymbol = paste0("G", unlist(body))))
    if (startsWith(path, "/genes/")) return(list(entrezGeneId = 2099L, hugoGeneSymbol = "ESR1"))
    if (startsWith(path, "/sample-lists/")) return(list(sampleIds = paste0("S", 1:50)))
    seen <<- query$threshold
    keep <- !is.na(all$spearmansCorrelation) & abs(all$spearmansCorrelation) >= query$threshold   # what cBioPortal does
    all[keep, , drop = FALSE]
  }, .package = "flame")
  r <- tcga_coexpressed("xx_tcga_pan_can_atlas_2018", "ESR1", minCorrelation = 0.4)
  expect_equal(seen, 0)
  genes <- vapply(r$genes, `[[`, "", "gene")
  expect_length(genes, 30)
  expect_false("G1031" %in% genes)
  expect_false(anyNA(genes))
  q <- vapply(r$genes, `[[`, 0, "q")
  expect_equal(q[1], signif(1e-10 * 900 / 30, 3))
})

test_that("M64: a failed sample-list call is not cached as 'no RNA-seq data'", {
  .clear_tcga_cache(); withr::defer(.clear_tcga_cache())
  down <- TRUE
  local_mocked_bindings(tcga_studies = function() .fake_study,
                        .tcga_group_samples = function(st, g, rna) list(samples = head(rna, 2), label = "g"), .package = "flame")
  local_mocked_bindings(.cbio = function(path, ...) {
    if (startsWith(path, "/sample-lists/")) {
      if (down) stop("cBioPortal is not available right now (HTTP 504). This is a problem at cBioPortal, not with your input; please try again later.")
      return(list(sampleIds = paste0("S", 1:50)))
    }
    stop("unexpected ", path)
  }, .package = "flame")
  grp <- list(type = "clinical", attribute = "A", values = list("x"))
  expect_error(tcga_de_genes("xx_tcga_pan_can_atlas_2018", grp, grp), "not available right now")
  expect_null(.tcga_cache[["rna xx_tcga_pan_can_atlas_2018"]])
  down <- FALSE   # cBioPortal is back: the query gets past the RNA-seq check
  expect_error(tcga_de_genes("xx_tcga_pan_can_atlas_2018", grp, grp), "at least 3 tumours")
  expect_length(.tcga_cache[["rna xx_tcga_pan_can_atlas_2018"]], 50)
})

test_that("M64: a missing sample list (HTTP 404) still means no RNA-seq data", {
  .clear_tcga_cache(); withr::defer(.clear_tcga_cache())
  local_mocked_bindings(tcga_studies = function() .fake_study, .package = "flame")
  local_mocked_bindings(.cbio = function(path, ...) stop("cBioPortal rejected the request (HTTP 404)."), .package = "flame")
  grp <- list(type = "clinical", attribute = "A", values = list("x"))
  expect_error(tcga_de_genes("xx_tcga_pan_can_atlas_2018", grp, grp), "No RNA-seq data")
})
