# Review 2026-12-03, networks: the 3,000-gene cap and left-out entries of the regulator services are reported,
# factors X2K lists twice under one name keep their strongest value and all their targets in NORMA, and a
# missing X2K P-value does not break the Arena3D or NORMA export.

.stored <- function(r) jsonlite::fromJSON(jsonlite::toJSON(r, auto_unbox = TRUE, digits = NA, na = "null", null = "null"), simplifyVector = FALSE)
.x2k_fixture_json <- function() paste(readLines(testthat::test_path("fixtures", "x2k_response.json"), warn = FALSE), collapse = "")
.resp <- function(url, body) structure(list(url = url, status_code = 200L, content = charToRaw(body),
                                            headers = structure(list(`content-type` = "application/json"), class = c("insensitive", "list"))), class = "response")

test_that("the gene cap and entries that are not symbols are counted and named", {
  genes <- c(sprintf("G%d", 1:4500), "not a gene!", "", NA, "g1")
  g <- .regulator_genes(genes, "X2K")
  expect_length(g$genes, 3000L); expect_equal(g$genes[1], "G1")
  expect_equal(g$total, 4501L)                                        # unique, non-empty entries
  expect_equal(g$dropped, c("NOT A GENE!", sprintf("G%d", 3001:4500)))
  expect_match(g$note, "X2K takes at most 3,000 genes: the first 3,000 of your 4,500 gene symbols were sent and 1,500 were left out. Split the list", fixed = TRUE)
  expect_match(g$note, "1 entry is not a gene symbol and was left out (NOT A GENE!).", fixed = TRUE)
  small <- .regulator_genes(c(sprintf("G%d", 1:10)), "KEA3")
  expect_equal(small$total, 10L); expect_length(small$dropped, 0L); expect_equal(small$note, "")
  many <- .regulator_genes(c(sprintf("G%d", 1:10), sprintf("bad gene %d", 1:7)), "KEA3")
  expect_match(many$note, "7 entries are not gene symbols and were left out (e.g. BAD GENE 1, ", fixed = TRUE)
  expect_error(.regulator_genes(c("A", "B", "bad one"), "X2K"), "At least 5 gene symbols")
})

test_that("x2k_kinases and upstream_regulators report queried, total and what was left out", {
  sent <- NULL
  testthat::local_mocked_bindings(POST = function(url, body, ...) { sent <<- body; .resp(url, .x2k_fixture_json()) }, .package = "httr")
  r <- x2k_kinases(c(sprintf("G%d", 1:3002), "not a gene!"))
  expect_length(strsplit(sent$`text-genes`, "\n")[[1]], 3000L)
  expect_equal(r$queried, 3000L); expect_equal(r$total, 3003L)
  expect_equal(unlist(r$dropped), c("NOT A GENE!", "G3001", "G3002"))
  expect_match(r$note, "the first 3,000 of your 3,002 gene symbols were sent and 2 were left out", fixed = TRUE)
  expect_match(r$note, "^X2K: transcription factors")                 # X2K's own note comes first
  ok <- x2k_kinases(sprintf("G%d", 1:20))
  expect_equal(ok$total, 20L); expect_length(ok$dropped, 0L); expect_false(grepl("left out", ok$note))

  chea <- '{"Integrated--meanRank":[{"Rank":"1","TF":"TP53","Score":"1.5","Library":"ARCHS4,1;GTEx,2","Overlapping_Genes":"G1,G2"}],"ARCHS4":[],"GTEx":[]}'
  testthat::local_mocked_bindings(POST = function(url, body, ...) { sent <<- jsonlite::fromJSON(body); .resp(url, chea) }, .package = "httr")
  u <- upstream_regulators(c(sprintf("G%d", 1:3005)), "tf")
  expect_length(sent$gene_set, 3000L)
  expect_equal(u$queried, 3000L); expect_equal(u$total, 3005L); expect_length(u$dropped, 5L)
  expect_match(u$note, "ChEA3 takes at most 3,000 genes", fixed = TRUE)
})

# Two factors X2K lists under one gene name (MYC_CHEA strong, MYC_ENCODE weak), and a kinase between them.
.dup_result <- function(order = c(1, 2)) {
  tfs <- list(list(rank = 1L, name = "MYC", source = "MYC_CHEA", pvalue = 0.01, targets = list("G1", "G2")),
              list(rank = 2L, name = "MYC", source = "MYC_ENCODE", pvalue = 0.5, targets = list("G3")))[order]
  list(method = "x2k", regulators = list(list(rank = 1L, name = "AKT1", score = 0.001, overlap = list("MYC"))), tfs = tfs,
       network = list(nodes = list(list(id = "MYC_CHEA", label = "MYC", type = "tf"), list(id = "MYC_ENCODE", label = "MYC", type = "tf"),
                                   list(id = "AKT1", label = "AKT1", type = "kinase"))[c(order, 3)],
                      edges = list(list(from = "MYC_CHEA", to = "AKT1"), list(from = "MYC_ENCODE", to = "AKT1"))))
}

test_that("NORMA keeps the strongest value of a factor listed twice, and all its targets in one group", {
  for (o in list(c(1, 2), c(2, 1))) {
    n <- norma_payload_for_x2k(.stored(.dup_result(o)))
    expect_equal(n$expression$MYC, 2, info = paste(o))                # -log10(0.01), not -log10(0.5)
    tg <- Filter(function(a) a$name == "Transcription factor targets", n$annotations)[[1]]$groups
    expect_equal(vapply(tg, `[[`, "", "name"), "Targets of MYC")
    expect_setequal(unlist(tg[[1]]$members), c("MYC", "G1", "G2", "G3"))
    myc <- Filter(function(x) x$id == "MYC", n$nodes)[[1]]
    expect_match(myc$Details, "MYC_CHEA) · P = 0.01 ·", fixed = TRUE)
    expect_match(myc$Details, "also listed as MYC_ENCODE", fixed = TRUE)
    a <- arena3d_payload_for_x2k(.stored(.dup_result(o)))
    am <- Filter(function(x) x$name == "MYC", a$nodes)
    expect_length(am, 1L)
    expect_match(am[[1]]$description, "MYC_CHEA) · P = 0.01", fixed = TRUE)
  }
})

test_that("a missing X2K P-value reads n/a in both exports and is left out of the node values", {
  r <- .dup_result()
  r$regulators[[1]]$score <- NA_real_
  r$tfs[[2]]$pvalue <- NA_real_
  r$tfs[[1]]$pvalue <- NA_real_
  s <- .stored(r)
  expect_null(s$regulators[[1]]$score)                                 # stored as JSON null
  n <- norma_payload_for_x2k(s)
  expect_null(n$expression$AKT1); expect_null(n$expression$MYC)
  akt <- Filter(function(x) x$id == "AKT1", n$nodes)[[1]]
  expect_match(akt$Details, "^Kinase · rank 1 · P = n/a")
  expect_null(akt$`P-value`); expect_equal(akt$Rank, 1L)
  expect_match(Filter(function(x) x$id == "MYC", n$nodes)[[1]]$Details, "P = n/a", fixed = TRUE)
  a <- arena3d_payload_for_x2k(s)
  akt3 <- Filter(function(x) x$name == "AKT1", a$nodes)[[1]]
  expect_match(akt3$description, "P = n/a", fixed = TRUE)
  expect_equal(akt3$size, 1.4)
})
