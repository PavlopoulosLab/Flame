# H24: ppi_modules membership uses the module ids (rank by size), with NA for small clusters.
# H25: PROGENy matches gene symbols in the model's own case (mouse "Egfr"), not upper case.

clique_edges <- function(genes) { p <- utils::combn(genes, 2); data.frame(from = p[1, ], to = p[2, ], score = 0.9, stringsAsFactors = FALSE) }

test_that("module membership matches the module ids and small clusters are NA", {
  sizes <- c(3, 8, 5, 10)   # the 3-node cluster comes first, so Louvain numbers it 1
  comps <- lapply(seq_along(sizes), function(i) paste0("C", i, "_", seq_len(sizes[i])))
  e <- do.call(rbind, lapply(comps, clique_edges))
  local_mocked_bindings(ppi_network = function(...) list(edges = e))
  local_mocked_bindings(gost = function(...) NULL, .package = "gprofiler2")
  r <- ppi_modules(unlist(comps), 9606L, minSize = 4L)
  expect_equal(vapply(r$modules, `[[`, 0, "size"), c(10, 8, 5))
  for (m in r$modules) expect_true(all(unlist(r$membership[unlist(m$genes)]) == m$id))
  expect_true(all(vapply(r$membership[comps[[1]]], is.na, TRUE)))
  expect_setequal(names(r$membership), unlist(comps))
  # The API sends NA as null, which the client reads as "not in a module".
  js <- jsonlite::fromJSON(jsonlite::toJSON(r$membership, auto_unbox = TRUE, null = "null", na = "null"), simplifyVector = FALSE)
  expect_null(js[["C1_1"]]); expect_equal(js[["C4_1"]], 1L)
})

test_that("PROGENy for mouse scores all 14 pathways, whatever the case of the symbols", {
  genes <- rownames(progeny::getModel("Mouse", top = 100))
  set.seed(3)
  m <- matrix(stats::rnorm(length(genes) * 4), length(genes), 4, dimnames = list(genes, paste0("S", 1:4)))
  ref <- t(progeny::progeny(m, scale = TRUE, organism = "Mouse", top = 100))
  r <- pathway_activity(list(matrix = m), "progeny", taxid = 10090L)
  expect_equal(r$totalPathways, 14L)
  expect_setequal(unlist(r$pathways), rownames(ref))
  p1 <- unlist(r$pathways)[1]
  expect_equal(unlist(r$scores[[1]]), unname(round(ref[p1, ], 3)))
  # Mouse symbols typed in upper case are matched to the model too.
  up <- m; rownames(up) <- toupper(rownames(up))
  expect_equal(pathway_activity(list(matrix = up), "progeny", taxid = 10090L)$scores, r$scores)
})

test_that("PROGENy for human keeps the model's mixed-case symbols and accepts lower case", {
  genes <- rownames(progeny::getModel("Human", top = 100))
  set.seed(4)
  m <- matrix(stats::rnorm(length(genes) * 4), length(genes), 4, dimnames = list(genes, paste0("S", 1:4)))
  r <- pathway_activity(list(matrix = m), "progeny", taxid = 9606L)
  ref <- t(progeny::progeny(m, scale = TRUE, organism = "Human", top = 100))
  expect_equal(r$totalPathways, 14L)
  p1 <- unlist(r$pathways)[1]
  expect_equal(unlist(r$scores[[1]]), unname(round(ref[p1, ], 3)))
  lo <- m; rownames(lo) <- tolower(rownames(lo))
  expect_equal(pathway_activity(list(matrix = lo), "progeny", taxid = 9606L)$scores, r$scores)
})
