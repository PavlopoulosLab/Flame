# H20: p = 0 (underflow in DESeq2/edgeR/limma/t.test) is the most significant row, not an invalid one.

test_that("volcano keeps rows with p-value 0 and plots them at the top", {
  txt <- "gene\tlog2FC\tpadj\nTP53\t5\t0\nEGFR\t-2\t0.001\nACTB\t0.1\t0.5\nBAD\t1\t-0.1\nBIG\t1\t1.5"
  pts <- volcano_points(txt, "x.tsv", list(id = "gene", logfc = "log2FC", pvalue = "padj"), 0.05, 1)
  expect_equal(pts$plotted, 3)
  expect_equal(pts$excluded$invalidPValues, 2)  # negative and > 1 are still invalid
  tp <- pts$points[pts$points$id == "TP53", ]
  expect_equal(nrow(tp), 1)
  expect_equal(tp$pvalue, 0)
  expect_true(is.finite(tp$negLog10p))
  expect_equal(tp$negLog10p, 300)
  expect_equal(tp$status, "up")
  expect_equal(pts$counts$up, 1); expect_equal(pts$counts$down, 1)
  expect_true(all(is.finite(pts$points$negLog10p)))
})

test_that("a table where every p-value is 0 is accepted", {
  pts <- volcano_points("gene,lfc,p\nA,3,0\nB,-3,0", "x.csv", list(id = "gene", logfc = "lfc", pvalue = "p"), 0.05, 1)
  expect_equal(pts$plotted, 2)
  expect_equal(pts$counts$significant, 2)
  expect_error(volcano_points("gene,lfc,p\nA,3,-1", "x.csv", list(id = "gene", logfc = "lfc", pvalue = "p")), "0 included")
})

test_that("rows exactly on a cut-off count unless they are left out", {
  txt <- "gene,lfc,p\nA,1,0.01\nB,-1,0.01\nC,2,0.05\nD,2,0.01\nE,0,0.01"; m <- list(id = "gene", logfc = "lfc", pvalue = "p")
  expect_equal(volcano_points(txt, "x.csv", m, 0.05, 1)$points$status, c("up", "down", "up", "up", "ns"))
  expect_equal(volcano_points(txt, "x.csv", m, 0.05, 1, inclusive = FALSE)$points$status, c("ns", "ns", "ns", "up", "ns"))
  expect_equal(volcano_points(txt, "x.csv", m, 0.05, 0)$points$status[5], "ns")
  de <- readLines(getExamplesPath("airway_dex_de.tsv")); a <- list(id = "gene", logfc = "log2FC", pvalue = "padj")
  expect_equal(unlist(volcano_points(de, "x.tsv", a)$counts), c(significant = 754, up = 347, down = 407))
  expect_equal(volcano_points(de, "x.tsv", a, inclusive = FALSE)$counts$up, 346)
})
