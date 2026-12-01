# Medium-severity review fixes: table and ID parsing (M1, M20, M22, M60)

test_that("M1: a header one field short (R write.table) keeps the gene IDs", {
  deseq <- "baseMean\tlog2FoldChange\tpvalue\tpadj\nTP53\t100\t2.1\t1e-5\t1e-3\nEGFR\t50\t-2\t1e-4\t1e-2\nACTB\t10\t0.1\t0.5\t0.9"
  prep <- prepare_table_input(deseq, "", "volcano")
  expect_equal(prep$defaults$id, "ID")
  pts <- volcano_points(deseq, "", prep$defaults, 0.05, 1)
  expect_setequal(pts$points$id, c("TP53", "EGFR", "ACTB"))
  # A count matrix: the first sample stays a sample, and repeated gene IDs no longer break the read.
  df <- parse_delimited_table("s1\ts2\ts3\nG1\t91\t1\t2\nG2\t90\t1\t2\nG1\t91\t1\t2")
  expect_equal(names(df), c("ID", "s1", "s2", "s3"))
  expect_equal(df$ID, c("G1", "G2", "G1"))
  expect_equal(df$s1, c(91, 90, 91))
  # Whitespace and comma tables too; a full header is left as it was.
  expect_equal(names(parse_delimited_table("s1 s2\nG1 1 2\nG2 3 4")), c("ID", "s1", "s2"))
  expect_equal(names(parse_delimited_table("gene,s1,s2\nG1,1,2\nG2,3,4")), c("gene", "s1", "s2"))
})

test_that("M1: the expression matrix reads gene IDs from a write.table count matrix", {
  set.seed(2)
  vals <- matrix(round(runif(12 * 4, 1, 1000)), 12)
  txt <- paste0("s1\ts2\ts3\ts4\n", paste(sprintf("GENE%d\t%s", 1:12, apply(vals, 1, paste, collapse = "\t")), collapse = "\n"))
  m <- .parse_expression_matrix(txt, "", FALSE)
  expect_equal(m$samples, c("s1", "s2", "s3", "s4"))
  expect_equal(rownames(m$matrix), paste0("GENE", 1:12))
})

test_that("M20: quoted IDs (R write.csv, pandas) are accepted", {
  p <- parse_id_text("\"TP53\"\n\"BRCA1\"\n'EGFR'")
  expect_equal(p$ids, c("TP53", "BRCA1", "EGFR"))
  expect_equal(p$invalid, 0)
  r <- parse_ranked_text("\"TP53\",\"3.2\"\n\"MDM2\",-1.5\n\"gene\",\"score\"")
  expect_equal(r$ids, c("TP53", "MDM2"))
  expect_equal(r$scores, c(3.2, -1.5))
  expect_equal(r$invalid, 1)
})

test_that("M22: the volcano defaults to the adjusted p-value column when there is one", {
  df <- data.frame(gene = c("A", "B"), log2FC = c(1, -1), pvalue = c(0.01, 0.2), padj = c(0.04, 0.3))
  expect_equal(volcano_default_mapping(df)$pvalue, "padj")
  limma <- data.frame(ID = c("A", "B"), logFC = c(1, -1), P.Value = c(0.01, 0.2), adj.P.Val = c(0.04, 0.3), check.names = FALSE)
  expect_equal(volcano_default_mapping(limma)$pvalue, "adj.P.Val")
  edger <- data.frame(gene = c("A", "B"), logFC = c(1, -1), PValue = c(0.01, 0.2), FDR = c(0.04, 0.3))
  expect_equal(volcano_default_mapping(edger)$pvalue, "FDR")
  raw <- data.frame(gene = c("A", "B"), lfc = c(1, -1), pval = c(0.01, 0.2))
  expect_equal(volcano_default_mapping(raw)$pvalue, "pval")
})

test_that("M60: semicolon tables (European Excel) are read, with decimal commas", {
  txt <- "Gene;Ctrl 1;Ctrl 2;Dex 1;Dex 2\nFKBP5;1,0;0,9;11,7;12,6\nIL6;1,0;0,96;0,31;0,33"
  df <- parse_delimited_table(txt)
  expect_equal(names(df), c("Gene", "Ctrl 1", "Ctrl 2", "Dex 1", "Dex 2"))
  expect_equal(df[["Dex 1"]], c(11.7, 0.31))
  s <- bench_samples(txt)
  expect_equal(unlist(s$rowNames), c("FKBP5", "IL6"))
  expect_equal(unlist(s$guess), c("Ctrl", "Ctrl", "Dex", "Dex"))
  # A .csv file name does not force commas; decimal points still work.
  dot <- parse_delimited_table("gene;lfc;p\nA;1.5;0.01\nB;-2;0.2", "export.csv")
  expect_equal(dot$lfc, c(1.5, -2))
  # Comma tables whose header holds a stray semicolon stay comma tables.
  expect_equal(names(parse_delimited_table("gene,a;b,c\nX,1,2\nY,3,4")), c("gene", "a;b", "c"))
})

test_that("M22: ranked-list scores use the raw p when the plot uses padj", {
  txt <- "gene\tlog2FC\tpvalue\tpadj\nA\t2\t1e-6\t1e-4\nB\t-1.5\t0.003\t0.04\nC\t0.2\t0.4\tNA\nD\t0.1\t0.8\t0.95"
  pts <- volcano_points(txt, "", list(id = "gene", logfc = "log2FC", pvalue = "padj"), 0.05, 1)$points
  expect_equal(pts$id, c("A", "B", "D"))
  expect_equal(pts$negLog10p, -log10(c(1e-4, 0.04, 0.95)))
  expect_equal(pts$rankNegLog10p, -log10(c(1e-6, 0.003, 0.8)))
  # Plotted on the raw p, or no raw column: no separate rank score.
  expect_null(volcano_points(txt, "", list(id = "gene", logfc = "log2FC", pvalue = "pvalue"), 0.05, 1)$points$rankNegLog10p)
  noRaw <- "gene\tlog2FC\tpadj\nA\t2\t1e-4\nB\t-1.5\t0.04\nC\t0.2\t0.9"
  expect_null(volcano_points(noRaw, "", list(id = "gene", logfc = "log2FC", pvalue = "padj"), 0.05, 1)$points$rankNegLog10p)
})

test_that("M60: a text cell like 'chr1,2' does not switch a semicolon table to decimal commas", {
  df <- parse_delimited_table("gene;lfc;p;note\nA;1.5;0.01;chr1,2\nB;-2;0.2;x")
  expect_equal(df$lfc, c(1.5, -2)); expect_equal(df$p, c(0.01, 0.2))
  expect_equal(volcano_default_mapping(df)$pvalue, "p")
  euro <- parse_delimited_table("gene;lfc;p;note\nA;1,5;0,01;12,15\nB;-2;0,2;x")
  expect_equal(euro$lfc, c(1.5, -2)); expect_equal(euro$p, c(0.01, 0.2))
})
