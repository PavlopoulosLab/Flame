# Low-severity review fixes: ranked-list and 2D-table inputs (L1, L16)

test_that("L1: an invalid line does not hide a later valid line with the same ID", {
  r <- parse_ranked_text("TP53\tNA\nTP53\t2.3\nEGFR\t1")
  expect_equal(r$ids, c("TP53", "EGFR"))
  expect_equal(r$scores, c(2.3, 1))
  expect_equal(r$duplicates, 0)
  expect_equal(r$invalid, 1)
  # A repeated valid ID is still a duplicate; the first valid one wins (case-insensitive).
  r2 <- parse_ranked_text("tp53\tx\nTP53\t2\ntp53\t5\nEGFR\t1")
  expect_equal(r2$ids, c("TP53", "EGFR"))
  expect_equal(r2$scores, c(2, 1))
  expect_equal(r2$duplicates, 1)
  expect_equal(r2$invalid, 1)
})

test_that("L16: the 2D-plot defaults keep numeric IDs out of X and Y", {
  txt <- "entrez\tUMAP_1\tUMAP_2\tcluster\n7157\t1.2\t3.4\tT cell\n1956\t2.2\t0.4\tB cell\n60\t-1\t2\tT cell"
  d <- prepare_table_input(txt, "x.tsv", "reduction")$defaults
  expect_equal(d$id, "entrez")
  expect_equal(d$x, "UMAP_1"); expect_equal(d$y, "UMAP_2")
  expect_equal(d$color, "cluster")
  pts <- reduction_points(txt, "x.tsv", d)
  expect_equal(pts$points$id, c("7157", "1956", "60"))
  # A gene column after a category column is the ID, not the category.
  d2 <- reduction_default_mapping(data.frame(cluster = c("a", "b"), gene = c("TP53", "EGFR"), PC1 = 1:2 + 0.5, PC2 = 3:4 + 0.5))
  expect_equal(c(d2$id, d2$x, d2$y, d2$color), c("gene", "PC1", "PC2", "cluster"))
  # Unchanged: symbol IDs first, then the coordinates.
  d3 <- reduction_default_mapping(data.frame(symbol = c("A", "B"), tSNE1 = c(1, 2), tSNE2 = c(3, 4), score = c(5, 6)))
  expect_equal(c(d3$id, d3$x, d3$y, d3$color), c("symbol", "tSNE1", "tSNE2", "score"))
  # All numeric: the first column is the ID and the next two are X and Y.
  d4 <- reduction_default_mapping(data.frame(id = c(1, 2), X1 = c(1, 2), X2 = c(3, 4)))
  expect_equal(c(d4$id, d4$x, d4$y), c("id", "X1", "X2"))
  # A numeric ID-like column with only one other number column is not taken as the ID.
  d5 <- reduction_default_mapping(data.frame(gene_count = c(1, 2), label = c("a", "b"), X1 = c(3, 4)))
  expect_equal(d5$id, "label")
})

test_that("L16: gene property columns are not taken as the ID", {
  d <- reduction_default_mapping(data.frame(hgnc_symbol = c("TP53", "EGFR"), UMAP_1 = c(.1, .2), UMAP_2 = c(.3, .4), gene_biotype = c("pc", "pc")))
  expect_equal(c(d$id, d$x, d$y, d$color), c("hgnc_symbol", "UMAP_1", "UMAP_2", "gene_biotype"))
  d2 <- reduction_default_mapping(data.frame(label = c("a", "b"), PC1 = c(.1, .2), PC2 = c(.3, .4), gene_length = c(100, 200)))
  expect_equal(c(d2$id, d2$x, d2$y), c("label", "PC1", "PC2"))
  d3 <- reduction_default_mapping(data.frame(cell = c("a", "b"), protein_abundance = c(1, 2), feature_score = c(3, 4), PC1 = c(5, 6), PC2 = c(7, 8)))
  expect_equal(d3$id, "cell")
  nm <- c("gene", "Gene", "GeneID", "gene_id", "Gene.symbol", "entrez", "EntrezGene", "entrez_id", "symbol", "hgnc_symbol",
          "ensembl_gene_id", "feature", "probe_set", "probeset_id", "ID_REF", "protein", "uniprot", "id", "name")
  for (n in nm) expect_equal(reduction_default_mapping(stats::setNames(data.frame(c("a", "b"), c("x", "y"), c(1, 2), c(3, 4)), c("cluster", n, "PC1", "PC2")))$id, n)
  for (n in c("gene_biotype", "gene_length", "gene_count", "protein_abundance", "feature_score", "GeneRatio"))
    expect_equal(reduction_default_mapping(stats::setNames(data.frame(c("a", "b"), c("x", "y"), c(1, 2), c(3, 4)), c("label", n, "PC1", "PC2")))$id, "label")
})
