# Medium-severity review fixes for variant analysis (M3, M7, M9, M19, M105).

test_that("M3: an empty GWAS cell keeps the later columns in place", {
  g <- parse_variant_input("SNP\tBETA\tP\tSE\nrs1\t\t0.5\t0.01\nrs2\t0.1\t0.2\t0.03")
  expect_equal(g$pvalue[g$input == "rs1"], 0.5)
  expect_equal(g$input, c("rs2", "rs1"))
  g <- parse_variant_input("SNP\tCHR\tBP\tBETA\tSE\tP\nrs1\t1\t100\t\t0.1\t1e-6")
  expect_equal(g$pvalue, 1e-6)
  # empty first cell (no SNP ID): chromosome and position are still read from their own columns
  g <- parse_variant_input("SNP\tCHR\tBP\tP\n\t2\t500\t1e-4")
  expect_equal(g$input, "2 500")
  # comma-separated with an empty cell
  g <- parse_variant_input("SNP,BETA,P\nrs1,,0.04")
  expect_equal(g$pvalue, 0.04)
  # a row with more cells than the header gives no p-value
  expect_error(parse_variant_input("SNP\tP\nrs1\t0.5\t0.01"), "No rows")
  # empty trailing cells do not count as extra cells (Excel padding, extra tabs)
  g <- parse_variant_input("SNP\tP\t\t\nrs1\t0.5\t\t\nrs2\t0.01\t\t")
  expect_equal(g$input, c("rs2", "rs1"))
  g <- parse_variant_input("SNP\tP\nrs1\t0.5\t\t\nrs2\t0.01")
  expect_equal(g$input, c("rs2", "rs1"))
  # pandas to_csv with an index column: the header starts with an empty cell
  g <- parse_variant_input("\tSNP\tP\n0\trs1\t0.5\n1\trs2\t0.01")
  expect_equal(g$pvalue, c(0.01, 0.5))
  # space-separated files still work
  g <- parse_variant_input("SNP  CHR BP P\nrs5   1  100 1e-3")
  expect_equal(g$pvalue, 1e-3)
})

test_that("M9: p-values written as 0 or underflowing are kept as the strongest", {
  g <- parse_variant_input("SNP\tP_BOLT_LMM\nrs1\t1e-5\nrs2\t1.2E-350\nrs3\t0\nrs4\t-1")
  expect_setequal(g$input[1:2], c("rs2", "rs3"))
  expect_equal(g$input[3], "rs1")
  expect_true(all(g$pvalue > 0))
  expect_false("rs4" %in% g$input)
})

test_that("M19: chrM becomes MT and human PLINK codes are mapped before VEP", {
  v <- parse_variant_input("chrM:3310:C:T\nchrM 3311 . C T\nchrm-3312-C-T")
  expect_equal(v$chr, c("MT", "MT", "MT"))
  g <- parse_variant_input("CHR\tBP\tP\n23\t1000\t1e-5\nchrM\t3310\t1e-4")
  expect_equal(g$chr, c("23", "MT"))
  expect_equal(.norm_chr(c("23", "24", "25", "26", "chr1", "x"), "homo_sapiens"), c("X", "Y", "X", "MT", "1", "X"))
  expect_equal(.norm_chr(c("23", "26", "m"), "canis_lupus_familiaris"), c("23", "26", "MT"))
  sent <- list()
  local_mocked_bindings(.ensembl_post = function(path, body, tries = 3) { sent[[length(sent) + 1]] <<- body$variants; list() })
  vep_annotate(g, "homo_sapiens")
  expect_equal(unlist(sent), c("X 1000 v1 N A . . .", "MT 3310 v2 N A . . ."))
  # human chromosome names VEP does not know are not sent (they would come back as intergenic)
  sent <- list()
  vep_annotate(parse_variant_input("CHR\tBP\tP\n40\t1000\t1e-5\n1\t5\t1e-3"), "homo_sapiens")
  expect_equal(unlist(sent), "1 5 v1 N A . . .")
  # other species keep chromosome 26
  sent <- list()
  vep_annotate(parse_variant_input("CHR\tBP\tP\n26\t1000\t1e-5"), "canis_lupus_familiaris")
  expect_equal(unlist(sent), "26 1000 v1 N A . . .")
})

test_that("M7: each gene in the gene table gets its own worst impact", {
  v <- list(input = "rs1", id = "rs1", seq_region_name = "1", start = 100, end = 100, allele_string = "A/G",
            most_severe_consequence = "missense_variant",
            transcript_consequences = list(
              list(impact = "MODERATE", gene_symbol = "GENEA", gene_id = "ENSG1", canonical = 1),
              list(impact = "MODIFIER", gene_symbol = "GENEB", gene_id = "ENSG2"),
              list(impact = "LOW", gene_symbol = "GENEA", gene_id = "ENSG1")))
  r <- .vep_row(v)
  expect_equal(r$geneImpacts, "GENEA:MODERATE,GENEB:MODIFIER")
  expect_equal(.vep_row(list(input = "x", id = "x", seq_region_name = "1", start = 1, end = 1))$geneImpacts, "")
  ann <- as.data.frame(lapply(r, function(x) if (is.null(x)) NA else x), stringsAsFactors = FALSE)
  ann$pvalue <- NA_real_
  rep <- variant_report("variants", 9606L, "homo_sapiens", 1L, 0L, ann, data.frame())
  expect_equal(rep$genes$worstImpact[match(c("GENEA", "GENEB"), rep$genes$gene)], c("MODERATE", "MODIFIER"))
  # rows without geneImpacts (older sessions) fall back to the variant's impact
  ann$geneImpacts <- NULL
  rep <- variant_report("variants", 9606L, "homo_sapiens", 1L, 0L, ann, data.frame())
  expect_equal(rep$genes$worstImpact, c("MODERATE", "MODERATE"))
  # geneImpacts survives a session round trip
  back <- variant_result_from_json(list(variants = list(c(r[c("id", "consequence", "impact", "allGenes", "geneImpacts")]))))
  expect_equal(back$genes$worstImpact[match("GENEB", back$genes$gene)], "MODIFIER")
})

test_that("M105: session import keeps full precision of frequencies and p-values", {
  x <- list(mode = "gwas", organismTaxId = 9606,
            variants = list(list(id = "rs1", chr = "19", pos = 1, consequence = "intron_variant", impact = "MODIFIER",
                                 allGenes = "APOE", gnomadAF = 3.2e-5, pvalue = 1.234567e-12),
                            list(id = "rs7412", chr = "19", pos = 2, consequence = "missense_variant", impact = "MODERATE",
                                 allGenes = "APOE", gnomadAF = 0.07385, pvalue = 0.0123456)),
            phenotypes = list(list(variant = "rs1", trait = "LDL", source = "GWAS", pvalue = 4.9e-5)))
  r <- variant_result_from_json(x)
  expect_equal(r$variants$gnomadAF, c(3.2e-5, 0.07385))
  expect_equal(r$variants$pvalue, c(1.234567e-12, 0.0123456))
  expect_equal(r$phenotypes$pvalue, 4.9e-5)
})
