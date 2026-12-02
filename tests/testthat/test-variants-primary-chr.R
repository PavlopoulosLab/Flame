# VEP returns one result per mapping: an MHC rsID comes back on chr6 and on five
# alternative haplotypes (HSCHR6_MHC_*_CTG1). Keep the primary-chromosome mapping;
# a variant with only non-primary mappings keeps one row for the table.

vep_at <- function(id, chr, start) list(
  input = id, id = id, seq_region_name = chr, start = start, end = start, allele_string = "A/G",
  most_severe_consequence = "intron_variant", colocated_variants = list(),
  transcript_consequences = list(list(impact = "MODIFIER", gene_symbol = "HLA-DRB1", gene_id = "ENSG1", canonical = 1)))

test_that(".primary_chr accepts chromosomes and rejects haplotypes, patches and scaffolds", {
  expect_equal(.primary_chr(c("1", "22", "38", "X", "Y", "Z", "W", "MT", "HSCHR6_MHC_COX_CTG1", "HG1257_PATCH",
                              "CHR_HSCHR19KIR_FH05_B_HAP_CTG3_1", "KI270728.1", "", NA)),
               c(rep(TRUE, 8), rep(FALSE, 6)))
})

test_that("vep_annotate keeps the primary mapping and one row for alt-only variants", {
  local_mocked_bindings(.ensembl_post = function(path, body, tries = 3) list(
    vep_at("rs9271192", "6", 32610753), vep_at("rs9271192", "HSCHR6_MHC_COX_CTG1", 4029129),
    vep_at("rs9271192", "HSCHR6_MHC_DBB_CTG1", 3849122),
    vep_at("rs2", "HSCHR6_MHC_QBL_CTG1", 100), vep_at("rs2", "HSCHR6_MHC_SSTO_CTG1", 200),
    vep_at("rs3", "19", 44908684)))
  ann <- vep_annotate(data.frame(kind = "rsid", rsid = c("rs9271192", "rs2", "rs3"), input = c("rs9271192", "rs2", "rs3"),
                                 stringsAsFactors = FALSE), "homo_sapiens")
  expect_equal(ann$input, c("rs9271192", "rs2", "rs3"))
  expect_equal(ann$chr, c("6", "HSCHR6_MHC_QBL_CTG1", "19"))
  expect_equal(ann$pos, c(32610753L, 100L, 44908684L))
  ann$pvalue <- NA_real_
  r <- variant_report("variants", 9606L, "homo_sapiens", 3L, 0L, ann, data.frame())
  expect_equal(r$annotatedCount, 3L)
  expect_equal(r$genes$variants, 3L)   # rs9271192 counted once, not once per haplotype
})

test_that("sessions saved with alt-haplotype duplicates are cleaned when loaded", {
  x <- list(mode = "gwas", organismTaxId = 9606L, inputCount = 2L, variants = list(
    list(input = "rs1", id = "rs1", chr = "6", pos = 32610753, consequence = "intron_variant", impact = "MODIFIER", pvalue = 1e-9),
    list(input = "rs1", id = "rs1", chr = "HSCHR6_MHC_COX_CTG1", pos = 4029129, consequence = "intron_variant", impact = "MODIFIER", pvalue = 1e-9),
    list(input = "rs2", id = "rs2", chr = "1", pos = 100, consequence = "intron_variant", impact = "MODIFIER", pvalue = 1e-3)))
  r <- variant_result_from_json(x)
  expect_equal(r$variants$chr, c("6", "1"))
  expect_equal(r$annotatedCount, 2L)
})
