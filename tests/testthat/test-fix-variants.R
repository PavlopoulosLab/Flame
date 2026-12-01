# H19: variant analyses where no variant has a ClinVar significance (all non-human
# species, novel/intergenic positions) must not crash the clinical summary.

vep_rec <- function(id, start, coloc = list()) list(
  input = id, id = id, seq_region_name = "1", start = start, end = start, allele_string = "A/G",
  most_severe_consequence = "intron_variant", colocated_variants = coloc,
  transcript_consequences = list(list(impact = "MODIFIER", gene_symbol = "Gene1", gene_id = "ENSG1", canonical = 1)))

test_that(".vep_row gives a character NA when there is no clin_sig", {
  r <- .vep_row(vep_rec("rs1", 100))
  expect_identical(r$clinicalSignificance, NA_character_)
})

test_that("vep_annotate + variant_report work when no variant has a ClinVar significance", {
  local_mocked_bindings(.ensembl_post = function(path, body, tries = 3) list(vep_rec("rs1", 100), vep_rec("rs2", 200)))
  ann <- vep_annotate(data.frame(kind = "rsid", rsid = c("rs1", "rs2"), input = c("rs1", "rs2"), stringsAsFactors = FALSE),
                      "mus_musculus")
  expect_type(ann$clinicalSignificance, "character")
  ann$pvalue <- NA_real_
  r <- variant_report("variants", 10090L, "mus_musculus", 2L, 0L, ann, data.frame())
  expect_equal(r$summary$clinical, list())
  expect_equal(r$annotatedCount, 2L)
})

test_that("variant_report tolerates an all-NA logical clinicalSignificance column", {
  ann <- data.frame(id = c("rs1", "rs2"), chr = "1", consequence = "intron_variant",
                    impact = factor("MODIFIER", levels = IMPACT_ORDER), allGenes = "Gene1",
                    clinicalSignificance = NA, pvalue = NA_real_, stringsAsFactors = FALSE)
  expect_type(ann$clinicalSignificance, "logical")
  r <- variant_report("variants", 10090L, "mus_musculus", 2L, 0L, ann, data.frame())
  expect_equal(r$summary$clinical, list())
})

test_that("mixed ClinVar values are still counted", {
  ann <- data.frame(id = c("rs1", "rs2", "rs3"), chr = "1", consequence = "missense_variant",
                    impact = factor("MODERATE", levels = IMPACT_ORDER), allGenes = "Gene1",
                    clinicalSignificance = c("pathogenic, likely_pathogenic", NA, "pathogenic"),
                    pvalue = NA_real_, stringsAsFactors = FALSE)
  r <- variant_report("variants", 9606L, "homo_sapiens", 3L, 0L, ann, data.frame())
  expect_equal(r$summary$clinical[[1]], list(significance = "pathogenic", count = 2L))
  expect_length(r$summary$clinical, 2)
})
