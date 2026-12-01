# Low-severity review fixes: metabolites, KEGG links, Arena3D, NORMA, gene annotation, variants.

# Fake KEGG REST tables: two glycosaminoglycan pathways with " - " in their names, plus a big one for the universe.
.fl_kegg <- function(pathNames) {
  cpd <- sprintf("C%05d", 1:60)
  link <- data.frame(a = paste0("cpd:", c(cpd[1:5], cpd[c(1:4, 6)], cpd[7:60])),
                     b = paste0("path:map", c(rep("00532", 5), rep("00534", 5), rep("01100", 54))), stringsAsFactors = FALSE)
  function(path) {
    if (path == "link/pathway/compound") return(link)
    if (startsWith(path, "list/pathway")) return(pathNames)
    stop("unexpected KEGG request: ", path)
  }
}

test_that("L26: metabolite pathway names keep their own ' - ' parts and lose only the species", {
  full <- c("Glycosaminoglycan biosynthesis - chondroitin sulfate / dermatan sulfate",
            "Glycosaminoglycan biosynthesis - heparan sulfate / heparin", "Metabolic pathways")
  for (case in list(list(taxid = 9606L, org = "hsa", sfx = " - Homo sapiens (human)"),
                    list(taxid = 511145L, org = "eco", sfx = " - Escherichia coli K-12 MG1655"))) {
    pn <- data.frame(a = paste0(case$org, c("00532", "00534", "01100")), b = paste0(full, case$sfx), stringsAsFactors = FALSE)
    local_mocked_bindings(.kegg_table = .fl_kegg(pn))
    out <- metabolite_enrichment(sprintf("C%05d", 1:4), taxid = case$taxid)
    expect_setequal(out$results$Function, full[1:2])
  }
})

test_that("L28: 'cpd:' and lower-case KEGG IDs are mapped under the user's input, not reported as unmapped", {
  local_mocked_bindings(.kegg_table = function(path) stop("fetched ", path))
  m <- metabolite_ids(c("cpd:C00031", "c00186", "C00022"))
  expect_equal(unname(m$mapped), c("C00031", "C00186", "C00022"))
  expect_equal(names(m$mapped), c("cpd:C00031", "c00186", "C00022"))
  expect_length(m$unmapped, 0)

  pn <- data.frame(a = paste0("hsa", c("00532", "00534", "01100")), b = c("A - Homo sapiens (human)", "B - Homo sapiens (human)", "C - Homo sapiens (human)"),
                   stringsAsFactors = FALSE)
  local_mocked_bindings(.kegg_table = .fl_kegg(pn))
  out <- metabolite_enrichment(c("cpd:C00001", "c00002", "C00003", "C00004"), taxid = 9606L)
  expect_length(out$noHitAnalytes, 0)
  expect_true("cpd:C00001" %in% out$conversionTable$input)
  expect_true(all(grepl("cpd:C00001", out$results$`Positive Hits`) & grepl("c00002", out$results$`Positive Hits`)))
})

test_that("L29: the KEGG link label matches the colours used for ranked lists", {
  local_mocked_bindings(kegg_gene_ids = function(genes, taxid) c(TP53 = "hsa:7157", MDM2 = "hsa:4193"))
  term <- list(id = "KEGG:04110", source = "KEGG", name = "Cell cycle")
  l <- pathway_links(term, c("TP53", "MDM2"), 9606, scores = c(TP53 = 2, MDM2 = -1))
  labels <- vapply(l$links, `[[`, "", "label")
  expect_true("KEGG map with your 2 genes coloured by score" %in% labels)
  expect_false(any(grepl("highlighted in red", labels)))
  expect_true("KEGG colours: red = positive score, blue = negative score, grey = zero." %in% l$notes)
  l <- pathway_links(term, c("TP53", "MDM2"), 9606)
  expect_true("KEGG map with your 2 genes highlighted in red" %in% vapply(l$links, `[[`, "", "label"))
})

test_that("L27: variant Arena3D export works when no variant lies in a gene", {
  result <- list(
    variants = data.frame(id = c("rs1", "rs2"), allGenes = c("", ""), impact = factor(c("MODIFIER", "MODIFIER")),
                          consequence = "intergenic_variant", clinicalSignificance = NA_character_, stringsAsFactors = FALSE),
    phenotypes = data.frame(variant = "rs1", trait = "Height", stringsAsFactors = FALSE),
    summary = list(traits = list(list(trait = "Height"))))
  b <- arena3d_payload_for_variants(result)
  expect_length(b$edges, 1)
  expect_equal(b$edges[[1]]$target_layer, "Traits")
  expect_equal(b$edges[[1]]$target, "Height")
  result$phenotypes <- data.frame(variant = character(0), trait = character(0), stringsAsFactors = FALSE)
  expect_error(arena3d_payload_for_variants(result), "There are no edges to send to Arena3D.", fixed = TRUE)
})

test_that("L30: NORMA keeps one group per term when names match in their first 60 characters", {
  r <- fake_results()
  r$Function[3:4] <- "Apoptosis"
  for (view in c("network-tg", "network-gg")) {
    p <- norma_payload_for_view(r, view, top = 10, settings = list(minShared = 1))
    expect_length(p$groups, 4)
  }
  long <- "intrinsic apoptotic signaling pathway in response to DNA damage"
  r$Function[1:2] <- c(paste(long, "by p53 class mediator"), long)
  p <- norma_payload_for_view(r, "network-tg", top = 10)
  expect_length(p$groups, 4)
  members <- unname(unlist(lapply(p$groups, `[`, 1)))
  expect_setequal(members, unname(vapply(c("GO:1", "GO:2", "KEGG:3", "R-HSA-4"), function(id) paste0(r$Function[r$Term_ID == id], " (", id, ")"), "")))
})

test_that("L38: a retired symbol that fits the UniProt pattern is reported as an alias", {
  sent <- NULL
  hits <- '[{"query":"B3GNT1","symbol":"B4GAT1","entrezgene":"11041","ensembl":{"gene":"ENSG00000174684"}},
            {"query":"H2AFY2","symbol":"MACROH2A2","entrezgene":"55506"},
            {"query":"P04637","symbol":"TP53","entrezgene":"7157","uniprot":{"Swiss-Prot":"P04637","TrEMBL":["K7PPA8"]}},
            {"query":"q9y6k9","symbol":"IKBKG","entrezgene":"8517","uniprot":{"Swiss-Prot":"Q9Y6K9"}},
            {"query":"7157","symbol":"TP53","entrezgene":"7157"},
            {"query":"TP53","symbol":"TP53","entrezgene":"7157"}]'
  local_mocked_bindings(POST = function(url, ..., body) { sent <<- body; structure(list(), class = "fake_resp") },
                        status_code = function(x) 200L, content = function(x, ...) hits, .package = "httr")
  a <- annotate_genes(c("B3GNT1", "H2AFY2", "P04637", "q9y6k9", "7157", "TP53"))
  st <- stats::setNames(vapply(a$rows, `[[`, "", "status"), vapply(a$rows, `[[`, "", "input"))
  expect_equal(unname(st[c("B3GNT1", "H2AFY2")]), c("alias", "alias"))
  expect_equal(unname(st[c("P04637", "q9y6k9", "7157", "TP53")]), rep("ok", 4))
  expect_match(sent$fields, "uniprot")
})

# A fake VEP /region answer that echoes the VCF ID field, as VEP does.
.fl_vep <- function(coloc = list()) function(path, body, tries = 3) lapply(body$variants, function(s) {
  f <- strsplit(s, " ")[[1]]
  list(input = s, id = f[3], seq_region_name = f[1], start = as.integer(f[2]), end = as.integer(f[2]),
       allele_string = paste0(f[4], "/", f[5]), most_severe_consequence = "intergenic_variant",
       colocated_variants = coloc[[paste(f[1], f[2])]] %||% list())
})

test_that("L17: novel region and position variants are named by their rsID or position, not 'v1'", {
  local_mocked_bindings(.ensembl_post = .fl_vep(list(`1 2000` = list(list(id = "rs555")))))
  df <- parse_variant_input("chr7:140753400:C:G\n12 5000 . G A\n3 7000 rs999 T C\n1 2000 . A G")
  ann <- vep_annotate(df, "homo_sapiens")
  expect_equal(ann$id[match(df$input, ann$input)], c("7:140753400:C:G", "12:5000:G:A", "rs999", "rs555"))
  expect_false(any(grepl("^v[0-9]+$", ann$id)))
  g <- parse_variant_input("CHR\tBP\tP\n7\t1000\t1e-5\n2\t300\t1e-3")
  ann <- vep_annotate(g, "homo_sapiens")
  expect_setequal(ann$id, c("7:1000", "2:300"))
})
