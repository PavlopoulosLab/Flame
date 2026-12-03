test_that("gene_xrefs_from_hit lists the other IDs of a MyGene.info hit", {
  h <- list(query = "ENSMUSP00000104298", symbol = "Trp53", entrezgene = 22059L,
            ensembl = list(list(gene = "ENSMUSG00000059552"), list(gene = "ENSMSIG00000025886")),
            uniprot = list(`Swiss-Prot` = "P02340", TrEMBL = c("Q3UDF7")), MGI = "MGI:98834")
  x <- gene_xrefs_from_hit(h, "ENSMUSP00000104298")
  dbs <- vapply(x, `[[`, "", "db"); got <- vapply(x, `[[`, "", "id")
  expect_equal(dbs, c("Symbol", "NCBI Gene", "Ensembl gene", "UniProt", "MGI"))
  expect_equal(got, c("Trp53", "22059", "ENSMUSG00000059552", "P02340", "MGI:98834"))
  expect_match(x[[2]]$url, "ncbi.nlm.nih.gov/gene/22059")
  # human: HGNC gets its prefix; without Swiss-Prot, TrEMBL accessions are listed
  y <- gene_xrefs_from_hit(list(symbol = "X", HGNC = "11998", uniprot = list(TrEMBL = c("A1", "A2"))))
  expect_equal(vapply(y, `[[`, "", "db"), c("Symbol", "UniProt (TrEMBL)", "UniProt (TrEMBL)", "HGNC"))
  expect_equal(y[[4]]$id, "HGNC:11998")
  expect_length(gene_xrefs_from_hit(list(query = "x", notfound = TRUE)), 0)
  expect_length(gene_xrefs_from_hit(NULL), 0)
})

test_that("chemical_xrefs_from_synonyms picks ChEBI, ChEMBL, DrugBank, CAS and InChIKey", {
  syn <- list("aspirin", "ACETYLSALICYLIC ACID", "50-78-2", "CHEBI:15365", "CHEMBL25", "DB00945", "11126-35-5")
  x <- chemical_xrefs_from_synonyms(2244L, syn, "BSYNRYMUTXBXSQ-UHFFFAOYSA-N")
  expect_equal(vapply(x, `[[`, "", "db"), c("PubChem CID", "ChEBI", "ChEMBL", "DrugBank", "CAS", "InChIKey"))
  expect_equal(vapply(x, `[[`, "", "id"), c("2244", "CHEBI:15365", "CHEMBL25", "DB00945", "50-78-2", "BSYNRYMUTXBXSQ-UHFFFAOYSA-N"))
  expect_equal(vapply(chemical_xrefs_from_synonyms(5L, NULL), `[[`, "", "db"), "PubChem CID")
})

test_that("extract_entity_xrefs gives nothing for kinds with their usual IDs and checks its input", {
  expect_length(extract_entity_xrefs("process", c("GO:0006915")), 0)
  expect_length(extract_entity_xrefs("genes", character(0)), 0)
  expect_error(extract_entity_xrefs("genes", sprintf("ENSP%011d", 1:5001)), "5,000")
})
