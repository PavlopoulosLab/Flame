# Summaries of entities tagged in a PDF (POST /textmining/describe): which source is asked
# with what, and what is made of the answer. The web services are mocked.

clear_summary_cache <- function() rm(list = ls(.entity_summary_cache), envir = .entity_summary_cache)

test_that("genes: MyGene.info by Ensembl protein ID, also with a STRING taxid prefix", {
  clear_summary_cache()
  asked <- list()
  local_mocked_bindings(.json_get = function(url, query = NULL) {
    asked[[length(asked) + 1]] <<- query$q
    list(hits = list(list(symbol = "Trp53", name = "transformation related protein 53", summary = "Encodes p53.", entrezgene = "22059")))
  })
  s <- extract_entity_summary("genes", "10090.ENSMUSP00000104298")
  expect_equal(asked[[1]], "ensembl.protein:ENSMUSP00000104298")
  expect_equal(s$title, "Trp53 — transformation related protein 53")
  expect_equal(s$summary, "Encodes p53.")
  expect_equal(s$source, ENTITY_SUMMARY_SOURCES[["genes"]])   # not the sourceUrl ($ would match it partially)
  expect_equal(s$sourceUrl, "https://www.ncbi.nlm.nih.gov/gene/22059")
  extract_entity_summary("genes", "ENSP00000269305")
  expect_equal(asked[[2]], "ensembl.protein:ENSP00000269305")
})

test_that("genes: a microRNA needs no lookup, and a gene without hits keeps its ID", {
  clear_summary_cache()
  local_mocked_bindings(.json_get = function(url, query = NULL) list(hits = list()))
  expect_match(extract_entity_summary("genes", "hsa-miR-21-5p")$summary, "microRNA")
  s <- extract_entity_summary("genes", "YAL001C")
  expect_equal(c(s$title, s$summary), c("YAL001C", ""))
})

test_that("chemicals: PubChem, with ChEBI's description before hazard notes", {
  clear_summary_cache()
  local_mocked_bindings(.json_get = function(url, query = NULL) {
    expect_equal(url, "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/2244/description/JSON")
    list(InformationList = list(Information = list(
      list(CID = 2244, Title = "Aspirin"),
      list(CID = 2244, Description = "Aspirin can cause developmental toxicity.", DescriptionSourceName = "California Office of Environmental Health Hazard Assessment (OEHHA)"),
      list(CID = 2244, Description = "Acetylsalicylic acid is a member of the class of benzoic acids.", DescriptionSourceName = "ChEBI"))))
  })
  s <- extract_entity_summary("chemicals", "CIDs00002244")
  expect_equal(s$title, "Aspirin")
  expect_match(s$summary, "^Acetylsalicylic acid")
  expect_equal(s$source, "PubChem (ChEBI)")
  expect_equal(s$sourceUrl, "https://pubchem.ncbi.nlm.nih.gov/compound/2244")
})

test_that("organisms: ENA taxonomy rank and lineage", {
  clear_summary_cache()
  local_mocked_bindings(.json_get = function(url, query = NULL) {
    expect_equal(url, "https://www.ebi.ac.uk/ena/taxonomy/rest/tax-id/562")
    list(scientificName = "Escherichia coli", commonName = "E. coli", rank = "species", lineage = "Bacteria; Pseudomonadota; Escherichia; ")
  })
  s <- extract_entity_summary("organisms", "562")
  expect_equal(s$title, "Escherichia coli (E. coli)")
  expect_equal(s$summary, "Species · lineage: Bacteria; Pseudomonadota; Escherichia")
  expect_equal(s$source, "ENA taxonomy")
})

test_that("ontology terms: the term's own ontology in OLS, else the defining one among all", {
  clear_summary_cache()
  urls <- character(0)
  local_mocked_bindings(.json_get = function(url, query = NULL) {
    urls <<- c(urls, url)
    if (grepl("/ontologies/go/terms$", url))
      return(list(`_embedded` = list(terms = list(list(label = "apoptotic process", description = list("A programmed cell death process."), ontology_prefix = "GO")))))
    if (grepl("/ontologies/mp/terms$", url)) stop("ols4 is not available right now")
    list(`_embedded` = list(terms = list(
      list(label = "enlarged liver", description = list(), ontology_prefix = "CHIRO", is_defining_ontology = FALSE),
      list(label = "enlarged liver", description = list("larger than average size of the liver"), ontology_prefix = "MP", is_defining_ontology = TRUE))))
  })
  s <- extract_entity_summary("process", "GO:0006915")
  expect_equal(c(s$title, s$summary, s$source), c("apoptotic process", "A programmed cell death process.", "EBI OLS (GO)"))
  expect_equal(urls, "https://www.ebi.ac.uk/ols4/api/ontologies/go/terms")
  s <- extract_entity_summary("phenotypes", "MP:0000599")
  expect_equal(c(s$summary, s$source), c("larger than average size of the liver", "EBI OLS (MP)"))
  expect_equal(urls[3], "https://www.ebi.ac.uk/ols4/api/terms")
})

test_that("unknown kinds and odd IDs are refused; answers are cached", {
  clear_summary_cache()
  n <- 0
  local_mocked_bindings(.json_get = function(url, query = NULL) { n <<- n + 1; list(hits = list(list(symbol = "TP53", name = "tumor protein p53"))) })
  expect_error(extract_entity_summary("planets", "GO:1"), "Unknown entity type")
  expect_error(extract_entity_summary("genes", "a b"), "Invalid entity ID")
  expect_error(extract_entity_summary("genes", "x;rm"), "Invalid entity ID")
  expect_error(extract_entity_summary("chemicals", "aspirin"), "PubChem")
  expect_error(extract_entity_summary("organisms", "E. coli"), "Invalid entity ID")
  expect_error(extract_entity_summary("organisms", "Ecoli"), "Taxonomy")
  extract_entity_summary("genes", "ENSP00000269305")
  s <- extract_entity_summary("genes", "ENSP00000269305")
  expect_equal(n, 1)
  expect_equal(s$title, "TP53 — tumor protein p53")
  expect_equal(s$summary, "")
})
