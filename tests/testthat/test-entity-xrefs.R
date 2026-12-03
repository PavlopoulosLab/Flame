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

test_that(".chemical_xrefs marks a chunk PubChem did not answer as failed, keeping the CID", {
  pubchem <- function(url) {
    if (grepl("synonyms", url)) stop("PubChem answered with HTTP 503.")
    list(PropertyTable = list(Properties = list(list(CID = 2244L, InChIKey = "BSYNRYMUTXBXSQ-UHFFFAOYSA-N"))))
  }
  x <- .chemical_xrefs(c("CIDs00002244", "notacid"), json_get = pubchem)
  expect_equal(attr(x, "failed"), "CIDs00002244")
  expect_equal(vapply(x[["CIDs00002244"]], `[[`, "", "db"), c("PubChem CID", "InChIKey"))
  expect_length(x[["notacid"]], 0)
  ok <- .chemical_xrefs("CIDs00002244", json_get = function(url) list())
  expect_length(attr(ok, "failed"), 0)
})

test_that("extract_entity_xrefs caches only successful look-ups and reports the failed ones", {
  rm(list = ls(.entity_xref_cache), envir = .entity_xref_cache)
  on.exit(rm(list = ls(.entity_xref_cache), envir = .entity_xref_cache))
  calls <- list()
  down <- TRUE
  lookup <- function(kind, ids, taxid) {
    calls[[length(calls) + 1]] <<- ids
    out <- stats::setNames(lapply(ids, function(i) list(list(db = "PubChem CID", id = i, url = ""))), ids)
    attr(out, "failed") <- if (down) "CIDs00000002" else character(0)
    out
  }
  a <- entity_xrefs_answer("chemicals", c("CIDs00000001", "CIDs00000002"), 9606L, lookup)
  expect_equal(as.character(a$failed), "CIDs00000002")
  expect_null(attr(a$xrefs, "failed"))
  expect_equal(names(a$xrefs), c("CIDs00000001", "CIDs00000002"))
  expect_equal(a$xrefs[["CIDs00000002"]][[1]]$db, "PubChem CID")   # still answered, but not kept
  expect_match(as.character(jsonlite::toJSON(a, auto_unbox = TRUE)), '"failed":\\["CIDs00000002"\\]')
  # the failed ID is asked again next time (the cached one is not), and is kept once it succeeds
  down <- FALSE
  b <- entity_xrefs_answer("chemicals", c("CIDs00000001", "CIDs00000002"), 9606L, lookup)
  expect_equal(calls[[2]], "CIDs00000002")
  expect_length(b$failed, 0)
  expect_match(as.character(jsonlite::toJSON(b, auto_unbox = TRUE)), '"failed":\\[\\]')
  entity_xrefs_answer("chemicals", c("CIDs00000001", "CIDs00000002"), 9606L, lookup)
  expect_length(calls, 2)
})
