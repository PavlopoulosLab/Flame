# Input card "From a pathway or GO term" (R/core-pathways.R): Reactome, NDEx, Gene Ontology (QuickGO) and GO-CAM.
# Fixtures are real answers recorded once (fixtures/idb_reactome_*, idb_ndex_*, idb_quickgo_*, idb_gocam_*):
#   Reactome R-HSA-111458 "Formation of apoptosome" (11 proteins, 2 small molecules), search "apoptosis" (6 rows);
#   NDEx 303ab3cf-1e5f-11e8-b939-0ac135e8bacf "Mitochondrial Control of Apoptosis" (SIGNOR, 26 nodes, 39 edges), search "apoptosis";
#   QuickGO GO:0043293 "apoptosome", human protein annotations, search "apoptosome";
#   GO-CAM models of GO:0006915 and model gomodel:685de18700001168 (human genes plus HPV16 E6);
#   NDEx 6f2c5059-5c65-11ec-b3be-0ac135e8bacf, WikiPathways WP534 "Glycolysis and gluconeogenesis" (node attribute "Type");
#   GO-CAM models of GO:0006096 (with Reactome and SGD imports) and gomodel:YeastPathways_GLYCOLYSIS (with the complex CPX-554).
# httr is mocked: no test touches the network.

.pw_fx <- function(name) paste(readLines(testthat::test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
.pw_resp <- function(body = "", code = 200L, type = "application/json")
  structure(list(url = "https://example.org", status_code = code, content = charToRaw(enc2utf8(body)),
                 headers = structure(list(`content-type` = type), class = c("insensitive", "list"))),
            class = "response")
.pw_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))

# A fake web: `routes` maps a regular expression on the URL to a body (string) or a function(url, query, body) returning a response.
# Every call is recorded in `log` (method, url, query, body) for assertions.
.pw_web <- function(routes, env = parent.frame()) {
  log <- new.env(); log$calls <- list()
  answer <- function(method, url, query, body) {
    log$calls[[length(log$calls) + 1]] <- list(method = method, url = url, query = query, body = body)
    for (p in names(routes)) if (grepl(p, url)) {
      r <- routes[[p]]
      return(if (is.function(r)) r(url, query, body) else if (inherits(r, "response")) r else .pw_resp(r))
    }
    .pw_resp("not found", 404L, "text/plain")
  }
  testthat::local_mocked_bindings(
    GET = function(url, query = NULL, ...) answer("GET", url, query, NULL),
    POST = function(url, query = NULL, body = NULL, ...) answer("POST", url, query, body),
    .package = "httr", .env = env)
  log
}
.pw_genes_of <- function(r) vapply(r$genes, `[[`, "", "gene")

# ---- pathway_search ------------------------------------------------------------

test_that("Reactome search flattens clustered results, strips highlighting and sends the species name", {
  web <- .pw_web(list("search/query" = .pw_fx("idb_reactome_search.json")))
  r <- pathway_search("reactome", "apoptosis")
  expect_equal(r$database, "reactome")
  expect_length(r$hits, 6)
  h <- r$hits[[1]]
  expect_equal(h$id, "R-HSA-109581"); expect_equal(h$name, "Apoptosis"); expect_equal(h$species, "Homo sapiens")
  expect_true("size" %in% names(h)); expect_null(h$size)
  expect_false(any(grepl("<|highlighting", vapply(r$hits, function(x) paste(x$name, x$detail), ""))))
  expect_true(all(nchar(vapply(r$hits, `[[`, "", "detail")) <= 160))
  q <- web$calls[[1]]$query
  expect_equal(web$calls[[1]]$url, "https://reactome.org/ContentService/search/query")
  expect_equal(q$query, "apoptosis"); expect_equal(q$species, "Homo sapiens"); expect_equal(q$types, "Pathway")
  expect_equal(q$cluster, "true"); expect_equal(q$rows, 50L)

  pathway_search("reactome", "apoptosis", 10090L)
  expect_equal(web$calls[[2]]$query$species, "Mus musculus")
  pathway_search("reactome", "apoptosis", 559292L)
  expect_equal(web$calls[[3]]$query$species, "Saccharomyces cerevisiae")
})

test_that("Reactome search: stable ids are looked up directly, no match is an empty list, other organisms are refused", {
  web <- .pw_web(list("data/query/R-HSA-111458$" = .pw_fx("idb_reactome_pathway.json"),
                      "search/query" = .pw_resp("", 404L)))
  r <- pathway_search("reactome", " r-hsa-111458 ")
  expect_length(r$hits, 1)
  expect_equal(r$hits[[1]]$id, "R-HSA-111458"); expect_equal(r$hits[[1]]$name, "Formation of apoptosome")
  expect_match(r$hits[[1]]$detail, "^The apoptosome is a cytoplasmic protein complex")
  expect_equal(web$calls[[1]]$url, "https://reactome.org/ContentService/data/query/R-HSA-111458")
  expect_equal(pathway_search("reactome", "zzqqxx")$hits, list())
  expect_equal(pathway_search("reactome", "R-HSA-99999999")$hits, list())     # unknown id: 404 -> no hits
  expect_error(pathway_search("reactome", "apoptosis", 3702L), "Reactome covers")
  expect_error(pathway_search("reactome", "a"), "Type at least 2 characters.", fixed = TRUE)
  expect_error(pathway_search("reactome", "  "), "Type at least 2 characters.", fixed = TRUE)
  expect_error(pathway_search("kegg", "apoptosis"), "Choose Reactome, NDEx or Gene Ontology")
})

test_that("NDEx search posts the search string and formats WikiPathways names, counts and owners", {
  web <- .pw_web(list("v2/search/network" = .pw_fx("idb_ndex_search.json")))
  r <- pathway_search("ndex", "apoptosis")
  expect_equal(web$calls[[1]]$method, "POST")
  expect_equal(web$calls[[1]]$query, list(start = 0L, size = 40L))
  expect_equal(jsonlite::fromJSON(web$calls[[1]]$body)$searchString, "apoptosis")
  expect_length(r$hits, 7)
  ids <- vapply(r$hits, `[[`, "", "id")
  expect_true("303ab3cf-1e5f-11e8-b939-0ac135e8bacf" %in% ids)
  wp <- r$hits[[which(ids == "faef628c-5c64-11ec-b3be-0ac135e8bacf")]]
  expect_equal(wp$name, "Apoptosis (WP254)")   # the species suffix is dropped
  expect_equal(wp$size, 142L)
  expect_match(wp$detail, "^142 nodes, 70 edges · wikipathways · Apoptosis is a distinct form")
  sig <- r$hits[[which(ids == "303ab3cf-1e5f-11e8-b939-0ac135e8bacf")]]
  expect_equal(sig$name, "Mitochondrial Control of Apoptosis")
  expect_match(sig$detail, "^26 nodes, 39 edges · signor · ")
})

test_that("NDEx search with a network UUID reads its summary", {
  web <- .pw_web(list("/v2/network/303ab3cf-1e5f-11e8-b939-0ac135e8bacf/summary" = .pw_fx("idb_ndex_summary.json")))
  r <- pathway_search("ndex", "303AB3CF-1E5F-11E8-B939-0AC135E8BACF")
  expect_length(r$hits, 1)
  expect_equal(r$hits[[1]]$name, "Mitochondrial Control of Apoptosis"); expect_equal(r$hits[[1]]$size, 26L)
  expect_equal(web$calls[[1]]$method, "GET")
})

test_that("GO search drops obsolete terms, gives the aspect, and looks GO ids up directly", {
  res <- jsonlite::fromJSON(.pw_fx("idb_quickgo_search.json"), simplifyVector = FALSE)
  res$results[[6]] <- list(id = "GO:0000001", isObsolete = TRUE, name = "obsolete apoptosome thing", aspect = "biological_process")
  web <- .pw_web(list("ontology/go/search" = .pw_json(res), "ontology/go/terms/GO:0043293" = .pw_fx("idb_quickgo_term.json")))
  r <- pathway_search("go", "apoptosome")
  expect_equal(vapply(r$hits, `[[`, "", "id"), c("GO:0043293", "GO:0097314", "GO:1905100", "GO:1905101", "GO:1905102"))
  expect_equal(r$hits[[1]]$detail, "cellular component"); expect_equal(r$hits[[2]]$detail, "biological process")
  expect_equal(web$calls[[1]]$query, list(query = "apoptosome", limit = 30L))
  r <- pathway_search("go", "go:0043293")
  expect_length(r$hits, 1); expect_equal(r$hits[[1]]$name, "apoptosome")
  expect_equal(web$calls[[2]]$url, "https://www.ebi.ac.uk/QuickGO/services/ontology/go/terms/GO:0043293")

  .pw_web(list("ontology/go/terms" = .pw_json(list(numberOfHits = 1, results = list(list(id = "GO:0000001", isObsolete = TRUE, name = "x"))))))
  expect_error(pathway_search("go", "GO:0000001"), "obsolete")
  .pw_web(list("ontology/go/terms" = '{"numberOfHits":0,"results":[],"pageInfo":null}'))
  expect_equal(pathway_search("go", "GO:9999999")$hits, list())
})

test_that("a failing service gives a plain error naming it", {
  .pw_web(list("search/query" = .pw_resp("oops", 500L, "text/html")))
  expect_error(pathway_search("reactome", "apoptosis"), "reactome.org is not available right now")
  testthat::local_mocked_bindings(GET = function(...) stop("Timeout was reached"), POST = function(...) stop("Timeout was reached"), .package = "httr")
  expect_error(pathway_search("ndex", "apoptosis"), "ndexbio.org could not be reached")
})

# ---- pathway_genes: Reactome ---------------------------------------------------

test_that("Reactome genes: proteins only, one per gene, sorted, with UniProt notes and the pathway's name and species", {
  web <- .pw_web(list("referenceEntities$" = .pw_fx("idb_reactome_participants.json"),
                      "data/query/R-HSA-111458$" = .pw_fx("idb_reactome_pathway.json")))
  r <- pathway_genes("reactome", "R-HSA-111458.3")
  expect_equal(.pw_genes_of(r), c("APAF1", "APIP", "AVEN", "CARD8", "CASP9", "CYCS", "DIABLO", "MAPK1", "MAPK3", "UACA", "XIAP"))
  expect_equal(r$genes[[1]]$note, "UniProt O14727")
  expect_null(r$genes[[1]]$value); expect_equal(r$genes[[1]]$name, "")
  expect_equal(r$term, "Formation of apoptosome"); expect_equal(r$source, "Reactome")
  expect_equal(r$organismTaxId, 9606L); expect_equal(r$total, 11L)
  expect_false(r$ranked); expect_null(r$valueLabel)
  expect_equal(r$defaultTop, 11L)                                        # the whole pathway is selected
  expect_equal(r$link, "https://reactome.org/content/detail/R-HSA-111458")
  expect_match(r$citation, "Ragueneau E et al. \\(2026\\) Nucleic Acids Res 54:D673")
  urls <- vapply(web$calls, `[[`, "", "url")
  expect_true("https://reactome.org/ContentService/data/participants/R-HSA-111458/referenceEntities" %in% urls)
  # Serialises as an array of objects
  js <- jsonlite::fromJSON(as.character(jsonlite::toJSON(r, auto_unbox = TRUE, null = "null")), simplifyVector = FALSE)
  expect_equal(js$genes[[2]]$gene, "APIP"); expect_null(js$valueLabel)
})

test_that("Reactome genes: isoforms merge with their gene, the species of the pathway sets the organism", {
  ents <- jsonlite::fromJSON(.pw_fx("idb_reactome_participants.json"), simplifyVector = FALSE)[1:2]
  # Human entries used as the proteins of a mouse pathway: without entry names (CASP9_HUMAN), as in inferred pathways
  ents <- lapply(ents, function(e) { e$secondaryIdentifier <- NULL; e })
  ents[[3]] <- list(schemaClass = "ReferenceIsoform", geneName = list("CASP9"), name = list("CASP9"), identifier = "P55211-2")
  ents[[4]] <- list(schemaClass = "ReferenceGeneProduct", geneName = list(), name = list("Zz9"), identifier = "Q00001")
  ents[[5]] <- list(schemaClass = "ReferenceDNASequence", geneName = list("NOTME"), identifier = "ENSG1")
  info <- list(stId = "R-MMU-111458", displayName = "Formation of apoptosome", speciesName = "Mus musculus",
               species = list(list(displayName = "Mus musculus", taxId = "10090")))
  .pw_web(list("referenceEntities$" = .pw_json(ents), "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-MMU-111458", 9606L)
  expect_equal(.pw_genes_of(r), c("CASP9", "CYCS", "Zz9"))
  expect_equal(r$genes[[1]]$note, "UniProt P55211, P55211-2")
  expect_equal(r$organismTaxId, 10090L)
  # Yeast: S288C (559292) stays as given, since it is the same species
  info$speciesName <- "Saccharomyces cerevisiae"; info$species[[1]]$displayName <- "Saccharomyces cerevisiae"
  .pw_web(list("referenceEntities$" = .pw_json(ents), "data/query/" = .pw_json(info)))
  expect_equal(pathway_genes("reactome", "R-SCE-111458", 559292L)$organismTaxId, 559292L)
  # Empty pathway: an empty list and a note
  .pw_web(list("referenceEntities$" = "[]", "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-SCE-1", 4932L)
  expect_equal(r$genes, list()); expect_equal(r$total, 0L); expect_match(r$note, "lists no proteins")
})

test_that("Reactome genes: bad and unknown ids give plain errors", {
  expect_error(pathway_genes("reactome", "apoptosis"), "not a Reactome stable ID")
  .pw_web(list("data/query/" = .pw_resp("", 404L)))
  expect_error(pathway_genes("reactome", "R-HSA-99999999"), "Reactome has no pathway R-HSA-99999999.", fixed = TRUE)
  expect_error(pathway_genes("reactome", ""), "Choose a pathway, network or term first.")
  expect_error(pathway_genes("wikipathways", "WP254"), "Choose Reactome, NDEx, Gene Ontology or GO-CAM.")
})

# ---- pathway_genes: NDEx -------------------------------------------------------

test_that("NDEx genes: nodes of the CX2 network ranked by links, with node types", {
  uuid <- "303ab3cf-1e5f-11e8-b939-0ac135e8bacf"
  web <- .pw_web(list("/summary$" = .pw_fx("idb_ndex_summary.json"), "/v3/networks/" = .pw_fx("idb_ndex_network.json")))
  r <- pathway_genes("ndex", uuid, 10090L)
  expect_equal(r$total, 22L); expect_length(r$genes, 22)   # 4 non-gene nodes (stimuli, phenotypes...) left out
  expect_equal(.pw_genes_of(r)[1:6], c("BCL2", "BCL2L1", "CASP3", "CASP8", "CASP9", "APAF1"))  # ties by symbol
  expect_equal(vapply(r$genes[1:3], `[[`, 0L, "value"), c(6L, 6L, 5L))
  expect_equal(r$genes[[1]]$note, "protein")
  expect_false("ER stress" %in% .pw_genes_of(r))                       # a stimulus, not a gene
  expect_equal(sum(vapply(r$genes, `[[`, 0L, "value")), 73L)            # gene ends of the edges
  expect_true(r$ranked); expect_equal(r$valueLabel, "links in the network")
  expect_equal(r$term, "Mitochondrial Control of Apoptosis"); expect_equal(r$source, "NDEx")
  expect_equal(r$organismTaxId, 10090L)                                  # NDEx carries no reliable species
  expect_equal(r$link, paste0("https://www.ndexbio.org/viewer/networks/", uuid))
  expect_match(r$citation, "Pillich RT et al. \\(2021\\) Curr Protoc 1:e258")
  expect_match(r$note, "^4 nodes that are not genes")
  expect_equal(vapply(web$calls, `[[`, "", "url"),
               c(paste0("https://www.ndexbio.org/v2/network/", uuid, "/summary"), paste0("https://www.ndexbio.org/v3/networks/", uuid)))
})

test_that("NDEx genes: symbols from `represents`, merged duplicate nodes, defaults, and long labels dropped", {
  cx <- list(
    list(CXVersion = "2.0"),
    list(attributeDeclarations = list(list(nodes = list(name = list(a = "n", d = "string"), represents = list(a = "r", d = "string"),
                                                         type = list(d = "string", v = "protein"))))),
    list(nodes = list(
      list(id = 1, v = list(n = "p53", r = "hgnc.symbol:TP53")),
      list(id = 2, v = list(n = "MDM2", r = "ncbigene:4193")),                 # numeric id: keep the name
      list(id = 3, v = list(n = "TP53", r = "uniprot:P04637", type = "gene")),    # a second TP53 node
      list(id = 4, v = list(n = "a very long phenotype label with spaces in it", r = "")),
      list(id = 5, v = list(n = "", r = "")),
      list(id = 6, v = list(n = "egfr", r = "genecards:EGFR")))),
    list(edges = list(list(id = 0, s = 1, t = 2), list(id = 1, s = 3, t = 2), list(id = 2, s = 1, t = 3),
                      list(id = 3, s = 4, t = 1), list(id = 4, s = 6, t = 2))),
    list(status = list(list(success = TRUE))))
  .pw_web(list("/summary$" = .pw_json(list(name = "WP1 - Toy - Homo sapiens", nodeCount = 6, edgeCount = 5)), "/v3/networks/" = .pw_json(cx)))
  r <- pathway_genes("ndex", "00000000-0000-0000-0000-000000000001")
  expect_equal(.pw_genes_of(r), c("TP53", "MDM2", "EGFR"))
  # TP53: edges 0, 1, 2 (self pair counted once), 3 (other end dropped) = 4; MDM2: edges 0, 1, 4 = 3
  expect_equal(vapply(r$genes, `[[`, 0L, "value"), c(4L, 3L, 1L))
  expect_equal(r$genes[[1]]$note, "protein, gene")
  expect_equal(r$term, "Toy (WP1)")
  expect_match(r$note, "^2 nodes that are not genes")
})

test_that("NDEx genes: very large networks are refused before downloading", {
  web <- .pw_web(list("/summary$" = .pw_json(list(name = "Huge", nodeCount = 25000, edgeCount = 100)),
                      "/v3/networks/" = function(...) stop("must not download")))
  expect_error(pathway_genes("ndex", "00000000-0000-0000-0000-000000000002"), "too large to read \\(25,000 nodes, 100 edges\\)")
  expect_length(web$calls, 1)
  .pw_web(list("/summary$" = .pw_json(list(name = "Dense", nodeCount = 900, edgeCount = 600000))))
  expect_error(pathway_genes("ndex", "00000000-0000-0000-0000-000000000002"), "900 nodes, 600,000 edges")
  expect_error(pathway_genes("ndex", "not-a-uuid"), "not an NDEx network id")
  .pw_web(list("/summary$" = .pw_resp("", 404L)))
  expect_error(pathway_genes("ndex", "00000000-0000-0000-0000-000000000003"), "NDEx has no public network with this id.")
})

# ---- pathway_genes: Gene Ontology -----------------------------------------------

test_that("GO genes: QuickGO annotations counted per gene, with evidence codes and the request built as specified", {
  web <- .pw_web(list("ontology/go/terms/GO:0043293" = .pw_fx("idb_quickgo_term.json"),
                      "annotation/search" = .pw_json(list(numberOfHits = 11L, results = list())),
                      "annotation/downloadSearch" = .pw_resp(.pw_fx("idb_quickgo_annotations.tsv"), type = "text/tsv")))
  r <- pathway_genes("go", "GO:0043293", 9606L)
  expect_equal(.pw_genes_of(r), c("APAF1", "CASP9", "CYCS"))
  expect_equal(vapply(r$genes, `[[`, 0L, "value"), c(8L, 2L, 1L))
  expect_equal(r$genes[[1]]$note, "IDA, IEA, IPI, TAS")
  expect_equal(r$term, "apoptosome"); expect_equal(r$source, "Gene Ontology")
  expect_true(r$ranked); expect_equal(r$valueLabel, "annotations"); expect_equal(r$organismTaxId, 9606L)
  expect_equal(r$link, "https://www.ebi.ac.uk/QuickGO/term/GO:0043293")
  expect_match(r$citation, "Consortium \\(2026\\) Nucleic Acids Res 54:D1779"); expect_match(r$citation, "Binns D et al. \\(2009\\)")
  expect_equal(r$note, "Only reviewed (Swiss-Prot) proteins are counted.")
  expect_equal(r$total, 3L)
  # First the number of matching annotations (same filters, one row), then the download of all of them
  cnt <- web$calls[[2]]; dl <- web$calls[[3]]
  expect_equal(cnt$url, "https://www.ebi.ac.uk/QuickGO/services/annotation/search")
  expect_equal(cnt$query$limit, 1L); expect_null(cnt$query$downloadLimit); expect_null(cnt$query$selectedFields)
  expect_equal(dl$url, "https://www.ebi.ac.uk/QuickGO/services/annotation/downloadSearch")
  expect_equal(cnt$query[setdiff(names(cnt$query), "limit")], dl$query[!names(dl$query) %in% c("selectedFields", "downloadLimit")])
  expect_equal(dl$query$goId, "GO:0043293"); expect_equal(dl$query$taxonId, 9606L)
  expect_equal(dl$query$goUsage, "descendants"); expect_equal(dl$query$geneProductType, "protein")
  expect_equal(unname(unlist(dl$query[names(dl$query) == "selectedFields"])), c("geneProductId", "symbol", "goId", "goEvidence", "qualifier"))
  expect_equal(dl$query$downloadLimit, 11L)
  expect_null(dl$query$goEvidence); expect_null(dl$query$evidenceCode)
  # httr writes repeated parameters
  expect_match(httr::modify_url("https://x.org/a", query = dl$query), "selectedFields=geneProductId&selectedFields=symbol")

  r <- pathway_genes("go", "GO:0043293", 9606L, list(evidence = "manual", children = FALSE))
  expect_equal(vapply(r$genes, `[[`, 0L, "value"), c(3L, 2L, 1L))
  expect_equal(r$genes[[1]]$note, "IDA, IPI, TAS")
  expect_equal(web$calls[[6]]$query$goUsage, "exact")
  # Manual evidence is asked from QuickGO (ECO "used in manual assertion"), before the count and the download limit
  for (i in 5:6) {
    expect_equal(web$calls[[i]]$query$evidenceCode, "ECO:0000352")
    expect_equal(web$calls[[i]]$query$evidenceCodeUsage, "descendants")
  }
  rx <- pathway_genes("go", "0043293", 10090L, list(evidence = "experimental"))
  # QuickGO ignores goEvidence: experimental evidence is asked by ECO terms, and checked again on the rows
  expect_null(web$calls[[9]]$query$goEvidence)
  expect_equal(web$calls[[9]]$query$evidenceCode, "ECO:0000269,ECO:0006056")
  expect_equal(web$calls[[8]]$query$evidenceCode, "ECO:0000269,ECO:0006056")
  expect_equal(web$calls[[9]]$query$evidenceCodeUsage, "descendants")
  expect_false(any(grepl("IEA|TAS|IBA", vapply(rx$genes, `[[`, "", "note"))))
  expect_equal(web$calls[[9]]$query$taxonId, 10090L)
  expect_equal(web$calls[[9]]$query$geneProductSubset, "Swiss-Prot")
})

test_that("GO genes: NOT qualifiers are dropped, empty results and truncated downloads say so", {
  tsv <- paste("GENE PRODUCT DB\tGENE PRODUCT ID\tSYMBOL\tGO TERM\tGO EVIDENCE CODE\tQUALIFIER",
               "UniProtKB\tP1\tAAA\tGO:0043293\tIDA\tpart_of",
               "UniProtKB\tP2\tBBB\tGO:0043293\tIDA\tNOT|part_of",
               "UniProtKB\tP3\tAAA\tGO:0043294\tIEA\tpart_of",
               "UniProtKB\tP4\tCCC\tGO:0043293\tIEA\tpart_of", sep = "\n")
  .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 4L)),
               "downloadSearch" = .pw_resp(tsv, type = "text/tsv")))
  expect_equal(.pw_genes_of(pathway_genes("go", "GO:0043293")), c("AAA", "CCC"))
  expect_equal(.pw_genes_of(pathway_genes("go", "GO:0043293", params = list(evidence = "manual"))), "AAA")

  # No matching annotations: nothing is downloaded
  web <- .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 0L))))
  r <- pathway_genes("go", "GO:0043293", 7955L, list(evidence = "experimental"))
  expect_equal(r$genes, list()); expect_equal(r$total, 0L)
  expect_match(r$note, "No experimental annotations to this term were found for this organism.", fixed = TRUE)
  expect_false(any(grepl("downloadSearch", vapply(web$calls, `[[`, "", "url"))))
})

test_that("GO genes: every matching annotation is downloaded, and a term over QuickGO's maximum reports shown/total and how to narrow it", {
  big <- paste(c("GENE PRODUCT DB\tGENE PRODUCT ID\tSYMBOL\tGO TERM\tGO EVIDENCE CODE\tQUALIFIER",
                 sprintf("UniProtKB\tP%d\tG%d\tGO:0043293\tIEA\tpart_of", 1:60000, 1:60000 %% 7)), collapse = "\n")
  # 60,000 annotations: more than the old cap of 50,000, all read
  web <- .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 60000L)),
                      "downloadSearch" = .pw_resp(big, type = "text/tsv")))
  r <- pathway_genes("go", "GO:0043293")
  expect_length(r$genes, 7); expect_equal(sum(vapply(r$genes, `[[`, 0L, "value")), 60000L)
  expect_equal(web$calls[[3]]$query$downloadLimit, 60000L)
  expect_equal(r$note, "Only reviewed (Swiss-Prot) proteins are counted.")
  expect_equal(r$total, 7L)

  # Over 2,000,000: QuickGO's maximum is read, the note gives shown/total and the remedy, total is QuickGO's protein count
  web <- .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 2500000L)),
                      "annotation/stats" = .pw_json(list(results = list(list(groupName = "annotation", totalHits = 2500000L),
                                                                        list(groupName = "geneProduct", totalHits = 100000L)))),
                      "downloadSearch" = .pw_resp(big, type = "text/tsv")))
  r <- pathway_genes("go", "GO:0043293")
  dl <- Filter(function(x) grepl("downloadSearch", x$url), web$calls)[[1]]
  expect_equal(dl$query$downloadLimit, 2000000L)
  expect_match(r$note, "QuickGO sends at most 2,000,000 annotations, and this term has 2,500,000.", fixed = TRUE)
  expect_match(r$note, "(60,000 of 100,000 annotated proteins)", fixed = TRUE)
  expect_match(r$note, "To get a complete list, choose manual or experimental evidence or turn off child terms.", fixed = TRUE)
  expect_equal(r$total, 100000L); expect_length(r$genes, 7)
  st <- Filter(function(x) grepl("annotation/stats", x$url), web$calls)[[1]]
  expect_equal(st$query$goId, "GO:0043293"); expect_null(st$query$downloadLimit)
  # Experimental evidence without child terms: no narrower choice is left, so no remedy is offered
  r <- pathway_genes("go", "GO:0043293", params = list(evidence = "experimental", children = FALSE))
  expect_false(grepl("complete list", r$note))
  # The stats call failing still gives the counts of annotations
  .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 2500000L)),
               "downloadSearch" = .pw_resp(gsub("\tIEA\t", "\tIDA\t", big), type = "text/tsv")))
  r <- pathway_genes("go", "GO:0043293", params = list(evidence = "manual"))
  expect_match(r$note, "The genes shown come from the first 60,000.", fixed = TRUE)
  expect_match(r$note, "To get a complete list, choose experimental evidence or turn off child terms.", fixed = TRUE)
  expect_equal(r$total, 7L)
})

test_that("GO genes: bad, unknown and obsolete terms give plain errors", {
  expect_error(pathway_genes("go", "apoptosis"), "not a GO term id")
  .pw_web(list("ontology/go/terms/" = '{"numberOfHits":0,"results":[],"pageInfo":null}'))
  expect_error(pathway_genes("go", "GO:9999999"), "QuickGO has no term GO:9999999.", fixed = TRUE)
  .pw_web(list("ontology/go/terms/" = .pw_json(list(results = list(list(id = "GO:0000001", isObsolete = TRUE, name = "x"))))))
  expect_error(pathway_genes("go", "GO:0000001"), "obsolete in the Gene Ontology")
})

# ---- GO-CAM ------------------------------------------------------------------

test_that("GO-CAM models of a term: gomodel ids and trimmed titles, sorted by title", {
  web <- .pw_web(list("/go/GO:0006915/models" = .pw_fx("idb_gocam_models.json")))
  m <- gocam_models_for_term("go:0006915")$models
  expect_length(m, 28)
  nm <- vapply(m, `[[`, "", "name")
  expect_equal(nm, nm[order(toupper(nm), nm, method = "radix")])
  expect_false(any(grepl("^\\s|\\s$|\n", nm)))
  expect_true(all(grepl("^gomodel:[0-9a-f]{16}$", vapply(m, `[[`, "", "id"))))
  expect_true("SP-PDE3A/SLFN12 intrinsic apoptotic signaling pathway (Human)" %in% nm)
  expect_equal(web$calls[[1]]$url, "https://api.geneontology.org/api/go/GO:0006915/models")
  .pw_web(list("/models$" = "[]"))
  expect_equal(gocam_models_for_term("GO:0043293"), list(models = list()))
  expect_error(gocam_models_for_term("apoptosis"), "Give a GO term id")
})

test_that("GO-CAM genes: gene products of a model, the main species, and foreign genes marked", {
  web <- .pw_web(list("/models/gp" = .pw_fx("idb_gocam_gp.json"), "/gocam-model/685de18700001168" = .pw_fx("idb_gocam_model.json")))
  r <- pathway_genes("gocam", "gomodel:685de18700001168", 10090L)
  expect_equal(.pw_genes_of(r), c("E6", "MARCHF8", "TNFRSF10A", "TNFRSF10B"))
  expect_equal(r$genes[[2]]$note, "UniProtKB:Q5T0T0")
  expect_equal(r$genes[[1]]$note, "UniProtKB:P03126 (HPV16)")
  expect_equal(r$organismTaxId, 9606L)
  expect_equal(r$term, idb_plain("HPV E6 modulates MARCHF8 activity to down-regulate TRAIL-R1 and TRAIL-R2 (Human--HPV)", 70L))
  expect_lte(nchar(r$term), 70)
  expect_equal(r$source, "GO-CAM"); expect_false(r$ranked)
  expect_equal(r$link, "http://model.geneontology.org/685de18700001168")
  expect_match(r$citation, "Thomas PD et al. \\(2019\\) Nat Genet 51:1429")
  expect_equal(web$calls[[1]]$query, list(gocams = "gomodel:685de18700001168"))
  # The same model from a URL or the bare id
  expect_equal(.pw_genes_of(pathway_genes("gocam", "http://model.geneontology.org/685de18700001168")), .pw_genes_of(r))
  expect_equal(.pw_genes_of(pathway_genes("gocam", "685de18700001168")), .pw_genes_of(r))
})

test_that("GO-CAM genes: list-shaped fields, majority species, missing title and empty models", {
  gp <- list(list(gocam = "gomodel:64e7eefa00001233",
                  gpids = list("MGI:MGI:109200", "MGI:MGI:1261423", "UniProtKB:P19438", "MGI:MGI:1261423"),
                  gpnames = list("Tradd Mmus", "Casp8 Mmus", "TNFRSF1A Hsap", "Casp8 Mmus")))
  .pw_web(list("/models/gp" = .pw_json(gp), "/gocam-model/" = .pw_resp("", 500L)))
  r <- pathway_genes("gocam", "gomodel:64e7eefa00001233")
  expect_equal(.pw_genes_of(r), c("Casp8", "TNFRSF1A", "Tradd"))
  expect_equal(r$organismTaxId, 10090L)
  expect_equal(r$genes[[1]]$note, "MGI:MGI:1261423")
  expect_equal(r$genes[[2]]$note, "UniProtKB:P19438 (Hsap)")
  expect_equal(r$term, "GO-CAM model gomodel:64e7eefa00001233")   # title service failed: genes still come back
  .pw_web(list("/models/gp" = "[]"))
  expect_error(pathway_genes("gocam", "gomodel:0000000000000000"), "GO-CAM lists no gene products")
  expect_error(pathway_genes("gocam", "gomodel:a b"), "not a GO-CAM model id")
  expect_error(pathway_genes("gocam", "http://model.geneontology.org/<x>"), "not a GO-CAM model id")
})

test_that("NDEx genes: BEL node names give their gene, and processes, families and complexes are left out", {
  expect_equal(.pw_bel_gene("cat(p(HGNC:CASP3))"), "CASP3")
  expect_equal(.pw_bel_gene("tscript(p(HGNC:TP53))"), "TP53")
  expect_equal(.pw_bel_gene('p(MGI:"Trp53", pmod(Ph))'), "Trp53")
  expect_equal(.pw_bel_gene("bp(MESHPP:Apoptosis)"), "")
  expect_equal(.pw_bel_gene('kin(p(SFAM:"AKT Family"))'), "")
  expect_equal(.pw_bel_gene("complex(p(HGNC:BAX), p(HGNC:BAK1))"), "")
  expect_equal(.pw_bel_gene("TP53"), "TP53")                       # not BEL: as is
  expect_equal(.pw_ndex_gene("", "cat(p(HGNC:BAX))"), "BAX")
})

# ---- Fixes after review ----------------------------------------------------------

test_that("NDEx genes: WikiPathways networks (attribute 'Type') list gene products only", {
  uuid <- "6f2c5059-5c65-11ec-b3be-0ac135e8bacf"
  .pw_web(list("/summary$" = .pw_json(list(name = "WP534 - Glycolysis and gluconeogenesis - Homo sapiens", nodeCount = 136, edgeCount = 85)),
               "/v3/networks/" = .pw_fx("idb_ndex_wikipathways.json")))
  r <- pathway_genes("ndex", uuid)
  g <- .pw_genes_of(r)
  expect_length(g, 47)                                                   # the 47 GeneProduct nodes
  expect_true(all(c("GAPDH", "PKM2", "HK1", "SLC2A1") %in% g))
  expect_false(any(c("Glucose-6P", "Aspartate", "TCA cycle", "Pentose phosphate pathway") %in% g))  # metabolites, pathways
  expect_true(all(vapply(r$genes, `[[`, "", "note") == "GeneProduct"))
  expect_equal(r$term, "Glycolysis and gluconeogenesis (WP534)")
  expect_equal(r$defaultTop, 47L)
  expect_match(r$note, "^89 nodes that are not genes")                  # 23 metabolites, 4 pathways and 62 unnamed shapes
})

test_that("NDEx genes: node attributes are read ignoring case, in declarations and in node values", {
  cx <- list(
    list(attributeDeclarations = list(list(nodes = list(name = list(d = "string"), Type = list(d = "string"),
                                                         XrefId = list(d = "string"))))),
    list(nodes = list(
      list(id = 1, v = list(name = "TP53", Type = "GeneProduct", XrefId = "7157")),
      list(id = 2, v = list(name = "Glucose", Type = "Metabolite", XrefId = "CHEBI:17234")),
      list(id = 3, v = list(name = "TCA cycle", Type = "Pathway")),
      list(id = 4, v = list(name = "Mitochondrion", Type = "Label")),
      list(id = 5, v = list(name = "P")),                                  # a state mark: no type, no database link
      list(id = 6, v = list(name = "MDM2", Type = "Protein", XrefId = "4193")),
      list(id = 7, x = 1, y = 2))),                                         # a shape: no attributes at all
    list(edges = list(list(id = 0, s = 1, t = 6), list(id = 1, s = 2, t = 1), list(id = 2, s = 3, t = 1))))
  .pw_web(list("/summary$" = .pw_json(list(name = "WP9 - Toy - Homo sapiens", nodeCount = 7, edgeCount = 3)), "/v3/networks/" = .pw_json(cx)))
  r <- pathway_genes("ndex", "00000000-0000-0000-0000-000000000009")
  expect_equal(.pw_genes_of(r), c("TP53", "MDM2"))
  expect_equal(vapply(r$genes, `[[`, 0L, "value"), c(3L, 1L))          # edges to left-out nodes still count
  expect_equal(r$genes[[1]]$note, "GeneProduct")
  expect_match(r$note, "^5 nodes that are not genes")

  # A declared alias in upper case, and a value key with other case and no declaration
  cx2 <- list(
    list(attributeDeclarations = list(list(nodes = list(NAME = list(a = "n", d = "string"), TYPE = list(a = "t", d = "string"))))),
    list(nodes = list(list(id = 1, v = list(n = "EGFR", t = "protein")), list(id = 2, v = list(n = "ATP", t = "smallmolecule")),
                      list(id = 3, v = list(n = "k-ras", t = "protein", REPRESENTS = "hgnc.symbol:KRAS")),
                      list(id = 4, v = list(n = "x label", t = "LABEL")))))
  expect_equal(vapply(ndex_cx2_genes(cx2)$genes, `[[`, "", "gene"), c("EGFR", "KRAS"))
  # SIGNOR-like networks without WikiPathways types keep untyped nodes
  cx3 <- list(list(nodes = list(list(id = 1, v = list(name = "AKT1")), list(id = 2, v = list(name = "BAD", type = "protein")))))
  expect_equal(vapply(ndex_cx2_genes(cx3)$genes, `[[`, "", "gene"), c("AKT1", "BAD"))
})

test_that("GO-CAM model ids: imported models keep their own ids and case, and are URL-encoded in paths and links", {
  expect_equal(.pw_gocam_id("gomodel:685de18700001168"), "685de18700001168")
  expect_equal(.pw_gocam_id("http://model.geneontology.org/685DE18700001168"), "685de18700001168")
  expect_equal(.pw_gocam_id("https://model.geneontology.org/R-HSA-70171"), "R-HSA-70171")
  expect_equal(.pw_gocam_id("GOMODEL:YeastPathways_GLYCOLYSIS"), "YeastPathways_GLYCOLYSIS")
  expect_equal(.pw_gocam_id("MGI_MGI_1340031"), "MGI_MGI_1340031")
  expect_true(is.na(.pw_gocam_id("gomodel:")))
  expect_true(is.na(.pw_gocam_id("a/b")))
  expect_true(is.na(.pw_gocam_id(strrep("a", 101))))

  .pw_web(list("/go/GO:0006096/models" = .pw_fx("idb_gocam_models_glycolysis.json")))
  m <- gocam_models_for_term("GO:0006096")$models
  ids <- vapply(m, `[[`, "", "id")
  expect_length(m, 35)
  expect_true(all(c("gomodel:R-HSA-70171", "gomodel:YeastPathways_GLYCOLYSIS", "gomodel:5745387b00001516") %in% ids))

  web <- .pw_web(list("/models/gp" = .pw_json(list(list(gocam = "gomodel:abc:def", gpids = "UniProtKB:P04637", gpnames = "TP53 Hsap"))),
                      "/gocam-model/" = .pw_json(list(title = "A model"))))
  r <- pathway_genes("gocam", "gomodel:abc:def")
  expect_equal(.pw_genes_of(r), "TP53")
  expect_equal(web$calls[[1]]$query, list(gocams = "gomodel:abc:def"))
  expect_equal(web$calls[[2]]$url, "https://api.geneontology.org/api/gocam-model/abc%3Adef")
  expect_equal(r$link, "http://model.geneontology.org/abc%3Adef")
})

test_that("GO-CAM genes: an SGD model without its complex, and other entities that are not gene products left out", {
  web <- .pw_web(list("/models/gp" = .pw_fx("idb_gocam_gp_yeast.json"),
                      "/gocam-model/YeastPathways_GLYCOLYSIS$" = .pw_json(list(title = "glycolysis I (from glucose 6-phosphate) - imported from: Saccharomyces Genome Database"))))
  r <- pathway_genes("gocam", "gomodel:YeastPathways_GLYCOLYSIS")
  g <- .pw_genes_of(r)
  expect_length(g, 13); expect_false("CPX-554" %in% g); expect_true(all(c("CDC19", "PGK1", "TDH3") %in% g))
  expect_equal(r$organismTaxId, 4932L)
  expect_equal(r$defaultTop, 13L)
  expect_equal(r$link, "http://model.geneontology.org/YeastPathways_GLYCOLYSIS")
  expect_equal(web$calls[[1]]$query, list(gocams = "gomodel:YeastPathways_GLYCOLYSIS"))

  gp <- list(list(gocam = "gomodel:61f34dd300000787",
                  gpids = list("ComplexPortal:CPX-3290", "PR:000059629", "RNAcentral:URS000075C624_9606", "UniProtKB:P29460", "CHEBI:15422"),
                  gpnames = list("interleukin-23_human Hsap", "Rhb1/GTP Spom", "URS000075C624_9606 Hsap", "IL12B Hsap", "ATP Hsap")))
  .pw_web(list("/models/gp" = .pw_json(gp), "/gocam-model/" = .pw_json(list(title = "IL-23"))))
  expect_equal(.pw_genes_of(pathway_genes("gocam", "61f34dd300000787")), "IL12B")
  .pw_web(list("/models/gp" = .pw_json(list(list(gocam = "gomodel:x1", gpids = "ComplexPortal:CPX-1", gpnames = "CPX-1 Hsap")))))
  expect_error(pathway_genes("gocam", "gomodel:x1"), "only complexes or other entities")
})

test_that("S. pombe uses Flame's taxid 284812, and taxids Flame does not know fall back to the user's", {
  expect_equal(unname(GOCAM_SPECIES["Spom"]), 284812L)
  .pw_web(list("/models/gp" = .pw_json(list(list(gocam = "gomodel:6796b94c00006848", gpids = list("PomBase:SPAC1F8.04c", "PomBase:SPBC17D11.05"),
                                                gpnames = list("hob1 Spom", "tif302 Spom")))), "/gocam-model/" = "{}"))
  r <- pathway_genes("gocam", "6796b94c00006848", 9606L)
  expect_equal(r$organismTaxId, 284812L); expect_equal(r$genes[[1]]$note, "PomBase:SPAC1F8.04c")
  expect_true(284812L %in% ORGANISMS$taxid)

  web <- .pw_web(list("search/query" = .pw_fx("idb_reactome_search.json")))
  pathway_search("reactome", "apoptosis", 284812L); pathway_search("reactome", "apoptosis", 4896L)
  expect_equal(vapply(web$calls, function(x) x$query$species, ""), rep("Schizosaccharomyces pombe", 2))
  info <- list(stId = "R-SPO-1", displayName = "Glycolysis", species = list(list(displayName = "Schizosaccharomyces pombe")))
  .pw_web(list("referenceEntities$" = "[]", "data/query/" = .pw_json(info)))
  expect_equal(pathway_genes("reactome", "R-SPO-1", 9606L)$organismTaxId, 284812L)
  expect_equal(pathway_genes("reactome", "R-SPO-1", 4896L)$organismTaxId, 284812L)   # 4896 is accepted, saved as 284812
  expect_equal(pathway_genes("reactome", "R-SPO-1", 284812L)$organismTaxId, 284812L)

  expect_equal(.pw_known_taxid(4896L, 9606L), 9606L)
  expect_equal(.pw_known_taxid(10090L, 9606L), 10090L)
  expect_equal(.pw_known_taxid(NA, 7227L), 7227L)
})

test_that("lists open with all genes selected: always when unranked, when ranked up to 2,000 genes", {
  g <- function(n) lapply(seq_len(n), function(i) list(gene = paste0("G", i), name = "", value = NULL, note = ""))
  expect_equal(.pw_result(g(3000), 9606L, "Reactome", "t", NULL, FALSE, "c", NULL)$defaultTop, 3000L)
  expect_equal(.pw_result(g(2000), 9606L, "NDEx", "t", "links", TRUE, "c", NULL)$defaultTop, 2000L)
  expect_null(.pw_result(g(2001), 9606L, "NDEx", "t", "links", TRUE, "c", NULL)$defaultTop)
  expect_equal(.pw_result(list(), 9606L, "Reactome", "t", NULL, FALSE, "c", NULL)$defaultTop, 0L)
  js <- jsonlite::fromJSON(as.character(jsonlite::toJSON(.pw_result(g(2), 9606L, "x", "t", NULL, FALSE, "c", NULL), auto_unbox = TRUE, null = "null")))
  expect_equal(js$defaultTop, 2L)
})

test_that("GO genes: child terms follow is_a, part_of and occurs_in only, Swiss-Prot only, accessions are no symbols", {
  tsv <- paste("GENE PRODUCT DB\tGENE PRODUCT ID\tSYMBOL\tGO TERM\tGO EVIDENCE CODE\tQUALIFIER",
               "UniProtKB\tP1\tAAA\tGO:0043293\tIDA\tpart_of",
               "UniProtKB\tA0A024R161\tA0A024R161\tGO:0043293\tIEA\tpart_of",
               "UniProtKB\tUniProtKB:Q9XYZ1\tQ9XYZ1\tGO:0043293\tIEA\tpart_of", sep = "\n")
  web <- .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 3L)),
                      "downloadSearch" = .pw_resp(tsv, type = "text/tsv")))
  r <- pathway_genes("go", "GO:0043293")
  expect_equal(.pw_genes_of(r), "AAA")
  expect_equal(r$defaultTop, 1L)
  q <- web$calls[[3]]$query
  expect_equal(q$goUsage, "descendants"); expect_equal(q$goUsageRelationships, "is_a,part_of,occurs_in")
  expect_equal(q$geneProductSubset, "Swiss-Prot"); expect_equal(q$geneProductType, "protein")
  pathway_genes("go", "GO:0043293", params = list(children = FALSE))
  q <- web$calls[[6]]$query
  expect_equal(q$goUsage, "exact"); expect_null(q$goUsageRelationships); expect_equal(q$geneProductSubset, "Swiss-Prot")
})

test_that("GO genes: reviewed proteins only for human, mouse and rat; other species also use unreviewed entries, without accession or LOC names", {
  tsv <- paste("GENE PRODUCT DB\tGENE PRODUCT ID\tSYMBOL\tGO TERM\tGO EVIDENCE CODE\tQUALIFIER",
               "UniProtKB\tP1\tcasp3a\tGO:0006915\tIDA\tinvolved_in",
               "UniProtKB\tA0A8M1QR63\tLOC100148479\tGO:0006915\tIBA\tinvolved_in",
               "UniProtKB\tA0A288CFZ9\tA0A288CFZ9\tGO:0006915\tIEA\tinvolved_in",
               "UniProtKB\tA0A288CFZ8\tA0A288CFZ7\tGO:0006915\tIEA\tinvolved_in",
               "UniProtKB\tA1Z9Q9\tDmel\\CG10104\tGO:0006915\tIEA\tinvolved_in",
               "UniProtKB\tF1QXX1\tbaxb\tGO:0006915\tIEA\tinvolved_in",
               "UniProtKB\tF1QXX2\tbaxb\tGO:0006915\tIBA\tinvolved_in", sep = "\n")
  web <- .pw_web(list("ontology/go/terms/" = .pw_fx("idb_quickgo_term.json"), "annotation/search" = .pw_json(list(numberOfHits = 7L)),
                      "downloadSearch" = .pw_resp(tsv, type = "text/tsv")))
  for (tx in c(9606L, 10090L, 10116L)) {
    pathway_genes("go", "GO:0006915", tx)
    q <- web$calls[[length(web$calls)]]$query
    expect_equal(q$geneProductSubset, "Swiss-Prot")
  }
  for (tx in c(7955L, 9823L, 8364L, 7227L)) {
    r <- pathway_genes("go", "GO:0006915", tx)
    cnt <- web$calls[[length(web$calls) - 1]]$query; dl <- web$calls[[length(web$calls)]]$query
    expect_null(cnt$geneProductSubset); expect_null(dl$geneProductSubset)
    expect_equal(.pw_genes_of(r), c("baxb", "casp3a", "CG10104"))
    expect_equal(r$genes[[1]]$value, 2L)
    expect_equal(r$note, "Reviewed and unreviewed UniProt proteins are counted. 3 proteins with no gene name (only an accession or a LOC id) were left out.")
  }
  expect_equal(quickgo_symbol(c("TP53", "P04637", "A0A024R161", "LOC1", "LOCUS1", "Dmel\\Ark", "", "B3GAT1", "Q9XYZ1"),
                              c("P04637", "P04637", "X", "X", "X", "X", "X", "X", "UniProtKB:Q9XYZ1")),
               c("TP53", "", "", "", "LOCUS1", "Ark", "", "B3GAT1", ""))
})

test_that("Reactome genes: proteins without a gene name are listed by UniProt accession", {
  ents <- list(list(schemaClass = "ReferenceGeneProduct", identifier = "P40370", databaseName = "UniProt"),
               list(schemaClass = "ReferenceIsoform", identifier = "P40370-2", databaseName = "UniProt"),
               list(schemaClass = "ReferenceGeneProduct", identifier = "Q8NKC2", geneName = list("adh1")),
               list(schemaClass = "ReferenceMolecule", identifier = "18420", name = list("magnesium(2+)")))
  info <- list(stId = "R-SPO-70171", displayName = "Glycolysis", speciesName = "Schizosaccharomyces pombe")
  .pw_web(list("referenceEntities$" = .pw_json(ents), "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-SPO-70171", 284812L)
  expect_equal(.pw_genes_of(r), c("adh1", "P40370"))
  expect_equal(r$genes[[2]]$note, "UniProt P40370, P40370-2")
  expect_match(r$note, "no gene name for 1 of these proteins")
  expect_equal(r$organismTaxId, 284812L)
})

test_that("Reactome genes: proteins of other species (viral proteins of infection pathways) are left out and counted", {
  # As in R-HSA-9694516 "SARS-CoV-2 Infection": human proteins plus viral ones (entry names *_SARS2)
  ents <- list(list(schemaClass = "ReferenceGeneProduct", identifier = "P55211", geneName = list("CASP9"), secondaryIdentifier = list("CASP9_HUMAN", "B4E1A3")),
               list(schemaClass = "ReferenceGeneProduct", identifier = "P0DTC2", geneName = list("S", "2"), secondaryIdentifier = list("SPIKE_SARS2")),
               list(schemaClass = "ReferenceGeneProduct", identifier = "P0DTC6", geneName = list("6"), secondaryIdentifier = list("NS6_SARS2")),
               list(schemaClass = "ReferenceGeneProduct", identifier = "P0DTD1", geneName = list("rep"), secondaryIdentifier = list("R1AB_SARS2")),
               list(schemaClass = "ReferenceIsoform", identifier = "P0DTD1-2", geneName = list("rep"), secondaryIdentifier = list("R1AB_SARS2")),
               list(schemaClass = "ReferenceGeneProduct", identifier = "Q00001", geneName = list("NONAME")))   # no entry name: kept
  info <- list(stId = "R-HSA-9694516", displayName = "SARS-CoV-2 Infection", speciesName = "Homo sapiens",
               species = list(list(displayName = "Homo sapiens", taxId = "9606")))
  .pw_web(list("referenceEntities$" = .pw_json(ents), "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-HSA-9694516")
  expect_equal(.pw_genes_of(r), c("CASP9", "NONAME"))
  expect_equal(r$organismTaxId, 9606L); expect_equal(r$total, 2L)
  expect_equal(r$note, "3 proteins of other species (such as viral or bacterial proteins) were left out.")
  # Only viral proteins: an empty list that says why
  .pw_web(list("referenceEntities$" = .pw_json(ents[2]), "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-HSA-9694516")
  expect_equal(r$genes, list())
  expect_equal(r$note, "This Reactome entry lists no proteins of its own species. 1 protein of other species (such as viral or bacterial proteins) was left out.")
  # Mouse pathway: MOUSE entries kept, a HUMAN one left out
  ents2 <- list(list(schemaClass = "ReferenceGeneProduct", identifier = "P1", geneName = list("Casp9"), secondaryIdentifier = list("CASP9_MOUSE")),
                list(schemaClass = "ReferenceGeneProduct", identifier = "P2", geneName = list("CASP9"), secondaryIdentifier = list("CASP9_HUMAN")))
  info$speciesName <- "Mus musculus"; info$species[[1]]$displayName <- "Mus musculus"
  .pw_web(list("referenceEntities$" = .pw_json(ents2), "data/query/" = .pw_json(info)))
  r <- pathway_genes("reactome", "R-MMU-1", 10090L)
  expect_equal(.pw_genes_of(r), "Casp9"); expect_match(r$note, "^1 protein of other species")
  # Plasmodium entry names end in a strain code (PLAF7)
  expect_false(.pw_reactome_foreign(list(list(secondaryIdentifier = list("HXK_PLAF7"))), "Plasmodium falciparum"))
  expect_equal(.pw_reactome_foreign(list(list(secondaryIdentifier = list("X_HUMAN"))), "Unknown species"), FALSE)
})

test_that("searches report how many results the database found, beyond the ones listed", {
  .pw_web(list("search/query" = .pw_json(list(numberOfMatches = 192L, results = list(list(entries = list(
    list(stId = "R-HSA-109581", name = "Apoptosis", species = list("Homo sapiens")))))))))
  s <- pathway_search("reactome", "apoptosis")
  expect_equal(s$total, 192L); expect_length(s$hits, 1)
  .pw_web(list("ontology/go/search" = .pw_json(list(numberOfHits = 7104L, results = list(list(id = "GO:0006915", name = "apoptotic process", aspect = "biological_process"))))))
  expect_equal(pathway_search("go", "apoptotic process")$total, 7104L)
  .pw_web(list("search/network" = .pw_json(list(numFound = 2674L, networks = list(list(externalId = "x", name = "N", nodeCount = 3, edgeCount = 2))))))
  expect_equal(pathway_search("ndex", "tp53")$total, 2674L)
  .pw_web(list("ontology/go/search" = .pw_json(list(results = list()))))
  expect_equal(pathway_search("go", "nothing here")$total, 0L)
})
