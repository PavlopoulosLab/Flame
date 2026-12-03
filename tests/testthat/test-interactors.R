# Input card "From interactors": STRING, OmniPath and IntAct partners of seed genes, merged into one ranked list.
# Real answers for the seeds TP53 and MDM2 (human) were recorded once into fixtures/idb_*; the network is mocked here.
#   idb_string_tp53_mdm2.json    STRING interaction_partners, limit 5 per seed
#   idb_omnipath_tp53_mdm2.json  OmniPath interactions (dataset omnipath), a subset of the real rows
#   idb_intact_tp53_mdm2.tsv     IntAct MITAB 2.5, a subset of the real records (including false matches on TBRG1 aliases)
#   idb_string_egfr_coexpression.json  STRING partners of EGFR (limit 500, score 0.4): the top 8, the coexpression ones and 2 below 0.4
#   idb_omnipath_mdm2_mouse.json       OmniPath partners of mouse Mdm2, some named only by a UniProt accession
#   idb_intact_tp53_nonprotein.tsv     IntAct records of TP53 and MDM2 with genes, RNAs, clone labels and a TP53 homodimer

.ia_text <- function(name) paste(readLines(testthat::test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
.ia_resp <- function(body = "", code = 200L, type = "application/json")
  structure(list(url = "https://example.org", status_code = code, content = charToRaw(enc2utf8(body)),
                 headers = structure(list(`content-type` = type), class = c("insensitive", "list"))),
            class = "response")
.ia_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))

# Canned answers by host: every request is recorded in `log` (url, query, body).
.ia_mock <- function(env, string = .ia_text("idb_string_tp53_mdm2.json"), omnipath = .ia_text("idb_omnipath_tp53_mdm2.json"),
                     intact = .ia_text("idb_intact_tp53_mdm2.tsv"), string_ids = "[]") {
  env$log <- list()
  answer <- function(url, query, body) {
    env$log[[length(env$log) + 1]] <- list(url = url, query = query, body = body)
    pick <- function(x, type = "application/json") if (is.numeric(x)) .ia_resp(code = as.integer(x)) else if (inherits(x, "error")) stop(x) else .ia_resp(x, type = type)
    if (grepl("get_string_ids", url)) return(pick(string_ids))
    if (grepl("string-db.org", url)) return(pick(string))
    if (grepl("omnipathdb.org", url)) return(pick(omnipath))
    if (grepl("ebi.ac.uk", url)) return(pick(intact, "text/plain"))
    stop("unexpected url ", url)
  }
  testthat::local_mocked_bindings(
    GET = function(url, query = NULL, ...) answer(url, query, NULL),
    POST = function(url, query = NULL, body = NULL, ...) answer(url, query, body),
    .package = "httr", .env = parent.frame())
}

.ia_seed_rows <- function(df, seed) df[df$seed == seed, , drop = FALSE]

# ---------------------------------------------------------------- STRING

test_that("STRING: one form POST for all seeds, rows become seed-partner interactions with their channels", {
  e <- new.env(); .ia_mock(e)
  df <- interactors_string(c("TP53", "MDM2"), 9606L, score = 0.7, networkType = "physical", limit = 5)
  expect_length(e$log, 1L)
  sent <- e$log[[1]]
  expect_equal(sent$url, "https://string-db.org/api/json/interaction_partners")
  expect_equal(sent$body$identifiers, "TP53\rMDM2")
  expect_equal(sent$body$species, 9606L)
  expect_equal(sent$body$required_score, 700)
  expect_equal(sent$body$network_type, "physical")
  expect_equal(sent$body$limit, 5L)
  expect_equal(sent$body$caller_identity, "flame")
  expect_named(df, c("seed", "partner", "score", "direction", "sign", "evidence"))
  expect_equal(nrow(df), 10L)
  expect_setequal(.ia_seed_rows(df, "MDM2")$partner, c("EP300", "DAXX", "RB1", "PML", "TP53"))
  expect_setequal(.ia_seed_rows(df, "TP53")$partner, c("SIRT1", "MAPK1", "AURKA", "CSNK2A1", "STUB1"))
  expect_true(all(df$score == 0.999))                         # all seven channels: STRING's own combined score
  expect_equal(df$evidence[df$partner == "EP300"], "coexpression, experiments, textmining")
  expect_equal(df$evidence[df$partner == "DAXX"], "experiments, database, textmining")
  expect_true(all(df$direction == "" & df$sign == ""))
})

test_that("STRING: chosen channels rescore with the prior correction and drop rows under the cut-off", {
  expect_equal(string_combined_score(0.73), 0.73, tolerance = 1e-9)              # one channel gives its own score back
  expect_equal(string_combined_score(c(0, 0)), 0.041, tolerance = 1e-9)
  s <- (c(0.9, 0.5) - 0.041) / 0.959; comb <- 1 - prod(1 - s)
  expect_equal(string_combined_score(c(0.9, 0.5)), comb + 0.041 * (1 - comb), tolerance = 1e-12)
  expect_equal(string_combined_score(c(0.02, 0.6)), string_combined_score(0.6), tolerance = 1e-12)   # below the prior counts as 0

  e <- new.env(); .ia_mock(e)
  df <- interactors_string(c("TP53", "MDM2"), 9606L, score = 0.4, channels = "database", limit = 5)
  expect_equal(e$log[[1]]$body$required_score, 400)
  expect_equal(e$log[[1]]$body$limit, 500L)                                         # rescoring: STRING's maximum, cut here
  expect_false(any(c("EP300", "STUB1") %in% df$partner))                         # no curated-database evidence
  expect_equal(df$score[df$partner == "DAXX"], 0.5)
  expect_equal(df$score[df$partner == "PML"], 0.4)                                 # exactly at the cut-off stays
  expect_true(all(df$evidence == "database"))
  df2 <- interactors_string(c("TP53", "MDM2"), 9606L, score = 0.95, channels = c("database", "textmining"), limit = 5)
  rb1 <- string_combined_score(c(0.9, 0.549))
  expect_equal(df2$score[df2$partner == "RB1"], round(rb1, 3))
  expect_true(all(df2$score >= 0.95))
  expect_false("DAXX" %in% df2$partner)                                            # 0.5 and 0.461 give about 0.73
  expect_error(interactors_string("TP53", 9606L, channels = "nonsense"), "at least one STRING evidence channel")
})

test_that("STRING: with chosen channels the partner limit is applied after rescoring, per seed", {
  e <- new.env(); .ia_mock(e, string = .ia_text("idb_string_egfr_coexpression.json"))
  df <- interactors_string("EGFR", 9606L, score = 0.4, channels = "coexpression", limit = 3)
  expect_equal(e$log[[1]]$body$limit, 500L)
  expect_equal(df$partner, c("FHL2", "NNMT", "CAVIN1"))                              # the best by coexpression, not by STRING's score
  expect_equal(df$score, c(0.694, 0.69, 0.689))
  all5 <- interactors_string("EGFR", 9606L, score = 0.4, channels = "coexpression", limit = 20)
  expect_setequal(all5$partner, c("FHL2", "NNMT", "CAVIN1", "S100A10", "AKAP12"))   # the rest have coexpression under 0.4
  full <- interactors_string("EGFR", 9606L, score = 0.4, limit = 7)
  expect_equal(e$log[[3]]$body$limit, 7L)                                            # all seven channels: STRING cuts, as before
  expect_equal(nrow(full), 15L)                                                      # (the mock ignores the limit)

  .ia_mock(e)
  five <- interactors_string(c("TP53", "MDM2"), 9606L, score = 0.4, channels = "database", limit = 5)
  one <- interactors_string(c("TP53", "MDM2"), 9606L, score = 0.4, channels = "database", limit = 1)
  expect_true(all(table(one$seed) == 1L))
  for (s in unique(one$seed)) expect_equal(one$score[one$seed == s], max(five$score[five$seed == s]))
})

test_that("STRING: yeast S288C is sent as 4932, unknown organisms and unknown genes are handled", {
  e <- new.env(); .ia_mock(e, string = "[]")
  expect_equal(nrow(interactors_string("CDC28", 559292L)), 0L)
  expect_equal(e$log[[1]]$body$species, 4932L)
  expect_error(interactors_string("TP53", 123456789L), "STRING does not cover this organism")
  .ia_mock(e, string = 404)                                                          # STRING: "nothing found" is HTTP 404
  expect_equal(nrow(interactors_string("NOTAGENE", 9606L)), 0L)
  .ia_mock(e, string = 500)
  expect_error(interactors_string("TP53", 9606L), "string-db.org is not available right now")
})

test_that("STRING: seeds STRING renames (a UniProt accession) are mapped back to the seed as typed", {
  e <- new.env()
  ids <- .ia_json(list(list(queryItem = "P04637", preferredName = "TP53")))
  .ia_mock(e, string_ids = ids)
  df <- interactors_string(c("P04637", "MDM2"), 9606L, limit = 5)
  expect_equal(length(e$log), 2L)
  expect_match(e$log[[2]]$url, "get_string_ids")
  expect_equal(e$log[[2]]$body$identifiers, "P04637")                              # only the seed that was not found by name
  expect_setequal(unique(df$seed), c("P04637", "MDM2"))
  expect_setequal(.ia_seed_rows(df, "P04637")$partner, c("SIRT1", "MAPK1", "AURKA", "CSNK2A1", "STUB1"))
})

# ---------------------------------------------------------------- OmniPath

test_that("OmniPath: one GET with the seeds, directions follow the edge and signs the consensus", {
  e <- new.env(); .ia_mock(e)
  df <- interactors_omnipath(c("tp53", "MDM2"), 9606L, datasets = c("omnipath", "collectri"))
  q <- e$log[[1]]$query
  expect_equal(e$log[[1]]$url, "https://omnipathdb.org/interactions")
  expect_equal(q$partners, "TP53,MDM2")                                            # human symbols are upper case
  expect_equal(q$genesymbols, "yes"); expect_equal(q$organisms, 9606L); expect_equal(q$format, "json")
  expect_equal(q$datasets, "omnipath,collectri")
  expect_match(q$fields, "sources")
  expect_true(all(df$seed %in% c("tp53", "MDM2")))                                  # the seeds as typed
  atf3 <- df[df$partner == "ATF3", ]
  expect_equal(nrow(atf3), 2L)
  expect_equal(atf3$sign[atf3$direction == "downstream"], "activation")             # TP53 -> ATF3 (consensus stimulation)
  expect_equal(atf3$sign[atf3$direction == "upstream"], "")                         # ATF3 -> TP53, no consensus
  expect_equal(atf3$score[atf3$direction == "downstream"], 6)                       # six resources
  expect_match(atf3$evidence[atf3$direction == "downstream"], "^HINT, HPRD, Lit-BM-17, SPIKE, SPIKE_LC \\+1$")
  # the edge between the two seeds is kept, once from each side
  expect_setequal(df$direction[df$seed == "tp53" & df$partner == "MDM2"], c("downstream", "upstream"))
  expect_true("upstream" %in% df$direction[df$seed == "MDM2" & df$partner == "TP53"])
  expect_equal(df$sign[df$seed == "MDM2" & df$partner == "TP53" & df$direction == "downstream"], "inhibition")  # MDM2 -| TP53
  expect_true("both" %in% df$sign)
  expect_true(all(df$sign %in% c("", "activation", "inhibition", "both")))
  expect_true(all(df$direction %in% c("upstream", "downstream")))                  # every recorded row is directed
  expect_false(any(toupper(df$seed) == toupper(df$partner)))
  expect_equal(df$score, sort(df$score, decreasing = TRUE))
})

test_that("OmniPath: the direction filter, the partner limit, undirected rows and complexes", {
  e <- new.env(); .ia_mock(e)
  up <- interactors_omnipath(c("TP53", "MDM2"), 9606L, direction = "upstream")
  expect_true(all(up$direction == "upstream"))
  down <- interactors_omnipath(c("TP53", "MDM2"), 9606L, direction = "downstream")
  expect_true(all(down$direction == "downstream"))
  expect_true("ATF3" %in% up$partner && "ATF3" %in% down$partner)
  all <- interactors_omnipath(c("TP53", "MDM2"), 9606L)
  lim <- interactors_omnipath(c("TP53", "MDM2"), 9606L, limit = 3)
  expect_length(unique(lim$partner), 3L)
  best <- tapply(all$score, all$partner, max)
  expect_true(all(unique(lim$partner) %in% names(best)[order(-best, names(best))][1:3]))
  expect_match(attr(lim, "note"), "^OmniPath listed \\d+ partners, and the 3 listed by the most resources are kept\\. Raise \"Most partners\" \\(up to 2,000\\) to keep more\\.$")
  expect_null(attr(all, "note"))

  rows <- list(
    list(source = "P04637", target = "Q00987", source_genesymbol = "TP53", target_genesymbol = "XYZ1", is_directed = FALSE,
         consensus_stimulation = FALSE, consensus_inhibition = FALSE, sources = list("A", "B")),
    list(source = "COMPLEX:P11802_P24385", target = "P04637", source_genesymbol = "CDK4_CCND1", target_genesymbol = "TP53",
         is_directed = TRUE, consensus_stimulation = TRUE, consensus_inhibition = TRUE, sources = list("SIGNOR")))
  .ia_mock(e, omnipath = .ia_json(rows))
  both <- interactors_omnipath("TP53", 9606L)
  expect_equal(both$direction[both$partner == "XYZ1"], "")                          # undirected: kept for "both"
  expect_setequal(both$partner[both$direction == "upstream"], c("CDK4", "CCND1"))   # complex members
  expect_true(all(both$sign[both$direction == "upstream"] == "both"))
  expect_false("XYZ1" %in% interactors_omnipath("TP53", 9606L, direction = "upstream")$partner)
  .ia_mock(e, omnipath = "[]")
  expect_equal(nrow(interactors_omnipath("TP53", 9606L)), 0L)
})

test_that("OmniPath: mouse and rat symbols are sent as typed, other organisms are refused", {
  e <- new.env()
  rows <- list(list(source = "P02340", target = "P23804", source_genesymbol = "Trp53", target_genesymbol = "Mdm2", is_directed = TRUE,
                    consensus_stimulation = TRUE, consensus_inhibition = FALSE, sources = list("SIGNOR", "SPIKE")))
  .ia_mock(e, omnipath = .ia_json(rows))
  df <- interactors_omnipath("trp53", 10090L)
  expect_equal(e$log[[1]]$query$partners, "trp53")
  expect_equal(e$log[[1]]$query$organisms, 10090L)
  expect_equal(df$seed, "trp53"); expect_equal(df$partner, "Mdm2"); expect_equal(df$score, 2)
  expect_error(interactors_omnipath("tp53", 7955L), "OmniPath covers human, mouse and rat.", fixed = TRUE)
  expect_error(interactors_omnipath("TP53", 9606L, datasets = "nope"), "at least one OmniPath dataset")
})

test_that("OmniPath: a seed typed as a UniProt id is not its own partner, also inside complexes", {
  e <- new.env()
  rows <- list(
    list(source = "P04637", target = "P04637", source_genesymbol = "TP53", target_genesymbol = "TP53", is_directed = TRUE,
         consensus_stimulation = TRUE, consensus_inhibition = FALSE, sources = list("A")),
    list(source = "COMPLEX:P04637_Q00987", target = "P04637", source_genesymbol = "TP53_MDM2", target_genesymbol = "TP53",
         is_directed = TRUE, consensus_stimulation = FALSE, consensus_inhibition = TRUE, sources = list("B")),
    list(source = "P04637", target = "P38936", source_genesymbol = "TP53", target_genesymbol = "CDKN1A", is_directed = TRUE,
         consensus_stimulation = TRUE, consensus_inhibition = FALSE, sources = list("C", "D")))
  .ia_mock(e, omnipath = .ia_json(rows))
  df <- interactors_omnipath("P04637", 9606L)
  expect_setequal(df$partner, c("MDM2", "CDKN1A"))
  expect_equal(attr(df, "aliases")[["TP53"]], "P04637")
  r <- interactors_fetch("P04637", "omnipath", 9606L, includeSeeds = TRUE)
  genes <- vapply(r$genes, `[[`, "", "gene")
  expect_false("TP53" %in% genes)
  expect_equal(genes[1], "P04637")                                                  # the seed, added once
})

test_that("OmniPath: mouse partners named only by a UniProt accession are left out with a note", {
  e <- new.env(); .ia_mock(e, omnipath = .ia_text("idb_omnipath_mdm2_mouse.json"))
  df <- interactors_omnipath("Mdm2", 10090L)
  expect_false(any(grepl(UNIPROT_ACCESSION, df$partner)))
  expect_true(all(c("Atm", "Gsk3b", "Rrm2b", "Ar") %in% df$partner))
  expect_equal(attr(df, "note"), "OmniPath left out 5 partners without a gene symbol.")
  lim <- interactors_omnipath("Mdm2", 10090L, limit = 2)
  expect_match(attr(lim, "note"), "^OmniPath left out 5 partners without a gene symbol\\. OmniPath listed 8 partners, and the 2")
  expect_true(all(grepl(UNIPROT_ACCESSION, c("P04637", "A0A087WQP2", "Q9ZZZ9-3", "O15297"))))
  expect_false(any(grepl(UNIPROT_ACCESSION, c("Mdm2", "TP53", "Atm", "CDKN1A", "H2AX"))))
  r <- interactors_fetch("Mdm2", "omnipath", 10090L)
  expect_match(r$note, "OmniPath left out 5 partners without a gene symbol.", fixed = TRUE)
})

# ---------------------------------------------------------------- IntAct

test_that("IntAct: the MIQL query, the MITAB request and the parsing of the recorded answer", {
  expect_equal(intact_miql(c("TP53", "MDM2"), 9606L), "identifier:(TP53 OR MDM2) AND taxidA:9606 AND taxidB:9606")
  expect_equal(intact_miql(c("HLA-A", "my gene", "a\"b c"), 10090L),
               "identifier:(HLA-A OR \"my gene\" OR \"ab c\") AND taxidA:10090 AND taxidB:10090")
  e <- new.env(); .ia_mock(e)
  df <- interactors_intact(c("TP53", "MDM2"), 9606L, minScore = 0, limit = 1000)
  sent <- e$log[[1]]
  expect_equal(sent$url, paste0("https://www.ebi.ac.uk/Tools/webservices/psicquic/intact/webservices/current/search/query/",
                                "identifier%3A%28TP53%20OR%20MDM2%29%20AND%20taxidA%3A9606%20AND%20taxidB%3A9606"))
  expect_equal(sent$query, list(format = "tab25", firstResult = 0, maxResults = 1000L))
  expect_named(df, c("seed", "partner", "score", "direction", "sign", "evidence"))
  # records only about TBRG1 (it lists "p53" among its aliases) are not partners
  expect_false(any(c("SMYD1", "ZMYND19", "KLF11", "DNALI1", "TBRG1") %in% df$partner))
  expect_false(any(toupper(df$seed) == toupper(df$partner)))                        # TP53-TP53 and MDM2-MDM2 skipped
  expect_true("MDM2" %in% .ia_seed_rows(df, "TP53")$partner)                        # the seed pair, once from each side
  expect_true("TP53" %in% .ia_seed_rows(df, "MDM2")$partner)
  expect_equal(df$score[df$seed == "TP53" & df$partner == "MDM2"], 1)
  expect_false(any(c("cdkn1a_human_p53bind", "xiap_mrna") %in% df$partner))       # a DNA probe and an mRNA: not genes Flame can name
  expect_false(any(c("WRAP53", "B4DR80") %in% df$partner))                         # WRAP53 has "p53" among its aliases too
  expect_false(anyDuplicated(paste(df$seed, df$partner)) > 0)
  expect_equal(df$score, sort(df$score, decreasing = TRUE))
  expect_match(df$evidence[df$seed == "TP53" & df$partner == "MDM2"], "x-ray crystallography")
  expect_match(df$evidence[df$seed == "TP53" & df$partner == "MDM2"], "; \\d+ PubMed articles?$")
  expect_null(attr(df, "note"))
  strict <- interactors_intact(c("TP53", "MDM2"), 9606L, minScore = 0.6)
  expect_true(all(strict$score >= 0.6))
  expect_lt(nrow(strict), nrow(df))
})

test_that("IntAct: best MI-score per pair, methods and PubMed count combine over records; seeds match UniProt ids", {
  tp <- "psi-mi:p53_human(display_long)|uniprotkb:TP53(gene name)|psi-mi:TP53(display_short)"
  x1 <- "psi-mi:xx1_human(display_long)|uniprotkb:XX1(gene name)|uniprotkb:p53(gene name synonym)"
  rec <- function(a, b, aa, ab, method, pubs, score)
    paste(a, b, "-", "-", aa, ab, method, "Doe et al.", pubs, "taxid:9606(human)", "taxid:9606(human)", "psi-mi:\"MI:0915\"(physical association)",
          "psi-mi:\"MI:0469\"(IntAct)", "intact:EBI-1", score, sep = "\t")
  text <- paste(
    rec("uniprotkb:P04637", "uniprotkb:Q1", tp, x1, "psi-mi:\"MI:0018\"(two hybrid)", "pubmed:1|imex:IM-1", "intact-miscore:0.40"),
    rec("uniprotkb:Q1", "uniprotkb:P04637-2", x1, tp, "psi-mi:\"MI:0007\"(anti tag coimmunoprecipitation)", "pubmed:2", "intact-miscore:0.70"),
    rec("uniprotkb:Q1", "uniprotkb:P04637", x1, tp, "psi-mi:\"MI:0018\"(two hybrid)", "pubmed:1", "intact-miscore:0.55"),
    rec("uniprotkb:Q1", "uniprotkb:Q2", x1, "uniprotkb:YY2(gene name)", "psi-mi:\"MI:0018\"(two hybrid)", "pubmed:3", "intact-miscore:0.90"),
    rec("uniprotkb:P04637", "uniprotkb:Q9ZZZ9-3", tp, "psi-mi:q9zzz9_human(display_long)", "psi-mi:\"MI:0018\"(two hybrid)", "pubmed:4", "intact-miscore:0.30"),
    sep = "\n")
  expect_equal(intact_parse(text, "TP53", minScore = 0)$partner, c("XX1", "Q9ZZZ9"))   # no gene name: the UniProt accession
  df <- intact_parse(text, c("P04637"), minScore = 0.35)
  expect_equal(nrow(df), 1L)                                                         # XX1-YY2 is a false match on the p53 alias
  expect_equal(df$seed, "P04637"); expect_equal(df$partner, "XX1"); expect_equal(df$score, 0.7)
  expect_equal(df$evidence, "two hybrid, anti tag coimmunoprecipitation; 2 PubMed articles")
  expect_equal(nrow(intact_parse(text, "TP53", minScore = 0.71)), 0L)
  expect_equal(nrow(intact_parse("", "TP53")), 0L)
  expect_match(attr(intact_parse(text, "TP53", limit = 5), "note"), "Raise the number of records")
  expect_null(attr(intact_parse(text, "TP53", limit = 6), "note"))
})

test_that("IntAct: only genes and proteins are partners; gene records count for their gene; seeds never list themselves", {
  txt0 <- .ia_text("idb_intact_tp53_nonprotein.tsv")
  # gene labels count only when the same name is a protein's gene name elsewhere in the answer
  expect_false("CDKN1A" %in% intact_parse(txt0, c("TP53", "MDM2"), minScore = 0)$partner)
  cdkn1a <- paste("uniprotkb:P38936", "uniprotkb:Q00987", "-", "-", "uniprotkb:CDKN1A(gene name)", "uniprotkb:MDM2(gene name)",
                  "psi-mi:\"MI:0018\"(two hybrid)", "Doe et al.", "pubmed:2", "taxid:9606", "taxid:9606", "-", "-", "intact:EBI-3", "intact-miscore:0.1", sep = "\t")
  txt <- paste(txt0, cdkn1a, sep = "\n")
  df <- intact_parse(txt, c("TP53", "MDM2"), minScore = 0)
  expect_setequal(.ia_seed_rows(df, "TP53")$partner, c("CDKN1A", "MDM2"))          # cdkn1a_human_gene and mdm2_human_gene
  expect_equal(df$score[df$seed == "TP53" & df$partner == "CDKN1A"], 0.93)
  expect_equal(sort(.ia_seed_rows(df, "MDM2")$partner), c("CDKN1A", "TP53"))      # the mdm2 gene record counts for the seed MDM2
  junk <- c("cdkn1a_human_gene", "mdm2_human_gene", "ccsb isoform id: ndn_2", "ehd27213144", "hsa-mir-125a",
            "rl10_rl10l_human", "hsa-mir-222-3p", "EBI-25865403", "ENSG00000208008")
  expect_false(any(tolower(df$partner) %in% tolower(junk)))
  # a seed typed as a UniProt id: the TP53 homodimer does not list TP53
  up <- intact_parse(txt, "P04637", minScore = 0)
  expect_setequal(up$partner, c("CDKN1A", "MDM2"))
  expect_equal(attr(up, "aliases")[["TP53"]], "P04637")
  iso <- paste("uniprotkb:P04637", "uniprotkb:P04637-2", "-", "-", "psi-mi:p53_human(display_long)|uniprotkb:TP53(gene name)",
               "psi-mi:p53_human(display_long)", "psi-mi:\"MI:0018\"(two hybrid)", "Doe et al.", "pubmed:1", "taxid:9606", "taxid:9606",
               "-", "-", "intact:EBI-1", "intact-miscore:0.9", sep = "\t")
  expect_equal(nrow(intact_parse(iso, "P04637", minScore = 0)), 0L)                 # an isoform of the seed is the seed
  # merge: P04637 and MDM2 give one TP53 row (a partner of MDM2), never a second entry for the seed
  e <- new.env(); .ia_mock(e, intact = txt)
  r <- interactors_fetch(c("P04637", "MDM2"), "intact", 9606L, params = list(intact = list(minScore = 0)), includeSeeds = TRUE)
  genes <- vapply(r$genes, `[[`, "", "gene")
  expect_equal(sum(genes == "TP53"), 1L); expect_false("P04637" %in% genes)
  expect_equal(r$genes[[which(genes == "TP53")]]$note, "with MDM2 (0.64)")
  expect_false(any(vapply(r$interactions, function(x) x$seed == "P04637" && x$partner == "TP53", TRUE)))
})

test_that("IntAct: gene records are credited by organism, other labels are dropped", {
  expect_equal(.mitab_gene_label("cdkn1a_human_gene", 9606L), "CDKN1A")
  expect_equal(.mitab_gene_label("trp53_mouse_gene", 10090L), "Trp53")
  expect_equal(.mitab_gene_label("MDM2_rat_gene", 10116L), "Mdm2")
  expect_true(is.na(.mitab_gene_label("trp53_mouse_gene", 9606L)))                 # a label of another organism
  expect_true(is.na(.mitab_gene_label("cdc28_yeast_gene", 4932L)))
  expect_true(is.na(.mitab_gene_label("cdkn1a_human_p53bind", 9606L)))
  expect_true(is.na(.mitab_gene_label("xiap_mrna", 9606L)))
  expect_true(is.na(.mitab_gene_label(NA_character_, 9606L)))
  mdm2 <- paste("uniprotkb:P23804", "uniprotkb:P23804", "-", "-", "uniprotkb:Mdm2(gene name)", "uniprotkb:Mdm2(gene name)",
                "psi-mi:\"MI:0018\"(two hybrid)", "Doe et al.", "pubmed:3", "taxid:10090", "taxid:10090", "-", "-", "intact:EBI-4", "intact-miscore:0.3", sep = "\t")
  rec <- paste("uniprotkb:P02340", "ensembl:ENSMUSG00000020184", "-", "-", "uniprotkb:Trp53(gene name)",
               "psi-mi:mdm2_mouse_gene(display_short)|psi-mi:ENSMUSG00000020184(display_long)", "psi-mi:\"MI:0405\"(competition binding)",
               "Doe et al.", "pubmed:1", "taxid:10090", "taxid:10090", "-", "-", "intact:EBI-2", "intact-miscore:0.6", sep = "\t")
  expect_equal(nrow(intact_parse(rec, "Trp53", minScore = 0, taxid = 10090L)), 0L)   # Mdm2 is not a protein in this answer
  expect_equal(intact_parse(paste(rec, mdm2, sep = "\n"), "Trp53", minScore = 0, taxid = 10090L)$partner, "Mdm2")
  expect_equal(nrow(intact_parse(rec, "Trp53", minScore = 0, taxid = 9606L)), 0L)
})

test_that("IntAct: a full page of records adds a note; service failures are reported", {
  e <- new.env()
  page <- paste(rep(strsplit(.ia_text("idb_intact_tp53_mdm2.tsv"), "\n")[[1]], length.out = 50), collapse = "\n")
  .ia_mock(e, intact = page)
  df <- interactors_intact(c("TP53", "MDM2"), 9606L, limit = 10)                     # raised to the minimum of 50 records
  expect_equal(e$log[[1]]$query$maxResults, 50L)
  expect_match(attr(df, "note"), "more than 50 records")
  .ia_mock(e, intact = 500)
  expect_error(interactors_intact("TP53", 9606L), "ebi.ac.uk is not available right now")
})

# ---------------------------------------------------------------- Merge

test_that("one database: genes ranked by its score, seeds only when another seed lists them", {
  e <- new.env(); .ia_mock(e)
  r <- interactors_fetch("TP53 MDM2", "string", 9606L, params = list(string = list(limit = 5)))
  expect_equal(r$valueLabel, "STRING score"); expect_equal(r$source, "STRING"); expect_true(r$ranked)
  expect_null(r$defaultTop); expect_null(r$link)
  expect_equal(r$term, "Interactors of TP53, MDM2")
  expect_match(r$citation, "^STRING: Szklarczyk D et al\\. \\(2025\\) Nucleic Acids Res 53")
  genes <- vapply(r$genes, `[[`, "", "gene")
  expect_false(anyDuplicated(genes) > 0)
  expect_length(genes, 10L); expect_equal(r$total, 10L)
  expect_true("TP53" %in% genes)                                                     # a partner of MDM2
  expect_false("MDM2" %in% genes)                                                    # not a partner of TP53 in this answer
  g <- r$genes[[which(genes == "EP300")]]
  expect_equal(g$value, 0.999); expect_equal(g$from, list("STRING")); expect_equal(g$note, "with MDM2 (0.999)")
  expect_equal(r$seedsFound, list("TP53", "MDM2")); expect_equal(r$seedsMissing, list())
  expect_length(r$interactions, 10L)
  expect_named(r$interactions[[1]], c("seed", "partner", "database", "score", "direction", "sign", "evidence"))
  expect_match(r$note, "reached the limit of 5 partners per gene")   # the fixture has 5 partners per seed, the limit asked
  # include the seeds: MDM2 is added at the top as a seed gene, TP53 keeps its place as a partner
  r2 <- interactors_fetch(c("TP53", "MDM2"), "string", 9606L, includeSeeds = TRUE)
  genes2 <- vapply(r2$genes, `[[`, "", "gene")
  expect_equal(genes2[1], "MDM2"); expect_equal(sum(genes2 == "TP53"), 1L)
  expect_null(r2$genes[[1]]$value); expect_equal(r2$genes[[1]]$note, "seed gene")
})

test_that("several databases: ranked by the number of databases, then seeds, with sources and arrows in the note", {
  e <- new.env(); .ia_mock(e)
  r <- interactors_fetch(c("TP53", "MDM2", "NOTAGENE"), c("intact", "string", "omnipath"), 9606L,
                         params = list(intact = list(minScore = 0.45)))
  expect_equal(r$source, "STRING, OmniPath, IntAct")                                 # fixed order
  expect_equal(r$valueLabel, "databases")
  expect_equal(r$term, "Interactors of TP53, MDM2, NOTAGENE")
  expect_match(r$citation, "STRING: .*OmniPath: Türei D et al\\. \\(2026\\).*IntAct: del Toro N et al\\. \\(2022\\)")
  expect_equal(r$seedsMissing, list("NOTAGENE"))
  genes <- vapply(r$genes, `[[`, "", "gene")
  expect_false(anyDuplicated(genes) > 0)
  v <- vapply(r$genes, function(g) g$value, 0)
  expect_equal(v, sort(v, decreasing = TRUE))
  expect_true(all(vapply(r$genes, function(g) length(g$from) == g$value, TRUE)))
  tp53 <- r$genes[[which(genes == "TP53")]]                                         # listed by all three for MDM2
  expect_equal(unlist(tp53$from), c("STRING", "OmniPath", "IntAct"))
  expect_equal(tp53$value, 3L)
  expect_match(tp53$note, "^with MDM2 ↔ \\(")                                   # MDM2 acts on TP53 and the reverse
  expect_equal(genes[1], "TP53")
  usp7 <- r$genes[[which(genes == "USP7")]]
  expect_match(usp7$note, "TP53") ; expect_match(usp7$note, "MDM2")
  atf3 <- r$genes[[which(genes == "ATF3")]]
  expect_equal(atf3$note, "with TP53 ↔ (activation, 6)")
  dbs <- vapply(r$interactions, `[[`, "", "database")
  expect_setequal(unique(dbs), c("STRING", "OmniPath", "IntAct"))
  # within the same number of databases, partners of more seeds come first
  two <- r$genes[v == 2]
  ns <- vapply(two, function(g) length(gregexpr("(TP53|MDM2)", g$note)[[1]]), 0L)
  expect_equal(ns, sort(ns, decreasing = TRUE))
  js <- jsonlite::fromJSON(jsonlite::toJSON(r, auto_unbox = TRUE, null = "null", na = "null"), simplifyVector = FALSE)
  expect_equal(js$genes[[1]]$from, list("STRING", "OmniPath", "IntAct"))
  expect_true(is.list(js$interactions) && length(js$interactions) == length(r$interactions))
})

test_that("one database failing keeps the others with a note; all failing is an error", {
  e <- new.env(); .ia_mock(e, intact = 500)
  r <- interactors_fetch(c("TP53", "MDM2"), c("string", "intact"), 9606L)
  expect_equal(r$source, "STRING"); expect_equal(r$valueLabel, "STRING score")
  expect_match(r$note, "^IntAct did not answer: ebi.ac.uk is not available right now")
  expect_true(all(vapply(r$genes, function(g) identical(g$from, list("STRING")), TRUE)))
  # an organism OmniPath does not cover is reported the same way
  r2 <- interactors_fetch("TP53", c("string", "omnipath"), 7955L)
  expect_match(r2$note, "OmniPath did not answer: OmniPath covers human, mouse and rat.", fixed = TRUE)
  .ia_mock(e, string = 500, intact = 502)
  expect_error(interactors_fetch("TP53", c("string", "intact"), 9606L),
               "STRING did not answer: string-db.org is not available.*IntAct did not answer: ebi.ac.uk is not available")
  expect_error(interactors_fetch("TP53", "omnipath", 7955L), "^OmniPath covers human, mouse and rat\\.$")
})

test_that("input checks: seeds, databases and empty answers", {
  expect_error(interactors_fetch("  ,; ", "string"), "Enter at least one seed gene")
  expect_error(interactors_fetch(paste0("G", 1:201), "string"), "at most 200 seed genes \\(you gave 201\\)")
  expect_error(interactors_fetch("TP53", c("string", "biogrid")), "Unknown interaction database: biogrid")
  expect_error(interactors_fetch("TP53", character()), "at least one interaction database")
  e <- new.env(); .ia_mock(e, string = 404)
  r <- interactors_fetch("NOTAGENE", "string")
  expect_equal(r$genes, list()); expect_equal(r$total, 0L)
  expect_equal(r$seedsMissing, list("NOTAGENE")); expect_equal(r$interactions, list())
  expect_match(r$note, "No interactions were found for NOTAGENE")
  r2 <- interactors_fetch("NOTAGENE", "string", includeSeeds = TRUE)
  expect_equal(r2$genes[[1]]$gene, "NOTAGENE"); expect_equal(r2$genes[[1]]$note, "seed gene (no partners found)")
  long <- interactors_fetch(paste0("GENE", 1:5), "string")
  expect_equal(long$term, "Interactors of GENE1 +4")
})

test_that("STRING: seeds that reach the partner limit are named in a note", {
  rows <- lapply(1:3, function(i) list(preferredName_A = "TP53", preferredName_B = paste0("G", i), score = 0.9, escore = 0.9))
  testthat::local_mocked_bindings(.string_call = function(url, form) rows)
  df <- interactors_string("TP53", 9606L, score = 0.4, limit = 3L)
  expect_match(attr(df, "note"), "TP53 reached the limit of 3 partners per gene")
  expect_null(attr(interactors_string("TP53", 9606L, score = 0.4, limit = 10L), "note"))
})
