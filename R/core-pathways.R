# =============================================================================
# FLAME core: links from enriched terms to pathway databases
# =============================================================================
# KEGG: the organism-specific map with the user's genes coloured, built with
#   KEGG's Map Coloring URL (show_pathway?map=...&multi_query=...). Gene IDs are
#   mapped symbol -> NCBI Gene (g:Convert) -> KEGG gene ID (KEGG REST /conv).
#   Ranked lists colour genes by the sign of their score.
# Reactome: Pathway Browser with the user's genes flagged (FLG).
# WikiPathways, Gene Ontology (QuickGO/AmiGO), HPO: term pages.
# Every term also gets searches in the other pathway databases by name.
# The second half of this file is the input card "From a pathway or GO term"
# (pathway_search, pathway_genes, gocam_models_for_term).
# =============================================================================

KEGG_REST <- "https://rest.kegg.jp"
KEGG_ORG <- c(
  "9606" = "hsa", "10090" = "mmu", "10116" = "rno", "7955" = "dre", "7227" = "dme", "6239" = "cel",
  "4932" = "sce", "559292" = "sce", "9031" = "gga", "9913" = "bta", "9823" = "ssc", "9615" = "cfa",
  "3702" = "ath", "9544" = "mcc", "9598" = "ptr", "8364" = "xtr", "9796" = "ecb", "9685" = "fca",
  "9940" = "oas", "511145" = "eco", "83333" = "eco", "284812" = "spo", "83332" = "mtu", "39947" = "osa",
  "4577" = "zma", "7460" = "ame", "13616" = "mdo", "9258" = "oaa"
)
KEGG_MAX_GENES <- 400L      # genes coloured on one map (the map's address holds them all)
REACTOME_MAX_FLAGS <- 100L  # genes flagged in the Reactome pathway browser
.kegg_cache <- new.env()

.pl <- function(label, url, group) list(label = label, url = url, group = group)
.enc <- function(x) utils::URLencode(as.character(x), reserved = TRUE)

#' KEGG pathway number (5 digits) from any tool's term ID, or NA
kegg_map_number <- function(termId) {
  m <- regmatches(termId, regexpr("(?<![0-9])[0-9]{5}(?![0-9])", termId, perl = TRUE))
  if (length(m)) m else NA_character_
}

#' Reactome stable ID (R-HSA-123) from a term ID, or NA
reactome_stable_id <- function(termId) {
  m <- regmatches(termId, regexpr("R-[A-Z]{3}-[0-9]+", termId))
  if (length(m)) return(m)
  m <- regmatches(termId, regexpr("(?<![A-Z])[A-Z]{3}-[0-9]{3,}", termId, perl = TRUE))
  if (length(m)) paste0("R-", m) else NA_character_
}

wikipathways_id <- function(termId) {
  m <- regmatches(termId, regexpr("WP[0-9]+", termId))
  if (length(m)) m else NA_character_
}

#' Map gene symbols / IDs to KEGG gene IDs (org:id). Returns a named character
#' vector (names = input IDs). Network calls are cached per organism and gene set.
kegg_gene_ids <- function(genes, taxid) {
  org <- KEGG_ORG[[as.character(taxid)]] %||% NA_character_
  genes <- unique(genes[nzchar(genes)])
  if (is.na(org) || !length(genes)) return(character(0))
  key <- paste(org, paste(sort(genes), collapse = ","))
  if (!is.null(.kegg_cache[[key]])) return(.kegg_cache[[key]])
  short <- ORGANISMS$short_name[ORGANISMS$taxid == taxid][1]
  # Plain numbers are Entrez Gene IDs (a list of Entrez IDs): g:Profiler needs numeric_ns for them.
  ns <- if (any(grepl("^[0-9]+$", genes))) "ENTREZGENE_ACC" else ""
  conv <- tryCatch(gconvert_entrez(genes, organism = short, numeric_ns = ns, mthreshold = 1, filter_na = TRUE),
                   error = function(e) NULL)
  if (is.null(conv) || !nrow(conv)) return(character(0))
  entrez <- stats::setNames(as.character(conv$target), conv$input)
  entrez <- entrez[grepl("^[0-9]+$", entrez)]
  out <- character(0)
  ids <- unique(entrez)
  for (b in split(ids, ceiling(seq_along(ids) / 100))) {
    resp <- tryCatch(httr::GET(paste0(KEGG_REST, "/conv/", org, "/", paste0("ncbi-geneid:", b, collapse = "+")), httr::timeout(30)),
                     error = function(e) NULL)
    if (is.null(resp) || httr::status_code(resp) != 200) next
    lines <- strsplit(rawToChar(httr::content(resp, "raw")), "\n")[[1]]
    parts <- strsplit(lines[nzchar(lines)], "\t")
    from <- sub("^ncbi-geneid:", "", vapply(parts, `[`, "", 1))
    to <- vapply(parts, function(p) p[2] %||% NA_character_, "")
    out <- c(out, stats::setNames(to, from))
  }
  res <- stats::setNames(out[entrez], names(entrez))
  res <- res[!is.na(res) & grepl("^[a-z]{2,5}:[A-Za-z0-9_.-]+$", res)]
  if (length(ls(.kegg_cache)) > 200) rm(list = ls(.kegg_cache), envir = .kegg_cache)
  .kegg_cache[[key]] <- res
  res
}

#' KEGG map URL with genes coloured. `scores` (named by gene) colours by sign.
kegg_colored_url <- function(mapNumber, taxid, keggIds, scores = NULL) {
  org <- KEGG_ORG[[as.character(taxid)]]
  keggIds <- utils::head(keggIds, KEGG_MAX_GENES)
  colour <- function(g) {
    s <- if (!is.null(scores)) scores[[g]] %||% NA else NA
    if (is.na(s)) "#ff0000,black" else if (s > 0) "#ff0000,black" else if (s < 0) "#2563eb,white" else "#d4d4d8,black"
  }
  lines <- vapply(names(keggIds), function(g) paste(keggIds[[g]], colour(g)), "")
  paste0("https://www.kegg.jp/kegg-bin/show_pathway?map=", org, mapNumber,
         "&multi_query=", .enc(paste(unique(lines), collapse = "\r\n")))
}

# The user's genes that can go into a map's address, all of them (maps take the first KEGG_MAX_GENES).
.map_genes <- function(genes) unique(genes[grepl("^[A-Za-z0-9._:-]+$", genes)])

# Note for a map that cannot take every gene, or NULL.
.map_cap_note <- function(total, shown, map = "KEGG map") {
  if (total <= shown) return(NULL)
  n <- function(x) format(x, big.mark = ",")
  sprintf("The %s shows the first %s of %s genes; the other %s are not coloured on it.", map, n(shown), n(total), n(total - shown))
}

#' All pathway / ontology links for one enriched term.
#' term: list(id, source, name); genes: the user's genes in the term;
#' scores: optional named numeric (ranked lists).
pathway_links <- function(term, genes, taxid, scores = NULL) {
  id <- as.character(term$id); src <- toupper(as.character(term$source)); name <- as.character(term$name)
  every <- .map_genes(genes)
  genes <- utils::head(every, KEGG_MAX_GENES)
  links <- list(); notes <- character(0)
  org <- KEGG_ORG[[as.character(taxid)]] %||% NA_character_
  num <- if (grepl("KEGG", src) || grepl("^(KEGG:|path:|map|[a-z]{2,4})[0-9]{5}$", id)) kegg_map_number(id) else NA_character_
  if (!is.na(num)) {
    if (!is.na(org)) {
      kid <- kegg_gene_ids(genes, taxid)
      if (length(kid)) {
        links[[length(links) + 1]] <- .pl(sprintf(if (is.null(scores)) "KEGG map with your %d genes highlighted in red" else "KEGG map with your %d genes coloured by score", length(kid)),
                                           kegg_colored_url(num, taxid, kid, scores), "Pathway maps")
        notes <- c(notes, if (!is.null(scores)) "KEGG colours: red = positive score, blue = negative score, grey = zero." else "Your genes are highlighted in red on the KEGG map.")
        if (length(kid) < length(genes)) notes <- c(notes, sprintf("%d of %d genes have no KEGG entry.", length(genes) - length(kid), length(genes)))
        notes <- c(notes, .map_cap_note(length(every), length(genes)))
      } else notes <- c(notes, "None of the genes could be mapped to KEGG; the map opens uncoloured.")
      links[[length(links) + 1]] <- .pl("KEGG map (this organism)", paste0("https://www.kegg.jp/pathway/", org, num), "Pathway maps")
    }
    links[[length(links) + 1]] <- .pl("KEGG reference map and entry", paste0("https://www.kegg.jp/entry/map", num), "Pathway maps")
  }
  rid <- if (grepl("REAC", src) || grepl("R-[A-Z]{3}-[0-9]+", id)) reactome_stable_id(id) else NA_character_
  if (!is.na(rid)) {
    flg <- if (length(genes)) paste0("&FLG=", .enc(paste(utils::head(genes, REACTOME_MAX_FLAGS), collapse = ","))) else ""
    if (length(every) > REACTOME_MAX_FLAGS)
      notes <- c(notes, sprintf("The Reactome pathway browser flags the first %d of %s genes.", REACTOME_MAX_FLAGS, format(length(every), big.mark = ",")))
    links[[length(links) + 1]] <- .pl(sprintf("Reactome pathway browser%s", if (length(genes)) " with your genes flagged" else ""),
                                       paste0("https://reactome.org/PathwayBrowser/#/", rid, flg), "Pathway maps")
    links[[length(links) + 1]] <- .pl("Reactome pathway page", paste0("https://reactome.org/content/detail/", rid), "Pathway maps")
  }
  wp <- if (grepl("WP", src) || grepl("^WP:?WP[0-9]+$|^WP[0-9]+$", id)) wikipathways_id(id) else NA_character_
  if (!is.na(wp)) links[[length(links) + 1]] <- .pl("WikiPathways diagram", paste0("https://www.wikipathways.org/pathways/", wp), "Pathway maps")
  go <- regmatches(id, regexpr("GO:[0-9]{7}", id))
  if (length(go)) {
    links[[length(links) + 1]] <- .pl("QuickGO term", paste0("https://www.ebi.ac.uk/QuickGO/term/", go), "Ontologies")
    links[[length(links) + 1]] <- .pl("AmiGO term", paste0("https://amigo.geneontology.org/amigo/term/", go), "Ontologies")
  }
  hp <- regmatches(id, regexpr("HP:[0-9]{7}", id))
  if (length(hp)) links[[length(links) + 1]] <- .pl("Human Phenotype Ontology", paste0("https://hpo.jax.org/browse/term/", hp), "Ontologies")
  # Find the same biology elsewhere.
  q <- .enc(gsub("\\s+", " ", substr(name, 1, 120)))
  links <- c(links, list(
    .pl("Search KEGG pathways", paste0("https://www.kegg.jp/kegg-bin/search_pathway_text?map=", if (is.na(org)) "map" else org, "&keyword=", q, "&mode=1"), "Search other databases"),
    .pl("Search Reactome", paste0("https://reactome.org/content/query?q=", q), "Search other databases"),
    .pl("Search WikiPathways", paste0("https://www.wikipathways.org/search.html?query=", q), "Search other databases"),
    .pl("Search Pathway Commons", paste0("https://apps.pathwaycommons.org/search?type=Pathway&q=", q), "Search other databases")
  ))
  list(links = links, notes = as.list(notes))
}

# Comparison maps: colours of the genes found by only one run (run 1, 2, ... of those that found the term),
# and of genes found by every run (red) or by some of them (pink, with three runs or more).
KEGG_RUN_COLOURS <- c("#2563eb,white", "#f59e0b,black", "#16a34a,white", "#9333ea,white", "#0891b2,white",
                      "#a16207,white", "#db2777,white", "#4b5563,white", "#65a30d,black", "#7c2d12,white")
KEGG_COLOUR_NAMES <- c("blue", "orange", "green", "purple", "teal", "brown", "magenta", "grey", "lime", "dark red")
KEGG_SHARED_COLOUR <- "#ff0000,black"
KEGG_SOME_COLOUR <- "#f9a8d4,black"

#' KEGG map URL with each gene coloured by the runs that found it.
#' keggIds: named by gene; runsOf: named list gene -> indices of the runs that found it; nRuns: runs that found the term.
kegg_compare_url <- function(mapNumber, taxid, keggIds, runsOf, nRuns) {
  org <- KEGG_ORG[[as.character(taxid)]]
  keggIds <- utils::head(keggIds, KEGG_MAX_GENES)
  # Runs can name one gene differently (CDK1, ENSG00000170312): a KEGG ID counts for every run that found any of its names.
  colour <- function(id) {
    r <- unique(unlist(runsOf[names(keggIds)[keggIds == id]]))
    if (length(r) >= nRuns) KEGG_SHARED_COLOUR else if (length(r) == 1) KEGG_RUN_COLOURS[(r - 1) %% length(KEGG_RUN_COLOURS) + 1] else KEGG_SOME_COLOUR
  }
  lines <- vapply(unique(unname(keggIds)), function(id) paste(id, colour(id)), "")
  paste0("https://www.kegg.jp/kegg-bin/show_pathway?map=", org, mapNumber,
         "&multi_query=", .enc(paste(lines, collapse = "\r\n")))
}

#' Pathway links for a term of a comparison of runs.
#' term: list(id, source, name); runs: one entry per run that found the term, list(label, taxid, genes, scores).
#' KEGG terms get one map with the genes of all these runs, coloured by the runs that found each gene, then one map
#' per run as in the run's own results (genes in red, or coloured by score for ranked lists).
#' The other links (Reactome, GO, searches) are those of the genes found by any of the runs.
comparison_pathway_links <- function(term, runs) {
  if (!length(runs)) return(list(links = list(), notes = list()))
  taxid <- runs[[1]]$taxid
  same <- vapply(runs, function(r) identical(as.character(r$taxid), as.character(taxid)), TRUE)
  union <- unique(unlist(lapply(runs[same], `[[`, "genes")))
  base <- pathway_links(term, union, taxid)
  id <- as.character(term$id); src <- toupper(as.character(term$source))
  org <- KEGG_ORG[[as.character(taxid)]] %||% NA_character_
  num <- if (grepl("KEGG", src) || grepl("^(KEGG:|path:|map|[a-z]{2,4})[0-9]{5}$", id)) kegg_map_number(id) else NA_character_
  if (is.na(num) || is.na(org)) return(base)
  # The map of the union: replaced by the map coloured by run.
  links <- Filter(function(l) !grepl("highlighted|coloured by score", l$label), base$links)
  notes <- character(0)
  sel <- runs[same]
  # The same genes as pathway_links() maps above, so KEGG is asked once (kegg_gene_ids caches by gene set).
  every <- .map_genes(union)
  all <- utils::head(every, KEGG_MAX_GENES)
  genes <- lapply(sel, function(r) intersect(r$genes, all))
  kid <- kegg_gene_ids(all, taxid)
  perRun <- list()
  if (length(kid)) {
    runsOf <- lapply(stats::setNames(names(kid), names(kid)), function(g) which(vapply(genes, function(x) g %in% x, TRUE)))
    n <- length(sel)
    labels <- vapply(sel, function(r) as.character(r$label), "")
    if (n == 1) {
      # Found by one run only: its own map, as in its results.
      combined <- .pl(sprintf("KEGG map with the %d genes of %s %s", length(kid), labels[1], if (is.null(sel[[1]]$scores)) "highlighted in red" else "coloured by score"),
                      kegg_colored_url(num, taxid, kid, sel[[1]]$scores), "Pathway maps")
      notes <- c(notes, sprintf("Only %s found this term. %s", labels[1],
                                if (is.null(sel[[1]]$scores)) "Its genes are highlighted in red on the KEGG map." else "KEGG colours: red = positive score, blue = negative score, grey = zero."))
    } else {
      combined <- .pl(sprintf("KEGG map with the genes of the %d runs, coloured by run", n),
                      kegg_compare_url(num, taxid, kid, runsOf, n), "Pathway maps")
      legend <- c(sprintf("red = found by %s", if (n == 2) "both runs" else sprintf("all %d runs", n)),
                  vapply(seq_len(n), function(i) sprintf("%s = only %s", KEGG_COLOUR_NAMES[(i - 1) %% length(KEGG_COLOUR_NAMES) + 1], labels[i]), ""),
                  if (n > 2) "pink = found by some of the runs")
      notes <- c(notes, paste0("KEGG colours: ", paste(legend, collapse = "; "), "."))
    }
    if (length(kid) < length(all)) notes <- c(notes, sprintf("%d of %d genes have no KEGG entry.", length(all) - length(kid), length(all)))
    notes <- c(notes, .map_cap_note(length(every), length(all), if (n > 1) "KEGG maps" else "KEGG map"))
    if (n > 1) for (i in seq_along(sel)) {
      k <- kid[intersect(names(kid), genes[[i]])]
      if (!length(k)) next
      perRun[[length(perRun) + 1]] <- .pl(sprintf("KEGG map: the %d genes of %s%s", length(k), labels[i], if (is.null(sel[[i]]$scores)) "" else ", coloured by score"),
                                          kegg_colored_url(num, taxid, k, sel[[i]]$scores), "KEGG map of each run")
    }
    if (n > 1 && any(!vapply(sel, function(r) is.null(r$scores), TRUE))) notes <- c(notes, "Maps of ranked lists: red = positive score, blue = negative score.")
  } else {
    combined <- NULL
    notes <- c(notes, "None of the genes could be mapped to KEGG; the map opens uncoloured.")
  }
  if (!all(same)) notes <- c(notes, sprintf("%d run(s) on another organism are left out of the maps.", sum(!same)))
  first <- which(vapply(links, function(l) identical(l$group, "Pathway maps"), TRUE))[1]
  if (is.na(first)) first <- 1L
  links <- append(links, c(if (!is.null(combined)) list(combined), perRun), after = first - 1L)
  # Notes of pathway_links() about its own KEGG map are replaced by the ones above.
  other <- unlist(base$notes)
  other <- other[!grepl("KEGG", other) & !grepl("genes have no KEGG entry", other)]
  list(links = links, notes = as.list(c(notes, other)))
}

# =============================================================================
# Input card "From a pathway or GO term": gene lists from a pathway, a network
# or a GO term (live APIs only, through .idb_http in R/core-idb.R)
# =============================================================================
#   * Reactome       proteins of a pathway or reaction (ContentService)
#   * NDEx           nodes of a published network, ranked by links (v2 search, v3 CX2)
#   * Gene Ontology  genes annotated to a GO term (QuickGO annotation download)
#   * GO-CAM         gene products of a curated causal model (GO API)
# Every function returns plain lists so the API serialises them as JSON arrays.
# =============================================================================

REACTOME_CS <- "https://reactome.org/ContentService"
NDEX_API <- "https://www.ndexbio.org"
QUICKGO_API <- "https://www.ebi.ac.uk/QuickGO/services"
GO_API <- "https://api.geneontology.org/api"

#' Species Reactome covers, by NCBI taxid (yeast under both 4932 and S288C 559292, fission yeast under Flame's
#' 284812 and the species 4896). The first taxid of a species is the one a pathway's species maps back to.
REACTOME_SPECIES <- c(
  "9606" = "Homo sapiens", "10090" = "Mus musculus", "10116" = "Rattus norvegicus", "7955" = "Danio rerio",
  "7227" = "Drosophila melanogaster", "6239" = "Caenorhabditis elegans", "4932" = "Saccharomyces cerevisiae",
  "559292" = "Saccharomyces cerevisiae", "9031" = "Gallus gallus", "9823" = "Sus scrofa", "9913" = "Bos taurus",
  "9615" = "Canis familiaris", "8364" = "Xenopus tropicalis", "44689" = "Dictyostelium discoideum",
  "36329" = "Plasmodium falciparum", "284812" = "Schizosaccharomyces pombe", "4896" = "Schizosaccharomyces pombe"
)
#' GO-CAM species codes in gene product names ("NEDD4 Hsap") to NCBI taxids.
GOCAM_SPECIES <- c(Hsap = 9606L, Mmus = 10090L, Rnor = 10116L, Drer = 7955L, Dmel = 7227L, Cele = 6239L,
                   Scer = 4932L, Atha = 3702L, Spom = 284812L, Xtro = 8364L, Ggal = 9031L)
#' UniProt species codes (the end of entry names such as CASP9_HUMAN) of the Reactome species, as regular expressions.
#' Reactome proteins whose entry name has another code (VEMP_SARS2) belong to another organism, such as a virus.
REACTOME_UNIPROT_CODE <- c(
  "Homo sapiens" = "^HUMAN$", "Mus musculus" = "^MOUSE$", "Rattus norvegicus" = "^RAT$", "Danio rerio" = "^DANRE$",
  "Drosophila melanogaster" = "^DROME$", "Caenorhabditis elegans" = "^CAEEL$", "Saccharomyces cerevisiae" = "^YEAST$",
  "Gallus gallus" = "^CHICK$", "Sus scrofa" = "^PIG$", "Bos taurus" = "^BOVIN$", "Canis familiaris" = "^CANLF$",
  "Xenopus tropicalis" = "^XENTR$", "Dictyostelium discoideum" = "^DICDI$", "Plasmodium falciparum" = "^PLAF",
  "Schizosaccharomyces pombe" = "^SCHPO$"
)
NDEX_MAX_NODES <- 20000L
NDEX_MAX_EDGES <- 500000L
# QuickGO's largest download (it answers HTTP 400 above it). Flame first asks how many annotations match and reads all
# of them up to this number.
QUICKGO_MAX_ROWS <- 2000000L
# Species whose GO genes come from reviewed (Swiss-Prot) proteins only: they are well covered there, and unreviewed
# entries would add names that are not gene symbols. Other species also use unreviewed (TrEMBL) entries, since most of
# their curated annotations are on those.
GO_REVIEWED_ONLY_TAXA <- c(9606L, 10090L, 10116L)
# Every GO evidence code except IEA maps to an ECO term under "evidence used in manual assertion" (ECO:0000352);
# IEA maps under "evidence used in automatic assertion" (ECO:0000501). So manual evidence is asked from QuickGO by ECO term.
GO_MANUAL_ECO <- "ECO:0000352"
GO_EXPERIMENTAL_CODES <- "EXP,IDA,IPI,IMP,IGI,IEP,HTP,HDA,HMP,HGI,HEP"
# QuickGO filters evidence by ECO terms (its goEvidence parameter is ignored): experimental evidence used in a
# manual assertion (EXP, IDA, IPI, IMP, IGI, IEP) and high-throughput evidence (HTP, HDA, HMP, HGI, HEP), with their child terms.
GO_EXPERIMENTAL_ECO <- "ECO:0000269,ECO:0006056"
# Child terms are followed along these relations only: QuickGO's default also follows "regulates", which adds regulators.
GO_CHILD_RELATIONS <- "is_a,part_of,occurs_in"
# Lists of up to this many genes open with all genes selected (GenePicker's top N).
PATHWAY_DEFAULT_ALL <- 2000L
PATHWAY_CITATIONS <- list(
  reactome = "Reactome pathway knowledgebase (Ragueneau E et al. (2026) Nucleic Acids Res 54:D673–D681).",
  ndex = "Network from the NDEx network repository (Pillich RT et al. (2021) Curr Protoc 1:e258).",
  go = paste("Gene Ontology annotations (Gene Ontology Consortium (2026) Nucleic Acids Res 54:D1779–D1792),",
             "read with QuickGO (Binns D et al. (2009) Bioinformatics 25:3045–3046)."),
  gocam = "GO-CAM causal activity model of the Gene Ontology (Thomas PD et al. (2019) Nat Genet 51:1429–1433)."
)

.pw_enc <- function(x) utils::URLencode(as.character(x), reserved = TRUE)
.pw_str <- function(x) { x <- unlist(x); if (length(x) && !is.na(x[1])) as.character(x[1]) else "" }
.pw_short <- function(x, max = 70L) idb_plain(x, max)
.pw_count <- function(n) format(as.numeric(n), big.mark = ",", scientific = FALSE, trim = TRUE)
.pw_order <- function(x) order(toupper(x), x, method = "radix")   # locale independent

#' Reactome species name for a taxid, or a plain error.
.pw_reactome_species <- function(taxid) {
  sp <- REACTOME_SPECIES[as.character(as.integer(taxid)[1])]
  if (is.na(sp)) stop("Reactome covers human, mouse, rat, zebrafish, fly, worm, yeast, fission yeast, chicken, pig, cow, dog, frog, Dictyostelium and Plasmodium. Choose one of these organisms.", call. = FALSE)
  unname(sp)
}

#' A taxid read from a database, kept only when Flame knows the organism (else the user's taxid), so the list can be saved.
.pw_is_known_taxid <- function(x) {
  known <- tryCatch(as.integer(ORGANISMS$taxid), error = function(e) integer(0))
  !is.na(x) && (!length(known) || x %in% known)
}
.pw_known_taxid <- function(derived, taxid) {
  derived <- suppressWarnings(as.integer(derived)[1])
  if (.pw_is_known_taxid(derived)) derived else as.integer(taxid)
}

#' Organism of a Reactome entry: the given taxid when it is the same species (and Flame knows it), else the table reversed.
.pw_reactome_taxid <- function(speciesName, taxid) {
  taxid <- as.integer(taxid)
  if (!nzchar(speciesName)) return(taxid)
  hit <- names(REACTOME_SPECIES)[REACTOME_SPECIES == speciesName]
  if (!length(hit)) return(taxid)
  if (as.character(taxid) %in% hit && .pw_is_known_taxid(taxid)) return(taxid)
  .pw_known_taxid(hit[1], taxid)
}

#' Which Reactome reference gene products belong to another organism than the pathway's: their UniProt entry name
#' (first secondaryIdentifier, such as VEMP_SARS2) ends in another species code. Entries without an entry name, as in
#' many inferred pathways, are kept, and so is everything when the pathway's species has no known code.
.pw_reactome_foreign <- function(ents, speciesName) {
  code <- REACTOME_UNIPROT_CODE[speciesName]
  if (!length(ents) || !nzchar(speciesName) || is.na(code)) return(logical(length(ents)))
  vapply(ents, function(e) {
    en <- .pw_str(e$secondaryIdentifier)
    if (!grepl("^[A-Za-z0-9]+_[A-Za-z0-9]+$", en)) return(FALSE)
    !grepl(code, toupper(sub("^.*_", "", en)))
  }, FALSE)
}

#' Reactome stable ID from user input (upper case, version suffix dropped), or NA.
.pw_reactome_id <- function(x) {
  x <- sub("\\.[0-9]+$", "", toupper(trimws(x)))
  if (grepl("^R-[A-Z]{3}-[0-9]+$", x)) x else NA_character_
}
.pw_is_uuid <- function(x) grepl("^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$", tolower(trimws(x)))
.pw_go_id <- function(x) {
  x <- toupper(trimws(x)); x <- sub("^GO_", "GO:", x)
  if (grepl("^[0-9]{7}$", x)) x <- paste0("GO:", x)
  if (grepl("^GO:[0-9]{7}$", x)) x else NA_character_
}
#' Bare GO-CAM model id from "gomodel:<id>", a model URL or the bare id, or NA. Most ids are 16 hex characters
#' (lower case); imported models have others such as R-HSA-70171, YeastPathways_GLYCOLYSIS or MGI_MGI_1340031.
.pw_gocam_id <- function(x) {
  x <- trimws(as.character(x %||% "")[1]); if (is.na(x)) return(NA_character_)
  x <- sub("^(https?://model\\.geneontology\\.org/|gomodel:)", "", x, ignore.case = TRUE)
  if (!grepl("^[A-Za-z0-9_.:-]{1,100}$", x)) return(NA_character_)
  if (grepl("^[0-9a-fA-F]{16}$", x)) tolower(x) else x
}

#' NDEx network names: WikiPathways "WP254 - Apoptosis - Homo sapiens" reads "Apoptosis (WP254)"
#' (the species stays in the hit's details).
.pw_ndex_name <- function(name) {
  name <- trimws(.pw_str(name))
  if (!grepl("^WP[0-9]+ - ", name)) return(name)
  name <- sub("^(WP[0-9]+) - (.*)$", "\\2 (\\1)", name)
  sub(" - [A-Z][a-z]+ [a-z]+( \\(WP[0-9]+\\))$", "\\1", name)
}

# ---- Search ------------------------------------------------------------------

.pw_reactome_hit <- function(id, name, summary, species) {
  list(id = id, name = idb_plain(name, 200), detail = idb_plain(summary, 160), size = NULL, species = species)
}

.pw_search_reactome <- function(q, taxid) {
  species <- .pw_reactome_species(taxid)
  stid <- .pw_reactome_id(q)
  if (!is.na(stid)) {
    d <- tryCatch(.idb_http(paste0(REACTOME_CS, "/data/query/", stid)),
                  error = function(e) if (grepl("HTTP 404", conditionMessage(e))) NULL else stop(e))
    if (is.null(d)) return(list())
    summ <- if (length(d$summation)) d$summation[[1]]$text %||% "" else ""
    return(list(.pw_reactome_hit(d$stId %||% stid, d$displayName %||% stid, summ, .pw_str(d$speciesName))))
  }
  # Reactome answers HTTP 404 when nothing matches: that is an empty result, not an error.
  d <- tryCatch(.idb_http(paste0(REACTOME_CS, "/search/query"),
                          query = list(query = q, species = species, types = "Pathway", cluster = "true", rows = 50L)),
                error = function(e) if (grepl("HTTP 404", conditionMessage(e))) NULL else stop(e))
  entries <- unlist(lapply(d$results %||% list(), function(g) g$entries %||% list()), recursive = FALSE)
  hits <- lapply(entries, function(e) .pw_reactome_hit(e$stId %||% e$id, e$name, e$summation %||% "", .pw_str(e$species)))
  ids <- vapply(hits, function(h) as.character(h$id %||% ""), "")
  structure(hits[nzchar(ids) & !duplicated(ids)], total = d$numberOfMatches)   # total: all matches, only the first are listed
}

.pw_ndex_hit <- function(n) {
  owner <- .pw_str(n$owner)
  desc <- idb_plain(n$description %||% "", 160)
  detail <- paste(c(sprintf("%s nodes, %s edges", .pw_count(n$nodeCount %||% 0), .pw_count(n$edgeCount %||% 0)),
                    if (nzchar(owner)) owner, if (nzchar(desc)) desc), collapse = " · ")
  list(id = .pw_str(n$externalId), name = .pw_ndex_name(n$name), detail = detail,
       size = as.integer(n$nodeCount %||% NA), species = "")
}

.pw_search_ndex <- function(q) {
  if (.pw_is_uuid(q)) {
    s <- tryCatch(.idb_http(paste0(NDEX_API, "/v2/network/", tolower(trimws(q)), "/summary")),
                  error = function(e) if (grepl("HTTP 404", conditionMessage(e))) NULL else stop(e))
    return(if (is.null(s)) list() else list(.pw_ndex_hit(s)))
  }
  d <- .idb_http(paste0(NDEX_API, "/v2/search/network"), query = list(start = 0L, size = 40L), body = list(searchString = q))
  hits <- lapply(d$networks %||% list(), .pw_ndex_hit)
  ids <- vapply(hits, `[[`, "", "id")
  structure(hits[nzchar(ids) & !duplicated(ids)], total = d$numFound)
}

.pw_go_hit <- function(t) list(id = t$id, name = .pw_str(t$name), detail = gsub("_", " ", .pw_str(t$aspect)), size = NULL, species = "")

#' One GO term from QuickGO (list with id, name, aspect, isObsolete), or NULL when QuickGO has none.
.pw_go_term <- function(goId) {
  d <- .idb_http(paste0(QUICKGO_API, "/ontology/go/terms/", goId), accept = "application/json")
  if (length(d$results)) d$results[[1]] else NULL
}

.pw_search_go <- function(q) {
  goId <- .pw_go_id(q)
  if (!is.na(goId)) {
    t <- .pw_go_term(goId)
    if (is.null(t)) return(list())
    if (isTRUE(t$isObsolete)) stop(sprintf("%s is obsolete in the Gene Ontology. Search for its name to find the current term.", goId), call. = FALSE)
    return(list(.pw_go_hit(t)))
  }
  d <- .idb_http(paste0(QUICKGO_API, "/ontology/go/search"), query = list(query = q, limit = 30L), accept = "application/json")
  res <- Filter(function(t) !isTRUE(t$isObsolete) && !is.null(t$id), d$results %||% list())
  structure(lapply(res, .pw_go_hit), total = d$numberOfHits)
}

#' Search pathways (Reactome), networks (NDEx) or GO terms (QuickGO).
#' Returns list(hits = list(list(id, name, detail, size, species), ...), database).
pathway_search <- function(database, query, taxid = 9606L) {
  database <- tolower(as.character(database %||% "")[1])
  if (!database %in% c("reactome", "ndex", "go")) stop("Choose Reactome, NDEx or Gene Ontology.", call. = FALSE)
  q <- trimws(as.character(query %||% "")[1])
  if (is.na(q) || nchar(q) < 2) stop("Type at least 2 characters.", call. = FALSE)
  hits <- switch(database,
                 reactome = .pw_search_reactome(q, taxid),
                 ndex = .pw_search_ndex(q),
                 go = .pw_search_go(q))
  # total: how many the database found. Only the first ones are listed (50 Reactome pathways, 40 NDEx networks,
  # 30 GO terms), and the web app says so when total is larger.
  total <- suppressWarnings(as.integer(attr(hits, "total") %||% NA))
  if (is.na(total) || total < length(hits)) total <- length(hits)
  list(hits = unname(as.list(hits)), database = database, total = total)
}

# ---- Genes -------------------------------------------------------------------

#' defaultTop: all genes, so a pathway is kept whole. A ranked list longer than PATHWAY_DEFAULT_ALL keeps
#' GenePicker's own default (NULL).
.pw_result <- function(genes, taxid, source, term, valueLabel, ranked, citation, link, note = NULL) {
  n <- length(genes)
  top <- if (!ranked || n <= PATHWAY_DEFAULT_ALL) as.integer(n) else NULL
  list(genes = genes, organismTaxId = as.integer(taxid), source = source, term = .pw_short(term, 70L),
       valueLabel = valueLabel, ranked = ranked, defaultTop = top, total = n,
       citation = citation, link = link, note = note)
}

#' Reactome: the proteins (reference gene products and isoforms) taking part in a pathway or reaction.
.pw_genes_reactome <- function(id, taxid) {
  stid <- .pw_reactome_id(id)
  if (is.na(stid)) stop("This is not a Reactome stable ID (for example R-HSA-69278).", call. = FALSE)
  not_found <- function(e) if (grepl("HTTP 404", conditionMessage(e))) stop(sprintf("Reactome has no pathway %s.", stid), call. = FALSE) else stop(e)
  info <- tryCatch(.idb_http(paste0(REACTOME_CS, "/data/query/", stid)), error = not_found)
  ents <- tryCatch(.idb_http(paste0(REACTOME_CS, "/data/participants/", stid, "/referenceEntities")), error = not_found)
  ents <- Filter(function(e) is.list(e) && .pw_str(e$schemaClass) %in% c("ReferenceGeneProduct", "ReferenceIsoform"), ents)
  sp <- info[["species"]]   # exact name: info$species would partly match speciesName
  species <- if (is.list(sp) && length(sp) && is.list(sp[[1]])) .pw_str(sp[[1]]$displayName) else .pw_str(info[["speciesName"]])
  # Proteins of other organisms (viral and bacterial proteins of infection pathways) are not genes of this one.
  foreign <- .pw_reactome_foreign(ents, species)
  n_foreign <- length(unique(sub("-[0-9]+$", "", vapply(ents[foreign], function(e) .pw_str(e$identifier), ""))))
  ents <- ents[!foreign]
  gene <- vapply(ents, function(e) { g <- .pw_str(e$geneName); if (nzchar(g)) g else .pw_str(e$name) }, "")
  acc <- vapply(ents, function(e) .pw_str(e$identifier), "")
  # Reactome gives no gene name for many proteins of some species (yeasts, Plasmodium): list them by UniProt accession.
  by_acc <- !nzchar(gene) & nzchar(acc)
  gene[by_acc] <- sub("-[0-9]+$", "", acc[by_acc])
  keep <- nzchar(gene)
  gene <- gene[keep]; acc <- acc[keep]
  syms <- unique(gene)
  syms <- syms[.pw_order(syms)]
  genes <- lapply(syms, function(g) {
    a <- unique(acc[gene == g & nzchar(acc)])
    list(gene = g, name = "", value = NULL, note = if (length(a)) paste("UniProt", paste(a, collapse = ", ")) else "")
  })
  term <- .pw_str(info$displayName); if (!nzchar(term)) term <- stid
  n_acc <- length(unique(gene[by_acc]))
  note <- if (!length(genes)) sprintf("This Reactome entry lists no proteins%s.", if (n_foreign > 0) " of its own species" else "") else
    if (n_acc > 0) sprintf("Reactome gives no gene name for %s of these proteins, so they are listed by UniProt accession.", .pw_count(n_acc))
  if (n_foreign > 0)
    note <- c(note, sprintf("%s of other species (such as viral or bacterial proteins) %s left out.",
                            if (n_foreign == 1) "1 protein" else paste(.pw_count(n_foreign), "proteins"), if (n_foreign == 1) "was" else "were"))
  if (length(note)) note <- paste(note, collapse = " ")
  .pw_result(genes, .pw_reactome_taxid(species, taxid), "Reactome", term, NULL, FALSE, PATHWAY_CITATIONS$reactome,
             paste0("https://reactome.org/content/detail/", stid), note)
}

#' Aspects of a CX2 network (a JSON array of one-key objects), merged by name.
.pw_cx2_aspect <- function(cx, name) unlist(lapply(cx, function(a) if (is.list(a)) a[[name]]), recursive = FALSE)

#' Gene symbol for an NDEx node: `represents` when it is in a symbol namespace, else the node name.
.pw_ndex_gene <- function(represents, name) {
  r <- trimws(.pw_str(represents))
  m <- regmatches(r, regexec("^(hgnc\\.symbol|hgnc|genecards|genesymbol|symbol|ncbigene):(.+)$", r, ignore.case = TRUE))[[1]]
  if (length(m) == 3) {
    v <- trimws(m[3])
    if (nzchar(v) && !grepl("^[0-9]+$", v)) return(v)   # numeric ids (ncbigene:7157, hgnc:11998) are not symbols
  }
  .pw_bel_gene(trimws(.pw_str(name)))
}

#' Node names in BEL (Biological Expression Language, e.g. causalbionet networks): "cat(p(HGNC:CASP3))" is CASP3.
#' A BEL name with no single gene in it (a process, a chemical, a family, a complex of several) becomes "", so the
#' node is left out. Names that are not BEL are returned as they are.
.pw_bel_gene <- function(name) {
  if (!grepl("^[a-zA-Z]+\\(", name) || !grepl(")$", name)) return(name)
  if (grepl("SFAM:|SCOMP:|^(bp|a|path|complex|composite|list)\\(", name)) return("")
  m <- regmatches(name, gregexpr("(?:HGNC|MGI|RGD|HGNC_SYMBOL|SYMBOL|ZFIN|FB|WB|SGD):\\s*\"?([A-Za-z0-9._-]+)\"?", name, perl = TRUE))[[1]]
  genes <- unique(sub('^[A-Za-z_]+:\\s*"?([^"]+)"?$', "\\1", m))
  if (length(genes) == 1) genes else ""
}

#' Genes of a parsed CX2 network: one entry per symbol, valued by the links of its nodes (distinct edges).
ndex_cx2_genes <- function(cx) {
  decl <- .pw_cx2_aspect(cx, "attributeDeclarations")
  ndecl <- if (length(decl)) decl[[1]]$nodes %||% list() else list()
  # Attribute names are matched ignoring case (WikiPathways declares "Type"), the exact name first.
  pick <- function(keys, want) {
    if (!length(keys)) return(NA_integer_)
    i <- which(keys == want); if (!length(i)) i <- which(tolower(keys) == tolower(want))
    if (length(i)) i[1] else NA_integer_
  }
  aliases <- unlist(lapply(ndecl, function(x) x$a))
  attr_of <- function(node, attr) {
    d <- pick(names(ndecl), attr)
    dd <- if (is.na(d)) NULL else ndecl[[d]]
    v <- node$v
    if (is.list(v) && length(v)) {
      for (key in unique(c(dd$a, if (!is.na(d)) names(ndecl)[d]))) if (!is.null(v[[key]])) return(v[[key]])
      keys <- setdiff(names(v), aliases)
      j <- pick(keys, attr)
      if (!is.na(j)) return(v[[keys[j]]])
    }
    dd$v
  }
  nodes <- .pw_cx2_aspect(cx, "nodes")
  edges <- .pw_cx2_aspect(cx, "edges")
  if (!length(nodes)) return(list(genes = list(), skipped = 0L))
  nid <- vapply(nodes, function(n) as.character(n$id %||% ""), "")
  gene <- vapply(nodes, function(n) .pw_ndex_gene(attr_of(n, "represents"), attr_of(n, "name")), "")
  type <- vapply(nodes, function(n) .pw_str(attr_of(n, "type")), "")
  # Nodes that are not genes: stimuli, phenotypes, chemicals, complexes, protein families, pathways and labels
  # (SIGNOR, NCI-PID, WikiPathways types).
  notGene <- grepl("stimul|phenotype|chemical|small ?molecule|compound|drug|metabolite|complex|family|fusion|pathway|label",
                   type, ignore.case = TRUE)
  # WikiPathways networks type every data node. Untyped nodes there with no database link are state marks ("P").
  if (any(tolower(type) %in% c("geneproduct", "metabolite", "pathway", "label"))) {
    xref <- vapply(nodes, function(n) .pw_str(attr_of(n, "xrefid")), "")
    notGene <- notGene | (!nzchar(type) & !nzchar(xref))
  }
  ok <- nzchar(gene) & !(grepl("\\s", gene) & nchar(gene) > 30) & !notGene
  gene_of <- stats::setNames(ifelse(ok, gene, NA_character_), nid)
  links <- integer(0)
  if (length(edges)) {
    s <- unname(gene_of[vapply(edges, function(e) as.character(e$s %||% ""), "")])
    t <- unname(gene_of[vapply(edges, function(e) as.character(e$t %||% ""), "")])
    ends <- data.frame(gene = c(s, t), edge = rep(seq_along(edges), 2), stringsAsFactors = FALSE)
    ends <- unique(ends[!is.na(ends$gene), , drop = FALSE])
    links <- table(ends$gene)
  }
  syms <- unique(gene[ok])
  value <- vapply(syms, function(g) as.integer(if (g %in% names(links)) links[[g]] else 0L), 0L)
  ord <- order(-value, toupper(syms), syms, method = "radix")
  genes <- lapply(ord, function(i) {
    g <- syms[i]; ty <- unique(type[ok & gene == g & nzchar(type)])
    list(gene = g, name = "", value = value[[i]], note = paste(ty, collapse = ", "))
  })
  list(genes = genes, skipped = sum(!ok))
}

#' NDEx: genes of a network, ranked by their links in it.
.pw_genes_ndex <- function(id, taxid) {
  if (!.pw_is_uuid(id)) stop("This is not an NDEx network id (a UUID such as 303ab3cf-1e5f-11e8-b939-0ac135e8bacf).", call. = FALSE)
  uuid <- tolower(trimws(id))
  s <- tryCatch(.idb_http(paste0(NDEX_API, "/v2/network/", uuid, "/summary")),
                error = function(e) if (grepl("HTTP 404", conditionMessage(e))) stop("NDEx has no public network with this id.", call. = FALSE) else stop(e))
  nn <- as.numeric(s$nodeCount %||% 0); ne <- as.numeric(s$edgeCount %||% 0)
  if (nn > NDEX_MAX_NODES || ne > NDEX_MAX_EDGES)
    stop(sprintf("This network is too large to read (%s nodes, %s edges). Flame reads networks up to %s nodes and %s edges.",
                 .pw_count(nn), .pw_count(ne), .pw_count(NDEX_MAX_NODES), .pw_count(NDEX_MAX_EDGES)), call. = FALSE)
  cx <- .idb_http(paste0(NDEX_API, "/v3/networks/", uuid), timeout = 180)
  if (!is.list(cx)) stop("NDEx sent an answer Flame could not read.", call. = FALSE)
  parsed <- ndex_cx2_genes(cx)
  note <- if (parsed$skipped > 0) sprintf("%s nodes that are not genes (such as chemicals, complexes, pathways or labels) or have no gene name were left out.", .pw_count(parsed$skipped)) else NULL
  if (!length(parsed$genes)) note <- "This network has no nodes with gene names."
  name <- .pw_ndex_name(s$name); if (!nzchar(name)) name <- paste("NDEx network", uuid)
  .pw_result(parsed$genes, taxid, "NDEx", name, "links in the network", TRUE, PATHWAY_CITATIONS$ndex,
             paste0("https://www.ndexbio.org/viewer/networks/", uuid), note)
}

#' Gene Ontology: genes with annotations to a term (and, by default, its child terms) in one organism.
.pw_genes_go <- function(id, taxid, params) {
  goId <- .pw_go_id(id)
  if (is.na(goId)) stop("This is not a GO term id (for example GO:0006915).", call. = FALSE)
  evidence <- tolower(as.character(params$evidence %||% "all")[1])
  if (!evidence %in% c("all", "manual", "experimental")) evidence <- "all"
  children <- !isFALSE(as.logical(params$children %||% TRUE)[1])
  t <- .pw_go_term(goId)
  if (is.null(t)) stop(sprintf("QuickGO has no term %s.", goId), call. = FALSE)
  if (isTRUE(t$isObsolete)) stop(sprintf("%s is obsolete in the Gene Ontology. Search for its name to find the current term.", goId), call. = FALSE)
  taxid <- as.integer(taxid)
  reviewed <- taxid %in% GO_REVIEWED_ONLY_TAXA
  # The evidence filter is sent to QuickGO, so it applies before any download limit.
  filters <- c(list(goId = goId, taxonId = taxid, goUsage = if (children) "descendants" else "exact"),
               if (children) list(goUsageRelationships = GO_CHILD_RELATIONS),
               list(geneProductType = "protein"),
               if (reviewed) list(geneProductSubset = "Swiss-Prot"),
               if (evidence == "experimental") list(evidenceCode = GO_EXPERIMENTAL_ECO, evidenceCodeUsage = "descendants"),
               if (evidence == "manual") list(evidenceCode = GO_MANUAL_ECO, evidenceCodeUsage = "descendants"))
  # How many annotations match, so all of them are downloaded (up to QuickGO's maximum).
  hits <- .pw_quickgo_hits(filters)
  limit <- if (is.na(hits)) QUICKGO_MAX_ROWS else as.integer(min(max(hits, 1), QUICKGO_MAX_ROWS))
  rows <- quickgo_annotations("")
  if (is.na(hits) || hits > 0) {
    fields <- c("geneProductId", "symbol", "goId", "goEvidence", "qualifier")
    query <- c(filters, stats::setNames(as.list(fields), rep("selectedFields", length(fields))), list(downloadLimit = limit))
    tsv <- .idb_http(paste0(QUICKGO_API, "/annotation/downloadSearch"), query = query, accept = "text/tsv", as = "text",
                     timeout = min(600, 120 + ceiling(limit / 5000)))
    rows <- quickgo_annotations(tsv)
  }
  n_read <- nrow(rows)
  n_products_read <- length(unique(rows$id))
  capped <- (!is.na(hits) && hits > QUICKGO_MAX_ROWS) || (is.na(hits) && n_read >= QUICKGO_MAX_ROWS)
  rows <- rows[!grepl("^NOT", toupper(rows$qualifier)), , drop = FALSE]
  rows$symbol <- quickgo_symbol(rows$symbol, rows$id)
  no_name <- !nzchar(rows$symbol)
  n_no_name <- length(unique(rows$id[no_name]))
  rows <- rows[!no_name, , drop = FALSE]
  # Also checked here, so the filter holds whatever QuickGO does with the request.
  if (evidence == "manual") rows <- rows[toupper(rows$evidence) != "IEA", , drop = FALSE]
  if (evidence == "experimental") rows <- rows[toupper(rows$evidence) %in% strsplit(GO_EXPERIMENTAL_CODES, ",")[[1]], , drop = FALSE]
  genes <- list()
  if (nrow(rows)) {
    n <- table(rows$symbol)
    syms <- names(n)
    ord <- order(-as.integer(n), toupper(syms), syms, method = "radix")
    ev_of <- split(rows$evidence, rows$symbol)
    genes <- lapply(syms[ord], function(g) {
      ev <- ev_of[[g]]; ev <- sort(unique(ev[nzchar(ev)]), method = "radix")
      list(gene = g, name = "", value = as.integer(n[[g]]), note = paste(ev, collapse = ", "))
    })
  }
  note <- if (reviewed) "Only reviewed (Swiss-Prot) proteins are counted." else
    paste0("Reviewed and unreviewed UniProt proteins are counted.",
           if (n_no_name > 0) sprintf(" %s with no gene name (only an accession or a LOC id) %s left out.",
                                      if (n_no_name == 1) "1 protein" else paste(.pw_count(n_no_name), "proteins"),
                                      if (n_no_name == 1) "was" else "were"))
  total_products <- NA_real_
  if (capped) {
    total_products <- .pw_quickgo_products(filters)
    narrow <- c(switch(evidence, all = "choose manual or experimental evidence", manual = "choose experimental evidence", NULL),
                if (children) "turn off child terms")
    note <- c(note,
      sprintf("QuickGO sends at most %s annotations, and this term has %s. The genes shown come from the first %s%s.",
              .pw_count(QUICKGO_MAX_ROWS), if (is.na(hits)) "more" else .pw_count(hits), .pw_count(n_read),
              if (!is.na(total_products)) sprintf(" (%s of %s annotated proteins)", .pw_count(n_products_read), .pw_count(total_products)) else ""),
      if (length(narrow)) sprintf("To get a complete list, %s.", paste(narrow, collapse = " or ")))
  }
  if (!length(genes)) note <- c(note, sprintf("No %sannotations to this term were found for this organism.",
                                              switch(evidence, all = "", manual = "manual (non-electronic) ", experimental = "experimental ")))
  r <- .pw_result(genes, taxid, "Gene Ontology", .pw_str(t$name), "annotations", TRUE, PATHWAY_CITATIONS$go,
                  paste0("https://www.ebi.ac.uk/QuickGO/term/", goId), paste(note, collapse = " "))
  # A cut list: total is QuickGO's count of annotated proteins, so the gene picker shows shown/total.
  if (capped && !is.na(total_products) && total_products > r$total) r$total <- as.integer(total_products)
  r
}

#' Number of QuickGO annotations matching `filters` (annotation/search, one row asked), or NA when not given.
.pw_quickgo_hits <- function(filters) {
  d <- .idb_http(paste0(QUICKGO_API, "/annotation/search"), query = c(filters, list(limit = 1L)), accept = "application/json")
  suppressWarnings(as.numeric(d$numberOfHits %||% NA)[1])
}

#' Number of distinct gene products QuickGO has for `filters` (annotation/stats), or NA when it cannot say.
.pw_quickgo_products <- function(filters) {
  d <- tryCatch(.idb_http(paste0(QUICKGO_API, "/annotation/stats"), query = filters, accept = "application/json", timeout = 180),
                error = function(e) NULL)
  for (g in d$results %||% list()) if (identical(.pw_str(g$groupName), "geneProduct")) return(suppressWarnings(as.numeric(g$totalHits)[1]))
  NA_real_
}

#' Gene symbols of QuickGO rows: "" when the symbol is no gene name (the accession itself, a 10-character UniProt
#' accession such as A0A288CFZ9, or an NCBI LOC id); FlyBase's "Dmel\CG4199" becomes CG4199. Six-character accessions
#' are only caught when they are the row's own, since real symbols (B3GAT1) can look like them.
quickgo_symbol <- function(symbol, id) {
  s <- trimws(as.character(symbol)); id <- as.character(id)
  s[is.na(s)] <- ""
  s <- sub("^[A-Z][a-z]{3}\\\\", "", s)
  bare <- sub("^[A-Za-z]+:", "", id)
  s[s == id | s == bare | grepl("^A0A[A-Z0-9]{7}(-[0-9]+)?$", s) | grepl("^LOC[0-9]+$", s)] <- ""
  s
}

#' QuickGO annotation TSV (with a header row) to a data frame with symbol, id, goId, evidence, qualifier.
quickgo_annotations <- function(tsv) {
  empty <- data.frame(id = character(0), symbol = character(0), goId = character(0), evidence = character(0),
                      qualifier = character(0), stringsAsFactors = FALSE)
  lines <- strsplit(tsv %||% "", "\r?\n")[[1]]
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) return(empty)
  df <- utils::read.delim(text = paste(lines, collapse = "\n"), quote = "", comment.char = "", colClasses = "character",
                          check.names = FALSE, na.strings = character(0))
  h <- toupper(names(df))
  col <- function(pattern) { i <- grep(pattern, h)[1]; if (is.na(i)) rep("", nrow(df)) else trimws(df[[i]]) }
  data.frame(id = col("^GENE PRODUCT ID$"), symbol = col("^SYMBOL$"), goId = col("^GO TERM$"),
             evidence = col("EVIDENCE"), qualifier = col("^QUALIFIER$"), stringsAsFactors = FALSE)
}

#' GO-CAM models that use a GO term: list(models = list(list(id = "gomodel:<id>", name), ...)) sorted by title.
gocam_models_for_term <- function(goId) {
  id <- .pw_go_id(goId)
  if (is.na(id)) stop("Give a GO term id such as GO:0006915.", call. = FALSE)
  d <- .idb_http(paste0(GO_API, "/go/", id, "/models"))
  models <- lapply(d %||% list(), function(m) {
    bare <- .pw_gocam_id(.pw_str(m$gocam))
    if (is.na(bare)) return(NULL)
    title <- trimws(gsub("\\s+", " ", .pw_str(m$title)))
    list(id = paste0("gomodel:", bare), name = if (nzchar(title)) title else paste0("gomodel:", bare))
  })
  models <- Filter(Negate(is.null), models)
  ids <- vapply(models, `[[`, "", "id")
  models <- models[!duplicated(ids)]
  nm <- vapply(models, `[[`, "", "name")
  list(models = models[.pw_order(nm)])
}

#' Split a GO API multi-value field: a list, or one string joined with "@|@".
.pw_gp_split <- function(x) {
  v <- as.character(unlist(x))
  v <- unlist(strsplit(v, "@|@", fixed = TRUE))
  trimws(v[!is.na(v)])
}

# Gene product ids in these namespaces are complexes, protein forms or chemicals, not gene products.
GOCAM_NOT_GENE_DB <- c("ComplexPortal", "PR", "CHEBI", "GO", "IntAct")

#' GO-CAM: gene products of a causal activity model.
.pw_genes_gocam <- function(id, taxid) {
  bare <- .pw_gocam_id(id)
  if (is.na(bare)) stop("This is not a GO-CAM model id (for example gomodel:5323da1800000002).", call. = FALSE)
  model <- paste0("gomodel:", bare)
  d <- .idb_http(paste0(GO_API, "/models/gp"), query = list(gocams = model))
  rows <- Filter(function(r) is.list(r) && (is.null(r$gocam) || .pw_gocam_id(.pw_str(r$gocam)) %in% bare), d %||% list())
  ids <- unlist(lapply(rows, function(r) .pw_gp_split(r$gpids)))
  names_ <- unlist(lapply(rows, function(r) .pw_gp_split(r$gpnames)))
  if (!length(names_)) stop(sprintf("GO-CAM lists no gene products for the model %s.", model), call. = FALSE)
  if (length(ids) != length(names_)) ids <- rep_len(c(ids, ""), length(names_))[seq_along(names_)]
  words <- strsplit(names_, "\\s+")
  gene <- vapply(words, function(w) w[1] %||% "", "")
  code <- vapply(words, function(w) if (length(w) > 1) w[length(w)] else "", "")
  tax <- unname(GOCAM_SPECIES[code])
  # Leave out complexes (CPX-554, ComplexPortal:CPX-3290), other entities that are not gene products, and
  # names that are only the id (RNAcentral:URS000075C624_9606).
  db <- sub(":.*$", "", ids)
  keep <- nzchar(gene) & !grepl("^CPX-", gene, ignore.case = TRUE) & !(db %in% GOCAM_NOT_GENE_DB) &
    gene != sub("^[^:]+:", "", ids)
  if (!any(keep)) stop(sprintf("The GO-CAM model %s has no gene products, only complexes or other entities.", model), call. = FALSE)
  kt <- tax[keep]
  sp_main <- if (any(!is.na(kt))) as.integer(names(sort(table(kt), decreasing = TRUE))[1]) else as.integer(taxid)
  main <- .pw_known_taxid(sp_main, taxid)   # sp_main still marks products of other species
  syms <- unique(gene[keep])
  syms <- syms[.pw_order(syms)]
  genes <- lapply(syms, function(g) {
    i <- which(keep & gene == g)
    other <- unique(code[i][is.na(tax[i]) | tax[i] != sp_main])
    note <- paste(unique(ids[i][nzchar(ids[i])]), collapse = ", ")
    if (length(other) && any(nzchar(other))) note <- trimws(sprintf("%s (%s)", note, paste(other[nzchar(other)], collapse = ", ")))
    list(gene = g, name = "", value = NULL, note = note)
  })
  title <- tryCatch(trimws(gsub("\\s+", " ", .pw_str(.idb_http(paste0(GO_API, "/gocam-model/", .pw_enc(bare)))$title))), error = function(e) "")
  if (!nzchar(title)) title <- paste("GO-CAM model", model)
  .pw_result(genes, main, "GO-CAM", title, NULL, FALSE, PATHWAY_CITATIONS$gocam,
             paste0("http://model.geneontology.org/", .pw_enc(bare)))
}

#' Genes of a Reactome pathway, an NDEx network, a GO term or a GO-CAM model, as a GeneResult list.
#' params (GO only): evidence = "all" | "manual" (no IEA) | "experimental"; children = TRUE (include child terms).
pathway_genes <- function(database, id, taxid = 9606L, params = list()) {
  database <- tolower(as.character(database %||% "")[1])
  if (!database %in% c("reactome", "ndex", "go", "gocam")) stop("Choose Reactome, NDEx, Gene Ontology or GO-CAM.", call. = FALSE)
  id <- trimws(as.character(id %||% "")[1])
  if (is.na(id) || !nzchar(id)) stop("Choose a pathway, network or term first.", call. = FALSE)
  taxid <- suppressWarnings(as.integer(taxid)[1]); if (is.na(taxid)) taxid <- 9606L
  if (!is.list(params)) params <- list()
  switch(database,
         reactome = .pw_genes_reactome(id, taxid),
         ndex = .pw_genes_ndex(id, taxid),
         go = .pw_genes_go(id, taxid, params),
         gocam = .pw_genes_gocam(id, taxid))
}
