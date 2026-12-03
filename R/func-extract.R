# =============================================================================
# FLAME Extract Functions
# =============================================================================
#
# API wrapper functions for the EXTRACT API (Jensen Lab tagger).
# Used by the workspace Text Mining input method for extracting gene/protein
# names from text.
#
# API Documentation: https://extract.jensenlab.org/
#
# Dependencies:
# - httr package (for HTTP requests)
# - httpuv package (for URL encoding)
# - data.table package (for parsing TSV responses)
# - aaa-utilities.R (for isPOSTResponseValid)
#
# =============================================================================

# API base URL
EXTRACT_API_URL <- "https://tagger.jensenlab.org"
EXTRACT_TEXT_MAX_WORDS <- 100000L
EXTRACT_TEXT_MAX_CHARS <- 500000L

#' Extract gene/protein entities from text using EXTRACT API
#'
#' @param text Character. The text to analyze.
#' @param species Integer. NCBI taxonomy ID (e.g., 9606 for human).
#' @param strict Logical. When TRUE, a tagger that fails or does not answer is an error
#'   (class flame_tagger_down) instead of NULL, so callers can tell it from "no entities".
#' @return Data frame with columns (Name, Type, ID) or NULL if no entities found.
#'
#' @examples
#' \dontrun{
#' result <- extract_entities("TP53 and BRCA1 are tumor suppressors", 9606)
#' }
extract_entities <- function(text, species, types = NULL, strict = FALSE) {
  down <- function() stop(structure(class = c("flame_tagger_down", "error", "condition"),
    list(message = "The EXTRACT tagger did not answer. Please try again later.", call = NULL)))
  tryCatch({
    encoded <- encode_for_extract_api(text, species, types)
    url <- paste0(EXTRACT_API_URL, "/GetEntities")
    params <- sprintf("document=%s&entity_types=%s&auto_detect=0&format=tsv",
                      encoded$text, encoded$entityTypes)

    request <- httr::POST(url, body = params, httr::timeout(110))   # never wait forever on the tagger (inside the 2-minute request limit)
    # The tagger answers text with no entities with an empty body.
    if (request$status_code == 200 && !nzchar(trimws(rawToChar(httr::content(request, "raw"))))) return(NULL)

    if (isPOSTResponseValid(request)) {
      result <- data.table::fread(
        sprintf("%s\n", rawToChar(httr::content(request, "raw"))),
        header = FALSE
      )
      names(result) <- c("Name", "Type", "ID")
      # Filter out the species type marker (-3)
      result <- result[result$Type != -3, ]

      if (nrow(result) == 0) {
        return(NULL)
      }
      return(result)
    } else {
      cat("[extract_entities] GetEntities request failed\n")
      if (strict) down()
      return(NULL)
    }
  }, error = function(e) {
    if (inherits(e, "flame_tagger_down")) stop(e)
    cat(paste("[extract_entities] error:", conditionMessage(e), "\n"))
    if (strict && inherits(e, "curl_error")) down()
    return(NULL)
  })
}

#' Get HTML with entities annotated/highlighted using EXTRACT API
#'
#' @param text Character. The text to analyze.
#' @param species Integer. NCBI taxonomy ID (e.g., 9606 for human).
#' @return Character string of HTML or NULL on failure.
#'
#' @examples
#' \dontrun{
#' html <- extract_annotated_html("TP53 and BRCA1 are tumor suppressors", 9606)
#' }
extract_annotated_html <- function(text, species) {
  tryCatch({
    encoded <- encode_for_extract_api(text, species)
    url <- paste0(EXTRACT_API_URL, "/GetHTML")
    params <- sprintf("document=%s&entity_types=%s&auto_detect=0",
                      encoded$text, encoded$entityTypes)

    request <- httr::POST(url, body = params, httr::timeout(110))   # never wait forever on the tagger (inside the 2-minute request limit)

    if (isPOSTResponseValid(request)) {
      return(rawToChar(httr::content(request, "raw")))
    } else {
      cat("[extract_annotated_html] GetHTML request failed\n")
      return(NULL)
    }
  }, error = function(e) {
    cat(paste("[extract_annotated_html] error:", conditionMessage(e), "\n"))
    return(NULL)
  })
}

#' Encode text and build entity types string for EXTRACT API requests
#'
#' @param text Character. Raw text input.
#' @param species Integer. NCBI taxonomy ID.
#' @return List with 'text' (URL-encoded) and 'entityTypes' (formatted string).
encode_for_extract_api <- function(text, species, types = NULL) {
  # Clean up text (remove newlines/carriage returns)
  text <- gsub("\n", " ", text)
  text <- gsub("\r", "", text)

  # URL encode the text
  textEncoded <- httpuv::encodeURIComponent(text)

  # Build entity types string
  # -3 is the type code for genes/proteins
  entityTypesStr <- if (length(types)) paste(as.integer(types), collapse = "+") else sprintf("-3+%s", species)

  return(list(
    text = textEncoded,
    entityTypes = entityTypesStr
  ))
}

#' Validate text before submitting it to EXTRACT
#'
#' @param text Character scalar.
#' @return List with validation status and text stats.
validate_extract_text <- function(text) {
  text <- if (is.null(text) || length(text) == 0) "" else as.character(text[1])
  if (is.na(text)) text <- ""
  trimmed <- trimws(text)
  charCount <- nchar(text, type = "chars", allowNA = FALSE, keepNA = FALSE)
  words <- unlist(strsplit(trimmed, "\\s+", perl = TRUE), use.names = FALSE)
  words <- words[nzchar(words)]
  wordCount <- length(words)

  if (nchar(trimmed) < 3L) {
    return(list(
      ok = FALSE,
      message = "Enter at least 3 characters of text.",
      charCount = charCount,
      wordCount = wordCount
    ))
  }

  if (wordCount > EXTRACT_TEXT_MAX_WORDS || charCount > EXTRACT_TEXT_MAX_CHARS) {
    return(list(
      ok = FALSE,
      message = sprintf(
        "Text is too long. Maximum is %s words or %s characters.",
        format(EXTRACT_TEXT_MAX_WORDS, big.mark = ",", scientific = FALSE),
        format(EXTRACT_TEXT_MAX_CHARS, big.mark = ",", scientific = FALSE)
      ),
      charCount = charCount,
      wordCount = wordCount
    ))
  }

  list(
    ok = TRUE,
    message = "",
    charCount = charCount,
    wordCount = wordCount
  )
}

extract_db_link <- function(id) {
  id <- if (is.null(id) || length(id) == 0 || is.na(id[1])) "" else as.character(id[1])
  if (!nzchar(id)) return("")

  if (grepl("^ENS", id)) {
    return(sprintf("https://www.ensembl.org/id/%s", utils::URLencode(id, reserved = TRUE)))
  }

  if (grepl("^hsa-", id, ignore.case = TRUE)) {
    return(sprintf("https://www.mirbase.org/results/?query=%s", utils::URLencode(id, reserved = TRUE)))
  }

  ""
}

#' Format EXTRACT entity rows for workspace preview rendering
#'
#' @param result Data frame returned by extract_entities().
#' @return Data frame with display rows, links, ambiguity flags, and defaults.
format_extract_entity_rows <- function(result) {
  if (is.null(result) || nrow(result) == 0) {
    return(data.frame())
  }

  required <- c("Name", "Type", "ID")
  missing <- setdiff(required, colnames(result))
  if (length(missing) > 0) {
    stop(sprintf("EXTRACT result is missing required columns: %s", paste(missing, collapse = ", ")))
  }

  rows <- data.frame(
    name = as.character(result$Name),
    type = as.character(result$Type),
    id = as.character(result$ID),
    stringsAsFactors = FALSE
  )
  rows <- rows[!is.na(rows$id) & nzchar(trimws(rows$id)), , drop = FALSE]
  rows$name <- trimws(rows$name)
  rows$type <- trimws(rows$type)
  rows$id <- trimws(rows$id)
  rows <- unique(rows)

  if (nrow(rows) == 0) {
    return(data.frame())
  }

  groupKey <- paste(tolower(rows$name), rows$type, sep = "\r")
  idCountsByGroup <- tapply(rows$id, groupKey, function(ids) length(unique(ids)))
  rows$ambiguous <- unname(idCountsByGroup[groupKey] > 1L)
  hasAmbiguity <- any(rows$ambiguous)
  rows$selected <- if (hasAmbiguity) !rows$ambiguous else rep(TRUE, nrow(rows))
  rows$rowId <- paste0("extract-row-", seq_len(nrow(rows)))
  rows$idUrl <- vapply(rows$id, extract_db_link, character(1))
  rows <- rows[, c("rowId", "name", "type", "id", "idUrl", "ambiguous", "selected"), drop = FALSE]
  rownames(rows) <- NULL
  rows
}

#' Summarize formatted EXTRACT rows for client rendering
#'
#' @param rows Data frame returned by format_extract_entity_rows().
#' @param validation Validation list from validate_extract_text().
#' @param rawResult Optional raw EXTRACT result before row de-duplication.
#' @return Named list of counts.
summarize_extract_entity_rows <- function(rows, validation = NULL, rawResult = NULL) {
  rowCount <- if (is.null(rows)) 0L else nrow(rows)
  ids <- if (rowCount == 0L) character(0) else unique(rows$id[nzchar(rows$id)])
  rawRows <- if (is.null(rawResult)) rowCount else nrow(rawResult)

  list(
    uniqueIds = length(ids),
    rows = rowCount,
    duplicatesRemoved = max(0L, rawRows - rowCount),
    ambiguousRows = if (rowCount == 0L) 0L else sum(rows$ambiguous %in% TRUE),
    selectedRows = if (rowCount == 0L) 0L else sum(rows$selected %in% TRUE),
    charCount = if (!is.null(validation$charCount)) validation$charCount else NA_integer_,
    wordCount = if (!is.null(validation$wordCount)) validation$wordCount else NA_integer_
  )
}

#' Resolve selected EXTRACT IDs against the stored server-side preview rows
#'
#' @param rows Data frame returned by format_extract_entity_rows().
#' @param selectedRowIds Character vector of selected row IDs.
#' @return Unique selected EXTRACT IDs.
extract_textmining_selected_ids <- function(rows, selectedRowIds) {
  if (is.null(rows) || nrow(rows) == 0 || is.null(selectedRowIds) || length(selectedRowIds) == 0) {
    return(character(0))
  }

  selectedRowIds <- as.character(unlist(selectedRowIds, use.names = FALSE))
  selectedRowIds <- selectedRowIds[nzchar(trimws(selectedRowIds))]
  selected <- rows[rows$rowId %in% selectedRowIds, , drop = FALSE]
  ids <- selected$id
  ids <- ids[!is.na(ids) & nzchar(trimws(ids))]
  unique(ids)
}


# ---- Documents: every entity type the tagger knows (as in OnTheFly) -------------------------

#' Entity kinds and their JensenLab tagger type codes (genes/proteins use the organism's taxid).
EXTRACT_KINDS <- list(
  genes        = list(code = NA_integer_, label = "Gene / protein"),
  chemicals    = list(code = -1L,  label = "Chemical"),
  organisms    = list(code = -2L,  label = "Organism"),
  process      = list(code = -21L, label = "Biological process"),
  component    = list(code = -22L, label = "Cellular component"),
  `function`   = list(code = -23L, label = "Molecular function"),
  tissues      = list(code = -25L, label = "Tissue"),
  diseases     = list(code = -26L, label = "Disease"),
  environments = list(code = -27L, label = "Environment"),
  phenotypes   = list(code = -36L, label = "Phenotype")
)

#' Database link for an entity (by kind and ID).
extract_entity_link <- function(kind, id) {
  id <- as.character(id); enc <- function(x) utils::URLencode(x, reserved = FALSE)
  switch(kind,
    genes = if (grepl("^ENS", id)) sprintf("https://www.ensembl.org/id/%s", enc(id))
            else if (grepl("-miR-|-let-", id, ignore.case = TRUE)) sprintf("https://www.mirbase.org/results/?query=%s", enc(id))
            else sprintf("https://string-db.org/network/%s", enc(id)),
    chemicals = { cid <- suppressWarnings(as.integer(sub("^CID[ms]?0*", "", id)))
                  if (is.na(cid)) "" else sprintf("https://pubchem.ncbi.nlm.nih.gov/compound/%d", cid) },
    organisms = sprintf("https://www.ncbi.nlm.nih.gov/Taxonomy/Browser/wwwtax.cgi?id=%s", enc(id)),
    process = , component = , `function` = sprintf("https://www.ebi.ac.uk/QuickGO/term/%s", enc(id)),
    diseases = sprintf("https://disease-ontology.org/?id=%s", enc(id)),
    phenotypes = sprintf("https://www.informatics.jax.org/vocab/mp_ontology/%s", enc(id)),
    tissues = , environments = sprintf("https://www.ebi.ac.uk/ols4/search?q=%s", enc(id)),
    "")
}

#' Named entities of a document's text: one row per (name, kind, id), with a link.
#' `kinds`: any of names(EXTRACT_KINDS); genes/proteins are those of `species`.
extract_document_entities <- function(text, species, kinds = names(EXTRACT_KINDS)) {
  kinds <- intersect(as.character(unlist(kinds)), names(EXTRACT_KINDS))
  if (!length(kinds)) stop("Choose at least one kind of entity.")
  codes <- vapply(kinds, function(k) if (k == "genes") as.integer(species) else EXTRACT_KINDS[[k]]$code, integer(1))
  res <- extract_entities(text, species, codes, strict = TRUE)
  if (is.null(res) || !nrow(res)) return(data.frame(name = character(0), kind = character(0), id = character(0), url = character(0)))
  kindOf <- stats::setNames(kinds, as.character(codes))[as.character(res$Type)]
  df <- data.frame(name = trimws(as.character(res$Name)), kind = unname(kindOf), id = trimws(as.character(res$ID)), stringsAsFactors = FALSE)
  df <- unique(df[!is.na(df$kind) & nzchar(df$name) & nzchar(df$id), , drop = FALSE])
  df$url <- mapply(extract_entity_link, df$kind, df$id, USE.NAMES = FALSE)
  rownames(df) <- NULL
  df
}


# ---- What a tagged entity is: a short summary from the database that defines it -------------

.entity_summary_cache <- new.env()
ENTITY_SUMMARY_SOURCES <- c(genes = "NCBI Gene (via MyGene.info)", chemicals = "PubChem", organisms = "ENA taxonomy",
                            process = "Gene Ontology (EBI OLS)", component = "Gene Ontology (EBI OLS)", `function` = "Gene Ontology (EBI OLS)",
                            tissues = "BRENDA Tissue Ontology (EBI OLS)", diseases = "Disease Ontology (EBI OLS)",
                            environments = "Environment Ontology (EBI OLS)", phenotypes = "EBI OLS")

.json_get <- function(url, query = NULL) jsonlite::fromJSON(.http_text(url, query, timeout = 20), simplifyVector = FALSE)
.first_text <- function(x) { x <- unlist(x); x <- x[!is.na(x) & nzchar(trimws(x))]; if (length(x)) trimws(x[[1]]) else "" }

.summary_gene <- function(id) {
  if (grepl("-miR-|-let-", id, ignore.case = TRUE)) return(list(title = id, summary = "A microRNA (see miRBase for its sequence and targets).", sourceUrl = ""))
  pid <- sub("^[0-9]+\\.", "", id)                                       # STRING IDs carry the taxid: 10090.ENSMUSP...
  q <- if (grepl("^ENS[A-Z]*P[0-9]", pid)) paste0("ensembl.protein:", pid) else pid
  hit <- .json_get(MYGENE_API, list(q = q, fields = "symbol,name,summary,entrezgene", size = 1))$hits
  if (!length(hit)) return(list(title = id, summary = "", sourceUrl = ""))
  h <- hit[[1]]
  list(title = paste0(h$symbol %||% id, if (!is.null(h$name)) paste0(" \u2014 ", h$name) else ""), summary = .first_text(h$summary),
       sourceUrl = if (!is.null(h$entrezgene)) sprintf("https://www.ncbi.nlm.nih.gov/gene/%s", h$entrezgene) else "")
}

.summary_chemical <- function(id) {
  cid <- suppressWarnings(as.integer(sub("^CID[ms]?0*", "", id)))
  if (is.na(cid)) stop("Not a PubChem compound ID.")
  info <- .json_get(sprintf("https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/%d/description/JSON", cid))$InformationList$Information
  title <- .first_text(lapply(info, `[[`, "Title"))
  ds <- Filter(function(i) !is.null(i$Description), info)
  src <- vapply(ds, function(i) i$DescriptionSourceName %||% "", "")
  # ChEBI says what the compound is; other sources often give only a hazard or regulatory note.
  pick <- c(which(src == "ChEBI"), grep("NCI Thesaurus|DrugBank|LiverTox|MeSH", src), seq_along(ds))[1]
  list(title = if (nzchar(title)) title else id, summary = if (length(ds)) .first_text(ds[[pick]]$Description) else "",
       source = if (length(ds)) paste0("PubChem (", src[pick], ")") else "PubChem",
       sourceUrl = sprintf("https://pubchem.ncbi.nlm.nih.gov/compound/%d", cid))
}

.summary_organism <- function(id) {
  if (!grepl("^[0-9]+$", id)) stop("Not an NCBI Taxonomy ID.")
  t <- .json_get(sprintf("https://www.ebi.ac.uk/ena/taxonomy/rest/tax-id/%s", id))
  lineage <- sub(";\\s*$", "", t$lineage %||% "")
  list(title = paste0(t$scientificName %||% id, if (!is.null(t$commonName)) paste0(" (", t$commonName, ")") else ""),
       summary = paste0(tools::toTitleCase(t$rank %||% "taxon"), if (nzchar(lineage)) paste0(" \u00b7 lineage: ", lineage) else ""),
       sourceUrl = sprintf("https://www.ncbi.nlm.nih.gov/Taxonomy/Browser/wwwtax.cgi?id=%s", id))
}

.summary_term <- function(id) {
  prefix <- sub(":.*$", "", id)
  if (!grepl("^[A-Za-z]+:[A-Za-z0-9_]+$", id)) stop("Not an ontology term ID.")
  # The term from its own ontology (other ontologies import it, often without a definition).
  terms <- tryCatch(.json_get(sprintf("https://www.ebi.ac.uk/ols4/api/ontologies/%s/terms", tolower(prefix)), list(obo_id = id))$`_embedded`$terms,
                    error = function(e) NULL)
  if (!length(terms)) {
    all <- .json_get("https://www.ebi.ac.uk/ols4/api/terms", list(obo_id = id, size = 100))$`_embedded`$terms
    def <- Filter(function(t) isTRUE(t$is_defining_ontology), all)
    terms <- if (length(def)) def else all
  }
  if (!length(terms)) return(list(title = id, summary = "", sourceUrl = ""))
  t <- terms[[1]]
  list(title = t$label %||% id, summary = .first_text(t$description), source = paste0("EBI OLS (", toupper(t$ontology_prefix %||% prefix), ")"),
       sourceUrl = sprintf("https://www.ebi.ac.uk/ols4/search?q=%s", utils::URLencode(id, reserved = TRUE)))
}

#' A short description of a tagged entity: genes from MyGene.info (NCBI Gene summary), chemicals
#' from PubChem (ChEBI's description first), organisms from ENA taxonomy (rank and lineage), GO,
#' disease, tissue, environment and phenotype terms from their ontology in EBI OLS. Returns
#' list(kind, id, title, summary, source, sourceUrl); summary is "" when the source has none.
extract_entity_summary <- function(kind, id) {
  kind <- as.character(kind %||% "")[1]; id <- trimws(as.character(id %||% "")[1])
  if (!kind %in% names(EXTRACT_KINDS)) stop("Unknown entity type.")
  if (!grepl("^[A-Za-z0-9:._-]{1,80}$", id)) stop("Invalid entity ID.")
  key <- paste(kind, id)
  hit <- .entity_summary_cache[[key]]
  if (!is.null(hit)) return(hit)
  s <- switch(kind, genes = .summary_gene(id), chemicals = .summary_chemical(id), organisms = .summary_organism(id), .summary_term(id))
  # [[ ]], not $: s$source would partially match s$sourceUrl.
  out <- list(kind = kind, id = id, title = s[["title"]] %||% id, summary = substr(s[["summary"]] %||% "", 1, 2000),
              source = s[["source"]] %||% ENTITY_SUMMARY_SOURCES[[kind]], sourceUrl = s[["sourceUrl"]] %||% "")
  if (length(ls(.entity_summary_cache)) >= 5000) rm(list = ls(.entity_summary_cache), envir = .entity_summary_cache)
  .entity_summary_cache[[key]] <- out
  out
}

# ---- Other identifiers of tagged entities -------------------------------------------------
# EXTRACT names genes by their STRING/Ensembl protein ID and chemicals by PubChem CID. For the
# entity tables and exports these get their other common IDs: NCBI Gene, symbol, Ensembl gene,
# UniProt and the organism's own database (HGNC, MGI, RGD, ...) from MyGene.info; ChEBI, ChEMBL,
# DrugBank, CAS and InChIKey from PubChem. Asked in batches and kept for the session.
.entity_xref_cache <- new.env()

.xref <- function(db, id, url) list(db = db, id = as.character(id), url = url)

#' A gene's other IDs from one MyGene.info hit (a list as parsed from its JSON).
#' `query`: the protein ID asked (ENSMUSP...): only Ensembl genes of the same assembly prefix (ENSMUSG...) are kept.
gene_xrefs_from_hit <- function(h, query = "") {
  if (is.null(h) || isTRUE(h$notfound)) return(list())
  enc <- function(x) utils::URLencode(as.character(x), reserved = TRUE)
  ids <- function(x) unique(as.character(unlist(x)))
  out <- list()
  if (!is.null(h$symbol)) out[[length(out) + 1]] <- .xref("Symbol", h$symbol, "")
  if (!is.null(h$entrezgene)) out[[length(out) + 1]] <- .xref("NCBI Gene", h$entrezgene, sprintf("https://www.ncbi.nlm.nih.gov/gene/%s", enc(h$entrezgene)))
  ens <- h$ensembl; ensg <- ids(if (is.null(names(ens))) lapply(ens, `[[`, "gene") else ens$gene)
  if (grepl("^ENS[A-Z]*P[0-9]", query)) { same <- ensg[startsWith(ensg, paste0(sub("P[0-9]+$", "", query), "G"))]; if (length(same)) ensg <- same }
  for (g in ensg) out[[length(out) + 1]] <- .xref("Ensembl gene", g, sprintf("https://www.ensembl.org/id/%s", enc(g)))
  for (u in ids(h$uniprot$`Swiss-Prot`)) out[[length(out) + 1]] <- .xref("UniProt", u, sprintf("https://www.uniprot.org/uniprotkb/%s", enc(u)))
  if (!length(h$uniprot$`Swiss-Prot`)) for (u in head(ids(h$uniprot$TrEMBL), 3)) out[[length(out) + 1]] <- .xref("UniProt (TrEMBL)", u, sprintf("https://www.uniprot.org/uniprotkb/%s", enc(u)))
  if (!is.null(h$HGNC)) out[[length(out) + 1]] <- .xref("HGNC", paste0("HGNC:", h$HGNC), sprintf("https://www.genenames.org/data/gene-symbol-report/#!/hgnc_id/HGNC:%s", enc(h$HGNC)))
  if (!is.null(h$MGI)) out[[length(out) + 1]] <- .xref("MGI", h$MGI, sprintf("https://www.informatics.jax.org/marker/%s", enc(h$MGI)))
  if (!is.null(h$RGD)) out[[length(out) + 1]] <- .xref("RGD", paste0("RGD:", sub("^RGD:", "", h$RGD)), sprintf("https://rgd.mcw.edu/rgdweb/report/gene/main.html?id=%s", enc(sub("^RGD:", "", h$RGD))))
  for (db in c("ZFIN", "FLYBASE", "WormBase", "SGD", "TAIR")) if (!is.null(h[[db]])) {
    v <- ids(h[[db]])[1]
    out[[length(out) + 1]] <- .xref(c(ZFIN = "ZFIN", FLYBASE = "FlyBase", WormBase = "WormBase", SGD = "SGD", TAIR = "TAIR")[[db]], v, "")
  }
  out
}

#' A compound's other IDs from its PubChem synonyms and InChIKey.
chemical_xrefs_from_synonyms <- function(cid, synonyms, inchikey = NULL) {
  syn <- as.character(unlist(synonyms))
  pick <- function(re) { m <- grep(re, syn, value = TRUE, perl = TRUE); if (length(m)) m[[1]] else NULL }
  out <- list(.xref("PubChem CID", cid, sprintf("https://pubchem.ncbi.nlm.nih.gov/compound/%s", cid)))
  if (!is.null(x <- pick("^CHEBI:[0-9]+$"))) out[[length(out) + 1]] <- .xref("ChEBI", x, sprintf("https://www.ebi.ac.uk/chebi/searchId.do?chebiId=%s", x))
  if (!is.null(x <- pick("^CHEMBL[0-9]+$"))) out[[length(out) + 1]] <- .xref("ChEMBL", x, sprintf("https://www.ebi.ac.uk/chembl/explore/compound/%s", x))
  if (!is.null(x <- pick("^DB[0-9]{5}$"))) out[[length(out) + 1]] <- .xref("DrugBank", x, sprintf("https://go.drugbank.com/drugs/%s", x))
  if (!is.null(x <- pick("^[1-9][0-9]{1,6}-[0-9]{2}-[0-9]$"))) out[[length(out) + 1]] <- .xref("CAS", x, "")
  if (length(inchikey) && nzchar(inchikey %||% "")) out[[length(out) + 1]] <- .xref("InChIKey", inchikey, "")
  out
}

.gene_xrefs <- function(ids, taxid) {
  q <- sub("^[0-9]+\\.", "", ids)                       # STRING IDs carry the taxid: 10090.ENSMUSP...
  out <- stats::setNames(vector("list", length(ids)), ids)
  for (chunk in split(seq_along(ids), ceiling(seq_along(ids) / 500))) {
    resp <- httr::POST(MYGENE_API, encode = "form", httr::timeout(60), body = list(
      q = paste(q[chunk], collapse = ","), species = as.character(as.integer(taxid)), size = "1",
      scopes = "ensembl.protein,ensembl.gene,entrezgene,uniprot,symbol,locus_tag",
      fields = "symbol,entrezgene,ensembl.gene,uniprot,HGNC,MGI,RGD,ZFIN,FLYBASE,WormBase,SGD,TAIR"))
    if (httr::status_code(resp) >= 400) stop(sprintf("MyGene.info answered with HTTP %d.", httr::status_code(resp)))
    hits <- jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
    byQuery <- list()
    for (h in hits) { k <- as.character(h$query %||% ""); if (is.null(byQuery[[k]])) byQuery[[k]] <- h }
    for (i in chunk) out[[ids[i]]] <- gene_xrefs_from_hit(byQuery[[q[i]]], q[i])
  }
  out
}

#' Chemicals' other IDs from PubChem, in chunks of 100 CIDs. A chunk PubChem did not answer
#' (HTTP error, throttling, timeout) still gets its PubChem CID, and its IDs are listed in
#' attr(out, "failed") so they are neither cached nor reported as complete.
.chemical_xrefs <- function(ids, json_get = .json_get) {
  cid <- suppressWarnings(as.integer(sub("^CID[ms]?0*", "", ids)))
  out <- stats::setNames(lapply(ids, function(i) list()), ids)
  failed <- character(0)
  ok <- which(!is.na(cid))
  for (chunk in split(ok, ceiling(seq_along(ok) / 100))) {
    cids <- paste(unique(cid[chunk]), collapse = ",")
    ask <- function(url) tryCatch(list(ok = TRUE, value = json_get(url)), error = function(e) list(ok = FALSE, value = list()))
    syn <- ask(sprintf("https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/%s/synonyms/JSON", cids))
    key <- ask(sprintf("https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/%s/property/InChIKey/JSON", cids))
    if (!syn$ok || !key$ok) failed <- c(failed, ids[chunk])
    synList <- syn$value$InformationList$Information %||% list()
    keyList <- key$value$PropertyTable$Properties %||% list()
    synOf <- stats::setNames(lapply(synList, `[[`, "Synonym"), vapply(synList, function(s) as.character(s$CID %||% ""), ""))
    keyOf <- stats::setNames(lapply(keyList, function(k) k$InChIKey %||% ""), vapply(keyList, function(k) as.character(k$CID %||% ""), ""))
    for (i in chunk) out[[ids[i]]] <- chemical_xrefs_from_synonyms(cid[i], synOf[[as.character(cid[i])]], keyOf[[as.character(cid[i])]])
  }
  attr(out, "failed") <- failed
  out
}

#' Other IDs of tagged entities: { id: [ {db, id, url}, ... ] } for genes (of `taxid`) and chemicals;
#' other kinds already carry their usual ID (GO, NCBI Taxonomy, DOID, BTO, ENVO, HP/MP) and get none.
#' Only successful look-ups are cached; IDs whose look-up failed are in attr(out, "failed") and are
#' asked again next time. `lookup` (kind, ids, taxid) replaces the web services in tests.
extract_entity_xrefs <- function(kind, ids, taxid = 9606L, lookup = NULL) {
  ids <- unique(trimws(as.character(unlist(ids)))); ids <- ids[grepl("^[A-Za-z0-9:._-]{1,80}$", ids)]
  empty <- structure(stats::setNames(list(), character(0)), failed = character(0))
  if (!kind %in% c("genes", "chemicals") || !length(ids)) return(empty)
  if (length(ids) > 5000) stop("At most 5,000 IDs at a time.")
  keys <- paste(kind, taxid, ids)
  have <- vapply(keys, function(k) !is.null(.entity_xref_cache[[k]]), TRUE)
  got <- list(); failed <- character(0)
  if (any(!have)) {
    todo <- ids[!have]
    got <- if (!is.null(lookup)) lookup(kind, todo, taxid) else if (kind == "genes") .gene_xrefs(todo, taxid) else .chemical_xrefs(todo)
    failed <- intersect(todo, as.character(attr(got, "failed")))
    if (length(ls(.entity_xref_cache)) >= 50000) rm(list = ls(.entity_xref_cache), envir = .entity_xref_cache)
    for (id in setdiff(todo, failed)) .entity_xref_cache[[paste(kind, taxid, id)]] <- got[[id]] %||% list()
  }
  out <- stats::setNames(lapply(seq_along(ids), function(i) .entity_xref_cache[[keys[i]]] %||% got[[ids[i]]] %||% list()), ids)
  attr(out, "failed") <- failed
  out
}

#' The /textmining/xrefs answer: { xrefs: { id: [...] }, failed: [IDs whose other IDs could not be looked up] }.
entity_xrefs_answer <- function(kind, ids, taxid = 9606L, lookup = NULL) {
  x <- extract_entity_xrefs(kind, ids, taxid, lookup)
  failed <- as.character(attr(x, "failed"))
  attr(x, "failed") <- NULL
  list(xrefs = x, failed = I(failed))
}
