# =============================================================================
# Enrichr ORA Strategy
# =============================================================================
#
# Implements Over-Representation Analysis using the Enrichr API.
#
# Dependencies:
#   - config.R (for ToolId, ParadigmId, ORGANISMS, TOOLS, ENRICHMENT_DF_COLNAMES)
#   - enrich-strategy-base.R (for EnrichmentStrategy, strategyRegistry)
#   - enrichR package
#   - tidyr package
#
# =============================================================================

EnrichRORAStrategy <- R6::R6Class("EnrichRORAStrategy",

  inherit = EnrichmentStrategy,

  public = list(
    initialize = function() {
      super$initialize(ToolId$ENRICHR, ParadigmId$ORA)
    },

    run = function(inputList, organism, backgroundList, params) {
      phase <- "init"
      tryCatch({
        phase <- "init-options"
        private$ensureEnrichrOptions()

        # Normalize API inputs to strict character vectors to avoid enrichR type errors.
        phase <- "normalize-inputs"
        inputList <- as.character(unlist(inputList, use.names = FALSE))
        inputList <- trimws(inputList)
        inputList <- unique(inputList[!is.na(inputList) & nzchar(inputList)])
        if (length(inputList) == 0) {
          warning("No valid input IDs after normalization for enrichR")
          return(NULL)
        }

        # Get organism short name
        phase <- "resolve-organism"
        shortCandidates <- as.character(ORGANISMS[ORGANISMS$taxid == organism, ]$short_name)
        shortCandidates <- shortCandidates[!is.na(shortCandidates) & nzchar(shortCandidates)]
        shortName <- if (length(shortCandidates) > 0) shortCandidates[[1]] else "hsapiens"

        # Set up enrichR site based on organism
        phase <- "set-site"
        site <- private$getEnrichrSite(shortName)
        enrichR::setEnrichrSite(site)

        # Get database codes for selected datasources
        phase <- "resolve-databases"
        databases <- private$getDatabaseCodes(shortName, params$datasources)
        databases <- as.character(unlist(databases, use.names = FALSE))
        databases <- unique(databases[!is.na(databases) & nzchar(databases)])

        if (length(databases) == 0) {
          warning("No valid enrichR databases selected")
          return(NULL)
        }

        # Call enrichR API
        phase <- "api-call"
        result <- enrichr_query(inputList, databases)

        # Combine results from all databases
        phase <- "bind-results"
        enrichrResult <- do.call(rbind, result)

        # Filter by significance threshold
        phase <- "threshold-filter"
        threshold <- as.numeric(params$threshold)
        enrichrResult <- enrichrResult[enrichrResult$Adjusted.P.value <= threshold, ]

        # Background size: number of distinct genes in the selected libraries (Enrichr's geneCoverage),
        # the largest one when several are selected. Only for human Enrichr; NULL (tool default) otherwise.
        phase <- "background-size"
        backgroundSize <- private$getEnrichrBackgroundSize(site, databases)

        # Check if we have valid results
        phase <- "validate"
        if (!private$isResultValid(enrichrResult)) {
          return(NULL)
        }

        # Parse results into standard format
        phase <- "parse"
        enrichrResult <- private$parseResult(enrichrResult, length(inputList), shortName, inputList)

        # Filter by datasources
        phase <- "datasource-filter"
        if (!is.null(params$datasources) && length(params$datasources) > 0) {
          enrichrResult <- enrichrResult[enrichrResult$Source %in% params$datasources, ]
        }

        if (nrow(enrichrResult) == 0) {
          return(NULL)
        }

        # Return structured result
        return(list(
          result = enrichrResult,
          backgroundSize = backgroundSize
        ))
      }, error = function(e) {
        warning(
          paste0(
            "enrichR strategy error at phase '", phase, "': ",
            conditionMessage(e),
            " | organism=", as.character(organism),
            " | datasources=", paste(as.character(params$datasources %||% character(0)), collapse = ",")
          )
        )
        return(NULL)
      })
    },

    # enrichR uses gene symbols directly - no conversion needed
    convertIDs = function(geneList, organism, targetNamespace) {
      return(geneList)
    }
  ),

  private = list(
    # -------------------------------------------------------------------------
    # Term parsing patterns (configuration)
    # -------------------------------------------------------------------------
    termPatterns = list(
      GO = list(dbPattern = "^GO:", separator = " \\(GO:", idPrefix = "GO:", trimSuffix = TRUE),
      KEGG_HUMAN = list(dbPattern = "^KEGG$", separator = " Homo sapiens ", idPrefix = "", trimSuffix = FALSE),
      REAC = list(dbPattern = "^REAC$", separator = " R-", idPrefix = "R-", trimSuffix = FALSE),
      WP = list(dbPattern = "^WP$", separator = "WP", idPrefix = "WP", trimSuffix = FALSE),
      PANTHER = list(dbPattern = "^PANTHER Pathways$", separator = " Homo sapiens ", idPrefix = "", trimSuffix = FALSE),
      DO = list(dbPattern = "^DO$", separator = "\\(DOID:", idPrefix = "DOID:", trimSuffix = TRUE),
      WBP = list(dbPattern = "^WBP$", separator = "_WBPhenotype:", idPrefix = "WBPhenotype:", trimSuffix = FALSE),
      WBBT = list(dbPattern = "^WBBT$", separator = "\\(WBbt:", idPrefix = "WBbt:", trimSuffix = TRUE),
      ORPHA = list(dbPattern = "^ORPHA$", separator = " ORPHA:", idPrefix = "ORPHA:", trimSuffix = FALSE),
      MGI_MOUSE = list(dbPattern = "^MGI$", separator = " \\(MP:", idPrefix = "MP:", trimSuffix = TRUE),
      MGI_OX = list(dbPattern = "^MGI$", separator = " MP:", idPrefix = "MP:", trimSuffix = FALSE),
      HP = list(dbPattern = "^HP$", separator = " \\(HP:", idPrefix = "HP:", trimSuffix = TRUE)
    ),

    # -------------------------------------------------------------------------
    # Core private methods
    # -------------------------------------------------------------------------

    getEnrichrSite = function(shortName) {
      toolConfig <- TOOLS[[self$toolId]]
      key <- if (is.null(shortName) || length(shortName) == 0) {
        "hsapiens"
      } else {
        as.character(shortName[[1]])
      }
      if (is.na(key) || !nzchar(key)) key <- "hsapiens"
      site <- toolConfig$organismSites[[key]]
      if (is.null(site)) site <- "Enrichr"
      site <- as.character(site[[1]])
      if (is.na(site) || !nzchar(site)) site <- "Enrichr"
      return(site)
    },

    ensureEnrichrOptions = function() {
      defaultBase <- "https://maayanlab.cloud/"
      defaultSites <- c("Enrichr", "FlyEnrichr", "WormEnrichr", "YeastEnrichr", "FishEnrichr", "OxEnrichr")

      sitesBase <- getOption("enrichR.sites.base.address")
      if (!is.character(sitesBase) || length(sitesBase) == 0 || is.na(sitesBase[1]) || !nzchar(sitesBase[1])) {
        options(enrichR.sites.base.address = defaultBase)
      } else {
        options(enrichR.sites.base.address = as.character(sitesBase[1]))
      }

      sites <- getOption("enrichR.sites")
      if (!is.character(sites) || length(sites) == 0) {
        options(enrichR.sites = defaultSites)
      } else {
        sites <- as.character(sites)
        sites <- sites[!is.na(sites) & nzchar(sites)]
        options(enrichR.sites = if (length(sites) > 0) unique(sites) else defaultSites)
      }

      quiet <- getOption("enrichR.quiet")
      if (!is.logical(quiet) || length(quiet) == 0 || is.na(quiet[1])) {
        options(enrichR.quiet = FALSE)
      } else {
        options(enrichR.quiet = isTRUE(quiet[1]))
      }

      live <- getOption("enrichR.live")
      if (!is.logical(live) || length(live) == 0 || is.na(live[1])) {
        options(enrichR.live = FALSE)
      } else {
        options(enrichR.live = isTRUE(live[1]))
      }
    },

    getDatabaseCodes = function(shortName, selectedDatasources) {
      toolConfig <- TOOLS[[self$toolId]]
      orgKey <- if (is.null(shortName) || length(shortName) == 0) {
        "hsapiens"
      } else {
        as.character(shortName[[1]])
      }
      if (is.na(orgKey) || !nzchar(orgKey)) orgKey <- "hsapiens"

      datasourceCodes <- toolConfig$organismDatasourceCodes[[orgKey]]
      if (is.null(datasourceCodes)) {
        datasourceCodes <- toolConfig$organismDatasourceCodes[["hsapiens"]]
      }
      if (is.null(datasourceCodes) || length(datasourceCodes) == 0) {
        return(character(0))
      }

      selected <- as.character(unlist(selectedDatasources, use.names = FALSE))
      selected <- selected[!is.na(selected) & nzchar(selected)]
      if (length(selected) == 0) {
        return(character(0))
      }

      selected <- intersect(selected, names(datasourceCodes))
      if (length(selected) == 0) {
        return(character(0))
      }

      databases <- as.character(unlist(datasourceCodes[selected], use.names = FALSE))
      databases <- unique(databases[!is.na(databases) & nzchar(databases)])
      return(databases)
    },

    parseResult = function(enrichrResult, numInputs, shortName, inputIds = NULL) {
      # Add database column from rownames
      enrichrResult$database <- sapply(strsplit(rownames(enrichrResult), "\\."), "[[", 1)
      rownames(enrichrResult) <- NULL

      # Convert database codes back to display names
      toolConfig <- TOOLS[[self$toolId]]
      datasourceCodes <- toolConfig$organismDatasourceCodes[[shortName]]
      if (is.null(datasourceCodes)) {
        datasourceCodes <- toolConfig$organismDatasourceCodes[["hsapiens"]]
      }
      enrichrResult$database <- private$unlistDatasourceCodes(enrichrResult$database, datasourceCodes)

      enrichrResult$querySize <- numInputs
      enrichrResult$Genes <- gsub(";", ",", enrichrResult$Genes)
      # Enrichr upper-cases gene names (Trp53 -> TRP53): give hits back the case they were sent in.
      if (length(inputIds)) {
        caseMap <- stats::setNames(inputIds, toupper(inputIds)); caseMap <- caseMap[!duplicated(names(caseMap))]
        enrichrResult$Genes <- vapply(strsplit(as.character(enrichrResult$Genes), ",", fixed = TRUE), function(g) {
          if (all(is.na(g))) return(NA_character_)
          back <- unname(caseMap[toupper(g)]); back[is.na(back)] <- g[is.na(back)]; paste(back, collapse = ",")
        }, character(1))
      }

      # Split overlap column
      enrichrResult <- tidyr::separate(
        enrichrResult,
        Overlap,
        c("overlap", "size"),
        sep = "\\/"
      )
      enrichrResult$overlap <- as.numeric(enrichrResult$overlap)
      enrichrResult$size <- as.numeric(enrichrResult$size)

      # Parse term IDs
      result <- private$splitEnrichrTermIds(enrichrResult, shortName)
      enrichrResult$Term <- result$terms
      enrichrResult$TermId <- result$ids
      enrichrResult <- private$lookupMissingIds(enrichrResult, shortName)

      # Select and rename columns to standard format
      enrichrResult <- enrichrResult[, c(
        "database", "TermId", "Term", "Adjusted.P.value",
        "size", "querySize", "overlap", "Genes"
      )]
      colnames(enrichrResult) <- ENRICHMENT_DF_COLNAMES

      # Map KEGG IDs
      enrichrResult <- private$mapKEGGIds(enrichrResult)

      return(enrichrResult)
    },

    # -------------------------------------------------------------------------
    # enrichR-specific helper methods
    # -------------------------------------------------------------------------

    getEnrichrBackgroundSize = function(site, selected_dbs) {
      if (!identical(site, "Enrichr")) {
        return(NULL)
      }

      dbs_all <- tryCatch(
        enrichR::listEnrichrDbs(),
        error = function(e) {
          warning(
            paste0(
              "Unable to fetch EnrichR database statistics: ",
              conditionMessage(e)
            )
          )
          NULL
        }
      )

      if (is.null(dbs_all) || !is.data.frame(dbs_all) || nrow(dbs_all) == 0) {
        return(NULL)
      }
      # geneCoverage = distinct genes in the library; numTerms (gene sets) is not a gene background.
      if (!("libraryName" %in% names(dbs_all)) || !("geneCoverage" %in% names(dbs_all))) {
        return(NULL)
      }

      selected <- as.character(unlist(selected_dbs, use.names = FALSE))
      selected <- selected[!is.na(selected) & nzchar(selected)]
      if (length(selected) == 0) {
        return(NULL)
      }

      matched <- dbs_all$libraryName %in% selected
      if (!any(matched)) {
        return(NULL)
      }

      geneSizes <- suppressWarnings(as.numeric(dbs_all$geneCoverage[matched]))
      geneSizes <- geneSizes[is.finite(geneSizes) & geneSizes > 0]
      if (length(geneSizes) == 0) {
        return(NULL)
      }

      max(geneSizes)
    },

    parseEnrichrTermsForDb = function(enrichrResult, config) {
      if (is.null(config$dbPattern) ||
          length(config$dbPattern) == 0 ||
          !is.character(config$dbPattern) ||
          is.na(config$dbPattern[1]) ||
          !nzchar(config$dbPattern[1])) {
        return(list(terms = c(), ids = c()))
      }

      patternHits <- tryCatch(
        grep(config$dbPattern, enrichrResult$database),
        error = function(e) {
          warning(
            paste0(
              "enrichR term parse pattern failure: pattern=",
              as.character(config$dbPattern[1]),
              " | message=", conditionMessage(e)
            )
          )
          integer(0)
        }
      )

      items <- enrichrResult[patternHits, ]$Term
      if (identical(items, character(0))) {
        return(list(terms = c(), ids = c()))
      }

      if (!is.null(config$parseMode) && config$parseMode == "fixed") {
        if (!is.null(config$termEnd)) {
          terms <- trimws(substr(items, 1, nchar(items) + config$termEnd))
        } else {
          terms <- substr(items, config$termStart, nchar(items))
        }
        ids <- substr(items, nchar(items) + config$idStart + 1, nchar(items) + config$idEnd)
      } else {
        splitList <- strsplit(items, config$separator)
        terms <- sapply(splitList, "[[", 1)
        ids <- sapply(splitList, function(x) if (length(x) > 1) x[[2]] else "")

        if (!is.null(config$trimSuffix) && config$trimSuffix) {
          ids <- substring(ids, 1, nchar(ids) - 1)
        }
        ids <- paste0(config$idPrefix, ids)
      }

      return(list(terms = terms, ids = ids, rows = patternHits))
    },

    # Current KEGG and Reactome libraries (KEGG_2026, Reactome_Pathways_2024, ...) name their terms
    # without database IDs: look the names up in KEGG's and Reactome's own pathway lists, so the
    # terms get real IDs (comparisons, links) and the database's spelling of the name.
    lookupMissingIds = function(enrichrResult, shortName) {
      taxid <- ORGANISMS$taxid[which(ORGANISMS$short_name == shortName)][1]
      fix <- function(db, table, prefixOk) {
        rows <- which(enrichrResult$database == db & !grepl(prefixOk, enrichrResult$TermId))
        if (!length(rows)) return()
        hit <- if (is.null(table)) list(ids = rep(NA_character_, length(rows)), names = enrichrResult$Term[rows])
               else lookup_term_ids(enrichrResult$Term[rows], table)
        ok <- !is.na(hit$ids)
        enrichrResult$TermId[rows[ok]] <<- hit$ids[ok]
        enrichrResult$Term[rows[ok]] <<- hit$names[ok]
        # Names the database no longer has (or Enrichr abbreviated): keep the name as the ID.
        enrichrResult$TermId[rows[!ok]] <<- paste0(db, ":", enrichrResult$Term[rows[!ok]])
      }
      code <- if (!is.na(taxid)) CP_KEGG_CODE[as.character(taxid)] else NA
      if (any(enrichrResult$database == "KEGG") && !is.na(code))
        fix("KEGG", tryCatch(kegg_pathway_names(code), error = function(e) NULL), "[0-9]{5}")
      species <- if (!is.na(taxid)) MSIGDB_SPECIES[as.character(taxid)] else NA
      if (any(enrichrResult$database == "REAC") && !is.na(species))
        fix("REAC", tryCatch(reactome_pathway_names(unname(species)), error = function(e) NULL), "^R-[A-Z]{3}-")
      enrichrResult
    },

    splitEnrichrTermIds = function(enrichrResult, organismShortName) {
      if (is.null(organismShortName)) {
        warning("splitEnrichrTermIds: organismShortName is required")
        return(enrichrResult)
      }

      # Default for libraries whose terms carry no database ID (cell-type
      # markers, drug signatures...): the term name, prefixed by its source.
      terms <- as.character(enrichrResult$Term)
      ids <- paste0(enrichrResult$database, ":", terms)

      patternsToUse <- c("GO", "REAC", "WP", "DO", "WBP", "WBBT", "ORPHA", "HP")

      # Non-human KEGG libraries (YeastEnrichr KEGG_2019) name terms without IDs: keep the full
      # name, lookupMissingIds() then finds the real KEGG ID.
      if (organismShortName == "hsapiens") {
        patternsToUse <- c(patternsToUse, "KEGG_HUMAN", "PANTHER")
      }

      if (organismShortName == "mmusculus") {
        patternsToUse <- c(patternsToUse, "MGI_MOUSE")
      } else {
        patternsToUse <- c(patternsToUse, "MGI_OX")
      }

      for (patternKey in patternsToUse) {
        config <- private$termPatterns[[patternKey]]
        if (!is.null(config)) {
          result <- private$parseEnrichrTermsForDb(enrichrResult, config)
          if (length(result$rows)) {
            terms[result$rows] <- result$terms
            ids[result$rows] <- result$ids
          }
        }
      }

      return(list(terms = terms, ids = ids))
    }
  )
)

# Register the strategy
strategyRegistry$register(ToolId$ENRICHR, ParadigmId$ORA, EnrichRORAStrategy$new())

# ---- Enrichr requests ----------------------------------------------------------
# enrichR::enrichr() keeps the uploaded list in the connection's session and does not check that the upload worked:
# when Enrichr refuses it (HTTP 429, too many requests) and answers the next request, the results of the PREVIOUS list
# of this R process come back. So the list is uploaded here, its results are asked for by its own ID, and every
# answer is checked. Requests refused for the rate limit or a busy server are repeated after a pause.

ENRICHR_RETRY_WAIT <- c(2, 5, 10, 20)

.enrichr_request <- function(send, what, wait = ENRICHR_RETRY_WAIT) {
  for (i in seq_len(length(wait) + 1L)) {
    r <- tryCatch(send(), error = function(e) e)
    code <- if (inherits(r, "error")) NA_integer_ else httr::status_code(r)
    if (identical(as.integer(code), 200L)) return(r)
    if (i > length(wait) || !(is.na(code) || code == 429L || code >= 500L)) break
    Sys.sleep(wait[i])
  }
  stop("Enrichr ", what, if (is.na(code)) paste0(": ", conditionMessage(r)) else sprintf(" (HTTP %d%s).", as.integer(code), if (code == 429L) ", too many requests; try again in a minute" else ""), call. = FALSE)
}

#' Enrichment of a gene list in Enrichr libraries: a list of data frames, one per library, as enrichR::enrichr returns.
enrichr_query <- function(genes, databases, base = getOption("enrichR.base.address"), wait = ENRICHR_RETRY_WAIT) {
  base <- paste0(sub("/+$", "", base), "/")
  up <- .enrichr_request(function() httr::POST(paste0(base, "addList"), encode = "multipart", httr::timeout(120),
    body = list(list = paste(genes, collapse = "\n"), description = "flame")), "did not accept the gene list", wait)
  id <- jsonlite::fromJSON(rawToChar(httr::content(up, "raw")))$userListId
  if (length(id) != 1L || is.na(id)) stop("Enrichr did not accept the gene list.", call. = FALSE)
  id <- format(id, scientific = FALSE, trim = TRUE)
  out <- lapply(databases, function(db) {
    r <- .enrichr_request(function() httr::GET(paste0(base, "export"), httr::timeout(180),
      query = list(userListId = id, filename = "flame", backgroundType = db)), paste("did not return results for", db), wait)
    txt <- gsub("&#39;", "'", enc2utf8(rawToChar(httr::content(r, "raw"))), fixed = TRUE)
    utils::read.table(text = txt, sep = "\t", header = TRUE, quote = "", comment.char = "", stringsAsFactors = FALSE, encoding = "UTF-8")
  })
  stats::setNames(out, databases)
}
