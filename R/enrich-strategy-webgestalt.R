# =============================================================================
# WebGestalt ORA Strategy
# =============================================================================
#
# Implements Over-Representation Analysis using the WebGestalt API.
#
# Dependencies:
#   - config.R (for ToolId, ParadigmId, ORGANISMS, TOOLS, ENRICHMENT_DF_COLNAMES)
#   - enrich-strategy-base.R (for EnrichmentStrategy, strategyRegistry)
#   - WebGestaltR package
#
# =============================================================================

WebGestaltORAStrategy <- R6::R6Class("WebGestaltORAStrategy",

  inherit = EnrichmentStrategy,

  public = list(
    initialize = function() {
      super$initialize(ToolId$WEBGESTALT, ParadigmId$ORA)
    },

    run = function(inputList, organism, backgroundList, params) {
      # Get datasource codes from tool config
      toolConfig <- TOOLS[[self$toolId]]
      datasourceCodes <- toolConfig$datasourceCodes
      datasources <- as.character(datasourceCodes[params$datasources])
      datasources <- datasources[!is.na(datasources)]

      if (length(datasources) == 0) {
        return(NULL)
      }

      # Get organism short name (WebGestalt uses different name for dog)
      organismName <- ORGANISMS[ORGANISMS$taxid == organism, ]$short_name
      if (organismName == "clfamiliaris") {
        organismName <- "cfamiliaris"
      }

      # Determine namespace
      namespace <- if (!is.null(params$namespace) && params$namespace != "USERINPUT") {
        "entrezgene"
      } else {
        "genesymbol"
      }

      # Determine significance method
      metric <- params$metric
      if (metric == "top") {
        sigMethod <- "top"
        fdrMethod <- "BH"
      } else {
        sigMethod <- "fdr"
        fdrMethod <- metric
      }

      # Determine background
      if (is.null(backgroundList)) {
        referenceSet <- "genome"
        referenceGene <- NULL
        referenceGeneType <- NULL
      } else {
        referenceSet <- NULL
        referenceGene <- backgroundList
        referenceGeneType <- namespace
      }

      # Call WebGestalt API
      result <- suppressWarnings(WebGestaltR::WebGestaltR(
        organism = organismName,
        enrichDatabase = datasources,
        interestGene = inputList,
        interestGeneType = namespace,
        referenceGene = referenceGene,
        referenceGeneType = referenceGeneType,
        referenceSet = referenceSet,
        sigMethod = sigMethod,
        fdrMethod = fdrMethod,
        fdrThr = as.numeric(params$threshold),
        topThr = 100,
        isOutput = FALSE,
        hostName = "https://www.webgestalt.org/"
      ))

      if (!private$isResultValid(result)) {
        return(NULL)
      }

      # Calculate background size (after the results: a failed lookup only leaves it unknown)
      backgroundSize <- if (is.null(backgroundList)) {
        private$getWebgestaltBackgroundSize(organism = organismName)
      } else {
        length(backgroundList)
      }

      # Parse result
      result <- private$parseResult(result, length(inputList), params$datasources, fdrMethod)

      # Filter by datasources
      if (!is.null(params$datasources) && length(params$datasources) > 0) {
        result <- result[result$Source %in% params$datasources, ]
      }

      if (nrow(result) == 0) {
        return(NULL)
      }

      # Return structured result
      return(list(
        result = result,
        backgroundSize = backgroundSize
      ))
    },

    convertIDs = function(geneList, organism, targetNamespace) {
      return(geneList)
    }
  ),

  private = list(
    parseResult = function(result, numInputs, selectedDatasources, fdrMethod = "BH") {
      toolConfig <- TOOLS[[self$toolId]]
      datasourceCodes <- toolConfig$datasourceCodes

      if (is.null(result$database)) {
        result$database <- as.character(datasourceCodes[selectedDatasources])
      }
      result$database <- private$unlistDatasourceCodes(result$database, datasourceCodes)

      if (is.null(result$userId)) {
        result$userId <- result$overlapId
      }
      result$userId <- gsub(";", ",", result$userId)
      result$querySize <- numInputs

      # Report the corrected p-value (WebGestalt filters on it); adjust per database if it is missing.
      if (is.null(result$FDR)) {
        result$FDR <- stats::ave(as.numeric(result$pValue), result$database, FUN = function(p) stats::p.adjust(p, method = fdrMethod))
      }

      # Term_ID stays a plain ID: the session adds the database links. WebGestalt's own
      # link (http(s) only) is kept for sources Flame has no link for (e.g. GLAD4U).
      termLink <- if (!is.null(result$link)) ifelse(grepl("^https?://", result$link, ignore.case = TRUE), as.character(result$link), NA_character_) else rep(NA_character_, nrow(result))

      result <- result[, c(
        "database", "geneSet", "description", "FDR",
        "size", "querySize", "overlap", "userId"
      )]
      colnames(result) <- ENRICHMENT_DF_COLNAMES
      result <- private$mapKEGGIds(result)

      # Add Term_ID_noLinks column (formatResultTable checks for this)
      result$Term_ID_noLinks <- result$Term_ID
      result$Term_Link <- termLink

      return(result)
    },

    # -------------------------------------------------------------------------
    # WebGestalt-specific helper methods
    # -------------------------------------------------------------------------

    # Protein-coding genes, not the whole "genome" set that is analysed: WebGestalt tests against the
    # reference genes that have annotations, which is close to this count (the full set adds about
    # 40,000 mostly unannotated non-coding genes in human). NULL when the lookup fails.
    getWebgestaltBackgroundSize = function(organism = "hsapiens", referenceSet = "genome_protein-coding") {
      url <- sprintf("https://www.webgestalt.org/api/reference?organism=%s&referenceSet=%s", organism, referenceSet)
      tryCatch({
        x <- read.csv(url(url), header = FALSE)
        length(x$V1)
      }, error = function(e) {
        warning("The WebGestalt reference size could not be fetched, so fold enrichment is left empty: ", conditionMessage(e), call. = FALSE)
        NULL
      })
    }
  )
)

# Register the strategy
strategyRegistry$register(ToolId$WEBGESTALT, ParadigmId$ORA, WebGestaltORAStrategy$new())
