# =============================================================================
# FLAME ORA Enrichment Session
# =============================================================================
#
# Concrete implementation of EnrichmentSession for Over-Representation Analysis.
# Each instance represents one ORA enrichment run and owns ALL its data.
#
# Lifecycle:
# 1. Created by EnrichmentController on submit
# 2. execute() runs full enrichment flow:
#    - Gene conversion
#    - Strategy execution via strategyRegistry
#    - Result transformation
#    - DB link attachment
# 3. EnrichmentController$insertTab() adds tab to results panel
# 4. server() sets up observers for plots/tables
# 5. cleanup() destroys observers when tab closes
#
# Data Ownership (Option B - no globals):
# - Results stored in private$.results (NOT enrichmentResults global)
# - Background size in private$.backgroundSize
# - Arena edgelists in private$.arenaEdgelists
#
# Dependencies:
# - enrich-session-base.R (for EnrichmentSession)
# - enrich-strategy-base.R (for strategyRegistry, ParadigmId)
# - func-tabGeneration.R (for UI generation, temporarily)
#
# =============================================================================

#' ORA Enrichment Session Class
#'
#' Handles Over-Representation Analysis (ORA) enrichment runs.
#' Owns all its data - results are stored in session, NOT globals.
#'
#' @section Results Storage:
#' Results are stored in private$.results (NOT globals).
#' Access via getResults(), hasResults().
#'
ORAEnrichmentSession <- R6::R6Class(
 "ORAEnrichmentSession",
  inherit = EnrichmentSession,

  public = list(
    #' @field background Optional background gene list (AnalyteList)
    background = NULL,

    #' Initialize an ORA Enrichment Session
    #' @param id Character. Unique session ID.
    #' @param runId Character. Run ID for tab panel.
    #' @param uniqueId Integer. Unique counter for Shiny IDs.
    #' @param displayNumber Integer. Display number for tab title.
    #' @param toolName Character. Tool name.
    #' @param organism Integer. Organism taxid.
    #' @param input AnalyteList. Input gene list.
    #' @param background AnalyteList. Optional background gene list.
    #' @param parameters List. Enrichment parameters (datasources, threshold, etc.).
    initialize = function(id, runId, uniqueId, displayNumber, toolName, organism,
                          input, paradigm = NULL, background = NULL, parameters = list()) {
      super$initialize(
        id = id,
        runId = runId,
        uniqueId = uniqueId,
        displayNumber = displayNumber,
        toolName = toolName,
        organism = organism,
        input = input,
        paradigm = paradigm,
        parameters = parameters
      )
      self$background <- background
      private$.arenaEdgelists <- list()
    },

    #' Execute the ORA enrichment
    #'
    #' Full enrichment flow:
    #' 1. Convert gene IDs to tool-specific format
    #' 2. Call strategyRegistry strategy
    #' 3. Transform results (add columns, format)
    #' 4. Sort by -log10Pvalue
    #' 5. Attach database links
    #' 6. Store everything in private fields
    #'
    #' @return Invisible self for chaining
    execute = function() {
      # Get parameters
      params <- private$.parameters
      namespace <- params$namespace

      # Step 1: Convert gene IDs to tool-specific format
      geneIds <- private$.input$getIds()
      flame_progress(0.12, sprintf("Mapping %d identifiers for %s", length(geneIds), self$toolName))
      inputConversionTable <- private$convertGeneIds(geneIds, namespace, private$numericNs(private$.input))

      if (is.null(inputConversionTable) || nrow(inputConversionTable) == 0) {
        warning(sprintf("Gene conversion failed for %s", self$toolName))
        return(invisible(self))
      }

      # Store conversion table and namespace
      private$.conversionTable <- inputConversionTable
      resolvedNamespace <- attr(inputConversionTable, "namespace")
      private$.parameters$namespace <- if (!is.null(resolvedNamespace)) resolvedNamespace else namespace

      # Convert background if provided
      backgroundConversionTable <- NULL
      convertedBackgroundIds <- NULL
      if (!is.null(self$background)) {
        backgroundIds <- self$background$getIds()
        backgroundConversionTable <- private$convertGeneIds(backgroundIds, namespace, private$numericNs(self$background))
        # Stop rather than silently use the genome background while the run says custom.
        if (is.null(backgroundConversionTable) || nrow(backgroundConversionTable) == 0) {
          warning(sprintf("The background list could not be mapped for %s. The run was stopped instead of using the default background.", self$toolName))
          return(invisible(self))
        }
        convertedBackgroundIds <- backgroundConversionTable$target
        # STRING's table can map two inputs to one protein (see stringConvert): send and count it once.
        if (identical(self$toolName, ToolId$STRING)) convertedBackgroundIds <- unique(convertedBackgroundIds)
        private$.backgroundConversionTable <- backgroundConversionTable
      }

      # Step 2: Call strategyRegistry strategy
      convertedInputIds <- inputConversionTable$target
      if (identical(self$toolName, ToolId$STRING)) convertedInputIds <- unique(convertedInputIds)

      # Check if we have a strategy
      if (!strategyRegistry$hasStrategy(self$toolName, ParadigmId$ORA)) {
        warning(sprintf("No strategy registered for %s", self$toolName))
        return(invisible(self))
      }

      flame_progress(0.35, sprintf("Querying %s with %d mapped genes", self$toolName, length(convertedInputIds)))
      strategyResult <- tryCatch({
        strategy <- strategyRegistry$get(self$toolName, ParadigmId$ORA)
        strategy$run(
          convertedInputIds,
          self$organism,
          convertedBackgroundIds,
          params
        )
      }, error = function(e) {
        warning(sprintf("Enrichment failed for %s: %s", self$toolName, e$message))
        NULL
      })

      if (is.null(strategyResult) || is.null(strategyResult$result) ||
          nrow(strategyResult$result) == 0) {
        return(invisible(self))
      }

      private$.backgroundSize <- strategyResult$backgroundSize

      # Step 3: Transform results
      results <- private$transformResultTable(strategyResult$result)

      # Step 4: Sort by -log10Pvalue descending
      results <- results[order(-results$`-log10Pvalue`), ]

      # Store Term_ID_noLinks before link attachment
      if (is.null(results$Term_ID_noLinks)) {
        results$Term_ID_noLinks <- results$Term_ID
      }

      # Step 5: Attach database links
      results <- private$attachDBLinks(results)
      # A tool's own term link (WebGestalt) is used only where Flame made no link.
      if ("Term_Link" %in% names(results)) {
        fb <- !is.na(results$Term_Link) & !grepl("^<a ", results$Term_ID)
        results$Term_ID[fb] <- paste0("<a href='", flameUrlPart(results$Term_Link[fb]), "' target='_blank' rel='noopener noreferrer'>", htmltools::htmlEscape(results$Term_ID[fb]), "</a>")
        results$Term_Link <- NULL
      }

      # Step 6: Store final results
      private$.results <- results

      invisible(self)
    },

    #' Rollback converted names to original input symbols
    #'
    #' Converts Positive Hits from tool-specific IDs back to original gene symbols.
    #' Called when user selects "Original input names" option.
    #'
    #' @return Character vector of IDs to use for no-hit calculation
    rollbackNames = function() {
      if (!self$hasResults()) return(character(0))

      conversionTable <- private$.conversionTable
      if (is.null(conversionTable)) return(character(0))

      results <- private$.results

      # Check if all Positive Hits are empty (safety check)
      allEmpty <- all(results$`Positive Hits` == "" | is.na(results$`Positive Hits`))
      if (allEmpty) {
        return(conversionTable$input)
      }

      # Rollback the names
      results <- tidyr::separate_rows(results, `Positive Hits`, sep = ",\\s*")
      results <- merge(results, conversionTable,
                       by.x = "Positive Hits", by.y = "target")
      results <- results[, !(names(results) %in% c("Positive Hits", "name"))]
      colnames(results)[match("input", colnames(results))] <- "Positive Hits"
      results <- results %>%
        dplyr::group_by(Term_ID) %>%
        dplyr::mutate(`Positive Hits` = paste(`Positive Hits`, collapse = ","))

      # Reorder columns to match expected structure (required for ALL tools)
      # After merge, column order changes - Positive Hits ends up at the end
      # Must restore to: Source, Term_ID, Function, P-value, -log10Pvalue,
      #                  Term Size, Query size, Intersection Size, Gene Ratio,
      #                  Term Coverage %, Fold Enrichment,
      #                  Positive Hits, Term_ID_noLinks
      expectedCols <- c("Source", "Term_ID", "Function", "P-value",
                        "-log10Pvalue", "Term Size", "Query size",
                        "Intersection Size", "Gene Ratio", "Term Coverage %",
                        "Fold Enrichment",
                        "Positive Hits", "Term_ID_noLinks")
      # Only include columns that exist
      existingCols <- expectedCols[expectedCols %in% colnames(results)]
      results <- results[, existingCols]
      results <- as.data.frame(dplyr::distinct(results))

      # Update stored results
      private$.results <- results

      # Return original input IDs for no-hit calculation
      return(conversionTable$input)
    },

    #' Get IDs for no-hit calculation without rollback
    #' @return Character vector of converted IDs
    getConvertedIds = function() {
      conversionTable <- private$.conversionTable
      if (is.null(conversionTable)) return(character(0))
      return(conversionTable$target)
    },

    #' Check if this session has a background list
    #' @return Logical
    hasBackground = function() {
      !is.null(self$background)
    },

    #' Get mapped input analytes with no significant term hits
    #'
    #' Returns mapped input analytes that do not appear in any
    #' significant term through direct or converted ID matching.
    #'
    #' @return Character vector of no-hit mapped input analytes
    getNoHitAnalytes = function() {
      normalizeValues <- function(values) {
        values <- trimws(as.character(values %||% character(0)))
        values <- values[nzchar(values) & !is.na(values)]
        unique(values)
      }

      inputObj <- private$.input
      inputIds <- if (!is.null(inputObj) && is.function(inputObj$getIds)) {
        normalizeValues(inputObj$getIds())
      } else {
        character(0)
      }
      if (length(inputIds) == 0) return(character(0))

      conversionTable <- private$.conversionTable
      if (is.null(conversionTable) || !"input" %in% names(conversionTable) ||
          !"target" %in% names(conversionTable)) {
        return(character(0))
      }

      conversionInputs <- normalizeValues(conversionTable$input)
      mappedInputs <- inputIds[inputIds %in% conversionInputs]
      if (length(mappedInputs) == 0) return(character(0))

      results <- private$.results
      if (is.null(results) || nrow(results) == 0 || !"Positive Hits" %in% names(results)) {
        return(mappedInputs)
      }

      hitTokens <- unlist(
        strsplit(paste(results$`Positive Hits`, collapse = ","), ",", fixed = TRUE),
        use.names = FALSE
      )
      hitIds <- normalizeValues(hitTokens)
      if (length(hitIds) == 0) return(mappedInputs)

      mapInput <- trimws(as.character(conversionTable$input))
      mapTarget <- trimws(as.character(conversionTable$target))
      validMap <- nzchar(mapInput) & !is.na(mapInput) & nzchar(mapTarget) & !is.na(mapTarget)
      mapInput <- mapInput[validMap]
      mapTarget <- mapTarget[validMap]

      # Case-insensitive: some tools (Enrichr) return hits upper-cased (Trp53 -> TRP53).
      hitKey <- toupper(hitIds)
      hitFromTargets <- unique(mapInput[toupper(mapTarget) %in% hitKey])
      hitFromInputs <- mappedInputs[toupper(mappedInputs) %in% hitKey]
      # Some tools (clusterProfiler) report hits as symbols, which are in the table's name column.
      mapName <- if ("name" %in% names(conversionTable)) trimws(as.character(conversionTable$name))[validMap] else character(0)
      hitFromNames <- if (length(mapName)) unique(mapInput[!is.na(mapName) & toupper(mapName) %in% hitKey]) else character(0)
      hitInputs <- unique(c(hitFromTargets, hitFromInputs, hitFromNames))

      mappedInputs[!mappedInputs %in% hitInputs]
    },

    #' Get run details payload for v4 UI
    #'
    #' Returns a list of metadata about the run for the Run Details panel.
    #'
    #' @return List with parameters, results, and conversion info
    getRunDetailsPayload = function() {
      params <- private$.parameters %||% list()
      inputObj <- private$.input
      conversionTable <- private$.conversionTable

      normalizeValues <- function(values) {
        values <- trimws(as.character(values %||% character(0)))
        values <- values[nzchar(values) & !is.na(values)]
        unique(values)
      }

      inputIds <- if (!is.null(inputObj) && is.function(inputObj$getIds)) {
        normalizeValues(inputObj$getIds())
      } else {
        character(0)
      }
      inputSize <- length(inputIds)

      mappedInputs <- if (!is.null(conversionTable) && "input" %in% names(conversionTable)) {
        conversionInputs <- normalizeValues(conversionTable$input)
        inputIds[inputIds %in% conversionInputs]
      } else {
        character(0)
      }
      convertedSize <- length(mappedInputs)
      convertedPct <- if (inputSize > 0) {
        (convertedSize / inputSize) * 100
      } else {
        0
      }

      noHitAnalytes <- as.character(self$getNoHitAnalytes())
      analytesWithHits <- max(convertedSize - length(noHitAnalytes), 0)
      analytesWithHitsPct <- if (convertedSize > 0) {
        (analytesWithHits / convertedSize) * 100
      } else {
        0
      }

      unconvertedInputs <- inputIds[!inputIds %in% mappedInputs]

      selectedSources <- sort(normalizeValues(params$datasources))

      hitSources <- if (self$hasResults() && "Source" %in% names(private$.results)) {
        normalizeValues(private$.results$Source)
      } else {
        character(0)
      }
      hitSources <- sort(hitSources)

      totalTerms <- if (self$hasResults()) nrow(private$.results) else 0

      organismLabel <- as.character(self$organism)
      orgRow <- ORGANISMS[ORGANISMS$taxid == self$organism, , drop = FALSE]
      if (nrow(orgRow) > 0) {
        organismLabel <- as.character(orgRow$print_name[[1]])
      }

      metricCode <- trimws(as.character(params$metric %||% ""))
      metricLabel <- getMetricLabelForTool(self$toolName, metricCode, abbreviate = TRUE)
      significanceText <- formatSignificanceText(
        toolId = self$toolName,
        metricCode = metricCode,
        threshold = params$threshold,
        abbreviate = TRUE
      )

      backgroundModeRaw <- trimws(as.character(params$backgroundMode %||% "genome"))
      isCustomBackground <- backgroundModeRaw %in% c("custom", "user_list")
      backgroundMode <- if (isCustomBackground) "custom" else "tool_default"

      backgroundListName <- trimws(as.character(params$backgroundList %||% ""))
      if (!nzchar(backgroundListName) && !is.null(self$background) && !is.null(self$background$name)) {
        backgroundListName <- trimws(as.character(self$background$name))
      }

      backgroundDisplay <- "Tool default background"
      if (isCustomBackground) {
        backgroundListSize <- NA_integer_
        if (!is.null(self$background) && is.function(self$background$size)) {
          backgroundListSize <- suppressWarnings(as.integer(self$background$size()))
        }
        if (nzchar(backgroundListName) && !is.na(backgroundListSize)) {
          backgroundDisplay <- paste0(
            "Custom background list: ", backgroundListName,
            " (", backgroundListSize, ")"
          )
        } else if (nzchar(backgroundListName)) {
          backgroundDisplay <- paste0("Custom background list: ", backgroundListName)
        } else if (!is.na(backgroundListSize)) {
          backgroundDisplay <- paste0("Custom background list (", backgroundListSize, ")")
        } else {
          backgroundDisplay <- "Custom background list"
        }
      }

      inputListName <- trimws(as.character(params$geneListName %||% ""))
      if (!nzchar(inputListName) && !is.null(inputObj) && !is.null(inputObj$name)) {
        inputListName <- trimws(as.character(inputObj$name))
      }

      analyteMeta <- if (!is.null(inputObj) && !is.null(inputObj$analyteType)) {
        getAnalyteUIByType(inputObj$analyteType)
      } else {
        getAnalyteUIByType(AnalyteType$GENE)
      }
      analyteLabel <- as.character(analyteMeta$label %||% "Analytes")
      analyteSingular <- tools::toTitleCase(as.character(analyteMeta$singularKey %||% "analyte"))

      list(
        runId = self$runId,
        parameters = list(
          tool = self$toolName,
          paradigm = as.character(self$paradigm %||% ParadigmId$ORA),
          organism = organismLabel,
          inputListName = inputListName,
          inputSize = inputSize,
          background = backgroundDisplay,
          backgroundMode = backgroundMode,
          backgroundListName = backgroundListName,
          backgroundSize = self$getBackgroundSize(),
          threshold = params$threshold,
          selectedSources = selectedSources,
          namespace = trimws(as.character(params$namespace %||% "")),
          metricCode = metricCode,
          metricLabel = metricLabel,
          significanceText = significanceText,
          analyteLabel = analyteLabel,
          analyteSingular = analyteSingular
        ),
        results = list(
          totalTerms = totalTerms,
          hitSources = hitSources,
          analytesWithHits = analytesWithHits,
          analytesWithHitsPct = analytesWithHitsPct,
          convertedSize = convertedSize
        ),
        conversion = list(
          inputSize = inputSize,
          convertedSize = convertedSize,
          convertedPct = convertedPct,
          noHitAnalytes = noHitAnalytes,
          unconvertedInputs = unconvertedInputs
        )
      )
    },

    #' Set results from worker process
    #'
    #' Called after async execution to copy results from worker's R6 copy
    #' back to the main process's session object. Required because
    #' future::multisession runs in separate R processes where R6 object
    #' mutations don't affect the main process's copy.
    #'
    #' @param results Data frame of enrichment results
    #' @param backgroundSize Integer background size used
    #' @param conversionTable Data frame of ID conversion results (optional)
    #' @param backgroundConversionTable Data frame of background ID conversions (optional)
    setResultsFromWorker = function(results, backgroundSize = NULL,
                                     conversionTable = NULL,
                                     backgroundConversionTable = NULL) {
      private$.results <- results
      if (!is.null(backgroundSize)) {
        private$.backgroundSize <- backgroundSize
      }
      if (!is.null(conversionTable)) {
        private$.conversionTable <- conversionTable
      }
      if (!is.null(backgroundConversionTable)) {
        private$.backgroundConversionTable <- backgroundConversionTable
      }
      message("[ORAEnrichmentSession] Results set from worker: ", nrow(results), " rows, ",
              if (!is.null(conversionTable)) nrow(conversionTable) else 0, " conversions")
    },

    #' Print summary
    print = function() {
      cat(sprintf("<ORAEnrichmentSession> %s\n", self$id))
      cat(sprintf("  Tool: %s\n", self$toolName))
      cat(sprintf("  Organism: %s\n", self$organism))
      cat(sprintf("  Input: %d genes\n", private$.input$size()))
      if (self$hasBackground()) {
        cat(sprintf("  Background: %d genes\n", self$background$size()))
      }
      cat(sprintf("  Has results: %s\n", self$hasResults()))
      if (self$hasResults()) {
        cat(sprintf("  Result rows: %d\n", nrow(private$.results)))
      }
      invisible(self)
    }
  ),

  private = list(
    # Module session reference
    .moduleSession = NULL,

    # Parent Shiny session (for UI operations from output sessions)
    .parentSession = NULL,

    # Output sessions (BarchartOutputSession, etc.)
    .outputSessions = list(),

    # Table output session (separate from plot-based OutputSessions)
    .tableSession = NULL,

    # Instance counter for unique OutputSession IDs (prevents moduleServer conflicts)
    # Incremented each time createOutputSessions is called
    .outputSessionInstance = 0,

    # Background conversion table (separate from input conversion table)
    .backgroundConversionTable = NULL,

    # Output IDs for cleanup tracking
    .outputIds = list(
      tables = character(),
      text = character(),
      conversion = character()
    ),

    #' Convert gene IDs to tool-specific format
    #'
    #' @param geneList Character vector of gene symbols
    #' @param namespace Target namespace (or NULL for default)
    #' @param numericNs Namespace of all-numeric IDs for g:Profiler ("" = none)
    #' @return Data frame with (input, target, name) columns, or NULL on failure
    convertGeneIds = function(geneList, namespace, numericNs = "") {
      # Determine default namespace if not specified
      if (is.null(namespace) || namespace == "Default namespace") {
        namespace <- getDefaultTargetNamespace(self$toolName, self$organism)
      }
      # g:Profiler's g:GOSt cannot read bare Entrez numbers: send them as Ensembl genes instead.
      if (nzchar(numericNs) && identical(namespace, "USERINPUT") && identical(self$toolName, ToolId$GPROFILER)) namespace <- "ENSG"

      conversionTable <- tryCatch({
        if (namespace == "USERINPUT") {
          # No conversion needed - pass through
          data.frame(
            input = geneList,
            target = geneList,
            name = geneList,
            stringsAsFactors = FALSE
          )
        } else if (self$toolName == "STRING") {
          # STRING: Use STRING's get_string_ids API
          private$stringConvert(geneList)
        } else if (self$toolName == "PANTHER") {
          # PANTHER: Use PANTHER's geneinfo API
          private$pantherConvert(geneList)
        } else if (self$toolName == "GeneCodis") {
          # GeneCodis: No conversion needed
          data.frame(
            input = geneList,
            target = geneList,
            name = geneList,
            stringsAsFactors = FALSE
          )
        } else {
          # gProfiler, WebGestalt, enrichR: Use g:Profiler conversion
          private$gprofilerConvert(geneList, namespace, numericNs)
        }
      }, error = function(e) {
        warning(sprintf("Gene conversion error for %s: %s", self$toolName, e$message))
        NULL
      })

      # Attach namespace as attribute
      if (!is.null(conversionTable)) {
        attr(conversionTable, "namespace") <- namespace
      }

      conversionTable
    },

    # getDefaultTargetNamespace REMOVED - use global function from enrich-main.R
    # Called as: getDefaultTargetNamespace(self$toolName, self$organism)

    #' STRING-specific gene conversion via STRING API
    stringConvert = function(geneList) {
      fetch <- function(ids) {
        url <- "https://string-db.org/api/json/get_string_ids"
        params <- list(
          "identifiers" = paste0(ids, collapse = "%0d"),
          "species" = stringSpecies(self$organism)
        )
        request <- httr::POST(url, body = params)
        if (httr::status_code(request) == 200) {
          result <- jsonlite::fromJSON(rawToChar(httr::content(request, "raw")))
          if (is.data.frame(result) && nrow(result) > 0) {
            result <- result[, c("queryItem", "stringId", "preferredName")]
            colnames(result) <- c("input", "target", "name")
            return(result)
          }
        }
        NULL
      }
      result <- fetch(geneList)
      # STRING answers once per protein in a request, so of two IDs for the same protein only one
      # comes back. Ask again for the missing IDs until no more are resolved.
      while (!is.null(result)) {
        missing <- setdiff(geneList, result$input)
        more <- if (length(missing)) tryCatch(fetch(missing), error = function(e) NULL) else NULL
        if (is.null(more)) break
        more <- more[!more$input %in% result$input, , drop = FALSE]
        if (nrow(more) == 0) break
        result <- rbind(result, more)
      }
      result
    },

    #' PANTHER-specific gene conversion
    pantherConvert = function(geneList) {
      url <- "https://pantherdb.org/services/oai/pantherdb/geneinfo"
      # geneinfo refuses more than about 5,000 IDs at once ("more items than supported"), e.g. a
      # background of all measured genes: ask in parts and join them.
      parts <- split(geneList, ceiling(seq_along(geneList) / PANTHER_GENEINFO_BATCH))
      # The answer to one part, or NULL if the request failed (no answer, an HTTP error, not JSON, or PANTHER's own error).
      ask <- function(ids) {
        params <- list("geneInputList" = paste0(ids, collapse = ","), "organism" = self$organism)
        request <- tryCatch(httr::POST(url, body = params, encode = "form"), error = function(e) NULL)
        if (is.null(request) || httr::status_code(request) != 200) return(NULL)
        found <- tryCatch(jsonlite::fromJSON(rawToChar(httr::content(request, "raw")))$search, error = function(e) NULL)
        if (!is.list(found) || !is.null(found$error)) NULL else found
      }
      tables <- lapply(parts, function(ids) {
        found <- NULL
        for (attempt in seq_len(PANTHER_GENEINFO_TRIES)) {
          if (attempt > 1) Sys.sleep(getOption("flame.panther_retry_wait", 3) * (attempt - 1))
          found <- ask(ids)
          if (!is.null(found)) break
        }
        # Never go on without a part: a list or background with a hole in it gives wrong p-values.
        if (is.null(found))
          stop(sprintf("PANTHER did not answer for %s of the %s IDs, so the run was stopped instead of using only part of them. Please try again later.",
                       format(length(ids), big.mark = ","), format(length(geneList), big.mark = ",")), call. = FALSE)
        mappedGenes <- found$mapped_genes$gene   # absent when none of these IDs is known to PANTHER
        if (length(mappedGenes) == 0) return(NULL)
        data.frame(
          input = as.character(mappedGenes$mapped_id_list),
          target = as.character(mappedGenes$accession),
          name = as.character(mappedGenes$sf_name),
          stringsAsFactors = FALSE
        )
      })
      tables <- Filter(Negate(is.null), tables)
      if (length(tables) == 0) return(NULL)
      out <- do.call(rbind, unname(tables))
      rownames(out) <- NULL
      out
    },

    #' gProfiler-based gene conversion
    gprofilerConvert = function(geneList, namespace, numericNs = "") {
      organismShortName <- ORGANISMS[ORGANISMS$taxid == self$organism, ]$short_name
      # NCBI Gene IDs: gconvert_entrez also finds them where g:Profiler has no ENTREZGENE_ACC (fly).
      result <- if (identical(namespace, "ENTREZGENE_ACC")) {
        gconvert_entrez(geneList, organism = organismShortName, numeric_ns = numericNs, mthreshold = 1, filter_na = TRUE)
      } else {
        ask <- function(ns) gprofiler2::gconvert(geneList, organism = organismShortName, target = namespace,
                                                 numeric_ns = ns, mthreshold = 1, filter_na = TRUE)
        r <- ask(numericNs)
        # Plain Entrez numbers of an organism without ENTREZGENE_ACC are read as ENTREZGENE.
        if ((is.null(r) || !nrow(r)) && identical(numericNs, "ENTREZGENE_ACC")) r <- ask("ENTREZGENE")
        r
      }
      if (!is.null(result) && nrow(result) > 0) {
        result <- result[, c("input", "target", "name")]
        return(result)
      }
      NULL
    },

    #' g:Profiler namespace for a list of plain Entrez Gene numbers (else ""): without it
    #' g:Profiler does not resolve fully numeric IDs.
    numericNs = function(lst) {
      if (is.null(lst)) return("")
      ids <- as.character(lst$getIds())
      if (isTRUE(lst$idFormat %in% c("ENTREZGENE_ACC", "ENTREZGENE")) && length(ids) && all(grepl("^[0-9]+$", ids))) "ENTREZGENE_ACC" else ""
    },

    #' Attach database links to Term_ID column
    #'
    #' Modifies the Term_ID column to include hyperlinks to external databases.
    #' @param df Data frame with enrichment results
    #' @return Modified data frame with hyperlinked Term_IDs
    attachDBLinks = function(df) {
      if (is.null(df) || nrow(df) == 0) return(df)

      # Gene Ontology - stopChar=":" prevents matching "GOSLIM:*"
      df <- private$attachLinksToDF(df, "GO", "https://www.ebi.ac.uk/QuickGO/term/", stopChar = ":")
      df <- private$attachLinksToDF(df, "GOSLIM", "https://www.ebi.ac.uk/QuickGO/term/", stopChar = ":")

      # Protein domains and classifications
      df <- private$attachLinksToDF(df, "INTERPRO", "https://www.ebi.ac.uk/interpro/entry/InterPro/")
      df <- private$attachLinksToDF(df, "PFAM", "https://www.ebi.ac.uk/interpro/entry/pfam/")
      df <- private$attachLinksToDF(df, "UNIPROT", "https://www.uniprot.org/keywords/")
      df <- private$attachLinksToDF(df, "PANTHERPC", "https://pantherdb.org/panther/category.do?categoryAcc=")

      # Pathways
      df <- private$attachLinksToDF(df, "PANTHER Pathways", "http://www.pantherdb.org/pathway/pathDetail.do?clsAccession=")
      df <- private$attachLinksToDF(df, "REAC", "https://reactome.org/content/detail/")
      df <- private$attachLinksToDF(df, "WP", "https://www.wikipathways.org/index.php/Pathway:")
      df <- private$attachLinksToDF(df, "BioPlanet", "https://tripod.nih.gov/bioplanet/detail.jsp?pid=", urlSuffix = "&target=pathway")

      # Disease and phenotype ontologies
      df <- private$attachLinksToDF(df, "DO", "http://www.informatics.jax.org/disease/")
      df <- private$attachLinksToDF(df, "HP", "https://monarchinitiative.org/")
      df <- private$attachLinksToDF(df, "OMIM", "https://www.omim.org/entry/")
      df <- private$attachLinksToDF(df, "ORPHA", "https://www.orpha.net/consor/cgi-bin/OC_Exp.php?Lng=GB&Expert=", gSub = "ORPHA:")
      df <- private$attachLinksToDF(df, "WBP", "https://wormbase.org/species/all/phenotype/")
      df <- private$attachLinksToDF(df, "WBBT", "https://wormbase.org/species/all/anatomy_term/")
      df <- private$attachLinksToDF(df, "MGI", "https://www.informatics.jax.org/vocab/mp_ontology/")

      # Tissue ontologies
      df <- private$attachLinksToDF(df, "BTO", "https://www.ebi.ac.uk/ols/ontologies/bto/terms?iri=http%3A%2F%2Fpurl.obolibrary.org%2Fobo%2FBTO_", gSub = "BTO:")

      # Regulatory elements (clusterProfiler's TF and MIRNA are MSigDB GTRD and miRDB sets, linked with MSigDB below)
      msigdbTargets <- identical(self$toolName, ToolId$CLUSTERPROFILER)
      if (!msigdbTargets) df <- private$attachLinksToDF(df, "TF", "http://gene-regulation.com/cgi-bin/pub/databases/transfac/search.cgi?species=Homo_sapiens&factor=")
      df <- private$attachLinksToDF(df, "CollecTRI", "https://www.genecards.org/cgi-bin/carddisp.pl?gene=")
      if (!msigdbTargets) df <- private$attachLinksToDF(df, "MIRNA", "https://www.mirbase.org/textsearch.shtml?q=", gSub = "MIRNA:")

      # Pharmacogenomics
      df <- private$attachLinksToDF(df, "PharmGKB", "https://www.clinpgx.org/chemical/")

      # Literature (PUBMED from STRING)
      df <- private$attachLinksToDF(df, "PUBMED", "https://pubmed.ncbi.nlm.nih.gov/", gSub = "PMID:")

      # Published signatures from Enrichr: GeneSigDB terms start with the PMID,
      # Rummagene terms with the PubMed Central id of the paper.
      df <- private$attachLiteratureLinks(df)

      # MSigDB-only collections: the set's page on the MSigDB website (term ID = set name).
      # Mouse runs use MSigDB's mouse collections where they exist (see msigdb_sets), whose pages are under mouse/.
      mouse <- isTRUE(MSIGDB_SPECIES[as.character(self$organism)] == "Mus musculus")
      for (src in c(MSIGDB_CARD_SOURCES, if (msigdbTargets) c("TF", "MIRNA"))) {
        sp <- if (mouse && !is.null(MSIGDB_MOUSE_CODES[[src]])) "mouse" else "human"
        df <- private$attachLinksToDF(df, src, paste0("https://www.gsea-msigdb.org/gsea/msigdb/", sp, "/geneset/"), urlSuffix = ".html")
      }

      # KEGG (special handling)
      df <- private$attachKEGGLinksToDF(df)

      # DISGENET special handling
      df <- private$attachDISGENETLinks(df)

      df
    },

    #' Attach links to a specific datasource in the data frame
    attachLinksToDF = function(df, sourceId, url, stopChar = "$", gSub = NULL, urlSuffix = "") {
      pattern <- paste0("^", sourceId, stopChar)
      matches <- grepl(pattern, df$Source)

      if (any(matches)) {
        linksVector <- (df$Term_ID_noLinks %||% df$Term_ID)[matches]  # plain IDs, never an anchor
        gSubLinksVector <- if (!is.null(gSub)) gsub(gSub, "", linksVector) else linksVector

        df$Term_ID[matches] <- paste0(
          "<a href='", url, flameUrlPart(gSubLinksVector), urlSuffix,
          "' target='_blank' rel='noopener noreferrer'>",
          htmltools::htmlEscape(linksVector), "</a>"
        )
      }
      df
    },

    attachLiteratureLinks = function(df) {
      for (src in c("GENESIGDB", "RUMMAGENE")) {
        m <- which(df$Source == src)
        if (!length(m)) next
        ids <- df$Term_ID[m]
        name <- sub("^[A-Z]+:", "", ids)
        url <- if (src == "GENESIGDB") {
          ifelse(grepl("^[0-9]{5,9}", name), paste0("https://pubmed.ncbi.nlm.nih.gov/", sub("^([0-9]{5,9}).*", "\\1", name), "/"), NA)
        } else {
          { pmc <- regmatches(name, regexpr("PMC[0-9]+", name)); hit <- grepl("PMC[0-9]+", name); u <- rep(NA_character_, length(name)); u[hit] <- paste0("https://www.ncbi.nlm.nih.gov/pmc/articles/", pmc, "/"); u }
        }
        ok <- !is.na(url)
        df$Term_ID[m[ok]] <- paste0("<a href='", url[ok], "' target='_blank' rel='noopener noreferrer'>", htmltools::htmlEscape(ids[ok]), "</a>")
      }
      df
    },

    #' Attach KEGG-specific links with optional gene highlighting
    attachKEGGLinksToDF = function(df) {
      keggMatches <- grepl("^KEGG$", df$Source)
      if (!any(keggMatches)) return(df)

      keggName <- ORGANISMS[ORGANISMS$taxid == self$organism, ]$kegg_name
      if (is.na(keggName)) return(df)  # No KEGG support for this organism

      linksVector <- (df$Term_ID_noLinks %||% df$Term_ID)[keggMatches]  # plain IDs, never an anchor

      if (self$toolName == "STRING") {
        # STRING provides organism-specific KEGG IDs already
        df$Term_ID[keggMatches] <- paste0(
          "<a href='https://www.kegg.jp/kegg-bin/show_pathway?",
          flameUrlPart(linksVector), "' target='_blank' rel='noopener noreferrer'>",
          htmltools::htmlEscape(linksVector), "</a>"
        )
      } else {
        # Traditional tools - need to add organism prefix
        df$Term_ID[keggMatches] <- paste0(
          "<a href='https://www.kegg.jp/kegg-bin/show_pathway?",
          flameUrlPart(gsub("KEGG:|map", keggName, linksVector)),
          "' target='_blank' rel='noopener noreferrer'>", htmltools::htmlEscape(linksVector), "</a>"
        )
      }
      df
    },

    #' Attach DISGENET-specific links
    attachDISGENETLinks = function(df) {
      disgenetMatches <- df$Source == "DISGENET"
      if (any(disgenetMatches)) {
        df$Term_ID[disgenetMatches] <- paste0(
          "<a href='https://www.disgenet.org/search/0/",
          flameUrlPart(df$Term_ID_noLinks[disgenetMatches]),
          "/' target='_blank' rel='noopener noreferrer'>",
          htmltools::htmlEscape(df$Term_ID_noLinks[disgenetMatches]),
          "</a>"
        )
      }
      df
    },

    # -------------------------------------------------------------------------
    # Result Transformation (encapsulated from enrich-general.R)
    # -------------------------------------------------------------------------

    #' Transform enrichment result table to standard display format
    #'
    #' Adds calculated metric columns and selects
    #' display columns in standard order.
    #'
    #' @param df Data frame from strategy with ENRICHMENT_DF_COLNAMES
    #' @return Transformed data frame ready for display
    transformResultTable = function(df) {
      df$`-log10Pvalue` <- as.numeric(
        format(
          -log10(pmax(as.numeric(df$`P-value`), .Machine$double.xmin)),  # p = 0 would give Inf
          format = "e", digits = 3
        )
      )
      # Keep P-value as numeric for downstream filtering; formatSignif() handles display formatting
      df$`P-value` <- as.numeric(df$`P-value`)
      df$`Gene Ratio` <- private$calculateGeneRatio(
        df$`Intersection Size`,
        df$`Query size`
      )
      df$`Term Coverage %` <- private$calculateTermCoverage(
        # in the unit of the term size: Reactome's are entities, not genes
        if ("Entities Found" %in% colnames(df)) df$`Entities Found` else df$`Intersection Size`,
        df$`Term Size`
      )
      df$`Fold Enrichment` <- private$calculateFoldEnrichment(
        df$`Intersection Size`,
        df$`Query size`,
        df$`Term Size`,
        # per-term background when the tool gives one (g:Profiler: each source's own domain size)
        if ("Background Size" %in% colnames(df)) df$`Background Size` else private$.backgroundSize
      )

      # Define base columns to keep
      baseColumns <- c(
        "Source", "Term_ID", "Function", "P-value", "-log10Pvalue",
        "Term Size", "Query size", "Intersection Size",
        "Gene Ratio", "Term Coverage %", "Fold Enrichment", "Positive Hits"
      )

      # Preserve Term_ID_noLinks if it exists (WebGestalt includes links pre-attached)
      if ("Term_ID_noLinks" %in% colnames(df)) {
        baseColumns <- c(baseColumns, "Term_ID_noLinks")
      }
      if ("Term_Link" %in% colnames(df)) baseColumns <- c(baseColumns, "Term_Link")  # tool's own link, a fallback

      df[, baseColumns]
    },

    #' Calculate gene ratio
    #'
    #' @param hitGenesCount Integer. Number of genes in intersection.
    #' @param queryGenesCount Integer. Number of genes in query.
    #' @return Numeric. Fraction of query genes present in the term.
    calculateGeneRatio = function(hitGenesCount, queryGenesCount) {
      hitGenesCount <- suppressWarnings(as.numeric(hitGenesCount))
      queryGenesCount <- suppressWarnings(as.numeric(queryGenesCount))
      ratio <- hitGenesCount / queryGenesCount
      ratio[!is.finite(ratio) | queryGenesCount <= 0] <- NA_real_
      ratio
    },

    #' Calculate term coverage as percentage
    #'
    #' @param hitGenesCount Integer. Number of genes in intersection.
    #' @param databaseGenesCount Integer. Total genes in term.
    #' @return Numeric. Term coverage as percentage.
    calculateTermCoverage = function(hitGenesCount, databaseGenesCount) {
      hitGenesCount <- suppressWarnings(as.numeric(hitGenesCount))
      databaseGenesCount <- suppressWarnings(as.numeric(databaseGenesCount))
      coverage <- (hitGenesCount / databaseGenesCount) * 100
      coverage[!is.finite(coverage) | databaseGenesCount <= 0] <- NA_real_
      round(coverage, 2)
    },

    #' Calculate fold enrichment
    #'
    #' @param hitGenesCount Integer. Number of genes in intersection.
    #' @param queryGenesCount Integer. Number of genes in query.
    #' @param databaseGenesCount Integer. Total genes in term.
    #' @param backgroundSize Integer. Total background/universe size.
    #' @return Numeric. Fold enrichment, or NA when background is unavailable.
    calculateFoldEnrichment = function(hitGenesCount, queryGenesCount,
                                       databaseGenesCount, backgroundSize) {
      hitGenesCount <- suppressWarnings(as.numeric(hitGenesCount))
      queryGenesCount <- suppressWarnings(as.numeric(queryGenesCount))
      databaseGenesCount <- suppressWarnings(as.numeric(databaseGenesCount))
      backgroundSize <- suppressWarnings(as.numeric(backgroundSize))

      if (length(backgroundSize) == 0) return(rep(NA_real_, length(hitGenesCount)))
      backgroundSize <- rep_len(backgroundSize, length(hitGenesCount))  # one size, or one per term

      enrichment <- (hitGenesCount / queryGenesCount) / (databaseGenesCount / backgroundSize)
      enrichment[
        !is.finite(enrichment) |
          queryGenesCount <= 0 |
          databaseGenesCount <= 0 |
          is.na(backgroundSize) | backgroundSize <= 0
      ] <- NA_real_
      enrichment
    }
  )
)
