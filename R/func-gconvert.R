# =============================================================================
# FLAME g:Convert Functions
# =============================================================================
#
# API wrapper function for the g:Convert API (gprofiler2 package).
# Used by ConversionSession for converting gene/protein identifiers.
#
# API Documentation: https://biit.cs.ut.ee/gprofiler/convert
#
# Dependencies:
# - gprofiler2 package
#
# =============================================================================

#' Convert gene/protein identifiers using g:Convert
#'
#' Wraps gprofiler2::gconvert() to convert identifiers between different
#' namespaces (e.g., ENSEMBL to gene symbols).
#'
#' @param ids Character vector. Gene/protein identifiers to convert.
#' @param organism Character. Organism short name (e.g., "hsapiens", "mmusculus").
#' @param target_namespace Character. Target namespace (e.g., "ENTREZGENE_ACC", "ENSG").
#' @param mthreshold Numeric. Maximum mappings per input. Use Inf for all mappings.
#' @param filter_na Logical. Whether to filter out NA results. Default TRUE.
#' @return Data frame with conversion results, or NULL on error.
#'
#' @examples
#' \dontrun{
#' result <- gconvert_ids(c("TP53", "BRCA1"), "hsapiens", "ENTREZGENE_ACC")
#' }
gconvert_ids <- function(ids, organism, target_namespace, mthreshold = Inf, filter_na = TRUE) {
  tryCatch({
    if (length(ids) == 0) {
      cat("[gconvert_ids] No IDs provided\n")
      return(NULL)
    }

    result <- gprofiler2::gconvert(
      ids,
      organism = organism,
      target = target_namespace,
      mthreshold = mthreshold,
      filter_na = filter_na
    )

    if (is.null(result) || nrow(result) == 0) {
      cat("[gconvert_ids] No results returned from gconvert\n")
      return(NULL)
    }

    return(result)
  }, error = function(e) {
    cat(paste("[gconvert_ids] error:", conditionMessage(e), "\n"))
    return(NULL)
  })
}

#' g:Convert to NCBI Gene IDs for any organism
#'
#' g:Profiler keeps NCBI Gene numbers under ENTREZGENE_ACC for most organisms, but under
#' ENTREZGENE for some (D. melanogaster has no ENTREZGENE_ACC at all, so asking for it maps
#' nothing). When ENTREZGENE_ACC finds nothing, this asks again under ENTREZGENE and keeps the
#' numeric targets. `numeric_ns` is "" or "ENTREZGENE_ACC" (plain numbers in the input) and
#' follows the same fallback. Returns gconvert's frame, or NULL.
gconvert_entrez <- function(ids, organism, numeric_ns = "", mthreshold = 1, filter_na = TRUE) {
  ask <- function(target, ns) {
    out <- suppressMessages(gprofiler2::gconvert(ids, organism = organism, target = target, numeric_ns = ns,
                                                 mthreshold = mthreshold, filter_na = filter_na))
    if (is.null(out) || !nrow(out)) NULL else out
  }
  out <- ask("ENTREZGENE_ACC", numeric_ns)
  if (!is.null(out)) return(out)
  out <- ask("ENTREZGENE", if (nzchar(numeric_ns)) "ENTREZGENE" else "")
  if (is.null(out)) return(NULL)
  out <- out[grepl("^[0-9]+$", as.character(out$target)), , drop = FALSE]
  if (nrow(out)) out else NULL
}
