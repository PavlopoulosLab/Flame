# =============================================================================
# FLAME core: gene lists from interaction and pathway databases (live APIs only)
# =============================================================================
#   Input card "From interactors" (R/core-interactors.R)
#     * STRING    partners of seed genes (functional or physical, by channel)
#     * OmniPath  directed, signed signalling partners (human, mouse, rat)
#     * IntAct    experimentally detected partners, with MI-scores (PSICQUIC)
#   Input card "From a pathway or GO term" (R/core-pathways.R)
#     * Reactome       genes of a pathway (ContentService)
#     * NDEx           genes of a published network (NDEx v2 search, v3 CX2)
#     * Gene Ontology  genes annotated to a GO term (QuickGO), or of a GO-CAM model
# Every request carries a generic User-Agent and only the user's query.
# =============================================================================

IDB_USER_AGENT <- "Flame/3.0 (functional enrichment web server)"

#' One HTTP request to a database API, with Flame's generic User-Agent.
#' `as`: "json" (parsed with simplifyVector = FALSE), "text" or "response" (the raw httr response).
#' `body`: a list sent as JSON (POST); `form`: a list sent form-encoded (POST).
#' Errors name the service and say whether the user's input or the service is at fault.
.idb_http <- function(url, query = NULL, body = NULL, form = NULL, accept = NULL, as = c("json", "text", "response"), timeout = 90) {
  as <- match.arg(as)
  headers <- httr::add_headers(.headers = c(if (!is.null(accept)) c(Accept = accept)))
  ua <- httr::user_agent(IDB_USER_AGENT)
  resp <- NULL
  for (attempt in 1:3) {   # wait and retry when a service asks us to slow down (HTTP 429) or is briefly unavailable (503)
    resp <- tryCatch(
      if (!is.null(body)) httr::POST(url, query = query, body = jsonlite::toJSON(body, auto_unbox = TRUE), httr::content_type_json(), ua, headers, httr::timeout(timeout))
      else if (!is.null(form)) httr::POST(url, query = query, body = form, encode = "form", ua, headers, httr::timeout(timeout))
      else httr::GET(url, query = query, ua, headers, httr::timeout(timeout)),
      error = function(e) stop(sprintf("%s could not be reached (%s). Check the internet connection, or try again later.", .service_host(url), conditionMessage(e)), call. = FALSE))
    if (!httr::status_code(resp) %in% c(429L, 503L)) break
    Sys.sleep(1.5 * attempt)
  }
  code <- httr::status_code(resp)
  if (code >= 500) stop(sprintf("%s is not available right now (it answered with HTTP %d). This is a problem at that service, not with your input; please try again later.", .service_host(url), code), call. = FALSE)
  if (code == 404) stop(sprintf("%s has no entry for this query (HTTP 404).", .service_host(url)), call. = FALSE)
  if (code >= 400) stop(sprintf("%s rejected the request (HTTP %d).", .service_host(url), code), call. = FALSE)
  if (as == "response") return(resp)
  text <- httr::content(resp, as = "text", encoding = "UTF-8")
  if (as == "text") return(text)
  tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE),
           error = function(e) stop(sprintf("%s sent an answer Flame could not read.", .service_host(url)), call. = FALSE))
}

#' Seed genes from text or a vector: split on whitespace, commas and semicolons, trimmed, de-duplicated
#' (case-insensitive, first spelling kept).
idb_seeds <- function(x) {
  v <- trimws(unlist(strsplit(paste(as.character(unlist(x)), collapse = "\n"), "[\\s,;]+", perl = TRUE)))
  v <- v[nzchar(v) & !is.na(v)]
  v[!duplicated(toupper(v))]
}

#' Strip HTML tags and collapse white space (descriptions from NDEx and Reactome highlight markup).
idb_plain <- function(x, max = 300L) {
  x <- gsub("<[^>]+>", " ", as.character(x %||% ""))
  x <- gsub("&nbsp;|&#160;", " ", x); x <- gsub("&amp;", "&", x); x <- gsub("&lt;", "<", x); x <- gsub("&gt;", ">", x)
  x <- trimws(gsub("\\s+", " ", x))
  if (nchar(x) > max) paste0(substr(x, 1, max - 1), "…") else x
}
