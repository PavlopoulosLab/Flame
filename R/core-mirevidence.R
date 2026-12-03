# =============================================================================
# FLAME core: experimentally supported microRNA targets (miREvidence API)
# =============================================================================
# miREvidence merges TarBase v9 and miRTarBase (experimentally supported
# miRNA-target interactions, with the methods and papers behind each one).
# Flame asks its read-only data API for the targets of each microRNA:
#
#   1. the names are resolved in batches of 50 (GET /interactions, limit 1:
#      its `resolved` list gives the mature names each input matched;
#      a name without an arm, miR-21, matches -5p and -3p);
#   2. the interactions of each mature name are read in pages of 1000, many at
#      a time, and kept on disk (FLAME_CACHE_DIR/mirevidence, 30 days).
#
# The API needs a token, kept on the server only: FLAME_MIREVIDENCE_TOKEN
# (FLAME_MIREVIDENCE_URL changes the address). Requests carry only miRNA names.
#
# Flame never waits on miREvidence: a quick health check (5 s, remembered for
# 2 minutes and shared by Flame's processes) comes first, requests time out
# early, and when the API is down, rejects the token or lacks the organism the
# search falls back to the miRDB predictions with a note (mirna_targets).
# =============================================================================

MIREVIDENCE_URL <- function() sub("/+$", "", Sys.getenv("FLAME_MIREVIDENCE_URL", "https://www.mir-evidence.org/api/v1/flame"))
.mirevidence_token <- function() Sys.getenv("FLAME_MIREVIDENCE_TOKEN", "")
mirevidence_available <- function() nzchar(.mirevidence_token())

MIREVIDENCE_PAGE <- 1000L          # rows per request (the API's largest page; a page that fails is split, see mirevidence_interactions)
MIREVIDENCE_MAX_OFFSET <- 100000L  # the API's deepest offset: at most ~100,000 targets per mature miRNA
MIREVIDENCE_PARALLEL <- 6L         # requests in flight at once
MIREVIDENCE_CACHE_DAYS <- 30
MIREVIDENCE_PARTIAL_CACHE_MINUTES <- 10   # a table with rows the server failed on is kept only this long, then read again
MIREVIDENCE_HEALTH_TIMEOUT <- 5    # seconds for the health check
MIREVIDENCE_HEALTH_TTL <- 120      # seconds a health result is trusted
MIREVIDENCE_TIMEOUT <- 30          # seconds per data request
MIREVIDENCE_BUDGET <- as.numeric(Sys.getenv("FLAME_MIREVIDENCE_BUDGET", "120"))   # seconds for a whole search, then miRDB

# miREvidence cannot be used now (down, unreachable, busy, token refused, organism not covered):
# the caller falls back to miRDB.
.mirevidence_down <- function(message) stop(structure(class = c("mirevidence_down", "error", "condition"), list(message = message, call = NULL)))
# The search's time budget is spent: stop (the tables finished so far are already cached).
.mirevidence_late <- function(deadline)
  if (Sys.time() > deadline) .mirevidence_down(sprintf("miREvidence took longer than %d seconds to answer.", as.integer(MIREVIDENCE_BUDGET)))

# Flame organism -> miREvidence species group and miRBase prefix. "Other_species" mixes several
# species, so their rows are kept by the prefix of the miRNA name (rno-, dre-, ...).
MIREVIDENCE_SPECIES <- list(
  "9606" = c("Homo_sapiens", "hsa"), "10090" = c("Mus_musculus", "mmu"), "10116" = c("Other_species", "rno"),
  "7955" = c("Other_species", "dre"), "7227" = c("Other_species", "dme"), "6239" = c("Other_species", "cel"),
  "9913" = c("Other_species", "bta"), "9615" = c("Other_species", "cfa"), "9031" = c("Other_species", "gga"),
  "9823" = c("Other_species", "ssc"), "9544" = c("Other_species", "mml"), "9598" = c("Other_species", "ptr"),
  "9796" = c("Other_species", "eca"), "8364" = c("Other_species", "xtr"), "3702" = c("Other_species", "ath")
)

#' Evidence levels for the targets kept:
#'  all     every pair with supporting evidence (most come from high-throughput screens: CLIP, microarrays)
#'  strong  gene-specific assays (reporter, western blot, qPCR) or a strong functional miRTarBase record
#'  direct  binding shown directly (reporter assay or CLIP methods)
MIREVIDENCE_EVIDENCE <- c("all", "strong", "direct")

#' A miRBase name for the API: with the species prefix when it has none ("miR-21-5p" -> "hsa-miR-21-5p",
#' "MIR21" -> "hsa-miR-21", "let-7a" -> "hsa-let-7a"); MIMAT accessions and prefixed names as given.
mirevidence_name <- function(x, prefix = "hsa") {
  x <- trimws(as.character(x))
  pre <- grepl("^MIMAT[0-9]+$", x, ignore.case = TRUE) | grepl("^[a-z]{2,4}-(mir|let|lin|lsy|bantam)", x, ignore.case = TRUE)
  y <- sub("^mir-?", "miR-", x, ignore.case = TRUE)
  y <- sub("^let-?", "let-", y, ignore.case = TRUE)
  ifelse(pre, x, paste0(prefix, "-", y))
}

.mirevidence_request <- function(path, query) {
  httr2::request(paste0(MIREVIDENCE_URL(), path)) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_auth_bearer_token(.mirevidence_token()) |>
    httr2::req_user_agent("Flame/3.0 (functional enrichment web server)") |>
    httr2::req_timeout(MIREVIDENCE_TIMEOUT) |>
    httr2::req_retry(max_tries = 2, max_seconds = 10, is_transient = function(r) httr2::resp_status(r) %in% c(429L, 502L, 503L, 504L)) |>
    httr2::req_error(is_error = function(r) FALSE)
}

# The answer of one request, or an error a user can act on.
.mirevidence_body <- function(resp) {
  if (inherits(resp, "error")) { .mirevidence_status_set(FALSE, "unreachable"); .mirevidence_down("miREvidence could not be reached.") }
  code <- httr2::resp_status(resp)
  if (code == 401L) { .mirevidence_status_set(FALSE, "token"); .mirevidence_down("miREvidence did not accept the server's API token (FLAME_MIREVIDENCE_TOKEN).") }
  if (code == 403L) { .mirevidence_status_set(FALSE, "token"); .mirevidence_down("miREvidence refused access with the server's API token (HTTP 403).") }
  if (code == 429L) .mirevidence_down("miREvidence is busy (too many requests). Try again in a few minutes.")
  if (code >= 500L) { .mirevidence_status_set(FALSE, "down"); .mirevidence_down(sprintf("miREvidence is not available right now (HTTP %d).", code)) }
  if (code %in% c(400L, 422L)) {   # the request itself (the names sent) is wrong
    detail <- tryCatch(httr2::resp_body_json(resp)$detail, error = function(e) NULL)
    stop(sprintf("miREvidence rejected the request (HTTP %d)%s.", code, if (is.character(detail)) paste0(": ", detail) else ""))
  }
  if (code >= 400L) .mirevidence_down(sprintf("miREvidence could not answer the request (HTTP %d).", code))
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

.mirevidence_perform <- function(reqs) {
  if (!length(reqs)) return(list())
  resps <- httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = MIREVIDENCE_PARALLEL)
  lapply(resps, .mirevidence_body)
}

# ---- health ------------------------------------------------------------------
# The last result is kept in a small file, so the API process (which answers /mirna/sources without
# waiting on the network) and the workers that search share it.
.mirevidence_status_file <- function() file.path(Sys.getenv("FLAME_CACHE_DIR", tools::R_user_dir("flame", "cache")), "mirevidence", "status.rds")
.mirevidence_status_set <- function(ok, reason = "") {
  f <- .mirevidence_status_file()
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp", Sys.getpid())
  tryCatch({ saveRDS(list(ok = isTRUE(ok), reason = reason, time = Sys.time()), tmp); file.rename(tmp, f) }, error = function(e) NULL)
  invisible(ok)
}
#' The last known health: list(ok, reason, time), or NULL when unknown or older than `ttl` seconds.
mirevidence_status <- function(ttl = MIREVIDENCE_HEALTH_TTL) {
  f <- .mirevidence_status_file()
  st <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(st) || as.numeric(difftime(Sys.time(), st$time, units = "secs")) > ttl) return(NULL)
  st
}
#' Is miREvidence usable now? A recent result, else GET /health with a short timeout: the database must
#' be up and the token accepted. reason: "" | "token" | "down" | "unreachable" | "notoken".
mirevidence_health <- function(timeout = MIREVIDENCE_HEALTH_TIMEOUT) {
  if (!mirevidence_available()) return(list(ok = FALSE, reason = "notoken"))
  st <- mirevidence_status()
  if (!is.null(st)) return(st)
  resp <- tryCatch(httr2::request(paste0(MIREVIDENCE_URL(), "/health")) |>
                     httr2::req_auth_bearer_token(.mirevidence_token()) |>
                     httr2::req_user_agent("Flame/3.0 (functional enrichment web server)") |>
                     httr2::req_timeout(timeout) |> httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(),
                   error = function(e) NULL)
  body <- if (!is.null(resp) && httr2::resp_status(resp) == 200L) tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  reason <- if (is.null(body)) "unreachable" else if (!identical(body$status, "ok") || !isTRUE(body$database)) "down"
            else if (!isTRUE(body$authenticated)) "token" else ""
  .mirevidence_status_set(!nzchar(reason), reason)
  list(ok = !nzchar(reason), reason = reason)
}
MIREVIDENCE_DOWN_TEXT <- c(notoken = "miREvidence is not set up on this server (no API token).",
                           token = "miREvidence did not accept this server's API token.",
                           down = "miREvidence is down at the moment.",
                           unreachable = "miREvidence could not be reached.")

.mirevidence_cache_file <- function(group, name) {
  d <- file.path(Sys.getenv("FLAME_CACHE_DIR", tools::R_user_dir("flame", "cache")), "mirevidence", group)
  file.path(d, paste0(gsub("[^A-Za-z0-9._-]", "_", tolower(name)), ".rds"))
}
.mirevidence_cache_get <- function(group, name) {
  f <- .mirevidence_cache_file(group, name)
  if (!file.exists(f)) return(NULL)
  age <- as.numeric(difftime(Sys.time(), file.mtime(f), units = "mins"))
  if (age > MIREVIDENCE_CACHE_DAYS * 1440) return(NULL)
  d <- tryCatch(readRDS(f), error = function(e) NULL)
  # rows the server failed on are asked again after a few minutes, not left out for 30 days
  if (!is.null(d) && as.integer(attr(d, "skipped") %||% 0L) > 0L && age > MIREVIDENCE_PARTIAL_CACHE_MINUTES) return(NULL)
  d
}
.mirevidence_cache_set <- function(group, name, d) {
  f <- .mirevidence_cache_file(group, name)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp", Sys.getpid())
  saveRDS(d, tmp); file.rename(tmp, f)
}

# Interaction objects -> one compact row per miRNA-gene pair. Should the API return several rows for one
# pair (e.g. two gene ids with the same symbol), they are merged, so no evidence is lost: the evidence
# counts are added up, the best score is kept and the papers and sources are pooled.
.mirevidence_rows <- function(items) {
  num <- function(x) if (is.null(x)) 0 else as.numeric(x)
  if (!length(items)) return(data.frame(mirna = character(0), gene = character(0), score = numeric(0), publications = numeric(0),
                                        experiments = numeric(0), lowThroughput = numeric(0), direct = numeric(0), functional = numeric(0),
                                        weak = numeric(0), nonFunctional = numeric(0), papers = integer(0), sources = character(0), stringsAsFactors = FALSE))
  pmids <- lapply(items, function(i) unique(as.character(unlist(i$pmids))))
  srcs <- lapply(items, function(i) unique(as.character(unlist(i$sources))))
  d <- data.frame(
    mirna = vapply(items, function(i) as.character(i$mirna_name %||% ""), ""),
    gene = vapply(items, function(i) as.character(i$gene_name %||% ""), ""),
    score = vapply(items, function(i) num(i$score), 0),
    publications = vapply(items, function(i) num(i$publications), 0),
    experiments = vapply(items, function(i) num(i$experiments), 0),
    lowThroughput = vapply(items, function(i) num(i$n_low_throughput), 0),
    direct = vapply(items, function(i) num(i$n_direct), 0),
    functional = vapply(items, function(i) num(i$mtb_functional), 0),
    weak = vapply(items, function(i) num(i$mtb_weak), 0),
    nonFunctional = vapply(items, function(i) num(i$mtb_non_functional), 0),
    papers = lengths(pmids),
    sources = vapply(srcs, paste, "", collapse = "+"),
    stringsAsFactors = FALSE)
  key <- paste(tolower(d$mirna), d$gene, sep = "\r")
  dup <- duplicated(key)
  if (!any(dup)) return(d)
  for (ix in split(seq_along(key), key)[unique(key[dup])]) {   # one pass over the keys, not one per duplicate
    f <- ix[1]
    d$score[f] <- max(d$score[ix]); d$publications[f] <- max(d$publications[ix])
    for (col in c("experiments", "lowThroughput", "direct", "functional", "weak", "nonFunctional")) d[[col]][f] <- sum(d[[col]][ix])
    d$papers[f] <- length(unique(unlist(pmids[ix])))
    d$sources[f] <- paste(unique(unlist(srcs[ix])), collapse = "+")
  }
  d[!dup, , drop = FALSE]
}

#' Resolve input names (up to 50 per request): input -> the mature names it matched.
mirevidence_resolve <- function(names, group, deadline = Sys.time() + MIREVIDENCE_BUDGET) {
  batches <- split(names, ceiling(seq_along(names) / 50))
  reqs <- lapply(batches, function(b) .mirevidence_request("/interactions", list(mirna = paste(b, collapse = ","), species_group = group, limit = 1L)))
  out <- list()
  # one round of parallel requests at a time, so the time budget is checked between rounds
  for (g in split(seq_along(reqs), ceiling(seq_along(reqs) / MIREVIDENCE_PARALLEL))) {
    .mirevidence_late(deadline)
    for (body in .mirevidence_perform(reqs[g]))
      for (r in body$resolved) out[[r$query]] <- unique(as.character(unlist(r$mirna_names)))
  }
  lapply(stats::setNames(names, names), function(n) out[[n]] %||% character(0))
}

# One request per chunk (offset, limit); the answers, or NULL for a chunk the server could not serve.
# Only HTTP 500 (a row the API fails on) is not fatal here: the caller splits that chunk (see
# mirevidence_interactions). A gateway error (502, 504) or 503 means the API is down: stop, miRDB instead.
.mirevidence_chunks <- function(mature, group, chunks) {
  if (!nrow(chunks)) return(list())
  reqs <- lapply(seq_len(nrow(chunks)), function(i) .mirevidence_request("/interactions", list(mirna = chunks$name[i], species_group = group,
                                                                   limit = as.integer(chunks$limit[i]), offset = as.integer(chunks$offset[i]))))
  resps <- httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = MIREVIDENCE_PARALLEL)
  lapply(resps, function(r) {
    if (!inherits(r, "error") && httr2::resp_status(r) == 500L) return(NULL)   # this chunk only
    .mirevidence_body(r)                                                         # down / busy / token: stop
  })
}

#' Every interaction of these mature miRNA names in a species group (from the cache when fresh).
#' Read in pages of MIREVIDENCE_PAGE. Should a row make the API fail with HTTP 500 (as some did until
#' December 2026), so does the whole page it is in: a failing page is split in halves and asked again,
#' down to single rows; rows that still fail are left out and counted (attribute "skipped" of each table).
#' Rows past the API's deepest offset cannot be read: attributes "total" (rows the API has) and
#' "truncated" (rows left out for that reason). Each table is cached as soon as all its pages are in,
#' so when the time budget runs out the next search starts from the microRNAs already read.
mirevidence_interactions <- function(mature, group, deadline = Sys.time() + MIREVIDENCE_BUDGET) {
  mature <- unique(mature)
  have <- lapply(stats::setNames(mature, mature), function(m) .mirevidence_cache_get(group, m))
  todo <- mature[vapply(have, is.null, TRUE)]
  if (!length(todo)) return(have)
  items <- stats::setNames(rep(list(list()), length(todo)), todo)
  skipped <- stats::setNames(integer(length(todo)), todo)
  # How many rows each has: one row at offset 0 (or the next ones, if that row is one that fails),
  # asked 60 at a time so the time budget is checked often.
  total <- stats::setNames(rep(NA_real_, length(todo)), todo)
  for (o in 0:4) {
    need <- todo[is.na(total)]
    if (!length(need)) break
    for (g in split(need, ceiling(seq_along(need) / 60))) {
      .mirevidence_late(deadline)
      ans <- .mirevidence_chunks(g, group, data.frame(name = g, offset = o, limit = 1L))
      for (k in seq_along(g)) if (!is.null(ans[[k]])) total[[g[k]]] <- as.numeric(ans[[k]]$total %||% 0)
    }
  }
  if (anyNA(total)) .mirevidence_down("miREvidence could not serve these microRNAs (server error).")
  readable <- pmin(total, MIREVIDENCE_MAX_OFFSET + MIREVIDENCE_PAGE)
  # A finished microRNA: its table, cached at once.
  finish <- function(m) {
    d <- .mirevidence_rows(items[[m]])
    d <- d[nzchar(d$gene), , drop = FALSE]   # a few rows have no gene symbol
    d$mirna[!nzchar(d$mirna)] <- m
    attr(d, "skipped") <- skipped[[m]]
    attr(d, "total") <- total[[m]]
    attr(d, "truncated") <- total[[m]] - readable[[m]]
    .mirevidence_cache_set(group, m, d)
    d
  }
  for (m in todo[readable == 0]) have[[m]] <- finish(m)
  chunks <- do.call(rbind, c(list(data.frame(name = character(0), offset = numeric(0), limit = numeric(0))),
    lapply(todo, function(m) if (readable[[m]] > 0) { o <- seq(0, readable[[m]] - 1, by = MIREVIDENCE_PAGE); data.frame(name = m, offset = o, limit = pmin(MIREVIDENCE_PAGE, readable[[m]] - o)) })))
  # A queue of chunks, asked 60 at a time, so the time budget is checked often; halves of a failed chunk go first.
  while (nrow(chunks)) {
    .mirevidence_late(deadline)
    batch <- chunks[seq_len(min(60L, nrow(chunks))), , drop = FALSE]
    chunks <- chunks[-seq_len(nrow(batch)), , drop = FALSE]
    ans <- .mirevidence_chunks(batch$name, group, batch)
    retry <- list()
    for (i in seq_len(nrow(batch))) {
      m <- batch$name[i]
      if (!is.null(ans[[i]])) { items[[m]] <- c(items[[m]], ans[[i]]$items); next }
      if (batch$limit[i] <= 1) { skipped[[m]] <- skipped[[m]] + 1L; next }
      h <- ceiling(batch$limit[i] / 2)
      retry[[length(retry) + 1]] <- data.frame(name = m, offset = batch$offset[i] + c(0, h), limit = c(h, batch$limit[i] - h))
    }
    chunks <- do.call(rbind, c(retry, list(chunks)))
    for (m in setdiff(unique(batch$name), chunks$name)) { have[[m]] <- finish(m); items[[m]] <- list() }
  }
  have
}

# Pairs kept at an evidence level. Pairs whose only miRTarBase records are Non-Functional (and with no
# TarBase experiment) are contradicted, so never kept.
.mirevidence_keep <- function(d, evidence) {
  supported <- d$experiments > 0 | d$functional > 0 | d$weak > 0
  switch(evidence,
    strong = supported & (d$lowThroughput > 0 | d$functional > 0),
    direct = supported & d$direct > 0,
    supported)
}

#' Target genes of microRNAs from miREvidence (TarBase v9 + miRTarBase), in the shape of mirna_targets().
mirevidence_targets <- function(ids, taxid = 9606L, minMirnas = 1L, evidence = "strong") {
  sp <- MIREVIDENCE_SPECIES[[as.character(taxid)]]
  if (is.null(sp)) .mirevidence_down("miREvidence has no microRNA targets for this organism (it covers human, mouse, rat, zebrafish, fly, worm, cow, dog, chicken, pig, macaque, chimpanzee, horse, frog and Arabidopsis).")
  h <- mirevidence_health()
  if (!h$ok) .mirevidence_down(MIREVIDENCE_DOWN_TEXT[[h$reason]])
  evidence <- if (evidence %in% MIREVIDENCE_EVIDENCE) evidence else "strong"
  deadline <- Sys.time() + MIREVIDENCE_BUDGET
  query <- unique(mirevidence_name(ids, sp[2]))
  names(query) <- NULL
  res <- mirevidence_resolve(query, sp[1], deadline)
  # Other_species: only this species' names (rno-, dre-, ...)
  res <- lapply(res, function(m) m[startsWith(tolower(m), paste0(tolower(sp[2]), "-"))])
  used <- unique(unlist(res, use.names = FALSE))
  tabs <- mirevidence_interactions(used, sp[1], deadline)
  per <- lapply(seq_along(ids), function(i) {
    m <- res[[mirevidence_name(ids[i], sp[2])]] %||% character(0)
    d <- do.call(rbind, c(list(.mirevidence_rows(list())), unname(tabs[m])))
    d <- d[nzchar(d$gene) & .mirevidence_keep(d, evidence), , drop = FALSE]
    list(input = ids[i], matched = as.list(m), targets = length(unique(d$gene)), d = d)
  })
  ok <- vapply(per, function(p) p$targets > 0, logical(1))
  found <- vapply(per, function(p) length(p$matched) > 0, logical(1))
  if (!any(found)) stop("None of the microRNAs were found in miREvidence. Use miRBase names such as hsa-miR-21-5p or hsa-let-7a-5p.")
  # Each mature miRNA once, however many inputs matched it.
  num_attr <- function(t, a) as.numeric(attr(t, a) %||% 0)
  skipped <- as.integer(sum(vapply(tabs[used], num_attr, 0, "skipped")))
  truncated <- unname(Filter(Negate(is.null), lapply(used, function(m) {
    cut <- num_attr(tabs[[m]], "truncated")
    if (cut > 0) list(mirna = m, read = num_attr(tabs[[m]], "total") - cut, total = num_attr(tabs[[m]], "total"))
  })))
  # Gene -> the inputs that hit it (to pick one input's targets) and the distinct mature miRNAs (what is counted).
  pairs <- do.call(rbind, lapply(per[ok], function(p) data.frame(gene = p$d$gene, mature = p$d$mirna, mirna = p$input, score = p$d$score, stringsAsFactors = FALSE)))
  if (is.null(pairs)) pairs <- data.frame(gene = character(0), mature = character(0), mirna = character(0), score = numeric(0))
  pairs <- pairs[order(-pairs$score), , drop = FALSE]
  byGene <- lapply(split(pairs$mirna, pairs$gene), unique)
  matured <- lapply(split(pairs$mature, pairs$gene), function(x) x[!duplicated(tolower(x))])
  best <- tapply(pairs$score, pairs$gene, max)
  n <- lengths(matured)[names(byGene)]
  o <- order(-n, -best[names(byGene)], names(byGene))
  minMirnas <- max(1L, as.integer(minMirnas))
  label <- c(all = "all experimentally supported", strong = "strong evidence (reporter, western blot, qPCR)", direct = "direct binding (reporter or CLIP)")[[evidence]]
  list(
    organismTaxId = as.integer(taxid), orthology = FALSE, sourceId = "mirevidence", evidence = evidence,
    mirnas = lapply(per, function(p) list(input = p$input, matched = p$matched, targets = p$targets)),
    unmatched = as.list(vapply(per[!found], `[[`, "", "input")),
    noTargets = as.list(vapply(per[found & !ok], `[[`, "", "input")),
    skipped = skipped, truncated = truncated,
    genes = lapply(o, function(i) { g <- names(byGene)[i]
      list(gene = g, mirnas = as.list(byGene[[g]]), matched = as.list(matured[[g]]), count = n[[i]], score = round(best[[g]], 2)) }),
    totalTargets = length(byGene),
    selected = as.list(names(byGene)[n >= minMirnas]), minMirnas = minMirnas,
    source = sprintf("miREvidence: TarBase v9 and miRTarBase, %s", label)
  )
}
