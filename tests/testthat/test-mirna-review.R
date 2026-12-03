# Review 2026-12-03, area "mirna": gateway errors, partial tables in the cache, the time budget,
# rate limits, rows past the deepest offset, counting mature miRNAs, duplicate rows and the 413 route.
# No network: the miREvidence API is replaced by canned answers, as in test-mirevidence.R.

.rv_ix <- function(mirna, gene, score = 5, lt = 0, direct = 0, fun = 0, weak = 1, nonfun = 0, exps = 0, pmids = list(1L), sources = list("miRTarBase"))
  list(mirna_name = mirna, gene_name = gene, score = score, n_low_throughput = lt, n_direct = direct, mtb_functional = fun,
       mtb_weak = weak, mtb_non_functional = nonfun, experiments = exps, publications = length(pmids), pmids = pmids, sources = sources)

# hsa-miR-21-5p: 2,500 rows (row 1700 fails with HTTP 500); hsa-miR-155-5p: 3 rows.
.rv_db <- function() {
  g5 <- lapply(sprintf("G%04d", 1:2500), function(g) .rv_ix("hsa-miR-21-5p", g))
  g5[[1]] <- .rv_ix("hsa-miR-21-5p", "PTEN", score = 12, lt = 4, direct = 2, fun = 3, exps = 9)
  g5[[1700]] <- .rv_ix("hsa-miR-21-5p", "BAD")
  list(`hsa-miR-21-5p` = g5,
       `hsa-miR-155-5p` = list(.rv_ix("hsa-miR-155-5p", "SOCS1", score = 9, lt = 3, fun = 2, exps = 4), .rv_ix("hsa-miR-155-5p", "PTEN"), .rv_ix("hsa-miR-155-5p", "SHIP1")))
}

# `hook(req, q)` may answer a request first (return a response) or let the fake database answer (NULL).
.rv_api <- function(log = new.env(), db = .rv_db(), hook = function(req, q) NULL) {
  log$calls <- list()
  function(req) {
    u <- httr2::url_parse(req$url); q <- u$query
    log$calls[[length(log$calls) + 1]] <- c(list(path = u$path), q)
    if (endsWith(u$path, "/health")) return(httr2::response_json(body = list(status = "ok", database = TRUE, authenticated = TRUE)))
    h <- hook(req, q); if (!is.null(h)) return(h)
    names <- strsplit(q$mirna, ",")[[1]]
    expand <- function(n) { k <- names(db)[tolower(names(db)) == tolower(n) | startsWith(tolower(names(db)), paste0(tolower(n), "-"))]; k[grepl("-[35]p$", k) | tolower(k) == tolower(n)] }
    resolved <- lapply(names, function(n) list(query = n, mirna_names = as.list(expand(n))))
    rows <- unlist(lapply(names, function(n) unlist(db[expand(n)], recursive = FALSE)), recursive = FALSE)
    lim <- as.integer(q$limit); off <- as.integer(q$offset %||% 0L)
    page <- if (off < length(rows)) rows[(off + 1):min(length(rows), off + lim)] else list()
    if (any(vapply(page, function(i) identical(i$gene_name, "BAD"), TRUE))) return(httr2::response(500L))
    httr2::response_json(body = list(items = page, limit = lim, offset = off, total = length(rows), resolved = resolved))
  }
}
.rv_env <- function(env = parent.frame()) {
  withr::local_envvar(FLAME_MIREVIDENCE_TOKEN = "test-token", FLAME_CACHE_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
}
.rv_no_mirdb <- function(env = parent.frame())
  local_mocked_bindings(.mirdb_targets = function(ids, taxid, minMirnas) list(sourceId = "mirdb", genes = list(), mirnas = list()), .env = env)
.is_data_page <- function(q) !is.null(q$offset) && !(identical(q$limit, "1"))

test_that("19: a gateway error (502, 504) on the data pages falls back to miRDB; pages are not split and nothing is cached", {
  .rv_no_mirdb()
  for (code in c(502L, 504L)) {
    .rv_env()
    log <- new.env()
    gateway <- function(req, q) if (.is_data_page(q)) httr2::response(code)
    r <- httr2::with_mocked_responses(.rv_api(log, hook = gateway), mirna_targets("hsa-miR-155-5p", 9606, source = "mirevidence"))
    expect_equal(r$sourceId, "mirdb")
    expect_match(r$fallback, sprintf("HTTP %d", code))
    pages <- Filter(.is_data_page, log$calls)
    expect_true(all(vapply(pages, function(q) q$limit == "3", TRUE)))   # the one page, never split into halves
    expect_null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-155-5p"))
    # the API is back: the targets are read, not a 30-day-old partial table
    .mirevidence_status_set(TRUE)
    r2 <- httr2::with_mocked_responses(.rv_api(), mirna_targets("hsa-miR-155-5p", 9606, source = "mirevidence", evidence = "all"))
    expect_equal(r2$sourceId, "mirevidence"); expect_equal(r2$skipped, 0L); expect_equal(r2$totalTargets, 3L)
  }
})

test_that("19: a table with rows the server failed on is cached for minutes only", {
  .rv_env()
  httr2::with_mocked_responses(.rv_api(), r <- mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence", evidence = "all"))
  expect_equal(r$skipped, 1L)
  expect_false(is.null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-21-5p")))   # fresh: reused for a few minutes
  f <- .mirevidence_cache_file("Homo_sapiens", "hsa-miR-21-5p")
  Sys.setFileTime(f, Sys.time() - (MIREVIDENCE_PARTIAL_CACHE_MINUTES + 1) * 60)
  expect_null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-21-5p"))              # then read again
  # a complete table stays for the full 30 days
  httr2::with_mocked_responses(.rv_api(), mirna_targets("hsa-miR-155-5p", 9606, source = "mirevidence"))
  f2 <- .mirevidence_cache_file("Homo_sapiens", "hsa-miR-155-5p")
  Sys.setFileTime(f2, Sys.time() - 86400)
  expect_false(is.null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-155-5p")))
})

test_that("20: microRNAs read before the time budget runs out are cached; the next search continues from them", {
  .rv_no_mirdb()
  .rv_env()
  local_mocked_bindings(MIREVIDENCE_BUDGET = 2)
  slow <- function(req, q) { if (identical(q$mirna, "hsa-miR-21-5p") && identical(q$offset, "0") && identical(q$limit, "1000")) Sys.sleep(2.5); NULL }
  r <- httr2::with_mocked_responses(.rv_api(hook = slow), mirna_targets("hsa-miR-21-5p\nhsa-miR-155-5p", 9606, source = "mirevidence"))
  expect_equal(r$sourceId, "mirdb"); expect_match(r$fallback, "took longer than 2 seconds")
  expect_false(is.null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-155-5p")))   # its only page was in: kept
  expect_null(.mirevidence_cache_get("Homo_sapiens", "hsa-miR-21-5p"))              # pages were missing: not kept
  log <- new.env()
  .mirevidence_status_set(TRUE)
  local_mocked_bindings(MIREVIDENCE_BUDGET = 120)
  r2 <- httr2::with_mocked_responses(.rv_api(log), mirna_targets("hsa-miR-21-5p\nhsa-miR-155-5p", 9606, source = "mirevidence", evidence = "all"))
  expect_equal(r2$sourceId, "mirevidence")
  expect_false(any(vapply(log$calls, function(q) identical(q$mirna, "hsa-miR-155-5p") && !is.null(q$offset), TRUE)))   # not asked again
})

test_that("20: the time budget is checked before the row-count probe and the name lookup", {
  .rv_env()
  log <- new.env()
  httr2::with_mocked_responses(.rv_api(log), {
    expect_error(mirevidence_interactions(c("hsa-miR-21-5p", "hsa-miR-155-5p"), "Homo_sapiens", deadline = Sys.time() - 1), class = "mirevidence_down")
    expect_error(mirevidence_resolve(c("hsa-miR-21-5p"), "Homo_sapiens", deadline = Sys.time() - 1), class = "mirevidence_down")
  })
  expect_length(log$calls, 0L)
})

test_that("21: 429, 403 and other non-input 4xx fall back to miRDB; 400 and 422 stay errors", {
  .rv_no_mirdb()
  for (code in c(429L, 403L, 404L)) {
    .rv_env()
    refuse <- function(req, q) httr2::response_json(code, body = list(detail = "no"))
    r <- httr2::with_mocked_responses(.rv_api(hook = refuse), mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence"))
    expect_equal(r$sourceId, "mirdb", info = code)
    expect_match(r$fallback, c(`429` = "busy", `403` = "HTTP 403", `404` = "HTTP 404")[[as.character(code)]], info = code)
    if (code == 403L) expect_equal(mirevidence_status()$reason, "token")
  }
  for (code in c(400L, 422L)) {
    .rv_env()
    bad <- function(req, q) httr2::response_json(code, body = list(detail = "bad name"))
    expect_error(httr2::with_mocked_responses(.rv_api(hook = bad), mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence")),
                 sprintf("rejected the request \\(HTTP %d\\): bad name", code))
  }
})

test_that("22: rows past the API's deepest offset are reported (read of total), not dropped silently", {
  .rv_env()
  local_mocked_bindings(MIREVIDENCE_MAX_OFFSET = 1000L)   # the deepest page starts at 1000: 2,000 rows can be read
  log <- new.env()
  r <- httr2::with_mocked_responses(.rv_api(log), mirna_targets("hsa-miR-21-5p\nhsa-miR-155-5p", 9606, source = "mirevidence", evidence = "all"))
  expect_length(r$truncated, 1L)
  expect_equal(r$truncated[[1]], list(mirna = "hsa-miR-21-5p", read = 2000, total = 2500))
  expect_false(any(vapply(log$calls, function(q) as.numeric(q$offset %||% 0) >= 2000, TRUE)))
  # from the cache, the same note
  r2 <- httr2::with_mocked_responses(.rv_api(), mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence", evidence = "all"))
  expect_equal(r2$truncated[[1]]$total, 2500)
  # nothing cut: an empty list
  r3 <- httr2::with_mocked_responses(.rv_api(), mirna_targets("hsa-miR-155-5p", 9606, source = "mirevidence", evidence = "all"))
  expect_equal(r3$truncated, list())
})

test_that("23: two spellings of one mature miRNA count once per gene (miREvidence)", {
  .rv_env()
  r <- httr2::with_mocked_responses(.rv_api(), mirna_targets("miR-155-5p\nhsa-miR-155-5p", 9606, minMirnas = 2, source = "mirevidence", evidence = "all"))
  socs1 <- Filter(function(g) g$gene == "SOCS1", r$genes)[[1]]
  expect_equal(socs1$count, 1L)
  expect_equal(unlist(socs1$matched), "hsa-miR-155-5p")
  expect_setequal(unlist(socs1$mirnas), c("miR-155-5p", "hsa-miR-155-5p"))   # both inputs still pick it
  expect_length(r$selected, 0L)
  expect_true(all(vapply(r$genes, `[[`, 0L, "count") == 1L))
})

test_that("23: two spellings of one microRNA count once per gene (miRDB)", {
  idx <- list(species = "Homo sapiens", orthology = FALSE,
              sets = list(MIR21_5P = c("PTEN", "PDCD4"), MIR155_5P = c("SOCS1", "PTEN")),
              long = data.frame(key = c("mir-21-5p", "mir-155-5p"), set = c("MIR21_5P", "MIR155_5P"), stringsAsFactors = FALSE))
  local_mocked_bindings(mirna_index = function(taxid = 9606L) idx)
  r <- mirna_targets("miR-21-5p\nhsa-miR-21-5p", 9606, minMirnas = 2, source = "mirdb")
  expect_true(all(vapply(r$genes, `[[`, 0L, "count") == 1L))
  expect_length(r$selected, 0L)
  r2 <- mirna_targets("miR-21-5p\nmiR-155-5p", 9606, minMirnas = 2, source = "mirdb")
  pten <- Filter(function(g) g$gene == "PTEN", r2$genes)[[1]]
  expect_equal(pten$count, 2L); expect_equal(unlist(r2$selected), "PTEN")
  expect_setequal(unlist(pten$matched), c("miR-21-5p", "miR-155-5p"))
})

test_that("23: two microRNAs that share one miRDB set count twice; an arm-less name counts each arm once", {
  idx <- list(species = "Homo sapiens", orthology = FALSE,
              sets = list(LET_7A_5P_LET_7C_5P = c("HMGA2", "KRAS"), MIR21_5P = c("PTEN"), MIR21_3P = c("PTEN", "X")),
              long = data.frame(key = c("let-7a-5p", "let-7c-5p", "mir-21-5p", "mir-21-3p"),
                                set = c("LET_7A_5P_LET_7C_5P", "LET_7A_5P_LET_7C_5P", "MIR21_5P", "MIR21_3P"), stringsAsFactors = FALSE))
  local_mocked_bindings(mirna_index = function(taxid = 9606L) idx)
  r <- mirna_targets("hsa-let-7a-5p\nhsa-let-7c-5p", 9606, minMirnas = 2, source = "mirdb")
  expect_true(all(vapply(r$genes, `[[`, 0L, "count") == 2L)); expect_setequal(unlist(r$selected), c("HMGA2", "KRAS"))
  r2 <- mirna_targets("miR-21\nmiR-21-5p", 9606, minMirnas = 2, source = "mirdb")
  g <- stats::setNames(vapply(r2$genes, `[[`, 0L, "count"), vapply(r2$genes, `[[`, "", "gene"))
  expect_equal(g[["PTEN"]], 2L); expect_equal(g[["X"]], 1L)
})

test_that("25: duplicate rows of one miRNA-gene pair are merged, so later evidence is kept", {
  items <- list(.rv_ix("hsa-miR-21-5p", "GENEX", score = 2, lt = 0, exps = 3, pmids = list(1L, 2L), sources = list("TarBase")),
                .rv_ix("hsa-miR-21-5p", "OTHER"),
                .rv_ix("hsa-miR-21-5p", "GENEX", score = 7, lt = 2, direct = 1, fun = 1, exps = 1, pmids = list(2L, 3L), sources = list("miRTarBase")))
  d <- .mirevidence_rows(items)
  expect_equal(nrow(d), 2L)
  x <- d[d$gene == "GENEX", ]
  expect_equal(x$score, 7); expect_equal(x$lowThroughput, 2); expect_equal(x$direct, 1); expect_equal(x$experiments, 4)
  expect_equal(x$papers, 3L)
  expect_equal(x$sources, "TarBase+miRTarBase")
  expect_true(.mirevidence_keep(x, "strong")); expect_true(.mirevidence_keep(x, "direct"))
  # through a search: the strong row comes second on the page, GENEX is kept at "strong"
  .rv_env()
  db <- list(`hsa-miR-21-5p` = items)
  r <- httr2::with_mocked_responses(.rv_api(db = db), mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence", evidence = "strong"))
  expect_equal(vapply(r$genes, `[[`, "", "gene"), "GENEX")
})

# ---- 24: the route -------------------------------------------------------------
.rv_api_env <- function(env = parent.frame()) {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  withr::local_envvar(FLAME_DB = tempfile(fileext = ".sqlite"), .local_envir = env)
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = env)
  e
}
.rv_route <- function(e, marker) {
  env <- new.env(parent = e)
  found <- NULL
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", "inputs.R"))) {   # the whole file, so its helpers (.fetch) exist
    v <- eval(x, env)
    if (is.null(found) && is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) found <- v
  }
  found
}

test_that("24: oversized text on /mirna/targets is a 413 with its message, not a bare 500", {
  e <- .rv_api_env()
  e$fetch_async <- function(...) stop("reached the workers")
  h <- .rv_route(e, "mirna_targets(text")
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- h(req = list(body = list(text = strrep("hsa-miR-21-5p\n", 90000))), res = res)
  expect_equal(res$status, 413L)
  expect_equal(out$error, "Input is larger than the 1 MB limit.")
  # a normal text goes on to the workers
  e$fetch_async <- function(res, expr, args = list(), ...) "queued"
  res2 <- new.env(); res2$status <- 200L
  expect_equal(h(req = list(body = list(text = "hsa-miR-21-5p")), res = res2), "queued")
  expect_equal(res2$status, 200L)
})
