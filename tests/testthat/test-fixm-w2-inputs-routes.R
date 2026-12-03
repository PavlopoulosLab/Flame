# Review items M21 (KEGG in pathway activity), M48 (pathway activity off the plumber thread),
# M24 (an EXTRACT outage is not "no entities"), M75 (REVIGO cut-off), M50 (STRING timeouts)
# and M73 (email notice needs a sender). No network: HTTP and services are stubbed.

.w2_api_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

# The route handler in an api/routes file whose body mentions `marker`
.w2_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  fns[[1]]
}

.w2_call <- function(handler, body = NULL) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = "", body = body), res = res)
  list(status = res$status, body = out)
}

.w2_expr_text <- function(genes = 30, samples = 4) {
  set.seed(2)
  rows <- vapply(seq_len(genes), function(i) paste(c(paste0("G", i), round(runif(samples, 1, 10), 3)), collapse = "\t"), "")
  paste(c(paste(c("gene", paste0("S", seq_len(samples))), collapse = "\t"), rows), collapse = "\n")
}

test_that("M21: pathway activity rejects KEGG with a 400 and a short message", {
  e <- .w2_api_env()
  e$fetch_async <- function(...) stop("KEGG reached the workers")
  h <- .w2_route(e, "inputs.R", "pathway_activity")
  for (src in list("KEGG", list("REAC", "KEGG"))) {
    r <- .w2_call(h, list(text = .w2_expr_text(), method = "ssgsea", sources = src))
    expect_equal(r$status, 400)
    expect_match(r$body$error, "KEGG gene sets are not available for pathway activity")
  }
  # PROGENy ignores the gene sets, so a stale KEGG choice does not block it.
  e$fetch_async <- function(res, expr, args = list(), ...) "queued"
  r <- .w2_call(h, list(text = .w2_expr_text(), method = "progeny", sources = "KEGG"))
  expect_equal(r$status, 200L)
})

test_that("M48: /expression/activity scores the matrix on the workers, not on the API thread", {
  e <- .w2_api_env()
  job <- NULL
  e$fetch_async <- function(res, expr, args = list(), ...) { job <<- list(expr = expr, args = args); "queued" }
  e$pathway_activity <- function(...) stop("called on the API thread")
  h <- .w2_route(e, "inputs.R", "pathway_activity")
  r <- .w2_call(h, list(text = .w2_expr_text(), method = "zscore", sources = list("REAC", "WP"), organismTaxId = 10090))
  expect_equal(r$status, 200L)
  expect_identical(r$body, "queued")
  expect_equal(job$args$method, "zscore")
  expect_equal(job$args$src, c("REAC", "WP"))
  expect_equal(job$args$taxid, 10090L)
  expect_true(is.matrix(job$args$x$matrix))
  # Run the job as a worker would.
  got <- NULL
  worker <- list2env(list(pathway_activity = function(x, method, src, taxid) { got <<- list(method, src, taxid); list(method = method) }),
                     parent = asNamespace("flame"))
  out <- eval(job$expr, list2env(job$args, parent = worker))
  expect_equal(got, list("zscore", c("REAC", "WP"), 10090L))
  expect_equal(out$method, "zscore")
})

test_that("M48: without the worker pool the route answers as before, and errors stay 422", {
  e <- .w2_api_env()
  h <- .w2_route(e, "inputs.R", "pathway_activity")
  e$pathway_activity <- function(x, method, src, taxid) list(method = method, samples = as.list(colnames(x$matrix)))
  r <- .w2_call(h, list(text = .w2_expr_text(), method = "ssgsea"))
  expect_equal(r$status, 200L)
  expect_equal(r$body$method, "ssgsea")
  expect_equal(unlist(r$body$samples), paste0("S", 1:4))
  e$pathway_activity <- function(...) stop("Too few genes of the matrix are in the selected gene sets.")
  r <- .w2_call(h, list(text = .w2_expr_text(), method = "ssgsea"))
  expect_equal(r$status, 422L)
  expect_match(r$body$error, "Too few genes")
})

# A fake httr response (httr::content needs the url field).
.w2_resp <- function(code, body) structure(list(url = "https://tagger.example/GetEntities", status_code = code, content = charToRaw(body),
                                                headers = list(`content-type` = "text/tab-separated-values")), class = "response")
.w2_timeout <- function(...) stop(structure(class = c("curl_error_operation_timedout", "curl_error", "error", "condition"),
                                            list(message = "Timeout was reached", call = NULL)))

test_that("M24: document annotation reports a tagger outage instead of 'no entities'", {
  local_mocked_bindings(POST = .w2_timeout, .package = "httr")
  expect_error(suppressWarnings(capture.output(extract_document_entities("TP53 and BRCA1 text", 9606L, "genes"))), "EXTRACT tagger")
  local_mocked_bindings(POST = function(...) .w2_resp(503L, "busy"), .package = "httr")
  expect_error(suppressWarnings(capture.output(extract_document_entities("TP53 and BRCA1 text", 9606L, "genes"))), "EXTRACT tagger")
  for (empty in c("", "\n")) {
    local_mocked_bindings(POST = function(...) .w2_resp(200L, empty), .package = "httr")
    df <- extract_document_entities("TP53 and BRCA1 text", 9606L, "genes")
    expect_s3_class(df, "data.frame")
    expect_equal(nrow(df), 0L)
  }
  local_mocked_bindings(POST = function(...) .w2_resp(200L, "TP53\t9606\tENSP00000269305\n"), .package = "httr")
  df <- extract_document_entities("TP53 and BRCA1 text", 9606L, "genes")
  expect_equal(nrow(df), 1L)
  expect_equal(df$id, "ENSP00000269305")
})

test_that("M24: non-strict extract_entities still returns NULL on an outage; other errors stay NULL", {
  local_mocked_bindings(POST = .w2_timeout, .package = "httr")
  expect_null(suppressWarnings({ capture.output(r <- extract_entities("TP53 text", 9606L)); r }))
  # An error that is not a network failure is not an outage, even in strict mode.
  local_mocked_bindings(POST = function(...) stop("bad table"), .package = "httr")
  expect_null(suppressWarnings({ capture.output(r <- extract_entities("TP53 text", 9606L, strict = TRUE)); r }))
  # Only the species marker: no entities, not an outage.
  local_mocked_bindings(POST = function(...) .w2_resp(200L, "Homo sapiens\t-3\t9606\n"), .package = "httr")
  expect_null(extract_entities("TP53 text", 9606L, strict = TRUE))
})

test_that("M24: /textmining/extract asks the tagger in strict mode and shows its outage message", {
  e <- .w2_api_env()
  job <- NULL
  e$fetch_async <- function(res, expr, args = list(), ...) { job <<- list(expr = expr, args = args); "queued" }
  h <- .w2_route(e, "inputs.R", "extract_entities")
  r <- .w2_call(h, list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606))
  expect_identical(r$body, "queued")
  seen <- NULL
  worker <- list2env(list(extract_entities = function(text, taxid, strict = FALSE) { seen <<- strict; NULL }), parent = asNamespace("flame"))
  worker$api_abort <- e$api_abort
  err <- tryCatch(eval(job$expr, list2env(job$args, parent = worker)), flame_api_error = function(c) c)
  expect_true(isTRUE(seen))
  expect_equal(err$status, 422)
  # Without the worker pool, a tagger outage reaches the user as the tagger message.
  e2 <- .w2_api_env()
  h2 <- .w2_route(e2, "inputs.R", "extract_entities")
  local_mocked_bindings(POST = .w2_timeout, .package = "httr")
  r <- suppressWarnings({ capture.output(x <- .w2_call(h2, list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606))); x })
  expect_equal(r$status, 422L)
  expect_match(r$body$error, "EXTRACT tagger did not answer")
})

test_that("M75: a non-finite REVIGO cut-off falls back to 0.7", {
  for (cut in list(NA, NaN, Inf, -Inf, "x", list(), NULL, character(0)))
    expect_equal(.revigo_params(9606L, cut, "SIMREL")$cutoff, 0.7)
  expect_equal(.revigo_params(9606L, "0.52", "SIMREL")$cutoff, 0.5)
  expect_equal(.revigo_params(9606L, 0.95, "SIMREL")$cutoff, 0.9)
  expect_length(.revigo_params(9606L, NA, "SIMREL")$cutoff, 1L)
})

test_that("M50: both STRING network requests have a 60-second timeout", {
  opts <- list()
  local_mocked_bindings(handle_setopt = function(handle, ...) { opts[[length(opts) + 1L]] <<- list(...); invisible(handle) },
                        curl_fetch_memory = function(url, handle) {
                          expect_true(any(vapply(opts, function(o) identical(o$timeout, 60L), TRUE)))
                          list(content = charToRaw("https://string-db.org/x\n"))
                        }, .package = "curl")
  expect_equal(string_network_get_link("TP53%0dMDM2", 9606, "functional", "evidence", 400), "https://string-db.org/x")
  opts <- list()
  expect_equal(string_network_get_data("TP53%0dMDM2", 9606, "functional", "evidence", 400), "https://string-db.org/x\n")
})

test_that("M73: email notices are offered only when both the SMTP server and the sender are set", {
  e <- .w2_api_env()
  env <- new.env(parent = e)
  sys.source(file.path(e$FLAME_ROOT, "api", "routes", "config.R"), envir = env)
  withr::local_envvar(FLAME_SMTP_URL = "smtp://mail.example:25", FLAME_SMTP_FROM = "")
  expect_false(env$.build_config()$emailNotifications)
  withr::local_envvar(FLAME_SMTP_FROM = "flame@example.org")
  expect_true(env$.build_config()$emailNotifications)
  withr::local_envvar(FLAME_SMTP_URL = "")
  expect_false(env$.build_config()$emailNotifications)
})
