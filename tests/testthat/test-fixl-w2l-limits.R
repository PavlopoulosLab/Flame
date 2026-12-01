# Review items L67 (per-recipient limit on results emails), L71 (metabolite analyses count against
# the runs cap; the caps are documented) and L90 (FLAME_MAX_LISTS = 0 also lifts the legacy import cap).
# API helpers and route handlers run against a throwaway SQLite file; no network, no workers.

.w2l_env <- function() {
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
.w2l_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.w2l_call <- function(handler, body = NULL, req = list(), ...) {
  res <- new.env(); res$status <- 200L; res$headers <- list()
  res$setHeader <- function(k, v) res$headers[[k]] <- v
  req <- c(list(HTTP_X_FLAME_WORKSPACE = "", body = body), req)
  out <- handler(req = req, res = res, ...)
  list(status = res$status, body = out)
}

test_that("L67: one recipient gets at most 3 results emails an hour, however many workspaces name it", {
  e <- .w2l_env()
  withr::local_envvar(FLAME_SMTP_URL = "smtp://mail.invalid", FLAME_SMTP_FROM = "flame@example.org", FLAME_PUBLIC_URL = "")
  for (w in paste0("w", 1:5))
    e$db_exec("INSERT INTO workspaces (id, created, last_seen, email) VALUES (?, 1, 1, ?)", list(w, "victim@example.org"))
  e$db_exec("INSERT INTO workspaces (id, created, last_seen, email) VALUES (?, 1, 1, ?)", list("other", "other@example.org"))
  sent <- character(0)
  local_mocked_bindings(send_mail = function(mail_from, mail_rcpt, message, ...) { sent <<- c(sent, mail_rcpt); invisible() },
                        .package = "curl")
  got <- vapply(paste0("w", 1:5), function(w) isTRUE(e$notify_by_email(w, "r1")), logical(1))
  expect_equal(unname(got), c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(sent, rep("victim@example.org", 3))
  # Another recipient is not held back by the first one.
  expect_true(e$notify_by_email("other", "r1"))
  expect_equal(tail(sent, 1), "other@example.org")
  # A workspace with runs still pending sends nothing and uses none of the allowance.
  e$db_exec("INSERT INTO workspaces (id, created, last_seen, email) VALUES (?, 1, 1, ?)", list("busy", "third@example.org"))
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_name, taxid, params_json, status, created) VALUES (?, 'busy', 1, 1, 't', 'L', 9606, '{}', 'running', 1)", list("q"))
  for (i in 1:4) expect_false(e$notify_by_email("busy", "r1"))
  expect_true(e$email_notice_allowed("third@example.org"))
})

test_that("L71: metabolite analyses not yet made runs count against the runs cap", {
  e <- .w2l_env()
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w"))
  e$require_workspace <- function(req) "w"
  e$submit_run <- function(...) invisible(NULL)
  e$active_job_count <- function(ws) 0L
  lst <- e$create_list("w", "L", c("TP53", "MYC", "EGFR", "BRCA1", "BRCA2"))
  post <- .w2l_route(e, "runs.R", "insert_run")
  e$FLAME_LIMITS$maxRuns <- 2L
  ana <- function(id, status, runId = NA) e$db_exec("INSERT INTO analyses (id, ws, type, label, status, run_id, created) VALUES (?, 'w', 'metabolites', 'M', ?, ?, 1)", list(id, status, runId))
  ana("a1", "running"); ana("a2", "error"); ana("a3", "complete", "r_done")
  # One pending metabolite analysis plus two new runs is over the cap of two.
  got <- .w2l_call(post, list(listId = lst$id, tools = list("gprofiler", "string"), datasources = list("GO:BP")))
  expect_equal(got$status, 409)
  expect_match(got$body$error, "at most 2 runs")
  expect_equal(e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list("w"))$n, 0)
  # Failed analyses and those already made runs do not count, so one new run fits.
  got <- .w2l_call(post, list(listId = lst$id, tools = list("gprofiler"), datasources = list("GO:BP")))
  expect_equal(got$status, 202)
  expect_equal(e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list("w"))$n, 1)
})

test_that("L71: both READMEs document the analysis caps with the defaults in helpers.R", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- .w2l_env()
  for (f in c("README.md", "README_DOCKERHUB.md")) {
    txt <- readLines(file.path(root, f), warn = FALSE)
    row <- function(v) grep(paste0("^\\| `", v, "` \\|"), txt, value = TRUE)
    expect_match(row("FLAME_MAX_VARIANT_ANALYSES"), sprintf("`%d`", e$FLAME_LIMITS$maxVariantAnalyses), fixed = TRUE, info = f)
    expect_match(row("FLAME_MAX_ANALYSES"), sprintf("`%d`", e$FLAME_LIMITS$maxAnalyses), fixed = TRUE, info = f)
    expect_match(row("FLAME_WORKSPACE_LIMIT"), "email address changes", fixed = TRUE, info = f)
  }
})

test_that("L90: FLAME_MAX_LISTS = 0 (no limit) no longer rejects every legacy import", {
  e <- .w2l_env()
  withr::local_envvar(FLAME_WORKSPACE_LIMIT = "0")
  get <- .w2l_route(e, "legacy.R", "url_genes")
  e$FLAME_LIMITS$maxLists <- 0L
  r <- .w2l_call(get, url_genes = "TP53,BRCA1;EGFR;MYC", organism = 9606)
  expect_equal(r$status, 201)
  expect_length(r$body$lists, 3)
  # A positive limit still applies.
  e$FLAME_LIMITS$maxLists <- 2L
  r <- .w2l_call(get, url_genes = "TP53,BRCA1;EGFR;MYC", organism = 9606)
  expect_equal(r$status, 400)
  expect_match(r$body$error, "At most 2 lists")
})
