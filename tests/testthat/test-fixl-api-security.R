# Review items L60 (legacy entry points and the workspace limit), L61 (clearing a workspace stops its
# jobs), L62 (/organisms limit), L66 (metabolite threshold), L67 (notification email limits),
# L68 (CSP on /index.html) and L71 (per-workspace caps on variant analyses and analyses).
# API helpers and route handlers run against a throwaway SQLite file; no network, no workers.

.l_env <- function() {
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
.l_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) return(v)
  }
  stop("no route with ", marker)
}

.l_call <- function(handler, ws = NULL, body = NULL, req = list(), ...) {
  res <- new.env(); res$status <- 200L; res$headers <- list()
  res$setHeader <- function(k, v) res$headers[[k]] <- v
  req <- c(list(HTTP_X_FLAME_WORKSPACE = ws, body = body), req)
  out <- if ("req" %in% names(formals(handler))) handler(req = req, res = res, ...) else handler(res = res, ...)
  list(status = res$status, body = out)
}

.l_count <- function(e, table) DBI::dbGetQuery(e$db(), paste("SELECT COUNT(*) AS n FROM", table))$n

test_that("L60: the legacy entry points share the per-address workspace limit", {
  e <- .l_env()
  withr::local_envvar(FLAME_WORKSPACE_LIMIT = "2", FLAME_TRUST_PROXY = "")
  get <- .l_route(e, "legacy.R", "url_genes")
  post <- .l_route(e, "workspace.R", "FLAME_WORKSPACE_LIMIT")
  from <- function(addr) list(REMOTE_ADDR = addr)
  st <- vapply(1:3, function(i) .l_call(get, req = from("203.0.113.9"), url_genes = "TP53,BRCA1", organism = 9606)$status, numeric(1))
  expect_equal(st, c(201, 201, 429))
  expect_equal(.l_count(e, "workspaces"), 2)
  # The same counter as POST /workspace, so neither route opens a way around the other.
  expect_equal(.l_call(post, req = from("203.0.113.9"))$status, 429)
  expect_equal(.l_call(post, req = from("198.51.100.4"))$status, 201)
  expect_equal(.l_call(get, req = from("198.51.100.4"), url_genes = "TP53")$status, 201)
  expect_equal(.l_call(get, req = from("198.51.100.4"), url_genes = "TP53")$status, 429)
})

test_that("L60: a legacy import with a bad list leaves no workspace or lists behind", {
  e <- .l_env()
  withr::local_envvar(FLAME_WORKSPACE_LIMIT = "0")
  post <- .l_route(e, "legacy.R", "b$organism")
  r <- .l_call(post, body = list(good = list("TP53", "BRCA1"), bad = list("!!!"), organism = 9606), req = list(REMOTE_ADDR = "203.0.113.9"))
  expect_equal(r$status, 400)
  expect_match(r$body$error, "No valid IDs")
  expect_equal(.l_count(e, "workspaces"), 0)
  expect_equal(.l_count(e, "lists"), 0)
  # A good request still works and keeps its lists.
  r <- .l_call(post, body = list(a = list("TP53", "BRCA1"), b = list("EGFR")), req = list(REMOTE_ADDR = "203.0.113.9"))
  expect_equal(r$status, 201)
  expect_length(r$body$lists, 2)
  expect_equal(.l_count(e, "lists"), 2)
})

test_that("L61: clearing, deleting or purging a workspace stops its variant jobs and runs", {
  e <- .l_env()
  stopped <- character(0)
  local_mocked_bindings(stop_mirai = function(x) { stopped <<- c(stopped, x$name); invisible(TRUE) }, .package = "mirai")
  job <- function(ws, key, kind = NULL) {
    pf <- tempfile(); writeLines("{}", pf)
    e$.flame_jobs[[key]] <- list(ws = ws, runId = key, kind = kind, m = list(name = key), started = 0, progress = pf)
    pf
  }
  clear <- .l_route(e, "workspace.R", "keepWorkspace = TRUE)")
  del <- .l_route(e, "workspace.R", "keepWorkspace = FALSE)")
  for (h in list(clear, del)) {
    ws <- e$create_workspace(); other <- e$create_workspace()
    e$db_exec("INSERT INTO variant_analyses (id, ws, name, taxid, status, created) VALUES ('v1', ?, 'V', 9606, 'running', 1)", list(ws))
    pf <- job(ws, paste(ws, "variants", "v1"), "variants")
    job(ws, paste(ws, "gprofiler_1"))
    job(other, paste(other, "variants", "v9"), "variants")
    stopped <- character(0)
    expect_equal(.l_call(h, ws = ws)$status, 200L)
    expect_setequal(stopped, c(paste(ws, "variants", "v1"), paste(ws, "gprofiler_1")))
    expect_false(file.exists(pf))
    expect_equal(e$active_job_count(ws), 0)
    # Another workspace's job keeps running.
    expect_equal(e$active_job_count(other), 1)
  }
  # The hourly purge of expired workspaces uses the same path.
  old <- e$create_workspace()
  e$db_exec("UPDATE workspaces SET last_seen = 0 WHERE id = ?", list(old))
  job(old, paste(old, "variants", "v2"), "variants")
  stopped <- character(0)
  e$purge_expired_workspaces()
  expect_equal(stopped, paste(old, "variants", "v2"))
  expect_equal(e$active_job_count(old), 0)
})

test_that("L62: a limit that is not a number gives the default 50, not a 500", {
  e <- .l_env()
  h <- .l_route(e, "organisms.R", "searchWorkspaceOrganisms")
  all <- .l_call(h, q = "ae", limit = 100)
  expect_gt(length(all$body), 50)
  for (bad in c("all", "", "1e99x", "fifty")) {
    r <- .l_call(h, q = "ae", limit = bad)
    expect_equal(r$status, 200L)
    expect_length(r$body, 50)
  }
  expect_length(.l_call(h, q = "ae", limit = "3")$body, 3)
  expect_length(.l_call(h, q = "ae", limit = "100000")$body, length(all$body))
  expect_length(.l_call(h, q = "ae", limit = "-4")$body, 1)
})

test_that("L66: the metabolite threshold is kept to (0, 1] like the enrichment runs", {
  e <- .l_env()
  ws <- e$create_workspace()
  got <- NULL
  e$submit_task <- function(ws, type, fn, args, ...) { got <<- args$threshold; "t1" }
  e$task_state <- function(...) list(label = "x")
  h <- .l_route(e, "analyses.R", "metabolite_enrichment")
  thr <- function(t) {
    got <<- NULL
    expect_equal(.l_call(h, ws = ws, body = list(type = "metabolites", text = "C00031\nC00022\nC00186", threshold = t))$status, 202)
    got
  }
  expect_equal(thr("abc"), 0.05)
  expect_equal(thr(5), 0.05)
  expect_equal(thr(0), 0.05)
  expect_equal(thr(-0.1), 0.05)
  expect_equal(thr(NULL), 0.05)
  expect_equal(thr(0.01), 0.01)
  expect_equal(thr("0.2"), 0.2)
  expect_equal(thr(1), 1)
})

test_that("L67: one client may set only as many notification addresses an hour as it may create workspaces", {
  e <- .l_env()
  withr::local_envvar(FLAME_SMTP_URL = "smtp://mail.example.org", FLAME_SMTP_FROM = "flame@example.org",
                      FLAME_WORKSPACE_LIMIT = "3", FLAME_TRUST_PROXY = "")
  ws <- e$create_workspace()
  h <- .l_route(e, "workspace.R", "UPDATE workspaces SET email")
  put <- function(email, addr = "203.0.113.9") .l_call(h, ws = ws, body = list(email = email), req = list(REMOTE_ADDR = addr))$status
  st <- vapply(1:4, function(i) put(sprintf("person%d@example.org", i)), numeric(1))
  expect_equal(st, c(rep(200L, 3), 429L))
  expect_equal(e$db_query("SELECT email FROM workspaces WHERE id = ?", list(ws))$email, "person3@example.org")
  # Saving the address the workspace already holds, or clearing it, is always allowed.
  expect_equal(put("person3@example.org"), 200L)
  expect_equal(put(""), 200L)
  # Other clients have their own count.
  expect_equal(put("me@example.org", "198.51.100.4"), 200L)
  # The workspace counter is separate.
  expect_equal(.l_call(.l_route(e, "workspace.R", "FLAME_WORKSPACE_LIMIT"), req = list(REMOTE_ADDR = "203.0.113.9"))$status, 201)
})

test_that("L67: the default allows 30 address changes an hour, and none are counted without SMTP", {
  e <- .l_env()
  withr::local_envvar(FLAME_SMTP_URL = "smtp://mail.example.org", FLAME_SMTP_FROM = "flame@example.org",
                      FLAME_WORKSPACE_LIMIT = NA, FLAME_TRUST_PROXY = "")
  ws <- e$create_workspace()
  h <- .l_route(e, "workspace.R", "UPDATE workspaces SET email")
  put <- function(email, addr) .l_call(h, ws = ws, body = list(email = email), req = list(REMOTE_ADDR = addr))$status
  st <- vapply(1:31, function(i) put(sprintf("p%d@example.org", i), "203.0.113.9"), numeric(1))
  expect_equal(st, c(rep(200L, 30), 429L))
  # A limit of 0 turns the check off.
  withr::local_envvar(FLAME_WORKSPACE_LIMIT = "0")
  expect_equal(put("q@example.org", "203.0.113.9"), 200L)
  # With no mail server nothing can be sent, so changes are not counted.
  withr::local_envvar(FLAME_SMTP_URL = "", FLAME_WORKSPACE_LIMIT = "2")
  st <- vapply(1:11, function(i) put(sprintf("r%d@example.org", i), "198.51.100.4"), numeric(1))
  expect_equal(st, rep(200L, 11))
  expect_equal(e$db_query("SELECT email FROM workspaces WHERE id = ?", list(ws))$email, "r11@example.org")
})

test_that("L67: a recipient gets at most 3 results emails an hour and 10 a day", {
  e <- .l_env()
  t0 <- 1e9
  ok <- vapply(0:4, function(i) e$email_notice_allowed("Victim@Example.org", t0 + i), logical(1))
  expect_equal(ok, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  # The same address in other letter case counts too; another address does not.
  expect_false(e$email_notice_allowed(" victim@example.org", t0 + 10))
  expect_true(e$email_notice_allowed("other@example.org", t0 + 10))
  # After an hour, more are allowed, up to 10 in a day.
  sent <- 3
  for (h in 1:6) for (i in 0:3) sent <- sent + e$email_notice_allowed("victim@example.org", t0 + h * 3601 + i)
  expect_equal(sent, 10)
  expect_false(e$email_notice_allowed("victim@example.org", t0 + 7 * 3601))
  # A day after the first ones, the address may get mail again, and old entries are dropped.
  expect_true(e$email_notice_allowed("victim@example.org", t0 + 86400 + 4 * 3601))
  e$email_notice_allowed("x@example.org", t0 + 10 * 86400)
  expect_equal(sort(ls(e$.flame_mail_log)), "x@example.org")
})

test_that("L68: /index.html is served with the Content-Security-Policy", {
  exprs <- parse(testthat::test_path("..", "..", "api", "run.R"))
  find <- function(x) {
    if (is.call(x)) {
      if (identical(x[[1]], quote(plumber::pr_filter))) return(x)
      for (a in as.list(x)[-1]) if (!missing(a)) { f <- find(a); if (!is.null(f)) return(f) }
    }
    NULL
  }
  call <- NULL
  for (x in exprs) { call <- find(x); if (!is.null(call)) break }
  expect_false(is.null(call))
  dist <- withr::local_tempdir()
  writeLines("<!doctype html><title>Flame</title>", file.path(dist, "index.html"))
  writeLines("<html>other</html>", file.path(dist, "about.HTM"))
  writeBin(as.raw(1:4), file.path(dist, "logo.png"))
  csp <- eval(Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("CSP")), as.list(exprs))[[1]][[3]], baseenv())
  env <- new.env(parent = globalenv())
  env$dist <- dist; env$distRoot <- paste0(normalizePath(dist), "/"); env$CSP <- csp
  filter <- eval(call[[4]], env)
  serve <- function(path) {
    res <- new.env(); res$headers <- list(); res$setHeader <- function(k, v) res$headers[[k]] <- v
    filter(list(PATH_INFO = path), res)
    res$headers
  }
  for (p in c("/index.html", "/about.HTM", "/", "/w/abc")) expect_identical(serve(p)[["Content-Security-Policy"]], csp, info = p)
  # Other static files are unchanged.
  png <- serve("/logo.png")
  expect_null(png[["Content-Security-Policy"]])
  expect_equal(png[["Cache-Control"]], "public, max-age=3600")
})

test_that("L71: variant analyses and analyses are capped per workspace", {
  e <- .l_env()
  e$FLAME_LIMITS$maxVariantAnalyses <- 2L; e$FLAME_LIMITS$maxAnalyses <- 2L; e$FLAME_LIMITS$maxRuns <- 3L
  ws <- e$create_workspace()
  e$submit_variant_job <- function(...) invisible(NULL)
  e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) {
    id <- e$new_object_id()
    e$db_exec("INSERT INTO analyses (id, ws, type, label, status, meta_json, created) VALUES (?, ?, ?, ?, 'running', '{}', 1)", list(id, ws, type, label))
    id
  }
  e$task_state <- function(...) list(label = "x")
  va <- .l_route(e, "variants.R", "submit_variant_job")
  st <- vapply(1:3, function(i) .l_call(va, ws = ws, body = list(text = "rs429358", organismTaxId = 9606))$status, numeric(1))
  expect_equal(st, c(202, 202, 409))
  expect_equal(.l_count(e, "variant_analyses"), 2)
  expect_match(.l_call(va, ws = ws, body = list(text = "rs429358"))$body$error, "at most 2 variant analyses")

  an <- .l_route(e, "analyses.R", "metabolite_enrichment")
  met <- list(type = "metabolites", text = "C00031\nC00022\nC00186")
  # Metabolite results become runs: one still to be made counts against the runs cap.
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_name, taxid, params_json, status, created) VALUES ('a_1', ?, 1, 1, 't', 'L', 9606, '{}', 'complete', 1)", list(ws))
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_name, taxid, params_json, status, created) VALUES ('a_2', ?, 2, 1, 't', 'L', 9606, '{}', 'complete', 1)", list(ws))
  expect_equal(.l_call(an, ws = ws, body = met)$status, 202)
  r <- .l_call(an, ws = ws, body = met)
  expect_equal(r$status, 409)
  expect_match(r$body$error, "at most 3 runs")
  e$db_exec("DELETE FROM runs WHERE ws = ?", list(ws))
  expect_equal(.l_call(an, ws = ws, body = met)$status, 202)
  r <- .l_call(an, ws = ws, body = met)
  expect_equal(r$status, 409)
  expect_match(r$body$error, "at most 2 analyses")

  # A session file cannot load past the caps either.
  e$variant_result_from_json <- function(x) list(organismTaxId = 9606L, inputCount = 1L)
  imp <- .l_route(e, "workspace.R", "import_all")
  ws2 <- e$create_workspace()
  file <- jsonlite::toJSON(list(format = "flame-session", version = 2L, lists = list(), sources = list(), runs = list(),
                                variants = lapply(1:3, function(i) list(name = paste("V", i), result = list(variants = list()))),
                                analyses = lapply(1:3, function(i) list(type = "tf", label = paste("A", i), result = list(x = i)))),
                           auto_unbox = TRUE)
  r <- .l_call(imp, ws = ws2, req = list(postBody = as.character(file)))
  expect_equal(r$status, 200L)
  expect_equal(r$body$variants, 2L)
  expect_equal(r$body$analyses, 2L)
  expect_true(any(grepl("already holds 2 variant analyses", unlist(r$body$skipped))))
  expect_true(any(grepl("already holds 2 analyses", unlist(r$body$skipped))))
})
