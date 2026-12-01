# One client_address(), in api/helpers.R, used by the guard filter in api/plumber.R (M69),
# and FLAME_TRUST_PROXY documented for Docker behind a proxy (M68/M69). No network.

.w2_root <- function() normalizePath(testthat::test_path("..", ".."))

test_that("plumber.R no longer defines its own client_address (M69)", {
  root <- .w2_root()
  defs <- function(file) {
    exprs <- parse(file.path(root, "api", file), keep.source = FALSE)
    vapply(exprs, function(x) if (is.call(x) && identical(x[[1]], as.name("<-"))) deparse(x[[2]]) else "", "")
  }
  expect_false("client_address" %in% defs("plumber.R"))
  expect_true("client_address" %in% defs("helpers.R"))
  # api/run.R sources helpers.R before it builds the router from plumber.R.
  run <- readLines(file.path(root, "api", "run.R"))
  expect_lt(grep("helpers.R", run, fixed = TRUE)[1], grep("plumber::pr(", run, fixed = TRUE)[1])
})

test_that("the guard filter rates each proxied client by the helpers.R client_address (M69)", {
  root <- .w2_root()
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  withr::local_envvar(FLAME_RATE_LIMIT = "1", FLAME_TRUST_PROXY = "1")

  # Evaluate plumber.R the way plumber does: in a child of the environment holding the helpers.
  env <- new.env(parent = e)
  guard <- NULL
  for (x in parse(file.path(root, "api", "plumber.R"))) {
    v <- eval(x, env)
    if (is.function(v) && grepl("client_address(req)", paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) guard <- v
  }
  expect_false(is.null(guard))
  expect_false(exists("client_address", envir = env, inherits = FALSE))

  testthat::local_mocked_bindings(forward = function() "forwarded", .package = "plumber")
  call <- function(xff) {
    res <- new.env(); res$status <- 200; res$setHeader <- function(...) invisible(NULL)
    req <- list(PATH_INFO = "/api/lists", REMOTE_ADDR = "172.17.0.1", HTTP_X_FORWARDED_FOR = xff, CONTENT_LENGTH = "0")
    out <- guard(req, res)
    if (identical(out, "forwarded")) 200 else res$status
  }
  # Two users behind the Docker proxy: each gets its own budget of one request.
  expect_equal(call("198.51.100.1"), 200)
  expect_equal(call("198.51.100.2"), 200)
  expect_equal(call("198.51.100.1"), 429)

  # Without FLAME_TRUST_PROXY, everyone behind the proxy shares the proxy's address.
  withr::local_envvar(FLAME_TRUST_PROXY = "")
  rm(list = ls(env$.rate, all.names = TRUE), envir = env$.rate)
  expect_equal(call("198.51.100.3"), 200)
  expect_equal(call("198.51.100.4"), 429)
})

test_that(".env.example and README tell Docker users behind a proxy to set FLAME_TRUST_PROXY=1 (M68/M69)", {
  root <- .w2_root()
  env <- readLines(file.path(root, ".env.example"))
  expect_true("# FLAME_TRUST_PROXY=1" %in% env)
  for (v in c("FLAME_FETCH_WORKERS", "FLAME_MAX_SESSION_MB", "FLAME_MAX_EXPRESSION_MB",
              "FLAME_MAX_IDS", "FLAME_MAX_RANKED_IDS", "FLAME_KEGG_CACHE_DAYS"))
    expect_true(any(startsWith(env, paste0("# ", v, "="))), info = v)
  # Every entry in .env.example is passed through by docker-compose.yml.
  compose <- paste(readLines(file.path(root, "docker-compose.yml")), collapse = "\n")
  vars <- unique(sub("^# (FLAME_[A-Z_]+)=.*", "\\1", grep("^# FLAME_[A-Z_]+=", env, value = TRUE)))
  for (v in setdiff(vars, c("FLAME_BASE_PATH", "FLAME_HTTP_PORT")))
    expect_true(grepl(paste0(v, ":"), compose, fixed = TRUE), info = v)
  readme <- paste(readLines(file.path(root, "README.md")), collapse = " ")
  expect_match(readme, "Under Docker, a proxy on the same host still needs `FLAME_TRUST_PROXY=1`", fixed = TRUE)
  expect_match(readme, "bind the published port to 127.0.0.1", fixed = TRUE)
})
