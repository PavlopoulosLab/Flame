# X2K (eXpression2Kinases): parsing of a real answer (fixtures/x2k_response.json, 22 glucocorticoid-response genes)
# and the request, with the network replaced by canned answers.

.x2k_genes <- c("FKBP5", "TSC22D3", "PER1", "KLF15", "ZBTB16", "DUSP1", "KLF9", "CEBPD", "ERRFI1", "MT2A", "CDKN1C",
                "PDK4", "IRS2", "FOXO1", "FOXO3", "NFKBIA", "CITED2", "SGK1", "GLUL", "CRISPLD2", "NR3C1", "SESN1")
.x2k_fixture <- function() jsonlite::fromJSON(testthat::test_path("fixtures", "x2k_response.json"), simplifyVector = FALSE)
.x2k_resp <- function(code = 200L, body = "", location = NULL)
  structure(list(url = X2K_API, status_code = code, content = charToRaw(body),
                 headers = structure(c(list(`content-type` = "application/json"), if (!is.null(location)) list(location = location)), class = c("insensitive", "list"))),
            class = "response")

test_that("X2K answers become ranked kinases, the TF step and the network", {
  r <- x2k_result(.x2k_fixture(), .x2k_genes)
  expect_equal(r$tool, "X2K"); expect_equal(r$kind, "kinase"); expect_equal(r$method, "x2k")
  expect_equal(r$queried, 22L)
  expect_equal(r$regulators[[1]]$name, "CDK4")
  expect_equal(r$regulators[[1]]$rank, 1L)
  expect_equal(r$regulators[[1]]$score, signif(1.4074108980077434e-08, 3))
  expect_true("RB1" %in% unlist(r$regulators[[1]]$overlap))
  expect_equal(length(r$regulators), 70L)
  expect_true(all(diff(vapply(r$regulators, `[[`, 0, "score")) >= 0))           # ranked by P-value
  expect_equal(r$tfs[[1]]$name, "NFIC"); expect_equal(r$tfs[[1]]$source, "NFIC_ENCODE")
  expect_true(all(unlist(r$tfs[[1]]$targets) %in% .x2k_genes))                     # targets are genes of the list
  expect_equal(length(r$network$nodes), 31L)
  expect_setequal(unique(vapply(r$network$nodes, `[[`, "", "type")), c("tf", "other", "kinase"))
  ids <- vapply(r$network$nodes, `[[`, "", "id")
  expect_true(all(vapply(r$network$edges, function(e) e$from %in% ids && e$to %in% ids, TRUE)))
  expect_equal(r$network$nodes[[1]]$label, "NFIC")
  expect_equal(x2k_result(.x2k_fixture(), .x2k_genes, top = 5)$regulators |> length(), 5L)
})

test_that("x2k_kinases sends the list as a form and reports X2K's errors in plain words", {
  sent <- NULL
  testthat::local_mocked_bindings(POST = function(url, body, ...) { sent <<- body; .x2k_resp(body = paste(readLines(testthat::test_path("fixtures", "x2k_response.json"), warn = FALSE), collapse = "")) }, .package = "httr")
  r <- x2k_kinases(c(tolower(.x2k_genes), "not a gene!", "FKBP5"))
  expect_equal(strsplit(sent$`text-genes`, "\n")[[1]], .x2k_genes)                  # upper case, valid symbols, no duplicates
  expect_equal(sent$`kinase interactions to include`, "kea 2018")
  expect_equal(r$regulators[[1]]$name, "CDK4")

  testthat::local_mocked_bindings(POST = function(...) .x2k_resp(302L, location = "/X2K/#error=Settings.get%28path_length%29"), .package = "httr")
  expect_error(x2k_kinases(.x2k_genes), "X2K could not analyse this list \\(Settings.get\\(path_length\\)\\)")
  testthat::local_mocked_bindings(POST = function(...) .x2k_resp(503L), .package = "httr")
  expect_error(x2k_kinases(.x2k_genes), "X2K did not respond \\(HTTP 503\\)")
  testthat::local_mocked_bindings(POST = function(...) stop("Timeout was reached"), .package = "httr")
  expect_error(x2k_kinases(.x2k_genes), "X2K could not be reached")
  expect_error(x2k_kinases(c("TP53", "EGFR")), "At least 5 gene symbols")
  testthat::local_mocked_bindings(POST = function(...) .x2k_resp(body = '{"KEA":"{\\"kinases\\":[]}","ChEA":"{\\"tfs\\":[]}","X2K":"{}"}'), .package = "httr")
  expect_error(x2k_kinases(.x2k_genes), "X2K found no kinases")
})

test_that("/analyses kinase: method x2k runs X2K, kea3 is the default, anything else is refused", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e)); source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  ws <- e$create_workspace(); e$create_list(ws, "genes", .x2k_genes)
  lid <- e$db_query("SELECT id FROM lists WHERE ws = ?", list(ws))$id
  calls <- list(); e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { calls[[length(calls) + 1]] <<- list(fn = fn, label = label, meta = meta); "task1" }
  env <- new.env(parent = e); h <- NULL
  for (x in parse(file.path(root, "api", "routes", "analyses.R"))) { v <- eval(x, env); if (is.function(v) && grepl("upstream_regulators", paste(deparse(body(v)), collapse = ""), fixed = TRUE)) h <- v }
  call <- function(body) { res <- new.env(); res$status <- 200L; res$setHeader <- function(...) NULL; out <- h(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res); list(status = res$status, body = out) }
  expect_equal(call(list(type = "kinase", listId = lid, method = "x2k"))$status, 202)   # started
  expect_equal(calls[[1]]$fn, "x2k_kinases"); expect_match(calls[[1]]$label, "^Kinases \\(X2K\\) of genes"); expect_equal(calls[[1]]$meta$method, "x2k")
  call(list(type = "kinase", listId = lid)); expect_equal(calls[[2]]$fn, "upstream_regulators")
  call(list(type = "tf", listId = lid, method = "x2k")); expect_equal(calls[[3]]$fn, "upstream_regulators")   # X2K is for kinases only
  r <- call(list(type = "kinase", listId = lid, method = "nope"))
  expect_equal(r$status, 400); expect_match(r$body$error, "kea3 or x2k")
})

test_that("a protein X2K lists twice becomes one node (kinase before connecting protein), with no repeated edges", {
  d <- list(KEA = '{"kinases":[{"name":"AKT1","pvalue":0.001,"enrichedSubstrates":["FOXO1"]}]}', ChEA = '{"tfs":[]}',
            X2K = jsonlite::toJSON(list(network = list(
              nodes = list(list(name = "FOXO1_CHEA", type = "tf"), list(name = "AKT1", type = "other"), list(name = "AKT1", type = "kinase")),
              interactions = list(list(source = 0, target = 1), list(source = 0, target = 2), list(source = 1, target = 0), list(source = 2, target = 2)))), auto_unbox = TRUE))
  r <- x2k_result(d, c("FOXO1"))
  expect_equal(vapply(r$network$nodes, `[[`, "", "id"), c("FOXO1_CHEA", "AKT1"))
  expect_equal(r$network$nodes[[2]]$type, "kinase")
  expect_equal(length(r$network$edges), 1L)            # FOXO1-AKT1 once; the self-loop is dropped
  ids <- vapply(r$network$nodes, `[[`, "", "id")
  expect_true(all(vapply(r$network$edges, function(e) e$from %in% ids && e$to %in% ids, TRUE)))
})

# The stored result is JSON (digits = NA), as the workers save it.
.x2k_stored <- function() jsonlite::fromJSON(jsonlite::toJSON(x2k_result(.x2k_fixture(), .x2k_genes), auto_unbox = TRUE, digits = NA), simplifyVector = FALSE)

test_that("X2K network to Arena3D: one layer per kind, Flame's colours, node details and your genes", {
  b <- arena3d_payload_for_x2k(.x2k_stored())
  layers <- vapply(b$nodes, `[[`, "", "layer")
  expect_setequal(unique(layers), c("Transcription factors", "Connecting proteins", "Kinases", "Your genes"))
  cdk4 <- Filter(function(n) n$name == "CDK4", b$nodes)[[1]]
  expect_equal(cdk4$layer, "Kinases"); expect_equal(cdk4$color, "#3E8CD6")
  expect_match(cdk4$description, "^Kinase · rank 1 · P = 1.41e-08")
  expect_match(cdk4$url, "genecards.org.*CDK4$")
  nfic <- Filter(function(n) n$name == "NFIC", b$nodes)[[1]]
  expect_equal(nfic$color, "#FF546D"); expect_match(nfic$description, "NFIC_ENCODE.*5 target genes in your list")
  ch <- vapply(b$edges, `[[`, "", "channel")
  expect_true(all(c("protein interaction (Genes2Networks)", "regulates (ChEA)") %in% ch))
  reg <- Filter(function(e) e$channel == "regulates (ChEA)", b$edges)
  expect_true(all(vapply(reg, function(e) e$source_layer == "Transcription factors" && e$target_layer == "Your genes", TRUE)))
  expect_true(all(vapply(reg, `[[`, "", "target") %in% .x2k_genes))
  b2 <- arena3d_payload_for_x2k(.x2k_stored(), withTargets = FALSE)
  expect_false("Your genes" %in% vapply(b2$nodes, `[[`, "", "layer"))
})

test_that("X2K network to NORMA: coloured groups by kind, groupings by substrates and targets, node details", {
  n <- norma_payload_for_x2k(.x2k_stored(), name = "Kinases (X2K) of glucocorticoid genes")
  expect_equal(vapply(n$groups, `[[`, "", "name"), c("Transcription factors", "Connecting proteins", "Kinases", "Your genes"))
  expect_equal(vapply(n$groups, `[[`, "", "color"), c("#FF546D", "#d3d3d3", "#3E8CD6", "#f97316"))
  expect_equal(vapply(n$annotations, `[[`, "", "name"), c("Kinase substrates", "Transcription factor targets"))
  s1 <- n$annotations[[1]]$groups[[1]]
  expect_equal(s1$name, "Substrates of CDK4"); expect_true(all(c("CDK4", "RB1") %in% unlist(s1$members)))
  ids <- vapply(n$nodes, `[[`, "", "id")
  inNet <- unique(c(vapply(n$edges, `[[`, "", "source"), vapply(n$edges, `[[`, "", "target")))
  expect_setequal(ids, inNet)
  expect_true(all(unlist(lapply(n$groups, `[[`, "members")) %in% inNet))
  cdk4 <- Filter(function(x) x$id == "CDK4", n$nodes)[[1]]
  expect_equal(cdk4$Kind, "Kinase"); expect_equal(cdk4$Rank, 1L); expect_equal(cdk4$`P-value`, 1.41e-08)
  reg <- Filter(function(e) identical(e$type, "Regulates (ChEA)"), n$edges)
  expect_true(length(reg) > 0 && all(vapply(reg, function(e) isTRUE(e$directed), TRUE)))
  expect_equal(n$expression$CDK4, round(-log10(1.41e-08), 3))
  expect_equal(n$settings$nodeFillSelect, "groups")
  expect_false("Your genes" %in% vapply(norma_payload_for_x2k(.x2k_stored(), withTargets = FALSE)$groups, `[[`, "", "name"))
  expect_error(norma_payload_for_x2k(list(network = list(nodes = list(), edges = list()))), "no network")
})

test_that("/analyses/<id>/norma and /arena3d export only a finished X2K result", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e)); source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  ws <- e$create_workspace()
  tasks <- list(
    done = list(type = "kinase", status = "complete", label = "Kinases (X2K) of genes", result = .x2k_stored()),
    kea3 = list(type = "kinase", status = "complete", label = "Kinases", result = list(method = "kea3")),
    busy = list(type = "kinase", status = "running", label = "Kinases (X2K)", result = NULL))
  e$task_state <- function(ws, id, withResult = TRUE) tasks[[id]]
  sent <- NULL; e$fetch_async <- function(res, expr, args = list(), ...) { sent <<- list(expr = expr, args = args); "queued" }
  env <- new.env(parent = e); h <- list()
  for (x in parse(file.path(root, "api", "routes", "analyses.R"))) {
    v <- eval(x, env); src <- if (is.function(v)) paste(deparse(body(v)), collapse = "") else ""
    if (grepl("arena3d_payload_for_x2k", src, fixed = TRUE)) h$arena3d <- v
    if (grepl("norma_payload_for_x2k", src, fixed = TRUE)) h$norma <- v
  }
  call <- function(kind, id, body = list()) { res <- new.env(); res$status <- 200L; res$setHeader <- function(...) NULL
    out <- h[[kind]](req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res, id = id); list(status = res$status, body = out) }
  for (k in c("norma", "arena3d")) {
    expect_equal(call(k, "nope")$status, 404, info = k)
    expect_equal(call(k, "busy")$status, 409, info = k)
    r <- call(k, "kea3"); expect_equal(r$status, 400, info = k); expect_match(r$body$error, "Only X2K")
    expect_equal(call(k, "done")$body, "queued", info = k)
  }
  call("norma", "done"); expect_equal(sent$args$payload$name, "Kinases (X2K) of genes")
  expect_true("Your genes" %in% vapply(sent$args$payload$groups, `[[`, "", "name"))
  call("norma", "done", list(targets = FALSE)); expect_false("Your genes" %in% vapply(sent$args$payload$groups, `[[`, "", "name"))
  call("arena3d", "done", list(targets = FALSE)); expect_false("Your genes" %in% vapply(sent$args$body$nodes, `[[`, "", "layer"))
})
