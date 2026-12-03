# Review items M4 (PubMed elink in batches), M5 (expression overview with 10-19 genes),
# M50 and M71 (web-service calls of the utilities, SNP and text-mining routes run on the
# external-service workers, not on the plumber thread). No network: HTTP and services are stubbed.

.api_env <- function() {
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
.route <- function(e, file, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  fns[[1]]
}

.call <- function(handler, ws = "", body = NULL) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res)
  list(status = res$status, body = out)
}

# Call a route with fetch_async recorded instead of run; services stubbed in `e` fail if the
# route calls them itself. Then run the recorded job as a worker would: only the flame
# package and api_abort are defined there, plus the stubs.
.via_worker <- function(e, file, marker, body, stubs, ws = "") {
  job <- NULL
  e$fetch_async <- function(res, expr, args = list(), ...) { job <<- list(expr = expr, args = args, opts = list(...)); "queued" }
  for (n in names(stubs)) assign(n, function(...) stop("called on the API thread"), envir = e)
  r <- .call(.route(e, file, marker), ws, body)
  expect_equal(r$status, 200L)
  expect_identical(r$body, "queued")
  expect_false(is.null(job))
  worker <- list2env(stubs, parent = asNamespace("flame"))
  worker$api_abort <- e$api_abort
  eval(job$expr, list2env(job$args, parent = worker))
}

test_that("M4: pubmed_genes links many PMIDs to genes in batches of at most 200", {
  pmids <- as.character(1000 + seq_len(450))
  sizes <- integer(0)
  fake <- function(url, query = NULL, body = NULL, timeout = 60) {
    if (grepl("elink", url)) {
      ids <- unlist(query[names(query) == "id"])
      sizes <<- c(sizes, length(ids))
      if (length(ids) > 200) stop("eutils.ncbi.nlm.nih.gov rejected the request (HTTP 414).")
      return(list(linksets = lapply(ids, function(p) list(ids = list(p), linksetdbs = list(list(linkname = "pubmed_gene", links = list(if (as.integer(p) %% 2) "7157" else "672")))))))
    }
    if (grepl("esummary", url) && identical(query$db, "gene"))
      return(list(result = list(`7157` = list(name = "TP53", description = "tumor protein p53", organism = list(taxid = 9606)),
                                `672` = list(name = "BRCA1", description = "BRCA1 DNA repair", organism = list(taxid = 9606)))))
    list(result = list())
  }
  local_mocked_bindings(.http_json = fake, .package = "flame")
  out <- pubmed_genes(paste(pmids, collapse = " "), 9606L)
  expect_equal(sizes, c(200L, 200L, 50L))
  arts <- setNames(vapply(out$genes, `[[`, 0L, "articles"), vapply(out$genes, `[[`, "", "gene"))
  expect_equal(arts[["TP53"]], 225L)
  expect_equal(arts[["BRCA1"]], 225L)
})

.expr_text <- function(genes, samples = 4, vary = genes) {
  set.seed(1)
  rows <- vapply(seq_len(genes), function(i) paste(c(paste0("G", i), if (i <= vary) round(runif(samples, 1, 10), 3) else rep(5, samples)), collapse = "\t"), "")
  paste(c(paste(c("gene", paste0("S", seq_len(samples))), collapse = "\t"), rows), collapse = "\n")
}

test_that("M5: the expression overview works for matrices of 10-19 genes", {
  x <- parse_expression_matrix(.expr_text(12), "x.tsv", FALSE)
  out <- expression_overview(x)
  expect_equal(out$totalGenes, 12L)
  expect_equal(out$shownGenes, 12L)
  expect_false(anyNA(unlist(out$heatmap$genes)))
  expect_equal(expression_overview(parse_expression_matrix(.expr_text(19), "x.tsv", FALSE))$shownGenes, 19L)
})

test_that("M5: /expression/overview answers 400, not 500, when too few genes vary", {
  e <- .api_env()
  h <- .route(e, "inputs.R", "expression_overview")
  ok <- .call(h, body = list(text = .expr_text(12), fileName = "x.tsv", log = FALSE))
  expect_equal(ok$status, 200L)
  expect_equal(ok$body$shownGenes, 12L)
  flat <- .call(h, body = list(text = .expr_text(12, vary = 1), fileName = "x.tsv", log = FALSE))
  expect_equal(flat$status, 400L)
  expect_match(flat$body$error, "two genes must vary")
})

test_that("M50: ppi_network gives the STRING id lookup a timeout", {
  seen <- NULL
  local_mocked_bindings(POST = function(url, ...) { seen <<- list(...); stop("Timeout was reached") }, .package = "httr")
  expect_error(ppi_network(c("TP53", "MDM2"), 9606L), "Timeout")
  expect_true(any(vapply(seen, function(a) inherits(a, "request") && !is.null(a$options$timeout_ms), TRUE)))
})

test_that("M50/M71: /utilities/ppi and /ppi/arena3d call STRING from the workers", {
  e <- .api_env()
  ws <- e$create_workspace()
  e$create_list(ws, "genes", c("TP53", "MDM2"))
  lid <- e$db_query("SELECT id FROM lists WHERE ws = ?", list(ws))$id
  net <- list(nodes = data.frame(id = c("TP53", "MDM2"), query = c("TP53", "MDM2"), degree = 1), edges = data.frame(from = "TP53", to = "MDM2", score = 0.9, escore = 0.5))
  got <- NULL
  out <- .via_worker(e, "utilities.R", "out <- ppi_network", list(listId = lid, networkType = "physical", score = 700),
                     list(ppi_network = function(ids, taxid, nt, ne, sc) { got <<- list(ids, taxid, nt, ne, sc); net }), ws)
  expect_equal(got, list(c("TP53", "MDM2"), 9606L, "physical", "evidence", 700L))
  expect_equal(out$edges$to, "MDM2")
  expect_equal(out$source$name, "genes")
  out <- .via_worker(e, "utilities.R", "arena3d_open", list(listId = lid),
                     list(ppi_network = function(...) net, arena3d_open = function(body) list(url = "https://arena", payload = body)), ws)
  expect_equal(out$url, "https://arena")
  expect_false(is.null(out$payload))
})

test_that("M71: /utilities/convert, /annotate and /orthologs call their services from the workers", {
  e <- .api_env()
  ws <- e$create_workspace()
  e$create_list(ws, "genes", c("TP53", "MDM2"))
  lid <- e$db_query("SELECT id FROM lists WHERE ws = ?", list(ws))$id
  out <- .via_worker(e, "utilities.R", "convert_list_ids", list(listId = lid, targetFormat = "ENSG", mappingMode = "best"),
                     list(convert_list_ids = function(ids, taxid, target, mode) list(ids = ids, target = target, mode = mode)), ws)
  expect_equal(out[c("ids", "target", "mode")], list(ids = c("TP53", "MDM2"), target = "ENSG", mode = "best"))
  expect_equal(out$source$name, "genes")
  out <- .via_worker(e, "utilities.R", "annotate_genes", list(listId = lid),
                     list(annotate_genes = function(ids, taxid) list(rows = as.list(ids))), ws)
  expect_equal(out$source_list$name, "genes")
  out <- .via_worker(e, "utilities.R", "find_orthologs", list(listId = lid, targetTaxId = 10090),
                     list(find_orthologs = function(ids, s, t, f, m) list(rows = list(), args = list(s, t, f, m))), ws)
  expect_equal(out$args, list(9606L, 10090L, "USERINPUT", "all"))
  expect_equal(out$targetTaxId, 10090L)
  expect_equal(out$source$name, "genes")
})

test_that("M71: /textmining/extract and /snps/map call EXTRACT and g:SNPense from the workers", {
  e <- .api_env()
  ext <- data.frame(Name = c("TP53", "MDM2"), Type = c(9606L, 9606L), ID = c("ENSP00000269305", "ENSP00000258149"), stringsAsFactors = FALSE)
  rows <- data.frame(id = c("ENSP00000269305", "ENSP00000258149"), name = c("TP53", "MDM2"), stringsAsFactors = FALSE)
  out <- .via_worker(e, "inputs.R", "extract_entities", list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606),
                     list(extract_entities = function(text, taxid, ...) ext, format_extract_entity_rows = function(x) rows,
                          summarize_extract_entity_rows = function(rows, validation, rawResult) list(n = nrow(rows))))
  expect_length(out$rows, 2)
  expect_equal(out$rows[[2]]$name, "MDM2")
  expect_equal(out$organismLabel, flame:::.organism_label(9606L))
  # Nothing found: a 422 from the worker, as before.
  err <- tryCatch(.via_worker(e, "inputs.R", "extract_entities", list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606),
                              list(extract_entities = function(text, taxid, ...) NULL)), flame_api_error = function(c) c)
  expect_equal(err$status, 422)

  res <- data.frame(rs_id = "rs1130233", gene_names = "AKT1", stringsAsFactors = FALSE)
  out <- .via_worker(e, "inputs.R", "gsnpense_convert", list(text = "rs1130233"),
                     list(gsnpense_convert = function(ids) res, format_gsnpense_mapping_rows = function(r) data.frame(snp = "rs1130233", gene = "AKT1"),
                          summarize_gsnpense_mapping = function(parsed, r) list(mapped = 1L),
                          extract_gsnpense_list_ids = function(r, ns) if (ns == "USERINPUT") "AKT1" else "ENSG00000142208"))
  expect_equal(out$rows[[1]]$gene, "AKT1")
  expect_equal(out$genes$ENSG, list("ENSG00000142208"))
  err <- tryCatch(.via_worker(e, "inputs.R", "gsnpense_convert", list(text = "rs1130233"), list(gsnpense_convert = function(ids) NULL)),
                  flame_api_error = function(c) c)
  expect_equal(err$status, 502)
})

test_that("M71: without the worker pool the routes still answer in-process", {
  e <- .api_env()
  e$extract_entities <- function(text, taxid, ...) NULL
  r <- .call(.route(e, "inputs.R", "extract_entities"), body = list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606))
  expect_equal(r$status, 422L)
  expect_match(r$body$error, "No gene or protein names")
})

test_that("the EXTRACT tagger requests of From text are stopped after 2 minutes, alone", {
  e <- .api_env()
  seen <- list()
  e$fetch_async <- function(res, expr, args = list(), ...) { seen[[length(seen) + 1]] <<- list(...); "queued" }
  .call(.route(e, "inputs.R", "extract_entities"), "", list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606))
  .call(.route(e, "inputs.R", "extract_document_entities"), "", list(text = "TP53 binds MDM2 in many tumour cells.", organismTaxId = 9606))
  expect_length(seen, 2)
  for (o in seen) {
    expect_equal(o$timeout_ms, 2 * 60 * 1000)
    expect_match(o$timeout_message, "longer than 2 minutes.*rest of Flame keeps working")
  }
})
