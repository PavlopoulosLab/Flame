# Review items M32, M41, M47, M54, M95, M97, M103 (second wave): run creation and reuse,
# run details, enrichment plots, gene scores and the ranking of result views. No network.

.w2_api_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w"))
  e$require_workspace <- function(req) "w"
  e$submit_run <- function(...) invisible(NULL)
  e
}

# The route handler in api/routes/runs.R whose body mentions `marker`
.w2_route <- function(e, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", "runs.R"))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  fns[[1]]
}

.w2_call <- function(handler, body = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = "", body = body), res = res, ...)
  list(status = res$status, body = out)
}

.w2_genes <- c("TP53", "MYC", "EGFR", "BRCA1", "BRCA2", "PTEN", "KRAS", "AKT1", "CDK2", "CDK4",
               "RB1", "MDM2", "ATM", "CHEK2", "ERBB2", "JAK1", "STAT3", "SMAD4", "APC", "VHL")

test_that("M32/X1: a run that ended with 0 terms is never reused; a queued or finished one is", {
  e <- .w2_api_env()
  lst <- e$create_list("w", "L", .w2_genes[1:10])
  post <- .w2_route(e, "insert_run")
  body <- list(listId = lst$id, tools = list("gprofiler"), datasources = list("GO:BP"))
  first <- .w2_call(post, body)$body
  expect_length(first$created, 1)
  # Still queued (no result count yet): reused.
  expect_equal(.w2_call(post, body)$body$reused[[1]], first$created[[1]])
  # Finished with 0 terms: a new run, not the empty one.
  e$db_exec("UPDATE runs SET status = 'complete', result_count = 0 WHERE id = ?", list(first$created[[1]]))
  second <- .w2_call(post, body)$body
  expect_length(second$created, 1)
  expect_length(second$reused, 0)
  # Finished with terms: reused.
  e$db_exec("UPDATE runs SET status = 'complete', result_count = 4 WHERE id = ?", list(second$created[[1]]))
  expect_equal(.w2_call(post, body)$body$reused[[1]], second$created[[1]])

  # The same for GSEA.
  rk <- e$create_list("w", "R", .w2_genes, scores = seq(10, -9))
  gbody <- list(listId = rk$id, paradigm = "GSEA", tools = list("clusterprofiler"), datasources = list("GO:BP"))
  g1 <- .w2_call(post, gbody)$body
  expect_length(g1$created, 1)
  e$db_exec("UPDATE runs SET status = 'complete', result_count = 0 WHERE id = ?", list(g1$created[[1]]))
  g2 <- .w2_call(post, gbody)$body
  expect_length(g2$created, 1)
  expect_false(identical(g2$created[[1]], g1$created[[1]]))
  # Both reuse queries carry the check.
  src <- paste(readLines(file.path(e$FLAME_ROOT, "api", "routes", "runs.R")), collapse = "\n")
  expect_equal(lengths(regmatches(src, gregexpr("COALESCE(result_count, 1) > 0", src, fixed = TRUE))), 2)
})

test_that("M41: a tool that offers none of the chosen sources is skipped, not run", {
  e <- .w2_api_env()
  lst <- e$create_list("w", "L", .w2_genes[1:10])
  post <- .w2_route(e, "insert_run")
  got <- .w2_call(post, list(listId = lst$id, tools = list("gprofiler"), datasources = list("PANGLAO")))
  expect_equal(got$status, 200)
  expect_length(got$body$created, 0)
  expect_length(got$body$skipped, 1)
  expect_equal(got$body$skipped[[1]]$tool, "gprofiler")
  expect_match(got$body$skipped[[1]]$reason, "offers none of the chosen sources")
  expect_equal(e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ?", list("w"))$n, 0)
})

test_that("M95: the list itself, or a list of another organism, is not used as the background", {
  e <- .w2_api_env()
  lst <- e$create_list("w", "L", .w2_genes[1:10])
  bgHuman <- e$create_list("w", "BG", .w2_genes)
  bgMouse <- e$create_list("w", "Mouse BG", c("Trp53", "Myc", "Egfr"), taxid = 10090L)
  post <- .w2_route(e, "insert_run")
  params <- function(id) e$from_json(e$db_query("SELECT params_json FROM runs WHERE id = ?", list(id))$params_json)
  # g:Profiler with the list as its own background: the genome is used.
  got <- .w2_call(post, list(listId = lst$id, tools = list("gprofiler"), datasources = list("GO:BP"),
                             perTool = list(gprofiler = list(backgroundListId = lst$id))))$body
  expect_equal(params(got$created[[1]])$backgroundMode, "genome")

  # Custom gene sets: another organism, or the list itself, is ignored; a matching list is used.
  e$get_source_sets <- function(ws, sid) list(name = "S", sets = list(list(id = "S1", name = "set", genes = .w2_genes[1:5])))
  custom <- function(bg) .w2_call(post, list(listId = lst$id, sourceIds = list("s1"), perTool = list(custom = list(backgroundListId = bg))))$body$created[[1]]
  for (bg in c(bgMouse$id, lst$id)) {
    r <- e$db_query("SELECT bg_list_name, params_json FROM runs WHERE id = ?", list(custom(bg)))
    expect_true(is.na(r$bg_list_name))
    expect_equal(e$from_json(r$params_json)$backgroundMode, "genome")
  }
  expect_equal(params(custom(bgHuman$id))$backgroundList, "BG")
})

test_that("M97: run details use the run's own list, found by its id", {
  e <- .w2_api_env()
  other <- e$create_list("w", "X", .w2_genes)          # an unrelated list with the run's list name
  own <- e$create_list("w", "X (2)", .w2_genes[1:3])
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_id, list_name, taxid, params_json, status, created)
             VALUES ('r1', 'w', 1, 1, 'g:Profiler', ?, 'X', 9606, '{}', 'complete', 1)", list(own$id))
  e$run_output <- function(ws, id) list(results = NULL, conversionTable = data.frame(input = .w2_genes[1:2], target = .w2_genes[1:2]))
  d <- .w2_call(.w2_route(e, "mappedCount"), id = "r1")$body
  expect_equal(d$inputSize, 3)
  expect_equal(d$mappedCount, 2)
  expect_equal(unlist(d$unmapped), "EGFR")
  # A run without a list id (an older session file) still finds its list by name.
  e$db_exec("UPDATE runs SET list_id = NULL, list_name = 'X (2)' WHERE id = ?", list("r1"))
  expect_equal(.w2_call(.w2_route(e, "mappedCount"), id = "r1")$body$inputSize, 3)
  # The list is gone: the run's own inputs are used.
  e$db_exec("UPDATE runs SET list_id = 'gone', list_name = 'gone' WHERE id = ?", list("r1"))
  expect_equal(.w2_call(.w2_route(e, "mappedCount"), id = "r1")$body$inputSize, 2)
})

test_that("M103: a GSEA run without a stored ranking says so plainly", {
  e <- .w2_api_env()
  e$get_run_row <- function(ws, id) list(paradigm = "GSEA")
  e$run_output <- function(ws, id) list(results = NULL, gseaRanking = NULL)
  got <- .w2_call(.w2_route(e, "gsea_running_score"), list(terms = list("T1")), id = "r1")
  expect_equal(got$status, 409)
  expect_equal(got$body$error, "This run has no stored ranking. Run it again to draw enrichment plots.")
})

test_that("M54: gene scores map term genes back to the run's list IDs", {
  e <- .w2_api_env()
  ens <- sprintf("ENSG%011d", 1:15)
  lst <- e$create_list("w", "Ranked", ens, scores = seq(7, -7), idFormat = "ENSG")
  e$create_list("w", "Ranked (old)", rev(ens), scores = seq(-7, 7))    # must not lend its scores
  params <- list(listHash = e$list_content_hash(e$get_list("w", lst$id)))
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_id, list_name, taxid, params_json, status, created)
             VALUES ('g1', 'w', 1, 1, 'clusterProfiler', 'GSEA', ?, 'Ranked (old)', 9606, ?, 'complete', 1)", list(lst$id, e$to_json(params)))
  ct <- data.frame(input = ens[c(2, 5)], target = c("4609", "7157"), name = c("MYC", "TP53"), stringsAsFactors = FALSE)
  results <- data.frame(Term_ID = c("T1", "T2"), `Positive Hits` = c("TP53, MYC", "MYC,NOVEL"), check.names = FALSE)
  e$run_output <- function(ws, id) list(results = results, conversionTable = ct,
    gseaRanking = list(symbols = c("NOVEL", "TP53"), scores = c(9.5, 1)))
  route <- .w2_route(e, ".gene_scores(out")
  got <- .w2_call(route, id = "g1")
  expect_equal(got$status, 200)
  g <- got$body$genes
  expect_equal(g$gene, c("TP53", "MYC", "NOVEL"))
  expect_equal(g$input, c(ens[5], ens[2], "NOVEL"))
  expect_equal(g$position, c(5L, 2L, NA))
  # List scores first; a gene missing from the list takes the score of the GSEA ranking.
  expect_equal(g$score, c(3, 6, 9.5))
  expect_true(got$body$ranked)
  expect_false(got$body$listChanged)
  # JSON: missing values are null, not dropped.
  json <- jsonlite::toJSON(got$body, auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE, dataframe = "rows")
  expect_match(json, '"position":null')
  # A conversion table with no name column: each gene keeps its own ID, not the first gene's.
  e$run_output <- function(ws, id) list(results = data.frame(Term_ID = "T1", `Positive Hits` = "4609,9606.ENSG00000000003,NOVEL", check.names = FALSE),
    conversionTable = ct[, c("input", "target")])
  noName <- .w2_call(route, id = "g1")$body$genes
  expect_equal(noName$input, c(ens[2], ens[3], "NOVEL"))
  expect_equal(noName$position, c(2L, 3L, NA))
  # The list was edited after the run.
  e$db_exec("UPDATE lists SET ids_json = ? WHERE id = ?", list(e$to_json(rev(ens)), lst$id))
  expect_true(.w2_call(route, id = "g1")$body$listChanged)
  # A run with no list left and no ranking: genes, without scores.
  e$db_exec("UPDATE runs SET list_id = 'gone', list_name = 'gone' WHERE id = ?", list("g1"))
  e$run_output <- function(ws, id) list(results = results, conversionTable = NULL)
  none <- .w2_call(route, id = "g1")$body
  expect_false(none$ranked)
  expect_true(all(is.na(none$genes$score)))
})

test_that("M47: a ranking metric missing on every term ranks by significance and says so", {
  p <- c(0.04, 1e-8, 0.002)
  r <- data.frame(Source = "GO:BP", Term_ID = c("GO:0000001", "GO:0000002", "GO:0000003"), Function = c("a", "b", "c"),
                  `P-value` = p, `-log10Pvalue` = -log10(p), `Term Size` = 10, `Query size` = 5, `Intersection Size` = 2,
                  `Gene Ratio` = c(0.5, 0.1, 0.3), `Term Coverage %` = 20, `Fold Enrichment` = NA_real_, NES = NA_real_,
                  `Positive Hits` = "A,B", Term_ID_noLinks = c("GO:0000001", "GO:0000002", "GO:0000003"),
                  check.names = FALSE, stringsAsFactors = FALSE)
  fe <- apply_top_sort(r, 2, "Fold Enrichment")
  expect_equal(fe$Term_ID, c("GO:0000002", "GO:0000003"))
  expect_equal(attr(fe, "sortBy"), "-log10Pvalue")
  expect_equal(attr(apply_top_sort(r, 3, "NES"), "sortBy"), "-log10Pvalue")
  # A column that is not there at all.
  noCol <- apply_top_sort(r[, setdiff(names(r), "Fold Enrichment")], 3, "Fold Enrichment")
  expect_equal(noCol$Term_ID, c("GO:0000002", "GO:0000003", "GO:0000001"))
  # A metric that is there is used, and reported as asked.
  gr <- apply_top_sort(r, 3, "Gene Ratio")
  expect_equal(gr$Term_ID, c("GO:0000001", "GO:0000003", "GO:0000002"))
  expect_equal(attr(gr, "sortBy"), "Gene Ratio")
  expect_equal(build_view(r, "barchart", top = 2, sortBy = "Fold Enrichment")$sortBy, "-log10Pvalue")
  expect_equal(build_view(r, "barchart", top = 2, sortBy = "Gene Ratio")$sortBy, "Gene Ratio")
})

test_that("pathway-links: a conversion table with no name column maps each gene on its own", {
  e <- .w2_api_env()
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_id, list_name, taxid, params_json, status, created)
             VALUES (?, 'w', 1, 1, 'STRING', 'ORA', NULL, 'L', 9606, '{}', 'complete', 1)", list("p1"))
  e$run_output <- function(ws, id) list(
    results = data.frame(Source = "KEGG", Term_ID = "KEGG:04110", Function = "Cell cycle", `Positive Hits` = "9606.ENSP1,9606.MYC,EGFR", check.names = FALSE),
    conversionTable = data.frame(input = "TP53", target = "9606.ENSP1", stringsAsFactors = FALSE))
  e$pathway_links <- function(term, genes, taxid, scores = NULL) list(genes = genes)
  route <- .w2_route(e, "pathway_links(")
  got <- .w2_call(route, body = list(termId = "KEGG:04110"), id = "p1")
  expect_equal(got$body$genes, c("TP53", "MYC", "EGFR"))
})

test_that("a run finds its list again after the list is deleted and restored under a new id", {
  e <- .w2_api_env()
  run_list_row <- function(r) { env <- new.env(parent = e); for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", "runs.R"))) eval(x, env); env$.run_list_row("w", r) }
  old <- e$create_list("w", "L", .w2_genes[1:5])
  h <- e$list_content_hash(e$get_list("w", old$id))   # as runs.R stores it, from the list row
  e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_id, list_name, taxid, params_json, status, created) VALUES ('r1', 'w', 1, 1, 'g:Profiler', ?, 'L', 9606, ?, 'complete', 1)",
            list(old$id, as.character(jsonlite::toJSON(list(listHash = h), auto_unbox = TRUE))))
  e$db_exec("DELETE FROM lists WHERE id = ?", list(old$id))
  restored <- e$create_list("w", "L", .w2_genes[1:5])                 # Undo: same name and contents, new id
  expect_equal(run_list_row(e$get_run_row("w", "r1"))$id, restored$id)
  e$db_exec("DELETE FROM lists WHERE id = ?", list(restored$id))
  e$create_list("w", "L", .w2_genes[6:10])                            # a different list with that name
  expect_null(run_list_row(e$get_run_row("w", "r1")))
})
