# The robustness check uses the background of the enrichment it checks.
.rb_env <- function() {
  root <- normalizePath(testthat::test_path("..", "..")); e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite")); suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w")); e$require_workspace <- function(req) "w"
  e$n <- 0L
  e$add <- function(name, ids, taxid = 9606L, meta = list()) e$get_list("w", e$create_list("w", name, ids, taxid, "GENE", "USERINPUT", meta)$id)
  e$run <- function(lst, bg = NULL, tool = "gProfiler", paradigm = "ORA", status = "complete") {
    e$n <- e$n + 1L
    p <- list(datasources = "GO:BP", threshold = 0.05, metric = "fdr", backgroundMode = if (is.null(bg)) "genome" else "custom", backgroundList = bg$name, listHash = e$list_content_hash(lst, bg))
    e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, paradigm, list_id, list_name, bg_list_name, taxid, params_json, status, created) VALUES (?, 'w', ?, ?, ?, ?, ?, ?, ?, 9606, ?, ?, ?)",
              list(paste0("r", e$n), e$n, e$n, tool, paradigm, lst$id, lst$name, if (is.null(bg)) NA_character_ else bg$name, as.character(e$to_json(p)), status, e$n))
  }
  e
}
g <- function(a, b) paste0("G", a:b)

test_that("the background of the latest enrichment run is inherited", {
  e <- .rb_env(); bg <- e$add("measured", g(1, 500), meta = list(role = "background")); other <- e$add("other", g(1, 300)); l <- e$add("l", g(1, 60))
  expect_equal(e$robustness_background("w", l)$origin, "genome")
  linked <- e$add("linked", g(1, 60), meta = list(backgroundListId = bg$id))
  b <- e$robustness_background("w", linked); expect_equal(c(b$origin, b$row$id), c("measured", bg$id))
  e$run(linked)                                         # the user chose the whole genome: that is what is checked
  b <- e$robustness_background("w", linked); expect_equal(b$origin, "run"); expect_null(b$row)
  e$run(l); e$run(l, bg)
  b <- e$robustness_background("w", l); expect_equal(c(b$origin, b$row$id), c("run", bg$id))
  expect_length(b$mixed, 1); expect_equal(b$mixed[[1]]$background, "whole genome")
  e$run(l, other, status = "error"); e$run(l, NULL, paradigm = "GSEA"); e$run(l, NULL, tool = "enrichR")   # none of these says otherwise
  expect_equal(e$robustness_background("w", l)$row$id, bg$id)
  # A renamed background is still found; a deleted one is reported, never replaced by the genome.
  e$db_exec("UPDATE lists SET name = 'renamed' WHERE id = ?", list(bg$id)); e$db_exec("UPDATE runs SET bg_list_name = 'renamed' WHERE bg_list_name = ?", list("measured"))
  expect_equal(e$robustness_background("w", l)$row$name, "renamed")
  e$db_exec("DELETE FROM lists WHERE id = ?", list(bg$id))
  expect_error(e$robustness_background("w", l), "was deleted")
  expect_null(e$robustness_background("w", l, "genome")$row)
})

test_that("runs made before the list was edited are not used; chosen backgrounds are checked", {
  e <- .rb_env(); bg <- e$add("measured", g(1, 500)); l <- e$add("l", g(1, 60)); mouse <- e$add("mouse", g(1, 500), 10090L)
  e$run(l, bg); e$db_exec("UPDATE lists SET ids_json = ? WHERE id = ?", list(as.character(e$to_json(g(5, 80))), l$id)); l <- e$get_list("w", l$id)
  expect_equal(e$robustness_background("w", l)$origin, "genome")
  expect_equal(e$robustness_background("w", l, bg$id)$row$id, bg$id)
  expect_error(e$robustness_background("w", l, mouse$id), "another organism"); expect_error(e$robustness_background("w", l, l$id), "own background")
})

test_that("the route hands the inherited background to the worker and records it", {
  e <- .rb_env(); bg <- e$add("measured", g(1, 500)); l <- e$add("l", g(1, 60)); e$run(l, bg)
  task <- NULL
  e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { task <<- list(args = args, meta = meta); "t" }
  e$task_state <- function(...) list(label = "x")
  env <- new.env(parent = e); h <- NULL
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", "analyses.R"))) { v <- eval(x, env); if (is.function(v) && any(grepl("enrichment_robustness", deparse(body(v)), fixed = TRUE))) h <- v }
  post <- function(...) { res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL); h(req = list(HTTP_X_FLAME_WORKSPACE = "", body = list(type = "robustness", listId = l$id, ...)), res = res) }
  post(); expect_equal(task$args$background, g(1, 500)); expect_equal(c(task$meta$background, task$meta$backgroundOrigin), c("measured", "run"))
  post(backgroundListId = "genome"); expect_null(task$args$background); expect_equal(task$meta$backgroundOrigin, "chosen")
})

test_that("gene sets, subsamples and random lists stay inside the background", {
  set.seed(1)
  sets <- do.call(rbind, lapply(1:40, function(i) { s <- sample(g(1, 1000), 40); data.frame(term = paste0("T", i), gene = s, symbol = s, source = "GO:BP", name = paste("set", i)) }))
  sets <- rbind(sets, data.frame(term = "rare", gene = g(498, 520), symbol = g(498, 520), source = "GO:BP", name = "rare"))   # 3 genes in the background: too small there
  local_mocked_bindings(msigdb_sets = function(taxid, sources) sets)
  seen <- list(); real <- .fast_ora
  local_mocked_bindings(.fast_ora = function(query, sets, universe) { seen[[length(seen) + 1]] <<- list(query, sets, universe); real(query, sets, universe) })
  q <- c(g(1, 60), "g501", "G502")
  r <- enrichment_robustness(q, 9606L, "GO:BP", nBoot = 3L, nRandom = 3L, background = tolower(g(1, 500)), backgroundName = "measured")
  expect_length(seen, 7)
  for (s in seen) { expect_true(all(c(s[[1]], unlist(s[[2]]), s[[3]]) %in% g(1, 500))); expect_true(all(lengths(s[[2]]) >= 5)) }
  expect_equal(c(r$backgroundMode, r$backgroundList), c("custom", "measured")); expect_equal(c(r$backgroundSize, r$outsideBackground), c(500, 2))
  expect_match(r$method, 'Background: the 500 genes of "measured"', fixed = TRUE)
  k <- enrichment_robustness(q, 9606L, "GO:BP", nBoot = 2L, nRandom = 2L)
  expect_equal(k$backgroundMode, "genome"); expect_gt(k$universe, 500)
  expect_error(enrichment_robustness(q, 9606L, "GO:BP", background = paste0("ENSG", 1:500), backgroundName = "ids"), 'both in the background "ids"')
})
