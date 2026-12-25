# Transcription factors of fly lists through RcisTarget (R/core-cistarget.R) and the /analyses route.

test_that("TF annotations are parsed without the tags, keeping brackets that belong to gene names", {
  expect_equal(.cistarget_tfs("CG7368; l(3)neo38 (directAnnotation). l(2)k10201; E(spl)m3-HLH (inferredBy_Orthology). "),
               c("CG7368", "l(3)neo38", "l(2)k10201", "E(spl)m3-HLH"))
  expect_equal(.cistarget_tfs("hb; hb; klu (inferredBy_MotifSimilarity_n_Orthology). "), c("hb", "klu"))
  expect_equal(.cistarget_tfs(""), character(0))
  expect_equal(.cistarget_tfs(NA), character(0))
  expect_equal(.cistarget_tfs(NULL), character(0))
})

test_that("list entries are matched to the database's gene names: as they are, by case, or through their FlyBase gene", {
  skip_if_not_installed("org.Dm.eg.db")
  db <- c("Eip74EF", "br", "EcR", "usp", "Hr3")
  g <- .cistarget_genes(c("Eip74EF", "BR", "FBgn0000567", "CG32180", "E74", "Ecr", "nonsense_gene", "", NA, "usp"), db, "org.Dm.eg.db")
  expect_equal(g$genes, c("Eip74EF", "br", "EcR", "usp"))
  expect_equal(unname(g$from[c("BR", "FBgn0000567", "CG32180", "E74", "Ecr")]), c("br", "Eip74EF", "Eip74EF", "Eip74EF", "EcR"))
  expect_equal(g$missing, "nonsense_gene")
  expect_equal(g$total, 8)   # empty and NA entries are not entries
  # A newer symbol finds the database's older name through the gene's synonyms.
  g2 <- .cistarget_genes("Eip74EF", c("E74", "br"), "org.Dm.eg.db")
  expect_equal(g2$genes, "E74")
})

# A small rankings database: 1,000 genes, 60 motifs. Motif m1 ranks g1..g1000 in order (the list's genes first),
# m2 in reverse (the list's genes last), the others at random.
.fake_cistarget <- function() {
  skip_if_not_installed("RcisTarget")
  genes <- sprintf("g%d", 1:1000)
  set.seed(1)
  m <- rbind(1:1000, 1000:1, t(replicate(58, sample(1000))))
  colnames(m) <- genes
  rk <- tibble::as_tibble(cbind(data.frame(motifs = c("m1", "m2", sprintf("r%d", 1:58))), as.data.frame(m)))
  rankings <- new("rankingRcisTarget", rankings = rk, rowType = "motif", colType = "gene",
                  org = "", genome = "", description = "test", nColsInDB = 1000L, maxRank = Inf)
  annot <- data.table::data.table(motif = c("m1", "m1", "m2"), TF = c("bcd", "l(2)k10201", "hb"),
                                  directAnnotation = c(TRUE, FALSE, TRUE), inferred_Orthology = c(FALSE, FALSE, FALSE),
                                  inferred_MotifSimil = c(FALSE, TRUE, FALSE),
                                  annotationSource = factor(c("directAnnotation", "inferredBy_MotifSimilarity", "directAnnotation")),
                                  description = "")
  data.table::setkey(annot, motif, TF)
  list(rankings = rankings, annotations = annot, genes = genes)
}

test_that("cistarget_tfs ranks the factors of enriched motifs, with confidence, motifs and the genes of the list", {
  skip_if_not_installed("org.Dm.eg.db")
  fk <- .fake_cistarget()
  local_mocked_bindings(.cistarget_db = function(taxid) fk, flame_progress = function(...) invisible(NULL))
  r <- cistarget_tfs(c(sprintf("g%d", 1:8), "nope"), taxid = 7227L)
  expect_equal(r$tool, "RcisTarget"); expect_equal(r$method, "rcistarget"); expect_equal(r$taxid, 7227L)
  expect_equal(r$queried, 8); expect_equal(r$total, 9); expect_equal(unlist(r$dropped), "nope")
  nm <- vapply(r$regulators, `[[`, "", "name")
  expect_setequal(nm, c("bcd", "l(2)k10201"))   # m1 only: m2 ranks the list last
  bcd <- r$regulators[[which(nm == "bcd")]]
  expect_equal(bcd$confidence, "high"); expect_equal(bcd$libraries[[1]]$library, "m1")
  expect_true(length(bcd$overlap) > 0 && all(unlist(bcd$overlap) %in% sprintf("g%d", 1:8)))
  expect_equal(r$regulators[[which(nm == "l(2)k10201")]]$confidence, "low")
  expect_equal(r$regulators[[1]]$name, "bcd")   # same NES: high confidence first
  expect_equal(r$motifs[[1]]$motif, "m1")
  expect_match(r$note, "1 entry was not found")
  expect_error(cistarget_tfs(c("g1", "g2", "x", "y"), taxid = 7227L), "at least 5 are needed")
  expect_error(cistarget_tfs(sprintf("g%d", 496:505), taxid = 7227L), "No motif is enriched")   # mid-ranked by m1 and m2: nothing to find
})

test_that("cistarget_tfs gives genes back as the user entered them", {
  skip_if_not_installed("org.Dm.eg.db")
  fk <- .fake_cistarget()
  local_mocked_bindings(.cistarget_db = function(taxid) fk, flame_progress = function(...) invisible(NULL))
  mine <- c("G1", "G2", "G3", sprintf("g%d", 4:8))   # other case than the database's g1, g2, g3
  r <- cistarget_tfs(mine, taxid = 7227L)
  expect_true(all(unlist(lapply(r$regulators, `[[`, "overlap")) %in% mine))
  expect_true("G1" %in% unlist(r$regulators[[1]]$overlap))
  expect_true(all(unlist(r$motifs[[1]]$genes) %in% mine))
})

test_that("cistarget_tfs keeps every high-confidence factor and says how many others it left out", {
  skip_if_not_installed("org.Dm.eg.db")
  fk <- .fake_cistarget()
  hi <- sprintf("hi%03d", 1:130); lo <- sprintf("lo%03d", 1:150)
  fk$annotations <- data.table::data.table(motif = "m1", TF = c(lo, hi), directAnnotation = rep(c(FALSE, TRUE), c(150, 130)), inferred_Orthology = FALSE,
                                           inferred_MotifSimil = rep(c(TRUE, FALSE), c(150, 130)),
                                           annotationSource = factor(rep(c("inferredBy_MotifSimilarity", "directAnnotation"), c(150, 130))), description = "")
  data.table::setkey(fk$annotations, motif, TF)
  local_mocked_bindings(.cistarget_db = function(taxid) fk, flame_progress = function(...) invisible(NULL))
  r <- cistarget_tfs(sprintf("g%d", 1:8), taxid = 7227L)
  conf <- vapply(r$regulators, `[[`, "", "confidence")
  expect_equal(sum(conf == "high"), 130); expect_equal(sum(conf == "low"), 100)
  expect_equal(r$factorsFound, list(high = 130L, low = 150L))
  expect_match(r$note, "Of the 150 factors linked only through a similar motif, the first 100 are kept")
})

test_that("a cisTarget file is downloaded under its own temporary name, and a broken download is not kept", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(flame_cache_dir = function(...) dir)
  parts <- character(0)
  answer <- function(announced) function(url, config, ...) {
    parts <<- c(parts, config$output$path)
    writeLines("0123456789", config$output$path, sep = "")
    structure(list(status_code = 200L, headers = structure(list(`content-length` = announced), class = c("insensitive", "list"))), class = "response")
  }
  local_mocked_bindings(GET = answer("999"), .package = "httr")
  expect_error(.cistarget_file("a/b.tbl"), "cut off")
  expect_length(list.files(dir), 0)
  local_mocked_bindings(GET = answer("10"), .package = "httr")
  expect_equal(basename(.cistarget_file("a/b.tbl")), "b.tbl")
  expect_equal(list.files(dir), "b.tbl")
  expect_false(anyDuplicated(parts) > 0)
})

test_that("cistarget_tfs refuses organisms without a cisTarget database", {
  expect_error(cistarget_tfs(sprintf("G%d", 1:10), taxid = 9606L), "covers Drosophila")
})

test_that("/analyses tf: RcisTarget for fly lists, ChEA3 for human lists, and the wrong pairing is refused", {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv()); e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e)); source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE))
  ws <- e$create_workspace()
  e$create_list(ws, "fly", c("Eip74EF", "br", "EcR", "usp", "Hr3"), taxid = 7227L)
  e$create_list(ws, "human", c("TP53", "MYC", "EGFR", "KRAS", "BRCA1"))
  e$create_list(ws, "mouse", c("Trp53", "Myc", "Egfr", "Kras", "Brca1"), taxid = 10090L)
  ids <- e$db_query("SELECT id, name FROM lists WHERE ws = ?", list(ws)); lid <- setNames(ids$id, ids$name)
  calls <- list(); e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { calls[[length(calls) + 1]] <<- list(fn = fn, args = args, label = label, meta = meta); "task1" }
  env <- new.env(parent = e); h <- NULL
  for (x in parse(file.path(root, "api", "routes", "analyses.R"))) { v <- eval(x, env); if (is.function(v) && grepl("upstream_regulators", paste(deparse(body(v)), collapse = ""), fixed = TRUE)) h <- v }
  call <- function(body) { res <- new.env(); res$status <- 200L; res$setHeader <- function(...) NULL; out <- h(req = list(HTTP_X_FLAME_WORKSPACE = ws, body = body), res = res); list(status = res$status, body = out) }

  expect_equal(call(list(type = "tf", listId = lid[["fly"]]))$status, 202)   # fly list: RcisTarget by default
  expect_equal(calls[[1]]$fn, "cistarget_tfs"); expect_equal(calls[[1]]$args$taxid, 7227L)
  expect_equal(calls[[1]]$meta$method, "rcistarget"); expect_match(calls[[1]]$label, "^Transcription factors \\(RcisTarget\\) of fly")
  call(list(type = "tf", listId = lid[["human"]])); expect_equal(calls[[2]]$fn, "upstream_regulators")   # human list: ChEA3
  call(list(type = "tf", listId = lid[["fly"]], method = "x2k")); expect_equal(calls[[3]]$fn, "cistarget_tfs")   # unknown method: the organism's
  r <- call(list(type = "tf", listId = lid[["fly"]], method = "chea3"))
  expect_equal(r$status, 400); expect_match(r$body$error, "choose RcisTarget")
  r <- call(list(type = "tf", listId = lid[["human"]], method = "rcistarget"))
  expect_equal(r$status, 400); expect_match(r$body$error, "covers Drosophila")
  r <- call(list(type = "tf", listId = lid[["mouse"]]))
  expect_equal(r$status, 400); expect_match(r$body$error, "human gene symbols")
  expect_length(calls, 3)
})

test_that("the fly example's genes are all FlyBase genes", {
  skip_if_not_installed("org.Dm.eg.db")
  x <- example_input("fly_immune")
  genes <- strsplit(x$text, "\n")[[1]]
  expect_equal(genes, FLY_IMMUNE_GENES); expect_false(anyDuplicated(genes) > 0)
  known <- unique(c(AnnotationDbi::keys(org.Dm.eg.db::org.Dm.eg.db, "SYMBOL"), AnnotationDbi::keys(org.Dm.eg.db::org.Dm.eg.db, "ALIAS")))
  expect_equal(setdiff(genes, known), character(0))
  expect_match(x$source, "Lemaitre & Hoffmann 2007")
})

test_that("the fly example puts Relish at the top (online: cisTarget dm6 database)", {
  skip_if(Sys.getenv("FLAME_ONLINE_TESTS") != "true", "set FLAME_ONLINE_TESTS=true to run")
  skip_if_not_installed("RcisTarget")
  r <- cistarget_tfs(FLY_IMMUNE_GENES, taxid = 7227L)
  high <- Filter(function(x) x$confidence == "high", r$regulators)
  expect_true("Rel" %in% vapply(utils::head(high, 3), `[[`, "", "name"))
  expect_true(all(c("Dif", "dl") %in% vapply(utils::head(high, 10), `[[`, "", "name")))
  expect_equal(r$queried, length(FLY_IMMUNE_GENES))
})
