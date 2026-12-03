# miREvidence client, with the API replaced by canned answers (no network, no token needed).

.ix <- function(mirna, gene, score = 5, lt = 0, direct = 0, fun = 0, weak = 1, nonfun = 0, exps = 0, pmids = list(1L))
  list(mirna_name = mirna, gene_name = gene, score = score, n_low_throughput = lt, n_direct = direct, mtb_functional = fun,
       mtb_weak = weak, mtb_non_functional = nonfun, experiments = exps, publications = 1, pmids = pmids, sources = list("miRTarBase"))

# A fake miREvidence: hsa-miR-21 -> -5p (2,500 targets: 3 pages) and -3p (2); hsa-miR-155-5p (3); mmu-miR-155-5p (1).
.fake_db <- function() {
  g5 <- lapply(sprintf("G%04d", 1:2500), function(g) .ix("hsa-miR-21-5p", g))
  g5[[1]] <- .ix("hsa-miR-21-5p", "PTEN", score = 12, lt = 4, direct = 2, fun = 3, exps = 9)
  g5[[2]] <- .ix("hsa-miR-21-5p", "PDCD4", score = 10, lt = 2, fun = 1, exps = 5)
  g5[[3]] <- .ix("hsa-miR-21-5p", "CONTRA", score = 1, weak = 0, nonfun = 2)                   # contradicted only
  g5[[1700]] <- .ix("hsa-miR-21-5p", "BAD")                                                     # a row the API fails on
  list(`hsa-miR-21-5p` = g5,
       `hsa-miR-21-3p` = list(.ix("hsa-miR-21-3p", "PTEN"), .ix("hsa-miR-21-3p", "CDC25A", direct = 1, exps = 1)),
       `hsa-miR-155-5p` = list(.ix("hsa-miR-155-5p", "SOCS1", score = 9, lt = 3, fun = 2, exps = 4), .ix("hsa-miR-155-5p", "PTEN"), .ix("hsa-miR-155-5p", "SHIP1")),
       `mmu-miR-155-5p` = list(.ix("mmu-miR-155-5p", "Socs1", lt = 1, fun = 1)))
}
.fake_api <- function(log = new.env()) {
  db <- .fake_db()
  log$calls <- list()
  function(req) {
    u <- httr2::url_parse(req$url); q <- u$query
    log$calls[[length(log$calls) + 1]] <- c(list(path = u$path), q)
    good <- identical(httr2::req_get_headers(req, redacted = "reveal")$Authorization, "Bearer test-token")
    if (endsWith(u$path, "/health")) return(httr2::response_json(body = list(status = "ok", database = TRUE, authenticated = good)))
    if (!good) return(httr2::response_json(401L, body = list(detail = "Invalid Bearer token")))
    names <- strsplit(q$mirna, ",")[[1]]
    expand <- function(n) { k <- names(db)[tolower(names(db)) == tolower(n) | startsWith(tolower(names(db)), paste0(tolower(n), "-"))]; k[grepl("-[35]p$", k) | tolower(k) == tolower(n)] }
    resolved <- lapply(names, function(n) list(query = n, mirna_dbids = list(), mirna_names = as.list(expand(n)), gene_dbids = list(), gene_names = list()))
    rows <- unlist(lapply(names, function(n) unlist(db[expand(n)], recursive = FALSE)), recursive = FALSE)
    lim <- as.integer(q$limit); off <- as.integer(q$offset %||% 0L)
    page <- if (off < length(rows)) rows[(off + 1):min(length(rows), off + lim)] else list()
    # like the real API: a page with a row it cannot serve fails whole
    if (any(vapply(page, function(i) identical(i$gene_name, "BAD"), TRUE))) return(httr2::response(500L))
    httr2::response_json(body = list(items = page, limit = lim, offset = off, has_more = off + lim < length(rows), total = length(rows), resolved = resolved))
  }
}
.with_fake <- function(code, token = "test-token", log = new.env()) {
  withr::local_envvar(FLAME_MIREVIDENCE_TOKEN = token, FLAME_CACHE_DIR = withr::local_tempdir(.local_envir = parent.frame()), .local_envir = parent.frame())
  httr2::with_mocked_responses(.fake_api(log), code)
}

test_that("miRNA names get the organism's prefix; MIMAT accessions and prefixed names are kept", {
  expect_equal(mirevidence_name(c("miR-21-5p", "MIR21", "let-7a", "hsa-miR-155-5p", "MIMAT0000421", "mmu-miR-1a"), "hsa"),
               c("hsa-miR-21-5p", "hsa-miR-21", "hsa-let-7a", "hsa-miR-155-5p", "MIMAT0000421", "mmu-miR-1a"))
  expect_equal(mirevidence_name("miR-155-5p", "mmu"), "mmu-miR-155-5p")
})

test_that("targets: both arms of an arm-less name, every page read, evidence levels, counts per gene", {
  log <- new.env()
  .with_fake({
    r <- mirna_targets("miR-21\nhsa-miR-155-5p\nhsa-miR-999", 9606, 2, source = "mirevidence", evidence = "all")
  }, log = log)
  expect_equal(r$sourceId, "mirevidence")
  expect_equal(unlist(r$mirnas[[1]]$matched), c("hsa-miR-21-5p", "hsa-miR-21-3p"))
  expect_equal(r$mirnas[[1]]$targets, 2500 - 2 + 1)        # 2,500 on -5p minus the contradicted and the failing row, plus CDC25A on -3p
  expect_equal(r$skipped, 1L)
  expect_equal(unlist(r$unmatched), "hsa-miR-999")
  pten <- Filter(function(g) g$gene == "PTEN", r$genes)[[1]]
  expect_equal(pten$count, 3); expect_equal(pten$score, 12)   # three mature miRNAs: miR-21-5p, miR-21-3p and miR-155-5p
  expect_setequal(unlist(pten$matched), c("hsa-miR-21-5p", "hsa-miR-21-3p", "hsa-miR-155-5p"))
  expect_setequal(unlist(pten$mirnas), c("miR-21", "hsa-miR-155-5p"))
  expect_equal(r$genes[[1]]$gene, "PTEN")                  # most microRNAs first, then the best evidence
  expect_false("CONTRA" %in% vapply(r$genes, `[[`, "", "gene"))
  expect_equal(unlist(r$selected), "PTEN")
  # the 2,500 rows of hsa-miR-21-5p came in pages of 1000; the page with the failing row (offsets 1000-1999)
  # was split in halves down to that row
  q21 <- Filter(function(q) identical(q$mirna, "hsa-miR-21-5p") && !(q$limit == "1" && q$offset == "0"), log$calls)   # not the row-count probe
  pages <- vapply(q21, function(q) paste(q$offset, q$limit), "")
  expect_true(all(c("0 1000", "1000 1000", "2000 500") %in% pages))
  expect_true(all(c("1000 500", "1500 500", "1500 250", "1500 125", "1625 125", "1625 63", "1688 62", "1698 2", "1699 1") %in% pages))
  expect_setequal(grep(" 1$", pages, value = TRUE), c("1698 1", "1699 1"))   # single rows asked only next to the failing one

  .with_fake(s <- mirna_targets("miR-21\nhsa-miR-155-5p", 9606, 1, source = "mirevidence", evidence = "strong"))
  expect_setequal(vapply(s$genes, `[[`, "", "gene"), c("PTEN", "PDCD4", "SOCS1"))
  .with_fake(d <- mirna_targets("miR-21\nhsa-miR-155-5p", 9606, 1, source = "mirevidence", evidence = "direct"))
  expect_setequal(vapply(d$genes, `[[`, "", "gene"), c("PTEN", "CDC25A"))
  expect_equal(unlist(d$noTargets), "hsa-miR-155-5p")      # found, but nothing direct
})

test_that("mouse: names without a prefix are read as mmu-, with mouse gene symbols", {
  .with_fake(r <- mirna_targets("miR-155-5p", 10090, 1, source = "mirevidence", evidence = "all"))
  expect_equal(unlist(r$mirnas[[1]]$matched), "mmu-miR-155-5p")
  expect_equal(r$genes[[1]]$gene, "Socs1")
})

test_that("each microRNA is read once, then from the cache", {
  log <- new.env()
  withr::local_envvar(FLAME_MIREVIDENCE_TOKEN = "test-token", FLAME_CACHE_DIR = withr::local_tempdir())
  httr2::with_mocked_responses(.fake_api(log), mirna_targets("hsa-miR-155-5p", 9606, 1, source = "mirevidence"))
  expect_equal(length(log$calls), 4L)                      # health check, name lookup, row count, one page of interactions
  httr2::with_mocked_responses(.fake_api(log), mirna_targets("hsa-miR-155-5p", 9606, 1, source = "mirevidence", evidence = "all"))
  expect_equal(length(log$calls), 1L)                      # (a new log) only the name lookup again: health remembered, pages cached
})

test_that("no token, a refused token, the API down or an organism it lacks: miRDB instead, with a note", {
  local_mocked_bindings(.mirdb_targets = function(ids, taxid, minMirnas) list(sourceId = "mirdb", genes = list(), mirnas = list()))
  withr::local_envvar(FLAME_MIREVIDENCE_TOKEN = "", FLAME_CACHE_DIR = withr::local_tempdir())
  expect_equal(mirna_sources()$default, "mirdb")
  expect_false(mirna_sources()$sources[[2]]$available)
  r <- mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence")
  expect_equal(r$sourceId, "mirdb"); expect_match(r$fallback, "not set up")
  # token refused (checked by /health): miRDB, and the sources list shows it as unavailable for a while
  .with_fake(r <- mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence"), token = "wrong")
  expect_match(r$fallback, "did not accept")
  # organism miREvidence does not cover
  .with_fake(r <- mirna_targets("hsa-miR-21-5p", 4932, source = "mirevidence"))
  expect_match(r$fallback, "no microRNA targets for this organism")
})

test_that("the API down: the health check fails fast, miRDB is used and the sources list says so", {
  local_mocked_bindings(.mirdb_targets = function(ids, taxid, minMirnas) list(sourceId = "mirdb", genes = list(), mirnas = list()))
  withr::local_envvar(FLAME_MIREVIDENCE_TOKEN = "test-token", FLAME_CACHE_DIR = withr::local_tempdir())
  calls <- 0L
  down <- function(req) { calls <<- calls + 1L; httr2::response_json(503L, body = list(detail = "down")) }
  r <- httr2::with_mocked_responses(down, mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence"))
  expect_equal(r$sourceId, "mirdb"); expect_match(r$fallback, "could not be reached|down")
  expect_equal(calls, 1L)                                    # only the health check
  s <- mirna_sources()
  expect_equal(s$default, "mirdb")
  expect_false(s$sources[[2]]$available)
  # remembered: the next search does not ask again for a while
  r2 <- httr2::with_mocked_responses(down, mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence"))
  expect_equal(calls, 1L); expect_equal(r2$sourceId, "mirdb")
  # failing in the middle of a search (after a good health check) also falls back
  .mirevidence_status_set(TRUE)
  r3 <- httr2::with_mocked_responses(down, mirna_targets("hsa-miR-21-5p", 9606, source = "mirevidence"))
  expect_equal(r3$sourceId, "mirdb")
  expect_false(mirevidence_status()$ok)
})

test_that("the microRNA limit is 2,000 by default", {
  expect_equal(MIRNA_MAX, 2000L)
  many <- paste(sprintf("hsa-miR-%d", 1:2001), collapse = "\n")
  expect_error(mirna_targets(many, 9606, source = "mirevidence"), "At most 2,000 microRNAs")
})

test_that("a search that takes too long stops and falls back to miRDB", {
  local_mocked_bindings(.mirdb_targets = function(ids, taxid, minMirnas) list(sourceId = "mirdb", genes = list(), mirnas = list()))
  local_mocked_bindings(MIREVIDENCE_BUDGET = -1)
  .with_fake(r <- mirna_targets("hsa-miR-155-5p", 9606, 1, source = "mirevidence"))
  expect_equal(r$sourceId, "mirdb")
  expect_match(r$fallback, "took longer than")
})
