# Regression tests for review items L74, L75 and L76 (themes and the comparison's top terms).

# 60 terms of 10 genes drawn from 40: many overlaps, so Louvain has several near-equal partitions to choose from.
fixl_theme_terms <- function() {
  set.seed(7)
  genes <- sprintf("G%02d", 1:40)
  data.frame(id = sprintf("GO:%07d", 1:60), name = paste("term", 1:60), source = "GO:BP", pvalue = 10^-runif(60, 2, 10),
             genes = vapply(1:60, function(i) paste(sample(genes, 10), collapse = ","), ""), stringsAsFactors = FALSE)
}
fixl_memb <- function(th) { m <- integer(0); for (k in seq_along(th$themes)) m[unlist(th$themes[[k]]$terms)] <- k; m[sort(names(m))] }

test_that("L74: the same terms give the same themes on every call", {
  terms <- fixl_theme_terms()
  runs <- lapply(1:10, function(i) { set.seed(100 + i); fixl_memb(term_themes(terms, cutoff = 0.2)) })
  for (r in runs[-1]) expect_identical(r, runs[[1]])
})

test_that("L74: themes leave the caller's random numbers alone", {
  terms <- fixl_theme_terms()
  set.seed(42); before <- .Random.seed
  term_themes(terms, cutoff = 0.2)
  expect_identical(.Random.seed, before)
  # With no seed set yet, none is left behind either.
  if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
  term_themes(terms, cutoff = 0.2)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("L76: themes report how many terms there were before the cap", {
  terms <- fixl_theme_terms()
  th <- term_themes(terms, cutoff = 0.2, maxTerms = 25L)
  expect_equal(th$termCount, 25L)
  expect_equal(th$totalTerms, 60L)
  # The 25 kept are the most significant ones.
  expect_setequal(unlist(lapply(th$themes, `[[`, "terms")), terms$id[order(terms$pvalue)][1:25])
  all <- term_themes(terms, cutoff = 0.2)
  expect_equal(all$termCount, 60L)
  expect_equal(all$totalTerms, 60L)
  expect_equal(term_themes(terms[0, ], cutoff = 0.2)$totalTerms, 0L)
})

fixl_run <- function(id, tool, ids) {
  r <- fake_results()[0, ]
  r <- r[rep(1, length(ids)), ]
  r$Source <- "GO:BP"; r$Term_ID <- ids; r$Term_ID_noLinks <- ids; r$Function <- paste("term", ids)
  r$`P-value` <- 10^-seq_along(ids); r$`-log10Pvalue` <- seq_along(ids); r$`Term Size` <- 50
  r$`Intersection Size` <- 3; r$`Positive Hits` <- "A,B,C"; r$link <- NA
  list(id = id, tool = tool, displayNumber = 1, organism = 9606, listName = "L", analyteType = "GENE",
       inputIds = LETTERS[1:10], params = list(datasources = "GO:BP", threshold = 0.05, metric = "fdr"),
       results = r, conversionTable = data.frame(input = LETTERS, target = LETTERS, name = LETTERS), backgroundSize = 20000L)
}

test_that("L75: the default 'found by at least' is a strict majority of the runs", {
  tools <- c("gProfiler", "STRING", "Enrichr", "WebGestalt")
  # Run k finds the shared term GO:S plus one term of its own.
  mk <- function(M) suppressMessages(build_comparison(lapply(seq_len(M), function(k) fixl_run(paste0("r_", k), tools[k], c("GO:S", sprintf("GO:%d", k))))))
  for (M in 2:4) {
    v <- comparison_view(mk(M), "top", top = "all")
    expect_equal(v$minAgreement, M %/% 2 + 1L, info = paste(M, "runs"))
    split <- comparison_view(mk(M), "top", top = "all", settings = list(splitBySource = TRUE))
    expect_equal(split$minAgreement, M %/% 2 + 1L, info = paste(M, "runs, split by source"))
  }
  # One active run: 1 of 1.
  expect_equal(comparison_view(mk(2), "top", list(runs = "r_1"), top = "all")$minAgreement, 1L)
  # With 2 runs, a term only one run found is no longer eligible by default.
  v2 <- comparison_view(mk(2), "top", top = "all")
  expect_equal(vapply(v2$terms, `[[`, "", "id"), "GO:S")
  # An explicit choice is still honoured.
  expect_equal(comparison_view(mk(2), "top", top = "all", settings = list(minAgreement = 1))$eligibleCount, 3L)
})
