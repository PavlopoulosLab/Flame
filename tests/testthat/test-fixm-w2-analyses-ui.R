test_that("M85: robustness sends every significant term, not only the first 300", {
  genes <- paste0("G", 1:3000)
  query <- genes[1:200]
  # 400 sets, each with 20 genes of the list: all significant.
  sets <- do.call(rbind, lapply(1:400, function(i) {
    g <- c(query[((i * 7) %% 180) + 1:20], genes[200 + ((i * 13) %% 2700) + 1:20])
    data.frame(term = paste0("T", i), gene = g, symbol = g, source = if (i %% 2) "GO:BP" else "REAC", name = paste("set", i), stringsAsFactors = FALSE)
  }))
  local_mocked_bindings(msigdb_sets = function(taxid, sources) sets, flame_progress = function(...) invisible(NULL))
  r <- enrichment_robustness(query, 9606L, c("GO:BP", "REAC"), nBoot = 2L, nRandom = 2L)
  expect_gt(r$significant, 300)
  expect_length(r$terms, r$significant)
  p <- vapply(r$terms, `[[`, 0, "padj")
  expect_false(is.unsorted(p))                                    # most significant first
  # M42: the default collections leave out KEGG.
  expect_equal(eval(formals(enrichment_robustness)$sources), c("GO:BP", "REAC"))
})

test_that("survival_km sends its per-group vectors and ticks as JSON arrays, even with one value", {
  pts <- sprintf("S%02d", 1:12)
  m <- matrix(1, 1, 12, dimnames = list("G1", pts))
  # Group A: every sample dies at the same time (one time point, no censoring).
  clin <- list(samples = pts, time = c(rep(10, 6), 5, 8, 12, 15, 20, 25), event = c(rep(1L, 6), 1L, 0L, 1L, 0L, 1L, 0L), strata = NULL,
               table = data.frame(id = pts, arm = rep(c("A", "B"), each = 6)), columns = list("time", "status"),
               timeColumn = "time", eventColumn = "status", strataColumn = NULL)
  k <- survival_km(list(matrix = m), clin, by = "column", column = "arm")
  a <- k$groups[[1]]
  expect_equal(a$group, "A")
  expect_length(a$time, 1)
  # Same settings as the API's flamejson serializer.
  j <- jsonlite::fromJSON(jsonlite::toJSON(k, auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE, dataframe = "rows"),
                          simplifyVector = FALSE)
  ga <- j$groups[[1]]
  for (f in c("time", "surv", "lower", "upper", "nrisk", "nevent", "ncens", "censorTime", "censorSurv", "atRisk"))
    expect_true(is.list(ga[[f]]), info = f)
  expect_equal(unlist(ga$time), 10)
  expect_equal(unlist(ga$nevent), 6)
  expect_length(ga$censorTime, 0)
  expect_true(is.list(j$ticks))
  expect_equal(j$groups[[1]]$n, 6)                                # scalars stay scalars
  expect_equal(j$logrank$df, 1)
  # The R values themselves are unchanged.
  expect_equal(sum(a$nevent) + sum(a$ncens), a$n)
  expect_equal(a$atRisk[1], a$n)
})
