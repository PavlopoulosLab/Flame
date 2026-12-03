# Review 2026-12-03, area "interactors": OmniPath duplicate records, cap notes, MIQL terms, merged STRING seeds,
# seed genes without a value. The network is mocked at .idb_http / .string_call.

.op_row <- function(src, tgt, sg, tg, sources, stim = FALSE, inhib = FALSE, directed = TRUE)
  list(source = src, target = tgt, source_genesymbol = sg, target_genesymbol = tg, is_directed = directed,
       consensus_stimulation = stim, consensus_inhibition = inhib, sources = as.list(sources))

test_that("OmniPath: records of the same seed, partner and direction are combined, not first-come", {
  rows <- list(
    .op_row("P04637", "Q00987", "TP53", "MDM2", "CollecTRI", stim = TRUE),
    .op_row("P04637", "Q00987", "TP53", "MDM2", paste0("R", 1:12)))
  testthat::local_mocked_bindings(.idb_http = function(...) rows)
  df <- interactors_omnipath("TP53", 9606L, datasets = c("omnipath", "collectri"))
  expect_equal(nrow(df), 1L)
  expect_equal(df$score, 13)                                                         # unique resources over both records
  expect_equal(df$sign, "activation")
  expect_match(df$evidence, "CollecTRI"); expect_match(df$evidence, "R1")

  # a complex record next to the direct pair, and opposite signs: resources are counted once, signs become "both"
  rows <- list(
    .op_row("COMPLEX:P04637_Q00987", "P04637", "TP53_MDM2", "TP53", "R1", inhib = TRUE),
    .op_row("Q00987", "P04637", "MDM2", "TP53", paste0("R", 1:10), stim = TRUE),
    .op_row("P00001", "P04637", "AAA", "TP53", c("X", "Y", "Z")))
  testthat::local_mocked_bindings(.idb_http = function(...) rows)
  df <- interactors_omnipath("TP53", 9606L)
  m <- df[df$partner == "MDM2", ]
  expect_equal(nrow(m), 1L); expect_equal(m$score, 10); expect_equal(m$sign, "both"); expect_equal(m$direction, "upstream")
  lim <- interactors_omnipath("TP53", 9606L, limit = 1)
  expect_equal(unique(lim$partner), "MDM2")                                          # 10 resources beat AAA's 3
  expect_equal(df$partner, c("MDM2", "AAA"))
})

test_that("OmniPath: the partner-limit note says how to get more, or that 2,000 is the maximum", {
  rows <- lapply(1:2001, function(i) .op_row("P04637", sprintf("X%05d", i), "TP53", sprintf("G%04d", i), "R1"))
  testthat::local_mocked_bindings(.idb_http = function(...) rows)
  lim <- interactors_omnipath("TP53", 9606L, limit = 2000)
  expect_length(unique(lim$partner), 2000L)
  expect_match(attr(lim, "note"), "OmniPath listed 2,001 partners, and the 2,000 listed by the most resources are kept.", fixed = TRUE)
  expect_match(attr(lim, "note"), "2,000 is the most Flame keeps")
  expect_false(grepl("Raise", attr(lim, "note")))
  small <- interactors_omnipath("TP53", 9606L, limit = 10)
  expect_match(attr(small, "note"), "Raise \"Most partners\" (up to 2,000) to keep more.", fixed = TRUE)
})

test_that("STRING: a seed that fills the 500-partner request before rescoring is reported", {
  rows <- lapply(1:500, function(i) list(preferredName_A = "TP53", preferredName_B = paste0("G", i), score = 0.9,
                                         escore = if (i <= 20) 0.8 else 0.1))
  testthat::local_mocked_bindings(.string_call = function(url, form) { expect_equal(form$limit, 500L); rows })
  df <- interactors_string("TP53", 9606L, score = 0.4, channels = "experiments", limit = 300)
  expect_equal(nrow(df), 20L)
  note <- attr(df, "note")
  expect_match(note, "STRING sends at most 500 partners per gene, ranked by its combined score. TP53 reached that cap", fixed = TRUE)
  expect_match(note, "Raise the confidence cut-off")
  expect_false(grepl("Partners per gene", note))
  # fewer than 500 rows: no cap
  testthat::local_mocked_bindings(.string_call = function(url, form) rows[1:499])
  expect_null(attr(interactors_string("TP53", 9606L, score = 0.4, channels = "experiments", limit = 300), "note"))
})

test_that("STRING: at the 500 maximum the note does not ask to raise the limit", {
  rows <- lapply(1:500, function(i) list(preferredName_A = "TP53", preferredName_B = paste0("G", i), score = 0.9, escore = 0.9))
  testthat::local_mocked_bindings(.string_call = function(url, form) rows)
  note <- attr(interactors_string("TP53", 9606L, score = 0.4, limit = 500), "note")
  expect_match(note, "TP53 reached 500 partners per gene, the most STRING sends")
  expect_false(grepl("Raise", note))
  note <- attr(interactors_string("TP53", 9606L, score = 0.4, channels = "experiments", limit = 500), "note")
  expect_match(note, "TP53 reached that cap")                                         # rescored: one note, not two
  expect_false(grepl("Partners per gene", note))
  note <- attr(interactors_string("TP53", 9606L, score = 0.4, limit = 100), "note")
  expect_match(note, "Raise \"Partners per gene\" (up to 500) to see more.", fixed = TRUE)
})

test_that("STRING: two names of the same protein are reported as merged, not as a seed without partners", {
  partners <- lapply(c("MDM2", "EP300"), function(p) list(preferredName_A = "TP53", preferredName_B = p, score = 0.99, escore = 0.9))
  testthat::local_mocked_bindings(.string_call = function(url, form) {
    if (grepl("get_string_ids", url)) {
      expect_equal(form$identifiers, "P04637")
      return(list(list(queryItem = "P04637", preferredName = "TP53")))
    }
    partners
  })
  df <- interactors_string(c("TP53", "P04637"), 9606L)
  expect_equal(unique(df$seed), "TP53")
  expect_equal(attr(df, "merged"), c(P04637 = "TP53"))
  expect_equal(attr(df, "note"), "STRING: P04637 names the same protein as TP53, so its partners are listed under TP53.")
  r <- interactors_fetch("TP53 P04637", "string", 9606L, includeSeeds = TRUE)
  expect_equal(r$seedsFound, list("TP53", "P04637")); expect_equal(r$seedsMissing, list())
  expect_match(r$note, "P04637 names the same protein as TP53", fixed = TRUE)
  genes <- vapply(r$genes, `[[`, "", "gene")
  p <- r$genes[[which(genes == "P04637")]]
  expect_equal(p$note, "seed gene (same protein as TP53)"); expect_equal(p$from, list("STRING"))
  # two typed names, none of them STRING's own: the first holds the rows, the second is merged into it
  testthat::local_mocked_bindings(.string_call = function(url, form) {
    if (grepl("get_string_ids", url)) return(list(list(queryItem = "P04637", preferredName = "TP53"), list(queryItem = "p53", preferredName = "TP53")))
    partners
  })
  df <- interactors_string(c("P04637", "p53"), 9606L)
  expect_equal(unique(df$seed), "P04637"); expect_equal(attr(df, "merged"), c(p53 = "P04637"))
})

test_that("STRING: a seed with no partners is still missing after the name lookup", {
  partners <- list(list(preferredName_A = "TP53", preferredName_B = "MDM2", score = 0.99, escore = 0.9))
  testthat::local_mocked_bindings(.string_call = function(url, form) if (grepl("get_string_ids", url)) list() else partners)
  r <- interactors_fetch("TP53 NOTAGENE", "string", 9606L)
  expect_equal(r$seedsMissing, list("NOTAGENE"))
  expect_null(r$note)
})

test_that("IntAct: MIQL terms are always valid, whatever the seeds", {
  expect_equal(intact_miql(c("TP53", "-", "MDM2"), 9606L), "identifier:(TP53 OR MDM2) AND taxidA:9606 AND taxidB:9606")
  expect_equal(intact_miql(c("and", "NOT", "Or", "to"), 9606L),
               "identifier:(\"and\" OR \"NOT\" OR \"Or\" OR \"to\") AND taxidA:9606 AND taxidB:9606")
  expect_equal(intact_miql(c("TP53", "ab\\", "a\"b\\c", "-abc", "+x", "a*b"), 9606L),
               "identifier:(TP53 OR ab OR abc OR \"-abc\" OR \"+x\" OR \"a*b\") AND taxidA:9606 AND taxidB:9606")
  expect_null(intact_miql(c("-", "\"\"", "\\", "+"), 9606L))
  called <- FALSE
  testthat::local_mocked_bindings(.idb_http = function(...) { called <<- TRUE; "" })
  expect_equal(nrow(interactors_intact(c("-", "+"), 9606L)), 0L)
  expect_false(called)
})
