# Review 2026-12-03, area "interactors": follow-up checks of the STRING cap note and the merged-seed lookup.

.sv_row <- function(a, b, e) list(preferredName_A = a, preferredName_B = b, score = 0.9, nscore = 0, fscore = 0, pscore = 0,
                                  ascore = 0, escore = e, dscore = 0, tscore = 0)

test_that("STRING cap note counts partners, not the rows two names of one protein bring", {
  rows <- c(lapply(1:300, function(i) .sv_row("TP53", paste0("G", i), 0.8)), lapply(1:300, function(i) .sv_row("TP53", paste0("G", i), 0.8)))
  testthat::local_mocked_bindings(.string_call = function(url, form)
    if (grepl("get_string_ids", url)) list(list(queryItem = "P04637", preferredName = "TP53")) else rows)
  d <- interactors_string(c("TP53", "P04637"), score = 0.4, channels = "experiments", limit = 500)
  expect_equal(nrow(d), 300L)
  expect_false(grepl("reached that cap", attr(d, "note")))
  expect_match(attr(d, "note"), "P04637 names the same protein as TP53", fixed = TRUE)
})

test_that("STRING: a capped seed at a limit below 500 is still told to raise Partners per gene", {
  rows <- lapply(1:500, function(i) .sv_row("TP53", paste0("G", i), 0.8))
  testthat::local_mocked_bindings(.string_call = function(url, form) rows)
  note <- attr(interactors_string("TP53", score = 0.4, channels = "experiments", limit = 300), "note")
  expect_match(note, "reached that cap", fixed = TRUE)
  expect_match(note, "Raise \"Partners per gene\" (up to 500)", fixed = TRUE)
})

test_that("STRING: a failed name lookup for a seed without partners keeps the partners found", {
  testthat::local_mocked_bindings(.string_call = function(url, form)
    if (grepl("get_string_ids", url)) stop("string-db.org is not available right now (HTTP 502).")
    else lapply(1:5, function(i) .sv_row("TP53", paste0("G", i), 0.8)))
  d <- interactors_string(c("TP53", "NOTAGENE"), limit = 50)
  expect_equal(nrow(d), 5L)
  expect_true(all(d$seed == "TP53"))
})
