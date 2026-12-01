# Low review items L47, L49 and L53 (R/core-survival.R).

test_that("L47: KM median follows survfit where the curve sits at exactly 0.5", {
  expect_equal(km_fit(1:4, rep(1, 4))$median, 2.5)                    # survfit: 2.5 (S = 0.5 from t = 2 to 3)
  expect_equal(km_fit(1:6, c(1, 1, 1, 0, 1, 1))$median, 4)            # survfit: 4 (S = 0.5 from t = 3 to 5)
  expect_equal(km_fit(1:4, c(1, 1, 0, 0))$median, 2)                  # flat at 0.5 to the end: survfit gives 2
  expect_true(is.na(km_fit(1:4, c(1, 0, 0, 0))$median))               # never reaches 0.5
  skip_if_not_installed("survival")
  ref <- function(t, e) unname(summary(survival::survfit(survival::Surv(t, e) ~ 1))$table["median"])
  set.seed(47)
  for (k in 1:400) {
    n <- sample(2:12, 1); t <- sample(1:8, n, replace = TRUE); e <- rbinom(n, 1, 0.7)
    expect_equal(km_fit(t, e)$median, ref(t, e), info = paste(t, e, collapse = " "))
  }
})

test_that("L49: a 'censor' column is not guessed as the event column", {
  tab <- "ID\ttime_months\tcensored\nP1\t10\t1\nP2\t20\t0\nP3\t30\t1"
  expect_true(is.na(survival_table_columns(tab)$eventColumn))
  expect_error(parse_survival_table(tab), "Choose the column that says whether the event happened")
  # The user can still choose it, and status columns are still guessed.
  expect_equal(parse_survival_table(tab, eventColumn = "censored")$event, c(1L, 0L, 1L))
  tab2 <- "ID\ttime_months\tvital_status\tcensored\nP1\t10\tdead\t0\nP2\t20\talive\t1\nP3\t30\tdead\t0"
  expect_equal(survival_table_columns(tab2)$eventColumn, "vital_status")
  expect_equal(parse_survival_table(tab2)$event, c(1L, 0L, 1L))
})

test_that("L53: median follow-up is the reverse Kaplan-Meier median", {
  set.seed(53); n <- 40
  ss <- sprintf("S%02d", 1:n)
  time <- c(round(runif(20, 1, 15)), round(runif(20, 40, 90)))      # early deaths, long-followed survivors
  event <- rep(c(1L, 0L), each = 20); event[c(3, 25)] <- c(0L, 1L)
  m <- matrix(rnorm(3 * n), 3, dimnames = list(c("G1", "G2", "G3"), ss))
  clin <- list(samples = ss, time = time, event = event, strata = NULL, table = data.frame(id = ss),
               columns = list("time", "status"), timeColumn = "time", eventColumn = "status", strataColumn = NULL)
  r <- expression_survival(list(matrix = m), clin)
  # Independent reference: survfit on the censoring indicator.
  skip_if_not_installed("survival")
  rev <- unname(summary(survival::survfit(survival::Surv(time, 1 - event) ~ 1))$table["median"])
  expect_equal(r$medianTime, rev)
  expect_gt(r$medianTime, stats::median(time))                          # the old figure understated follow-up
})
