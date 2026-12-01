test_that("TCGA patient matching keeps one tumour column per patient, never normals (H10)", {
  pts <- sprintf("TCGA-AA-%04d", 1:20)
  ms <- c(paste0(pts, "-01A"), paste0(pts[1:5], "-11A"), paste0(pts[6], "-01B"), paste0(pts[7], "-20A"))
  i <- .match_samples(ms, pts)
  expect_equal(i[1:20], 1:20)                                  # every primary tumour matched to its patient
  expect_true(all(is.na(i[21:27])))                            # normals, the second aliquot, the control: unmatched
  expect_false(any(duplicated(i[!is.na(i)])))
  # -01A is kept over -01B and over a recurrence (-02A), whatever the column order
  ms2 <- c("TCGA-AA-0001-02A", "TCGA-AA-0001-01B", "TCGA-AA-0001-01A", "TCGA-AA-0001-11A", "TCGA-AA-0002-01A")
  expect_equal(.match_samples(ms2, pts), c(NA, NA, 1L, NA, 2L))
  # exact sample-level matches are unchanged
  expect_equal(.match_samples(c("S1", "S2"), c("S2", "S1")), c(2L, 1L))
})

test_that("normal columns do not enter the survival models or double-count events (H10)", {
  set.seed(3); pts <- sprintf("TCGA-AA-%04d", 1:30)
  ms <- c(paste0(pts, "-01A"), paste0(pts[1:8], "-11A"))
  m <- matrix(rnorm(3 * length(ms)), 3, dimnames = list(c("G1", "G2", "G3"), ms))
  clin <- list(samples = pts, time = round(runif(30, 1, 100)), event = rep(c(1L, 0L), 15), strata = NULL,
               table = data.frame(id = pts, stage = rep(c("I", "II"), 15)), columns = list("time", "status"),
               timeColumn = "time", eventColumn = "status", strataColumn = NULL)
  r <- expression_survival(list(matrix = m), clin)
  expect_equal(c(r$samples, r$events, r$unmatched), c(30, 15, 8))
  k <- survival_km(list(matrix = m), clin, gene = "G1")
  expect_equal(c(k$samples, k$events), c(30, 15))
})

test_that("event columns coded 2/1 (survival::Surv: 2 = event, 1 = censored) are read correctly (H13)", {
  expect_equal(survival_event(c("1", "2", "2", NA, "")), c(0L, 1L, 1L, NA, NA))
  expect_equal(survival_event(c(1, 2, 1)), c(0L, 1L, 0L))
  expect_equal(survival_event(c("1", "1", "0")), c(1L, 1L, 0L))  # 0/1 coding unchanged
  expect_equal(survival_event(c("1", "1")), c(1L, 1L))            # all events, no 2: still 0/1
  clin <- parse_survival_table("id\ttime\tstatus\nX1\t3\t1\nX2\t5\t2\nX3\t7\t2\n", "c.tsv")
  expect_equal(clin$event, c(0L, 1L, 1L))
})

test_that("unreadable event values stop with the values listed instead of being dropped (H13)", {
  expect_error(parse_survival_table("id\ttime\tstatus\nX1\t3\t0\nX2\t5\t1\nX3\t7\t2\n", "c.tsv"), "cannot read: 2")
  expect_error(parse_survival_table("id\ttime\tstatus\nX1\t3\tdead\nX2\t5\tStage II\n", "c.tsv"), "Stage II")
  # missing-value markers are still just left out
  clin <- parse_survival_table("id\ttime\tstatus\nX1\t3\tdead\nX2\t5\t[Not Available]\nX3\t7\tNA\nX4\t9\t\n", "c.tsv")
  expect_equal(clin$event, c(1L, NA, NA, NA))
  # spreadsheet and clinical markers such as #N/A too
  clin <- parse_survival_table("id,time,status\nA,1,Dead\nB,2,Alive\nC,3,#N/A\nD,4,#NA\nE,5,Missing\nF,6,Not known\n", "c.csv")
  expect_equal(clin$event, c(1L, 0L, NA, NA, NA, NA))
})
