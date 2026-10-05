# dfVisits is the exposure clock: it sets each site's month axis and each
# subject's observation window. dfDenominator only supplies the reported
# denominator, reduced onto that axis.
#
# Site A, subjects S1 and S2.
#   dfVisits:      S1 Jan 15, Feb 15, Mar 15; S2 Jan 20, Feb 20
#                  -> axis Jan, Feb, Mar; windows end S1 Mar 15, S2 Feb 20
#   dfDenominator: one row per subject (patients), S1 Jan 05, S2 Jan 10
#   dfNumerator:   S1 Feb 15 (kept), S1 Apr 01 (after S1's last visit),
#                  S2 Feb 20 (kept), S2 Mar 01 (after S2's last visit)
#
# If dfDenominator drove the clock, the axis would be Jan only and every event
# would fall after the last "visit" (Numerator 0). If dfVisits drove the
# magnitude, the final Denominator would be 5 visits, not 2 patients.

make_dc_subjects <- function() {
  data.frame(
    SubjectID = c("S1", "S2"),
    SiteID = c("A", "A"),
    stringsAsFactors = FALSE
  )
}

make_dc_visits <- function() {
  data.frame(
    SubjectID = c("S1", "S1", "S1", "S2", "S2"),
    VisitDate = as.Date(c(
      "2022-01-15", "2022-02-15", "2022-03-15",
      "2022-01-20", "2022-02-20"
    )),
    stringsAsFactors = FALSE
  )
}

make_dc_numerator <- function() {
  data.frame(
    SubjectID = c("S1", "S1", "S2", "S2"),
    EventDate = as.Date(c(
      "2022-02-15", "2022-04-01", "2022-02-20", "2022-03-01"
    )),
    stringsAsFactors = FALSE
  )
}

run_dc_timeline <- function(dfDenominator) {
  Timeline(
    dfSubjects = make_dc_subjects(),
    dfNumerator = make_dc_numerator(),
    dfDenominator = dfDenominator,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "EnrollDate",
    dfVisits = make_dc_visits(),
    strVisitDateCol = "VisitDate"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)
}


test_that("dfVisits drives the axis and the clip; dfDenominator the magnitude", {
  patients <- data.frame(
    SubjectID = c("S1", "S2"),
    EnrollDate = as.Date(c("2022-01-05", "2022-01-10")),
    stringsAsFactors = FALSE
  )

  actual <- run_dc_timeline(patients)

  expect_equal(
    actual$DenominatorMonth,
    as.Date(c("2022-01-01", "2022-02-01", "2022-03-01"))
  )
  expect_equal(actual$NMonth, 1:3)
  expect_equal(actual$Numerator, c(0, 2, 2))
  expect_equal(actual$Denominator, c(2, 2, 2))
})


test_that("denominator rows outside the site axis are clamped or dropped", {
  # S1 is dated before the site's first visit month (Jan) -> counts at month 1.
  # S2 is dated after the site's last visit month (Mar) -> not counted.
  patients <- data.frame(
    SubjectID = c("S1", "S2"),
    EnrollDate = as.Date(c("2021-11-20", "2022-05-01")),
    stringsAsFactors = FALSE
  )

  actual <- run_dc_timeline(patients)

  expect_equal(actual$NMonth, 1:3)
  expect_equal(actual$Denominator, c(1, 1, 1))
})
