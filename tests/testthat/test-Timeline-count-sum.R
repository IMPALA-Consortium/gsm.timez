# RED tests for ticket 02-count-sum-methods.
#
# These pin the NEW Count/Sum reduction vocabulary on Timeline():
#   - strNumeratorMethod / strDenominatorMethod = c("Count", "Sum")  (match.arg)
#   - REPOSSESSED strNumeratorCol / strDenominatorCol = the VALUE column
#     summed when method == "Sum"; subject id comes solely from strSubjectCol.
#
# They are authored to FAIL against the current tree (Sum mode does not exist,
# so the new args are "unused argument" errors) and to PASS once the implement
# phase mirrors the gsm.core::Input_Rate reduction + guards. They deliberately
# do NOT touch the golden lock in test-Timeline-characterization.R.

# A shared, hand-verifiable per-event fixture. S1 has two adverse events on the
# SAME day (2022-01-05); that multiplicity is exactly the Q7 ambiguity: one row
# per event under Count must equal a single (subject, count = 2, date) row
# summed under Sum.
make_events <- function() {
  data.frame(
    SubjectID = c("S1", "S1", "S1", "S2", "S3", "S3"),
    EventDate = as.Date(c(
      "2022-01-05", "2022-01-05", "2022-02-10",
      "2022-01-20", "2022-01-15", "2022-01-16"
    )),
    stringsAsFactors = FALSE
  )
}

make_subjects <- function() {
  data.frame(
    SubjectID = c("S1", "S2", "S3"),
    SiteID = c("A", "A", "B"),
    stringsAsFactors = FALSE
  )
}

make_visits <- function() {
  data.frame(
    SubjectID = c("S1", "S1", "S2", "S3"),
    VisitDate = as.Date(c(
      "2022-01-10", "2022-02-15", "2022-01-25", "2022-01-20"
    )),
    stringsAsFactors = FALSE
  )
}

# Collapse the per-event rows to one row per (subject, date) carrying the event
# count. This is the "already-aggregated" shape that Sum mode must reduce back
# to the same totals as Count over the raw events.
collapse_events <- function(events) {
  events %>%
    dplyr::group_by(.data$SubjectID, .data$EventDate) %>%
    dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
    as.data.frame()
}


test_that("Q7: Sum over collapsed (subject,count,date) == Count over per-event rows (byte-identical)", {
  subjects <- make_subjects()
  visits <- make_visits()
  events <- make_events()
  collapsed <- collapse_events(events)

  count_output <- Timeline(
    dfSubjects = subjects,
    dfNumerator = events,
    dfDenominator = visits,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strNumeratorMethod = "Count"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  sum_output <- Timeline(
    dfSubjects = subjects,
    dfNumerator = collapsed,
    dfDenominator = visits,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorCol = "count",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strNumeratorMethod = "Sum"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  # The core ticket-02 acceptance: the two reductions produce an identical
  # output tibble (same columns, same values, same types).
  expect_identical(sum_output, count_output)
})


test_that("Sum numerator reproduces the known per-event Count totals", {
  # Independent, hand-verifiable expectation (not recomputed from the SUT):
  #   Site A, Jan: S1 has 2 events by its Jan visit + S2 has 1 event by its Jan
  #                visit -> cumulative Numerator 3; Denominator = 2 visits.
  #   Site A, Feb: S1 adds its Feb event (3) + S2 stays at 1 -> 4; Denom 3.
  #   Site B, Jan: S3 has 2 events by its Jan visit -> 2; Denom 1.
  subjects <- make_subjects()
  visits <- make_visits()
  collapsed <- collapse_events(make_events())

  sum_output <- Timeline(
    dfSubjects = subjects,
    dfNumerator = collapsed,
    dfDenominator = visits,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorCol = "count",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strNumeratorMethod = "Sum"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  expect_equal(sum_output$GroupID, c("A", "A", "B"))
  expect_equal(sum_output$Numerator, c(3, 4, 2))
  expect_equal(sum_output$Denominator, c(2, 3, 1))
})


test_that("Sum numerator method errors when the value column is NULL", {
  subjects <- make_subjects()
  visits <- make_visits()
  collapsed <- collapse_events(make_events())

  # Sum requested but no value column supplied -> guard must name the missing
  # column. Today this is an "unused argument (strNumeratorMethod)" error, which
  # does NOT mention strNumeratorCol, so this assertion is RED for the right
  # reason (the guard does not exist yet).
  expect_error(
    Timeline(
      dfSubjects = subjects,
      dfNumerator = collapsed,
      dfDenominator = visits,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorCol = NULL,
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate",
      strNumeratorMethod = "Sum"
    ),
    regexp = "strNumeratorCol"
  )
})


test_that("Sum numerator method errors when the value column is non-numeric", {
  subjects <- make_subjects()
  visits <- make_visits()
  collapsed <- collapse_events(make_events())

  # Value column supplied but non-numeric (a Date column) -> guard must reject
  # it as non-numeric. Today's "unused argument" error contains no "numeric"
  # token, so this is RED for the right reason.
  expect_error(
    Timeline(
      dfSubjects = subjects,
      dfNumerator = collapsed,
      dfDenominator = visits,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorCol = "EventDate",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate",
      strNumeratorMethod = "Sum"
    ),
    regexp = "numeric"
  )
})


test_that("Sum denominator method errors on an all-zero denominator", {
  subjects <- data.frame(
    SubjectID = c("S1", "S2"),
    SiteID = c("A", "A"),
    stringsAsFactors = FALSE
  )
  # No numerator events -> isolate the denominator guard.
  empty_numerator <- data.frame(
    SubjectID = character(0),
    EventDate = as.Date(character(0)),
    stringsAsFactors = FALSE
  )
  # A numeric denominator value column that is entirely zero.
  visits_zero <- data.frame(
    SubjectID = c("S1", "S2"),
    VisitDate = as.Date(c("2022-01-10", "2022-01-10")),
    weight = c(0, 0),
    stringsAsFactors = FALSE
  )

  # Summing an all-zero value column yields a zero denominator for every
  # subject; the guard must refuse it. Today's "unused argument
  # (strDenominatorMethod)" error carries no "0", so this is RED for the right
  # reason.
  expect_error(
    Timeline(
      dfSubjects = subjects,
      dfNumerator = empty_numerator,
      dfDenominator = visits_zero,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strDenominatorCol = "weight",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate",
      strDenominatorMethod = "Sum"
    ),
    regexp = "[Dd]enominator.*0"
  )
})
