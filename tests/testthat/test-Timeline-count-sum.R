# Count/Sum reductions, as in gsm.core::Input_Rate(). strNumeratorCol and
# strDenominatorCol name the value column summed when the method is "Sum".

# S1 has two adverse events on the same day (2022-01-05): one row per event
# under Count must equal one (subject, count = 2, date) row under Sum.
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

collapse_events <- function(events) {
  events %>%
    dplyr::group_by(.data$SubjectID, .data$EventDate) %>%
    dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
    as.data.frame()
}


test_that("Sum over collapsed event counts equals Count over event rows", {
  count_output <- Timeline(
    dfSubjects = make_subjects(),
    dfNumerator = make_events(),
    dfDenominator = make_visits(),
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strNumeratorMethod = "Count"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  sum_output <- Timeline(
    dfSubjects = make_subjects(),
    dfNumerator = collapse_events(make_events()),
    dfDenominator = make_visits(),
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorCol = "count",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strNumeratorMethod = "Sum"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  expect_identical(sum_output, count_output)

  # Site A, Jan: S1 has 2 events by its Jan visit, S2 has 1 -> 3; 2 visits.
  # Site A, Feb: S1 adds its Feb event -> 4; 3 visits.
  # Site B, Jan: S3 has 2 events by its Jan visit -> 2; 1 visit.
  expect_equal(count_output$GroupID, c("A", "A", "B"))
  expect_equal(count_output$Numerator, c(3, 4, 2))
  expect_equal(count_output$Denominator, c(2, 3, 1))
})


test_that("Sum denominator adds the value column", {
  weighted_visits <- make_visits() %>%
    dplyr::mutate(weight = c(2, 3, 5, 7))

  output <- Timeline(
    dfSubjects = make_subjects(),
    dfNumerator = make_events(),
    dfDenominator = weighted_visits,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strDenominatorCol = "weight",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate",
    strDenominatorMethod = "Sum"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  # Site A, Jan: S1 (2) + S2 (5) = 7; Feb: + S1 (3) = 10. Site B, Jan: S3 (7).
  expect_equal(output$Denominator, c(7, 10, 7))
  expect_equal(output$Numerator, c(3, 4, 2))
})


test_that("Sum numerator method errors when the value column is NULL", {
  expect_error(
    Timeline(
      dfSubjects = make_subjects(),
      dfNumerator = collapse_events(make_events()),
      dfDenominator = make_visits(),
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
  expect_error(
    Timeline(
      dfSubjects = make_subjects(),
      dfNumerator = collapse_events(make_events()),
      dfDenominator = make_visits(),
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
  empty_numerator <- data.frame(
    SubjectID = character(0),
    EventDate = as.Date(character(0)),
    stringsAsFactors = FALSE
  )
  visits_zero <- data.frame(
    SubjectID = c("S1", "S2"),
    VisitDate = as.Date(c("2022-01-10", "2022-01-10")),
    weight = c(0, 0),
    stringsAsFactors = FALSE
  )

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
