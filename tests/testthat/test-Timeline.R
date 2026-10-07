describe("Input checks", {
  subjects <- data.frame(SubjectID = c("S1", "S2", "S3"), SiteID = "A")
  visits <- data.frame(
    SubjectID = c("S1", "S1", "S2"),
    VisitDate = as.Date(c("2022-01-10", "2022-02-10", "2022-01-15"))
  )
  events <- data.frame(
    SubjectID = c("S1", "S2"),
    EventDate = as.Date(c("2022-01-05", "2022-01-12"))
  )
  run <- function(dfSubjects = subjects, dfNumerator = events,
                  dfDenominator = visits, ...) {
    Timeline(
      dfSubjects = dfSubjects,
      dfNumerator = dfNumerator,
      dfDenominator = dfDenominator,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate",
      ...
    )
  }
  as_text <- function(df, col) {
    df[[col]] <- as.character(df[[col]])
    df
  }

  it("errors when a Sum method has no value column", {
    expect_error(run(strNumeratorMethod = "Sum"), "strNumeratorCol must be provided")
    expect_error(run(strDenominatorMethod = "Sum"), "strDenominatorCol must be provided")
  })

  it("errors when the Sum value column is not numeric", {
    expect_error(
      run(strNumeratorMethod = "Sum", strNumeratorCol = "EventDate"),
      "strNumeratorCol must be numeric"
    )
    expect_error(
      run(strDenominatorMethod = "Sum", strDenominatorCol = "VisitDate"),
      "strDenominatorCol must be numeric"
    )
  })

  it("errors when every denominator value is 0", {
    expect_error(
      run(
        dfDenominator = mutate(visits, weight = 0),
        strDenominatorMethod = "Sum",
        strDenominatorCol = "weight"
      ),
      "All denominator values are 0"
    )
  })

  it("errors, naming the input, when a column is missing or a date is not a Date", {
    expect_error(run(dfSubjects = subjects["SubjectID"]), "dfSubjects")
    expect_error(run(dfNumerator = events["EventDate"]), "dfNumerator")
    expect_error(
      run(dfDenominator = visits["VisitDate"], dfVisits = visits, strVisitDateCol = "VisitDate"),
      "dfDenominator"
    )
    expect_error(
      run(dfVisits = visits["VisitDate"], strVisitDateCol = "VisitDate"),
      "dfVisits"
    )
    expect_error(run(dfNumerator = as_text(events, "EventDate")), "dfNumerator")
    expect_error(
      run(dfDenominator = as_text(visits, "VisitDate"), dfVisits = visits, strVisitDateCol = "VisitDate"),
      "dfDenominator"
    )
    expect_error(
      run(dfVisits = as_text(visits, "VisitDate"), strVisitDateCol = "VisitDate"),
      "dfVisits"
    )
    expect_error(run(dfVisits = visits), "strVisitDateCol")
  })

  it("errors on an unknown method value", {
    expect_error(run(strNumeratorMethod = "Mean"), "should be one of")
    expect_error(run(strDenominatorMethod = "Mean"), "should be one of")
    expect_error(run(strKnownAt = "Visit"), "should be one of")
  })

  it("errors when no numerator or denominator subject is in dfSubjects or dfVisits", {
    # S3 is in dfSubjects but has no visit. S9 is in neither.
    s3 <- data.frame(SubjectID = "S3", Date = as.Date("2022-01-05"))
    s9 <- data.frame(SubjectID = "S9", Date = as.Date("2022-01-05"))
    run_numerator <- function(df) {
      run(dfNumerator = rename(df, EventDate = "Date"))
    }
    run_denominator <- function(df) {
      run(
        dfDenominator = rename(df, VisitDate = "Date"),
        dfVisits = visits,
        strVisitDateCol = "VisitDate"
      )
    }

    expect_error(run_numerator(s9), "No `dfNumerator` subject is in `dfSubjects`", fixed = TRUE)
    expect_error(run_numerator(s3), "No `dfNumerator` subject is in `dfVisits`", fixed = TRUE)
    expect_error(run_denominator(s9), "No `dfDenominator` subject is in `dfSubjects`", fixed = TRUE)
    expect_error(run_denominator(s3), "No `dfDenominator` subject is in `dfVisits`", fixed = TRUE)
    # One shared subject is enough.
    expect_no_error(run_numerator(bind_rows(rename(events, Date = "EventDate"), s9)))
  })
})


describe("Months", {
  it("takes the months and each subject's last visit from dfVisits, not dfDenominator", {
    # dfDenominator has one row per patient, all in January. If it set the
    # months, the axis would be January only and every event would be dropped.
    # S1 Apr 01 and S2 Mar 01 fall after that subject's last visit: dropped.
    subjects <- data.frame(SubjectID = c("S1", "S2"), SiteID = "A")
    visits <- data.frame(
      SubjectID = c("S1", "S1", "S1", "S2", "S2"),
      VisitDate = as.Date(c(
        "2022-01-15", "2022-02-15", "2022-03-15", "2022-01-20", "2022-02-20"
      ))
    )
    patients <- data.frame(
      SubjectID = c("S1", "S2"),
      EnrollDate = as.Date(c("2022-01-05", "2022-01-10"))
    )
    events <- data.frame(
      SubjectID = c("S1", "S1", "S2", "S2"),
      EventDate = as.Date(c("2022-02-15", "2022-04-01", "2022-02-20", "2022-03-01"))
    )

    actual <- Timeline(
      dfSubjects = subjects,
      dfNumerator = events,
      dfDenominator = patients,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "EnrollDate",
      dfVisits = visits,
      strVisitDateCol = "VisitDate"
    ) %>%
      arrange(DenominatorMonth)

    expect_equal(
      actual$DenominatorMonth,
      as.Date(c("2022-01-01", "2022-02-01", "2022-03-01"))
    )
    expect_equal(actual$NMonth, 1:3)
    expect_equal(actual$Numerator, c(0, 2, 2))
    expect_equal(actual$Denominator, c(2, 2, 2))
  })

  it("keeps a month with no visit and repeats the previous value", {
    subjects <- data.frame(SubjectID = c(1, 2), SiteID = "A")
    events <- data.frame(SubjectID = 2, EventDate = as.Date("2022-05-01"))
    visits <- data.frame(
      SubjectID = c(1, 1, 2, 2),
      VisitDate = as.Date(c("2022-01-10", "2022-02-10", "2022-05-10", "2022-06-10"))
    )

    actual <- Timeline(
      dfSubjects = subjects,
      dfNumerator = events,
      dfDenominator = visits,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate"
    ) %>%
      arrange(DenominatorMonth) %>%
      as.data.frame()

    expected <- data.frame(
      GroupID = rep("A", 6),
      GroupLevel = rep("SiteID", 6),
      Numerator = c(0L, 0L, 0L, 0L, 1L, 1L),
      Denominator = c(1L, 2L, 2L, 2L, 3L, 4L),
      DenominatorMonth = seq(as.Date("2022-01-01"), by = "month", length.out = 6),
      NMonth = 1:6
    )

    expect_identical(actual, expected)
  })
})


describe('strKnownAt = "Interval"', {
  # Months Feb-May. March has no visit. One row per it(), in both dfNumerator
  # and dfDenominator; values are Feb-May.
  subjects <- data.frame(SubjectID = c("S1", "S2"), SiteID = "A")
  visits <- data.frame(
    SubjectID = c("S1", "S1", "S2", "S2"),
    VisitDate = as.Date(c("2022-02-10", "2022-04-10", "2022-02-20", "2022-05-05"))
  )
  by_month <- function(subject, date) {
    row <- data.frame(SubjectID = subject, Date = as.Date(date))
    Timeline(
      dfSubjects = subjects,
      dfNumerator = row,
      dfDenominator = row,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "Date",
      strDenominatorDateCol = "Date",
      dfVisits = visits,
      strVisitDateCol = "VisitDate"
    ) %>%
      arrange(DenominatorMonth)
  }

  it("counts a row before the subject's first visit month at the first visit", {
    out <- by_month("S1", "2022-01-20")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("counts a row before the first visit, in the same month, at the first visit", {
    out <- by_month("S1", "2022-02-05")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("counts a row on a visit day at that visit", {
    out <- by_month("S1", "2022-02-10")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("moves a row after a visit to the subject's next visit", {
    out <- by_month("S2", "2022-02-25")
    expect_equal(out$Numerator, c(0, 0, 0, 1))
    expect_equal(out$Denominator, c(0, 0, 0, 1))
  })

  it("does not step in a month with no visit", {
    out <- by_month("S1", "2022-03-15")
    expect_equal(out$Numerator, c(0, 0, 1, 1))
    expect_equal(out$Denominator, c(0, 0, 1, 1))
  })

  it("drops a row after the subject's last visit, in the same month", {
    out <- by_month("S1", "2022-04-20")
    expect_equal(out$Numerator, c(0, 0, 0, 0))
    expect_equal(out$Denominator, c(0, 0, 0, 0))
  })

  it("drops a row in a month after the subject's last visit month", {
    out <- by_month("S1", "2022-05-02")
    expect_equal(out$Numerator, c(0, 0, 0, 0))
    expect_equal(out$Denominator, c(0, 0, 0, 0))
  })
})


describe('strKnownAt = "Date"', {
  # Same visits and rows as the Interval section. Months Feb-May; March has
  # no visit. One row per it(), in both frames; values are Feb-May.
  subjects <- data.frame(SubjectID = c("S1", "S2"), SiteID = "A")
  visits <- data.frame(
    SubjectID = c("S1", "S1", "S2", "S2"),
    VisitDate = as.Date(c("2022-02-10", "2022-04-10", "2022-02-20", "2022-05-05"))
  )
  by_month <- function(subject, date) {
    row <- data.frame(SubjectID = subject, Date = as.Date(date))
    Timeline(
      dfSubjects = subjects,
      dfNumerator = row,
      dfDenominator = row,
      strGroupCol = "SiteID",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "Date",
      strDenominatorDateCol = "Date",
      dfVisits = visits,
      strVisitDateCol = "VisitDate",
      strKnownAt = "Date"
    ) %>%
      arrange(DenominatorMonth)
  }

  it("drops a row in a month before the subject's first visit month", {
    out <- by_month("S1", "2022-01-20")
    expect_equal(out$Numerator, c(0, 0, 0, 0))
    expect_equal(out$Denominator, c(0, 0, 0, 0))
  })

  it("counts a row before the first visit, in the same month, in that month", {
    out <- by_month("S1", "2022-02-05")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("counts a row on a visit day in that month", {
    out <- by_month("S1", "2022-02-10")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("counts a row after a visit, in the same month, in that month", {
    out <- by_month("S2", "2022-02-25")
    expect_equal(out$Numerator, c(1, 1, 1, 1))
    expect_equal(out$Denominator, c(1, 1, 1, 1))
  })

  it("moves a row in a month with no visit to the subject's next visit month", {
    out <- by_month("S1", "2022-03-15")
    expect_equal(out$Numerator, c(0, 0, 1, 1))
    expect_equal(out$Denominator, c(0, 0, 1, 1))
  })

  it("counts a row after the subject's last visit, in the same month, in that month", {
    out <- by_month("S1", "2022-04-20")
    expect_equal(out$Numerator, c(0, 0, 1, 1))
    expect_equal(out$Denominator, c(0, 0, 1, 1))
  })

  it("drops a row in a month after the subject's last visit month", {
    out <- by_month("S1", "2022-05-02")
    expect_equal(out$Numerator, c(0, 0, 0, 0))
    expect_equal(out$Denominator, c(0, 0, 0, 0))
  })
})


describe("Count and Sum", {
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

  it("Sum over collapsed event counts equals Count over event rows", {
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

  it("Sum denominator adds the value column", {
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
})


describe("Output", {
  subjects <- data.frame(SubjectID = c(1, 2, 3, 4), SiteID = c("A", "A", "B", "B"))
  visits <- data.frame(
    SubjectID = c(1, 1, 2, 2, 3, 3, 4, 4),
    VisitDate = as.Date(c(
      "2022-01-01", "2022-01-20", "2022-01-01", "2022-02-01",
      "2022-01-01", "2022-01-15", "2022-01-01", "2022-02-01"
    ))
  )
  run <- function(events) {
    Timeline(
      dfSubjects = subjects,
      dfNumerator = events,
      dfDenominator = visits,
      strGroupCol = "SiteID",
      strGroupLevel = "Site",
      strSubjectCol = "SubjectID",
      strNumeratorDateCol = "EventDate",
      strDenominatorDateCol = "VisitDate"
    ) %>%
      arrange(GroupID, DenominatorMonth) %>%
      as.data.frame()
  }

  it("returns one row per site-month with cumulative values and the group label", {
    events <- data.frame(
      SubjectID = c(1, 1, 2, 3, 4, 4, 4),
      EventDate = as.Date(c(
        "2022-01-01", "2022-01-15", "2022-02-01",
        "2022-01-10", "2022-01-05", "2022-01-20", "2022-02-01"
      ))
    )

    expected <- data.frame(
      GroupID = c("A", "A", "B", "B"),
      GroupLevel = rep("Site", 4),
      Numerator = c(2L, 3L, 1L, 4L),
      Denominator = c(3L, 4L, 3L, 4L),
      DenominatorMonth = as.Date(c("2022-01-01", "2022-02-01", "2022-01-01", "2022-02-01")),
      NMonth = c(1L, 2L, 1L, 2L)
    )

    expect_identical(run(events), expected)
  })

  it("gives 0 in every month when dfNumerator has no rows", {
    events <- data.frame(SubjectID = numeric(0), EventDate = as.Date(character(0)))
    expect_equal(run(events)$Numerator, c(0, 0, 0, 0))
  })
})
