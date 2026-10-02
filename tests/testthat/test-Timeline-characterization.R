test_that("Timeline preserves the clindata visits golden", {
  visits <- clindata::rawplus_visdt %>%
    mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))

  output <- Timeline(
    dfSubjects = clindata::rawplus_dm,
    dfNumerator = clindata::rawplus_ae,
    dfDenominator = visits,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "visit_dt"
  )

  expect_equal(
    names(output),
    c(
      "GroupID", "GroupLevel", "Numerator", "Denominator",
      "DenominatorMonth", "NMonth"
    )
  )

  last_month_per_site <- output %>%
    group_by(GroupID) %>%
    filter(DenominatorMonth == max(DenominatorMonth)) %>%
    ungroup()

  expect_equal(sum(last_month_per_site$Numerator), 4577)
  expect_equal(sum(last_month_per_site$Denominator), 28074)

  site_timelines <- split(output, output$GroupID)
  for (site_timeline in site_timelines) {
    site_timeline <- arrange(site_timeline, DenominatorMonth)
    site_id <- unique(site_timeline$GroupID)

    expect_equal(
      site_timeline$NMonth,
      seq_len(nrow(site_timeline)),
      info = paste("GroupID", site_id)
    )
    expect_true(
      all(diff(site_timeline$DenominatorMonth) > 0),
      info = paste("GroupID", site_id)
    )
  }
})


test_that("Timeline preserves the deterministic site-month table", {
  dfSubjects <- data.frame(
    SubjectID = c(1, 2, 3, 4),
    SiteID = c("A", "A", "B", "B")
  )
  dfNumerator <- data.frame(
    SubjectID = c(1, 1, 2, 3, 4, 4, 4),
    EventDate = as.Date(c(
      "2022-01-01", "2022-01-15", "2022-02-01",
      "2022-01-10", "2022-01-05", "2022-01-20", "2022-02-01"
    ))
  )
  dfDenominator <- data.frame(
    SubjectID = c(1, 1, 2, 2, 3, 3, 4, 4),
    VisitDate = as.Date(c(
      "2022-01-01", "2022-01-20", "2022-01-01", "2022-02-01",
      "2022-01-01", "2022-01-15", "2022-01-01", "2022-02-01"
    ))
  )

  actual <- Timeline(
    dfSubjects = dfSubjects,
    dfNumerator = dfNumerator,
    dfDenominator = dfDenominator,
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "VisitDate"
  ) %>%
    arrange(GroupID, DenominatorMonth) %>%
    as.data.frame()

  expected <- data.frame(
    GroupID = c("A", "A", "B", "B"),
    GroupLevel = rep("SiteID", 4),
    Numerator = c(2L, 3L, 1L, 4L),
    Denominator = c(3L, 4L, 3L, 4L),
    DenominatorMonth = as.Date(c(
      "2022-01-01", "2022-02-01", "2022-01-01", "2022-02-01"
    )),
    NMonth = c(1L, 2L, 1L, 2L)
  )

  expect_identical(actual, expected)
})


test_that("Timeline keeps site months with no active subject", {
  dfSubjects <- data.frame(SubjectID = c(1, 2), SiteID = "A")
  dfNumerator <- data.frame(
    SubjectID = 2,
    EventDate = as.Date("2022-05-01")
  )
  dfDenominator <- data.frame(
    SubjectID = c(1, 1, 2, 2),
    VisitDate = as.Date(c(
      "2022-01-10", "2022-02-10", "2022-05-10", "2022-06-10"
    ))
  )

  actual <- Timeline(
    dfSubjects = dfSubjects,
    dfNumerator = dfNumerator,
    dfDenominator = dfDenominator,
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
