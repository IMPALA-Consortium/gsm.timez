test_that("patients denominator matches distinct visited subjects by site", {
  skip_if_not_installed("clindata")

  visits <- clindata::rawplus_visdt %>%
    dplyr::mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))
  dm <- clindata::rawplus_dm %>%
    dplyr::mutate(
      firstparticipantdate = as.Date(firstparticipantdate, "%Y-%m-%d")
    )
  ae <- clindata::rawplus_ae %>%
    dplyr::mutate(aest_dt = as.Date(aest_dt, "%Y-%m-%d"))

  output <- Timeline(
    dfSubjects = dm,
    dfNumerator = ae,
    dfDenominator = dm,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "firstparticipantdate",
    strDenominatorMethod = "Count",
    dfVisits = visits,
    strVisitDateCol = "visit_dt"
  )

  final_cum <- output %>%
    dplyr::group_by(.data$GroupID) %>%
    dplyr::filter(.data$NMonth == max(.data$NMonth)) %>%
    dplyr::ungroup()

  expect_equal(sum(final_cum$Numerator), 4577)
  expect_equal(sum(final_cum$Denominator), 1301)

  expected_by_site <- visits %>%
    dplyr::distinct(.data$invid, .data$subjid) %>%
    dplyr::inner_join(
      dm %>% dplyr::distinct(.data$invid, .data$subjid),
      by = c("invid", "subjid")
    ) %>%
    dplyr::count(.data$invid, name = "Denominator") %>%
    dplyr::transmute(
      GroupID = .data$invid,
      Denominator = .data$Denominator
    ) %>%
    dplyr::arrange(.data$GroupID)

  actual_by_site <- final_cum %>%
    dplyr::select("GroupID", "Denominator") %>%
    dplyr::arrange(.data$GroupID)

  expect_equal(nrow(expected_by_site), 176)
  expect_equal(nrow(actual_by_site), 176)
  expect_equal(actual_by_site, expected_by_site)
})
