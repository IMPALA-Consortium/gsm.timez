# Timeline() at a site-month equals gsm.core::Input_Rate() run on the rows
# known by the end of that month, summed by site:
#   - a denominator row counts once its date is on or before the month end;
#   - a numerator row counts once the subject has a visit on or after its date,
#     and that visit is on or before the month end.
# Checked for every site-month on clindata, for the visits and the patients
# denominators.

describe("Timeline() on clindata", {
  skip_if_not_installed("clindata")

  dm <- clindata::rawplus_dm
  ae <- clindata::rawplus_ae
  visits <- clindata::rawplus_visdt %>%
    dplyr::mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))

  timeline_visits <- Timeline(
    dfSubjects = dm,
    dfNumerator = ae,
    dfDenominator = visits,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "visit_dt"
  )
  timeline_patients <- Timeline(
    dfSubjects = dm,
    dfNumerator = ae,
    dfDenominator = dm,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "firstparticipantdate",
    dfVisits = visits,
    strVisitDateCol = "visit_dt"
  )
  actual <- dplyr::bind_rows(
    visits = timeline_visits,
    patients = timeline_patients,
    .id = "denominator"
  )

  it("has one row per calendar month from each site's first to last visit month", {
    expected_axis <- visits %>%
      dplyr::filter(!is.na(visit_dt)) %>%
      dplyr::select(subjid, visit_dt) %>%
      dplyr::inner_join(dplyr::select(dm, subjid, invid), by = "subjid") %>%
      dplyr::group_by(GroupID = invid) %>%
      dplyr::summarise(
        DenominatorMonth = list(seq(
          trunc(min(visit_dt), "months"),
          trunc(max(visit_dt), "months"),
          by = "months"
        )),
        .groups = "drop"
      ) %>%
      tidyr::unnest(DenominatorMonth) %>%
      dplyr::group_by(GroupID) %>%
      dplyr::mutate(NMonth = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::arrange(GroupID, DenominatorMonth)

    for (output in list(timeline_visits, timeline_patients)) {
      actual_axis <- output %>%
        dplyr::select(GroupID, DenominatorMonth, NMonth) %>%
        dplyr::arrange(GroupID, DenominatorMonth)
      expect_equal(actual_axis, expected_axis)
    }
  })

  it("equals Input_Rate on the rows known by each month end, under Interval (C1, C2)", {
    input_rate_by_site <- function(dfNumerator, dfDenominator) {
      gsm.core::Input_Rate(
        dfSubjects = dm,
        dfNumerator = dfNumerator,
        dfDenominator = dfDenominator,
        strGroupCol = "invid",
        strSubjectCol = "subjid"
      ) %>%
        dplyr::group_by(.data$GroupID) %>%
        dplyr::summarise(
          Numerator = sum(.data$Numerator),
          Denominator = sum(.data$Denominator),
          .groups = "drop"
        )
    }

    months <- sort(unique(timeline_visits$DenominatorMonth))
    expected <- purrr::map_dfr(months, function(month) {
      month_end <- seq(month, by = "month", length.out = 2)[2] - 1
      visits_known <- dplyr::filter(visits, .data$visit_dt <= month_end)
      last_visit <- visits_known %>%
        dplyr::group_by(.data$subjid) %>%
        dplyr::summarise(last_visit = max(.data$visit_dt), .groups = "drop")
      ae_known <- ae %>%
        dplyr::inner_join(last_visit, by = "subjid") %>%
        dplyr::filter(.data$aest_dt <= .data$last_visit)
      patients_known <- dplyr::filter(dm, .data$firstparticipantdate <= month_end)

      dplyr::bind_rows(
        visits = input_rate_by_site(ae_known, visits_known),
        patients = input_rate_by_site(ae_known, patients_known),
        .id = "denominator"
      ) %>%
        dplyr::mutate(DenominatorMonth = month)
    })

    compared <- actual %>%
      dplyr::left_join(
        expected,
        by = c("denominator", "GroupID", "DenominatorMonth"),
        suffix = c("", "_expected")
      )

    expect_equal(nrow(compared), 2 * 20080)
    expect_equal(compared$Numerator, compared$Numerator_expected)
    expect_equal(compared$Denominator, compared$Denominator_expected)
  })

  it("keeps the clindata totals: 4577 AEs, 28074 visits, 1301 patients", {
    final <- actual %>%
      dplyr::group_by(.data$denominator, .data$GroupID) %>%
      dplyr::filter(.data$NMonth == max(.data$NMonth)) %>%
      dplyr::group_by(.data$denominator) %>%
      dplyr::summarise(
        Numerator = sum(.data$Numerator),
        Denominator = sum(.data$Denominator),
        .groups = "drop"
      )
    expect_equal(final$Numerator, c(4577, 4577))
    expect_equal(final$Denominator[final$denominator == "patients"], 1301)
    expect_equal(final$Denominator[final$denominator == "visits"], 28074)
  })
})
