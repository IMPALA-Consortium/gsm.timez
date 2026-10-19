# Timeline() at a site-month equals gsm.core::Input_Rate() run on the rows
# known by the end of that month, summed by site. With V = the subject's visits
# on or before the month end, a numerator or denominator row is known:
#   - strKnownAt = "Interval": when its date is on or before the last date in V;
#   - strKnownAt = "Date": when its month is from the subject's first visit
#     month to the month of the last date in V.
# Checked for every site-month on clindata: C1 (AEs / visits) and C2 (AEs /
# patients) under "Interval"; C3 (dropouts / patients) and C4 (grade 3-4 labs /
# graded labs) under "Date" and under "Interval" (C3_Interval, C4_Interval).

describe("Timeline() on clindata", {
  skip_if_not_installed("clindata")

  dm <- clindata::rawplus_dm
  ae <- clindata::rawplus_ae
  visits <- clindata::rawplus_visdt %>%
    dplyr::mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))
  dropouts <- clindata::rawplus_studcomp %>%
    dplyr::filter(.data$compyn == "N") %>%
    dplyr::mutate(comp_dt = as.Date(substr(.data$mincreated_dts, 1, 10)))
  labs <- clindata::rawplus_lb %>%
    dplyr::filter(.data$toxgrg_nsv %in% c("0", "1", "2", "3", "4")) %>%
    dplyr::select("subjid", "lb_dt", "toxgrg_nsv")
  labs_grade_3_4 <- dplyr::filter(labs, .data$toxgrg_nsv %in% c("3", "4"))
  # One row per subject and lab date, with the number of graded samples:
  # Sum over these counts equals Count over the 571,170 sample rows.
  lab_counts <- labs %>%
    dplyr::count(.data$subjid, .data$lb_dt, name = "samples")

  timeline <- function(dfNumerator, dfDenominator, strNumeratorDateCol,
                       strDenominatorDateCol, ...) {
    Timeline(
      dfSubjects = dm,
      dfNumerator = dfNumerator,
      dfDenominator = dfDenominator,
      strGroupCol = "invid",
      strSubjectCol = "subjid",
      strNumeratorDateCol = strNumeratorDateCol,
      strDenominatorDateCol = strDenominatorDateCol,
      ...
    )
  }
  actual <- dplyr::bind_rows(
    C1 = timeline(ae, visits, "aest_dt", "visit_dt"),
    C2 = timeline(
      ae, dm, "aest_dt", "firstparticipantdate",
      dfVisits = visits, strVisitDateCol = "visit_dt"
    ),
    C3 = timeline(
      dropouts, dm, "comp_dt", "firstparticipantdate",
      dfVisits = visits, strVisitDateCol = "visit_dt", strKnownAt = "Date"
    ),
    C4 = timeline(
      labs_grade_3_4, labs, "lb_dt", "lb_dt",
      dfVisits = visits, strVisitDateCol = "visit_dt", strKnownAt = "Date"
    ),
    C3_Interval = timeline(
      dropouts, dm, "comp_dt", "firstparticipantdate",
      dfVisits = visits, strVisitDateCol = "visit_dt"
    ),
    C4_Interval = timeline(
      labs_grade_3_4, labs, "lb_dt", "lb_dt",
      dfVisits = visits, strVisitDateCol = "visit_dt"
    ),
    .id = "combo"
  )

  # Every month on the clindata axis, and each subject's first and last visit
  # on or before its month end. Made once for all Input_Rate comparisons.
  months <- sort(unique(actual$Month))
  windows <- purrr::map(months, function(month) {
    month_end <- seq(month, by = "month", length.out = 2)[2] - 1
    visits %>%
      dplyr::filter(.data$visit_dt <= month_end) %>%
      dplyr::group_by(.data$subjid) %>%
      dplyr::summarise(
        first_visit = min(.data$visit_dt),
        last_visit = max(.data$visit_dt),
        .groups = "drop"
      )
  })

  # Input_Rate() on the rows known at each month end, for every month on the
  # clindata axis. combos: name = list(num, num_date, den, den_date, den_col);
  # den_col names a count column summed with "Sum" (NULL: one per row).
  expected_by_month <- function(combos, strKnownAt) {
    month_key <- function(x) as.integer(format(x, "%Y%m"))
    known_at <- function(df, strDateCol, window) {
      df <- dplyr::inner_join(df, window, by = "subjid")
      if (strKnownAt == "Interval") {
        dplyr::filter(df, .data[[strDateCol]] <= .data$last_visit)
      } else {
        dplyr::filter(
          df,
          month_key(.data[[strDateCol]]) >= month_key(.data$first_visit),
          month_key(.data[[strDateCol]]) <= month_key(.data$last_visit)
        )
      }
    }
    input_rate_by_site <- function(dfNumerator, dfDenominator, den_col) {
      gsm.core::Input_Rate(
        dfSubjects = dm,
        dfNumerator = dfNumerator,
        dfDenominator = dfDenominator,
        strGroupCol = "invid",
        strSubjectCol = "subjid",
        strDenominatorMethod = if (is.null(den_col)) "Count" else "Sum",
        strDenominatorCol = den_col
      ) %>%
        dplyr::group_by(.data$GroupID) %>%
        dplyr::summarise(
          Numerator = sum(.data$Numerator),
          Denominator = sum(.data$Denominator),
          .groups = "drop"
        )
    }

    purrr::map2_dfr(months, windows, function(month, window) {
      purrr::map_dfr(combos, function(combo) {
        input_rate_by_site(
          known_at(combo$num, combo$num_date, window),
          known_at(combo$den, combo$den_date, window),
          combo$den_col
        )
      }, .id = "combo") %>%
        dplyr::mutate(Month = month)
    })
  }

  compare <- function(expected) {
    actual %>%
      dplyr::filter(.data$combo %in% unique(expected$combo)) %>%
      dplyr::left_join(
        expected,
        by = c("combo", "GroupID", "Month"),
        suffix = c("", "_expected")
      )
  }

  it("has one row per calendar month from each site's first to last visit month", {
    expected_axis <- visits %>%
      dplyr::filter(!is.na(visit_dt)) %>%
      dplyr::select(subjid, visit_dt) %>%
      dplyr::inner_join(dplyr::select(dm, subjid, invid), by = "subjid") %>%
      dplyr::group_by(GroupID = invid) %>%
      dplyr::summarise(
        Month = list(seq(
          trunc(min(visit_dt), "months"),
          trunc(max(visit_dt), "months"),
          by = "months"
        )),
        .groups = "drop"
      ) %>%
      tidyr::unnest(Month) %>%
      dplyr::group_by(GroupID) %>%
      dplyr::mutate(NMonth = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::arrange(GroupID, Month)

    for (output in split(actual, actual$combo)) {
      actual_axis <- output %>%
        dplyr::select(GroupID, Month, NMonth) %>%
        dplyr::arrange(GroupID, Month)
      expect_equal(actual_axis, expected_axis)
    }
  })

  it("equals Input_Rate on the rows known by each month end, under Interval (C1, C2)", {
    compared <- compare(expected_by_month(
      list(
        C1 = list(num = ae, num_date = "aest_dt", den = visits, den_date = "visit_dt"),
        C2 = list(num = ae, num_date = "aest_dt", den = dm, den_date = "firstparticipantdate")
      ),
      strKnownAt = "Interval"
    ))

    expect_equal(nrow(compared), 2 * 20080)
    expect_equal(compared$Numerator, compared$Numerator_expected)
    expect_equal(compared$Denominator, compared$Denominator_expected)
  })

  it("equals Input_Rate on the rows known by each month end, under Date (C3, C4)", {
    compared <- compare(expected_by_month(
      list(
        C3 = list(num = dropouts, num_date = "comp_dt", den = dm, den_date = "firstparticipantdate"),
        C4 = list(
          num = labs_grade_3_4, num_date = "lb_dt",
          den = lab_counts, den_date = "lb_dt", den_col = "samples"
        )
      ),
      strKnownAt = "Date"
    ))

    expect_equal(nrow(compared), 2 * 20080)
    expect_equal(compared$Numerator, compared$Numerator_expected)
    expect_equal(compared$Denominator, compared$Denominator_expected)
  })

  it("equals Input_Rate on the rows known by each month end, under Interval (C3_Interval, C4_Interval)", {
    # Unlike in C1, C2 (every visit or patient row falls on a visit day), here
    # graded-lab denominator rows move to a later visit or are dropped.
    compared <- compare(expected_by_month(
      list(
        C3_Interval = list(num = dropouts, num_date = "comp_dt", den = dm, den_date = "firstparticipantdate"),
        C4_Interval = list(
          num = labs_grade_3_4, num_date = "lb_dt",
          den = lab_counts, den_date = "lb_dt", den_col = "samples"
        )
      ),
      strKnownAt = "Interval"
    ))

    expect_equal(nrow(compared), 2 * 20080)
    expect_equal(compared$Numerator, compared$Numerator_expected)
    expect_equal(compared$Denominator, compared$Denominator_expected)
  })

  it("keeps the clindata totals: 4577 AEs, 28074 visits, 1301 patients", {
    final <- actual %>%
      dplyr::filter(.data$combo %in% c("C1", "C2")) %>%
      dplyr::group_by(.data$combo, .data$GroupID) %>%
      dplyr::filter(.data$NMonth == max(.data$NMonth)) %>%
      dplyr::group_by(.data$combo) %>%
      dplyr::summarise(
        Numerator = sum(.data$Numerator),
        Denominator = sum(.data$Denominator),
        .groups = "drop"
      )
    expect_equal(final$Numerator, c(4577, 4577))
    expect_equal(final$Denominator[final$combo == "C2"], 1301)
    expect_equal(final$Denominator[final$combo == "C1"], 28074)
  })
})
