# RED tests for ticket 03-decouple-exposure-clock.
#
# These pin the DECOUPLING of the entangled `dfDenominator` into:
#   (a) an EXPOSURE CLOCK  -- the per-site nominal-month axis (job 1) and each
#       subject's observation window / numerator clip (job 2) -- built from a
#       NEW `dfVisits` frame; and
#   (b) a REPORTED DENOMINATOR -- a separately-reduced `dfDenominator` frame
#       (Count/Sum from ticket 02) cumulated along the dfVisits nominal axis.
#
# Two NEW args are appended AFTER the existing 12 (10 original + the ticket-02
# strNumeratorMethod / strDenominatorMethod), in this order:
#     dfVisits = NULL, strVisitDateCol = NULL
# NULL defaults => dfVisits <- dfDenominator, strVisitDateCol <- strDenominatorDateCol,
# i.e. omitting both == today's behaviour.
#
# They are authored to FAIL against the current tree: the new args do not exist
# yet, so every call below raises an "unused argument (dfVisits ...)" error
# (RED for the right reason -- the behaviour is genuinely absent, not a typo).
# They must go GREEN once the implement phase adds the decoupled clock. They do
# NOT touch the ticket-01 golden lock (test-Timeline-characterization.R) or the
# ticket-02 tests (test-Timeline-count-sum.R).


# ---------------------------------------------------------------------------
# Acceptance #2 -- explicit == omit, on the real clindata visits path.
#
# Passing dfVisits = dfDenominator and strVisitDateCol = strDenominatorDateCol
# explicitly must reproduce, byte-for-byte, the output of omitting both. This
# is the compatibility half of the contract (the golden 4577/28074/176-site
# lock lives in test-Timeline-characterization.R and is NOT duplicated here).
#
# NOTE: acceptance #2 alone canNOT prove decoupling -- here dfVisits and
# dfDenominator are the SAME frame, so a no-op that ignores dfVisits would also
# pass. Acceptance #3 (below) is the test that distinguishes a real decouple
# from a no-op.
# ---------------------------------------------------------------------------
test_that("explicit dfVisits = dfDenominator is identical to omitting both (clindata)", {
  skip_if_not_installed("clindata")

  visits <- clindata::rawplus_visdt %>%
    dplyr::mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))

  omitted <- Timeline(
    dfSubjects = clindata::rawplus_dm,
    dfNumerator = clindata::rawplus_ae,
    dfDenominator = visits,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "visit_dt"
  )

  explicit <- Timeline(
    dfSubjects = clindata::rawplus_dm,
    dfNumerator = clindata::rawplus_ae,
    dfDenominator = visits,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "visit_dt",
    dfVisits = visits,
    strVisitDateCol = "visit_dt"
  )

  expect_identical(explicit, omitted)
})


# ---------------------------------------------------------------------------
# Acceptance #3 -- DECOUPLING PROOF on a small, hand-computed fixture where
# dfDenominator != dfVisits.
#
# One site "A", two subjects S1 and S2.
#
#   dfVisits (the exposure clock -- MULTI-ROW visit schedule):
#     S1: 2022-01-15, 2022-02-15, 2022-03-15   (Jan, Feb, Mar)
#     S2: 2022-01-20, 2022-02-20               (Jan, Feb)
#   => site-A nominal axis = Jan, Feb, Mar  => NMonth 1, 2, 3   (3 months)
#   => S1's observation window ends 2022-03-15; S2's ends 2022-02-20.
#
#   dfDenominator (the reported denominator -- ONE ROW PER SUBJECT, a patients
#   frame dated by enrolment; default strDenominatorMethod = "Count"):
#     S1: 2022-01-05   S2: 2022-01-10          (both Jan)
#   => cumulative Count of patients on the axis = 2, 2, 2.
#
#   dfNumerator (adverse events):
#     S1: 2022-02-15  -> on S1's 2nd visit -> attributed to Feb   -> KEPT
#     S1: 2022-04-01  -> AFTER S1's last visit (03-15)            -> CLIPPED
#     S2: 2022-02-20  -> on S2's 2nd visit -> attributed to Feb   -> KEPT
#     S2: 2022-03-01  -> AFTER S2's last visit (02-20)            -> CLIPPED
#   => monthly site events Jan 0 / Feb 2 / Mar 0 => cumulative Numerator 0,2,2.
#
# WHY THIS PROVES DECOUPLE (not a no-op):
#   * Axis follows dfVisits: 3 nominal months. If the clock came from
#     dfDenominator (both dated Jan) the axis would be Jan ONLY -> 1 row.
#   * Clip follows dfVisits window: final Numerator = 2. If the window came
#     from dfDenominator (windows end 2022-01-05 / 2022-01-10) EVERY event
#     above is after the last denominator date -> final Numerator = 0.
#   * Magnitude follows dfDenominator (Count of 2 patient rows): final
#     Denominator = 2. If the magnitude were wrongly reduced from dfVisits
#     (5 visit rows) the final Denominator would be 5.
#   Only a genuine decouple yields (3 months, Numerator ->2, Denominator ->2)
#   simultaneously. Every expected value below is computed by hand, not from
#   the SUT.
# ---------------------------------------------------------------------------

make_dc_subjects <- function() {
  data.frame(
    SubjectID = c("S1", "S2"),
    SiteID = c("A", "A"),
    stringsAsFactors = FALSE
  )
}

# One row per subject: a PATIENTS denominator, distinct from the visit clock.
make_dc_denominator <- function() {
  data.frame(
    SubjectID = c("S1", "S2"),
    EnrollDate = as.Date(c("2022-01-05", "2022-01-10")),
    stringsAsFactors = FALSE
  )
}

# Multi-row visit schedule: the exposure clock (nominal axis + per-subject window).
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
      "2022-02-15", # on S1 visit 2 -> Feb -> kept
      "2022-04-01", # after S1 last visit 03-15 -> clipped by dfVisits window
      "2022-02-20", # on S2 visit 2 -> Feb -> kept
      "2022-03-01" # after S2 last visit 02-20 -> clipped by dfVisits window
    )),
    stringsAsFactors = FALSE
  )
}


test_that("exposure clock (nominal axis + clip) is driven by dfVisits, not dfDenominator", {
  actual <- Timeline(
    dfSubjects = make_dc_subjects(),
    dfNumerator = make_dc_numerator(),
    dfDenominator = make_dc_denominator(),
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "EnrollDate",
    dfVisits = make_dc_visits(),
    strVisitDateCol = "VisitDate"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  # Axis comes from dfVisits (Jan/Feb/Mar), NOT dfDenominator (Jan only).
  expect_equal(nrow(actual), 3)
  expect_equal(actual$NMonth, c(1L, 2L, 3L))
  expect_equal(
    actual$DenominatorMonth,
    as.Date(c("2022-01-01", "2022-02-01", "2022-03-01"))
  )

  # Clip comes from each subject's dfVisits window: both post-last-visit events
  # (S1 2022-04-01, S2 2022-03-01) are dropped; the two on-visit events remain.
  # Final cumulative Numerator = 2. (dfDenominator-driven windows end in early
  # Jan and would drop ALL four events -> final Numerator = 0.)
  expect_equal(actual$Numerator, c(0, 2, 2))
  expect_equal(max(actual$Numerator), 2)
})


test_that("reported denominator magnitude is reduced from dfDenominator on the dfVisits axis", {
  actual <- Timeline(
    dfSubjects = make_dc_subjects(),
    dfNumerator = make_dc_numerator(),
    dfDenominator = make_dc_denominator(),
    strGroupCol = "SiteID",
    strSubjectCol = "SubjectID",
    strNumeratorDateCol = "EventDate",
    strDenominatorDateCol = "EnrollDate",
    dfVisits = make_dc_visits(),
    strVisitDateCol = "VisitDate"
  ) %>%
    dplyr::arrange(.data$GroupID, .data$DenominatorMonth)

  expect_equal(
    names(actual),
    c(
      "GroupID", "GroupLevel", "Numerator", "Denominator",
      "DenominatorMonth", "NMonth"
    )
  )

  # dfDenominator is one row per subject (default Count) -> cumulative distinct
  # patients on the axis = 2, carried forward across all three nominal months.
  # (If the magnitude were wrongly taken from dfVisits' 5 rows, the final
  # Denominator would be 5, not 2.)
  expect_equal(actual$Denominator, c(2, 2, 2))
  expect_equal(max(actual$Denominator), 2)
})
