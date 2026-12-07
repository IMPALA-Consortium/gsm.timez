# Tests for the kri_TimeZFunnel metric workflow (inst/workflow/2_metrics)
#
# - Gives the same flags as the scripted calls: AEs per subject, with each
#   subject in the denominator from its first participant date, the visits as
#   the time axis only, and the gsm.kri default AE thresholds (-2, -1, 2, 3)

test_that("kri_TimeZFunnel gives the flags of the scripted per-subject calls", {
  skip_if_not_installed("clindata")

  visits <- clindata::rawplus_visdt %>%
    dplyr::mutate(visit_dt = as.Date(visit_dt, "%Y-%m-%d"))

  lMapped <- list(
    Mapped_SUBJ = clindata::rawplus_dm,
    Mapped_AE = clindata::rawplus_ae,
    Mapped_VISIT = visits
  )
  # gsm.core 1.3 deprecates its workflow functions in favour of {workr}.
  lifecycle_class <- "lifecycle_warning_deprecated"
  lWorkflow <- suppressWarnings(
    gsm.core::MakeWorkflowList(
      strNames = "kri_TimeZFunnel",
      strPath = system.file("workflow/2_metrics", package = "gsm.timez"),
      bExact = TRUE
    ),
    classes = lifecycle_class
  )
  lAnalysis <- suppressWarnings(
    suppressMessages(gsm.core::RunWorkflows(lWorkflow, lMapped)),
    classes = lifecycle_class
  )
  dfWorkflow <- lAnalysis$Analysis_kri_TimeZFunnel$Flagged

  dfScripted <- Timeline(
    dfSubjects = clindata::rawplus_dm,
    dfNumerator = clindata::rawplus_ae,
    dfDenominator = clindata::rawplus_dm,
    strGroupCol = "invid",
    strSubjectCol = "subjid",
    strNumeratorDateCol = "aest_dt",
    strDenominatorDateCol = "firstparticipantdate",
    dfVisits = visits,
    strVisitDateCol = "visit_dt"
  ) %>%
    Analyze_TimeZFunnel() %>%
    Flag(vThreshold = c(-2, -1, 2, 3))

  expect_equal(attr(dfWorkflow, "vThreshold"), c(-2, -1, 2, 3))
  expect_equal(dfWorkflow, dfScripted)

  # Each enrolled subject counts once, at its site's latest month.
  dfLatest <- dfWorkflow %>%
    dplyr::slice_max(.data$NMonth, n = 1, by = "GroupID")
  expect_equal(sum(dfLatest$Denominator), nrow(clindata::rawplus_dm))
})
