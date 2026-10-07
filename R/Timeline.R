#' Generate Site-Level Cumulative Event Timeline
#'
#' This function generates a site-level (group-level) timeline by attributing
#' numerator events (e.g., adverse events, required reports) to exposure visits
#' and reducing denominator records independently. It calculates cumulative
#' metrics aggregated at the site/group level by month.
#'
#' @param dfSubjects A data frame containing unique subject IDs and grouping
#'   variables.
#' @param dfNumerator A data frame containing event records (the numerator).
#'   This must contain a subject ID column and a date column.
#' @param dfDenominator A data frame containing the records reduced into the
#'   reported denominator. This must contain a subject ID column and a date
#'   column.
#' @param strGroupCol The name of the column in \code{dfSubjects} used for
#'   grouping subjects (e.g., "invid", "country").
#' @param strGroupLevel Optional character string used as a label for the
#'   grouping level, stored in the \code{GroupLevel} output column. If
#'   \code{NULL}, defaults to the value of \code{strGroupCol}.
#' @param strSubjectCol The name of the unique subject ID column shared by
#'   \code{dfSubjects}, \code{dfNumerator}, \code{dfDenominator}, and
#'   \code{dfVisits}.
#' @param strNumeratorCol The name of the numeric value column in
#'   \code{dfNumerator}. Required when \code{strNumeratorMethod = "Sum"} and
#'   ignored when \code{strNumeratorMethod = "Count"}.
#' @param strDenominatorCol The name of the numeric value column in
#'   \code{dfDenominator}. Required when \code{strDenominatorMethod = "Sum"}
#'   and ignored when \code{strDenominatorMethod = "Count"}.
#' @param strNumeratorDateCol The name of the date column in \code{dfNumerator}
#'   (must be of class "Date", "POSIXct", or "POSIXlt").
#' @param strDenominatorDateCol The name of the date column in
#'   \code{dfDenominator} (must be of class "Date", "POSIXct", or "POSIXlt").
#' @param strNumeratorMethod How numerator rows contribute: \code{"Count"}
#'   contributes 1 per row and \code{"Sum"} contributes values from
#'   \code{strNumeratorCol}. Defaults to \code{"Count"}.
#' @param strDenominatorMethod How denominator rows contribute: \code{"Count"}
#'   contributes 1 per row and \code{"Sum"} contributes values from
#'   \code{strDenominatorCol}. Defaults to \code{"Count"}.
#' @param dfVisits A data frame containing exposure visit records used to build
#'   the monthly timeline and each subject's observation window. If \code{NULL},
#'   defaults to \code{dfDenominator}.
#' @param strVisitDateCol The name of the date column in \code{dfVisits}. When
#'   \code{dfVisits} is \code{NULL}, defaults to \code{strDenominatorDateCol}.
#'
#' @return A tibble with site-level monthly aggregations containing:
#'   \describe{
#'     \item{GroupID}{The site/group identifier from \code{strGroupCol}.}
#'     \item{GroupLevel}{The grouping level name.}
#'     \item{Numerator}{Total cumulative numerator contributions across all
#'       subjects at the site up to that month.}
#'     \item{Denominator}{Total cumulative denominator contributions across all
#'       subjects at the site up to that month.}
#'     \item{DenominatorMonth}{The month (Date, truncated to first of month).}
#'     \item{NMonth}{Sequential month number for the group (1, 2, 3, ...).}
#'   }
#'
#' @examplesIf requireNamespace("clindata", quietly = TRUE)
#' visits <- dplyr::mutate(
#'   clindata::rawplus_visdt,
#'   visit_dt = as.Date(visit_dt, "%Y-%m-%d")
#' )
#'
#' # Visits denominator: methods default to Count, and visits are the exposure clock.
#' Timeline(
#'   dfSubjects = clindata::rawplus_dm,
#'   dfNumerator = clindata::rawplus_ae,
#'   dfDenominator = visits,
#'   strGroupCol = "invid",
#'   strSubjectCol = "subjid",
#'   strNumeratorDateCol = "aest_dt",
#'   strDenominatorDateCol = "visit_dt"
#' )
#'
#' # Patients denominator: one row per subject; visits remain the exposure clock.
#' Timeline(
#'   dfSubjects = clindata::rawplus_dm,
#'   dfNumerator = clindata::rawplus_ae,
#'   dfDenominator = clindata::rawplus_dm,
#'   strGroupCol = "invid",
#'   strSubjectCol = "subjid",
#'   strNumeratorDateCol = "aest_dt",
#'   strDenominatorDateCol = "firstparticipantdate",
#'   strDenominatorMethod = "Count",
#'   dfVisits = visits,
#'   strVisitDateCol = "visit_dt"
#' )
#'
#' @importFrom gsm.core stop_if
#' @export
Timeline <- function(
  dfSubjects,
  dfNumerator,
  dfDenominator,
  strGroupCol,
  strGroupLevel = NULL,
  strSubjectCol,
  strNumeratorCol = NULL,
  strDenominatorCol = NULL,
  strNumeratorDateCol,
  strDenominatorDateCol,
  strNumeratorMethod = c("Count", "Sum"),
  strDenominatorMethod = c("Count", "Sum"),
  dfVisits = NULL,
  strVisitDateCol = NULL
) {
  strNumeratorMethod <- match.arg(strNumeratorMethod)
  strDenominatorMethod <- match.arg(strDenominatorMethod)

  if (is.null(dfVisits)) {
    dfVisits <- dfDenominator
    strVisitDateCol <- strDenominatorDateCol
  }

  if (strNumeratorMethod == "Sum") {
    stop_if(
      cnd = is.null(strNumeratorCol),
      message = "strNumeratorCol must be provided when strNumeratorMethod is 'Sum'"
    )
    stop_if(
      cnd = !is.numeric(dfNumerator[[strNumeratorCol]]),
      message = "strNumeratorCol must be numeric when strNumeratorMethod is `Sum`"
    )
  }

  if (strDenominatorMethod == "Sum") {
    stop_if(
      cnd = is.null(strDenominatorCol),
      message = "strDenominatorCol must be provided when strDenominatorMethod is 'Sum'"
    )
    stop_if(
      cnd = !is.numeric(dfDenominator[[strDenominatorCol]]),
      message = "strDenominatorCol must be numeric when strDenominatorMethod is `Sum`"
    )
  }

  strGroupLevel <- if (is.null(strGroupLevel)) strGroupCol else strGroupLevel

  # dfSubjects
  #  - strSubjectCol
  #  - strGroupCol
  #  - strGroupLevel = NULL

  dfSubjectsCols <- c(strSubjectCol, strGroupCol)
  # checking all columns exist
  stopifnot(all(dfSubjectsCols %in% names(dfSubjects)))

  subjects <-
    dfSubjects %>%
    select(all_of(dfSubjectsCols)) %>%
    rename(
      subject = {{ strSubjectCol }},
      group = {{ strGroupCol }}
    ) %>%
    filter(!is.na(.data$subject)) %>%
    mutate(group_level = strGroupLevel)


  # dfDenominator
  #  - strSubjectCol
  #  - strDenominatorCol = NULL
  #  - strDenominatorDateCol

  dfDenominatorCols <- c(strSubjectCol, strDenominatorDateCol)
  if (strDenominatorMethod == "Sum") {
    dfDenominatorCols <- c(dfDenominatorCols, strDenominatorCol)
  }
  # checking all columns exist
  stopifnot(all(dfDenominatorCols %in% names(dfDenominator)))
  # checking date column is of type Date or similar (timestamp)
  stopifnot(inherits(
    dfDenominator[[strDenominatorDateCol]],
    c("Date", "POSIXct", "POSIXlt")
  ))

  denominator <-
    dfDenominator %>%
    transmute(
      subject = .data[[strSubjectCol]],
      date = .data[[strDenominatorDateCol]],
      denominator_value = if (strDenominatorMethod == "Count") {
        1L
      } else {
        .data[[strDenominatorCol]]
      }
    ) %>%
    filter(.data$subject %in% subjects$subject &
      !is.na(.data$date)) %>% # keeping only subjects in dfSubjects and with non-NA dates
    inner_join(subjects, by = "subject") # adding group


  # dfVisits
  #  - strSubjectCol
  #  - strVisitDateCol

  dfVisitsCols <- c(strSubjectCol, strVisitDateCol)
  stopifnot(!is.null(strVisitDateCol))
  stopifnot(all(dfVisitsCols %in% names(dfVisits)))
  stopifnot(inherits(
    dfVisits[[strVisitDateCol]],
    c("Date", "POSIXct", "POSIXlt")
  ))

  visits <-
    dfVisits %>%
    transmute(
      subject = .data[[strSubjectCol]],
      date = .data[[strVisitDateCol]]
    ) %>%
    filter(.data$subject %in% subjects$subject &
      !is.na(.data$date)) %>%
    inner_join(subjects, by = "subject")


  # dfNumerator
  #  - strSubjectCol
  #  - strNumeratorCol = NULL
  #  - strNumeratorDateCol

  dfNumeratorCols <- c(strSubjectCol, strNumeratorDateCol)
  if (strNumeratorMethod == "Sum") {
    dfNumeratorCols <- c(dfNumeratorCols, strNumeratorCol)
  }
  # checking all columns exist
  stopifnot(all(dfNumeratorCols %in% names(dfNumerator)))
  # checking date column is of type Date or similar (timestamp)
  stopifnot(inherits(
    dfNumerator[[strNumeratorDateCol]],
    c("Date", "POSIXct", "POSIXlt")
  ))

  numerator <-
    dfNumerator %>%
    transmute(
      subject = .data[[strSubjectCol]],
      date = .data[[strNumeratorDateCol]],
      numerator_value = if (strNumeratorMethod == "Count") {
        1L
      } else {
        .data[[strNumeratorCol]]
      }
    ) %>%
    filter(.data$subject %in% visits$subject &
      !is.na(.data$date)) %>% # keeping only subjects in visits and with non-NA dates
    inner_join(subjects, by = "subject") # adding group


  # A numerator or denominator frame with rows must share at least one subject
  # with dfSubjects and with dfVisits.
  frame_subjects <- list(
    dfDenominator = dfDenominator[[strSubjectCol]],
    dfNumerator = dfNumerator[[strSubjectCol]]
  )
  for (strFrame in names(frame_subjects)) {
    ids <- frame_subjects[[strFrame]]
    if (length(ids) == 0) next
    stop_if(
      cnd = !any(ids %in% subjects$subject),
      message = paste0("No `", strFrame, "` subject is in `dfSubjects`")
    )
    stop_if(
      cnd = !any(ids %in% visits$subject),
      message = paste0("No `", strFrame, "` subject is in `dfVisits`")
    )
  }

  denominator_by_subject <-
    denominator %>%
    group_by(.data$subject) %>%
    summarise(
      denominator_value = sum(.data$denominator_value, na.rm = TRUE),
      .groups = "drop"
    )

  stop_if(
    cnd = all(denominator_by_subject$denominator_value == 0),
    message = "All denominator values are 0, please check `dfDenominator`"
  )


  # Build subject observation intervals from visits. Numerator events are
  # attributed to the next visit and events after the last visit are clipped.

  prep_visits <-
    visits %>%
    group_by(.data$group, .data$subject) %>%
    arrange(.data$date, .by_group = TRUE) %>%
    mutate(previous_visit_date = lag(.data$date)) %>%
    mutate(
      type = 1,
      .id = row_number()
    ) %>%
    ungroup()

  prep_numerator <-
    numerator %>%
    mutate(
      type = 0,
      .id = NA_integer_
    )

  union_numerator_visits <- bind_rows(prep_numerator, prep_visits)

  assign_visit_to_numerator <-
    union_numerator_visits %>%
    arrange(
      .data$group_level,
      .data$group,
      .data$subject,
      .data$date,
      .data$type
    ) %>%
    group_by(.data$group_level, .data$group, .data$subject) %>%
    mutate(visit = cumsum(.data$type)) %>%
    ungroup()

  numerator_group <-
    assign_visit_to_numerator %>%
    filter(.data$type == 0) %>%
    # Events belong to the first visit on or after their event date.
    mutate(visit = .data$visit + 1) %>%
    select(-all_of(c(".id", "type", "previous_visit_date"))) %>%
    rename(numerator_date = "date")

  visit_group <-
    assign_visit_to_numerator %>%
    filter(.data$type == 1) %>%
    select(-all_of(c(".id", "type", "numerator_value"))) %>%
    rename(visit_date = "date")

  numerator_visits_joined <-
    visit_group %>%
    left_join(numerator_group,
      by = c("subject", "group", "group_level", "visit")
    )


  # Sanity-check that every retained event falls inside its visit interval.
  numerator_visits_joined <-
    numerator_visits_joined %>%
    mutate(check_numerator = ifelse(is.na(.data$numerator_date), TRUE,
      ifelse(is.na(.data$previous_visit_date),
        .data$numerator_date <= .data$visit_date,
        .data$numerator_date > .data$previous_visit_date &
          .data$numerator_date <= .data$visit_date
      )
    ))

  stopifnot(all(numerator_visits_joined$check_numerator))

  visit_timeline <-
    numerator_visits_joined %>%
    arrange(
      .data$subject,
      .data$group,
      .data$group_level,
      .data$visit_date,
      .data$visit
    ) %>%
    group_by(
      .data$subject,
      .data$group,
      .data$group_level,
      .data$visit_date,
      .data$visit
    ) %>%
    summarise(
      events = sum(.data$numerator_value, na.rm = TRUE),
      .groups = "drop"
    )

  # Build a contiguous calendar-month axis from each site's first through last
  # exposure month.
  site_axis <-
    visits %>%
    transmute(
      group = .data$group,
      group_level = .data$group_level,
      denominator_month = trunc(.data$date, "months")
    ) %>%
    distinct() %>%
    group_by(.data$group, .data$group_level) %>%
    tidyr::complete(denominator_month = seq(min(.data$denominator_month),
      max(.data$denominator_month),
      by = "months"
    )) %>%
    arrange(.data$denominator_month, .by_group = TRUE) %>%
    mutate(
      n_month = row_number(),
      month_index = as.integer(format(.data$denominator_month, "%Y")) * 12L +
        as.integer(format(.data$denominator_month, "%m"))
    ) %>%
    ungroup()

  events_by_month <-
    visit_timeline %>%
    mutate(
      month_index = as.integer(format(.data$visit_date, "%Y")) * 12L +
        as.integer(format(.data$visit_date, "%m"))
    ) %>%
    group_by(.data$group, .data$group_level, .data$month_index) %>%
    summarise(events = sum(.data$events), .groups = "drop")

  # Reduce denominator records independently, then place those reductions on
  # the visit-derived axis. Records before the first exposure month contribute
  # at month 1; records after the last exposure month remain outside the axis.
  axis_limits <-
    site_axis %>%
    group_by(.data$group, .data$group_level) %>%
    summarise(
      first_month_index = min(.data$month_index),
      last_month_index = max(.data$month_index),
      .groups = "drop"
    )

  denominator_by_month <-
    denominator %>%
    mutate(
      month_index = as.integer(format(.data$date, "%Y")) * 12L +
        as.integer(format(.data$date, "%m"))
    ) %>%
    inner_join(axis_limits, by = c("group", "group_level")) %>%
    filter(.data$month_index <= .data$last_month_index) %>%
    mutate(month_index = pmax(.data$month_index, .data$first_month_index)) %>%
    group_by(.data$group, .data$group_level, .data$month_index) %>%
    summarise(
      denominator_value = sum(.data$denominator_value, na.rm = TRUE),
      .groups = "drop"
    )

  timeline_site <-
    site_axis %>%
    left_join(events_by_month,
      by = c("group", "group_level", "month_index")
    ) %>%
    left_join(denominator_by_month,
      by = c("group", "group_level", "month_index")
    ) %>%
    mutate(
      events = tidyr::replace_na(.data$events, 0),
      denominator_value = tidyr::replace_na(.data$denominator_value, 0)
    ) %>%
    group_by(.data$group, .data$group_level) %>%
    arrange(.data$denominator_month, .by_group = TRUE) %>%
    mutate(
      numerator = cumsum(.data$events),
      denominator = cumsum(.data$denominator_value)
    ) %>%
    ungroup() %>%
    select(
      "group", "group_level", "numerator", "denominator",
      "denominator_month", "n_month"
    ) %>%
    arrange(.data$group, .data$denominator) %>%
    rename(
      GroupID = "group",
      GroupLevel = "group_level",
      Numerator = "numerator",
      Denominator = "denominator",
      DenominatorMonth = "denominator_month",
      NMonth = "n_month"
    )

  return(timeline_site)
}
