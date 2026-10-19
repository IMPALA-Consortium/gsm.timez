#' Generate Site-Level Cumulative Event Timeline
#'
#' This function generates a site-level (group-level) timeline of cumulative
#' numerator and denominator values by month. The value at a month is what the
#' site knew by the end of that month: `strKnownAt` sets when each numerator
#' and denominator row becomes known, from each subject's `dfVisits` dates.
#'
#' @param dfSubjects A data frame containing unique subject IDs and grouping
#'   variables.
#' @param dfNumerator A data frame containing event records (the numerator).
#'   This must contain a subject ID column and a date column. Rows are placed
#'   in time by `strKnownAt`.
#' @param dfDenominator A data frame containing the records reduced into the
#'   reported denominator. This must contain a subject ID column and a date
#'   column. Rows are placed in time by `strKnownAt`, with the same rule as
#'   `dfNumerator`.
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
#' @param dfVisits A data frame with the dates on which the site collects data
#'   for each subject (normally visits). They set each site's months, from the
#'   first to the last visit month at the site, and, through `strKnownAt`, the
#'   month in which each numerator and denominator row counts. If \code{NULL},
#'   defaults to \code{dfDenominator}.
#' @param strVisitDateCol The name of the date column in \code{dfVisits}. When
#'   \code{dfVisits} is \code{NULL}, defaults to \code{strDenominatorDateCol}.
#' @param strKnownAt When a numerator or denominator row becomes known to the
#'   site. One rule applies to both frames:
#'   \describe{
#'     \item{`"Interval"` (default)}{At the subject's next `dfVisits` date on
#'       or after the row's date; a row on a visit day counts at that visit. A
#'       row before the subject's first visit counts at the first visit. A row
#'       after the subject's last visit is dropped. Fits rows that the site
#'       learns about at visits, such as adverse events by onset date.}
#'     \item{`"Date"`}{In the row's own month if the subject has a visit in
#'       that month, otherwise in the subject's next month with a visit. A row
#'       in a month before the subject's first visit month, or after the
#'       subject's last visit month, is dropped. Fits rows whose date already
#'       says when the site knows, such as lab samples or study dropouts.}
#'   }
#'   Under both rules a row counts only in a month in which its subject has a
#'   visit, so a month with no visit at the site repeats the previous value.
#'   How both rules place rows, with figures on one toy subject:
#'   `vignette("Timeline-intro", package = "gsm.timez")`.
#'
#' @return A tibble with site-level monthly aggregations containing:
#'   \describe{
#'     \item{GroupID}{The site/group identifier from \code{strGroupCol}.}
#'     \item{GroupLevel}{The grouping level name.}
#'     \item{Numerator}{Total cumulative numerator contributions across all
#'       subjects at the site up to that month.}
#'     \item{Denominator}{Total cumulative denominator contributions across all
#'       subjects at the site up to that month.}
#'     \item{Month}{The calendar month (Date, the first day of the month).
#'       The months come from \code{dfVisits}: one per calendar month from the
#'       first to the last visit month at the site.}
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
  strVisitDateCol = NULL,
  strKnownAt = c("Interval", "Date")
) {
  strNumeratorMethod <- match.arg(strNumeratorMethod)
  strDenominatorMethod <- match.arg(strDenominatorMethod)
  strKnownAt <- match.arg(strKnownAt)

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


  # Place every numerator and denominator row in the month in which the site
  # knows it (strKnownAt). Only the subject's own dfVisits dates decide this:
  #  - "Interval": at the subject's next visit on or after the row's date;
  #  - "Date": in the row's month if the subject has a visit in that month,
  #    otherwise in the subject's next visit month. Rows in a month before
  #    the subject's first visit month are dropped.
  # A row with no later visit (Interval) or visit month (Date) is dropped.
  to_month_index <- function(x) {
    as.integer(format(x, "%Y")) * 12L + as.integer(format(x, "%m"))
  }

  visit_dates <-
    visits %>%
    transmute(subject = .data$subject, visit_date = .data$date) %>%
    distinct()

  visit_months <-
    visit_dates %>%
    transmute(
      subject = .data$subject,
      visit_month = to_month_index(.data$visit_date)
    ) %>%
    distinct()

  first_visit_months <-
    visit_months %>%
    group_by(.data$subject) %>%
    summarise(first_visit_month = min(.data$visit_month), .groups = "drop")

  place_known <- function(rows) {
    if (strKnownAt == "Interval") {
      rows %>%
        inner_join(
          visit_dates,
          by = join_by("subject", closest("date" <= "visit_date"))
        ) %>%
        mutate(month_index = to_month_index(.data$visit_date))
    } else {
      rows %>%
        mutate(row_month = to_month_index(.data$date)) %>%
        inner_join(first_visit_months, by = "subject") %>%
        filter(.data$row_month >= .data$first_visit_month) %>%
        inner_join(
          visit_months,
          by = join_by("subject", closest("row_month" <= "visit_month"))
        ) %>%
        mutate(month_index = .data$visit_month)
    }
  }

  # Build a contiguous calendar-month axis from each site's first through last
  # exposure month.
  site_axis <-
    visits %>%
    transmute(
      group = .data$group,
      group_level = .data$group_level,
      month = trunc(.data$date, "months")
    ) %>%
    distinct() %>%
    group_by(.data$group, .data$group_level) %>%
    tidyr::complete(month = seq(min(.data$month),
      max(.data$month),
      by = "months"
    )) %>%
    arrange(.data$month, .by_group = TRUE) %>%
    mutate(
      n_month = row_number(),
      month_index = as.integer(format(.data$month, "%Y")) * 12L +
        as.integer(format(.data$month, "%m"))
    ) %>%
    ungroup()

  events_by_month <-
    numerator %>%
    place_known() %>%
    group_by(.data$group, .data$group_level, .data$month_index) %>%
    summarise(
      events = sum(.data$numerator_value, na.rm = TRUE),
      .groups = "drop"
    )

  denominator_by_month <-
    denominator %>%
    place_known() %>%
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
    arrange(.data$month, .by_group = TRUE) %>%
    mutate(
      numerator = cumsum(.data$events),
      denominator = cumsum(.data$denominator_value)
    ) %>%
    ungroup() %>%
    select(
      "group", "group_level", "numerator", "denominator",
      "month", "n_month"
    ) %>%
    arrange(.data$group, .data$denominator) %>%
    rename(
      GroupID = "group",
      GroupLevel = "group_level",
      Numerator = "numerator",
      Denominator = "denominator",
      Month = "month",
      NMonth = "n_month"
    )

  return(timeline_site)
}
