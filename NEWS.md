# gsm.timez (development version)

# gsm.timez 0.0.0.9000

## Breaking changes

* The `kri_TimeZFunnel` metric workflow now reports AEs per subject. The
  denominator is the cumulative number of enrolled subjects at the site
  (`Mapped_SUBJ`, each subject from its `firstparticipantdate`), and
  `Mapped_VISIT` is the clock only (`dfVisits`). Previously the denominator
  was the cumulative number of visits. The workflow thresholds are now the
  gsm.kri default AE thresholds, `-2,-1,2,3` (previously `-1.5,-1,2,3`).
* `Timeline()` now builds a contiguous calendar-month axis per site, from the
  site's first to its last exposure month. Months in which no subject at the
  site is active are kept, carrying the cumulative values forward. Previously
  these months were absent, so `NMonth` counted only months with activity.
  Numerator and denominator values are unchanged for months present in both
  versions, but `NMonth` shifts at sites with such gaps, which changes the
  downstream scores and flags.
* `strNumeratorCol` and `strDenominatorCol` now identify the numeric value
  columns used by the corresponding `"Sum"` method, as in
  `gsm.core::Input_Rate()`. Previously they identified a per-frame subject ID
  column. The subject ID now comes from `strSubjectCol` in all frames.
* The `Timeline()` output column `DenominatorMonth` is now `Month`, with the
  same values in the same position. The months come from `dfVisits`, not from
  the denominator, so the old name pointed to the wrong frame.
  `Analyze_TimeZFunnel()` and `Flag()` pass `Month` through as they passed the
  old column. Code that reads `DenominatorMonth` must read `Month`.

## New features

* `Timeline()` gains `strNumeratorMethod` and `strDenominatorMethod`, with
  Input_Rate-style `"Count"` and `"Sum"` reductions. Both default to `"Count"`.
* `Timeline()` gains `dfVisits` and `strVisitDateCol`, decoupling the exposure
  clock from the reported denominator. They default to `dfDenominator` and
  `strDenominatorDateCol`, respectively. `dfVisits` sets each site's months
  and, through `strKnownAt`, when each numerator and denominator row counts.
* `Timeline()` gains `strKnownAt = c("Interval", "Date")`, one rule that
  places every numerator and denominator row in the month in which the site
  knows it. `"Interval"` (default) counts a row at the subject's next visit and
  drops rows after the subject's last visit. `"Date"` counts a row in its own
  month while the subject has visits, for rows whose date already says when
  the site knows (for example lab samples or study dropouts). Under
  `"Interval"` the denominator now follows the same rule as the numerator;
  previously a denominator row counted in its own month, even after the
  subject's last visit. Output on clindata (visits and patients
  denominators) is unchanged, because every denominator row falls on a visit
  day.
* A one-row-per-subject denominator frame with
  `strDenominatorMethod = "Count"` now supports a patients denominator while a
  separate visits frame supplies the exposure clock.
* `Timeline()` now stops with an error when `dfNumerator` or `dfDenominator`
  has rows but none of its subjects is in `dfSubjects`, or none is in
  `dfVisits`. Previously a numerator with no matching subject (for example, a
  different subject ID format) gave a numerator of 0 without a message.
