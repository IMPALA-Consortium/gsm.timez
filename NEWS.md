# gsm.timez (development version)

# gsm.timez 0.0.0.9000

* `Timeline()` gains `strNumeratorMethod` and `strDenominatorMethod`, with
  Input_Rate-style `"Count"` and `"Sum"` reductions. Both default to `"Count"`.
* `Timeline()` gains `dfVisits` and `strVisitDateCol`, decoupling the exposure
  clock from the reported denominator. They default to `dfDenominator` and
  `strDenominatorDateCol`, respectively, so existing callers are unchanged.
* `strNumeratorCol` and `strDenominatorCol` now identify the numeric value
  columns used by the corresponding `"Sum"` method.
* A one-row-per-subject denominator frame with
  `strDenominatorMethod = "Count"` now supports a patients denominator while a
  separate visits frame supplies the exposure clock.
* All new arguments have backward-compatible defaults. The existing visits path
  remains byte-identical and preserves the golden totals of 4,577 adverse events
  and 28,074 visits.
