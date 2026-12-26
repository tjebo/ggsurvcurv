# ggsurvcurv 0.7.0

* The package is now called ggsurvcurv (previously ggsurv).
* There are two geoms: `geom_km()` and `geom_icens()`. Confidence bands and
  censoring ticks are now options of both, `band = TRUE` and `ticks = TRUE`. This
  replaces `geom_kmband()`, `geom_kmticks()` and `geom_icetic()` and their stats.
* `geom_surv()` is a wrapper around both, with `method = "km"` or
  `method = "turnbull"`.
* Messages remind you once per session that the data need one row per individual
  and that Kaplan-Meier needs exact event times.
* `geom_icens()` gives the same result as `geom_km()` for data without intervals.
* `geom_risktable()` writes the number at risk below a curve. For interval-censored
  data, the numbers are estimates.
* `geom_icens()` can draw a confidence band.
* The transformations `"event"`, `"cumhaz"` and `"cloglog"` work again.
* Groups in which everyone is censored are no longer drawn as if everyone had an
  event when `status` is coded as 1/2.
* Bands use survival's default (Greenwood) standard errors instead of Tsiatis.
  For the previous behaviour, use `survfit.args = list(error = "tsiatis")`.
* Ticks also mark censored observations at times when an event occurred.
* `firstx`, `firsty` and `type` were removed. Curves start at time 0 and
  survival 1. Use `survfit.args` for other options of `survfit()`.
* `status` can be logical, for example `aes(status = status == 2)`.
* Unclear coding of `status`, such as 0/1/2, is an error instead of silently losing
  observations.
* Bands are drawn below all curves.
