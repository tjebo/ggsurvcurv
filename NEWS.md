# ggsurvcurv 0.7.0

* The package is now called ggsurvcurv (previously ggsurv).
* There are two geoms: `geom_km()` and `geom_icens()`. Confidence bands and
  censoring ticks are now options of both, `band = TRUE` and `ticks = TRUE`. This
  replaces `geom_kmband()`, `geom_kmticks()` and `geom_icetic()` and their stats.
* `geom_surv()` is a common front end to both, with `method = "km"` or
  `method = "turnbull"`.
* The new aesthetic `id` checks that each individual has only one row per curve.
* `geom_km()` shows a message about its assumptions once per session.
* `geom_icens()` can draw a confidence band.
* The transformations `"event"`, `"cumhaz"` and `"cloglog"` work again.
* Groups in which everyone is censored are no longer drawn as if everyone had an
  event when `status` is coded as 1/2.
* Bands use survival's default (Greenwood) standard errors instead of Tsiatis.
  For the previous behaviour, use `survfit.args = list(error = "tsiatis")`.
* Ticks also mark censored observations at times when an event occurred.
* `firstx`, `firsty` and `type` were removed. Curves start at time 0 and
  survival 1. Use `survfit.args` for other options of `survfit()`.
