#' Survival curves for right-censored and interval-censored data
#'
#' `geom_surv()` draws survival curves with the estimator chosen by `method`:
#' Kaplan-Meier for right-censored data, or Turnbull for interval-censored data.
#' It is a wrapper around [geom_km()] and [geom_icens()] ("icens" is short for
#' interval-censored) and gives the same result as calling them directly.
#'
#' @section Which method to use:
#' * `"km"`, for **right-censored data**: the time of each event is known exactly.
#'   Individuals without an event are censored when they were last seen. Needs the
#'   aesthetics `time` and `status`. See [geom_km()].
#' * `"turnbull"`, for **interval-censored data**: some events are only known to
#'   have happened between two time points, for example between two visits. Needs
#'   the aesthetics `time` and `time2`. See [geom_icens()].
#'
#' If a condition is only noticed at visits, the data are interval-censored, even
#' if the data set contains a single "event date". That date is when the event was
#' noticed, not when it happened.
#'
#' Turnbull's estimator generalises Kaplan-Meier. If all event times are exact
#' (`time2` equal to `time`, or `NA` for right-censored observations), both give
#' the same result.
#'
#' @inheritSection geom_km Coding of status
#' @inheritSection geom_km Transformations
#'
#' @section One row per individual:
#' The data must have exactly one row for each individual in a curve. Data in long
#' format, with one row per visit, give a wrong curve, because every row is
#' counted as another individual. Neither [survival::Surv()] nor
#' [survival::survfit()] notices this.
#'
#' * For [geom_km()], keep the row with the event, or the last row of individuals
#'   without an event.
#' * For [geom_icens()] (interval-censored data), combine the last time without and
#'   the first time with the event in one row.
#'
#' The examples of [geom_surv()] show both. Start-stop data for time-dependent
#' covariates are not supported.
#'
#' @section Rows after the event:
#' Often, individuals are still followed after their event. **Do not simply keep the
#' last row in this case**, as this gives a wrong curve without any warning:
#' * If later rows still have `status` 1, the event is placed too late.
#' * If later rows have `status` 0 again, the event is lost, and the individual is
#'   treated as censored.
#'
#' Always use the *first* row with the event, and ignore everything after it.
#' Keeping the last row is only correct if follow-up ends with the event, as with
#' death.
#'
#' @inheritParams ggplot2::layer
#' @param method The estimator, either `"km"` (the default, for right-censored data)
#'   or `"turnbull"` (for interval-censored data).
#' @param ... Other arguments of [geom_km()] and [geom_icens()], such as `band`,
#'   `ticks`, `level` and `trans`, or fixed aesthetics such as `linewidth = 1`.
#' @return A ggplot2 layer.
#' @export
#' @examples
#' library(ggplot2)
#'
#' # Right-censored data: Kaplan-Meier
#' ggplot(survival::lung, aes(time = time, status = status)) +
#'   geom_surv(band = TRUE, ticks = TRUE)
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' library(dplyr)
#'
#' # More than two status values: 0 = censored, 1 = transplant, 2 = dead.
#' # Add a column that states what counts as an event
#' survival::pbc |>
#'   mutate(event = status == 2) |>
#'   ggplot(aes(time = time, status = event)) +
#'   geom_surv()
#'
#' # The same, without preparing the data
#' ggplot(survival::pbc, aes(time = time, status = status == 2)) +
#'   geom_surv()
#'
#' # Long format with several rows per individual: reduce to one row each
#'
#' # 1. Follow-up ends with the event: keep the last row
#' long <- data.frame(
#'   patient = c("a", "a", "a", "b", "b", "c", "c", "c"),
#'   month = c(1, 2, 3, 1, 2, 1, 2, 3),
#'   event = c(0, 0, 1, 0, 1, 0, 0, 0)
#' )
#' long |>
#'   group_by(patient) |>
#'   slice_max(month, n = 1, with_ties = FALSE) |>
#'   ggplot(aes(time = month, status = event)) +
#'   geom_surv()
#'
#' # 2. There are rows after the event: a and b both have the event in month 2
#' followed <- data.frame(
#'   patient = c("a", "a", "a", "a", "b", "b", "b", "c", "c", "c"),
#'   month = c(1, 2, 3, 4, 1, 2, 3, 1, 2, 3),
#'   event = c(0, 1, 1, 1, 0, 1, 0, 0, 0, 0)
#' )
#'
#' # Wrong: the last row places the event of a too late and loses that of b
#' followed |>
#'   group_by(patient) |>
#'   slice_max(month, n = 1, with_ties = FALSE)
#'
#' # Right: the first row with the event, otherwise the last row
#' followed |>
#'   group_by(patient) |>
#'   summarise(
#'     time = if (any(event == 1)) min(month[event == 1]) else max(month),
#'     status = max(event)
#'   ) |>
#'   ggplot(aes(time = time, status = status)) +
#'   geom_surv()
#'
#' # 3. Interval-censored data from repeated visits: Turnbull
#' # Time until an enlarged liver was first noticed at a visit, in patients without
#' # it at the start. One row per patient: the first visit with it, and the last
#' # visit without it before that. Deaths count as censored.
#' liver <- survival::pbcseq |>
#'   filter(!is.na(hepato)) |>
#'   group_by(id, trt) |>
#'   filter(hepato[day == 0] == 0) |>
#'   summarise(
#'     first_with = min(Inf, day[hepato == 1]) / 365.25,
#'     last_without = max(day[hepato == 0 & day / 365.25 < first_with]) / 365.25,
#'     .groups = "drop"
#'   ) |>
#'   mutate(treatment = ifelse(trt == 1, "D-penicillamine", "Placebo"))
#' ggplot(liver, aes(time = last_without, time2 = first_with, colour = treatment)) +
#'   geom_surv(method = "turnbull", band = TRUE)
geom_surv <- function(mapping = NULL, data = NULL,
                      method = c("km", "turnbull"), ...) {
  method <- match.arg(method)
  geom <- switch(method, km = geom_km, turnbull = geom_icens)
  geom(mapping = mapping, data = data, ...)
}
