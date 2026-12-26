#' Survival curves
#'
#' `geom_surv()` draws survival curves with the estimator chosen by `method`. It
#' is a wrapper around [geom_km()] and [geom_icens()] and gives the same result as
#' calling them directly.
#'
#' @section Which method to use:
#' * `"km"`: the Kaplan-Meier estimator, if the time of each event is known.
#'   Individuals without an event may be right-censored. Needs
#'   the aesthetics `time` and `status`. See [geom_km()].
#' * `"turnbull"`: Turnbull's estimator, if some events are only known to have
#'   happened between two time points. Needs the aesthetics `time` and `time2`.
#'   See [geom_icens()].
#'
#' Turnbull's estimator generalises Kaplan-Meier. If all event times are exact
#' (`time2` equal to `time`, or `NA` for right-censored observations), both give
#' the same curve, apart from small numerical differences.
#'
#' @section One row per individual:
#' The data must have exactly one row for each individual in a curve. Data in long
#' format, with one row per visit, give a wrong curve, because every row is
#' counted as another individual. Neither [survival::Surv()] nor
#' [survival::survfit()] notices this.
#'
#' If follow-up ends with the event, the last row of each individual is the one to
#' keep for [geom_km()]. If rows continue after the event, use the first row with
#' the event instead. For [geom_icens()], you need the last time without and the
#' first time with the event. See the examples.
#'
#' Start-stop data for time-dependent covariates are not supported.
#'
#' @inheritParams ggplot2::layer
#' @param method The estimator, either `"km"` (the default) or `"turnbull"`.
#' @param ... Other arguments of [geom_km()] and [geom_icens()], such as `band`,
#'   `ticks`, `level` and `trans`, or fixed aesthetics such as `linewidth = 1`.
#' @return A ggplot2 layer.
#' @export
#' @examples
#' library(ggplot2)
#'
#' ggplot(survival::lung, aes(time = time, status = status)) +
#'   geom_surv(band = TRUE, ticks = TRUE)
#'
#' visits <- data.frame(
#'   last_without = c(0, 3, 3, 6, 6, 9, 9, 12, 12, 15),
#'   first_with = c(3, 6, 9, 9, 12, 12, NA, 15, NA, NA)
#' )
#' ggplot(visits, aes(time = last_without, time2 = first_with)) +
#'   geom_surv(method = "turnbull", band = TRUE)
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' # Long format with several rows per individual: keep only one row each
#' library(dplyr)
#' long <- data.frame(
#'   patient = c("a", "a", "a", "b", "b", "c", "c", "c"),
#'   month = c(1, 2, 3, 1, 2, 1, 2, 3),
#'   event = c(0, 0, 1, 0, 1, 0, 0, 0)
#' )
#'
#' # Kaplan-Meier: the last row
#' long |>
#'   group_by(patient) |>
#'   slice_max(month, n = 1, with_ties = FALSE) |>
#'   ggplot(aes(time = month, status = event)) +
#'   geom_surv()
#'
#' # Turnbull: the last visit without and the first visit with the event
#' long |>
#'   group_by(patient) |>
#'   summarise(
#'     last_without = max(-Inf, month[event == 0]),
#'     first_with = min(Inf, month[event == 1])
#'   ) |>
#'   ggplot(aes(time = last_without, time2 = first_with)) +
#'   geom_surv(method = "turnbull")
geom_surv <- function(mapping = NULL, data = NULL,
                      method = c("km", "turnbull"), ...) {
  method <- match.arg(method)
  geom <- switch(method, km = geom_km, turnbull = geom_icens)
  geom(mapping = mapping, data = data, ...)
}
