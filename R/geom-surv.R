#' Survival curves
#'
#' `geom_surv()` draws survival curves with the estimator chosen by `method`. It
#' is a common front end to [geom_km()] and [geom_icens()] and gives the same
#' result as calling them directly.
#'
#' @section Which method to use:
#' * `"km"`: the Kaplan-Meier estimator, if the time of each event is known. Needs
#'   the aesthetics `time` and `status`. See [geom_km()].
#' * `"turnbull"`: Turnbull's estimator, if some events are only known to have
#'   happened between two time points. Needs the aesthetics `time` and `time2`.
#'   See [geom_icens()].
#'
#' Turnbull's estimator generalises Kaplan-Meier. If all event times are exact
#' (`time2` equal to `time`, or `NA` for right-censored observations), both give
#' the same curve, apart from small numerical differences.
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
geom_surv <- function(mapping = NULL, data = NULL,
                      method = c("km", "turnbull"), ...) {
  method <- match.arg(method)
  geom <- switch(method, km = geom_km, turnbull = geom_icens)
  geom(mapping = mapping, data = data, ...)
}
