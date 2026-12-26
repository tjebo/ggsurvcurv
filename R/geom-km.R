#' Kaplan-Meier curves
#'
#' `geom_km()` estimates and draws a Kaplan-Meier curve for right-censored
#' data. A confidence band and ticks for censored observations are part of the
#' same layer and can be switched on with `band` and `ticks`.
#'
#' @section Event times must be known:
#' Kaplan-Meier handles one kind of uncertainty: individuals who had no event
#' *until they were last seen* (right-censoring). For everyone else, it takes the
#' event time as exact.
#'
#' If an event is only noticed at a visit, it happened at some time since the
#' previous visit. The data are then interval-censored, and [geom_icens()] is the
#' appropriate choice. Using the visit date as the event time places events too
#' late. Marking these individuals as right-censored is also wrong, because it
#' discards their events.
#'
#' A reminder is shown once per session. Turn it off with
#' `options(ggsurvcurv.quiet = TRUE)`.
#'
#' @section Aesthetics:
#' Required:
#' * `time`: time of the event or of censoring.
#' * `status`: 0/1, 1/2 or `FALSE`/`TRUE` for censored/event. See the section on
#'   coding.
#'
#' Optional: `colour`, `linewidth`, `linetype`, `fill`, `alpha` and `group`.
#' `fill` and `alpha` only affect the band. Without `fill`, the band takes the
#' colour of the curve.
#'
#' @section Coding of status:
#' The safest way is to add a column that states what counts as an event, for
#' example `mutate(event = status == 2)`, and to use `aes(status = event)`. The
#' short form `aes(status = status == 2)` does the same. These codings are accepted:
#'
#' | Values in the data | Censored | Event |
#' |---|---|---|
#' | `FALSE` and `TRUE` | `FALSE` | `TRUE` |
#' | 0 and 1 | 0 | 1 |
#' | 1 and 2 | 1 | 2 |
#' | only 0 | all | none |
#' | only 1 | none | **all** |
#' | only 2 | none | all |
#'
#' * **Only 1** is ambiguous. If your data use 1/2 and you select individuals who
#'   are all censored, they are taken to be events. The coding is determined from
#'   all data in the layer, so this cannot happen to a single group or facet.
#' * **More than two values** are an error, such as 0 = censored, 1 = transplant and
#'   2 = death in [survival::pbc]. Beware that [survival::Surv()] accepts this with
#'   only a warning: it takes 2 as the event, 1 as censored, and turns 0 into missing
#'   values.
#' * **Text and factors** are an error, because it is not clear which value is the
#'   event. Add for example a column
#'   `event = outcome == "dead"`.
#'
#' If you treat a competing event as censored, such as a transplant when studying
#' death, the curve no longer shows the actual proportion without the event.
#'
#' @inheritSection geom_surv One row per individual
#' @inheritSection geom_surv Rows after the event
#'
#' @section Transformations:
#' By default, the curve shows the survival probability S(t), the proportion without the
#' event up to time t. `trans` shows the same estimate in another way:
#'
#' | `trans` | Shows | Formula | Use it to |
#' |---|---|---|---|
#' | `"identity"` | Survival probability | S(t) | show who is still without the event |
#' | `"event"` | Cumulative events | 1 - S(t) | show who had the event, in particular if events are rare |
#' | `"cumhaz"` | Cumulative hazard | -log(S(t)) | see how the event rate changes over time |
#' | `"cloglog"` | Complementary log-log | log(-log(S(t))) | check the proportional hazards assumption |
#'
#' * **`"event"`** starts at 0 and rises. If there are competing events, such as death
#'   from another cause, it overestimates the proportion with the event.
#' * **`"cumhaz"`**: the slope is the event rate (hazard). A straight line means a
#'   constant rate, and a curve that gets steeper means a rising rate. The values are not
#'   probabilities and can be greater than 1.
#' * **`"cloglog"`**: use it with a logarithmic time axis,
#'   [ggplot2::scale_x_log10()]. If the hazards of the groups are proportional, as
#'   assumed by the Cox model, the curves have about the same vertical distance
#'   everywhere. Curves that converge or cross speak against it. The early part is based
#'   on few events and is often erratic. The curve starts at the first event, because the
#'   transformation is not defined for S(t) = 1.
#' * **A function** takes the survival probability and must be monotonic, for example
#'   `trans = function(s) 100 * s` for percent.
#'
#' The confidence limits are calculated for S(t) and then transformed. The axis title does
#' not change with `trans`, so set it with [ggplot2::labs()].
#'
#' @section Computed variables:
#' * `after_stat(time)`: time, starting at 0.
#' * `after_stat(survival)`: estimate, after applying `trans`.
#' * `after_stat(lower)`, `after_stat(upper)`: confidence limits, after applying
#'   `trans`. Missing unless `band = TRUE`.
#' * `after_stat(n.risk)`, `after_stat(n.event)`, `after_stat(n.censor)`: numbers
#'   at risk, with an event, and censored.
#'
#' @inheritParams ggplot2::layer
#' @param ... Other arguments passed on to [ggplot2::layer()], such as
#'   `colour = "red"` or `linewidth = 1`.
#' @param band Draw a pointwise confidence band?
#' @param ticks Draw ticks at the times of right-censored observations?
#' @param level Confidence level of the band.
#' @param conf.type Type of confidence interval, see [survival::survfit.formula()].
#' @param trans Transformation of the survival probability: `"identity"` (none),
#'   `"event"`, `"cumhaz"`, `"cloglog"`, or a function. See the section on
#'   transformations.
#' @param survfit.args Named list of further arguments for
#'   [survival::survfit.formula()], for example `list(start.time = 100)`.
#' @param tick.shape,tick.size,tick.stroke,tick.colour Appearance of the ticks.
#'   By default, ticks have the colour of the curve.
#' @param na.rm If `FALSE`, missing values are removed with a warning. If `TRUE`,
#'   they are removed silently.
#' @return A ggplot2 layer.
#' @export
#' @examples
#' library(ggplot2)
#' lung <- survival::lung
#'
#' p <- ggplot(lung, aes(time = time, status = status, colour = factor(sex)))
#' p + geom_km()
#' p + geom_km(band = TRUE, ticks = TRUE)
#'
#' # Transformations: who had the event
#' p + geom_km(trans = "event") + labs(y = "Cumulative events")
#'
#' # The slope is the event rate
#' p + geom_km(trans = "cumhaz") + labs(y = "Cumulative hazard")
#'
#' # Proportional hazards: about the same vertical distance everywhere
#' p + geom_km(trans = "cloglog") + scale_x_log10() + labs(y = "log(-log(survival))")
#'
#' # More than two status values: 0 = censored, 1 = transplant, 2 = dead.
#' # Add a column that states what counts as an event
#' pbc <- survival::pbc
#' pbc$event <- pbc$status == 2
#' ggplot(pbc, aes(time = time, status = event)) +
#'   geom_km()
geom_km <- function(mapping = NULL, data = NULL, stat = "km",
                    position = "identity", ..., band = FALSE, ticks = FALSE,
                    level = 0.95, conf.type = "log", trans = "identity",
                    survfit.args = list(), tick.shape = "|", tick.size = 3,
                    tick.stroke = 0.5, tick.colour = NULL, na.rm = FALSE,
                    show.legend = NA, inherit.aes = TRUE) {
  inform_assumptions(km = identical(stat, "km"))
  layer(
    geom = GeomKm, mapping = mapping, data = data, stat = stat,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      band = band, ticks = ticks, level = level, conf.type = conf.type,
      trans = trans, survfit.args = survfit.args, tick.shape = tick.shape,
      tick.size = tick.size, tick.stroke = tick.stroke,
      tick.colour = tick.colour, na.rm = na.rm, ...
    )
  )
}

#' Survival curves for interval-censored data
#'
#' `geom_icens()` estimates and draws a survival curve for interval-censored data:
#' events that are only known to have happened within a time interval, for example
#' between two visits. It
#' uses Turnbull's estimator as implemented in [survival::survfit.formula()]. As
#' in [geom_km()], the confidence band and the ticks are optional.
#'
#' The data do not determine how the curve falls within an interval. By
#' convention of the survival package, it drops at the midpoint of the intervals
#' where the estimate changes. Individuals who are left-censored before anyone else
#' was observed are treated as having the event at `time2`.
#'
#' Without any intervals, the data are right-censored and the result is the same as with
#' [geom_km()]. [survival::survfit()] itself gives a slightly different curve in this
#' case, because it counts one individual too many (seen in survival 3.8-6,
#' [reported](https://github.com/therneau/survival/issues/378)).
#'
#' @section Aesthetics:
#' Required are `time` and `time2`, the last time before and the first time after
#' the event:
#'
#' | Observation | `time` | `time2` |
#' |---|---|---|
#' | Interval-censored | start | end |
#' | Exact event time | t | t |
#' | Right-censored | t | `NA` or `Inf` |
#' | Left-censored | `NA` or `-Inf` | t |
#'
#' Optional: `colour`, `linewidth`, `linetype`, `fill`, `alpha` and `group`.
#' `fill` and `alpha` only affect the band. Without `fill`, the band takes the
#' colour of the curve.
#'
#' @inheritSection geom_surv One row per individual
#' @inheritSection geom_surv Rows after the event
#' @inheritSection geom_km Transformations
#' @inheritSection geom_km Computed variables
#' @inheritParams geom_km
#' @return A ggplot2 layer.
#' @export
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' library(ggplot2)
#' library(dplyr)
#'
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
#' liver
#'
#' p <- ggplot(liver, aes(time = last_without, time2 = first_with, colour = treatment))
#' p + geom_icens()
#' p + geom_icens(band = TRUE, ticks = TRUE)
geom_icens <- function(mapping = NULL, data = NULL, stat = "icens",
                       position = "identity", ..., band = FALSE, ticks = FALSE,
                       level = 0.95, conf.type = "log", trans = "identity",
                       survfit.args = list(), tick.shape = "|", tick.size = 3,
                       tick.stroke = 0.5, tick.colour = NULL, na.rm = FALSE,
                       show.legend = NA, inherit.aes = TRUE) {
  geom_km(
    mapping = mapping, data = data, stat = stat, position = position, ...,
    band = band, ticks = ticks, level = level, conf.type = conf.type,
    trans = trans, survfit.args = survfit.args, tick.shape = tick.shape,
    tick.size = tick.size, tick.stroke = tick.stroke,
    tick.colour = tick.colour, na.rm = na.rm, show.legend = show.legend,
    inherit.aes = inherit.aes
  )
}

#' ggproto objects
#'
#' `GeomKm` draws the curve, band and ticks for both [geom_km()] and
#' [geom_icens()]. `StatKm` and `StatIcens` compute the estimates. They are
#' exported so that other packages can extend them, see [ggplot2::ggproto()].
#'
#' @format NULL
#' @usage NULL
#' @keywords internal
#' @name ggsurvcurv-ggproto
#' @export
GeomKm <- ggproto("GeomKm", Geom,
  required_aes = c("x", "y"),
  optional_aes = c("ymin", "ymax", "n.censor"),
  default_aes = aes(
    colour = "black", fill = NA, linewidth = 0.5, linetype = 1, alpha = 0.3
  ),
  draw_panel = function(data, panel_params, coord, band = FALSE, ticks = FALSE,
                        tick.shape = "|", tick.size = 3, tick.stroke = 0.5,
                        tick.colour = NULL) {
    groups <- lapply(split(data, data$group), function(d) d[order(d$x), ])
    bands <- marks <- list()

    if (band && all(c("ymin", "ymax") %in% names(data))) {
      bands <- lapply(groups, function(d) {
        ribbon <- stairstep(d)
        ribbon$fill <- band_fill(d)[1]
        ribbon$colour <- NA
        GeomRibbon$draw_panel(ribbon, panel_params, coord)
      })
    }
    curves <- lapply(groups[vapply(groups, nrow, 1L) > 1], function(d) {
      steps <- stairstep(d)
      steps$alpha <- NA
      GeomPath$draw_panel(steps, panel_params, coord)
    })
    if (ticks && any(data$n.censor > 0)) {
      censored <- data[data$n.censor > 0, , drop = FALSE]
      marks <- list(GeomPoint$draw_panel(
        tick_data(censored, tick.shape, tick.size, tick.stroke, tick.colour),
        panel_params, coord
      ))
    }
    # All bands first, so that no band covers the curve of another group
    do.call(grobTree, unname(c(bands, curves, marks)))
  },
  draw_key = function(data, params, size) {
    grobs <- list()
    if (isTRUE(params$band)) {
      rect <- data
      rect$fill <- band_fill(data)
      rect$colour <- NA
      grobs$band <- draw_key_rect(rect, params, size)
    }
    line <- data
    line$alpha <- NA
    grobs$curve <- draw_key_path(line, params, size)
    if (isTRUE(params$ticks)) {
      marks <- tick_data(
        data, params$tick.shape, params$tick.size, params$tick.stroke,
        params$tick.colour
      )
      grobs$ticks <- draw_key_point(marks, params, size)
    }
    do.call(grobTree, unname(grobs))
  }
)

# The band takes the colour of the curve unless a fill is given
band_fill <- function(data) {
  ifelse(is.na(data$fill), data$colour, data$fill)
}

tick_data <- function(data, shape, size, stroke, colour) {
  data$shape <- shape
  data$size <- size
  data$stroke <- stroke
  if (!is.null(colour)) data$colour <- colour
  data$fill <- data$colour
  data$alpha <- NA
  data
}

# Each estimate holds until the next time point
stairstep <- function(data) {
  n <- nrow(data)
  if (n < 2) return(data)
  value <- rep(seq_len(n), each = 2)[-2 * n]
  out <- data[value, , drop = FALSE]
  out$x <- data$x[rep(seq_len(n), each = 2)[-1]]
  rownames(out) <- NULL
  out
}
