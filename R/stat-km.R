#' @rdname geom_km
#' @param geom The geometric object used to display the estimates.
#' @export
stat_km <- function(mapping = NULL, data = NULL, geom = "km",
                    position = "identity", ..., band = FALSE, level = 0.95,
                    conf.type = "log", trans = "identity",
                    survfit.args = list(), na.rm = FALSE, show.legend = NA,
                    inherit.aes = TRUE) {
  inform_assumptions(km = TRUE)
  layer(
    stat = StatKm, mapping = mapping, data = data, geom = geom,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      band = band, level = level, conf.type = conf.type, trans = trans,
      survfit.args = survfit.args, na.rm = na.rm, ...
    )
  )
}

#' @rdname geom_icens
#' @param geom The geometric object used to display the estimates.
#' @export
stat_icens <- function(mapping = NULL, data = NULL, geom = "km",
                       position = "identity", ..., band = FALSE, level = 0.95,
                       conf.type = "log", trans = "identity",
                       survfit.args = list(), na.rm = FALSE, show.legend = NA,
                       inherit.aes = TRUE) {
  inform_assumptions(km = FALSE)
  layer(
    stat = StatIcens, mapping = mapping, data = data, geom = geom,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      band = band, level = level, conf.type = conf.type, trans = trans,
      survfit.args = survfit.args, na.rm = na.rm, ...
    )
  )
}

#' @rdname ggsurvcurv-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatKm <- ggproto("StatKm", Stat,
  required_aes = c("time", "status"),
  dropped_aes = c("time", "status"),
  default_aes = aes(
    x = after_stat(time), y = after_stat(survival),
    ymin = after_stat(lower), ymax = after_stat(upper)
  ),
  setup_params = function(data, params) check_params(params),
  setup_data = function(data, params) {
    if (is.logical(data$status)) data <- ungroup_status(data)
    data$status <- recode_status(data$status)
    data
  },
  compute_group = function(data, scales, band = FALSE, level = 0.95,
                           conf.type = "log", trans = "identity",
                           survfit.args = list()) {
    survival_steps(
      Surv(data$time, data$status), band, level, conf.type, trans, survfit.args
    )
  }
)

#' @rdname ggsurvcurv-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatIcens <- ggproto("StatIcens", Stat,
  # time and time2 are checked in setup_data(). As required_aes, ggplot2 would
  # drop every row with a missing value, and these are the censored observations.
  aesthetics = function(self) {
    c(ggproto_parent(Stat, self)$aesthetics(), "time", "time2")
  },
  dropped_aes = c("time", "time2"),
  default_aes = StatKm$default_aes,
  setup_params = function(data, params) check_params(params),
  setup_data = function(data, params) {
    absent <- setdiff(c("time", "time2"), names(data))
    if (length(absent) > 0) {
      stop("stat_icens() requires the missing aesthetics: ",
        paste(absent, collapse = ", "), call. = FALSE)
    }
    if (!is.numeric(data$time) || !(is.numeric(data$time2) || all(is.na(data$time2)))) {
      stop("`time` and `time2` must be numeric.", call. = FALSE)
    }
    data$time[!is.finite(data$time)] <- NA
    data$time2 <- as.numeric(data$time2)
    data$time2[!is.finite(data$time2)] <- NA

    empty <- is.na(data$time) & is.na(data$time2)
    if (any(empty) && !isTRUE(params$na.rm)) {
      warning("Removed ", sum(empty), " row(s) where both `time` and `time2` ",
        "are missing.", call. = FALSE)
    }
    reversed <- !is.na(data$time) & !is.na(data$time2) & data$time > data$time2
    if (any(reversed)) {
      warning("Removed ", sum(reversed), " row(s) where `time` is later than ",
        "`time2`.", call. = FALSE)
    }
    data[!empty & !reversed, , drop = FALSE]
  },
  compute_group = function(data, scales, band = FALSE, level = 0.95,
                           conf.type = "log", trans = "identity",
                           survfit.args = list()) {
    survival_steps(
      interval_surv(data$time, data$time2),
      band, level, conf.type, trans, survfit.args
    )
  }
)

# Without any interval, this is right-censored data. survfit() would still use the
# iterative method and count one individual too many (survival 3.8-6), which makes
# the curve, its confidence limits and the number at risk slightly wrong. The same happens if the only other
# observations are left-censored before all others. survfit() takes these as events at
# `time2`, so they can be treated as such here.
# Reported: https://github.com/therneau/survival/issues/378
interval_surv <- function(time, time2) {
  left <- is.na(time)
  right <- is.na(time2)
  exact <- !left & !right & time == time2
  first <- !left | (time2 <= min(time[right], Inf) & time2 < min(time[exact], Inf))
  if (all(left | right | exact) && all(first)) {
    return(Surv(ifelse(left, time2, time), !right))
  }
  Surv(time, time2, type = "interval2")
}

check_params <- function(params) {
  level <- params$level
  if (!is.null(level) &&
    !(is.numeric(level) && length(level) == 1 && level > 0 && level < 1)) {
    stop("`level` must be a single number between 0 and 1.", call. = FALSE)
  }
  if (!is.null(params$trans)) survival_trans(params$trans)
  params
}

# Returns 0 = censored, 1 = event. Needs the data of all groups: a group in which
# everyone is censored looks like a group of events if 1/2 coding is not known.
recode_status <- function(status) {
  if (is.logical(status)) return(as.numeric(status))
  values <- unique(status[!is.na(status)])
  if (is.numeric(status) && all(values %in% c(0, 1))) return(status)
  if (is.numeric(status) && all(values %in% c(1, 2))) return(status - 1)

  shown <- paste(utils::head(sort(values), 5), collapse = ", ")
  stop("`status` must be 0/1, 1/2 or FALSE/TRUE (censored/event).\n",
    "It is ", class(status)[1], " with the values: ", shown,
    if (length(values) > 5) ", ...", ".\n",
    "Add a column that states what counts as an event, for example ",
    "`event = status == 2`, and use `aes(status = event)`.", call. = FALSE)
}

# ggplot2 groups by all discrete variables, including a logical status. This would
# draw separate curves for TRUE and FALSE, so group again without status.
ungroup_status <- function(data) {
  discrete <- names(data)[vapply(data, function(x) {
    # Discrete positions have already been converted to numbers
    is.factor(x) || is.character(x) || is.logical(x) || inherits(x, "mapped_discrete")
  }, logical(1))]
  discrete <- setdiff(discrete, c("PANEL", "label", "group"))
  code <- function(columns) {
    if (length(columns) == 0) return(rep(-1L, nrow(data)))
    columns <- lapply(data[columns], function(x) {
      addNA(if (is.factor(x)) x else as.vector(x))
    })
    as.integer(interaction(columns, drop = TRUE, lex.order = TRUE))
  }
  # Only replace the automatic groups, not a group set by the user
  pairs <- unique(data.frame(automatic = code(discrete), group = data$group))
  if (!anyDuplicated(pairs$automatic) && !anyDuplicated(pairs$group)) {
    data$group <- code(setdiff(discrete, "status"))
  }
  data
}

survival_trans <- function(trans) {
  if (is.function(trans)) return(trans)
  known <- list(
    identity = function(s) s,
    event = function(s) 1 - s,
    cumhaz = function(s) -log(s),
    cloglog = function(s) log(-log(s))
  )
  if (!is.character(trans) || length(trans) != 1 || !trans %in% names(known)) {
    stop("`trans` must be a function or one of ",
      paste0('"', names(known), '"', collapse = ", "), ".", call. = FALSE)
  }
  known[[trans]]
}

survival_steps <- function(surv, band, level, conf.type, trans, survfit.args) {
  args <- list(
    formula = surv ~ 1, se.fit = band, conf.int = level, conf.type = conf.type
  )
  args[names(survfit.args)] <- survfit.args
  # survfit0() adds the starting point, where survival is 1
  fit <- survfit0(do.call(survfit, args))
  f <- survival_trans(trans)

  out <- data.frame(
    time = fit$time, survival = f(fit$surv), n.risk = fit$n.risk,
    n.event = fit$n.event, n.censor = fit$n.censor,
    # The default mapping needs these columns even without a band
    lower = NA_real_, upper = NA_real_
  )
  if (band) {
    # Decreasing transformations swap the limits
    limits <- cbind(f(fit$lower), f(fit$upper))
    out$lower <- carry_forward(pmin(limits[, 1], limits[, 2]), is.na)
    out$upper <- carry_forward(pmax(limits[, 1], limits[, 2]), is.na)
  }

  # Some transformations are infinite at S = 1 or S = 0. Start the curve at the
  # first finite value, and extend the last finite value to the end.
  first <- which(is.finite(out$survival))[1]
  if (is.na(first)) return(out[0, ])
  out <- out[first:nrow(out), ]
  out$survival <- carry_forward(out$survival, function(x) !is.finite(x))
  out
}

carry_forward <- function(x, missing) {
  for (i in seq_along(x)[-1]) if (missing(x[i])) x[i] <- x[i - 1]
  x
}
