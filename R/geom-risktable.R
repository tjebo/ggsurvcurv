#' Number at risk
#'
#' `geom_risktable()` writes the number of individuals still at risk at each break of
#' the x axis, with one row per group. It makes a separate plot that you place below
#' the survival curve, for example with the patchwork package.
#'
#' The number at risk at time t is the number of individuals whose event or
#' censoring time is t or later. For interval-censored data, it is an estimate, see
#' below. The numbers follow the breaks of the axis, and the limits of the axis do not
#' change them.
#'
#' `geom_risktable()` also adds a title and [theme_risktable()], which makes the plot
#' look like a table. Themes and labels
#' that you add *after* `geom_risktable()` take precedence. A complete theme such as
#' [ggplot2::theme_bw()] replaces the table look, so add it before.
#'
#' @section Combining it with the curve:
#' The curve and the table are two ordinary plots. The numbers are only below the
#' right times if both have the same x axis. With patchwork, `&` applies a scale to
#' both plots, see the examples.
#'
#' @section Aesthetics:
#' For right-censored data, as in [geom_km()]:
#' * `time` (required): time of the event or of censoring.
#' * `status`: not needed to count, but if it is mapped, individuals with a missing
#'   status are left out.
#'
#' For interval-censored data, as in [geom_icens()]:
#' * `time` and `time2` (both required): the last time before and the first time after
#'   the event.
#'
#' For both:
#' * `y`: the groups, as a factor or text. Can be left out if there is only one group.
#'
#' Optional: `colour`, `size`, `family`, `fontface`, `alpha` and the other aesthetics of
#' [ggplot2::geom_text()].
#'
#' @section Interval-censored data:
#' For right-censored data, the number at risk is a count. For interval-censored data,
#' it can only be estimated: if an event happened between month 3 and month 9, it is not
#' known if this individual was still at risk in month 6. Turnbull's estimator divides
#' such individuals among the possible times, which gives the expected number at risk.
#' It is rounded to whole numbers, and the title is "Estimated number at risk".
#'
#' The estimate comes from the same model as the curve, so it is not independent
#' information. If all event times are exact, it is the same as the count.
#'
#' @inheritSection geom_surv One row per individual
#'
#' @inheritParams ggplot2::layer
#' @param ... Other arguments passed on to [ggplot2::layer()], such as `size = 3`.
#' @param title Title of the table, or `NULL` for no title. By default, "Number at risk",
#'   or "Estimated number at risk" for interval-censored data.
#' @param theme The theme of the table, or `NULL` to keep the theme of the plot.
#' @param na.rm If `FALSE`, missing values are removed with a warning. If `TRUE`,
#'   they are removed silently.
#' @return `geom_risktable()` returns an object that can be added to a plot.
#'   `theme_risktable()` returns a theme.
#' @export
#' @examplesIf requireNamespace("patchwork", quietly = TRUE)
#' library(ggplot2)
#' library(patchwork)
#'
#' lung <- survival::lung
#' lung$sex <- factor(lung$sex, labels = c("Male", "Female"))
#'
#' p <- ggplot(lung, aes(time = time, status = status, colour = sex))
#' curve <- p + geom_km()
#' # limits = rev puts the groups in the same order as in the legend
#' table <- p + geom_risktable(aes(y = sex)) + scale_y_discrete(limits = rev)
#'
#' curve / table + plot_layout(heights = c(5, 1))
#'
#' # & applies the breaks to both plots, and the numbers follow
#' curve / table + plot_layout(heights = c(5, 1)) &
#'   scale_x_continuous(breaks = seq(0, 1000, 100))
#'
#' # Interval-censored data: estimated numbers
#' visits <- data.frame(
#'   last_without = c(0, 3, 3, 6, 6, 9, 9, 12, 12, 15),
#'   first_with = c(3, 6, 9, 9, 12, 12, NA, 15, NA, NA)
#' )
#' q <- ggplot(visits, aes(time = last_without, time2 = first_with))
#' (q + geom_icens()) / (q + geom_risktable()) + plot_layout(heights = c(5, 1))
#'
#' # Change the appearance
#' table + theme(axis.text.y = element_text(face = "bold")) + labs(title = "At risk")
geom_risktable <- function(mapping = NULL, data = NULL, ...,
                           title = waiver(), theme = theme_risktable(),
                           na.rm = FALSE, show.legend = FALSE,
                           inherit.aes = TRUE) {
  inform_assumptions(km = FALSE)
  layer <- layer(
    geom = GeomRisktable, stat = StatRisktable, mapping = mapping, data = data,
    position = "identity", show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
  structure(
    list(layer = layer, title = title, theme = theme),
    class = "ggsurvcurv_risktable"
  )
}

# The title depends on the aesthetics, which may come from the plot
#' @export
ggplot_add.ggsurvcurv_risktable <- function(object, plot, ...) {
  title <- object$title
  if (inherits(title, "waiver")) {
    mapped <- names(object$layer$mapping)
    if (object$layer$inherit.aes) mapped <- c(mapped, names(plot$mapping))
    title <- if ("time2" %in% mapped) "Estimated number at risk" else "Number at risk"
  }
  plot + object$layer + (if (!is.null(title)) labs(title = title)) + object$theme
}

#' @rdname geom_risktable
#' @export
theme_risktable <- function() {
  # Not a complete theme, so that fonts and sizes match those of the curve
  theme(
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    plot.title = element_text(size = rel(1)),
    legend.position = "none"
  )
}

#' @rdname ggsurvcurv-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatRisktable <- ggproto("StatRisktable", Stat,
  # Checked in setup_data(), because a missing time is allowed if there is time2
  aesthetics = function(self) {
    c(ggproto_parent(Stat, self)$aesthetics(), "time", "status", "time2")
  },
  dropped_aes = c("time", "status", "time2"),
  default_aes = aes(x = after_stat(time), y = after_stat(row)),
  setup_data = function(data, params) {
    if (is.null(data$time)) {
      stop("geom_risktable() requires the missing aesthetic: time", call. = FALSE)
    }
    if (is.logical(data$status)) data <- ungroup_status(data)
    if (!is.null(data$time2)) {
      data <- StatIcens$setup_data(data, params)
    } else {
      if (!is.null(data$status)) data$status <- recode_status(data$status)
      data <- remove_missing(data, isTRUE(params$na.rm), c("time", "status"),
        name = "geom_risktable", finite = TRUE)
    }

    # One group per row of the table, or numbers would be printed on top of each other
    rows <- unique(data[intersect(c("PANEL", "group", "y"), names(data))])
    if (is.null(data$y)) rows$y <- rep(1, nrow(rows))
    if (anyDuplicated(rows[c("PANEL", "y")])) {
      stop("Map the groups to `y`, for example `geom_risktable(aes(y = sex))`.",
        call. = FALSE)
    }
    if (anyDuplicated(rows[c("PANEL", "group")])) {
      stop("`y` must be a factor or text, for example `aes(y = factor(sex))`.",
        call. = FALSE)
    }
    data
  },
  compute_group = function(data, scales) {
    surv <- if (is.null(data$time2)) {
      Surv(data$time) # events and censored count alike
    } else {
      interval_surv(data$time, data$time2)
    }
    # survfit0() adds time 0, where the curve starts
    fit <- survfit0(survfit(surv ~ 1, se.fit = FALSE))
    out <- data.frame(time = fit$time, n.risk = fit$n.risk, row = "All")
    if (!is.null(data$y)) out$y <- data$y[1]
    out
  }
)

#' @rdname ggsurvcurv-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomRisktable <- ggproto("GeomRisktable", GeomText,
  required_aes = c("x", "y"),
  # Limits of the axis turn later times into NA in x, but they are needed for the
  # numbers before. Keep them, and use the original time.
  handle_na = function(data, params) data,
  draw_panel = function(data, panel_params, coord) {
    x <- panel_params$x
    breaks <- x$get_breaks()
    breaks <- breaks[is.finite(breaks)]
    if (length(breaks) == 0) return(zeroGrob())
    transformation <- x$scale$trans
    times <- if (is.null(transformation)) breaks else transformation$inverse(breaks)

    cells <- lapply(split(data, data$group), function(d) {
      out <- d[rep(1, length(breaks)), , drop = FALSE]
      out$x <- breaks
      out$label <- number_at_risk(d$time, d$n.risk, times)
      out
    })
    GeomText$draw_panel(do.call(rbind, cells), panel_params, coord)
  }
)

# The number at risk changes after each time of the fit, and is 0 after the last one
number_at_risk <- function(time, n.risk, at) {
  # Tolerance, because transformed axes return breaks with rounding errors
  at <- at - abs(at) * sqrt(.Machine$double.eps)
  vapply(at, function(t) {
    if (any(time >= t)) round(n.risk[time == min(time[time >= t])][1]) else 0
  }, numeric(1))
}
