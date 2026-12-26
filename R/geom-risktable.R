#' Number at risk
#'
#' `geom_risktable()` writes the number of individuals still at risk at each break of
#' the x axis, with one row per group. It makes a separate plot that you place below
#' the survival curve, for example with the patchwork package.
#'
#' The number at risk at time t is the number of individuals whose event or
#' censoring time is t or later. It is counted when the plot is drawn, so it follows
#' the breaks of the axis. Limits of the axis do not change the numbers.
#'
#' `geom_risktable()` returns a list with the layer, a title, and
#' [theme_risktable()], which makes the plot look like a table. Themes and labels
#' that you add *after* `geom_risktable()` take precedence. A complete theme such as
#' [ggplot2::theme_bw()] replaces the table look, so add it before.
#'
#' @section Combining it with the curve:
#' The curve and the table are two ordinary plots. The numbers are only below the
#' right times if both have the same x axis. With patchwork, `&` applies a scale to
#' both plots, see the examples.
#'
#' @section Aesthetics:
#' * `time` (required): time of the event or of censoring.
#' * `y`: the groups, as a factor or text. Can be left out if there is only one group.
#' * `status`: not needed to count, but if it is mapped, individuals with a missing
#'   status are left out, as in [geom_km()].
#'
#' Optional: `colour`, `size`, `family`, `fontface`, `alpha` and the other aesthetics of
#' [ggplot2::geom_text()].
#'
#' @section Interval-censored data:
#' The number at risk is not defined for interval-censored data, because it is not
#' known who already had the event at a given time. Mapping `time2` is an error.
#'
#' @inheritSection geom_surv One row per individual
#'
#' @inheritParams ggplot2::layer
#' @param ... Other arguments passed on to [ggplot2::layer()], such as `size = 3`.
#' @param title Title of the table, or `NULL` for no title.
#' @param theme The theme of the table, or `NULL` to keep the theme of the plot.
#' @param na.rm If `FALSE`, missing values are removed with a warning. If `TRUE`,
#'   they are removed silently.
#' @return `geom_risktable()` returns a list that can be added to a plot.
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
#' # Change the appearance
#' table + theme(axis.text.y = element_text(face = "bold")) + labs(title = "At risk")
geom_risktable <- function(mapping = NULL, data = NULL, ...,
                           title = "Number at risk", theme = theme_risktable(),
                           na.rm = FALSE, show.legend = FALSE,
                           inherit.aes = TRUE) {
  inform_assumptions(km = FALSE)
  list(
    layer(
      geom = GeomRisktable, stat = StatRisktable, mapping = mapping, data = data,
      position = "identity", show.legend = show.legend, inherit.aes = inherit.aes,
      params = list(na.rm = na.rm, ...)
    ),
    if (!is.null(title)) labs(title = title),
    theme
  )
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
  required_aes = "time",
  non_missing_aes = "status",
  dropped_aes = c("time", "status"),
  default_aes = aes(x = after_stat(time), y = after_stat(row)),
  aesthetics = function(self) {
    c(ggproto_parent(Stat, self)$aesthetics(), "status", "time2")
  },
  setup_data = function(data, params) {
    if (!is.null(data$time2)) {
      stop("The number at risk is not defined for interval-censored data (`time2`).",
        call. = FALSE)
    }
    if (!is.null(data$status)) {
      if (is.logical(data$status)) data <- ungroup_status(data)
      data$status <- recode_status(data$status)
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
    # The curve starts at 0, so the axis of the table has to include it as well
    out <- data.frame(
      time = c(min(0, data$time), data$time),
      individual = c(FALSE, rep(TRUE, nrow(data))),
      row = "All"
    )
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
  # Limits of the axis turn later times into NA in x, but these individuals are
  # still at risk before. Keep them, and count with the original time.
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
      out$label <- number_at_risk(d$time[d$individual], times)
      out
    })
    GeomText$draw_panel(do.call(rbind, cells), panel_params, coord)
  }
)

number_at_risk <- function(time, at) {
  # Tolerance, because transformed axes return breaks with rounding errors
  at <- at - abs(at) * sqrt(.Machine$double.eps)
  vapply(at, function(t) sum(time >= t), integer(1))
}
