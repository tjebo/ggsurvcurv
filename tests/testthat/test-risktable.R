d <- transform(survival::lung, sex = factor(sex), dead = status == 2)
base <- ggplot(d, aes(time = time, status = status, colour = sex, y = sex))
labels <- function(p) as.integer(layer_grob(p)[[1]]$label)
expected <- function(times, data = d) {
  as.integer(summary(survfit(Surv(time, status) ~ sex, data), times = times, extend = TRUE)$n.risk)
}

test_that("numbers match survfit() at the breaks of the axis", {
  expect_equal(labels(base + geom_risktable()), expected(seq(0, 1000, 250)))
  at <- c(0, 5, 11, 12, 310, 883, 1000) # includes event times
  expect_equal(
    labels(base + geom_risktable() + scale_x_continuous(breaks = at)), expected(at)
  )
})

test_that("limits, zooming and transformations do not change the numbers", {
  at <- c(0, 250, 500)
  expect_no_warning(
    limited <- labels(base + geom_risktable() + scale_x_continuous(limits = c(0, 500), breaks = at))
  )
  expect_equal(limited, expected(at))
  zoomed <- base + geom_risktable() + scale_x_continuous(breaks = at) +
    coord_cartesian(xlim = c(0, 500))
  expect_equal(labels(zoomed), expected(at))
  at <- c(11, 60, 310)
  logged <- base + geom_risktable() + scale_x_log10(breaks = at)
  expect_equal(suppressWarnings(labels(logged)), expected(at))
  root <- base + geom_risktable() + scale_x_sqrt(breaks = at)
  expect_equal(labels(root), expected(at))
})

test_that("curve and table have the same x range", {
  range <- function(p) ggplot_build(p)$layout$panel_params[[1]]$x.range
  curve <- ggplot(d, aes(time = time, status = status, colour = sex)) + geom_km()
  expect_equal(range(base + geom_risktable()), range(curve))
})

test_that("one group needs no y, and several groups do", {
  one <- ggplot(d, aes(time = time, status = status)) + geom_risktable()
  expect_equal(labels(one)[1], nrow(d))
  expect_equal(labels(ggplot(d, aes(time = time)) + geom_risktable())[1], nrow(d))
  expect_error(
    ggplotGrob(ggplot(d, aes(time = time, colour = sex)) + geom_risktable()), "Map the groups to `y`"
  )
  expect_error(
    ggplotGrob(ggplot(d, aes(time = time, y = ph.ecog)) + geom_risktable()), "factor or text"
  )
})

test_that("logical and missing status are treated as in geom_km()", {
  p <- ggplot(d, aes(time = time, status = dead, y = sex)) + geom_risktable()
  expect_equal(labels(p), expected(seq(0, 1000, 250)))
  miss <- d
  miss$status[1:3] <- NA
  p <- ggplot(miss, aes(time = time, status = status, y = sex)) + geom_risktable()
  expect_warning(n <- labels(p), "Removed 3 rows")
  expect_equal(n, expected(seq(0, 1000, 250), miss))
})

test_that("facets are counted separately", {
  p <- ggplot(d, aes(time = time)) + geom_risktable() + facet_wrap(~sex)
  first <- vapply(layer_grob(p), function(g) as.integer(g$label[1]), 1L)
  expect_equal(unname(first), as.integer(table(d$sex)))
})

test_that("interval-censored data give the estimated number at risk", {
  iv <- data.frame(
    l = c(1, 2, 3, NA, 5, 6, 2, 7, 4, 8), r = c(3, 4, NA, 2, 7, NA, 2, 9, 6, NA)
  )
  at <- c(0, 2, 2.4, 3, 5, 8, 9)
  fit <- survfit(Surv(l, r, type = "interval2") ~ 1, iv)
  p <- ggplot(iv, aes(time = l, time2 = r)) + geom_risktable() +
    scale_x_continuous(breaks = at, limits = c(0, 9))
  expect_equal(labels(p), round(summary(fit, times = at, extend = TRUE)$n.risk))
  expect_equal(ggplot_build(p)$plot$labels$title, "Estimated number at risk")

  range <- function(p) ggplot_build(p)$layout$panel_params[[1]]$x.range
  q <- ggplot(iv, aes(time = l, time2 = r))
  expect_equal(range(q + geom_risktable()), range(q + geom_icens()))

  # Exact event times: the same as the count
  exact <- transform(d, end = ifelse(status == 2, time, NA))
  a <- ggplot(exact, aes(time = time, time2 = end, y = sex)) + geom_risktable()
  expect_equal(labels(a), expected(seq(0, 1000, 250)))
})

test_that("nobody is counted twice, whatever the type of censoring", {
  first <- function(l, r) {
    labels(ggplot(data.frame(l = l, r = r), aes(time = l, time2 = r)) + geom_risktable())[1]
  }
  expect_equal(first(1:5, 1:5), 5)
  expect_equal(first(1:5, c(1, 2, NA, 4, NA)), 5)
  expect_equal(first(1:5, c(1, 2, NA, 4, 6)), 5)
  expect_equal(first(c(NA, 2:5), c(1, 2, NA, 4, NA)), 5)
  expect_equal(first(1:5, rep(NA, 5)), 5)
})

test_that("time is required", {
  expect_error(ggplotGrob(ggplot(d, aes(status = status)) + geom_risktable()), "time")
})

test_that("the theme is applied by default and can be changed", {
  blank <- function(p) inherits(p$theme$panel.grid, "element_blank")
  expect_true(blank(base + geom_risktable()))
  expect_false(blank(base + geom_risktable(theme = NULL)))
  p <- base + geom_risktable() + theme(panel.grid = element_line()) + labs(title = "x")
  expect_false(blank(p))
  expect_equal(ggplot_build(p)$plot$labels$title, "x")
  expect_equal(ggplot_build(base + geom_risktable())$plot$labels$title, "Number at risk")
  expect_null(ggplot_build(base + geom_risktable(title = NULL))$plot$labels$title)
})
