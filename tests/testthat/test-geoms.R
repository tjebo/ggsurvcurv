lung <- survival::lung
km <- ggplot(lung, aes(time = time, status = status))

visits <- data.frame(
  l = c(1, 2, 3, NA, 5, 6, 2, 7, 4, 8),
  r = c(3, 4, NA, 2, 7, NA, 2, 9, 6, NA)
)
ic <- ggplot(visits, aes(time = l, time2 = r))

n_grobs <- function(p) length(layer_grob(p)[[1]]$children)

test_that("geom_km() matches survfit(), including the band", {
  fit <- survfit0(survfit(Surv(time, status) ~ 1, lung, conf.int = 0.9))
  d <- layer_data(km + geom_km(band = TRUE, level = 0.9))
  expect_equal(d$x, fit$time)
  expect_equal(d$y, fit$surv)
  expect_equal(d$ymin[!is.na(fit$lower)], fit$lower[!is.na(fit$lower)])
  expect_equal(d$ymax[!is.na(fit$upper)], fit$upper[!is.na(fit$upper)])
})

test_that("geom_icens() matches survfit() for all types of censoring", {
  fit <- survfit0(survfit(Surv(l, r, type = "interval2") ~ 1, visits))
  d <- layer_data(ic + geom_icens(band = TRUE))
  expect_equal(d$x, fit$time)
  expect_equal(d$y, fit$surv)
  expect_equal(d$ymin, fit$lower)
  expect_equal(d$ymax, fit$upper)

  infinite <- transform(visits, l = ifelse(is.na(l), -Inf, l), r = ifelse(is.na(r), Inf, r))
  expect_equal(layer_data(ggplot(infinite, ic$mapping) + geom_icens(band = TRUE)), d)
})

test_that("geom_icens() equals geom_km() without interval censoring", {
  # Interval data are fitted iteratively, so the results agree approximately.
  # survfit() uses a robust variance for interval data unless told otherwise
  d <- transform(lung, end = ifelse(status == 2, time, NA))
  a <- layer_data(ggplot(d, aes(time = time, time2 = end)) +
    geom_icens(band = TRUE, survfit.args = list(robust = FALSE)))
  b <- layer_data(km + geom_km(band = TRUE))
  expect_equal(a[c("x", "y", "ymin", "ymax")], b[c("x", "y", "ymin", "ymax")],
    tolerance = 1e-3)
})

test_that("band and ticks are optional and draw no warnings", {
  for (p in list(km + geom_km(), ic + geom_icens())) {
    expect_no_warning(ggplotGrob(p))
    expect_equal(n_grobs(p), 1)
  }
  for (p in list(
    km + geom_km(band = TRUE, ticks = TRUE),
    ic + geom_icens(band = TRUE, ticks = TRUE)
  )) {
    expect_no_warning(ggplotGrob(p))
    expect_equal(n_grobs(p), 3)
  }
  expect_equal(n_grobs(km + geom_km(band = TRUE)), 2)
  expect_equal(n_grobs(km + geom_km(ticks = TRUE)), 2)
})

test_that("every group is drawn, with all bands below the curves", {
  p <- km + aes(colour = factor(sex)) + geom_km(band = TRUE, ticks = TRUE)
  drawn <- vapply(layer_grob(p)[[1]]$children, function(g) class(g)[1], "")
  expect_equal(unname(drawn), c("gTree", "gTree", "polyline", "polyline", "points"))
  visits$g <- rep(c("a", "b"), 5)
  expect_equal(n_grobs(ggplot(visits, ic$mapping) + aes(colour = g) + geom_icens()), 2)
})

test_that("ticks mark the right-censored observations", {
  d <- layer_data(ic + geom_icens(ticks = TRUE))
  expect_equal(d$x[d$n.censor > 0], c(3, 6, 8))
})

test_that("each estimate holds until the next time", {
  s <- stairstep(data.frame(x = c(0, 1, 3), y = c(1, 0.5, 0.2)))
  expect_equal(s$x, c(0, 1, 1, 3, 3))
  expect_equal(s$y, c(1, 1, 0.5, 0.5, 0.2))
})

test_that("transformations are applied and the limits stay ordered", {
  s <- layer_data(km + geom_km())$y
  expect_equal(layer_data(km + geom_km(trans = "event"))$y, 1 - s)
  expect_equal(layer_data(km + geom_km(trans = "cumhaz"))$y, -log(s))
  expect_equal(layer_data(km + geom_km(trans = "cloglog"))$y, log(-log(s[s < 1])))
  expect_equal(layer_data(km + geom_km(trans = sqrt))$y, sqrt(s))
  expect_equal(layer_data(ic + geom_icens(trans = "event"))$y, 1 - layer_data(ic + geom_icens())$y)
  for (trans in c("identity", "event", "cumhaz", "cloglog")) {
    p <- km + geom_km(trans = trans, band = TRUE, ticks = TRUE)
    d <- layer_data(p)
    expect_true(all(is.finite(d$y)))
    expect_true(all(d$ymin <= d$y & d$y <= d$ymax))
    expect_no_warning(ggplotGrob(p))
  }
})

test_that("a curve reaching zero stays finite on the cumulative hazard scale", {
  d <- data.frame(time = 1:3, status = 1)
  y <- layer_data(ggplot(d, aes(time = time, status = status)) + geom_km(trans = "cumhaz"))$y
  expect_equal(y, -log(c(1, 2 / 3, 1 / 3, 1 / 3)))
})

test_that("status coding is shared by all groups", {
  d <- data.frame(time = 1:6, status = c(1, 1, 1, 2, 2, 1), g = rep(c("a", "b"), each = 3))
  out <- layer_data(ggplot(d, aes(time = time, status = status, colour = g)) + geom_km())
  expect_equal(out$y[out$group == 1], rep(1, 4))
  expect_equal(recode_status(c(2, 2)), c(1, 1))
  expect_equal(recode_status(c(0, 1, NA)), c(0, 1, NA))
  for (bad in list(0:2, c(0, 2), c("0", "1"), factor(0:1))) {
    expect_error(recode_status(bad), "must be 0/1, 1/2 or FALSE/TRUE")
  }
  expect_error(recode_status(0:2), "integer with the values: 0, 1, 2")
})

test_that("problems in the input are reported", {
  expect_error(ggplotGrob(ggplot(visits, aes(time = l)) + geom_icens()), "time2")
  bad <- rbind(visits, data.frame(l = c(5, NA), r = c(4, NA)))
  expect_warning(expect_warning(layer_data(ggplot(bad, ic$mapping) + geom_icens()), "later"), "missing")
  expect_error(ggplotGrob(km + geom_km(trans = "nope")), "trans")
  expect_error(ggplotGrob(km + geom_km(level = 95)), "level")
})

test_that("arguments reach survfit() and small groups work", {
  d <- layer_data(km + geom_km(survfit.args = list(start.time = 100)))
  expect_equal(d$x[1], 100)
  one <- ggplot(data.frame(time = 5, status = 0), aes(time = time, status = status))
  expect_no_warning(ggplotGrob(one + geom_km(band = TRUE, ticks = TRUE)))
})

test_that("geom_surv() gives the same result as the specific geoms", {
  expect_equal(layer_data(km + geom_surv()), layer_data(km + geom_km()))
  expect_equal(
    layer_data(km + geom_surv(method = "km", band = TRUE, trans = "event")),
    layer_data(km + geom_km(band = TRUE, trans = "event"))
  )
  expect_equal(
    layer_data(ic + geom_surv(method = "turnbull", band = TRUE)),
    layer_data(ic + geom_icens(band = TRUE))
  )
  p <- km + geom_surv(band = TRUE, ticks = TRUE, linewidth = 2)
  expect_equal(n_grobs(p), 3)
  expect_equal(unique(layer_data(p)$linewidth), 2)
  expect_error(geom_surv(method = "cox"), "should be one of")
  expect_error(ggplotGrob(ic + geom_surv()), "status")
})

test_that("a logical status gives the same curves as a numeric one", {
  d <- transform(lung, sex = factor(sex), dead = status == 2)
  d$ecog <- factor(d$ph.ecog) # has a missing value
  same <- function(mapping, extra = NULL) {
    a <- ggplot(d, aes(time = time, status = dead)) + mapping + geom_km(band = TRUE) + extra
    b <- ggplot(d, aes(time = time, status = status)) + mapping + geom_km(band = TRUE) + extra
    expect_no_warning(a <- layer_data(a))
    expect_equal(a, layer_data(b), ignore_attr = TRUE)
  }
  same(aes())
  same(aes(colour = sex))
  same(aes(group = sex))
  same(aes(colour = factor(sex, levels = c("2", "1"))))
  same(aes(group = ph.ecog))
  same(aes(colour = sex, linetype = ecog))
  same(aes(), facet_wrap(~sex))

  all_censored <- ggplot(data.frame(t = 1:3, s = FALSE), aes(time = t, status = s))
  expect_equal(layer_data(all_censored + geom_km())$y, rep(1, 4))
  d$dead[1] <- NA
  expect_warning(
    x <- layer_data(ggplot(d, aes(time = time, status = dead)) + geom_km()), "Removed 1 row"
  )
  expect_equal(unique(x$group), -1)
})
