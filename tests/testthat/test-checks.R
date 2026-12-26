long <- data.frame(
  id = c(1, 1, 1, 2, 2, 3, 3, 3), time = c(1, 2, 3, 1, 2, 1, 2, 3),
  status = c(0, 0, 1, 0, 1, 0, 0, 0)
)
one <- data.frame(id = 1:4, time = c(3, 2, 3, 4), status = c(1, 1, 0, 1), g = c("u", "v", "u", "v"))
km_id <- function(data, ...) {
  ggplot(data, aes(time = time, status = status, id = id, ...)) + geom_km()
}

test_that("repeated individuals are an error, for any type of id", {
  expect_error(ggplotGrob(km_id(long)), "one row per individual.*1, 2, 3")
  expect_error(ggplotGrob(km_id(transform(long, id = letters[id]))), "a, b, c")
  expect_error(ggplotGrob(km_id(transform(long, id = factor(id)))), "one row per individual")
  expect_error(
    ggplotGrob(ggplot(long, aes(time = time, time2 = time, id = id)) + geom_icens()),
    "one row per individual"
  )
})

test_that("a valid id does not change the result", {
  for (id in list(1:4, letters[1:4], factor(1:4))) {
    d <- transform(one, id = id)
    for (mapping in list(aes(), aes(colour = g), aes(group = g))) {
      with_id <- ggplot(d, aes(time = time, status = status, id = id)) + mapping
      without <- ggplot(d, aes(time = time, status = status)) + mapping
      expect_no_warning(a <- layer_data(with_id + geom_km(band = TRUE)))
      expect_equal(a, layer_data(without + geom_km(band = TRUE)), ignore_attr = TRUE)
    }
    ic <- ggplot(d, aes(time = time, time2 = time, colour = g))
    expect_equal(
      layer_data(ic + aes(id = id) + geom_icens()), layer_data(ic + geom_icens()),
      ignore_attr = TRUE
    )
  }
})

test_that("an individual may occur in several curves or facets", {
  twice <- rbind(transform(one, g = "u"), transform(one, g = "v"))
  twice$id <- as.character(twice$id)
  expect_no_error(ggplotGrob(km_id(twice, colour = g)))
  expect_no_error(ggplotGrob(km_id(twice) + facet_wrap(~g)))
  expect_error(ggplotGrob(km_id(twice)), "one row per individual")
})

test_that("missing ids are not repeated individuals", {
  expect_no_error(ggplotGrob(km_id(transform(one, id = c(1, NA, NA, 2)))))
})

test_that("the Kaplan-Meier message is shown once, and only for geom_km()", {
  old <- options(ggsurvcurv.quiet = NULL)
  on.exit(options(old))
  shown$km <- NULL
  expect_no_message(geom_icens())
  expect_no_message(geom_surv(method = "turnbull"))
  expect_message(geom_surv(), "time of each event is known")
  expect_no_message(geom_km())
  shown$km <- NULL
  options(ggsurvcurv.quiet = TRUE)
  expect_no_message(geom_km())
})
