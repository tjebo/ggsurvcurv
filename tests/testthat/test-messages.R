test_that("messages are shown once per session and can be turned off", {
  old <- options(ggsurvcurv.quiet = NULL)
  on.exit(options(old))
  rm(list = ls(shown), envir = shown)

  expect_message(geom_icens(), "one row per individual")
  expect_no_message(geom_surv(method = "turnbull"))
  expect_message(geom_surv(), "exact event times")
  expect_no_message(geom_km())

  rm(list = ls(shown), envir = shown)
  options(ggsurvcurv.quiet = TRUE)
  expect_no_message(geom_km())
})
