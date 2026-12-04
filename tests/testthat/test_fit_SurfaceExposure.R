## load data
data("ExampleData.SurfaceExposure", envir = environment())
d1 <- ExampleData.SurfaceExposure$sample_1
d2 <- ExampleData.SurfaceExposure$sample_2
d3 <- ExampleData.SurfaceExposure$set_1
d4 <- ExampleData.SurfaceExposure$set_2

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(fit_SurfaceExposure("test"),
               "'data' should be of class 'data.frame'")
  expect_error(fit_SurfaceExposure(list()),
               "'data' cannot be an empty list")
  expect_error(fit_SurfaceExposure(data.frame()),
               "'data' cannot be an empty data.frame")
  expect_error(fit_SurfaceExposure(matrix(0)),
               "'data' should have at least two columns")
  expect_error(fit_SurfaceExposure(matrix()),
               "'data' should only contain numerical values")
  expect_error(fit_SurfaceExposure(iris[, 3:5]),
               "'data' should only contain numerical values")
  expect_error(fit_SurfaceExposure(data.frame(NA, 1:5)),
               "'data' should only contain numerical values")
  expect_error(fit_SurfaceExposure(list(set_RLum("RLum.Data.Curve"))),
               "All elements of 'data' should be of class 'data.frame'")
  expect_error(fit_SurfaceExposure(d3),
               "'age' must be of the same length")
  expect_error(fit_SurfaceExposure(d4, age = 1e4),
               "'age' must be of the same length")
  expect_error(fit_SurfaceExposure(d1, age = 1e4, mu = numeric()),
               "'mu' cannot be an empty numeric")
  expect_error(fit_SurfaceExposure(list(d1), age = 1e4, mu = numeric()),
               "'mu' cannot be an empty numeric")
  expect_error(fit_SurfaceExposure(d4, age = rep(1e4, 5), mu = c(0.8, 0.9)),
               "'mu' must either be of the same length or of length 1")
  expect_error(fit_SurfaceExposure(d1, age = 1e4, plot = NA),
               "'plot' should be a single logical value")
  expect_error(fit_SurfaceExposure(data.frame(NA_real_, 1:5)),
               "After NA removal, nothing is left from the data set")
  expect_error(expect_warning(fit_SurfaceExposure(data.frame(1:5, Inf)),
                              "Inf values found in 'data', replaced by NA"),
               "After NA removal, nothing is left from the data set")
  expect_error(fit_SurfaceExposure(data = d1, sigmaphi = 5e-10, mu = 0.9,
                                   verbose = NULL),
               "'verbose' should be a single logical value")
  SW({
  expect_message(fit_SurfaceExposure(rbind(d1, NA), mu = 0.9),
                 "\\[fit\\_SurfaceExposure\\(\\)\\] NA values in 'data' were removed")
  })
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  snapshot.tolerance <- 1.5e-6

  expect_snapshot_RLum(fit_SurfaceExposure(data = d1, sigmaphi = 5e-10, mu = 0.9,
                                           plot = TRUE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  expect_snapshot_RLum(fit_SurfaceExposure(data = d1, sigmaphi = 5e-10, mu = 0.9,
                                           weights = TRUE,
                                           plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  expect_snapshot_RLum(fit_SurfaceExposure(data = data.table(d2), age = 1e4,
                                           sigmaphi = 5e-10, Ddot = 2.5, D0 = 40,
                                           plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  ## issue 1872
  expect_snapshot_RLum(fit_SurfaceExposure(list(d1, d2), age = c(1e3, 1e4),
                                           plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)
})

test_that("check values from example 3", {
  testthat::skip_on_cran()

  fit <- fit_SurfaceExposure(data = d3, age = c(1e3, 1e4, 1e5, 1e6), sigmaphi = 5e-10,
                             plot = FALSE, verbose = FALSE)

  expect_equal(is(fit), c("RLum.Results", "RLum"))
  expect_equal(nrow(fit$summary), 4)
  expect_equal(length(fit), 5)
  expect_equal(is(fit$fit), "nls")

  expect_equal(round(unique(fit$summary$mu), 3), 0.901)
  expect_equal(round(unique(fit$summary$mu_error), 3), 0.002)

  ## multiple mus given
  expect_s4_class(fit_SurfaceExposure(data = d3, age = c(1e3, 1e4, 1e5, 1e6),
                                      mu = 0.1 * 7:10, verbose = FALSE),
                  "RLum.Results")

  SW({
  ## all paramers specified, nothing to fit
  expect_message(fit_SurfaceExposure(data = d3, age = c(1e3, 1e4, 1e5, 1e6),
                                     mu = 0.1 * 7:10, sigmaphi = 5e-10),
                 "Error: Unable to fit the data")
  })
})

test_that("check values from example 4", {
  testthat::skip_on_cran()

  fit <- fit_SurfaceExposure(data = d4, age = c(1e2, 1e3, 1e4, 1e5, 1e6), sigmaphi = 5e-10,
                           Ddot = 1.0, D0 = 40,
                           plot = FALSE, verbose = FALSE)

  expect_equal(is(fit), c("RLum.Results", "RLum"))
  expect_equal(nrow(fit$summary), 5)
  expect_equal(length(fit), 5)
  expect_equal(is(fit$fit), "nls")

  expect_equal(round(unique(fit$summary$mu), 3), 0.899)
  expect_equal(round(unique(fit$summary$mu_error), 3), 0.002)
})

#### WARNINGS & FAILURES
test_that("not enough parameters provided", {
  testthat::skip_on_cran()

  SW({
  expect_message(
    fit_SurfaceExposure(data = d1, plot = FALSE, verbose = TRUE),
    "Unable to fit the data"
  )
  expect_equal(
    is(fit_SurfaceExposure(data = d2, plot = FALSE, verbose = FALSE)$fit),
    "simpleError"
  )
  expect_warning(
    fit_SurfaceExposure(data = d4, age = c(1e2, 1e3, 1e4, 1e5, 1e6), sigmaphi = 5e-10,
                        Ddot = 1.0, D0 = 40, weights = TRUE,
                        plot = TRUE, coord_flip = TRUE, verbose = TRUE),
    "is not supported when"
  )

  expect_message(res <- fit_SurfaceExposure(list(d1, d1), age = c(NA, 1e4),
                                            sigmaphi = NA, mu = NA,
                                            log = "y", plot = TRUE),
                 "Original error from minpack.lm::nlsLM(): Missing value or",
                 fixed = TRUE)
  expect_message(fit_SurfaceExposure(res),
                 "Original error from minpack.lm::nlsLM(): singular gradient",
                 fixed = TRUE)
  expect_message(fit_SurfaceExposure(as.matrix(d1), log = "y"),
                 "Original error from minpack.lm::nlsLM(): singular gradient",
                 fixed = TRUE)
  })
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("single",
                              fit_SurfaceExposure(d1, mu = 0.9,
                                                  age = 12000, sigmaphi = 5e-10))

  vdiffr::expect_doppelganger("multiple",
                              fit_SurfaceExposure(d3, mu = 0.1 * 7:10,
                                                  age = c(1e3, 1e4, 1e5, 1e6)))
  })
})
