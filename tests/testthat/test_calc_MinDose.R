## load data
data(ExampleData.DeValues, envir = environment())
temp <- calc_MinDose(data = ExampleData.DeValues$CA1,
                     sigmab = 0.1,
                     verbose = FALSE,
                     plot = FALSE)

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(calc_MinDose(),
               "'data' should be of class 'data.frame' or 'RLum.Results'")
  expect_error(calc_MinDose("test"),
               "'data' should be of class 'data.frame' or 'RLum.Results'")
  expect_error(calc_MinDose(data.frame()),
               "'data' cannot be an empty data.frame")
  expect_error(calc_MinDose(iris[, 1, drop = FALSE]),
               "'data' should have 2 columns")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1),
               "'sigmab' should be a single positive value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 2),
               "'sigmab' should be expressed as a ratio")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 2, log = FALSE),
               "'sigmab' should be expressed as a ratio (e.g. 0.2 for 20 %) also if",
               fixed = TRUE)
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 1, init.values = 1:4),
               "'init.values' should be of class 'list' or NULL")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            init.values = list(1, 2, 3)),
               "Please provide named values for all model parameters in 'init.values'")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            init.values = list(p0 = 0, p1 = 1, p2 = 2, mu = 3)),
               "Missing parameters: gamma, sigma")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            init.values = list(gamma = -1, sigma = 2, p0 = 3, mu = 0)),
               "'init.values$gamma' should be a single positive value",
               fixed = TRUE)
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            init.values = list(gamma = 1, sigma = 2, p0 = 3, mu = 0)),
               "'init.values$mu' should be a single positive value",
               fixed = TRUE)
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1, par = "error"),
               "'par' should be a single positive integer value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1, par = 2),
               "'par' can only be set to 3 or 4")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1, level = 0),
               "'level' should be a single positive value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            invert = "error"),
               "'invert' should be a single logical value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            verbose = "error"),
               "'verbose' should be a single logical value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            debug = "error"),
               "'debug' should be a single logical value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            sigmab.sd = c(0.01, 0.02)),
               "'sigmab.sd' should be a single positive value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            bootstrap = TRUE, bs.M = -1),
               "'bs.M' should be a single positive integer value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            bootstrap = TRUE, bs.N = -1),
               "'bs.N' should be a single non-negative integer value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            bootstrap = TRUE, bs.h = -1),
               "'bs.h' should be a single positive value")
  expect_error(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                            cores = -1),
               "'cores' should be a single positive integer value")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  SW({
  ## bootstrap
  expect_message(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                              bootstrap = TRUE, bs.M = 10, bs.N = 5, bs.h = 5,
                              sigmab.sd = 0.04, debug = TRUE, log = FALSE,
                              multicore = TRUE, cores = 2),
                 "Applying the model to all replicates using 2 cores")
  })

  ## RLum.Results object
  calc_MinDose(temp, sigmab = 0.1, verbose = FALSE, log = FALSE, par = 4,
               init.values = list(gamma = 54, sigma = 1, p0 = 0.01, mu = 70))

  ## disable second-level bootstrapping
  calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1, verbose = FALSE,
                            bootstrap = TRUE, bs.M = 20, bs.N = 0)

  ## missing values
  data.na <- ExampleData.DeValues$CA1
  data.na[1, 1] <- NA
  expect_message(calc_MinDose(data.na, sigmab = 0.1, verbose = FALSE),
                 "Input data contained NA/NaN values, which were removed")
  expect_message(expect_error(
      calc_MinDose(data.frame(data.na[, 1], NA)),
      "After NA removal, nothing is left from the data set"),
      "Input data contained NA/NaN values, which were removed")

  ## no converging fit
  skip_on_os("windows")
  SW({
  expect_error(calc_MinDose(ExampleData.DeValues$CA1 / 100, sigmab = 0.1,
                            par = 4, gamma.lower = 2,
                            bootstrap = TRUE, bs.M = 10, bs.N = 5),
               "Couldn't find a converging fit for the profile log-likelihood")
  })

  ## more coverage
  SW({
  expect_warning(calc_MinDose(ExampleData.DeValues$CA1 / 100, sigmab = 0.1,
                              par = 4, gamma.lower = 4, log.output = TRUE,
                              bootstrap = TRUE, bs.M = 10, bs.N = 5, bs.h=100),
                 "Gamma is larger than mu, consider running the model with new")
  expect_warning(calc_MinDose(ExampleData.DeValues$CA1[1:9, ], sigmab = 0.8,
                             bootstrap = TRUE, bs.M = 5, bs.N = 5, bs.h = 5,
                             debug = TRUE, log = FALSE),
                 "Not enough bootstrap replicates for loess fitting")
  })
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  ## speed up the coverage runs
  testthat::skip_on_covr()

  snapshot.tolerance <- 6.5e-5 # TODO(mcol): reset to 1.5e-6 for R4.7

  expect_snapshot_RLum(temp,
                       tolerance = snapshot.tolerance)
  SW({
  expect_snapshot_RLum(calc_MinDose(data = ExampleData.DeValues$CA1 / 100,
                                    sigmab = 0.2, gamma.upper = 4, par = 4,
                                    log.output = TRUE, plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)
  expect_snapshot_RLum(calc_MinDose(data = ExampleData.DeValues$CA1,
                                    sigmab = 0.0103, log = FALSE,
                                    plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  ## bootstrap = TRUE
  suppressWarnings( # Not enough bootstrap replicates for loess fitting
  expect_snapshot_RLum(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                                    bootstrap = TRUE, bs.M = 10, bs.N = 5,
                                    plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)
  )
  expect_snapshot_RLum(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.2,
                                    invert = TRUE, bootstrap = TRUE,
                                    bs.M = 20, bs.N = 5, bs.h = 10,
                                    plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)
  expect_snapshot_RLum(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.09,
                                    bootstrap = TRUE, log = FALSE, par = 4,
                                    bs.M = 20, bs.N = 5, bs.h = 10,
                                    plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)
  })
})

test_that("output snapshot tests", {
  testthat::skip_on_cran()

  ## speed up the coverage runs
  testthat::skip_on_covr()

  set.seed(1)
  SW({
  expect_snapshot_output(res <- calc_MinDose(ExampleData.DeValues$CA1,
                                             sigmab = 0.1))
  expect_snapshot_output(res <- calc_MinDose(ExampleData.DeValues$CA1,
                                             sigmab = 0.1, invert = TRUE))
  expect_snapshot_output(res <- calc_MinDose(data = ExampleData.DeValues$CA1 / 100,
                                             sigmab = 0.2, gamma.upper = 4, par = 4,
                                             log.output = TRUE, plot = FALSE))
  expect_snapshot_output(res <- calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.2,
                                             init.values = list(mu = 30, p0 = 0.01,
                                                                sigma = 0.5, gamma = 30),
                                             log = TRUE, plot = FALSE))
  })
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  set.seed(1)
  SW({
  vdiffr::expect_doppelganger("default",
                              calc_MinDose(ExampleData.DeValues$CA1,
                                           sigmab = 0.1))
  vdiffr::expect_doppelganger("invert",
                              calc_MinDose(ExampleData.DeValues$CA1,
                                           sigmab = 0.1,
                                           invert = TRUE))
  vdiffr::expect_doppelganger("small sigmab",
                              calc_MinDose(ExampleData.DeValues$CA1,
                                           sigmab = 0.009))
  vdiffr::expect_doppelganger("classic bootstrap",
                              calc_MinDose(ExampleData.DeValues$CA1,
                                           sigmab = 0.1, bootstrap = TRUE,
                                           bs.M = 10, bs.N = 0))
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 898
  expect_silent(calc_MinDose(ExampleData.DeValues$CA1,
                             sigmab = 0.009, invert = TRUE,
                             verbose = FALSE, plot = FALSE))

  ## issue 900
  expect_warning(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                              bootstrap = TRUE, bs.M = 1,
                              verbose = FALSE, plot = FALSE))

  ## issue 1332
  ## the seed was picked to get the smallest number of warnings and messages;
  ## this test relies on not using SW() to do its job
  set.seed(9)
  expect_warning(expect_warning(expect_message(
      calc_MinDose(data = data.frame(De = c(rnorm(4) + 5, -1),
                                     De_Err = rnorm(5) + 1),
                   sigmab = 1, log = TRUE, bootstrap = TRUE,
                   bs.M = 10, bs.N = 5, bs.h = 2, verbose = FALSE),
      "Unable to plot the likelihood profile for: p0"),
      "De values must be positive with 'log = TRUE', 1 non-positive values set to NA"),
      "Not enough bootstrap replicates for loess fitting, try increasing `bs.M`")

  ## issue 1355
  expect_warning(calc_MinDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                              bootstrap = TRUE, bs.M = 10, bs.N = 1,
                              verbose = FALSE, plot = FALSE))

  ## issue 1659
  expect_silent(calc_MinDose(cbind(ExampleData.DeValues$CA1, NA),
                             sigmab = 0.1, verbose = FALSE))
})
