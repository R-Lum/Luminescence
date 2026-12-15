## load data
data(ExampleData.CW_OSL_Curve, envir = environment())
data(ExampleData.XSYG, envir = environment())
sar <- OSL.SARMeasurement$Sequence.Object

test_that("input validation", {
  testthat::skip_on_cran()

  obj <- ExampleData.CW_OSL_Curve
  expect_error(calc_FastRatio("error"),
               "'object' should be of class 'RLum.Analysis', 'RLum.Results'")
  expect_error(calc_FastRatio(iris[0, ]),
               "'object' cannot be an empty data.frame")
  expect_error(calc_FastRatio(matrix(nrow = 1, ncol = 0)),
               "'object' cannot be an empty matrix")
  expect_error(calc_FastRatio(matrix()),
               "'object' should have at least two columns")
  expect_error(calc_FastRatio(iris[, 4:5]),
               "'object' should only contain numerical values")
  expect_error(calc_FastRatio(data.frame(NA, 1:4, 1:4)),
               "'object' should only contain numerical values")

  expect_error(calc_FastRatio(obj, stimulation.power = iris),
               "'stimulation.power' should be a single positive value")
  expect_error(calc_FastRatio(obj, wavelength = iris),
               "'wavelength' should be a single positive value")

  expect_error(calc_FastRatio(obj, Ch_L1 = NULL),
               "'Ch_L1' should be a single positive integer value")
  expect_error(calc_FastRatio(obj, Ch_L1 = 0),
               "'Ch_L1' should be a single positive integer value")
  expect_error(calc_FastRatio(obj, Ch_L1 = c(1, 2)),
               "'Ch_L1' should be a single positive integer value")

  expect_error(calc_FastRatio(obj, Ch_L2 = 0),
               "'Ch_L2' should be a single positive integer value")
  expect_error(calc_FastRatio(obj, Ch_L2 = c(1, 2)),
               "'Ch_L2' should be a single positive integer value")

  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve,
                              Ch_L3 = 50),
               "'Ch_L3' should be of class 'integer', 'numeric' or NULL and have length 2")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve,
                              Ch_L3 = c(40, 50, 60)),
               "'Ch_L3' should be of class 'integer', 'numeric' or NULL and have length 2")
  expect_error(calc_FastRatio(obj, Ch_L3 = list(4, 5)),
               "'Ch_L3' should be of class 'integer', 'numeric' or NULL")
  expect_error(calc_FastRatio(obj, Ch_L3 = c(0, 2)),
               "'Ch_L3[1]' should be a single positive integer value",
               fixed = TRUE)
  expect_error(calc_FastRatio(obj, Ch_L3 = c(5, 2)),
               "'Ch_L3[2]' must be greater than or equal to 'Ch_L3[1]'",
               fixed = TRUE)
  expect_error(calc_FastRatio(obj, Ch_L3 = c(5, 1001)),
               "Value in 'Ch_L3' (5, 1001) exceeds number of available channels",
               fixed = TRUE)

  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, wavelength=0),
               "'wavelength' should be a single positive value")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, sigmaF= 0),
               "'sigmaF' should be a single positive value")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, sigmaM= 0),
               "'sigmaM' should be a single positive value")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, x = -12),
               "'x' should be a single positive value")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, x2 = -12),
               "'x2' should be a single positive value")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, dead.channels = TRUE),
               "'dead.channels' should be of class 'integer' or 'numeric' and")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, dead.channels = 1),
               "'dead.channels' should be of class 'integer' or 'numeric' and have length 2")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, dead.channels = c(-1, 1)),
               "All elements of 'dead.channels' should be non-negative")
  expect_error(calc_FastRatio(data.frame(1:4, NA)),
               "After NA removal, nothing is left from the data set")
  expect_error(expect_warning(calc_FastRatio(data.frame(1:4, Inf)),
                              "Inf values found in 'object', replaced by NA"),
               "After NA removal, nothing is left from the data set")
  expect_error(calc_FastRatio(ExampleData.CW_OSL_Curve, verbose = NA),
               "'verbose' should be a single logical value")

  expect_warning(expect_null(calc_FastRatio(ExampleData.CW_OSL_Curve,
                                            Ch_L2 = 1)),
                 "Calculated time/channel for L2 is too small (0, 1)",
                 fixed = TRUE)
  expect_warning(expect_null(calc_FastRatio(ExampleData.CW_OSL_Curve,
                                            Ch_L2 = 2000)),
                 "The calculated channel for L2 (2000) exceeds the number",
                 fixed = TRUE)
})

test_that("check functionality", {
  testthat::skip_on_cran()

  snapshot.tolerance <- 1.5e-6

  expect_snapshot_RLum(temp <- calc_FastRatio(ExampleData.CW_OSL_Curve,
                                              plot = FALSE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  ## fitCW.sigma and fitCW.curve
  expect_snapshot_RLum(calc_FastRatio(ExampleData.CW_OSL_Curve, plot = FALSE,
                                      fitCW.sigma = TRUE, fitCW.curve = TRUE),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  ## Ch_L3 values equal to the last channel
  expect_snapshot_RLum(calc_FastRatio(ExampleData.CW_OSL_Curve, plot = FALSE,
                                      Ch_L3 = c(1000, 1000)),
                       expect_snapshot_output = TRUE,
                       tolerance = snapshot.tolerance)

  SW({
  ## NA values
  expect_warning(calc_FastRatio(data.frame(1:4, c(1:3, NA))),
                 "L3 counts (3) should be less than L2 counts (3), check your",
                 fixed = TRUE)

  ## RLum.Analysis object
  calc_FastRatio(sar)

  expect_warning(calc_FastRatio(get_RLum(TL.Spectrum)),
                 "L3 counts (565.9) should be less than L2 counts (562.5)",
                 fixed = TRUE)

  ## RLum.Results object
  calc_FastRatio(temp)
  })

  ## RLum.Data.Curve object
  curve <- set_RLum("RLum.Data.Curve", data = as.matrix(ExampleData.CW_OSL_Curve))
  expect_s4_class(calc_FastRatio(curve, plot = FALSE, verbose = FALSE),
                  "RLum.Results")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("defaults",
                              calc_FastRatio(ExampleData.CW_OSL_Curve))
  vdiffr::expect_doppelganger("dead channels",
                              calc_FastRatio(sar[[1]],
                                             dead_channels = c(200, 250)))
  })
})

test_that("regression tests", {

  ## issue 471 --------------------------------------------------------------

  expect_s4_class(suppressWarnings(
      calc_FastRatio(ExampleData.CW_OSL_Curve[1:3, ], verbose = FALSE)),
      "RLum.Results")

  expect_s4_class(suppressWarnings(
      calc_FastRatio(ExampleData.CW_OSL_Curve[1:5, ], verbose = FALSE)),
      "RLum.Results")

  SW({
  expect_message(expect_s4_class(
      calc_FastRatio(ExampleData.CW_OSL_Curve, fitCW.sigma=TRUE,
                     n.components.max = 0),
      "RLum.Results"),
      "Error: Fitting failed, please call 'fit_CWCurve()' manually",
      fixed = TRUE)

  set.seed(1)
  expect_message(expect_s4_class(
      calc_FastRatio(ExampleData.CW_OSL_Curve[sample(50), ],
                     fitCW.sigma = TRUE),
      "RLum.Results"),
      "Error: Fitting failed, please call 'fit_CWCurve()' manually",
      fixed = TRUE)
  })

  ## issue 932
  expect_warning(expect_null(calc_FastRatio(matrix(rnorm(5), 1, 5))),
                 "Calculated time/channel for L2 is too small")

  ## issue 1808
  expect_warning(calc_FastRatio(iris, verbose = FALSE),
                 "L3 counts (3.8) should be less than L2 counts (3)",
                 fixed = TRUE)
})
