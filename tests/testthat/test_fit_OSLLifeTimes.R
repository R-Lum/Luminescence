## load data
data(ExampleData.TR_OSL, envir = environment())
temp_mat <- get_RLum(ExampleData.TR_OSL)[1:200, ]
temp_list <- list(ExampleData.TR_OSL, ExampleData.TR_OSL)
temp_analysis <- set_RLum("RLum.Analysis", records = temp_list)

test_that("input validation", {
  testthat::skip_on_cran()

  expect_warning(expect_null(fit_OSLLifeTimes("error")),
                 "'object' should be of class 'RLum.Data.Curve', 'data.frame'")
  expect_error(fit_OSLLifeTimes(data.frame()),
               "'object' cannot be an empty data.frame")
  expect_error(fit_OSLLifeTimes(set_RLum("RLum.Analysis")),
               "'object' cannot be an empty RLum.Analysis")
  expect_error(fit_OSLLifeTimes(matrix(NA, 0, 3)),
               "'object' cannot be an empty matrix")
  expect_error(fit_OSLLifeTimes(set_RLum("RLum.Data.Curve")),
               "'object' cannot be an empty RLum.Data.Curve")
  expect_error(fit_OSLLifeTimes(matrix()),
               "'object' should have at least two columns")
  expect_error(fit_OSLLifeTimes(matrix(letters, 13, 2)),
               "'object' should only contain numerical values")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, tp = numeric()),
               "'tp' should be a single non-negative value")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, n.components = -1),
               "'n.components' should be a single positive integer value")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, signal_range = FALSE),
               "'signal_range' should be of class 'integer' or 'numeric'")
  expect_warning(expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, signal_range = NaN),
                              "'signal_range' cannot be an empty numeric"),
                 "'signal_range' contains missing values, removed")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, signal_range = numeric()),
               "'signal_range' should be of class 'integer' or 'numeric' and")
  expect_error(fit_OSLLifeTimes(temp_mat, signal_range = 150:200),
               "'signal_range' should be of class 'integer' or 'numeric' and have length 1 or 2")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, plot = NA),
               "'plot' should be a single logical value")
  expect_error(fit_OSLLifeTimes(ExampleData.TR_OSL, verbose = NA),
               "'verbose' should be a single logical value")

  expect_message(expect_null(fit_OSLLifeTimes(temp_mat[1:3, ])),
                 "For 1 components the dataset must have at least 5 signal points")
  expect_message(fit_OSLLifeTimes(temp_mat, n.components = 1,
                                  signal_range = c(1, 3), verbose = FALSE),
                 "For 1 components the dataset must have at least 5 signal points")
  expect_message(fit_OSLLifeTimes(temp_mat, n.components = 2,
                                  signal_range = c(1, 6), verbose = FALSE),
                 "For 2 components the dataset must have at least 7 signal points")

  expect_warning(fit_OSLLifeTimes(temp_mat, n.components = 1,
                                  signal_range = -1, verbose = FALSE),
                 "'signal_range' accepts only positive values")
  expect_warning(fit_OSLLifeTimes(temp_mat, n.components = 1,
                                  signal_range = c(1, 300), verbose = FALSE),
                 "The last element of 'signal_range' exceeds the number of channels")
  expect_warning(fit_OSLLifeTimes(temp_mat, n.components = 1,
                                  signal_range = 300, verbose = FALSE),
                 "The first element of 'signal_range' exceeds the last element"
                )

  temp <- temp_mat
  temp[100, 2] <- NA
  expect_warning(fit_OSLLifeTimes(temp, n.components = 1, verbose = FALSE),
                 "NA values detected and removed from dataset")

  temp[100:110, 2] <- 0
  expect_warning(fit_OSLLifeTimes(temp, n.components = 1, verbose = FALSE),
                 "The dataset contains 0, a value of 0.1 has been added")

  expect_warning(fit_OSLLifeTimes(ExampleData.TR_OSL,
                                  method_control = list(seed = 1,
                                                        DEoptim.itermax = 15,
                                                        nlsLM.lower = FALSE),
                                  plot = FALSE,
                                  verbose = FALSE,
                                  n.components = 1),
                 "At least one parameter is negative")

  expect_error(fit_OSLLifeTimes(data.frame(ED = c(rep(0, 4), 10),
                                           ED_Error = rnorm(5) + 1),
                                verbose = FALSE),
               "Failed to optimize the function, check the input data")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  empty <- set_RLum(class = "RLum.Analysis")
  expect_message(expect_null(fit_OSLLifeTimes(list(empty))),
                 "Nothing was merged as the object list was found to be empty")
  expect_message(expect_null(fit_OSLLifeTimes(list(empty), spurious_arg = 1:3)),
                 "Nothing was merged as the object list was found to be empty")
  expect_message(expect_output(fit_OSLLifeTimes(list(set_RLum("RLum.Data.Curve",
                                                              data = as.matrix(iris[, 1:2])))),
                               "recordType 'NA' not supported for input object"),
                 "Nothing was merged as the object list was found to be empty")

  ## RLum.Analysis
  expect_s4_class(object = fit_OSLLifeTimes(
    object = temp_analysis,
    verbose = FALSE,
    plot = FALSE,
    method_control = list(DEoptim.itermax = 25),
    n.components = 1), class = "RLum.Results")
  expect_s4_class(fit_OSLLifeTimes(
    object = list(temp_analysis),
    verbose = FALSE,
    plot = FALSE,
    method_control = list(seed = 1, weights = FALSE,
                          DEoptim.itermax = 25,
                          nlsLM.upper = FALSE, nlsLM.lower = FALSE),
    n.components = 1), class = "RLum.Results")

  SW({
  expect_message(fit_OSLLifeTimes(temp_mat[1:10, ]),
                 "The fitting was not successful, consider trying again")
  })

  expect_warning(fit_OSLLifeTimes(
    object = ExampleData.TR_OSL,
    plot = FALSE,
    verbose = FALSE,
    method_control = list(seed = 100, DEoptim.itermax = 15),
    n.components = 1),
    "Fitting failed: singular gradient matrix at initial parameter estimates")
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  snapshot.tolerance <- 1.5e-6

  ## Test different inputs
  ##simple run
  SW({
  expect_snapshot_RLum(fit_OSLLifeTimes(
    object = ExampleData.TR_OSL,
    plot = FALSE,
    method_control = list(DEoptim.itermax = 15),
    n.components = 1),
    expect_snapshot_output = TRUE,
    tolerance = snapshot.tolerance)

  ##simple list
  expect_snapshot_RLum(fit_OSLLifeTimes(
    object = temp_list,
    log = "x",
    method_control = list(DEoptim.itermax = 25),
    n.components = 1),
    expect_snapshot_output = TRUE,
    tolerance = snapshot.tolerance)
  })

  ## simple data.frame
  SW({
  expect_snapshot_RLum(fit_OSLLifeTimes(
    object = as.data.frame(temp_mat),
    method_control = list(seed = 1, weights = FALSE,
                          DEoptim.itermax = 50),
    signal.range = 3,
    verbose = TRUE,
    plot = FALSE,
    n.components = NULL),
    expect_snapshot_output = TRUE,
    tolerance = snapshot.tolerance)
  })

  ## more coverage
  expect_snapshot_RLum(fit_OSLLifeTimes(
      object = temp_mat[125:130, ],
      verbose = FALSE,
      plot = FALSE),
      tolerance = 1.5e-5)
  expect_snapshot_RLum(fit_OSLLifeTimes(
      temp_mat,
      n.components = 1,
      signal_range = c(1, 150),
      verbose = FALSE,
      plot = TRUE),
      tolerance = 1.5e-5)
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  set.seed(1)

  SW({
  vdiffr::expect_doppelganger("1 comp",
                              fit_OSLLifeTimes(
                                  object = ExampleData.TR_OSL,
                                  method_control = list(DEoptim.itermax = 15),
                                  n.components = 1))

  expect_warning(expect_warning(
      vdiffr::expect_doppelganger("log xy",
                                  fit_OSLLifeTimes(
                                      object = temp_mat,
                                      verbose = FALSE,
                                      plot = TRUE,
                                      plot_simple = TRUE,
                                      log = list("xy"),
                                      lty = 1,
                                      col = 1,
                                      n.components = 1)),
      "log-scale requires x-values > 0, set min xlim to 0.01"),
      "log-scale requires y-values > 0, set min ylim to 1.69e+10",
      fixed = TRUE)
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 1514
  expect_s4_class(fit_OSLLifeTimes(temp_analysis, select = NULL,
                                   n.components = 1,
                                   verbose = FALSE, plot = FALSE),
                  "RLum.Results")
  expect_s4_class(fit_OSLLifeTimes(temp_analysis, select = iris[0, ],
                                   n.components = 1,
                                   verbose = FALSE, plot = FALSE),
                  "RLum.Results")
})
