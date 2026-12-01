## load example data
data(ExampleData.DeValues, envir = environment())

test_that("Test certain input scenarios", {
  testthat::skip_on_cran()

  temp_RLum <- set_RLum(class = "RLum.Results",
                        data = list(data = ExampleData.DeValues$BT998))
  expect_type(calc_Statistics(temp_RLum), "list")

  df <- ExampleData.DeValues$BT998
  df[, 2] <- NULL
  expect_warning(calc_Statistics(df),
                 "All errors are NA or zero, weighted statistics will match")

  df <- ExampleData.DeValues$BT998
  df[,2] <- 0
  expect_warning(calc_Statistics(df),
                 "All errors are NA or zero, weighted statistics will match")

  df <- ExampleData.DeValues$BT998
  expect_silent(calc_Statistics(df, weight.calc = "inverse_std"))
})

test_that("input validation", {
  testthat::skip_on_cran()

  df <- ExampleData.DeValues$BT998

  expect_error(calc_Statistics(data = matrix(0,2)),
               "[calc_Statistics()] 'data' should be of class 'RLum.Results' or 'data.frame'",
               fixed = TRUE)
  expect_error(calc_Statistics(data.frame()),
               "'data' cannot be an empty data.frame")
  expect_error(calc_Statistics(data.frame(a = NA)),
               "'data' contains only NA values")
  expect_error(calc_Statistics(data.frame(a = 1:10, b = NA)),
               "'data' contains only NA values")
  expect_error(calc_Statistics(iris[, 4:5]),
               "'data' should only contain numerical values")
  expect_error(calc_Statistics(data = df, weight.calc = "error"),
               "'weight.calc' should be one of 'inverse_var', 'inverse_std'")
  expect_error(calc_Statistics(df, digits = 2.4),
               "'digits' should be a single positive integer value")
  expect_error(calc_Statistics(df, n.MCM = "error"),
               "'n.MCM' should be a single positive integer value")
  expect_error(calc_Statistics(df, na.rm = iris),
               "'na.rm' should be a single logical value")

  ## deprecated names
  expect_warning(calc_Statistics(df, weight.calc = "reciprocal"),
                 "was deprecated in v1.3.0, use 'weight.calc = \"inverse_std\"")
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  snapshot.tolerance <- 1.5e-6

  expect_snapshot_plain(calc_Statistics(
      ExampleData.DeValues$BT998, n.MCM = 1000),
      tolerance = snapshot.tolerance)

  expect_snapshot_plain(calc_Statistics(
      ExampleData.DeValues$BT998, n.MCM = 1000, digits = 2),
      tolerance = snapshot.tolerance)

  expect_snapshot_plain(calc_Statistics(data.frame(1:10, 0:9)),
                        tolerance = snapshot.tolerance)
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 1700
  obj <- set_RLum("RLum.Results", data = list(data = data.frame(1:10)))
  expect_warning(calc_Statistics(obj),
                 "All errors are NA or zero, weighted statistics will match")
  obj@data$data <- cbind(obj@data$data, 1, NA_real_)
  expect_silent(calc_Statistics(obj))
})
