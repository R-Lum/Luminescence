## load data
data(ExampleData.DeValues, envir = environment())
df <- ExampleData.DeValues$CA1

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(plot_Histogram("error"),
               "'data' should be of class 'data.frame' or 'RLum.Results'")
  expect_error(plot_Histogram(iris[0, ]),
               "'data' cannot be an empty data.frame")
  expect_error(plot_Histogram(data.frame()),
               "'data' cannot be an empty data.frame")
  expect_error(plot_Histogram(data.frame(a = letters)),
               "'data' should only contain numerical values")
  expect_error(expect_message(plot_Histogram(data.frame(NA_real_, 1:10)),
                              "10 NA values excluded"),
               "After NA removal, nothing is left from the data set")
  expect_error(plot_Histogram(set_RLum("RLum.Results")),
               "'data' cannot be an empty RLum.Results")
  expect_error(plot_Histogram(df, mtext = numeric()),
               "'mtext' should be of class 'character' and have length 1")
  expect_error(plot_Histogram(df, summary = 5),
               "'summary' should be of class 'character'")
  expect_error(plot_Histogram(df, summary.pos = 5),
               "'summary.pos' should have length 2")
  expect_error(plot_Histogram(df, summary.pos = list()),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_Histogram(df, summary.pos = "error"),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_Histogram(df, colour = "black"),
               "'colour' should be of class 'character' and have length 4")
  expect_error(plot_Histogram(df, ylim = c(0, 1)),
               "'ylim' should be of class 'numeric' and have length 4")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  expect_silent(plot_Histogram(df))
  expect_silent(plot_Histogram(df, normal_curve = TRUE))

  ## more coverage
  expect_silent(plot_Histogram(df, main = "Title", xlab = "x", ylab = "y",
                               xlim = c(0, 120), ylim = c(0, 0.1, 0, 0.1),
                               pch = 1, breaks = "Sturges",
                               normal_curve = TRUE,
                               summary.pos = c(20, 0.017),
                               summary = c("n", "mean", "mean.weighted",
                                           "median", "sd.rel")))

  ## interactive
  expect_s3_class(plot_Histogram(df, interactive = TRUE,
                                 normal_curve = TRUE, se = TRUE),
                  "plotly")

  ## missing values
  df.na <- df
  df.na[10, 1] <- NA
  expect_message(plot_Histogram(set_RLum("RLum.Results", data = list(df.na)),
                                summary.pos = "bottom"),
                 "1 NA value excluded")
  df.na[20, 1] <- NA
  expect_message(plot_Histogram(df.na),
                 "2 NA values excluded")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("Histogram normal",
                              plot_Histogram(df, normal_curve = TRUE))
  vdiffr::expect_doppelganger("Histogram summary sub",
                              plot_Histogram(df, summary.pos = "sub",
                                             summary = c("n", "se.rel", "kurtosis")))
  vdiffr::expect_doppelganger("Histogram summary left",
                              plot_Histogram(df, summary.pos = "left",
                                             summary = c("mean", "skewness",
                                                         "median.weighted")))
  vdiffr::expect_doppelganger("normal_curve summary center",
                              plot_Histogram(df, summary.pos = "center",
                                             normal_curve = TRUE,
                                             pt.cex = 2,
                                             summary = c("mean", "skewness",
                                                         "median.weighted")))
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 744
  expect_silent(plot_Histogram(df[, 1, drop = FALSE]))
  expect_silent(plot_Histogram(cbind(df[, 1, drop = FALSE], NA)))

  ## issue 1700
  obj <- set_RLum("RLum.Results", data = list(data = data.frame(1:10)))
  expect_silent(plot_Histogram(obj))

  ## issue 1869
  expect_silent(plot_Histogram(df, mtext = NA_character_))
})
