## load data
set.seed(1)
data(ExampleData.DeValues, envir = environment())
df <- ExampleData.DeValues$BT998[7:11,]
df.list <- list(df, df * c(runif(5, 0.9, 1.1), 1))

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(plot_DRTResults("error"),
               "'object' should be of class 'data.frame' or 'RLum.Results'")
  expect_error(plot_DRTResults(list("error")),
               "'object' should be of class 'data.frame' or 'RLum.Results'")
  expect_error(plot_DRTResults(iris[, 1, drop = FALSE]),
               "'object' should have 2 columns")
  expect_error(plot_DRTResults(data.frame(1:5, NA), na.rm = TRUE),
               "No valid data remains after removing NA values")
  expect_error(plot_DRTResults(df, preheat = c(200, 240, 240)),
               "'preheat' should have length equal to the number of De values")
  expect_error(plot_DRTResults(df, given.dose = "error"),
               "'given.dose' should be of class 'numeric', 'integer' or NULL")
  expect_error(plot_DRTResults(df, given.dose = numeric(0)),
               "'given.dose' cannot be an empty numeric")
  expect_error(plot_DRTResults(df, given.dose = NA_real_),
               "'given.dose' cannot contain NA values")
  expect_error(plot_DRTResults(df, given.dose = c(2800, 3000)),
               "'given.dose' should have length equal to the number of input")
  expect_error(plot_DRTResults(df, error.range = iris),
               "'error.range' should be a single non-negative value")
  expect_error(plot_DRTResults(df, preheat = iris),
               "'preheat' should be of class 'numeric', 'integer' or NULL")
  expect_warning(plot_DRTResults(df, boxplot = TRUE),
                 "'boxplot' requires a value in 'preheat', reset to FALSE")
  expect_error(plot_DRTResults(df, mtext = c("a", "b")),
               "'mtext' should be of class 'character' and have length 1")
  expect_error(plot_DRTResults(df, summary = 5),
               "'summary' should be of class 'character'")
  expect_error(plot_DRTResults(df, summary.pos = 5),
               "'summary.pos' should have length 2")
  expect_error(plot_DRTResults(df, summary.pos = list()),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_DRTResults(df, summary.pos = "error"),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_DRTResults(df, par.local = NA),
               "'par.local' should be a single logical value")
  expect_error(plot_DRTResults(df, na.rm = 2),
               "'na.rm' should be a single logical value")

  empty <- set_RLum("RLum.Results")
  expect_error(plot_DRTResults(empty),
               "'object' cannot be an empty RLum.Results")
  expect_error(plot_DRTResults(list()),
               "'object' cannot be an empty list")
  expect_error(plot_DRTResults(data.frame()),
               "'object' cannot be an empty data.frame")
  expect_error(plot_DRTResults(data.frame(NA, 1:4)),
                     "No valid records in 'object'")
  expect_error(plot_DRTResults(list(empty, empty)),
               "'object' should have 2 columns")
  obj <- set_RLum("RLum.Results", data = list(data = data.frame(1:10)))
  expect_error(plot_DRTResults(obj),
               "'object' should have 2 columns")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  expect_silent(plot_DRTResults(df))
  expect_silent(plot_DRTResults(df, preheat = c(200, 200, 200, 240, 240)))
  expect_silent(plot_DRTResults(df, preheat = c(200, 200, 200, 240, 240),
                                boxplot = FALSE, given.dose = 2800))
  expect_silent(plot_DRTResults(df, preheat = c(200, 200, 200, 240, 240),
                                boxplot = TRUE, given.dose = 2800,
                                summary = "mean", summary.pos = "sub"))
  expect_silent(plot_DRTResults(df.list, given.dose = c(2800, 2900)))
  expect_silent(plot_DRTResults(df.list, preheat = c(200, 200, 200, 240, 240),
                                boxplot = TRUE, summary.pos = "bottom"))

  ## more coverage
  expect_silent(plot_DRTResults(df[1, ], preheat = 200, boxplot = TRUE))
  expect_silent(plot_DRTResults(df[1, ], preheat = 200, boxplot = TRUE,
                                given.dose = 0,
                                summary.pos = "sub", col = 3))
  expect_silent(plot_DRTResults(df[1, ], boxplot = FALSE,
                                summary.pos = "sub", pch = 12, col = 1))
  expect_silent(plot_DRTResults(df, given.dose = 2800,
                                main = "Title", mtext = "Example data",
                                xlim = c(0, 6), ylim = c(0.8, 1.2),
                                xlab = "x", ylab = "y",
                                summary = "mean", summary.pos = c(0, 1.2),
                                legend = "legend", legend.pos = c(5, 1.2),
                                col = 2, cex = 1, pch = 2))
  expect_silent(plot_DRTResults(df, summary = "n", summary.pos = "sub"))
  expect_silent(plot_DRTResults(df, summary.pos = "bottomright",
                                legend.pos = "top"))
  expect_silent(plot_DRTResults(df, preheat = 1:5, na.rm = TRUE))

  ## RLum.Results object
  expect_silent(plot_DRTResults(calc_CommonDose(df, plot = FALSE,
                                                verbose = FALSE)))

  ## missing values
  df.na <- df
  df.na[2, 1] <- NA
  expect_silent(plot_DRTResults(df.na, preheat = c(200, 200, 200, 240, 240)))

  ## deprecated argument
  expect_error(plot_DRTResults(values = df, preheat = c(200, 200, 200, 240, 240)))
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("defaults",
                              plot_DRTResults(df))
  vdiffr::expect_doppelganger("given.dose",
                              plot_DRTResults(df, given.dose = 2800))
  vdiffr::expect_doppelganger("error.range",
                              plot_DRTResults(df, given.dose = 2800, error.range = 10))
  vdiffr::expect_doppelganger("cex col",
                              plot_DRTResults(df, cex = 2, col = 1:5))
  vdiffr::expect_doppelganger("summary sub",
                              plot_DRTResults(df, summary.pos = "sub",
                                              summary = c("n", "se.rel", "median",
                                                          "median.weighted")))
  vdiffr::expect_doppelganger("summary left",
                              plot_DRTResults(df, summary.pos = "left",
                                              summary = c("mean", "sd.abs")))
  vdiffr::expect_doppelganger("list sub",
                              plot_DRTResults(df.list,
                                              pt.cex = 1.5,
                                              summary.pos = "sub",
                                              summary = c("mean", "median")))
  vdiffr::expect_doppelganger("list bottomright",
                              plot_DRTResults(df.list,
                                              summary.pos = "bottomright",
                                              summary = c("n", "mean", "sd.abs")))
  vdiffr::expect_doppelganger("list size 2",
                              plot_DRTResults(list(df, df[1:2, ] * 1.1),
                                              summary = c("mean", "sd.rel")))
  vdiffr::expect_doppelganger("list ticks",
                              plot_DRTResults(list(df, rbind(df, df) * 1.05)))
  vdiffr::expect_doppelganger("errors NA",
                              plot_DRTResults(data.frame(1:5, NA)))
  vdiffr::expect_doppelganger("infinities",
                              plot_DRTResults(data.frame(c(1, Inf, 2, 3), Inf)))
  vdiffr::expect_doppelganger("issue 1804",
                              plot_DRTResults(df, preheat = c(10, 1, 1, 2, 2),
                                              boxplot = TRUE))
  vdiffr::expect_doppelganger("issue 1806",
                              plot_DRTResults(df, preheat = c(1, 1, 2, 2, 2),
                                              summary = "mean"))
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 769
  expect_silent(plot_DRTResults(list(df, df * 2), preheat = rep(200, 5),
                                boxplot = TRUE))

  ## issue 1184
  expect_silent(plot_DRTResults(list(df, df), given.dose = c(10, 10000)))
  expect_silent(plot_DRTResults(list(df, df), given.dose = c(10, 10000),
                                preheat = rep(200, 5)))

  ## issue 1522
  expect_silent(plot_DRTResults(list(data.frame(5, 1), data.frame(2, 3))))
  expect_silent(plot_DRTResults(list(data.frame(de = 5, err = 1),
                                     data.frame(de = 2, err = 3, other = 4))))

  ## issue 1869
  expect_silent(plot_DRTResults(df, mtext = NA_character_))
  expect_silent(plot_DRTResults(df, summary = "mean", summary.pos = "sub",
                                mtext = NA_character_))
})
