## load data
data(ExampleData.DeValues, envir = environment())

set.seed(12310)
x <- rnorm(30, 5, 0.5)
y <- x * runif(30, 0.05, 0.10)
df <- data.frame(x, y)

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(plot_RadialPlot("error"),
               "All elements of 'data' should be of class 'data.frame' or")
  expect_error(plot_RadialPlot(list()),
               "'data' cannot be an empty list")
  expect_error(plot_RadialPlot(df[, 1]),
               "All elements of 'data' should be of class 'data.frame' or")
  expect_error(plot_RadialPlot(df[0, ]),
               "'data' cannot be an empty data.frame")
  expect_error(plot_RadialPlot(list(df[0, ])),
               "'data[[1]]' cannot be an empty data.frame",
               fixed = TRUE)
  expect_error(plot_RadialPlot(data.frame(NA_real_, 1:5)),
               "After NA removal, nothing is left from data set 1")
  expect_error(plot_RadialPlot(data.frame(1, 3)),
               "At least two data points are required")
  expect_error(plot_RadialPlot(data.frame(NA, 1:5)),
               "'data' should only contain numerical values")
  expect_error(plot_RadialPlot(iris[, 4:5]),
               "'data' should only contain numerical values",
               fixed = TRUE)
  expect_error(expect_warning(plot_RadialPlot(data.frame(1:3, Inf)),
                              "3 Inf values removed from data set"),
               "After NA removal, nothing is left from data set 1")
  expect_error(expect_warning(plot_RadialPlot(data.frame(1:3, c(Inf, 3, Inf))),
                              "2 Inf values removed from data set"),
               "At least two data points are required")
  expect_error(plot_RadialPlot(df, central.value = -1),
               "'central.value' should be a single positive value or NULL")
  expect_error(plot_RadialPlot(df, xlab = "x"),
               "'xlab' should be of class 'character' and have length 2")
  expect_error(plot_RadialPlot(df, centrality = list("error")),
               "'centrality' should be of class 'character' or 'numeric'")
  expect_error(plot_RadialPlot(df, centrality = "error"),
               "'centrality' should be one of 'mean', 'mean.weighted', 'median'")
  expect_error(plot_RadialPlot(df, centrality = NA_real_),
               "'centrality' cannot contain missing values")
  expect_error(plot_RadialPlot(df, mtext = letters),
               "'mtext' should be of class 'character' and have length 1")
  expect_error(plot_RadialPlot(df, summary = 5),
               "'summary' should be of class 'character'")
  expect_error(plot_RadialPlot(df, summary.pos = 5),
               "'summary.pos' should have length 2")
  expect_error(plot_RadialPlot(df, summary.pos = c(5, NA)),
               "'summary.pos' cannot contain missing values")
  expect_error(plot_RadialPlot(df, summary.pos = list()),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_RadialPlot(df, summary.pos = "error"),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_RadialPlot(df, legend.pos = c(5, NA)),
               "'legend.pos' cannot contain missing values")
  expect_error(plot_RadialPlot(df, plot.ratio = NA),
               "'plot.ratio' should be a single positive value or NULL")
  expect_error(plot_RadialPlot(df, line = c(NA, NA)),
               "'line' should be of class 'numeric', 'integer' or NULL")
  expect_error(plot_RadialPlot(df, zlim = 1),
               "'zlim' should be of class 'numeric' and have length 2")
  expect_error(plot_RadialPlot(list(df, df), lty = 1),
               "'lty' should have length 2")
  expect_error(plot_RadialPlot(ExampleData.DeValues, bar.col = array(0, 0)),
               "'bar.col' should be of class 'character', 'numeric'")
  expect_error(plot_RadialPlot(ExampleData.DeValues, grid.col = iris),
               "'grid.col' should be of class 'character', 'numeric'")

  expect_warning(plot_RadialPlot(df, xlim = c(-1, 100), show = FALSE),
                 "Lower x-axis limit not set to zero, corrected")
  expect_warning(plot_RadialPlot(ExampleData.DeValues, log.z = FALSE,
                                 xlim = c(0, 5), zlim = c(100, 200),
                                 show = FALSE),
                 "'log.z' is set to 'FALSE' altough more than one data set")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  ## standard data
  expect_silent(
  plot_RadialPlot(
    data = df,
    centrality = 5))

  ## standard data with two datasets
  expect_silent(
    plot_RadialPlot(
      data = list(df, df),
      centrality = c(5,5)))

  ## simple test - unlogged
  expect_silent(
    plot_RadialPlot(
      data = df,
      centrality = 5,
      log.z = FALSE))

  ## simple test - unlogged with statistics
  expect_silent(
    plot_RadialPlot(
      data = df,
      summary = c(
        "n", "mean", "median", "mean.weighted", "median.weighted", "kde.max",
        "sd.abs", "sd.rel", "se.abs", "se.rel", "skewness", "kurtosis", "in.2s",
        "sd.abs.weighted", "sd.rel.weighted", "se.abs.weighted", "se.rel.weighted"),
      log.z = FALSE))

  ## simple test - unlogged
  expect_silent(
    plot_RadialPlot(
      data = df,
      centrality = -1,
      log.z = FALSE))

  ## single-column data frame
  expect_silent(plot_RadialPlot(data.frame(x = c(-0.1, -1.2, 10))))

  ## data frame with more than 2 columns
  expect_silent(plot_RadialPlot(cbind(df, df)))

  ## data frame with negative values
  df.neg <- df
  df.neg[, 1] <- df.neg[, 1] - 5
  plot_RadialPlot(df.neg)

  ## data frame with zeros
  df.zeros <- data.frame(ED = c(rep(0, 4), 10),
                         ED_Error = rnorm(5) + 3)
  expect_silent(plot_RadialPlot(df.zeros))
  expect_silent(plot_RadialPlot(df.zeros, zlim = c(5, 10),
                                centrality = "median.weighted"))

  ## more coverage
  expect_type(plot_RadialPlot(df, main = "Title", sub = "Subtitle", rug = TRUE,
                              centrality = "mean", log.z = TRUE,
                              stats = c("min", "max", "median"),
                              summary = "mean", summary.pos = c(0, 40),
                              legend = "Data", legend.pos = c(4, 10),
                              xlab = c("x1", "x2"), xlim = c(0, 20),
                              ylab = "y", ylim = c(-10, 10),
                              zlab = "z", zlim = c(3, 7),
                              line = c(3.5, 5.5), y.ticks = FALSE,
                              cex = 0.8, lty = 2, lwd = 2, pch = 2, col = 2,
                              tck = 1, tcl = 2),
              "list")

  expect_type(plot_RadialPlot(df, log.z = FALSE, rug = TRUE), "list")
  plot_RadialPlot(df, show = FALSE, centrality = c(1, 2, 3))
  plot_RadialPlot(df, show = FALSE, centrality = "median",
                  summary.pos = "topleft", legend.pos = "topright",
                  log.z = FALSE, rug = TRUE)

  ## RLum.Results object
  expect_silent(plot_RadialPlot(calc_CommonDose(ExampleData.DeValues$BT998,
                                                verbose = FALSE)))

  # Messages,  Warnings, and Errors -----------------------------------------
  ## trigger message
  expect_message(
    plot_RadialPlot(
      data = data.frame(x = df$x, y = rep(0.0001, nrow(df))),
      centrality = -1,
      log.z = FALSE),
    regexp = "Small standardised estimate scatter")

  expect_message(plot_RadialPlot(df, line = -1),
                 "Lines with negative value skipped due to 'log.z = TRUE'")

  ## trigger warning
  expect_warning(plot_RadialPlot(
      data = df,
      central.value = 1,
      log.z = FALSE),
      "z-scale touches 2s-polygon, decrease plot ratio"
    )
  expect_silent(plot_RadialPlot(df, central.value = 1, log.z = FALSE,
                                bar.col = NA))

  expect_warning(plot_RadialPlot(data.frame(c(12, 2, 7), c(0, 2, 3))),
                 "Error values cannot be zero or NA, reset to 1e-09")
  expect_warning(plot_RadialPlot(data.frame(c(0.1, 1, 10), b = c(1, 2, NA))),
                 "Error values cannot be zero or NA, reset to 1e-09")
  expect_message(expect_warning(plot_RadialPlot(data.frame(1:5, NA)),
                                "Error values cannot be zero or NA, reset to"),
                 "Small standardised estimate scatter, toggle off y.ticks?")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("RadialPlot defaults",
                              plot_RadialPlot(df, centrality = 6))
  vdiffr::expect_doppelganger("RadialPlot summary sub",
                              plot_RadialPlot(df, summary.pos = "sub",
                                              stat = c("min", "max"),
                                              summary = c("n", "se.rel", "kurtosis")))
  vdiffr::expect_doppelganger("RadialPlot summary left",
                              plot_RadialPlot(df, summary.pos = "left",
                                              summary = c("mean", "in.2s", "skewness")))
  vdiffr::expect_doppelganger("summary line cex",
                              plot_RadialPlot(df, summary.pos = "topleft",
                                              summary = c("se.abs.weighted", "se.abs"),
                                              line = c(4.5, 6.5),
                                              line.label = c("4.5", "6.5"),
                                              cex = 2))
  vdiffr::expect_doppelganger("central value xlim zlim pch",
                              plot_RadialPlot(ExampleData.DeValues$CA1,
                                              central.value = 69.9,
                                              xlim = c(0, 16),
                                              zlim = c(15, 143),
                                              pt.cex = 2,
                                              pch = 1,
                                              summary = ""))
  vdiffr::expect_doppelganger("single column",
                              plot_RadialPlot(data.frame(x = c(-0.1, -1.2, 10))))
  vdiffr::expect_doppelganger("regression 1044",
                              plot_RadialPlot(ExampleData.DeValues$CA1,
                                              xlim = c(0, 21.2),
                                              zlim = c(23, 135.1),
                                              summary = ""))
  vdiffr::expect_doppelganger("regression 1060",
                              plot_RadialPlot(ExampleData.DeValues$CA1,
                                              xlim = c(0, 30),
                                              zlim = c(5, 1000),
                                              plot.ratio = 0.0001))
  vdiffr::expect_doppelganger("regression 1194",
                              plot_RadialPlot(ExampleData.DeValues$CA1,
                                              xlim = c(0, 0.416),
                                              zlim = c(55, 87),
                                              log.z = FALSE,
                                              central.value = 13,
                                              centrality = 'mean'))
  df2 <- data.frame(ED = c(12, 13), ED_Error = c(1, 2))
  vdiffr::expect_doppelganger("regression 1194_2",
                              plot_RadialPlot(list(ExampleData.DeValues$CA1, df2),
                                              xlim = c(0, 16),
                                              zlim = c(9.6, 143),
                                              central.value = 68))
  df2 <- data.frame(x = df$x - 1, y = df$y * 0.75)
  vdiffr::expect_doppelganger("RadialPlot list",
                              plot_RadialPlot(list(df, df2),
                                              centrality = "median.weighted",
                                              summary = c("n", "in.2s", "median.weighted"),
                                              rug = TRUE, col = c(2, 3)))
  vdiffr::expect_doppelganger("list summary left",
                              plot_RadialPlot(list(df, df2),
                                              summary.pos = "left",
                                              summary = c("n", "mean", "skewness"),
                                              col = c(2, 3)))
  vdiffr::expect_doppelganger("list summary top",
                              plot_RadialPlot(list(df, df2),
                                              summary.pos = "top",
                                              summary = c("n", "median", "in.2s")))
  vdiffr::expect_doppelganger("list centrality",
                              plot_RadialPlot(list(df, df2),
                                              centrality = c(5, 6, 7)))
  vdiffr::expect_doppelganger("regression 1577",
                              plot_RadialPlot(list(df, df2),
                                              centrality = 5))
  })
})

test_that("regression tests", {
    testthat::skip_on_cran()

    ## issue 1140
    expect_silent(plot_RadialPlot(df, zlim = c(0, 100)))

  ## issue 1869
  expect_silent(plot_RadialPlot(df, mtext = NA_character_))
})
