## load data
data(ExampleData.DeValues, envir = environment())
df <- convert_Second2Gray(ExampleData.DeValues$BT998, c(0.0438,0.0019))

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(plot_KDE("error"),
               "'data' should be of class 'RLum.Results', 'data.frame' or 'numeric'")
  expect_error(plot_KDE(df[0, ]),
               "Input data 1 has 0 rows")
  expect_error(plot_KDE(list()),
               "'data' is an empty list")
  expect_error(plot_KDE(iris[, 4:5]),
               "'data' should only contain numerical values")
  expect_error(expect_warning(plot_KDE(data.frame(a = Inf, b = 1)),
                              "1 Inf value removed from data set"),
               "Your input is empty due to Inf removal")
  expect_error(plot_KDE(df, df),
               "'values.cumulative' should be a single logical value")
  expect_error(plot_KDE(df, summary.method = "error"),
               "'summary.method' should be one of 'MCM', 'weighted' or 'unweighted'")
  expect_error(plot_KDE(df, summary = 5),
               "'summary' should be of class 'character'")
  expect_error(plot_KDE(df, summary.pos = 5),
               "'summary.pos' should have length 2")
  expect_error(plot_KDE(df, summary.pos = list()),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_KDE(df, summary.pos = "error"),
               "'summary.pos' should be one of 'sub', 'left', 'center', 'right'")
  expect_error(plot_KDE(df, bw = df),
               "'bw' should be of class 'character' or 'numeric' and have length 1")
  expect_error(plot_KDE(df, bw = c(0, 1)),
               "'bw' should be of class 'character' or 'numeric' and have length 1")
  expect_error(plot_KDE(df, bw = -1),
               "'bw' should be a single positive value")
  expect_error(plot_KDE(df, ylim = c(0, 1)),
               "'ylim' should be of class 'numeric' and have length 4")
  expect_error(plot_KDE(df, mtext = 1:3),
               "'mtext' should be of class 'character' and have length 1")

  expect_warning(plot_KDE(df[1, ]),
                 "Single point found in dataset 1, no density calculated")
})

test_that("check functionality", {
  testthat::skip_on_cran()

  ## create plot straightforward
  expect_silent(plot_KDE(data = df))

  ## more coverage
  expect_silent(plot_KDE(data = df, summary = "n", summary.pos = c(105, 0.07),
                         main = "Title", mtext = "Subtitle",
                         xlab = "x", ylab = "y", layout = "default", log = "x",
                         xlim = c(100, 180), ylim = c(0, 0.07, 0, 0.01),
                         col = 2, lty = 2, lwd = 2, cex = 1))
  expect_silent(plot_KDE(data = df, summary = "mean", summary.pos = "right"))
  expect_silent(plot_KDE(data = df, sub = "test"))

  ## specify layout
  layout <- get_Layout("default")
  layout$kde$dimension$figure.width <- 100
  layout$kde$dimension$figure.height <- 100
  plot_KDE(data = df, layout = layout)

  ## numeric vector
  expect_silent(plot_KDE(df[, 1]))

  ## RLum.Results object
  expect_silent(plot_KDE(calc_CommonDose(df, plot = FALSE, verbose = FALSE)))

  ## infinite values
  df.inf <- df
  df.inf[9, 1] <- Inf
  expect_warning(plot_KDE(df.inf),
                 "1 Inf value removed from data set")
  df.inf[2, 2] <- Inf
  expect_warning(plot_KDE(df.inf),
                 "2 Inf values removed from data set")

  ## missing values
  df.na <- df
  df.na[2, 1] <- NA
  expect_message(plot_KDE(df.na),
                 "1 NA value excluded from data set 1")
  df.na[3, 1] <- NA
  expect_message(plot_KDE(df.na),
                 "2 NA values excluded from data set 1")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("KDE expected",
                              plot_KDE(data = df))
  vdiffr::expect_doppelganger("cex",
                              plot_KDE(data = df,
                                       mtext = "Subtitle",
                                       cex = 2))
  vdiffr::expect_doppelganger("KDE summary sub",
                              plot_KDE(data = df, summary.pos = "sub",
                                       summary = c("n", "se.rel", "kurtosis")))
  vdiffr::expect_doppelganger("KDE summary left",
                              plot_KDE(list(df, df * 1.2),
                                       summary.pos = "left",
                                       summary.method = "weighted",
                                       summary = c("mean", "in.2s", "skewness",
                                                   "median")))
  vdiffr::expect_doppelganger("not values.cumulative",
                              plot_KDE(data = df,
                                       values.cumulative = FALSE))
  vdiffr::expect_doppelganger("single column",
                              plot_KDE(df[, 1, drop = FALSE]))
  vdiffr::expect_doppelganger("rug",
                              plot_KDE(list(df, data.frame(c(23, 24), c(3, 3))),
                                       pt.cex = 2,
                                       summary.pos = "top",
                                       summary = c("mean", "in.2s", "skewness")))
  vdiffr::expect_doppelganger("rug many points",
                              plot_KDE(data = rbind(df, df, df, df)))
  vdiffr::expect_doppelganger("layout",
                              plot_KDE(data = df, layout = "journal"))
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 1700
  obj <- set_RLum("RLum.Results", data = list(data = data.frame(1:10)))
  expect_silent(plot_KDE(obj))

  ## issue 1869
  expect_silent(plot_KDE(df, mtext = NA_character_))
})
