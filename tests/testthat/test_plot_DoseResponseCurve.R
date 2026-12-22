## load data
data(ExampleData.LxTxData, envir = environment())
set.seed(1)
fit <- fit_DoseResponseCurve(LxTxData, verbose = FALSE)
fit.extra.gok <- fit_DoseResponseCurve(LxTxData, mode = "extrapolation",
                                       fit.method = "GOK", verbose = FALSE)
fit.alt <- fit_DoseResponseCurve(LxTxData, mode = "alternate",
                                 verbose = FALSE)

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(
      plot_DoseResponseCurve("error"),
      "[plot_DoseResponseCurve()] 'object' should be of class 'RLum.Results'",
      fixed = TRUE)
  expect_error(
      plot_DoseResponseCurve(set_RLum("RLum.Results", originator = "error")),
      "'object' has an unsupported originator")
  expect_error(
      plot_DoseResponseCurve(fit, plot_extended = "error"),
      "'plot_extended' should be a single logical value")
  expect_error(
      plot_DoseResponseCurve(fit, plot_singlePanels = "error"),
      "'plot_singlePanels' should be a single logical value")
  expect_error(
      plot_DoseResponseCurve(fit, verbose = "error"),
      "'verbose' should be a single logical value")
  expect_error(plot_DoseResponseCurve(fit, log = NA),
               "'log' should be of class 'character' and have length 1")
  expect_message(
      plot_DoseResponseCurve(fit, reg_points_pch = 1),
      "'reg_points_pch' should have length 3")

  ## there's nothing we can do for this, apart adding a useless 'plot' argument
  expect_error(plot_DoseResponseCurve(fit, plot = NA),
               "argument 2 matches multiple formal arguments")
  })

test_that("plot output", {
  testthat::skip_on_cran()

  ## standard return
  expect_s4_class(plot_DoseResponseCurve(fit), "RLum.Results")

  ## check plot settings
  expect_s4_class(plot_DoseResponseCurve(fit, legend = FALSE,
                                         reg_points_pch = c(19, 1, 2),
                                         density_polygon = FALSE,
                                         box = FALSE), "RLum.Results")
  expect_message(plot_DoseResponseCurve(fit.extra.gok, log = "x"),
                 "Logarithmic transformation not allowed on an object fitted with")

  pdf.out <- tempfile(fileext = ".pdf")
  pdf(pdf.out, width = 6, height = 8)
  expect_message(plot_DoseResponseCurve(fit, cex = 20),
                 "Figure margins too large, nothing plotted")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("default",
                              plot_DoseResponseCurve(fit))
  vdiffr::expect_doppelganger("log-xy",
                              plot_DoseResponseCurve(fit, log = "xy"))
  vdiffr::expect_doppelganger("extrapolation-gok",
                              plot_DoseResponseCurve(fit.extra.gok))
  vdiffr::expect_doppelganger("alternate",
                              plot_DoseResponseCurve(fit.alt,
                                                     pt.cex = 2))
  vdiffr::expect_doppelganger("cex.global",
                              plot_DoseResponseCurve(fit, legend = FALSE,
                                                     density_polygon_col = "azure",
                                                     cex = 2))
  vdiffr::expect_doppelganger("drc",
                              plot_DoseResponseCurve(fit, legend = FALSE,
                                                     lwd_drc = 3,
                                                     col_drc = "green",
                                                     lty_drc = 3,
                                                     cex = 2))
  vdiffr::expect_doppelganger("fit.IndexRegPoints",
                              plot_DoseResponseCurve(
                                  fit_DoseResponseCurve(LxTxData,
                                                        fit.IndexRegPoints = 2:4)))
  vdiffr::expect_doppelganger("rlum.results",
                              plot_RLum(fit, main = "plot_RLum.Results"))

  ## De is NA
  df <- data.frame(DOSE = c(0, 5, 10, 20, 30),
                   LxTx = c(10, 5, -20, -30, -40),
                   LxTx_X = c(1, 1, 1, 1, 1))
  vdiffr::expect_doppelganger("De.NA",
                              plot_DoseResponseCurve(fit_DoseResponseCurve(df)))

  ## more than one zero in the dose points
  pt <- c(0, 0, 2, 1, 3)
  df <- data.frame(DOSE = pt, LxTx = pt, LxTx.Err = c(1.1, 0.9, 1.0, 1.1, 1.2))
  vdiffr::expect_doppelganger("issue 1762",
                              plot_DoseResponseCurve(
                                  fit_DoseResponseCurve(df, mode = "alternate",
                                                        fit.method = "LIN"),
                                  plot_extended = FALSE))

  ## computed De much larger than largest regenerated dose
  df <- data.frame(Dose = seq(0, 90, by = 10),
                   LxTx = c(6.6, 1.5, 2, 3, 3.5, 4, 4.6, 5, 5.2, 5.5),
                   LxTx.Err = rep(0.01, 10))
  vdiffr::expect_doppelganger("issue 1887",
                              plot_DoseResponseCurve(
                                  fit_DoseResponseCurve(df, n.mc = 10),
                                  plot_extended = FALSE))
  })

  ## OTOR fit with R = 1
  Dose <- c(0, 5, 10, 20, 40, 80, 160)
  df <- data.frame(Dose = Dose,
                   LxTx = 1 - exp(-(Dose + 10) / 100),
                   LxTx.Error = 0.01)
  set.seed(1)
  SW({
  vdiffr::expect_doppelganger("issue 1900",
                              plot_DoseResponseCurve(
                                  fit_DoseResponseCurve(df, n.MC = 1,
                                                        fit.method = "OTOR")))
  })

  ## graphical snapshots that also check numerical correctness
  data(ExampleData.LxTxData, envir = environment())
  LxTxData$LxTx.Error[[5]] <- 0.8
  LxTxData$LxTx.Error[[4]] <- 0.4

  set.seed(1)
  SW({
  vdiffr::expect_doppelganger("inverse_std",
                              fit_DoseResponseCurve(LxTxData,
                                                    fit.method = "SSE",
                                                    fit.weights = "inverse_std") |>
                              plot_DoseResponseCurve(plot_singlePanels = TRUE,
                                                     plot_extended = FALSE,
                                                     main = "inverse_std"))
  })

  ## from analyse_SAR.CWOSL
  set.seed(1)
  data(ExampleData.BINfileData, envir = environment())
  object <- Risoe.BINfileData2RLum.Analysis(CWOSL.SAR.Data, pos = 4)
  SW({
  vdiffr::expect_doppelganger("analyse_SAR.CWOSL",
                              analyse_SAR.CWOSL(object, signal_integral = 1:4,
                                                background_integral = 100:200,
                                                plot = FALSE) |>
                              plot_DoseResponseCurve())
  })
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 1844
  expect_silent(plot_DoseResponseCurve(fit, plot_extended = FALSE, log = "xz"))
})
