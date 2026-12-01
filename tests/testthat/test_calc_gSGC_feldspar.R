## load data
set.seed(1234)
n_samples <- 2
data <- data.frame(
    LnTn = rnorm(n=n_samples, mean=1.0, sd=0.02),
    LnTn.error = rnorm(n=n_samples, mean=0.05, sd=0.002),
    Lr1Tr1 = rnorm(n=n_samples, mean=1.0, sd=0.02),
    Lr1Tr1.error = rnorm(n=n_samples, mean=0.05, sd=0.002),
    Dr1 = rep(100,n_samples))

test_that("input validation", {
  testthat::skip_on_cran()

  ##no data.frame
  expect_error(calc_gSGC_feldspar(
    data = "data",
    gSGC.type = "50LxTx",
    plot = FALSE),
    "[calc_gSGC_feldspar()] 'data' should be of class 'data.frame'",
    fixed = TRUE)
  expect_error(calc_gSGC_feldspar(iris[0, ]),
               "'data' cannot be an empty data.frame")

  ## input is somewhat not what we expect for gSGC
  expect_error(
    calc_gSGC_feldspar(
      data = data.frame(a  = 1, b = 1, c = 1, d = 1, e = 1),
      gSGC.type = "wrong",
      plot = FALSE
    ),
    "'gSGC.type' should be one of '50LxTx', '50Lx', '50Tx', '100LxTx', '100Lx'"
  )

  ## incorrect number of columns
  expect_error(
    calc_gSGC_feldspar(
      data = data.frame(a  = 1, b = 1, c = 1, d = 1),
      gSGC.type = "50LxTx",
      plot = FALSE
    ),
    "'data' should have 5 columns"
  )

  expect_error(calc_gSGC_feldspar(iris),
               "'data' should only contain numerical values")
  expect_error(calc_gSGC_feldspar(data, gSGC.parameters = 3),
               "'gSGC.parameters' should be of class 'data.frame'")
  expect_error(calc_gSGC_feldspar(data, gSGC.parameters = data.frame(3)),
               "provide named values for all model parameters in 'gSGC.parameters'")
  expect_error(calc_gSGC_feldspar(data, n.MC = -1),
               "'n.MC' should be a single positive value")
  expect_error(calc_gSGC_feldspar(data, plot = NA),
               "'plot' should be a single logical value")
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  snapshot.tolerance <- 1.5e-6

  expect_snapshot_RLum(calc_gSGC_feldspar(
    data = data,
    gSGC.type = "50LxTx",
    n.MC = 20),
    tolerance = snapshot.tolerance)

  pars <- data.frame(y1 = 0.6, y1_err = 0.2, D1 = 250, D1_err = 50,
                     y2 = 0.90, y2_err = 0.10, D2 = 1100, D2_err = 300,
                     y0 = 0.001, y0_err = 0.0001)
  expect_snapshot_RLum(calc_gSGC_feldspar(data = data, n.MC = 20,
                                          gSGC.parameters = pars),
                       tolerance = snapshot.tolerance)

  ## more coverage
  set.seed(733)
  data$LnTn <- rnorm(n = n_samples, mean = 1.0, sd = 0.02)
  expect_snapshot_RLum(calc_gSGC_feldspar(
      data = data, gSGC.type = "50LxTx", n.MC = 10, plot = TRUE),
      tolerance = snapshot.tolerance)

  expect_message(res <- calc_gSGC_feldspar(data.frame(LnTn = 100, LnTn.error = 1,
                                                      Lr1Tr1 = 1, Lr1Tr1.error = 0.05,
                                                      Dr1 = 100),
                                           n.MC = 20, plot = TRUE),
                 "Error: No solution found for dataset #1, NA returned")
  expect_true(all(is.na(unlist(res$m.MC))))
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  SW({
  vdiffr::expect_doppelganger("default",
                              calc_gSGC_feldspar(data,
                                                 gSGC.type = "50LxTx",
                                                 n.MC = 20,
                                                 plot = TRUE))
  })
})
