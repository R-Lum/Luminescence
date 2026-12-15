## load data
data(ExampleData.DeValues, envir = environment())

test_that("input validation", {
  testthat::skip_on_cran()

  SW({
  expect_warning(calc_MaxDose(ExampleData.DeValues$CA1, sigmab = 0.1,
                              log = FALSE, log.output = TRUE,
                              verbose = TRUE, plot = FALSE),
                 "'log' reset to TRUE")
  })
})

test_that("check functionality", {
  testthat::skip_on_cran()

  temp <- calc_MaxDose(ExampleData.DeValues$CA1,
                       sigmab = 0.2,
                       par = 3,
                       plot = TRUE,
                       verbose = FALSE)

  expect_s4_class(temp, "RLum.Results")
  expect_equal(length(temp), 9)

  results <- get_RLum(temp)

  expect_equal(round(results$de, digits = 2), 76.58)
  expect_equal(round(results$de_err, digits = 2), 7.57)
  expect_equal(results$ci_level, 0.95)
  expect_equal(round(results$ci_lower, digits = 2), 69.65)
  expect_equal(round(results$ci_upper, digits = 2), 99.33)
  expect_equal(results$par, 3)
  expect_equal(round(results$sig, digits = 2), 1.71)
  expect_equal(round(results$p0, digits = 2), 0.65)
  expect_equal(results$mu, NA_real_)
  expect_equal(round(results$Lmax, digits = 2), -19.79)
  expect_equal(round(results$BIC, digits = 2), 58.87)

  expect_s4_class(calc_MaxDose(ExampleData.DeValues$CA1, sigmab = 0.2,
                               bootstrap = TRUE, bs.M = 20, bs.N = 5, bs.h = 10,
                               plot = FALSE, verbose = FALSE),
                  "RLum.Results")

})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 1320
  set.seed(9)
  SW({
  expect_warning(calc_MaxDose(data = data.frame(De = c(rnorm(4) + 5, -1),
                                                De_Err = rnorm(5) + 1),
                              sigmab = 1, log = TRUE, bootstrap = TRUE,
                              bs.M = 10, bs.N = 5, bs.h = 2, plot = FALSE),
                 "De values must be positive with 'log = TRUE', 1 non-positive values set to NA")
  })
})
