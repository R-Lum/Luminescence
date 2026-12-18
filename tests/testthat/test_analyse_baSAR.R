## load data
data(ExampleData.BINfileData, envir = environment())
CWOSL.sub <- subset(CWOSL.SAR.Data,
                    subset = POSITION %in% c(1:3) & LTYPE == "OSL")
empty <- CWOSL.sub
empty@METADATA <- empty@METADATA[integer(0), ]

test_that("input validation", {
  skip_on_cran()

  expect_message(expect_null(analyse_baSAR("error",
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = FALSE)),
               "File '.*error' does not exist") # windows CI needs the regexp
  expect_message(expect_null(analyse_baSAR(list("error"),
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = FALSE)),
               "File '.*error' does not exist") # windows CI needs the regexp
  expect_error(analyse_baSAR(data.frame(), verbose = FALSE),
               "'object' should be of class 'Risoe.BINfileData', 'RLum.Results'")
  expect_error(analyse_baSAR(character(0), verbose = FALSE),
               "'object' cannot be an empty character")
  expect_error(analyse_baSAR(list(data.frame()),
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = FALSE),
               "All elements of 'object' should be of class 'Risoe.BINfileData'")
  expect_error(analyse_baSAR(list(CWOSL.sub, "error"),
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = FALSE),
               "'object' only accepts a list of objects of the same type")
  expect_error(analyse_baSAR(CWOSL.sub,
                             signal_integral = 1:2, background_integral = 80:100,
                             n.MCMC = NULL),
               "'n.MCMC' should be a single positive integer value")
  expect_error(analyse_baSAR(CWOSL.sub,
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = FALSE),
               "'source_doserate' is missing, but the current implementation")
  expect_error(analyse_baSAR(CWOSL.sub,
                             signal_integral = 1:2, background_integral = 80:100,
                             fit.method = "error"),
               "'fit.method' should be one of 'SSE', 'SSE+LIN' or 'LIN'",
               fixed = TRUE)
  expect_error(analyse_baSAR(CWOSL.sub,
                             background_integral = 80:100,
                             verbose = FALSE,
                             source_doserate = c(0.04, 0.001)),
               "'signal_integral' should be of class 'integer', 'numeric' or 'list'")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2),
               "'background_integral' should be of class 'integer', 'numeric' or 'list'")

  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             signal_integral = 1:2, background_integral = 70:90,
                             method_control = list(lower_centralD = -2)),
               "'lower_centralD' in 'method_control' should be a single non-negative")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             signal_integral = 1:2, background_integral = 70:90,
                             method_control = list(upper_centralD = list())),
               "'upper_centralD' in 'method_control' should be a single non-negative")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             signal_integral = 1:2,
                             background_integral = 70:90,
                             distribution = "user_defined",
                             method_control = list(lower_centralD = 2000)),
               "'upper_centralD' in 'method_control' must be greater")

  ## CSV_file
  csv.file <- tempfile()
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = list()),
               "'CSV_file' should be of class 'data.frame', 'character' or NULL")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = "error"),
               "does not exist or is non-readable")
  data.table::fwrite(data.frame(BIN_file = "a", DISC = 1), file = csv.file)
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = csv.file),
               "'CSV_file' should have at least 3 columns for the name of the")
  data.table::fwrite(data.frame(a = "error", b = 1, c = 2), file = csv.file)
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = csv.file),
               "File 'error' provided via 'CSV_file' does not match")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = data.frame(a = NA, b = NA)),
               "'CSV_file' should have at least 3 columns for the name of the")
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                               sigmab = list(0.23), sig0 = list(0.02),
                               source_doserate = list(0.04, 0.001),
                               signal_integral = list(1, 2),
                               signal_integral_Tx = 2:4,
                               background_integral = list(80, 100),
                               background_integral_Tx = 80:100,
                               CSV_file = data.frame(
                                   a = c("ExampleData.BINfileData", "error"),
                                   b = c(1, 1),
                                   c = c(1, 1))),
               "File 'error' provided via 'CSV_file' does not match")

  expect_warning(expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             source_doserate = c(0.04, 0.001),
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             CSV_file = data.frame(a = NA, b = 1, c = 2)),
                             "All provided objects were removed"),
                 "No data selected from BIN-file 1, BIN-file removed from input")

  SW({
  obj <- Risoe.BINfileData2RLum.Analysis(CWOSL.sub)
  expect_error(suppressWarnings(
      analyse_baSAR(obj, signal_integral = 1:2, background_integral = 80:100,
                    verbose = TRUE)),
      "No records of the appropriate type found")
  expect_error(suppressWarnings(
      analyse_baSAR(obj, signal_integral = 1:2, background_integral = 80:100,
                    recordType = "NONE", verbose = TRUE)),
    "No records of the appropriate type found")

  expect_error(expect_warning(
      analyse_baSAR(list(empty),
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100),
      "No data selected from BIN-file 1, BIN-file removed from input"),
      "All provided objects were removed")
  })

  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                             signal_integral = 1:2,
                             background_integral = 80:100,
                             distribution = "error"),
               "'distribution' should be one of 'cauchy', 'normal', 'log_normal' or")

  expect_warning(expect_output(
      analyse_baSAR(CWOSL.sub, verbose = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    distribution = "user_defined"),
      "[analyse_baSAR()] You specified a 'user_defined' distribution",
      fixed = TRUE),
      "Only multiple grain data provided, automatic selection skipped")

  expect_message(expect_output(suppressWarnings(
      analyse_baSAR(CWOSL.sub, verbose = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    distribution = "cauchy",
                    baSAR_model = "error")),
      "Error parsing model file"),
      "'baSAR_model' provided, setting distribution to 'user_defined'")

  expect_error(suppressWarnings(
      analyse_baSAR(CWOSL.SAR.Data, verbose = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    distribution = "user_defined")),
      "Different number of channels for Lx (250) and Tx (1000)",
      fixed = TRUE)

  SW({
  data(ExampleData.RLum.Analysis, envir = environment())
  expect_error(analyse_baSAR(list(IRSAR.RF.Data),
                             signal_integral = 1:2, background_integral = 80:100,
                             verbose = TRUE),
               "At least two aliquots are needed for the calculation")

  expect_warning(expect_output(
      analyse_baSAR(list(CWOSL.sub, CWOSL.sub), verbose = TRUE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    fit.method = "LIN", fit.force_through_origin = FALSE,
                    distribution = "normal",
                    n.MCMC = 75)),
      "'ExampleData.BINfileData' is a duplicate and therefore removed from the input")

  CWOSL.min <- subset(CWOSL.sub, subset = ID < 20)
  expect_warning(expect_error(
      analyse_baSAR(CWOSL.min, source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 5:15,
                    method_control = list(n.chains = 1),
                    n.MCMC = 10),
      "In input 1 the number of data points (19) is not a multiple of the",
      fixed = TRUE),
      "Only multiple grain data provided, automatic selection skipped")

  CWOSL.sub2 <- CWOSL.sub
  CWOSL.sub2@METADATA$FNAME <- "Other file"
  expect_warning(analyse_baSAR(list(CWOSL.sub, CWOSL.sub2),
                               source_doserate = list(c(0.04, 0.001), c(0.05, 0.02)),
                               signal_integral = 1:2,
                               background_integral = 5:15,
                               method_control = list(n.chains = 1),
                               n.MCMC = 10),
                 "Provided source dose rate errors differ")
  })

  CWOSL.mod <- CWOSL.sub
  CWOSL.mod@METADATA$POSITION[c(1:nrow(CWOSL.mod@METADATA))] <- 2.5
  expect_warning(expect_message(expect_null(
      analyse_baSAR(CWOSL.mod, verbose = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100)),
      "position number 2 does not exist, NULL returned"),
      "Only multiple grain data provided, automatic selection skipped")

  CWOSL.mod <- CWOSL.sub
  CWOSL.mod@METADATA$GRAIN[c(1:nrow(CWOSL.mod@METADATA))] <- 2
  expect_warning(expect_message(expect_null(
      analyse_baSAR(CWOSL.mod, verbose = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100)),
      "grain number 0 does not exist, NULL returned"),
      "Only multiple grain data provided, automatic selection skipped")
})

test_that("Full check of analyse_baSAR function", {
  skip_on_cran()

    ##(3) run analysis
    ##please not that the here selected parameters are
    ##chosen for performance, not for reliability
    SW({
    expect_snapshot_RLum(results <- suppressWarnings(analyse_baSAR(
      object = CWOSL.sub,
      source_doserate = c(0.04, 0.001),
      signal_integral = 1:2,
      background_integral = 80:100,
      fit.method = "SSE",
      method_control = list(inits = list(
        list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 1),
        list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 2),
        list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 3)
      )),
      plot = TRUE,
      verbose = TRUE,
      n.MCMC = 100,
      txtProgressBar = TRUE
      )),
      tolerance = 1.5e-6)
    })

    ## source dose rate only scalar
    SW({
      expect_snapshot_RLum(results <- suppressWarnings(analyse_baSAR(
        object = CWOSL.sub,
        source_doserate = c(0.04),
        signal_integral = 1:2,
        background_integral = 80:100,
        fit.method = "SSE",
        method_control = list(inits = list(
          list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 1),
          list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 2),
          list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 3)
        )),
        plot = TRUE,
        verbose = TRUE,
        n.MCMC = 100,
        txtProgressBar = TRUE
      )),
      tolerance = 1.5e-6)
    })

  ## rerun with previous results as input
  SW({
  expect_output(results2 <- analyse_baSAR(
     object = results,
      plot = FALSE,
      verbose = TRUE,
      txtProgressBar = FALSE,
      n.MCMC = 100),
     "Number of aliquots used:.+3/3")

  expect_output(analyse_baSAR(
      object = results,
      plot = FALSE,
      verbose = FALSE,
      txtProgressBar = FALSE,
      baSAR_model = "empty",
      n.MCMC = 10),
      "Error parsing model file")

  expect_warning(analyse_baSAR(
      object = results,
      plot = FALSE,
      verbose = FALSE,
      txtProgressBar = FALSE,
      method_control = list(lower_centralD = 0),
      n.MCMC = 100),
      "You have modified the lower_centralD boundary")

  suppressWarnings(expect_warning(analyse_baSAR(
      object = results,
      plot = FALSE,
      verbose = FALSE,
      txtProgressBar = FALSE,
      method_control = list(upper_centralD = 2),
      n.MCMC = 100),
      "Your lower_centralD and/or upper_centralD values seem not to fit",
      fixed = TRUE))

  analyse_baSAR(
      object = results,
      plot = TRUE,
      verbose = TRUE,
      txtProgressBar = FALSE,
      fit.method = "SSE+LIN",
      fit.includingRepeatedRegPoints = FALSE,
      fit.force_through_origin = FALSE,
      distribution = "log_normal",
      aliquot_range = 1:3,
      distribution_plot = "abanico",
      method_control = list(n.chains = 2, thin = 25),
      n.MCMC = 100)

  expect_message(
      analyse_baSAR(
          object = results,
          plot = FALSE,
          verbose = TRUE,
          txtProgressBar = FALSE,
          fit.method = "SSE",
          fit.force_through_origin = TRUE,
          distribution = "cauchy",
          aliquot_range = 100:300,
          distribution_plot = NULL,
          method_control = list(n.chains = 1, thin = 25),
          n.MCMC = 100),
      "Error: 'aliquot_range' out of bounds, input ignored")
  expect_message(
      analyse_baSAR(
          object = results,
          plot = FALSE,
          verbose = TRUE,
          txtProgressBar = FALSE,
          fit.method = "SSE",
          fit.force_through_origin = TRUE,
          distribution = "cauchy",
          aliquot_range = -1:3,
          distribution_plot = NULL,
          method_control = list(n.chains = 1, thin = 25),
          n.MCMC = 100),
      "Error: 'aliquot_range' out of bounds, input ignored")
  expect_error(analyse_baSAR(results, aliquot_range = NA),
               "'aliquot_range' should be of class 'integer', 'numeric' or NULL")

  expect_warning(expect_message(
      analyse_baSAR(
          object = results,
          plot = TRUE,
          verbose = TRUE,
          txtProgressBar = FALSE,
          source_doserate = 2,
          fit.method = "LIN",
          distribution = "log_normal",
          method_control = list(n.chains = 2, variable.names = "Q"),
          n.MCMC = 100),
      "Plots for 'central_D' and 'sigma_D' could not be produced",
      fixed = TRUE),
      "'source_doserate' is ignored in this mode as it was already set")

  expect_s4_class(analyse_baSAR(results, plot = TRUE, distribution_plot = NULL,
                                verbose = FALSE, txtProgressBar = FALSE, n.MCMC = 20),
                  "RLum.Results")

  ## filename as input
  expect_warning(expect_message(expect_null(
      analyse_baSAR(test_path("_data/BINfile_V3.bin"),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    source_doserate = 2,
                    fit.method = "LIN",
                    plot = FALSE,
                    verbose = FALSE,
                    method_control = list(n.chains = 1),
                    n.MCMC = 100)),
      "Error: All irradiation times are identical, NULL returned"),
      "Only multiple grain data provided, automatic selection skipped")

  ## more coverage
  SW({
  expect_warning(analyse_baSAR(
      object = CWOSL.sub,
      source_doserate = c(NaN, 0.001),
      signal_integral = 1:2,
      background_integral = 80:100,
      plot = FALSE,
      verbose = TRUE,
      n.MCMC = 100),
      "'Nb_aliquots' corrected due to NaN or Inf values")

  data(ExampleData.Al2O3C, envir = environment())
  expect_output(expect_warning(analyse_baSAR(
      object = list(data_CrossTalk[[1]][1:4], data_ITC),
      source_doserate = c(0.04, 0.001),
      signal_integral = 1:2,
      background_integral = 80:99,
      fit.method = "SSE",
      n.MCMC = 100, irradiation_times = c(1, 2, 3)),
      "The number of dose points differs across your data set"),
      "Error : [calc_Statistics()] 'data' cannot be an empty data.frame",
      fixed = TRUE)

  CWOSL.large <- subset(CWOSL.SAR.Data,
                        subset = POSITION %in% 1:18 & LTYPE == "OSL")
  analyse_baSAR(
        object = CWOSL.large,
        source_doserate = 0.04,
        signal_integral = 1:2,
        background_integral = 80:100,
        fit.method = "LIN",
        method_control = list(n.chains = 1),
        n.MCMC = 80,
        n.MC = 30, # for fit_DoseResponseCurve()
        plot = TRUE,
        plot_drc = FALSE,
        plot_extended = FALSE,
        verbose = FALSE)
  })

  CWOSL.mod <- CWOSL.sub
  CWOSL.mod@METADATA$SEL <- FALSE
  expect_warning(expect_null(analyse_baSAR(CWOSL.mod, verbose = TRUE,
                                           source_doserate = c(0.04, 0.001),
                                           signal_integral = 1:2,
                                           background_integral = 80:100,
                                           method_control = list(n.chains = 1),
                                           n.MCMC = 100)),
                 "No records selected, NULL returned")

  CWOSL.mod <- CWOSL.sub
  CWOSL.mod@METADATA$SEL[19:24] <- FALSE
  expect_message(analyse_baSAR(CWOSL.mod, verbose = TRUE,
                               source_doserate = c(0.04, 0.001),
                               signal_integral = 1:2,
                               background_integral = 80:100,
                               method_control = list(n.chains = 1),
                               n.MCMC = 100),
                 "Record pre-selection in BIN-file detected, record reduced to")

  CWOSL.mod <- CWOSL.sub
  CWOSL.mod@METADATA$GRAIN[-c(19:24)] <- 2
  expect_warning(analyse_baSAR(CWOSL.mod, verbose = TRUE,
                               source_doserate = c(0.04, 0.001),
                               signal_integral = 1:2,
                               background_integral = 80:100,
                               method_control = list(n.chains = 1),
                               n.MCMC = 100),
                 "Automatic grain selection: 3 curves with grain index 0 have been removed")
  })

  results2@originator <- "unknown"
  expect_error(analyse_baSAR(object = results2),
               "'object' has an unsupported originator (expected 'analyse_baSAR'",
               fixed = TRUE)

  results2@originator <- "analyse_baSAR"
  results2@data$input_object <- results2$input_object[1:2, ]
  expect_message(expect_null(analyse_baSAR(object = results2)),
                 "Error: Number of aliquots < 3, NULL returned")

  SW({
  expect_no_warning(analyse_baSAR(CWOSL.sub, source_doserate = c(0.04, 0.001),
                               signal_integral = 1:2,
                               background_integral = 8:10,
                               method_control = list(n.chains = 1),
                               n.MCMC = 10),
                 message = "Number of background channels for Tx < 25")

  df <- CWOSL.sub@METADATA[, c("FNAME", "POSITION", "GRAIN")]
  analyse_baSAR(CWOSL.sub,
                CSV_file = df,
                source_doserate = c(0.04, 0.001),
                signal_integral = 1:2,
                background_integral = 8:10,
                method_control = list(n.chains = 1),
                aliquot_range = 1:2,
                n.MCMC = 10)

  df$FNAME[3] <- NA
  analyse_baSAR(CWOSL.sub,
                CSV_file = df,
                source_doserate = c(0.04, 0.001),
                signal_integral = 1:2,
                background_integral = 8:40,
                method_control = list(n.chains = 1),
                aliquot_range = 1:4,
                n.MCMC = 10)

  vnames <- c("central_D", "sigma_D", "")
  expect_message(analyse_baSAR(CWOSL.sub,
                               source_doserate = c(0.04, 0.001),
                               signal_integral = 1:2,
                               background_integral = 60:100,
                               method_control = list(n.chains = 1,
                                                     variable.names = vnames),
                               plot_reduced = FALSE,
                               n.MCMC = 10, verbose = FALSE),
                 "Dose-response curves could not be plotted as 'variable.names'")

  vnames <- c("D", "Q", "a", "b", "c", "g")
  expect_message(analyse_baSAR(CWOSL.sub,
                               source_doserate = c(0.04, 0.001),
                               signal_integral = 1:2,
                               background_integral = 60:100,
                               method_control = list(n.chains = 1,
                                                     variable.names = vnames),
                               n.MCMC = 10, verbose = FALSE),
                 "Plots for 'central_D' and 'sigma_D' could not be produced")

  ## user model just for coverage
  expect_output(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                              source_doserate = c(0.04, 0.001),
                              signal_integral = 1:2,
                              background_integral = 80:100,
                              distribution = "cauchy",
                              baSAR_model =
                                "model {
                                  central_D ~ dunif(lower_centralD, upper_centralD)
                                  sigma_D ~ dunif(0.01, 1 * central_D)
                                  for (i in 1:Nb_aliquots) {
                                    a[i] ~ dnorm(6.5 , 1/(9.2^2))
                                    b[i] ~ dnorm(50 , 1/(1000^2))
                                    c[i] ~ dnorm(1.002 , 1/(0.9^2))
                                    g[i] ~ dnorm(0.5 , 1/(2.5^2))
                                    sigma_f[i] ~ dexp(20)
                                    D[i] ~ dnorm( central_D  + Dose[1, i], 1/(sigma_D^2))
                                    S_y[1,i] <- 1 / (sLum[1,i]^2 + sigma_f[i]^2)
                                    Lum[1,i] ~ dnorm( Q[1,i] , S_y[1,i])
                                    Q[1,i] <- GC_Origin * LinGC * ExpoGC * Limited_cycles[1]
                                  }
                                }",
                              method_control = list(n.chains = 1),
                              n.MCMC = 10))

  ## deprecated arguments
  expect_error(analyse_baSAR(CWOSL.sub, verbose = FALSE,
                               source_doserate = c(0.04, 0.001),
                               signal.integral = 1:2,
                               background.integral = 80:100,
                               method_control = list(n.chains = 1, thin = 10),
                               n.MCMC = 60),
                 "deprecated in v1.2.0, use 'signal_integral', 'background_integral'")
  expect_error(analyse_baSAR(CWOSL.sub, signal_integral = 1:2, background_integral = 1:2,
                             output.plotExtended = FALSE),
               "'output.plotExtended' was deprecated in v1.2.0, use 'plot_extended' instead")
  expect_error(analyse_baSAR(CWOSL.sub, signal_integral = 1:2, background_integral = 1:2,
                             output.plot = FALSE),
               "'output.plot' was deprecated in v1.2.0, use 'plot_drc' instead")
  })
})

test_that("regression tests", {
  skip_on_cran()

  ## issue 407
  SW({
  expect_warning(expect_s4_class(
      analyse_baSAR(CWOSL.sub, verbose = FALSE, plot = FALSE,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    method_control = list(n.chains = 1, thin = 60),
                    n.MCMC = 60),
      "RLum.Results"),
      "'thin = 60' is too high for 'n.MCMC = 60', reset to 30")

  ## issue 834
  df <- CWOSL.sub@METADATA[, c("FNAME", "POSITION", "GRAIN")]
  expect_warning(expect_s4_class(
      analyse_baSAR(CWOSL.sub,
                    CSV_file = df,
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 8:40,
                    method_control = list(n.chains = 1),
                    aliquot_range = 1,
                    n.MCMC = 10),
      "RLum.Results"),
      "Adaptation incomplete")
  })

  ## issue 1426
  suppressMessages( # Error: All points have the same dose, NULL returned
  expect_warning(expect_warning(
      analyse_baSAR(CWOSL.sub, verbose = FALSE, plot = FALSE,
                    source_doserate = 0,
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    method_control = list(n.chains = 1),
                    n.MCMC = 60),
      "Only multiple grain data provided, automatic selection skipped"),
      "which may indicate an incorrect 'source_doserate'")
  )

  ## issue 1598
  SW({
  expect_error(expect_warning(
      analyse_baSAR(list(empty, empty), source_doserate = 0.04,
                    signal_integral = 1:2, background_integral = 80:100),
      "No data selected from BIN-file 2, BIN-file removed from input"),
      "All provided objects were removed")
  })

  ## check parameters irradiation times
  SW({
  expect_s4_class(suppressWarnings(analyse_baSAR(CWOSL.sub,
                verbose = FALSE,
                plot = FALSE,
                source_doserate = c(0.04, 0.001),
                signal_integral = 1:2,
                irradiation_times = c(0, 0, 0, 0, 0, 0, 450, 450, 450, 0, 0, 0,
                                      1050, 1050, 1050, 0, 0, 0, 2000, 2000, 2000, 0, 0, 0,
                                      2550, 2550, 2550, 0, 0, 0, 450, 450,
                                      450, 0, 0, 0, 0, 0, 0, 0, 0, 0),
                background_integral = 80:100,
                n.MCMC = 10)), "RLum.Results")
  })

  ## have all irradiation times identical
  expect_message(
    suppressWarnings(analyse_baSAR(CWOSL.sub,
                verbose = FALSE,
                plot = FALSE,
                source_doserate = c(0.04, 0.001),
                signal_integral = 1:2,
                irradiation_times = c(0),
                background_integral = 80:100,
                n.MCMC = 10)),
     regexp = "Error: All irradiation times are identical, NULL returned")

  ## test removal of unwanted curves
  ## check irradiation times assignment and non-OSL curve removal
  tmp_object <- Risoe.BINfileData2RLum.Analysis(CWOSL.sub)
  tmp_curves <- tmp_object[[3]]@records[[1]]
  tmp_curves@recordType <- "NONE"
  tmp_object[[3]]@records <- c(tmp_object[[3]]@records, rep(tmp_curves,2))

  SW({
  expect_s4_class(
    suppressWarnings(
      analyse_baSAR(tmp_object,
                verbose = TRUE,
                plot = FALSE,
                recordType = c("OSL", "NONE"),
                source_doserate = c(0.04, 0.001),
                signal_integral = 1:2,
                background_integral = 80:100,
                n.MCMC = 10)), "RLum.Results")
  })

  tmp_object[[3]] <- set_RLum("RLum.Analysis")
  SW({
  expect_message(expect_null(
      analyse_baSAR(tmp_object,
                    verbose = FALSE,
                    recordType = c("OSL", "NONE"),
                    source_doserate = c(0.04, 0.001),
                    signal_integral = 1:2,
                    background_integral = 80:100,
                    n.MCMC = 10)),
      "Object conversion failed, NULL returned")
  })
})
