## load data
set.seed(1)
data(ExampleData.BINfileData, envir = environment())
object <- Risoe.BINfileData2RLum.Analysis(CWOSL.SAR.Data, pos = 1)
object <- get_RLum(object, record.id = c(-29, -30))
sequence.structure  <- c(1, 2, 2, 3, 4, 4)
sequence.structure <-
  as.vector(sapply(seq(0, length(object) - 1, by = 4),
                   function(x) {
                     sequence.structure + x
                   }))

object <-  sapply(1:length(sequence.structure), function(x) {
  object[[sequence.structure[x]]]
})

object <-
  set_RLum(class = "RLum.Analysis",
           records = object,
           protocol = "pIRIR")

SW({
results <- analyse_pIRIRSequence(
  object,
  signal_integral = 1:2,
  background_integral = 900:1000,
  fit.method = "SSE",
  sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
  main = "Pseudo pIRIR data set based on quartz OSL",
  plot = TRUE,
  plot_singlePanels = TRUE,
  verbose = FALSE
)
})

test_that("check plot stuff", {
  ## check plot_RLum.Results
  expect_silent(plot_RLum(results))

  ## it should throw a warning about the plot size
  pdf.out <- tempfile(fileext = ".pdf")
  pdf(pdf.out, width = 6, height = 8)
  expect_warning(analyse_pIRIRSequence(
    object,
    signal_integral = 1:2,
    background_integral = 900:1000,
    fit.method = "SSE",
    sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
    main = "Pseudo pIRIR data set based on quartz OSL",
    plot = TRUE,
    plot_singlePanels = FALSE,
    verbose = FALSE),
    "[analyse_pIRIRSequence()] Argument 'plot' reset to 'FALSE'",
    fixed = TRUE)
  dev.off()

  ## this should not throw any warning because we print to a large enough pdf
  pdf(pdf.out, width = 16, height = 16)
  expect_silent(analyse_pIRIRSequence(
    object,
    signal_integral = 1:2,
    background_integral = 900:1000,
    fit.method = "SSE",
    sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
    main = "Pseudo pIRIR data set based on quartz OSL",
    plot = TRUE,
    plot_singlePanels = FALSE,
    verbose = FALSE))
  dev.off()

  ## more coverage: get n.loops > 2
  pdf(pdf.out, width = 25, height = 25)
  suppressWarnings(analyse_pIRIRSequence(
      object,
      signal_integral = 1:2,
      background_integral = 900:1000,
      fit.method = "SSE",
      sequence.structure = c("TL", paste0("pseudoIRSL", 1:6)),
      main = "Pseudo pIRIR data set based on quartz OSL",
      cex = 0.5,
      plot = TRUE,
      verbose = FALSE))
  dev.off()
  unlink(pdf.out)

  ## the warning should not suggest to set plot_singlePanels = TRUE
  expect_warning(analyse_pIRIRSequence(
    object,
    signal_integral = 1:2,
    background_integral = 900:1000,
    fit.method = "SSE",
    sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
    main = "Pseudo pIRIR data set based on quartz OSL",
    plot = TRUE,
    plot_singlePanels = TRUE,
    verbose = FALSE),
    "Consider plotting via `pdf(..., width = 8, height = 8)`.",
    fixed = TRUE)

  ## integral_input
  set.seed(1)
  res1 <- analyse_pIRIRSequence(object,
                                signal_integral = c(0.04, 0.16),
                                background_integral = 34:40,
                                integral_input = "measurement",
                                fit.method = "SSE",
                                plot = FALSE,
                                verbose = FALSE)
  set.seed(1)
  res2 <- analyse_pIRIRSequence(object,
                                signal_integral = 1:4,
                                background_integral = 850:1000,
                                integral_input = "channel",
                                fit.method = "SSE",
                                plot = FALSE,
                                verbose = FALSE)
  res1@info <- res2@info <- list() # remove $call
  res1@.uid <- res1@.pid <- res2@.uid <- res2@.pid <- NA_character_
  res1@data$data$UID <- res2@data$data$UID <- NULL
  res1@data$LnLxTnTx.table$UID <- res2@data$LnLxTnTx.table$UID <- NULL
  res1@data$rejection.criteria$UID <- res2@data$rejection.criteria$UID <- NULL
  expect_equal(res1, res2)

  ## deprecated arguments
  expect_error(analyse_pIRIRSequence(object,
                                       signal.integral = 1:2,
                                       background.integral = 900:1000,
                                       verbose = FALSE),
                 "were deprecated in v1.2.0, use 'signal_integral' and")
})

test_that("input validation", {
  expect_error(analyse_pIRIRSequence("test"),
               "'object' should be of class 'RLum.Analysis' or 'list'")
  expect_error(analyse_pIRIRSequence(list()),
               "'object' cannot be an empty list")
  expect_error(analyse_pIRIRSequence(list(data.frame())),
               "All elements of 'object' should be of class 'RLum.Analysis'")
  expect_error(analyse_pIRIRSequence(list("test"),
                                     signal_integral = 1:2,
                                     background_integral = 900:1000),
               "'object' should be of class 'RLum.Analysis'")
  expect_error(analyse_pIRIRSequence(object, plot = FALSE),
               "'signal_integral' should be of class 'integer', 'numeric' or 'list'")
  expect_error(analyse_pIRIRSequence(object,
                                     signal_integral = 1:2,
                                     background_integral = 900:1000,
                                     sequence.structure = "TL"),
               "'sequence.structure' should contain at least one IR step")
  expect_error(analyse_pIRIRSequence(object,
                                     signal_integral = 1:2,
                                     background_integral = 900:1000,
                                     sequence.structure = c("IR50", "error",
                                                            "error2", "error2")),
               "'error' and 'error2' not allowed in 'sequence.structure'")

  SW({
  expect_warning(expect_error(analyse_pIRIRSequence(list(object)),
                              "'background_integral' should be of class"),
                 "'signal_integral' missing, set to 1")
  expect_warning(analyse_pIRIRSequence(list(object),
                                       signal_integral = 1:2,
                                       background_integral = 900:1000,
                                       sequence.structure = c("TL", "IRSL",
                                                              "EXCLUDE"),
                                       plot = FALSE),
                 "14 records have been removed due to EXCLUDE")

  expect_message(expect_null(
      analyse_pIRIRSequence(list(object),
                            signal_integral = 1:2,
                            background_integral = 900:1000,
                            sequence.structure = c("TL", "pseudoIRSL1"),
                            plot = FALSE)),
      "The number of records is not a multiple of the defined sequence structure")

  object.warn <- object
  for (i in 1:6) object.warn@records[[i]]@recordType <- "error"
  expect_warning(analyse_pIRIRSequence(object.warn,
                                       main = "Title",
                                       signal_integral = 1:2,
                                       background_integral = 900:1000,
                                       plot = FALSE),
                 "The following unrecognised record types have been removed:")

  object.noTL <- subset(object, recordType != "TL (PMT)")
  expect_warning(analyse_pIRIRSequence(list(object.noTL),
                                       main = "Title",
                                       signal_integral = 1:2,
                                       background_integral = 900:1000,
                                       plot = FALSE),
                 "'sequence.structure' changed to c('IR50', 'pIRIR225')",
                 fixed = TRUE)
  })

  expect_warning(expect_message(expect_null(
                             analyse_pIRIRSequence(set_RLum("RLum.Analysis"),
                                                   signal_integral = 1:2,
                                                   background_integral = 100:200,
                                                   sequence.structure = c("IR50"))),
                 "'object' contains no records, NULL returned"),
                 "or setting `plot_singlePanels = TRUE`")
})

test_that("check class and length of output", {
    testthat::skip_on_cran()

    expect_s4_class(results, "RLum.Results")
    expect_equal(length(results), 4)
    expect_s3_class(results$LnLxTnTx.table, "data.frame")
    expect_s3_class(results$rejection.criteria, "data.frame")

   expect_equal(round(sum(results$data[1:2, 1:4]), 0), 7489)
   expect_equal(round(sum(results$rejection.criteria$Value), 0), 4012)
})

test_that("regression tests", {
  testthat::skip_on_cran()

  ## issue 838
  object.mod <- object
  object.mod@records <- lapply(object.mod@records, function(x) {
    x@recordType <- paste(x@recordType, "(UVVIS)")
    x
  })
  expect_s4_class(analyse_pIRIRSequence(object.mod,
                                        signal_integral = 1:10,
                                        background_integral = 900:1000,
                                        plot = FALSE,
                                        verbose = FALSE),
               "RLum.Results")
})

test_that("graphical snapshot tests", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")

  set.seed(1)
  SW({
  vdiffr::expect_doppelganger("default",
                              analyse_pIRIRSequence(
                                  object,
                                  signal_integral = 1:2,
                                  background_integral = 900:1000,
                                  fit.method = "SSE",
                                  sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
                                  main = "Pseudo pIRIR data set based on quartz OSL",
                                  plot = TRUE,
                                  plot_singlePanels = FALSE,
                                  verbose = FALSE))
  vdiffr::expect_doppelganger("different limits",
                              analyse_pIRIRSequence(
                                    object,
                                    signal_integral = list(1:2, 2:3),
                                    background_integral = list(900:1000, 800:1000),
                                    fit.method = "SSE",
                                    sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
                                    plot = TRUE,
                                    plot_singlePanels = FALSE,
                                    verbose = FALSE))
  vdiffr::expect_doppelganger("plot_onePage",
                              analyse_pIRIRSequence(
                                    object,
                                    signal_integral = 1:2,
                                    background_integral = 900:1000,
                                    plot_singlePanels = FALSE,
                                    plot_onePage = FALSE,
                                    verbose = FALSE))
  vdiffr::expect_doppelganger("rejection criteria",
                              analyse_pIRIRSequence(
                                    object,
                                    signal_integral = 1:2,
                                    background_integral = 900:1000,
                                    fit.method = "SSE",
                                    sequence.structure = c("TL", "pseudoIRSL1", "pseudoIRSL2"),
                                    plot = TRUE,
                                    plot_singlePanels = FALSE,
                                    verbose = FALSE,
                                    rejection.criteria = list(
                                      recycling.ratio = NA,
                                      recuperation.rate = NA,
                                      palaeodose.error = NA)))
  })
})
