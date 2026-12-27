test_that("Test functionality", {
  testthat::skip_on_cran()

  txt.file <- system.file("extdata/Daybreak_TestFile.txt",
                          package = "Luminescence")
  dat.file <- system.file("extdata/Daybreak_TestFile.DAT",
                          package = "Luminescence")

  ## TXT
  SW({
  expect_type(read_Daybreak2R(txt.file), "list")
  expect_type(read_Daybreak2R(txt.file, txtProgressBar = FALSE),
              "list")
  expect_type(read_Daybreak2R(test_path("_data/daybreak-tests/morethan4cols.txt")),
              "list")
  })
  expect_s4_class(expect_silent(res <- read_Daybreak2R(txt.file, verbose = FALSE)[[1]]),
                  "RLum.Analysis")
  expect_equal(sapply(res, function(x) x@recordType),
               c("PREHEAT_TL (PMT)", "OSL (PMT)", "irradiation (NA)"))
  expect_null(res[[1]]@info$IRR_DATE)
  expect_equal(res[[3]]@info$IRR_DATE,
               as.Date("2020-04-06"))

  ## DAT
  SW({
  expect_type(read_Daybreak2R(dat.file), "list")
  expect_s3_class(read_Daybreak2R(dat.file, raw = TRUE),
                  "data.table")
  })
  expect_silent(read_Daybreak2R(dat.file, verbose = FALSE))

  ## lowercase extension
  expect_s3_class(read_Daybreak2R(test_path("_data/daybreak-tests/lowercase.dat"),
                                  raw = TRUE, verbose = FALSE),
                  "data.table")

  ## list
  SW({
  t <- expect_type(read_Daybreak2R(list(dat.file)), "list")
  expect_s4_class(t[[1]][[1]], "RLum.Analysis")
  t <- expect_type(read_Daybreak2R(list(dat.file), raw = TRUE), "list")
  expect_s3_class(t[[1]], "data.frame")
  })
})

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(read_Daybreak2R(data.frame()),
               "'file' should be of class 'character' or 'list'")
  expect_error(read_Daybreak2R(character(0)),
               "'file' cannot be an empty character")
  expect_error(read_Daybreak2R(list()),
               "'file' cannot be an empty list")
  expect_error(read_Daybreak2R("not-existing"),
               "File '.*not-existing' does not exist") # windows CI needs the regexp

  ## directory
  SW({
  expect_error(
    expect_message(read_Daybreak2R(
      file = system.file("extdata", package = "Luminescence")),
      "Directory detected, looking for '.txt$' files"),
    "File '.*.txt' doesn't appear to be in Daybreak format")
  })

  expect_error(read_Daybreak2R(
    file = system.file("extdata/BINfile_V8.binx", package = "Luminescence"),
    verbose = FALSE),
    "File extension 'binx' is not supported, only 'DAT' and 'txt' are valid")

  ## test presence of non-ascii characters
  file.nonascii <- tempfile(fileext = ".txt")
  writeLines(gsub("ScriptFile", "ScriptFile \uf6", # ö
                  readLines(system.file("extdata/Daybreak_TestFile.txt",
                                        package = "Luminescence"))),
             file.nonascii)
  expect_error(read_Daybreak2R(file = file.nonascii, verbose = FALSE),
    "The provided file is not ASCII and cannot be imported")
})

test_that("command records", {
  testthat::skip_on_cran()

  res <- read_Daybreak2R(test_path("_data/daybreak-tests/command-1.txt"),
                         verbose = FALSE)
  expect_type(res, "list")
  expect_length(res, 1)
  expect_length(res[[1]], 2)
  expect_output(print(res[[1]]@records[[2]]))

  res <- read_Daybreak2R(test_path("_data/daybreak-tests/command-2.txt"),
                         verbose = FALSE)
  expect_type(res, "list")
  expect_length(res, 1)
  expect_length(res[[1]], 11)
  expect_true(all(!is.na(res[[1]]@records[[11]]@data)))
})
