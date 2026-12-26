## load example data
data(ExampleData.RLum.Data.Image, envir = environment())

test_that("check functionality", {
  testthat::skip_on_cran()

  ##set-method
  ##set empty class
  expect_s4_class(set_RLum(class = "RLum.Data.Image"), "RLum.Data.Image")

  ##overwrite only data
  expect_s4_class(set_RLum(class = "RLum.Data.Image", data = set_RLum("RLum.Data.Image")), "RLum.Data.Image")

  ##get-method
  expect_error(get_RLum(ExampleData.RLum.Data.Image, info.object = 1),
               "'info.object' should be of class 'character'")
  expect_error(get_RLum(ExampleData.RLum.Data.Image, info.object = list()),
               "'info.object' should be of class 'character' or NULL and have length 1")
  expect_error(get_RLum(ExampleData.RLum.Data.Image, info.object = "unknown"))
  expect_type(get_RLum(ExampleData.RLum.Data.Image, info.object = "NumFrames"), "integer")

  ## names()
  expect_type(names(ExampleData.RLum.Data.Image),
              "character")

  ##conversions
  ##from matrix and to matrix
  expect_s4_class(as(matrix(1:10, ncol = 2), "RLum.Data.Image"), "RLum.Data.Image")
  expect_type(as(ExampleData.RLum.Data.Image, "matrix"), "integer")

  ##from data.frame and to data.frame
  df <- as.data.frame(as(ExampleData.RLum.Data.Image, "matrix"))
  expect_s4_class(as(df, "RLum.Data.Image"), "RLum.Data.Image")
  expect_s3_class(as(ExampleData.RLum.Data.Image, "data.frame"), "data.frame")

  ## to and from array
  expect_type(as(ExampleData.RLum.Data.Image, "array"), "integer")
  from_array <- expect_s4_class(as(array(1,dim = c(10,10,2)), "RLum.Data.Image"), "RLum.Data.Image")

  ## to and from list
  expect_s4_class(as(list(matrix(1, nrow = 10, ncol = 5), matrix(1, nrow = 10, ncol = 5)), "RLum.Data.Image"),
                  "RLum.Data.Image")
  expect_s4_class(as(list(), "RLum.Data.Image"),
                  "RLum.Data.Image")
  expect_type(as(ExampleData.RLum.Data.Image, "list"), "list")
  res <- as(set_RLum("RLum.Data.Image"), "list")
  expect_type(res, "list")
  expect_length(res, 0)

  ## check edge cases
  expect_error(as(from_array, "matrix"),
               "object contains multiple frames, please convert to array instead")
  expect_error(as(from_array, "data.frame"),
               "No viable coercion to data.frame, object contains multiple frames")
  
  
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  ## show
  expect_snapshot_output(show(set_RLum("RLum.Data.Image")))
  expect_snapshot_output(show(ExampleData.RLum.Data.Image))
  expect_snapshot_output(show(set_RLum("RLum.Data.Image",
                                       data = array(1, dim = c(5, 5, 2)))))
  ## show case with NA values
  expect_snapshot_output(
    set_RLum("RLum.Data.Image",
           data = array(c(1, NA), dim = c(5, 5, 2))))
})
