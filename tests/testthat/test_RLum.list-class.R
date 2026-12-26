## Assisted-by: Mistral Large 4-1t-a52b, 2026-12-23

a <- set_RLum("RLum.Analysis")
r <- set_RLum("RLum.Results")
c1 <- set_RLum("RLum.Data.Curve", recordType = "OSL", curveType = "measured",
               data = matrix(1:10, ncol = 2))
empty <- set_RLum("RLum.list")
obj <- set_RLum("RLum.list", .Data = list(a, r, c1))

test_that("check class", {
  testthat::skip_on_cran()

  ## set_RLum()
  expect_s4_class(obj, "RLum.list")

  ## the class extends both list and RLum
  expect_true(is(obj, "list"))
  expect_s4_class(obj, "RLum")

  ## slots: the list elements live in the .Data data part, no extra slot
  expect_equal(slotNames(obj),
               c(".Data", "originator", "info", ".uid", ".pid"))

  ## standard base R list methods work
  expect_equal(length(obj), 3)
  expect_s4_class(obj[[1]], "RLum.Analysis")
  expect_s4_class(obj[1], "RLum.list")
  expect_type(lapply(obj, class), "list")

  ## S3 accessor methods (methods_RLum): character index filters by class
  expect_s4_class(obj[["RLum.Analysis"]], "RLum.Analysis")
  expect_s4_class(obj$RLum.Results, "RLum.Results")
  expect_null(obj[["RLum.Image"]])
  expect_s4_class(obj["RLum\\.Data"], "RLum.list")
  expect_equal(length(obj["RLum\\.Data"]), 1)
  ## drop = TRUE returns a plain list
  expect_type(obj[1, drop = TRUE], "list")
  expect_null(attr(obj[1, drop = TRUE], "class"))
  expect_type(obj["RLum\\.Data", drop = TRUE], "list")

  ## as()
  expect_type(as(obj, "list"), "list")
  expect_s4_class(as(list(a, r), "RLum.list"), "RLum.list")

  ## names(): default names are assigned at construction (class, made unique)
  expect_equal(names(obj),
               c("#1 (RLum.Analysis)", "#2 (RLum.Results)", "#3 (RLum.Data.Curve)"))
  dup <- set_RLum("RLum.list", .Data = list(r, r))
  expect_equal(names(dup), c("#1 (RLum.Results)", "#2 (RLum.Results)"))

  ## names can be set and are kept through subsetting
  named <- obj
  names(named) <- c("a", "r", "c")
  expect_equal(names(named), c("a", "r", "c"))
  expect_equal(names(named[1:2]), c("a (RLum.Analysis)","r (RLum.Results)"))
  expect_equal(names(as(named, "list")), c("a", "r", "c"))

  ## explicitly named input keeps its names
  named_in <- set_RLum("RLum.list", .Data = list(x = a, y = r))
  expect_equal(names(named_in), c("x (RLum.Analysis)", "y (RLum.Results)"))
})

test_that("set_RLum", {
  testthat::skip_on_cran()

  ## input validation
  expect_error(set_RLum(obj, TRUE),
               "'class' should be of class 'character'")

  ## non-RLum objects are removed with a warning
  expect_warning(
    x <- set_RLum("RLum.list", .Data = list(a, 1, NULL)),
    "Non-RLum objects have been removed")
  expect_equal(length(x), 1)

  ## a list without any RLum object cannot construct the class
  expect_warning(
    expect_error(set_RLum("RLum.list", .Data = list(1, 2)),
                 "no objects of class 'RLum'"),
    "Non-RLum objects have been removed")
  expect_warning(
    expect_error(set_RLum("RLum.list", .Data = list(NULL, NULL)),
                 "no objects of class 'RLum'"),
    "Non-RLum objects have been removed")

  ## empty list is fine
  expect_s4_class(set_RLum("RLum.list", .Data = list()), "RLum.list")

  ## self set
  self <- set_RLum("RLum.list", .Data = obj)
  expect_s4_class(self, "RLum.list")
  expect_equal(length(self), 3)
  expect_false(is.na(self@.pid))
})

test_that("validity: only RLum objects allowed", {
  testthat::skip_on_cran()

  ## direct construction rejects NULL and non-RLum elements
  expect_error(new("RLum.list", list(a, NULL)), "not of class 'RLum'")
  expect_error(new("RLum.list", list(a, 1)), "not of class 'RLum'")

  ## replacement methods reject non-RLum values
  expect_error(obj[[1]] <- 9,
               "Only objects of class 'RLum' can be added")
  expect_error(obj[1] <- list("a"),
               "Only objects of class 'RLum' can be added")
  expect_error(obj[[1]] <- NULL,
               "Only objects of class 'RLum' can be added")

  ## valid replacement works and keeps the class and names
  x <- obj
  names(x) <- c("n1", "n2", "n3")
  x[[1]] <- r
  expect_s4_class(x[[1]], "RLum.Results")
  expect_s4_class(x, "RLum.list")
  expect_equal(names(x), c("n1", "n2", "n3"))
  x[2] <- list(c1)
  expect_s4_class(x[[2]], "RLum.Data.Curve")
  expect_s4_class(x, "RLum.list")
  expect_equal(names(x), c("n1", "n2", "n3"))
  expect_identical(as(x, "list"), get_RLum(x, drop = TRUE))
})

test_that("get_RLum", {
  testthat::skip_on_cran()

  ## input validation
  expect_error(get_RLum(obj, drop = NA),
               "'drop' should be a single logical value")
  expect_error(get_RLum(obj, class = 1),
               "'class' should be of class 'character' or NULL")

  ## drop = TRUE returns a plain list (drops all class features)
  out <- get_RLum(obj)
  expect_type(out, "list")
  expect_null(attr(out, "class"))
  expect_equal(length(out), 3)
  expect_s4_class(out[[1]], "RLum.Analysis")

  ## drop = FALSE returns an RLum.list
  out2 <- get_RLum(obj, drop = FALSE)
  expect_s4_class(out2, "RLum.list")
  expect_equal(length(out2), 3)

  ## filtering by class (regular expression), drop = FALSE
  out3 <- get_RLum(obj, class = "^RLum\\.Analysis$", drop = FALSE)
  expect_s4_class(out3, "RLum.list")
  expect_equal(length(out3), 1)
  expect_s4_class(out3[[1]], "RLum.Analysis")

  out4 <- get_RLum(obj, class = "RLum\\.Data", drop = FALSE)
  expect_equal(length(out4), 1)
  expect_s4_class(out4[[1]], "RLum.Data.Curve")

  ## filtering also works with drop = TRUE
  out5 <- get_RLum(obj, class = "RLum\\.Data", drop = TRUE)
  expect_type(out5, "list")
  expect_equal(length(out5), 1)

  ## no match returns an empty RLum.list
  out6 <- get_RLum(obj, class = "^RLum\\.Image$", drop = FALSE)
  expect_s4_class(out6, "RLum.list")
  expect_equal(length(out6), 0)
})

test_that("as() coercion", {
  testthat::skip_on_cran()

  ## RLum.list >> list uses get_RLum(..., drop = TRUE)
  expect_identical(as(obj, "list"), get_RLum(obj, drop = TRUE))
  expect_null(attr(as(obj, "list"), "class"))

  ## list >> RLum.list validates the elements
  expect_s4_class(as(list(a, r), "RLum.list"), "RLum.list")
  expect_warning(
    expect_error(as(list(1, 2), "RLum.list"), "no objects of class 'RLum'"),
    "Non-RLum objects have been removed")

  ## round trip
  expect_s4_class(as(as(obj, "list"), "RLum.list"), "RLum.list")
})

test_that("snapshot tests", {
  testthat::skip_on_cran()

  ## show()
  SW({
    expect_snapshot_output(show(obj))
    expect_snapshot_output(show(empty))
  })

  empty@originator <- NA_character_
  expect_snapshot_output(show(empty))

  ## show() inflates only unique elements with their own show method and
  ## indicates duplicates by count
  a_dup <- set_RLum("RLum.Analysis")
  a_diff <- set_RLum("RLum.Analysis", records = list(c1))
  SW({
    expect_snapshot_output(show(set_RLum("RLum.list",
                                          .Data = list(a, a_dup, a_diff))))
  })

  ## duplicates are shown as one prototype with a count, not inflated
  ## individually; the comparison ignores the volatile .uid/.pid/originator
  ## slots
  out <- capture.output(show(set_RLum("RLum.list", .Data = list(a, a_dup))))
  expect_true(any(grepl("#1-#2 (same record structure \u00d7 2, prototype shown)",
                        out, fixed = TRUE)))
  ## nested show() header rule is stripped, body is kept
  expect_equal(sum(grepl("total records", out, fixed = TRUE)), 1L)
  expect_equal(sum(grepl("\u2500 RLum.Analysis-class", out, fixed = TRUE)), 0L)

  ## consecutive member indices are collapsed into ranges
  out <- capture.output(show(set_RLum("RLum.list",
                                      .Data = list(a, a_dup, a_diff, a, a))))
  expect_true(any(grepl("#1-#2, #4-#5 (same record structure \u00d7 4",
                        out, fixed = TRUE)))

  ## a differing element gets its own prototype with a difference note
  out <- capture.output(show(set_RLum("RLum.list",
                                      .Data = list(a, a_diff))))
  expect_true(any(grepl("differs from #1: records", out, fixed = TRUE)))
  expect_equal(sum(grepl("total records", out, fixed = TRUE)), 2L)
  expect_equal(sum(grepl("\u2500 RLum.Analysis-class", out, fixed = TRUE)), 0L)

  ## RLum.Analysis comparison is based on the record structure only:
  ## same recordTypes, different curve data -> one prototype
  c_alt <- set_RLum("RLum.Data.Curve", recordType = "OSL",
                    curveType = "measured", data = matrix(99:108, ncol = 2))
  a_alt_data <- set_RLum("RLum.Analysis", records = list(c_alt))
  out <- capture.output(show(set_RLum("RLum.list",
                                      .Data = list(a_diff, a_alt_data))))
  expect_true(any(grepl("#1-#2 (same record structure \u00d7 2, prototype shown)",
                        out, fixed = TRUE)))

  ## different number of records -> separate prototype with count note
  a_fewer <- set_RLum("RLum.Analysis", records = list(c1, c1))
  out <- capture.output(show(set_RLum("RLum.list",
                                      .Data = list(a_diff, a_fewer))))
  expect_true(any(grepl("differs from #1: records (2 vs 1 records)",
                        out, fixed = TRUE)))

  ## same number of records but different recordType -> position note
  c_irsl <- set_RLum("RLum.Data.Curve", recordType = "IRSL",
                     curveType = "measured", data = matrix(1:6, ncol = 2))
  a_two <- set_RLum("RLum.Analysis", records = list(c1, c1))
  a_rt <- set_RLum("RLum.Analysis", records = list(c1, c_irsl))
  out <- capture.output(show(set_RLum("RLum.list",
                                      .Data = list(a_two, a_rt))))
  expect_true(any(grepl("recordType differs at position 2",
                        out, fixed = TRUE)))

  ## other RLum classes are NOT compared: each element is shown individually
  ## (nested show() headers are stripped, so count a body line instead)
  r_dup <- set_RLum("RLum.Results")
  out <- capture.output(show(set_RLum("RLum.list", .Data = list(r, r_dup))))
  expect_equal(sum(grepl("data:", out, fixed = TRUE)), 2L)
  expect_equal(sum(grepl("\\[RLum.Results-class\\]", out, fixed = TRUE)), 0L)
  expect_false(any(grepl("prototype shown", out, fixed = TRUE)))
})

test_that("slots and metadata are passed through", {
  testthat::skip_on_cran()

  ## .uid, .pid and info are stored in the slots
  x <- set_RLum("RLum.list", .Data = list(a), .uid = "UID1", .pid = "PID1",
                info = list(k = 1))
  expect_equal(x@.uid, "UID1")
  expect_equal(x@.pid, "PID1")
  expect_equal(x@info, list(k = 1))

  ## .uid is auto-generated when not given; .pid stays NA unless set
  y <- set_RLum("RLum.list", .Data = list(a))
  expect_false(is.na(y@.uid))
  expect_true(is.na(y@.pid))

  ## self set merges the info of the original object and keeps .uid as .pid
  self <- set_RLum("RLum.list", .Data = obj, info = list(new = TRUE))
  expect_true("new" %in% names(self@info))
  expect_equal(self@.pid, obj@.uid)

  ## originator defaults to the calling function
  f <- function() set_RLum("RLum.list", .Data = list(a))
  expect_equal(f()@originator, "f")
})

test_that("subsetting edge cases", {
  testthat::skip_on_cran()

  ## logical and negative indices work like for a plain list
  expect_equal(length(obj[c(TRUE, FALSE, TRUE)]), 2)
  expect_equal(length(obj[-1]), 2)
  expect_s4_class(obj[-1], "RLum.list")

  ## character index with drop = TRUE returns a plain list
  out <- obj["^RLum\\.Analysis$", drop = TRUE]
  expect_type(out, "list")
  expect_null(attr(out, "class"))
  expect_equal(length(out), 1)

  ## out-of-bounds numeric [[ throws (as for a plain list)
  expect_error(obj[[10L]], "subscript out of bounds")

  ## $ with a non-matching class returns NULL
  expect_null(obj$RLum.Image)

  ## [[<- extends the list when the index is beyond the current length
  y <- obj[1:2]
  y[[3L]] <- c1
  expect_equal(length(y), 3)
  expect_s4_class(y, "RLum.list")
  expect_s4_class(y[[3L]], "RLum.Data.Curve")

  ## [<- replaces multiple elements at once
  z <- obj[1]
  z[2:3] <- list(r, c1)
  expect_equal(length(z), 3)
  expect_s4_class(z[[2]], "RLum.Results")
  expect_s4_class(z[[3]], "RLum.Data.Curve")
  expect_s4_class(z, "RLum.list")
})

test_that("get_RLum: multiple class patterns and name handling", {
  testthat::skip_on_cran()

  ## several regex patterns are OR-ed
  out <- get_RLum(obj, class = c("^RLum\\.Analysis$", "^RLum\\.Data"))
  expect_equal(length(out), 2)
  expect_s4_class(out[[1]], "RLum.Analysis")
  expect_s4_class(out[[2]], "RLum.Data.Curve")

  ## names of the matched elements are kept
  expect_equal(names(out),
               c("#1 (RLum.Analysis)", "#3 (RLum.Data.Curve)"))

  ## drop = FALSE re-runs set_RLum, which appends the class to existing
  ## names (the names already contain "(RLum.Analysis)" from construction)
  out2 <- get_RLum(obj, class = "^RLum\\.Analysis$", drop = FALSE)
  expect_equal(names(out2), "#1 (RLum.Analysis) (RLum.Analysis)")
})

test_that("show(): empty object and originator fallback", {
  testthat::skip_on_cran()

  out <- capture.output(show(empty))
  expect_true(any(grepl("total objects:\\s+0", out)))
  expect_true(any(grepl("<empty object, cannot be used for further analysis>",
                        out, fixed = TRUE)))

  ## NA/empty originator is reported as "(not set)"
  e2 <- empty
  e2@originator <- NA_character_
  expect_true(any(grepl("originator:\\s+\\(not set\\)",
                        capture.output(show(e2)))))
  e3 <- empty
  e3@originator <- ""
  expect_true(any(grepl("originator:\\s+\\(not set\\)",
                        capture.output(show(e3)))))
})

test_that("show(): ASCII fallback for non-UTF-8 locales", {
  testthat::skip_on_cran()

  ## simulate a non-UTF-8 locale: .tout_tree uses ASCII characters, and the
  ## continuation line under a non-last class block uses "|" instead of "│"
  testthat::local_mocked_bindings(
    .tout_tree = c(rule = "-", branch = "+-", last = "\\-", times = "x"),
    .package = "Luminescence")

  a2 <- set_RLum("RLum.Analysis")
  obj2 <- set_RLum("RLum.list", .Data = list(a, r, a2))
  out <- capture.output(show(obj2))
  expect_true(any(grepl("+- RLum.Analysis x 2", out, fixed = TRUE)))
  expect_true(any(grepl("\\- RLum.Results x 1", out, fixed = TRUE)))
  ## continuation lines under the non-last class block contain "|"
  expect_true(any(grepl("^  \\|  ", out)))
  expect_false(any(grepl("\u2502", out, fixed = TRUE)))
})
