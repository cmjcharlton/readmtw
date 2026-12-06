test_that("mtw output has the correct class", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(attr(ws, "class"), "MTWorksheet")
})

test_that("mtw columns read as expected type", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  types <- vapply(ws$columns, typeof, character(1))
  
  expect_equal(
    types,
    c(
      float = "double",
      text = "character"
    )
  )
})

test_that("mtw constants read as expected type", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  types <- vapply(ws$constants, typeof, character(1))
  
  expect_equal(
    types,
    c(
      pi = "double",
      e = "double",
      one = "character"
    )
  )
})

test_that("mtw matrices read as expected type", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  types <- vapply(ws$matrices, typeof, character(1))
  
  expect_equal(
    types,
    c(
      testmatr = "double"
    )
  )
})

test_that("mtw column float data has expected values", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  # Note tolerance is needed because original values were stored in single-precision
  expect_equal(ws$columns$float, c(-1e18, 1e18, NA, -10:10), ignore_attr = TRUE, tolerance=1e-6)
})

test_that("mtw column string data has expected values", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(ws$columns$text, c("abcdefghijklmnopqrstuvwxyz", "", "1234567890", LETTERS), ignore_attr = TRUE)
})

test_that("mtw constant double data has expected values", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  # Note tolerance is needed because original values were stored in single-precision
  expect_equal(ws$constants$pi, 3.14159, ignore_attr = TRUE, tolerance=1e-6)
  expect_equal(ws$constants$e, 2.71828, ignore_attr = TRUE, tolerance=1e-6)
})

test_that("mtw constant string data has expected values", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(ws$constants$one, "ONE", ignore_attr = TRUE)
})

test_that("mtw matrix data has expected values", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(ws$matrices$testmatr, matrix(data = 1:30, nrow = 5, ncol = 6, byrow = TRUE), ignore_attr = TRUE)
})

test_that("mtw author is read correctly", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(attr(ws, "author"), "A creator name")
})

test_that("mtw date is read correctly", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(attr(ws, "date"), "A date related to the file")
})

test_that("mtw description is read correctly", {
  ws <- readMTW(test_path("mtw/datatypes5.mtw"))
  expect_equal(attr(ws, "description"), "Test data set containing numeric and text columns, numeric and text constants and a matrix")
})
