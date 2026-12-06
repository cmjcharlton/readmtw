test_that("mtp output has the correct class", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(attr(ws, "class"), "MTWorksheet")
})

test_that("mtp columns read as expected type", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  types <- vapply(ws$columns, typeof, character(1))
  
  expect_equal(
    types,
    c(
      double = "double",
      text = "character"
    )
  )
})

test_that("mtp constants read as expected type", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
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

test_that("mtp matrices read as expected type", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  types <- vapply(ws$matrices, typeof, character(1))
  
  expect_equal(
    types,
    c(
      testmatrix = "double"
    )
  )
})

test_that("mtp column double data has expected values", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(ws$columns$double, c(-1e18, 1e18, NA, -10:10), ignore_attr = TRUE)
})

test_that("mtp column string data has expected values", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(ws$columns$text, c("abcdefghijklmnopqrstuvwxyz", "", "1234567890", LETTERS), ignore_attr = TRUE)
})

test_that("mtp constant double data has expected values", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(ws$constants$pi, 3.14159, ignore_attr = TRUE)
  expect_equal(ws$constants$e, 2.71828, ignore_attr = TRUE)
})

test_that("mtp constant string data has expected values", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(ws$constants$one, "ONE", ignore_attr = TRUE)
})

test_that("mtp matrix data has expected values", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(ws$matrices$testmatrix, matrix(data = 1:30, nrow = 5, ncol = 6, byrow = TRUE), ignore_attr = TRUE)
})

test_that("mtp author is read correctly", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(attr(ws, "author"), "A creator name")
})

test_that("mtp date is read correctly", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(attr(ws, "date"), "A date related to the file")
})

test_that("mtp description is read correctly", {
  ws <- readMTP(test_path("mtp/datatypes.mtp"))
  expect_equal(attr(ws, "description"), "Test data set containing numeric and text columns, numeric and text constants and a matrix")
})
