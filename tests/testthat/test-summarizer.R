test_that("countvalues counts in vectors", {
  vec <- c(1, NA, 3, 4, NA, 6)
  expect_equal(suppressMessages(countvalues(vec, "nonblanks")), 4)
  expect_equal(suppressMessages(countvalues(vec, "blanks")), 2)
  expect_equal(suppressMessages(countvalues(vec, 3)), 1)
})

test_that("countvalues passes bycolumns through", {
  mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
  by_col <- suppressMessages(countvalues(mat, "blanks", TRUE))
  by_row <- suppressMessages(countvalues(mat, "blanks", FALSE))
  expect_equal(as.vector(by_col), c(1, 1, 0))
  expect_equal(as.vector(by_row), c(0, 2))
})

test_that("countvalues accepts factor and Date vectors", {
  expect_equal(suppressMessages(countvalues(factor(c("a", NA, "b")), "blanks")), 1)
  expect_equal(suppressMessages(countvalues(as.Date(c("2024-01-01", NA)), "nonblanks")), 1)
})
