test_that("countvalues counts in vectors and returns one number", {
  vec <- c(1, NA, 3, 4, NA, 6)
  expect_identical(suppressMessages(countvalues(vec, "nonblanks")), 4)
  expect_identical(suppressMessages(countvalues(vec, "blanks")), 2)
  expect_identical(suppressMessages(countvalues(vec, 3)), 1)
})

test_that("countvalues treats empty and whitespace strings as blank", {
  expect_equal(suppressMessages(countvalues(c("a", "", "  ", NA), "blanks")), 3)
  expect_equal(suppressMessages(countvalues(c("a", "", "  ", NA), "nonblanks")), 1)
})

test_that("countvalues returns a named vector by column or by row", {
  mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2, dimnames = list(c("r1", "r2"), c("a", "b", "c")))
  expect_identical(suppressMessages(countvalues(mat, "blanks", TRUE)), c(a = 1, b = 1, c = 0))
  expect_identical(suppressMessages(countvalues(mat, "blanks", FALSE)), c(r1 = 0, r2 = 2))
})

test_that("countvalues gives per-column counts for a 1-row data frame", {
  df <- data.frame(a = 1, b = NA)
  expect_identical(suppressMessages(countvalues(df, "blanks")), c(a = 0, b = 1))
})

test_that("countvalues.matrix and countvalues.vector return the same shapes", {
  df <- data.frame(a = c(1, 2), b = c(2, 2))
  expect_identical(suppressMessages(countvalues.matrix(df, 2)), c(a = 1, b = 2))
  expect_identical(suppressMessages(countvalues.vector(df$b, 2)), 2)
})

test_that("countvalues accepts factor and Date vectors", {
  expect_equal(suppressMessages(countvalues(factor(c("a", NA, "b")), "blanks")), 1)
  expect_equal(suppressMessages(countvalues(as.Date(c("2024-01-01", NA)), "nonblanks")), 1)
})
