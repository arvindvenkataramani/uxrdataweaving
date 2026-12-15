test_that("fcat and fcatln append to console.txt", {
  withr::local_dir(withr::local_tempdir())
  fcat("a", "b")
  fcatln("c", "d")
  expect_equal(readLines("console.txt"), "abc d")
})

mixed <- data.frame(n = c(1, 21, NA), s = c("x", "", NA), f = factor(c("a", "b", NA)),
                    stringsAsFactors = FALSE)

test_that("replace.values keeps the shape and column types of a data frame", {
  out <- replace.values(mixed, 21, 100)
  expect_s3_class(out, "data.frame")
  expect_equal(out$n, c(1, 100, NA))
  expect_type(out$n, "double")
  expect_equal(out$s, mixed$s)
  expect_equal(out$f, mixed$f)
})

test_that("replace.values handles NA, several values, vectors and matrices", {
  expect_equal(replace.values(c(1, NA, 3), NA, 0), c(1, 0, 3))
  expect_equal(replace.values(c("a", "b", "c"), c("a", "c"), "z"), c("z", "b", "z"))
  m <- matrix(1:4, 2)
  out <- replace.values(m, 4L, 0L)
  expect_true(is.matrix(out))
  expect_equal(out, matrix(c(1L, 2L, 3L, 0L), 2))
})

test_that("replace.values relabels factor levels", {
  out <- replace.values(factor(c("a", "b", "a")), "a", "z")
  expect_s3_class(out, "factor")
  expect_equal(as.character(out), c("z", "b", "z"))
})

test_that("replace.blanks keeps a data frame and leaves untouched columns alone", {
  df <- data.frame(n = c(1, 2), s = c("x", NA), stringsAsFactors = FALSE)
  out <- replace.blanks(df)
  expect_s3_class(out, "data.frame")
  expect_type(out$n, "double")
  expect_equal(out$s, c("x", ""))
})

test_that("replace.blanks treats NA, empty and whitespace strings as blank", {
  out <- replace.blanks(data.frame(s = c("x", "", "  ", NA)), "-")
  expect_equal(out$s, c("x", "-", "-", "-"))
  expect_equal(replace.blanks(c(1, NA), 0), c(1, 0))
})

test_that("replace.blanks does not pad numbers", {
  out <- replace.blanks(data.frame(code = c(3, NA, 12)))
  expect_equal(out$code, c("3", "", "12"))
})

test_that("replace.blanks adds a factor level for the replacement", {
  out <- replace.blanks(factor(c("a", NA)), "none")
  expect_s3_class(out, "factor")
  expect_equal(as.character(out), c("a", "none"))
})

test_that("replace.blanks keeps a matrix a matrix", {
  out <- replace.blanks(matrix(c(1, NA, 3, 4), 2), 0)
  expect_true(is.matrix(out))
  expect_equal(out, matrix(c(1, 0, 3, 4), 2))
})

test_that("reverse.rows keeps shape for 1-column, 0-row inputs and vectors", {
  one_col <- data.frame(a = 1:3)
  out <- reverse.rows(one_col)
  expect_s3_class(out, "data.frame")
  expect_equal(out$a, 3:1)
  expect_equal(nrow(reverse.rows(one_col[0, , drop = FALSE])), 0)
  expect_equal(reverse.rows(1:3), 3:1)
  tab <- table(c("a", "b", "b"), c("x", "y", "y"))
  expect_s3_class(reverse.rows(tab), "table")
  expect_equal(rownames(reverse.rows(tab)), c("b", "a"))
})
