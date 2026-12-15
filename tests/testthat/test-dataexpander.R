blank_targets <- function(dt, n) {
  for (k in seq_len(n)) dt[[paste0("t", k)]] <- NA
  dt
}

# map_delim -------------------------------------------------------------------

test_that("map_delim marks the listed columns", {
  dt <- blank_targets(data.frame(s = c("1,3", "2")), 3)
  out <- suppressMessages(map_delim(dt, 1, 2, 3, "x"))
  expect_equal(out$t1, c("x", NA))
  expect_equal(out$t2, c(NA, "x"))
  expect_equal(out$t3, c("x", NA))
})

test_that("map_delim records rank", {
  dt <- blank_targets(data.frame(s = "3,1"), 3)
  out <- suppressMessages(map_delim(dt, 1, 2, 3, "rank"))
  expect_equal(out$t3, 1)
  expect_equal(out$t1, 2)
  expect_true(is.na(out$t2))
})

test_that("map_delim skips empty-string and NA cells", {
  dt <- blank_targets(data.frame(s = c("", "  ", NA, "2")), 2)
  out <- suppressMessages(map_delim(dt, 1, 2, 2, "x"))
  expect_equal(out$t2, c(NA, NA, NA, "x"))
  expect_true(all(is.na(out$t1)))
})

test_that("map_delim parses leading zeros and whitespace as decimal", {
  dt <- blank_targets(data.frame(s = "08, 010 "), 10)
  out <- suppressMessages(map_delim(dt, 1, 2, 10, "x"))
  expect_equal(out$t8, "x")
  expect_equal(out$t10, "x")
})

test_that("map_delim accepts numeric and factor source columns", {
  dt <- blank_targets(data.frame(s = c(2, 1)), 2)
  out <- suppressMessages(map_delim(dt, 1, 2, 2, "x"))
  expect_equal(out$t1, c(NA, "x"))
  dt <- blank_targets(data.frame(s = factor(c("2", "1,2"))), 2)
  out <- suppressMessages(map_delim(dt, 1, 2, 2, "x"))
  expect_equal(out$t2, c("x", "x"))
})

test_that("map_delim supports another delimiter", {
  dt <- blank_targets(data.frame(s = "1;2"), 2)
  out <- suppressMessages(map_delim(dt, 1, 2, 2, "x", sep = ";"))
  expect_equal(c(out$t1, out$t2), c("x", "x"))
})

test_that("map_delim honours targetmin", {
  dt <- blank_targets(data.frame(s = "5,6"), 2)
  out <- suppressMessages(map_delim(dt, 1, 2, 2, "x", targetmin = 5))
  expect_equal(c(out$t1, out$t2), c("x", "x"))
})

test_that("map_delim rejects codes outside the target range", {
  dt <- blank_targets(data.frame(s = "0"), 2)
  expect_error(suppressMessages(map_delim(dt, 1, 2, 2, "x")), "range")
  dt <- blank_targets(data.frame(s = "3"), 2)
  expect_error(suppressMessages(map_delim(dt, 1, 2, 2, "x")), "range")
  dt <- blank_targets(data.frame(s = "4"), 2)
  expect_error(suppressMessages(map_delim(dt, 1, 2, 2, "x", targetmin = 5)), "range")
})

test_that("map_delim rejects non-integer codes", {
  dt <- blank_targets(data.frame(s = "1.5"), 2)
  expect_error(suppressMessages(map_delim(dt, 1, 2, 2, "x")), "whole number")
})

test_that("map_delim warns on unreadable items with a clean message", {
  dt <- blank_targets(data.frame(s = "1,,2"), 2)
  expect_warning(out <- suppressMessages(map_delim(dt, 1, 2, 2, "x")), "distorted\\.$")
  expect_equal(c(out$t1, out$t2), c("x", "x"))
})

test_that("map_delim warns on repeated codes", {
  dt <- blank_targets(data.frame(s = "2,2"), 2)
  expect_warning(suppressMessages(map_delim(dt, 1, 2, 2, "rank")), "more than once")
})

# map_colrange ----------------------------------------------------------------

test_that("map_colrange maps codes from a column range", {
  dt <- blank_targets(data.frame(a = c(2, 1), b = c(1, NA)), 2)
  out <- suppressMessages(map_colrange(dt, 1, 2, 3, 2, "rank"))
  expect_equal(out$t1, c(2, 1))
  expect_equal(out$t2, c(1, NA))
})

test_that("map_colrange treats empty strings as blank", {
  dt <- blank_targets(data.frame(a = c("2", ""), b = c("", "1")), 2)
  out <- suppressMessages(map_colrange(dt, 1, 2, 3, 2, "x"))
  expect_equal(out$t1, c(NA, "x"))
  expect_equal(out$t2, c("x", NA))
})

test_that("map_colrange honours targetmin and rejects out-of-range codes", {
  dt <- blank_targets(data.frame(a = 5, b = 6), 2)
  out <- suppressMessages(map_colrange(dt, 1, 2, 3, 2, "x", targetmin = 5))
  expect_equal(c(out$t1, out$t2), c("x", "x"))
  dt <- blank_targets(data.frame(a = 0, b = NA), 2)
  expect_error(suppressMessages(map_colrange(dt, 1, 2, 3, 2, "x")), "range")
  expect_equal(dt$a, 0)
  dt <- blank_targets(data.frame(a = 1.5, b = NA), 2)
  expect_error(suppressMessages(map_colrange(dt, 1, 2, 3, 2, "x")), "whole number")
})
