test_that("importdata matches file extensions case-insensitively", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "DATA.CSV")
  write.csv(data.frame(a = 1:2, b = c("x", "y")), f, row.names = FALSE)
  dt <- importdata(f)
  expect_equal(dt$a, 1:2)
})

test_that("importdata rejects unknown file types", {
  expect_error(importdata("data.txt"), "don't know how to import")
})
