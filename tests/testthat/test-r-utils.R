test_that("fcat and fcatln append to console.txt", {
  withr::local_dir(withr::local_tempdir())
  fcat("a", "b")
  fcatln("c", "d")
  expect_equal(readLines("console.txt"), "abc d")
})
