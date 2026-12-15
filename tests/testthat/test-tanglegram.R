test_that("tangle_and_save writes a PDF and returns its path", {
  withr::local_dir(withr::local_tempdir())
  d <- dist(USArrests[1:8, ])
  dends <- dendextend::dendlist(as.dendrogram(hclust(d, "complete")),
                                as.dendrogram(hclust(d, "average")))
  path <- tangle_and_save(dends, "A", "B", "tangle", width = 6, height = 4, line_width = 1)
  expect_equal(path, "tangle.pdf")
  expect_true(file.exists(path))
  path <- tangle_and_save(dends, "A", "B", "tangle", width = 6, height = 4, line_width = 1, align = TRUE)
  expect_equal(path, "tangle-aligned.pdf")
})

test_that("tangle_and_save colours shared subtrees without errors", {
  withr::local_dir(withr::local_tempdir())
  d <- dist(USArrests[1:8, ])
  dends <- dendextend::dendlist(as.dendrogram(hclust(d, "complete")),
                                as.dendrogram(hclust(d, "average")))
  out <- capture.output(
    msgs <- capture.output(tangle_and_save(dends, "A", "B", "tangle", 6, 4, 1), type = "message"))
  expect_false(any(grepl("Failed with error", c(out, msgs))))
})
