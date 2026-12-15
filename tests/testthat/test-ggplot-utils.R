test_that("get_palette default works without attaching RColorBrewer", {
  pal <- get_palette()
  expect_length(pal, 8)
})

test_that("get_palette returns viridis palettes", {
  for (name in c("viridis", "magma", "inferno", "plasma")) {
    expect_length(get_palette("viridis", name, 5), 5)
  }
  expect_equal(get_palette("viridis", "magma", 4), viridisLite::magma(4))
})

test_that("get_palette returns wesanderson palettes", {
  expect_length(get_palette("wesanderson", "Zissou1", 5), 5)
  expect_length(get_palette("wesanderson", "Zissou1", 9), 9)
  expect_length(get_palette("wesanderson", "GrandBudapest1", 4), 4)
})

test_that("get_palette rejects unknown names", {
  expect_error(get_palette("RColorBrewer", "Nope"), "Invalid palette name")
  expect_error(get_palette("viridis", "Nope"), "Invalid palette name")
  expect_error(get_palette("other", "x"), "Invalid palette family")
})

hc <- hclust(dist(USArrests[1:8, ]))

test_that("plot_dendrogram plots the dendrogram it is given", {
  p <- plot_dendrogram(hc)
  expect_s3_class(p, "ggplot")
  labels_in_plot <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) as.character(d$label)))
  expect_setequal(labels_in_plot[!is.na(labels_in_plot)], rownames(USArrests)[1:8])
})

test_that("plot_dendrogram accepts a dendrogram object and options", {
  p <- plot_dendrogram(as.dendrogram(hc), orientation = "vertical", nclusters = 3,
                       hang_labels = TRUE)
  expect_s3_class(p, "ggplot")
  expect_s3_class(plot_dendrogram(hc, nclusters = 3), "ggplot")
})

test_that("get_palette returns a plain character vector for every family", {
  expect_identical(class(get_palette("RColorBrewer", "Set1", 4)), "character")
  expect_identical(class(get_palette("viridis", "magma", 4)), "character")
  expect_identical(class(get_palette("wesanderson", "Zissou1", 4)), "character")
})
