#' Plot and Save Tanglegram
#'
#' @description This function generates and saves a
#'   \code{\link[dendextend]{tanglegram}} that compares two dendrograms.
#'   \href{https://cran.r-project.org/web/packages/dendextend/vignettes/dendextend.html#tanglegram}{This
#'   guide} to the \code{\link[dendextend]{dendextend}} packagecontains examples
#'   and explanations. It also saves the plot to make it easy to create
#'   tanglegrams in R Markdown files in Rstudio. This is because the traditional
#'   method of saving plot objects doesn't work in R Markdown (i.e. RStudio
#'   notebooks), and needs to be called from a script or command line.
#'
#' @param dend_list A list containing two dendrograms to be plotted as a
#'   tanglegram.
#' @param title_a Title for the left dendrogram.
#' @param title_b Title for the right dendrogram.
#' @param filename Name of the file to save the plot to, without file extension.
#' @param width Width of the output PDF file in inches.
#' @param height Height of the output PDF file in inches.
#' @param line_width Width of the lines connecting the dendrogram nodes.
#' @param align Logical; whether to attempt to reorder the dendrogram leaves to
#'   align them better (defaults to FALSE).
#' @return The path of the PDF file written, invisibly.
#' @details If `align` is set to TRUE, the function attempts to reorder the
#'   dendrogram leaves to align them better, making the graph cleaner and easier
#'   to interpret using the `untangle` function from the 'dendextend' package.
#'   The plot is saved as a PDF file with the specified filename, and the file
#'   extension ".pdf" is automatically added. The tanglegram is generated using
#'   the `tanglegram` function from the 'dendextend' package.
#'
#' @examples
#' \dontrun{
#' # Compare two clusterings of the same items, and save the tanglegram as tanglegram_plot.pdf
#' d <- dist(USArrests[1:10, ])
#' dends <- dendextend::dendlist(as.dendrogram(hclust(d, "complete")), as.dendrogram(hclust(d, "average")))
#' tangle_and_save(dends, "Complete linkage", "Average linkage", "tanglegram_plot",
#'                 width = 8, height = 6, line_width = 2)
#' }
#' @importFrom dendextend tanglegram untangle
#' @importFrom grDevices pdf dev.off
#' @export

tangle_and_save <- function (dend_list, title_a, title_b, filename, width, height, line_width, align = FALSE) {
  # attempts to reorder the dendrogram leaves to align them better, making the graph cleaner and easier to interpret
  if (align == TRUE) {
    dend_list <- dend_list %>% untangle(method = "labels")
    filename <- paste(filename, "-aligned", sep="")
  }

  # add the file extension
  filename <- paste(filename, ".pdf", sep="")

  #open a PDF device that will contain the plot
  pdf(file = filename, width = width, height = height)

  #plot the tanglegram
  tanglegram(dend_list, main_left = title_a, main_right = title_b,
             highlight_distinct_edges = FALSE, common_subtrees_color_branches = TRUE,
             lwd = line_width)

  #close the PDF device and return plots the screen
  dev.off()
  invisible(filename)
}
