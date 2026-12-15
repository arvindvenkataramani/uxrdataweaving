#' Compare Two Dendrograms Side by Side and Save as PDF
#'
#' Draws a tanglegram: two dendrograms facing each other, with lines joining
#' the same item in each. Use it to compare how two groups of participants
#' sorted the same cards, or how two clustering methods group the same data.
#' Crossing lines show where the two disagree.
#'
#' The plot is written straight to a PDF file, because base-graphics
#' tanglegrams can't be saved from an R Markdown or notebook chunk.
#' [This guide](https://cran.r-project.org/web/packages/dendextend/vignettes/dendextend.html#tanglegram)
#' to the dendextend package explains how to read a tanglegram.
#'
#' @param dend_list The two dendrograms to compare: a [dendextend::dendlist()]
#'   or a list of two `dendrogram` objects. Both should contain the same
#'   labels.
#' @param title_a,title_b Titles for the left and right dendrograms.
#' @param filename File name for the PDF, without the `.pdf` extension. May
#'   include a folder.
#' @param width,height Size of the PDF page, in inches.
#' @param line_width Number. Width of the dendrogram branches.
#' @param align Logical. If `TRUE`, first reorders the leaves of both
#'   dendrograms to reduce crossing lines (with [dendextend::untangle()]), and
#'   adds `-aligned` to the file name. Defaults to `FALSE`.
#' @return The path of the PDF file written, invisibly.
#' @details Branches shared by both dendrograms are coloured to highlight the
#'   subtrees they have in common. dendextend does that colouring with the
#'   colorspace package, which is installed with this one. An existing file of
#'   the same name is replaced.
#' @family card sorting functions
#' @examples
#' # Two clusterings of the same items
#' d <- dist(USArrests[1:10, ])
#' dends <- dendextend::dendlist(as.dendrogram(hclust(d, "complete")),
#'                               as.dendrogram(hclust(d, "average")))
#' path <- tangle_and_save(dends, "Complete linkage", "Average linkage",
#'                         file.path(tempdir(), "linkage-comparison"),
#'                         width = 8, height = 6, line_width = 2, align = TRUE)
#' basename(path)  # "linkage-comparison-aligned.pdf"
#' @importFrom dendextend tanglegram untangle
#' @importFrom grDevices pdf dev.off
#' @importFrom colorspace rainbow_hcl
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
