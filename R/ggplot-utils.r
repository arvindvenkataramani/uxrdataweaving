#' Plot a Dendrogram of Clustered Cards or Items
#'
#' Draws a hierarchical clustering, such as cards clustered by how often
#' participants grouped them, as a ggplot dendrogram. Optionally colours the
#' branches and labels by cluster, so the groups that emerge from a card sort
#' are easy to see and name.
#'
#' For more layout options, try `factoextra::fviz_dend()` from the factoextra package.
#'
#' @param dendrogram The clustering to plot: an `hclust` object (from
#'   [stats::hclust()]) or a `dendrogram`.
#' @param orientation `"horizontal"` (the default; labels on the right, easiest
#'   to read for long card names) or `"vertical"`.
#' @param nclusters Integer. How many clusters to colour. Defaults to 1, which
#'   colours nothing.
#' @param palette Character vector of colours, one per cluster. Defaults to
#'   `nclusters` colours from the RColorBrewer "Dark2" palette, interpolated if
#'   more than 8 are needed. See [get_palette()].
#' @param text_size Number. Label text size. Defaults to 10.
#' @param line_width Number. Branch line width. Defaults to 1.
#' @param hang_labels Logical. If `TRUE`, labels hang below their branch
#'   instead of all lining up at the baseline. Defaults to `FALSE`.
#' @param hang_height Number. How far labels hang when `hang_labels` is
#'   `TRUE`. Defaults to 0.2.
#' @param data_name String describing the data, used in the title
#'   "Dendrogram of `data_name`". Useful when comparing several card sorts or
#'   participant groups. Defaults to `"card sort data"`.
#'
#' @return A ggplot object. Print it to draw the plot, or add ggplot2 layers
#'   and themes to it first. The subtitle states the number of clusters when
#'   `nclusters` is more than 1.
#' @family card sorting functions
#' @examples
#' clusters <- hclust(dist(USArrests[1:10, ]))
#' plot_dendrogram(clusters, nclusters = 3, data_name = "ten US states")
#'
#' # Vertical, with hanging labels and a custom palette
#' plot_dendrogram(clusters, orientation = "vertical", nclusters = 3,
#'                 palette = get_palette("viridis", "viridis", 3),
#'                 hang_labels = TRUE, hang_height = 0.3)
#'
#' @import magrittr
#' @import ggplot2
#' @importFrom dendextend set as.ggdend theme_dendro
#' @importFrom stats as.dendrogram
#' @importFrom grDevices colorRampPalette
#' @export
plot_dendrogram <- function(dendrogram, orientation = "horizontal",
                            nclusters = 1, palette = NULL,
                            text_size = 10, line_width = 1,
                            hang_labels = FALSE, hang_height = 0.2,
                            data_name = "card sort data") {

  if (is.null(palette)) {
    palette <- if (nclusters <= 8) get_palette("RColorBrewer", "Dark2", nclusters)
               else colorRampPalette(get_palette("RColorBrewer", "Dark2", 8))(nclusters)
  }

  # convert to dendrogram object and set basic parameters
  dend <- as.dendrogram(dendrogram) %>%
    set("branches_lwd", line_width) %>%
    set("labels_cex", text_size/10)

  # if clusters are specified, set colour properties for both branches/segments and labels
  if (nclusters > 1) {
    dend <- dend %>%
      set("branches_k_color", value = palette, k=nclusters) %>%
      set("labels_colors", value = palette, k=nclusters)
  }

  # if hang is specified
  if (hang_labels == TRUE) {
    dend <- dend %>%
      set("hang_leaves", value = hang_height)
  }


  # convert to ggplot-applicable object
  gdend <- dend %>% as.ggdend()

  # check deisred orientation and use the correct ggplot() call that seems to
  # work. this needs to happen because for some idioting reason coord_flip()
  # keeps the text labels horizontal while rotating the graph, resulting in an
  # unreadable mess
  if (orientation == "horizontal") {
    gdend <- gdend %>% ggplot(horiz = TRUE)
  } else {
    gdend <- gdend %>% ggplot()
  }

  label_title = paste("Dendrogram of ", data_name)
  label_subtitle = ifelse(nclusters > 1, paste("Grouped into ", nclusters, " clusters"), "")


  # apply theme and move the graph around so it's easier to read and edit
  gdend <- gdend +
    theme_dendro() +
    theme(plot.margin = margin(t=10, r=50, b=10, l=5)) +
    labs(title = label_title,
         subtitle = label_subtitle)
  return(gdend)
}


# plot_dendrogram_grouped <- function(hc, orientation = "horizontal", groups = 1, palette = get_palette(n = groups), text_size = 10, line_width = 1) {
#
#   # Step 1: Convert hclust object to dendrogram
#   dendro <- as.dendrogram(hc)
#
#   # Step 2: Extract dendrogram segments and labels data
#   dendro_data <- dendro_data(dendro, type = "rectangle")
#
#   # Step 3: If groups > 1, cut the dendrogram and apply the color palette to both segments and labels
#   if (groups > 1) {
#     dendro_cut <- cut(dendro, groups)
#
#     plot <- ggplot() +
#       geom_segment(data = dendro_data$segments, aes(x = x, y = y, xend = xend, yend = yend, color = as.factor(dendro_cut)), size = line_width) +
#       geom_text(data = dendro_data$labels, aes(x = x, y = y, label = label, color = as.factor(dendro_cut)), size = text_size, hjust = 0, vjust = 0) +
#       scale_color_manual(values = palette)
#   } else {
#     # Step 4: If groups <= 1, plot without cutting and without applying color palette to segments
#     plot <- ggplot() +
#       geom_segment(data = dendro_data$segments, aes(x = x, y = y, xend = xend, yend = yend), size = line_width) +
#       geom_text(data = dendro_data$labels, aes(x = x, y = y, label = label), size = text_size, hjust = 0, vjust = 0)
#   }
#
#   # Step 5: Rotate plot if orientation is horizontal
#   if (orientation == "horizontal") {
#     plot <- plot + coord_flip()
#   }
#
#   # Step 6: Customize plot
#   plot <- plot +
#     scale_y_reverse(expand = c(0.2, 0)) +
#     theme(legend.position = "none") +
#     theme_dendro()
#
#   return(plot)
# }

