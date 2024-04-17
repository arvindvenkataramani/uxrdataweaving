#' Retrieve Color Palettes Based on Family and Name
#'
#' This function provides an interface to generate color palettes from various sources including RColorBrewer, viridis, and wesanderson based on the specified criteria.
#'
#' @param family A string specifying the family of palettes to use ("RColorBrewer", "viridis", or "wesanderson").
#' @param name The name of the specific palette within the family to use.
#' @param ncolours The number of colors to return in the palette (defaults to 8).
#' @param type The type of palette to generate, either "discrete" or "continuous" (defaults to "discrete").
#' @return A character vector of color values forming the palette.
#' @details
#' The function allows for the selection of palettes from the mentioned families with robust error checking on input parameters.
#' For "viridis" family palettes, there is a coercion feature to turn discrete palettes into continuous ones if requested.
#' Note that for the "wesanderson" family, if more than 5 colors are requested, the palette is automatically treated as continuous.
#' @examples
#' get_palette("RColorBrewer", "Set1", 5)  # Returns a discrete palette with 5 colors from the Set1 palette of RColorBrewer
#' get_palette("viridis", "magma", 10)      # Returns a discrete palette with 10 colors from the magma palette of viridis
#' get_palette("wesanderson", "Zissou1", 5) # Returns a discrete palette from the Zissou1 palette of wesanderson
#' @importFrom RColorBrewer brewer.pal
#' @importFrom grDevices colorRampPalette
#' @importFrom viridis viridis magma inferno plasma
#' @importFrom wesanderson wes_palette
#' @export

get_palette <- function(family = "RColorBrewer", name = "Dark2", ncolours = 8, type = "discrete") {
  if (!type %in% c("discrete", "continuous")) {
    stop("Invalid palette type specified. Type must be one of 'discrete' or 'continuous'.")
  }

  if (family == "RColorBrewer") {
    if (name %in% rownames(brewer.pal.info)) {
      return(brewer.pal(ncolours, name))
    } else {
      stop("Invalid palette name specified for RColorBrewer.")
    }
  } else if (family == "viridis") {
    valid_viridis_names <- c("viridis", "magma", "inferno", "plasma")
    if (name %in% valid_viridis_names) {
      palette <- viridis::get(name)(ncolours)
      if (type == "continuous") {
        warning("Coercing viridis palette to continuous using colorRampPalette.")
        palette <- colorRampPalette(palette)(ncolours)
      }
      return(palette)
    } else {
      stop("Invalid palette name specified for viridis.")
    }
  } else if (family == "wesanderson") {
    if (name %in% names(wes_palettes)) {
      # If ncolours > 5, always use continuous palette
      if (ncolours > 5) type <- "continuous"
      palette <- wes_palette(name, ncolours, type = type)
      return(palette)
    } else {
      stop("Invalid palette name specified for wesanderson.")
    }
  } else {
    stop("Invalid palette family specified.")
  }
}

# get_ggpalette <- function(family = "RColorBrewer", name = "Dark2", scale = "continuous", type = "colour", n = NULL) {
#   if (family == "viridis") {
#     if (type == "colour") {
#       return(scale_color_viridis(option = name))
#     } else if (type == "fill") {
#       return(scale_fill_viridis(option = name))
#     } else {
#       stop("Invalid type parameter")
#     }
#   } else if (family == "RColorBrewer") {
#     if (scale == "continuous") {
#       if (type == "colour") {
#         return(scale_color_brewer(palette = name))
#       } else if (type == "fill") {
#         return(scale_fill_brewer(palette = name))
#       } else {
#         stop("Invalid type parameter")
#       }
#     } else if (scale == "discrete") {
#       if (type == "colour") {
#         return(scale_colour_brewer(palette = name, type = "qual", aesthetics = "colour", na.value = "grey50"))
#       } else if (type == "fill") {
#         return(scale_fill_brewer(palette = name, type = "qual", aesthetics = "fill", na.value = "grey50"))
#       } else {
#         stop("Invalid type parameter")
#       }
#     } else {
#       stop("Invalid scale parameter")
#     }
#   } else if (family == "wesanderson") {
#     if (type == "colour") {
#       return(scale_color_manual(values = wesanderson::wes_palette(name = name, n = n)))
#     } else if (type == "fill") {
#       return(scale_fill_manual(values = wesanderson::wes_palette(name = name, n = n)))
#     } else {
#       stop("Invalid type parameter")
#     }
#   } else {
#     stop("Invalid palette family")
#   }
# }


#' convenience function to plot a dendrogram given an hclust object
#'
#' This function takes a dendrogram object and returns a ggplot object that can
#' be piped with further operators. calling the function directly or invoking
#' the object will generate the plot. You can customize the dendrogram's
#' orientation, the number of clusters, color palette, text size, line width,
#' and label hanging.
#'
#' For a more complex version, try \code{\link[factoextra]{fviz_dend}}
#'
#' @param dendrogram An object of class `hclust` or `dendrogram` to be plotted.
#' @param orientation A string specifying the orientation of the dendrogram
#'   plot. Either "horizontal" or "vertical". The default is "horizontal".
#' @param nclusters An integer indicating the number of clusters to highlight.
#'   Default is 1.
#' @param palette A color palette to use for branches and labels when
#'   `nclusters` is greater than 1. Default is the output of `getPalette(n =
#'   groups)`.
#' @param text_size A numeric value specifying the text size for dendrogram
#'   labels. Default is 10.
#' @param line_width A numeric value specifying the width of the dendrogram
#'   branches. Default is 1.
#' @param hang_labels A logical indicating whether to hang the labels at the
#'   leaves. Default is FALSE.
#' @param hang_height A numeric specifying how much to hang the labels by.
#'   Effective only if `hang_labels` is TRUE. Default is 0.2.
#' @param data_name a string describing the data set, useful if you have
#'   multiple populations or card sorts to compare. This is used to construct
#'   the dendrogram chart title
#'
#' @return A `ggplot` object representing the dendrogram plot.
#'
#' @examples
#' # Assuming `hc` is an hclust object derived from hierarchical clustering
#' dend <- as.dendrogram(hc)
#' plot_dendrogram(dendrogram = dend, orientation = "horizontal", nclusters = 3,
#'                 palette = RColorBrewer::brewer.pal(3, "Set1"), text_size = 12, line_width = 2,
#'                 hang_labels = TRUE, hang_height = 0.3)
#'
#' @import magrittr
#' @import ggplot2
#' @importFrom dendextend set ggdend
#' @importFrom ggplot2 ggplot theme margin
#' @export
plot_dendrogram <- function(dendrogram, orientation = "horizontal",
                            nclusters = 1, palette = getPalette(n = groups),
                            text_size = 10, line_width = 1,
                            hang_labels = FALSE, hang_height = 0.2,
                            data_name = "card sort data") {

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

