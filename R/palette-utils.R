#' Retrieve Color Palettes Based on Family and Name
#'
#' This function provides an interface to generate color palettes from various
#' sources including RColorBrewer, viridis, and wesanderson based on the
#' specified criteria. use with scale_fill_manual() in ggplot2 workflows
#'
#' @param family A string specifying the family of palettes to use
#'   ("RColorBrewer", "viridis", or "wesanderson").
#' @param name The name of the specific palette within the family to use. For
#'   "viridis", any name from [get_viridis_palette_names()].
#' @param ncolours The number of colors to return in the palette (defaults to
#'   8).
#' @param type The type of palette to generate, either "discrete" or
#'   "continuous" (defaults to "discrete").
#' @param reverse if TRUE reverses the palette colour order, FALSE by default
#' @return A plain character vector of `ncolours` colour values.
#' @details The function allows for the selection of palettes from the mentioned
#' families with robust error checking on input parameters. "viridis" family
#' palettes are continuous ramps, so `type` has no effect on them. For the
#' "wesanderson" family, if more colours are requested than the palette has,
#' the palette is automatically treated as continuous. For "RColorBrewer",
#' asking for fewer than 3 colours returns the first colours of the palette.
#' @examples
#' get_palette("RColorBrewer", "Set1", 5)  # Returns a discrete palette with 5 colors from the Set1 palette of RColorBrewer
#' get_palette("viridis", "magma", 10)      # Returns a discrete palette with 10 colors from the magma palette of viridis
#' get_palette("wesanderson", "Zissou1", 5) # Returns a discrete palette from the Zissou1 palette of wesanderson
#' @importFrom RColorBrewer brewer.pal brewer.pal.info
#' @importFrom utils head
#' @importFrom viridis viridis
#' @importFrom wesanderson wes_palette wes_palettes
#' @export

get_palette <- function(family = "RColorBrewer", name = "Dark2", ncolours = 8, type = "discrete", reverse = FALSE) {
  if (!type %in% c("discrete", "continuous")) {
    stop("Invalid palette type specified. Type must be one of 'discrete' or 'continuous'.")
  }

  if (family == "RColorBrewer") {
    if (name %in% rownames(brewer.pal.info)) {
      # brewer.pal returns at least 3 colours
      palette <- head(brewer.pal(max(3, ncolours), name), ncolours)
    } else {
      stop("Invalid palette name specified for RColorBrewer.")
    }
  } else if (family == "viridis") {
    valid_viridis_names <- get_viridis_palette_names()
    if (name %in% valid_viridis_names$name) {
      # viridis palettes are already continuous ramps, so type makes no difference
      palette <- viridis(ncolours, option = valid_viridis_names$option[valid_viridis_names$name==name])
    } else {
      stop("Invalid palette name specified for viridis.")
    }
  } else if (family == "wesanderson") {
    if (name %in% names(wes_palettes)) {
      # asking for more colours than the palette has needs interpolation
      if (ncolours > length(wes_palettes[[name]])) type <- "continuous"
      palette <- as.character(wes_palette(name, ncolours, type = type))
    } else {
      stop("Invalid palette name specified for wesanderson.")
    }
  } else {
    stop("Invalid palette family specified.")
  }

  if (reverse == TRUE) palette <- rev(palette)

  return(palette)
}

#' Convenience function to get documented viridis palette names with their
#' corresponding option letters
#'
#' @return a data frame containing 'name' and 'option' columns
#' @export
get_viridis_palette_names <- function() {
  # in the same order as the option variable
  return(data.frame(
    name = c("magma", "inferno", "plasma", "viridis", "cividis", "rocket", "mako", "turbo"),
    option = LETTERS[1:8]
  ))
}

#' plots all nice palettes for you to see
#'
#' @description
#' Plots RcolorBrewer, viridis, and wesanderson palettes so you can make good colour choices in your graphs. see
#'
#' @return The combined patchwork plot, invisibly. It is also printed.
#' @importFrom patchwork plot_layout
#' @export
plot_all_nice_palettes <- function() {
  # Call the functions to get ggplot objects
  brewer_plot <- plot_brewer_palettes()
  viridis_plot <- plot_viridis_palettes()
  wesanderson_plot <- plot_wesanderson_palettes()

  # Combine the plots into a single plot using patchwork
  combined_plot <- (brewer_plot + viridis_plot + wesanderson_plot) +
    plot_layout(guides = 'collect') & theme(legend.position = 'bottom')

  # Print the combined plot
  print(combined_plot)
  invisible(combined_plot)
}


#' Returns the Wes Anderson palettes in a ggplot object
#'
#' @description See \code{\link{plot_brewer_palettes}}
#'   and \code{\link{plot_viridis_palettes}} for comparable functions. see
#'   \code{\link{plot_all_nice_palettes}} for a convenience function that plots
#'   everything.
#'
#' @return a ggplot object. plot it or theme it as you please
#' @importFrom wesanderson wes_palette wes_palettes
#' @export
#'
plot_wesanderson_palettes <- function() {
  # Obtain all palette names from the wesanderson package
  palette_names <- names(wes_palettes)

  # Initialize an empty data frame for storing colors and their corresponding palette
  colors_df <- data.frame(palette = character(0), color = character(0), position = integer(0))

  # Loop through each palette and add its colors to the data frame
  for (palette_name in palette_names) {
    palette_colors <- wes_palette(palette_name)
    n_colors <- length(palette_colors)
    temp_df <- data.frame(palette = rep(palette_name, n_colors),
                          color = palette_colors,
                          position = seq_len(n_colors))
    colors_df <- rbind(colors_df, temp_df)
  }

  # Plot the palettes using ggplot2
  p <- ggplot(colors_df, aes(x = .data$position, y = .data$palette, fill = .data$color)) +
    geom_tile() +
    scale_fill_identity() +  # Use the actual colors in the 'color' column
    theme_minimal() +
    theme(axis.title = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          strip.background = element_blank(),
          strip.text.x = element_text(size = 10)) +
    labs(title = "Wes Anderson Color Palettes", y = "Palette Name", x = "",
         subtitle = "ggplot2: scale_*_manual() using wes_palette(name, n, type = c(\"discrete\", \"continuous\"))") +
    theme(plot.subtitle = element_text(size=8, colour = "grey50"))
  return(p)
}

#' Returns the viridis palettes in a ggplot object
#'
#' @description See \code{\link{plot_brewer_palettes}}
#'   and \code{\link{plot_wesanderson_palettes}} for comparable functions. see
#'   \code{\link{plot_all_nice_palettes}} for a convenience function that plots
#'   everything.
#'
#' @return a ggplot object. plot it or theme it as you please
#' @importFrom viridis viridis
#' @export
#'
plot_viridis_palettes <- function() {
  # Provided palette names and their corresponding options
  viridis_palettes <- get_viridis_palette_names()

  # Number of colors to show in each palette
  num_colors <- 256

  # Initialize an empty data frame for storing colors
  colors_df <- data.frame(palette = factor(character(0), levels = viridis_palettes$name),
                          color = character(0), position = integer(0))


  # Loop through each palette and retrieve colors using the correct option from the lookup
  for (i in seq_along(viridis_palettes$name)) {
    palette_name <- viridis_palettes$name[i]
    palette_option <- viridis_palettes$option[i]
    palette_colors <- viridis(n = num_colors, option = palette_option)

    temp_df <- data.frame(palette = factor(rep(palette_name, num_colors), levels = viridis_palettes$name),
                          color = palette_colors,
                          position = seq_len(num_colors))
    colors_df <- rbind(colors_df, temp_df)
  }

  # Plot the palettes using ggplot2
  p <-  ggplot(colors_df, aes(x = .data$position, y = .data$palette, fill = .data$color)) +
    geom_tile() +
    scale_fill_identity() +  # Use the actual colors in the 'color' column
    theme_minimal() +
    theme(axis.title = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          panel.spacing = unit(0.5, "lines"),
          strip.background = element_blank(),
          strip.text.x = element_text(size = 8)) +
    labs(title = "Viridis Color Palettes", y = "Palette Name", x = "",
         subtitle = "ggplot2: scale_*_viridis(option=\"A-H\") or scale_*_manual() using palettename(n)") +
    theme(plot.subtitle = element_text(size=8, colour = "grey50")) +
    scale_y_discrete(limits = rev(levels(colors_df$palette)))  # Reverse the order of the y-axis

  return(p)
}


#' returns the RColorBrewer palettes as a ggplot object
#'
#' @description Yes I know display.brewer.all exists but it's ugly and it can't
#'   be combined with other palettes. see \code{\link{plot_viridis_palettes}}
#'   and \code{\link{plot_wesanderson_palettes}} for comparable functions. see
#'   \code{\link{plot_all_nice_palettes}} for a convenience function that plots
#'   everything.
#'
#' @return a ggplot object. plot it or theme it as you please
#' @importFrom RColorBrewer brewer.pal brewer.pal.info
#' @export
#'
plot_brewer_palettes <- function() {
  # Retrieve all palette names correctly
  palette_names <- rownames(brewer.pal.info)

  # Initialize an empty data frame for storing colors
  # Ensure 'palette' column is ordered as in 'brewer.pal.info'
  colors_df <- data.frame(palette = factor(character(0), levels = rownames(brewer.pal.info)),
                          color = character(0),
                          position = integer(0))


  # Loop through each palette and add its colors to the data frame
  for (palette_name in palette_names) {
    n_colors <- brewer.pal.info[palette_name, "maxcolors"]
    palette_colors <- brewer.pal(n_colors, palette_name)
    temp_df <- data.frame(palette = factor(rep(palette_name, n_colors), levels = rownames(brewer.pal.info)),
                          color = palette_colors,
                          position = seq_len(n_colors))
    colors_df <- rbind(colors_df, temp_df)
  }

  # Plot the palettes using ggplot2
  p <- ggplot(colors_df, aes(x = .data$position, y = .data$palette, fill = .data$color)) +
    geom_tile() +
    scale_fill_identity() +  # Use the actual colors in the 'color' column
    theme_minimal() +
    theme(axis.title = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          panel.spacing = unit(0.5, "lines"),
          strip.background = element_blank(),
          strip.text.x = element_text(size = 8)) +
    labs(title = "RColorBrewer Palettes", y = "Palette Name", x = "",
         subtitle = "ggplot2: scale_*_brewer(palette=\"name\") or scale_*_manual() using brewer.pal(n, name==\"name\")") +
    theme(plot.subtitle = element_text(size=8, colour = "grey50"))

  return(p)
}

#' Plot Custom Palette
#'
#' This function generates a plot to display a custom color palette.
#'
#' @param palette_colors A character vector containing the colors of the custom palette.
#' @param palette_name A string specifying the name of the custom palette (defaults to "Custom Palette").
#' @return A ggplot object representing the custom color palette plot.
#' @details
#' The function creates a data frame containing the colors and their order, then uses ggplot2 to generate a plot
#' displaying the custom color palette as colored tiles. The plot title is set to "Display of `palette_name`".
#'
#' @examples
#' # Create and plot a custom palette
#' my_palette <- c("red", "green", "blue", "yellow")
#' plot_palette(my_palette, palette_name = "My Custom Palette")
#' @importFrom ggplot2 ggplot geom_tile scale_fill_identity labs theme_void theme element_text
#' @export
plot_palette <- function(palette_colors, palette_name = "Custom Palette") {
  # Create a data frame containing the colors and their order
  colors_df <- data.frame(
    palette = rep(palette_name, length(palette_colors)),
    color = palette_colors,
    position = seq_along(palette_colors)
  )

  # Create the ggplot object using the colors data frame
  p <- ggplot(colors_df, aes(x = .data$position, y = .data$palette, fill = .data$color)) +
    geom_tile() +  # Use tiles to create the color blocks
    scale_fill_identity() +  # Use the actual colors specified in the 'color' column
    labs(title = paste("Display of", palette_name), x = NULL, y = NULL) +
    theme_void() +  # Use a minimalistic theme
    theme(legend.position = "none",  # No legend necessary
          plot.title = element_text(hjust = 0.5))  # Center the plot title

  # Return the ggplot object
  return(p)
}
