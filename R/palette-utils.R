#' Get a Ready-Made Colour Palette
#'
#' Returns colours from three well-designed palette collections: RColorBrewer,
#' viridis (perceptually uniform and colour-blind friendly) and wesanderson.
#' Use the result wherever ggplot2 takes a vector of colours, such as
#' [ggplot2::scale_fill_manual()], or as the `palette` of [plot_dendrogram()].
#' To browse the options, see [plot_all_nice_palettes()].
#'
#' @param family The palette collection: `"RColorBrewer"` (the default),
#'   `"viridis"` or `"wesanderson"`.
#' @param name The palette's name within the collection, such as `"Dark2"`,
#'   `"magma"` or `"Zissou1"`. For viridis, any name in
#'   [get_viridis_palette_names()].
#' @param ncolours Integer. How many colours to return. Defaults to 8.
#' @param type `"discrete"` (the default) or `"continuous"`. Only matters for
#'   wesanderson, where `"continuous"` interpolates between the palette's
#'   colours.
#' @param reverse Logical. If `TRUE`, returns the colours in reverse order.
#'   Defaults to `FALSE`.
#' @return A character vector of `ncolours` hex colour codes.
#' @details Viridis palettes are continuous ramps, so any number of colours
#'   works and `type` makes no difference. RColorBrewer palettes have between
#'   8 and 12 colours: asking for fewer than 3 returns the first ones, and
#'   asking for more than the palette has returns its maximum with a warning.
#'   For wesanderson, asking for more colours than the palette has switches to
#'   `"continuous"` automatically. An unknown family or name is an error.
#' @family palette functions
#' @examples
#' get_palette()                                # 8 colours from RColorBrewer "Dark2"
#' get_palette("viridis", "magma", 5)
#' get_palette("wesanderson", "Zissou1", 3, reverse = TRUE)
#'
#' library(ggplot2)
#' votes <- data.frame(feature = c("Search", "Filters", "Export"), n = c(12, 9, 4))
#' ggplot(votes, aes(feature, n, fill = feature)) +
#'   geom_col() +
#'   scale_fill_manual(values = get_palette("RColorBrewer", "Set2", 3))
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

#' List the Viridis Palettes
#'
#' The names [get_palette()] accepts for `family = "viridis"`, with the option
#' letter each corresponds to in [viridis::viridis()] and the ggplot2
#' `scale_*_viridis_*()` functions.
#'
#' @return A data frame with one row per palette and two character columns:
#'   `name` (such as `"magma"`) and `option` (such as `"A"`).
#' @family palette functions
#' @examples
#' get_viridis_palette_names()
#' @export
get_viridis_palette_names <- function() {
  # in the same order as the option variable
  return(data.frame(
    name = c("magma", "inferno", "plasma", "viridis", "cividis", "rocket", "mako", "turbo"),
    option = LETTERS[1:8]
  ))
}

#' Show Every Available Palette at Once
#'
#' Draws the RColorBrewer, viridis and wesanderson palettes side by side, so
#' you can pick colours for a chart. Each panel's subtitle shows how to use
#' that collection in ggplot2.
#'
#' @return The combined plot (a patchwork object), invisibly. It is also
#'   printed. Save it with [ggplot2::ggsave()]; it reads best at a large size,
#'   such as 3840 x 2160 pixels.
#' @family palette functions
#' @seealso [plot_brewer_palettes()], [plot_viridis_palettes()] and
#'   [plot_wesanderson_palettes()] for one collection at a time.
#' @examples
#' plot_all_nice_palettes()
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


#' Show the Wes Anderson Palettes
#'
#' Draws every palette in the wesanderson package, one row each, so you can
#' compare them.
#'
#' @return A ggplot object. Print it to draw the plot, or add ggplot2 layers
#'   and themes first.
#' @family palette functions
#' @examples
#' plot_wesanderson_palettes()
#' @importFrom wesanderson wes_palette wes_palettes
#' @export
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

#' Show the Viridis Palettes
#'
#' Draws every viridis palette as a continuous ramp, one row each, so you can
#' compare them. These palettes are perceptually uniform and readable by
#' people with common forms of colour blindness.
#'
#' @return A ggplot object. Print it to draw the plot, or add ggplot2 layers
#'   and themes first.
#' @family palette functions
#' @examples
#' plot_viridis_palettes()
#' @importFrom viridis viridis
#' @export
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


#' Show the RColorBrewer Palettes
#'
#' Draws every RColorBrewer palette at its full size, one row each. Unlike
#' [RColorBrewer::display.brewer.all()], the result is a ggplot object, so it
#' can be themed and combined with other plots.
#'
#' @return A ggplot object. Print it to draw the plot, or add ggplot2 layers
#'   and themes first.
#' @family palette functions
#' @examples
#' plot_brewer_palettes()
#' @importFrom RColorBrewer brewer.pal brewer.pal.info
#' @export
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

#' Preview a Set of Colours
#'
#' Draws a vector of colours as a row of tiles, to check a palette before
#' using it in a chart.
#'
#' @param palette_colors Character vector of colours: names (`"red"`) or hex
#'   codes (`"#1B9E77"`), such as the output of [get_palette()].
#' @param palette_name String shown in the title, "Display of `palette_name`".
#'   Defaults to `"Custom Palette"`.
#' @return A ggplot object. Print it to draw the plot.
#' @family palette functions
#' @examples
#' plot_palette(c("red", "green", "blue", "yellow"), palette_name = "Primary-ish")
#' plot_palette(get_palette("viridis", "mako", 6), palette_name = "mako")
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
