# Session helpers that attach groups of commonly used packages.
# These are not part of the uxrdataweaving package; source this file from an analysis:
#   source("path/to/uxrdataweaving/scripts/loadlib.r")
#   loadlib.dataio()
# Note: 'graph' (loadlib.networks) is on Bioconductor, not CRAN: BiocManager::install("graph")

#' Load Libraries for Data Input/Output Operations
#'
#' Loads libraries required for handling Excel files, Google Sheets, and various other tabular data formats. This function prepares the environment for data input and output operations, facilitating work with both local and cloud-based data storage systems.
#'
#' @details Packages Loaded:
#' - openxlsx: For Excel file operations
#' - googlesheets4: For interfacing with Google Sheets
#' - readr: For reading rectangular data formats
#' - readxl: For reading Excel files
loadlib.dataio = function() {
  # Provides functions to read, write and edit Excel files
  print("Loading openxlsx for Excel file operations.")
  library(openxlsx)

  # Interface to Google Sheets for reading and writing data
  print("Loading googlesheets4 for interfacing with Google Sheets.")
  library(googlesheets4)

  # Fast and friendly way to read rectangular data (like csv, tsv, and fwf)
  print("Loading readr for reading rectangular data.")
  library(readr)

  # Read Excel files (.xlsx and .xls) into R easily
  print("Loading readxl to read Excel files.")
  library(readxl)
}


#' Load Libraries for Data Transformation
#'
#' Loads libraries used for transforming data including reshaping, matrix operations, and ensuring compatibility between plyr and dplyr in the context of ggplot2 usage. This function supports a wide range of data transformation tasks.
#'
#' @details Packages Loaded:
#' - Matrix: For working with dense and sparse matrix classes and methods
#' - reshape2: For reshaping data
#' - plyr: For data manipulation (loaded before dplyr to avoid namespace issues)
#' - dplyr: For data manipulation
#' - tidyverse: For a collection of data manipulation packages
loadlib.dataxform = function() {
  # Sparse and Dense Matrix Classes and Methods
  print("Loading Matrix for working with dense and sparse matrix classes.")
  library(Matrix)

  # Flexibly reshape data
  print("Loading reshape2 for data reshaping.")
  library(reshape2)

  # Tools for splitting, applying, and combining data
  print("Loading plyr for data manipulation before dplyr to avoid namespace issues with ggplot2.")
  library(plyr)

  # A Grammar of Data Manipulation
  print("Loading dplyr for data manipulation.")
  suppressPackageStartupMessages(library(dplyr))

  # Easily Install and Load the 'Tidyverse'
  print("Loading tidyverse for an easy-to-use collection of data manipulation packages.")
  suppressPackageStartupMessages(library(tidyverse))
}


#' Load Libraries for Graphics
#'
#' This function loads libraries essential for creating graphics in R. It includes ggplot2 for creating complex custom graphics, alongside various packages that provide additional graphical features and color palettes.
#'
#' @details Packages Loaded:
#' - ggplot2: For creating elegant data visualisations using the grammar of graphics
#' - GGally: To extend ggplot2
#' - ggplotAssist: For 'ggplot2'-based data exploration
#' - colorspace: To provide color palettes
#' - viridis: For colorblind-friendly color palettes
#' - RColorBrewer: For color palettes based on Brewer's color schemes
#' - wesanderson: For Wes Anderson themed color palettes
loadlib.graphics = function() {
  # Create Elegant Data Visualisations Using the Grammar of Graphics
  print("Loading ggplot2 for data visualisation.")
  library(ggplot2)

  # Extension to ggplot2
  print("Loading GGally to extend ggplot2.")
  library(GGally)

  # For 'ggplot2'-based data exploration
  print("Loading ggplotAssist as a graphical user interface for ggplot2.")
  library(ggplotAssist)

  # # ggplotify to convert plot objects to ggplot objects
  # print("Loading ggplotify to convert plot objects to ggplot objects.")
  # library(ggplotify)

  # patchwork to layout multiple plots together
  print("Loading patchwork to layout multiple plots together.")
  library(patchwork)


  # Provides color palettes
  print("Loading colorspace for color palette management.")
  library(colorspace)

  # Colorblind-friendly color palettes
  print("Loading viridis for colorblind-friendly color palettes.")
  library(viridis)

  # Color palettes based on Brewer's color schemes
  print("Loading RColorBrewer for Brewer's color schemes.")
  library(RColorBrewer)

  # Wes Anderson themed color palettes
  print("Loading wesanderson for Wes Anderson themed color palettes.")
  library(wesanderson)
}


#' Load Libraries for Dendrogram Visualization
#'
#' Loads libraries necessary for creating and manipulating dendrograms. This function supports various operations on phylogenetic data and enhances dendrogram visualization with advanced formatting options.
#'
#' @details Packages Loaded:
#' - ape: For analyses of phylogenetics and evolution
#' - ggdendro: For creating dendrograms using ggplot2
#' - dendextend: For extending dendrogram objects (loaded quietly)
#' - rpart: For recursive partitioning and regression trees
#' - RFLPtools: For genetic data analysis and sim2dist calculations
#' - factoextra: For extracting and visualizing the results of multivariate data analyses
loadlib.dendro = function() {
  # Analyses of Phylogenetics and Evolution
  print("Loading ape for analyses of phylogenetics and evolution.")
  library(ape)

  # Create Dendrograms and Tree Diagrams Using 'ggplot2'
  print("Loading ggdendro for creating dendrograms using ggplot2.")
  library(ggdendro)

  # Extending Dendrogram Objects in R
  print("Loading dendextend for advanced dendrogram manipulation.")
  suppressPackageStartupMessages(library(dendextend))

  # Recursive Partitioning and Regression Trees
  print("Loading rpart for recursive partitioning and regression trees.")
  library(rpart)

  # Tools to Analyse RFLP Data
  print("Loading RFLPtools for RFLP analysis and sim2dist calculations.")
  library(RFLPtools)

  # Extract and Visualize the Results of Multivariate Data Analyses
  print("Loading factoextra for extracting results of multivariate data analyses.")
  library(factoextra)
}


#' Load Libraries for Network Analysis
#'
#' This function loads essential libraries for network analysis, providing tools to work with complex network data structures including graphs and social network analysis.
#'
#' @details Packages Loaded:
#' - graph: For handling graph data structures
#' - igraph: For network analysis and graph operations
#' - qgraph: For visualizing and analyzing networks; specifically, psychological networks
loadlib.networks = function() {
  # Data Structures for Graphs
  print("Loading graph for handling graph data structures.")
  library(graph)

  # Network Analysis and Graph Theory
  print("Loading igraph for network analysis and graph operations.")
  library(igraph)

  # Plotting Methods for Psychometric Networks
  print("Loading qgraph for visualizing and analyzing psychological networks.")
  library(qgraph)
}


#' Load Libraries for Statistical Graphs
#'
#' Loads libraries used for creating statistical graphs. This function provides tools for multivariate and univariate analysis visualization using advanced plotting systems.
#'
#' @details Packages Loaded:
#' - lattice: For high-level data visualization
#' - MASS: For modern Applied Statistics with S
#' - corrplot: For visualizing a correlation matrix
loadlib.graphs = function() {
  # High-level Data Visualization Techniques
  print("Loading lattice for high-level data visualization.")
  library(lattice)

  # Modern Applied Statistics with S
  print("Loading MASS for statistical methods.")
  library(MASS)

  # Visualization of a Correlation Matrix
  print("Loading corrplot for visualizing correlation matrices.")
  library(corrplot)
}


#' Load All Necessary Libraries
#'
#' A wrapper function that sequentially loads all packages referenced in this
#' packace. This includes packages required for the entire range of data
#' handling from input/output to advanced visualizations and statistical
#' analyses.
#'
#' Calls all of the loadlib. functions for
#' dataio
#' dataxform
#' graphics
#' dendro
#' networks
#' graphs
#'
loadlib.all = function() {
  loadlib.dataio()
  loadlib.dataxform()
  loadlib.graphics()
  loadlib.dendro()
  loadlib.networks()
  loadlib.graphs()
}

