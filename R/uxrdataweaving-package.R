#' uxrdataweaving: Data Tools for UX Research
#'
#' Helpers for the data-wrangling steps that come up again and again in UX
#' research: reshaping survey answers, summarising card sorts, cleaning blank
#' cells, parsing timestamps, and choosing colours for charts. Functions take
#' and return ordinary data frames, matrices and vectors, so they fit into any
#' R workflow.
#'
#' @section Survey data:
#' Turn multi-select and ranking answers into one column per option, then
#' count them.
#' * [map_delim()]: one cell listing codes (`"1,3,5"`) to one column per option.
#' * [map_colrange()]: several "choice" columns to one column per option.
#' * [countvalues()]: answers, blanks or a specific value per column or row.
#'
#' @section Card sorting:
#' * [compute_similarity_matrix()]: how often each pair of cards was grouped together.
#' * [plot_dendrogram()]: draw the clustered cards, coloured by cluster.
#' * [tangle_and_save()]: compare two dendrograms side by side.
#'
#' @section Cleaning tables:
#' * [replace.blanks()]: give blank cells one consistent value.
#' * [replace.values()]: recode values across a whole table.
#' * [reverse.rows()]: flip row order, for example before a horizontal bar chart.
#'
#' @section Reading and saving files:
#' * [importdata()]: read a CSV or Excel file.
#' * [savedata()]: save a table as a consistently named CSV file.
#'
#' @section Times and dates:
#' * [compose_time()], [strip_timezone()] and [column.replace.str2time()]: turn exported date and time text into timestamps.
#' * [calc_speed()]: speed between consecutive rows of a time-stamped log.
#'
#' @section Colour palettes:
#' * [get_palette()]: colours from RColorBrewer, viridis or wesanderson.
#' * [plot_all_nice_palettes()] and [plot_palette()]: preview palettes.
#'
#' @section Conventions:
#' * **Same shape in, same shape out.** A data frame comes back as a data
#'   frame, a matrix as a matrix, a vector as a vector, and data frame columns
#'   keep their types.
#' * **Blank** means `NA`, an empty string, or a string of only whitespace,
#'   everywhere in the package.
#' * Functions that process many rows print a one-line summary when they
#'   finish; functions that count report what they are counting with a message.
#'
#' @keywords internal
"_PACKAGE"
