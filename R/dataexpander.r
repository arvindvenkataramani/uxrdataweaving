
#' Map Values from Source Columns to Target Columns Based on Conditions
#'
#' This function maps values from specified source columns in a data frame
#' to target columns based on the provided conditions. It is useful for re-assigning
#' values based on column indices and specific rules.
#'
#' the number in the source column is the column to be mapped to
#' if value='rank' then the number stored is the is the position in source column range, else it is value
#'
#' Cells that are `NA`, empty or only whitespace are skipped. Codes must be whole numbers
#' between `targetmin` and `targetmin + targetrange - 1`.
#'
#' @param dt A data frame containing the source and target columns.
#' @param sourcecolstart An integer indicating the starting index of the source columns.
#' @param sourcerange An integer specifying the number of consecutive columns to consider as source columns starting from `sourcecolstart`.
#' @param targetcolstart An integer indicating the starting index of the target columns.
#' @param targetrange An integer specifying the number of consecutive columns to consider as target columns starting from `targetcolstart`.
#' @param value The value to assign to the target column cells; can be a static value or 'rank' to assign ranking based on position in the source range.
#' @param targetmin The code that maps to the first target column (defaults to 1).
#' @return A data frame with modified target columns based on the mapping rules.
#' @export
#' @author Arvind Venkataramani
#' @examples
#' dt <- data.frame(matrix(ncol = 5, nrow = 3))
#' map_colrange(dt, 1, 2, 4, 2, "rank")
map_colrange = function(dt, sourcecolstart, sourcerange, targetcolstart, targetrange, value, targetmin=1) {
  if (missing(dt) || missing(sourcecolstart) || missing(sourcerange) ||
      missing(targetcolstart) || missing(targetrange) ||
      missing(value))
    stop("Missing arguments")
  if(ncol(dt) < (targetcolstart + targetrange - 1)) stop("Data frame has insufficient columns for the target range")
  nr = nrow(dt)
  use_rank = identical(value, "rank")

  blankcount=0 # keep track of how many blank cells encountered

  for (r in seq_len(nr)) {
    # 'i' is a column shift; loop needs to start with the first source column
    for (i in 0:(sourcerange - 1)) {
      c = sourcecolstart + i
      cell = dt[r, c][[1]]
      if (is_blank_cell(cell)) { blankcount = blankcount + 1; next }
      code = parse_code(cell)
      if (is.na(code)) stop(paste0("Found non-numeric value (", cell, ") at row ", r, " and column ", c))
      check_code(code, targetrange, targetmin, paste0("row ", r, " and column ", c))
      tc = targetcolstart + code - targetmin
      if (use_rank) dt[r, tc] = i + 1 # record position in the source range as rank
      else dt[r, tc] = value
    }
  }
  cat("\nFinished processing", nr, "rows")
  if (blankcount) cat(", skipping", blankcount, "empty cells")

  return(dt)
}

#' Map Delimited Values from a Source Column to Target Columns
#'
#' This function parses and maps delimited numeric values from a specified source column
#' in a data frame to target columns. It facilitates dynamic data reassignment based on
#' delimited values within single, source column cells.
#'
#' the delimited numbers are the columns to be mapped to
#' if parameter value='rank' then the number stored is the position in delimited list, else it is value
#'
#' Cells that are `NA`, empty or only whitespace are skipped. Items are read as decimal
#' numbers, ignoring surrounding whitespace; an item that is not a number is skipped with a
#' warning. Codes must be whole numbers between `targetmin` and `targetmin + targetrange - 1`.
#'
#' @param dt A data frame containing the source and target columns.
#' @param sourcecol An integer indicating the index of the source column containing delimited values.
#' @param targetcolstart An integer indicating the starting index of the target columns.
#' @param targetrange An integer specifying the number of consecutive columns to consider as target columns starting from `targetcolstart`.
#' @param value The value to assign to the target column cells; can be a static value or 'rank' to assign ranking based on item position within the delimited list.
#' @param targetmin The code that maps to the first target column (defaults to 1).
#' @param sep The delimiter between items in a cell (defaults to ",").
#' @return A data frame with modified target columns based on the mapped values from the source column.
#' @export
#' @author Arvind Venkataramani
#' @examples
#' dt <- data.frame(matrix(ncol = 5, nrow = 3))
#' dt[1, 2] <- "1,3"
#' map_delim(dt, 2, 3, 3, "value")
map_delim = function(dt, sourcecol, targetcolstart, targetrange, value, targetmin=1, sep=",") {
  if (missing(dt) || missing(sourcecol) ||
      missing(targetcolstart) || missing(targetrange) ||
      missing(value))
    stop("Missing arguments")
  if(ncol(dt) < (targetcolstart + targetrange - 1)) stop("Data frame has insufficient columns for the target range")
  nr = nrow(dt)
  use_rank = identical(value, "rank")

  blankcount=0 # keep track of how many blank cells encountered

  for (r in seq_len(nr)) {
    cell = dt[r, sourcecol][[1]]
    if (is_blank_cell(cell)) { blankcount = blankcount + 1; next }
    items = strsplit(as.character(cell), sep, fixed = TRUE)[[1]]
    seen = integer(0)
    for (i in seq_along(items)) {
      code = parse_code(items[i])
      if (is.na(code)) {
        warning(paste0("Found empty/missing number in row ", r, "; if values are ranked the data may be distorted."), call.=FALSE)
        next
      }
      check_code(code, targetrange, targetmin, paste0("row ", r))
      if (code %in% seen)
        warning(paste0("Value (", code, ") appears more than once in row ", r, "; the later position is kept."), call.=FALSE)
      seen = c(seen, code)
      tc = targetcolstart + code - targetmin
      if (use_rank) dt[r, tc] = i # record position in the delimited list as rank
      else dt[r, tc] = value
    }
  }
  cat("\nFinished processing", nr, "rows")
  if (blankcount) cat(", skipping", blankcount, "empty cells")

  return(dt)
}

# TRUE for NA, NULL, or a string that is empty or only whitespace
is_blank_cell = function(x) {
  length(x) == 0 || is.na(x) || (is.character(x) || is.factor(x)) && trimws(as.character(x)) == ""
}

# read one source cell or delimited item as a number; NA if it isn't one
parse_code = function(x) {
  x = trimws(as.character(x))
  if (x == "") return(NA_real_)
  suppressWarnings(as.numeric(x))
}

# stop unless code is a whole number inside the target range
check_code = function(code, targetrange, targetmin, where) {
  if (code != round(code))
    stop(paste0("Found value (", code, ") that is not a whole number at ", where))
  if (code < targetmin || code > targetmin + targetrange - 1)
    stop(paste0("Found value (", code, ") outside the target range ",
                targetmin, "-", targetmin + targetrange - 1, " at ", where))
}
