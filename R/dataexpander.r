library(stringi)

#' Map Values from Source Columns to Target Columns Based on Conditions
#'
#' This function maps values from specified source columns in a data frame
#' to target columns based on the provided conditions. It is useful for re-assigning
#' values based on column indices and specific rules.
#' 
#' the number in the source column is the column to be mapped to
#' if value='rank' then the number stored is the is the position in source column range, else it is value

#'
#' @param dt A data frame containing the source and target columns.
#' @param sourcecolstart An integer indicating the starting index of the source columns.
#' @param sourcerange An integer specifying the number of consecutive columns to consider as source columns starting from `sourcecolstart`.
#' @param targetcolstart An integer indicating the starting index of the target columns.
#' @param targetrange An integer specifying the number of consecutive columns to consider as target columns starting from `targetcolstart`.
#' @param value The value to assign to the target column cells; can be a static value or 'rank' to assign ranking based on position in the source range.
#' @param targetmin The minimum column index in the target range that modifies the final column indices for assignment (defaults to 1).
#' @return A data frame with modified target columns based on the mapping rules.
#' @importFrom dplyr select mutate
#' @importFrom stringi stri_compare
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
  r = 1
  
  blankcount=0 # keep track of how many blank cells encountered
  
  # iterate over rows
  while (r <= nr) { 
    # iterate over columns in this row
    for (i in 0: (sourcerange - 1)) { # 'i' is a column shift; loop needs to start with the first source column
      c = sourcecolstart + i
      targetcol = dt[r, c][[1]]
      if (is.na(targetcol)) { blankcount = blankcount + 1; next(i)}
      if (targetcol > targetrange) 
        stop(paste("ERROR: Found value (", targetcol, ") greater than target range at row", r, " and column ", c))
      else {
        tc = targetcolstart + targetcol - targetmin
        if (stri_compare(value, "rank")) dt[r, tc] = value # value != 'rank'
        else dt[r, tc] = i + 1 # value = 'rank', record i as rank
        # cat(targetcol, " » [", r, ", ", targetcolstart + targetcol - targetmin, "] = ", value, "\n")
      }
    }
    r = r + 1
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
#' @param dt A data frame containing the source and target columns.
#' @param sourcecol An integer indicating the index of the source column containing delimited values.
#' @param targetcolstart An integer indicating the starting index of the target columns.
#' @param targetrange An integer specifying the number of consecutive columns to consider as target columns starting from `targetcolstart`.
#' @param value The value to assign to the target column cells; can be a static value or 'rank' to assign ranking based on item position within the delimited list.
#' @param targetmin The minimum column index in the target range that modifies the final column indices for assignment (defaults to 1).
#' @return A data frame with modified target columns based on the mapped values from the source column.
#' @importFrom dplyr select mutate
#' @importFrom stringi stri_compare
#' @export
#' @author Arvind Venkataramani
#' @examples
#' dt <- data.frame(matrix(ncol = 5, nrow = 3))
#' dt[1, 2] <- "1,3"
#' map_delim(dt, 2, 4, 2, "value")


map_delim = function(dt, sourcecol, targetcolstart, targetrange, value, targetmin=1) {
  if (missing(dt) || missing(sourcecol) ||
      missing(targetcolstart) || missing(targetrange) ||
      missing(value)) 
    stop("Missing arguments")
  if(ncol(dt) < (targetcolstart + targetrange - 1)) stop("Data frame has insufficient columns for the target range")
  nr = nrow(dt)
  r = 1
  
  blankcount=0 # keep track of how many blank cells encountered
  
  # iterate over rows
  for (r in 1:nr) {
    cell = dt[r, sourcecol][[1]]
    if (is.na(cell)) { blankcount = blankcount + 1; next(r)} # skip empty cells
    items = strsplit(cell, ",")[[1]]
    # iterate over columns in this row
    for (i in 1:length(items)) {
      targetcol = strtoi(items[i])
      if (is.na(targetcol)) { warning(paste("Found empty/missing number in row ", r, "; if values are ranked the data may be distorted."), call=FALSE); next(i) } # warn about empty items
      if (targetcol > targetrange)
        stop(paste("ERROR: Found value (", targetcol, ") greater than target range at row", r))
      else {
        tc = targetcolstart + targetcol - targetmin
        if (stri_compare(value, "rank")) dt[r, tc] = value # value != 'rank'
        else dt[r, tc] = i # value = 'rank', record i as rank
        # cat(targetcol, " » [", r, ", ", targetcolstart + targetcol - targetmin, "] = ", value, "\n")
      }
    }
  }
  cat("\nFinished processing", nr, "rows")
  if (blankcount) cat(", skipping", blankcount, "empty cells")
  
  return(dt)
}
