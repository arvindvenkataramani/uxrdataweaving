# FUNCTION
# given a value that is one of "blanks", "nonblanks", or some other value
# returns a vectorised function giving 1 for each element that matches and 0 otherwise.
# a blank is NA, or a string that is empty or only whitespace (see is_blank)
get_checkfunction = function(value) {
  checkfunc = NULL
  if (identical(value, "nonblanks")) {
    message("Counting nonblanks")
    checkfunc = function(x) { return(as.numeric(!is_blank(x))) }
  }
  else if (identical(value, "blanks")) {
    message ("Counting blanks")
    checkfunc = function(x) { return(as.numeric(is_blank(x))) }
  }
  else {
    message("Counting instances of ", value)
    checkfunc = function(x) { return(as.numeric(!is.na(x) & x == value)) } # NA never matches
  }
  return(checkfunc)
}

#' Count Occurrences of a Specified Value in Data Structures
#'
#' Given a vector, data frame, or matrix, this function counts the number of times a specified value occurs.
#' The function can handle "blanks", "nonblanks", or any other value. A blank is `NA`, an empty string, or a
#' string of only whitespace.
#'
#' @param dt A vector (including factors and Dates), data frame, or matrix in which to count the occurrences of `value`.
#' @param value The value to count within `dt`; defaults to "nonblanks". Can be "blanks", "nonblanks", or any other value.
#' @param bycolumns Logical; if TRUE, counts by columns when `dt` is a matrix or data frame, otherwise counts by rows.
#' @return For a vector, a single number. For a matrix or data frame (whatever its number of rows), a numeric
#'   vector with one count per column (or per row when `bycolumns` is FALSE), named by the column (or row) names.
#' @examples
#' vec <- c(1, NA, 3, 4, NA, 6)
#' countvalues(vec, "nonblanks")  # 4
#' countvalues(vec, "blanks")     # 2
#' countvalues(vec, 3)            # 1
#'
#' mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
#' countvalues(mat, "blanks", TRUE)  # c(1, 1, 0), one count per column
#' countvalues(mat, "blanks", FALSE) # c(0, 2), one count per row
#' @export
countvalues = function(dt, value="nonblanks", bycolumns=TRUE) {
  if (is.data.frame(dt) || length(dim(dt)) == 2)
    return(countvalues.matrix(dt, value, bycolumns))
  return(countvalues.vector(dt, value))
}

#' Count Instances of a Specified Value in a Vector
#'
#' This function counts the number of times a specified value occurs in a vector.
#'
#' @param dt Input data which will be treated as a vector. It can be of any class that is coercible to a vector.
#' @param value The value to count in `dt`. Can be "blanks", "nonblanks", or any other value.
#' @param checkfunc An optional vectorised function that returns 1 for each element to count and 0 otherwise.
#' If not provided, one is built from `value`.
#' @return A single number: the count of `value` within `dt`.
#' @examples
#' vec <- c(1, NA, 3, 4, NA, 6)
#' countvalues.vector(vec, "nonblanks")  # 4
#' countvalues.vector(vec, "blanks")     # 2
#' countvalues.vector(vec, 3)            # 1
#' @export
countvalues.vector = function(dt, value, checkfunc=NULL) {
  if (is.data.frame(dt)) dt = unlist(dt, use.names = FALSE)
  if(is.null(checkfunc)) checkfunc = get_checkfunction(value)
  return(sum(checkfunc(dt)))
}

#' Count Instances of a Specified Value in a Matrix or Data Frame
#'
#' Counts the instances of a specified value in each column (or row) of a matrix or data frame.
#'
#' @param dt A matrix or data frame in which to count the occurrences of `value`.
#' @param value The value to count within `dt`; can be "blanks", "nonblanks", or any other value.
#' @param bycolumns Logical; determines the dimension along which to count:
#'                  if TRUE (default), counts are performed by columns; if FALSE, by rows.
#' @return A numeric vector with one count per column (or row), named by the column (or row) names.
#' @examples
#' mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
#' countvalues.matrix(mat, "blanks", TRUE)  # c(1, 1, 0): blanks by column
#' countvalues.matrix(mat, "blanks", FALSE) # c(0, 2): blanks by row
#' countvalues.matrix(mat, 2, TRUE)         # c(0, 1, 0): '2's by column
#' @export
countvalues.matrix = function(dt, value, bycolumns=TRUE) {
  checkfunc = get_checkfunction(value)
  # one column at a time, so each column keeps its own type
  hits = if (is.data.frame(dt)) vapply(dt, checkfunc, numeric(nrow(dt)))
         else apply(dt, 2, checkfunc)
  hits = matrix(hits, nrow = nrow(dt), dimnames = list(rownames(dt), colnames(dt)))
  if (bycolumns) counts = colSums(hits) else counts = rowSums(hits)
  return(counts)
}
