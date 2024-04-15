library(stringi)


# FUNCTION
# given a value that is one of "blanks", "nonblanks", or some other numeric value
# returns a comparison function that is appropriate for that type of value
# TODO extend this to string comparisons
get_checkfunction = function(value) {
  # identify what to count, and set the value check function appropriately
  checkfunc = NULL
  if (value == "nonblanks") { 
    message("Counting nonblanks")
    checkfunc = function(x) { return(1 - as.numeric(is.na(x))) } 
  }
  else if (value == "blanks") {
    message ("Counting blanks")
    checkfunc = function(x) { return (as.numeric(is.na(x))) }
  }
  else {
    message("Counting instances of ", value)
    checkfunc = function(x) { if (is.na(x)) return(0) else return(as.numeric(x==value)) } # comparisons with NA don't work
  }
  return(checkfunc)
}

#' Count Occurrences of a Specified Value in Data Structures
#'  
#' Given a vector, dataframe, or matrix, this function counts the number of times a specified value occurs.
#' The function can handle "blanks", "nonblanks", or a numeric value. It can be configured to count by columns
#' or rows. When provided a matrix or dataframe, returning a vector of counts. For a vector, it returns a single integer.
#' 
#' -- why return a vector? i don't remember why I made it that way
# 
#' @param dt A vector, dataframe, or matrix in which to count the occurrences of `value`.
#' @param value The value to count within `dt`; defaults to "nonblanks". Can be "blanks", "nonblanks", or a numeric value.
#' @param bycolumns Logical; if TRUE, counts by columns when `dt` is a matrix or dataframe, otherwise counts by rows.
#' @return Depending on the input data structure:
#'         - For a vector, returns an integer count of `value`.
#'         - For a matrix or dataframe, returns a vector of counts by the specified dimension (`bycolumns`).
#' @details
#' - Why a vector of counts is returned for a matrix/dataframe: The function is designed to provide a flexible and
#'   comprehensive overview, allowing for quick aggregation and summary statistics which are essential for analysis.
#' @examples
#' vec <- c(1, NA, 3, 4, NA, 6)
#' countvalues(vec, "nonblanks")  # Returns 4
#' countvalues(vec, "blanks")     # Returns 2
#' countvalues(vec, 3)            # Returns 1
#'
#' mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
#' countvalues(mat, "blanks", TRUE)  # Returns c(1, 1) for columns
#' countvalues(mat, "blanks", FALSE) # Returns c(1, 1) for rows
#' @export

countvalues = function(dt, value="nonblanks", bycolumns=TRUE) {
  output = NULL
  if (bycolumns) countingby = "columns" else countingby = "rows"
  dims = NULL
  
  if (is.vector(dt)) dims = 1
  else if (is.data.frame(dt) || is.matrix(dt) || is.array(dt)) {
    if( nrow(dt) > 1 && ncol(dt) > 1) dims = 2 else dims = 1
  }
  
  if (dims == 1) {
    output = countvalues.vector(dt, value)
  }
  else if (dims == 2) {
    message("\nReceived a matrix, counting by ", countingby)
    output = countvalues.matrix(dt, value)
  }
  return(output)
}

#' Count Instances of a Specified Value in a Vector
#'
#' This function counts the number of times a specified value occurs in a vector.
#' It utilizes a check function to determine the presence of the value, which enhances efficiency,
#' especially when called repeatedly within loops, by avoiding redundant definitions of the check function.
#'
#' @param dt Input data which will be treated as a vector. It can be of any class that is coercible to a vector.
#' @param value The value to count in `dt`. Can be "blanks", "nonblanks", or a numeric value.
#' @param checkfunc An optional function parameter that determines how values are checked against `value`.
#' If not provided, `get_checkfunction(value)` is used to generate this function.
#' @return An integer count of `value` within `dt`.
#' @details
#' The function forces the input data into vector form, ensuring uniformity in processing and the accuracy of count results.
#' Utilizing a pre-defined or externally provided `checkfunc` optimizes performance when this function is used in iterative processes.
#' @examples
#' vec <- c(1, NA, 3, 4, NA, 6)
#' countvalues.vector(vec, "nonblanks")  # Returns 4
#' countvalues.vector(vec, "blanks")     # Returns 2
#' countvalues.vector(vec, 3)            # Returns 1
#' # Using an external check function
#' custom_check = get_checkfunction("nonblanks")
#' countvalues.vector(vec, "nonblanks", custom_check)  # Efficiently returns 4
#' @export

countvalues.vector = function(dt, value, checkfunc=NULL) {
  dt = as.vector(as.matrix(dt)) # force conversion to a vector whatever the original class was
  count = 0

  if(is.null(checkfunc)) checkfunc = get_checkfunction(value)
  
  # count instances
  for (i in dt) count = count + checkfunc(i)
  return (count)
}




#' Count Instances of a Specified Value in a Matrix
#'
#' Counts the instances of a specified value in a matrix, returning a vector of integer counts.
#' The function can count across either columns or rows as specified.
#'
#' @param dt A matrix in which to count the occurrences of `value`.
#' @param value The value to count within `dt`; can be "blanks", "nonblanks", or a numeric value.
#' @param bycolumns Logical; determines the dimension along which to count:
#'                  if TRUE (default), counts are performed by columns; if FALSE, by rows.
#' @return A matrix where each element in the specified dimension (row or column) contains the count of `value`.
#' @details
#' Utilizes a check function obtained from `get_checkfunction` to perform the counts, optimizing performance by reusing this
#' function across multiple counts. This is especially beneficial for large matrices.
#' @examples
#' mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
#' countvalues.matrix(mat, "blanks", TRUE)  # Returns matrix(c(1, 1)) counting blanks by columns
#' countvalues.matrix(mat, "blanks", FALSE) # Returns matrix(c(1, 1)) counting blanks by rows
#' countvalues.matrix(mat, 2, TRUE)         # Returns matrix(c(0, 1)) counting '2's by columns
#' @export

countvalues.matrix = function(dt, value, bycolumns=TRUE) {
  checkfunc = get_checkfunction(value)
  if (bycolumns == TRUE) {
    results = matrix(nrow=1, ncol=ncol(dt))
    for (i in 1:ncol(dt)) {
      results[1,i] = countvalues.vector(dt[,i], value, checkfunc)
    }
  }
  else {
    results = matrix(nrow=nrow(dt), ncol=1)
    for (i in 1:nrow(dt)) {
      results[i,1] = countvalues.vector(dt[i,], value, checkfunc)
    }
  }
  return (results)
}

