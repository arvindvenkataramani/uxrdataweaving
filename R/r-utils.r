#' Default File Name for Console Output
#'
#' Return the default file name where console output is saved.
fconfilename = function() {
  return("console.txt")
}


#' Wait for User Input
#'
#' Prompts the user to continue or not by asking "Continue? y/n: " and returns the user's response.
#'
#' @return A character string of the user's response, either "y" or "n".
#' @export
userwait <- function() {
  answer <- readline("Continue? y/n: ")
  return(answer[1])
}

#' Append Data to File
#'
#' Appends the specified objects to a file with a custom separator between them. By default, this function appends to the file named 'console.txt'.
#'
#' @param ... Objects to be written to the file.
#' @param separator Character string to separate objects in the file; defaults to "" (no separator).
#' @seealso \code{\link{cat}} for the underlying implementation.
#' @export
fcat <- function(..., separator="") {
  cat(..., file = fconfilename(), sep = separator, append = TRUE)
}


#' Append Data with Newline
#'
#' Appends the specified objects to a file and adds a newline after the objects. By default, this function appends to the file named 'console.txt'.
#'
#' @param ... Objects to be written followed by a newline.
#' @seealso \code{\link{fcat}} for appending without automatic newline.
#' @export
fcatln <- function(...) {
  fcat(paste(...), "\n")
}


#' Replace Values in Data Table
#'
#' Replaces occurrences of \code{orig} with \code{new} in a data frame or matrix.
#'
#' @param dt Data frame or matrix in which to replace values.
#' @param orig The original value(s) to be replaced.
#' @param new The new value(s) to replace with.
#' @return A data frame or matrix with the values replaced.
#' @examples
#' \dontrun{
#' data(mtcars)
#' new_mtcars <- replace.values(mtcars, 21, 100)
#' }
#' @export
replace.values <- function(dt, orig, new) {
  return(apply(dt, c(1, 2), function(x) { if (x == orig) return(new) else return(x) }))
}


#' Replace Blank Values in Data Table
#'
#' Replaces \code{NA} or \code{NULL} values with a specified value in a data frame or matrix, defaulting to an empty string ("").
#'
#' @param dt Data frame or matrix to be processed.
#' @param value The value to use as a replacement for blank (NA or NULL) entries; defaults to an empty string.
#' @return A data frame or matrix with blank values replaced.
#' @examples
#' \dontrun{
#' data(mtcars)
#' mtcars_clean <- replace.blanks(mtcars)
#' }
#' @export
replace.blanks <- function(dt, value="") {
  return(apply(dt, c(1, 2), function(x) { if (is.na(x) || is.null(x)) return(value) else return(x) }))
}



#' Reverse Rows of Data Table
#'
#' Reverses the order of rows in a data frame or matrix and returns the modified data table.
#'
#' @param dt Data frame or matrix whose rows are to be reversed.
#' @return A data frame or matrix with rows in reverse order.
#' @examples
#' \dontrun{
#' data(iris)
#' reversed_iris <- reverse.rows(iris)
#' }
#' @export
reverse.rows <- function(dt) {
  return(dt[nrow(dt):1, ])
}

