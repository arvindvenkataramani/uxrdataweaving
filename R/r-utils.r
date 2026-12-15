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
#' Replaces occurrences of `orig` with `new` in a vector, matrix or data frame.
#'
#' @param dt Vector, matrix or data frame in which to replace values.
#' @param orig The original value(s) to be replaced. `NA` may be one of them.
#' @param new The single value to replace them with.
#' @return An object of the same shape as `dt`: a data frame stays a data frame and
#'   a matrix stays a matrix. Each data frame column keeps its type unless `new`
#'   requires a broader one (for example a character `new` in a numeric column).
#'   For factors, matching levels are renamed to `new`.
#' @examples
#' replace.values(c(1, 21, NA), c(21, NA), 0)
#' head(replace.values(mtcars, 21, 100))
#' @export
replace.values <- function(dt, orig, new) {
  replace_in = function(x) {
    if (is.factor(x)) {
      levels(x)[levels(x) %in% orig] = new
      return(x)
    }
    hit = x %in% orig
    if (any(hit)) x[hit] = new
    x
  }
  if (is.data.frame(dt)) {
    dt[] = lapply(dt, replace_in)
    return(dt)
  }
  return(replace_in(dt))
}


#' Replace Blank Values in Data Table
#'
#' Replaces blank entries in a vector, matrix or data frame with a specified value,
#' defaulting to an empty string (""). A blank is `NA`, an empty string, or a string
#' of only whitespace, the same definition the `map_*` and `countvalues` functions use.
#'
#' @param dt Vector, matrix or data frame to be processed.
#' @param value The value to put in place of blank entries; defaults to an empty string.
#' @return An object of the same shape as `dt`: a data frame stays a data frame and
#'   a matrix stays a matrix. Columns without blanks are left untouched. A column
#'   that has blanks takes the type needed to hold `value`, so with the default `""`
#'   a numeric column with `NA`s becomes character (without padding). For factors,
#'   `value` is added as a level.
#' @examples
#' replace.blanks(c("a", "", NA))
#' replace.blanks(data.frame(n = c(1, NA), s = c("x", " ")), "-")
#' @export
replace.blanks <- function(dt, value="") {
  fill = function(x) {
    hit = is_blank(x)
    if (!any(hit)) return(x)
    if (is.factor(x)) {
      levels(x) = union(levels(x), as.character(value))
      x[hit] = as.character(value)
      return(x)
    }
    x[hit] = value
    x
  }
  if (is.data.frame(dt)) {
    dt[] = lapply(dt, fill)
    return(dt)
  }
  return(fill(dt))
}



#' Reverse Rows of Data Table
#'
#' Reverses the order of rows in a data frame, matrix or two-way table, or the order
#' of elements in a vector.
#'
#' @param dt Data frame, matrix, table or vector to reverse.
#' @return An object of the same shape and class as `dt`, in reverse row order.
#'   One-column data frames stay data frames, and zero-row inputs come back empty.
#' @examples
#' reverse.rows(head(iris, 3))
#' reverse.rows(1:3)
#' @export
reverse.rows <- function(dt) {
  if (is.null(dim(dt))) return(rev(dt))
  return(dt[rev(seq_len(nrow(dt))), , drop = FALSE])
}


# vectorised test for blank entries: NA, or a string (or factor level) that is empty or only whitespace
is_blank = function(x) {
  blank = is.na(x)
  if (is.character(x) || is.factor(x)) blank = blank | trimws(as.character(x)) == ""
  if (is.matrix(x)) dim(blank) = dim(x)
  blank
}
