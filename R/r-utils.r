# the file fcat() and fcatln() append to, in the working directory
fconfilename = function() {
  return("console.txt")
}


#' Pause and Ask Whether to Continue
#'
#' Prints `Continue? y/n: ` and waits for the user to type an answer. Useful
#' for stepping through a long analysis script one stage at a time, for
#' example `if (userwait() == "n") stop("stopped by user")`.
#'
#' @return The text the user typed, as a single string. It is not checked, so
#'   it may be something other than `"y"` or `"n"`. In a non-interactive
#'   session it returns `""` immediately.
#' @family console helpers
#' @export
#' @examples
#' \dontrun{
#' if (userwait() == "n") stop("stopped by user")
#' }
userwait <- function() {
  answer <- readline("Continue? y/n: ")
  return(answer[1])
}

#' Append Output to a Log File
#'
#' Writes its arguments to `console.txt` in the working directory, adding to
#' the end of the file. Use it to keep a running log of results or debugging
#' output that would otherwise scroll off the console.
#'
#' @param ... Objects to write, as for [cat()].
#' @param separator String placed between the objects. Defaults to `""`, so
#'   objects are written with nothing between them.
#' @return `NULL`, invisibly. Called for its side effect of writing to the file.
#' @family console helpers
#' @seealso [cat()], which does the writing.
#' @export
#' @examples
#' \dontrun{
#' fcat("Participants analysed: ", 12)
#' fcatln("Done.")
#' }
fcat <- function(..., separator="") {
  cat(..., file = fconfilename(), sep = separator, append = TRUE)
}


#' Append a Line to a Log File
#'
#' Like [fcat()], but joins its arguments with spaces (as [paste()] does) and
#' ends the line, so each call adds one line to `console.txt`.
#'
#' @param ... Objects to write on one line, joined with spaces.
#' @return `NULL`, invisibly. Called for its side effect of writing to the file.
#' @family console helpers
#' @export
#' @examples
#' \dontrun{
#' fcatln("Participants analysed:", 12)  # writes "Participants analysed: 12"
#' }
fcatln <- function(...) {
  fcat(paste(...), "\n")
}


#' Recode Values in a Table or Vector
#'
#' Replaces every occurrence of one or more values with a new value, across a
#' whole data frame, matrix or vector. Useful for recoding survey answers, such
#' as turning `"N/A"` and `"-"` into `NA`, or `99` ("prefer not to say") into
#' `NA` before averaging.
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
#' @family data cleaning functions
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


#' Fill In Blank Cells
#'
#' Replaces blank entries in a vector, matrix or data frame with a specified value,
#' defaulting to an empty string (""). A blank is `NA`, an empty string, or a string
#' of only whitespace, the same definition the `map_*` and `countvalues` functions use.
#' Use it to give skipped questions one consistent marker, such as `""`,
#' `"no answer"` or `0`.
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
#' @family data cleaning functions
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



#' Reverse the Row Order of a Table
#'
#' Reverses the order of rows in a data frame, matrix or two-way table, or the order
#' of elements in a vector. Handy before a horizontal bar chart, which draws
#' the first row at the bottom: reversing puts the first category at the top.
#'
#' @param dt Data frame, matrix, table or vector to reverse.
#' @return An object of the same shape and class as `dt`, in reverse row order.
#'   One-column data frames stay data frames, and zero-row inputs come back empty.
#' @examples
#' reverse.rows(head(iris, 3))
#' reverse.rows(1:3)
#' @family data cleaning functions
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
