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

#' Count Answers, Blanks or a Specific Value
#'
#' Counts how often a value occurs in a vector, or in each column (or row) of a
#' data frame or matrix. Typical uses: how many participants answered each
#' question (`"nonblanks"`), how many skipped it (`"blanks"`), or how many
#' chose each option after [map_delim()] or [map_colrange()] has spread the
#' answers into one column per option.
#'
#' A blank is `NA`, an empty string, or a string of only whitespace, the same
#' definition [replace.blanks()] and the `map_*` functions use.
#'
#' @param dt A vector (including factors and Dates), data frame, or matrix.
#' @param value What to count: `"nonblanks"` (the default), `"blanks"`, or any
#'   other value, which is matched exactly; `NA` cells never match.
#' @param bycolumns Logical. For a data frame or matrix, count per column
#'   (`TRUE`, the default) or per row (`FALSE`). Ignored for vectors.
#' @return For a vector, a single number. For a data frame or matrix (whatever
#'   its number of rows), a numeric vector with one count per column (or per
#'   row), named by the column (or row) names.
#' @details Reports what it is counting with a message; wrap the call in
#'   [suppressMessages()] to silence it.
#' @family survey data functions
#' @seealso [countvalues.vector()] and [countvalues.matrix()], which this
#'   function calls.
#' @examples
#' # Survey responses: one row per participant
#' responses <- data.frame(age = c(34, NA, 51),
#'                         role = c("designer", "", "researcher"),
#'                         satisfaction = c(4, 5, 4))
#' countvalues(responses, "nonblanks")       # answers per question
#' countvalues(responses, "blanks", FALSE)   # questions skipped per participant
#' countvalues(responses$satisfaction, 4)    # how many gave a 4
#' @export
countvalues = function(dt, value="nonblanks", bycolumns=TRUE) {
  if (is.data.frame(dt) || length(dim(dt)) == 2)
    return(countvalues.matrix(dt, value, bycolumns))
  return(countvalues.vector(dt, value))
}

#' Count a Value in a Vector
#'
#' The one-dimensional case of [countvalues()]: counts how often a value, a
#' blank or a non-blank occurs in a vector. A data frame is treated as one long
#' vector of all its cells.
#'
#' @param dt A vector (including factors and Dates), or a data frame to count
#'   across all of its cells.
#' @param value What to count: `"blanks"`, `"nonblanks"`, or any other value.
#' @param checkfunc Optional. A vectorised function returning 1 for each
#'   element to count and 0 otherwise; built from `value` when `NULL`. Mainly
#'   for internal use.
#' @return A single number: the count of `value` within `dt`.
#' @examples
#' vec <- c(1, NA, 3, 4, NA, 6)
#' countvalues.vector(vec, "nonblanks")  # 4
#' countvalues.vector(vec, "blanks")     # 2
#' countvalues.vector(vec, 3)            # 1
#' @family survey data functions
#' @export
countvalues.vector = function(dt, value, checkfunc=NULL) {
  if (is.data.frame(dt)) dt = unlist(dt, use.names = FALSE)
  if(is.null(checkfunc)) checkfunc = get_checkfunction(value)
  return(sum(checkfunc(dt)))
}

#' Count a Value in Each Column or Row
#'
#' The two-dimensional case of [countvalues()]: counts how often a value, a
#' blank or a non-blank occurs in each column (or each row) of a data frame or
#' matrix. Each data frame column is checked with its own type.
#'
#' @param dt A data frame or matrix.
#' @param value What to count: `"blanks"`, `"nonblanks"`, or any other value.
#' @param bycolumns Logical. Count per column (`TRUE`, the default) or per
#'   row (`FALSE`).
#' @return A numeric vector with one count per column (or row), named by the column (or row) names.
#' @examples
#' mat <- matrix(c(1, NA, 2, NA, 3, 4), nrow = 2)
#' countvalues.matrix(mat, "blanks", TRUE)  # c(1, 1, 0): blanks by column
#' countvalues.matrix(mat, "blanks", FALSE) # c(0, 2): blanks by row
#' countvalues.matrix(mat, 2, TRUE)         # c(0, 1, 0): '2's by column
#' @family survey data functions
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
