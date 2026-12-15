
#' Spread Answers Stored Across Several Columns into One Column per Option
#'
#' Survey tools often export a ranking or "pick your top N" question as N
#' columns, each holding the code of the option chosen in that position (first
#' choice, second choice, ...). `map_colrange()` turns that into one column per
#' option, so each option can be counted, compared or correlated directly.
#'
#' For every row, each code found in the source columns points to a target
#' column: code `targetmin` goes to the first target column, `targetmin + 1` to
#' the second, and so on. That target cell is set to `value`, or with
#' `value = "rank"`, to the position of the source column the code came from (1
#' for the first source column, 2 for the second, ...).
#'
#' @param dt A data frame holding both the source columns and the (usually
#'   empty) target columns.
#' @param sourcecolstart Integer. Index of the first source column.
#' @param sourcerange Integer. How many consecutive source columns there are.
#' @param targetcolstart Integer. Index of the first target column, the one
#'   for option code `targetmin`.
#' @param targetrange Integer. How many consecutive target columns there are:
#'   one per possible option.
#' @param value What to write into each matched target cell: any value (for
#'   example `1`, `TRUE` or `"x"`), or the string `"rank"` to write the source
#'   position instead.
#' @param targetmin Integer. The option code that maps to the first target
#'   column. Defaults to 1; use 0 if options are numbered from 0.
#' @return `dt`, a data frame of the same shape, with the target cells filled
#'   in. Cells for options nobody chose are left as they were.
#' @details Source cells that are `NA`, empty or only whitespace are skipped,
#'   and the number skipped is reported. Codes must be whole numbers from
#'   `targetmin` to `targetmin + targetrange - 1`; anything else stops with an
#'   error naming the row and column, so mistyped data can't silently land in
#'   the wrong column. Prints a one-line summary when it finishes.
#' @family survey data functions
#' @export
#' @author Arvind Venkataramani
#' @examples
#' # Two participants ranked their top 2 of 3 features (codes 1-3).
#' # Columns 3-5 will hold each feature's rank.
#' answers <- data.frame(first = c(3, 1), second = c(1, NA),
#'                       feature1 = NA, feature2 = NA, feature3 = NA)
#' map_colrange(answers, sourcecolstart = 1, sourcerange = 2,
#'              targetcolstart = 3, targetrange = 3, value = "rank")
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
  cat("Finished processing", nr, "rows")
  if (blankcount) cat(", skipping", blankcount, "empty cells")
  cat("\n")

  return(dt)
}

#' Spread a Multi-Select Answer Stored in One Cell into One Column per Option
#'
#' Multi-select ("check all that apply") questions are often exported as a
#' single cell listing the chosen option codes, such as `"1,3,5"`.
#' `map_delim()` turns that into one column per option, so each option can be
#' counted, compared or correlated directly.
#'
#' Each code in a cell points to a target column: code `targetmin` goes to the
#' first target column, `targetmin + 1` to the second, and so on. That target
#' cell is set to `value`, or with `value = "rank"`, to the code's position in
#' the list (1 for the first code listed, 2 for the second, ...), which suits
#' ranking questions exported as an ordered list.
#'
#' @param dt A data frame holding both the source column and the (usually
#'   empty) target columns.
#' @param sourcecol Integer. Index of the column holding the delimited codes.
#'   It may be character, numeric (a single code per cell) or factor.
#' @param targetcolstart Integer. Index of the first target column, the one
#'   for option code `targetmin`.
#' @param targetrange Integer. How many consecutive target columns there are:
#'   one per possible option.
#' @param value What to write into each matched target cell: any value (for
#'   example `1`, `TRUE` or `"x"`), or the string `"rank"` to write the list
#'   position instead.
#' @param targetmin Integer. The option code that maps to the first target
#'   column. Defaults to 1; use 0 if options are numbered from 0.
#' @param sep String. The delimiter between codes in a cell. Defaults to `","`.
#' @return `dt`, a data frame of the same shape, with the target cells filled
#'   in. Cells for options not chosen are left as they were.
#' @details Cells that are `NA`, empty or only whitespace are skipped, and the
#'   number skipped is reported. Codes are read as decimal numbers, ignoring
#'   surrounding spaces, so `"08"` is 8. An item that is not a number (such as
#'   the empty item in `"1,,2"`) is skipped with a warning, because it can make
#'   ranks unreliable. A code listed twice in one cell gives a warning, and the
#'   later position wins. Codes must be whole numbers from `targetmin` to
#'   `targetmin + targetrange - 1`; anything else stops with an error naming the
#'   row. Prints a one-line summary when it finishes.
#' @family survey data functions
#' @export
#' @author Arvind Venkataramani
#' @examples
#' # "Which features do you use?" with options 1-3, exported as one column.
#' answers <- data.frame(used = c("1,3", "2", ""),
#'                       feature1 = NA, feature2 = NA, feature3 = NA)
#' map_delim(answers, sourcecol = 1, targetcolstart = 2, targetrange = 3, value = 1)
#'
#' # The same cells read as a ranking: the first code listed gets rank 1.
#' map_delim(answers, 1, 2, 3, value = "rank")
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
  cat("Finished processing", nr, "rows")
  if (blankcount) cat(", skipping", blankcount, "empty cells")
  cat("\n")

  return(dt)
}

# TRUE for NA, NULL, or a string that is empty or only whitespace
is_blank_cell = function(x) {
  length(x) == 0 || is_blank(x)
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
