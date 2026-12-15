#' Read a CSV or Excel File into a Data Frame
#'
#' One call for the two formats survey and research tools usually export. The
#' file type is chosen from the extension (`.csv` or `.xlsx`, in any case).
#'
#' @param filename Path to the file.
#' @param sheet For `.xlsx` files, the sheet to read, by number or name.
#'   Defaults to the first sheet. Ignored for CSV files.
#' @param replaceblanks Currently ignored. To fill in blank cells after
#'   importing, use [replace.blanks()].
#' @param stringsAsFactors Logical. For CSV files, whether text columns become
#'   factors. Defaults to `FALSE`. Ignored for `.xlsx` files.
#' @return A data frame with one row per data row of the file.
#' @details CSV files are read with [utils::read.csv()], so empty text cells
#'   arrive as `""` and empty numeric cells as `NA`. Excel files are read with
#'   [openxlsx::read.xlsx()] using its defaults: the first row holds column
#'   names, and completely empty rows and columns are dropped. Dropped columns
#'   shift the positions of later columns, which matters for functions that
#'   take column numbers, such as [map_delim()]. Any other extension is an
#'   error.
#' @family file input/output functions
#' @examples
#' path <- tempfile(fileext = ".csv")
#' write.csv(data.frame(participant = c("P1", "P2"), score = c(4, 5)),
#'           path, row.names = FALSE)
#' importdata(path)
#' @importFrom openxlsx read.xlsx
#' @importFrom utils read.csv tail
#' @export
importdata = function(filename, sheet=1, replaceblanks=FALSE, stringsAsFactors=FALSE) {
  # use the appropriate read function given the file extension
  filetype = tolower(tail(strsplit(filename, ".", fixed=TRUE)[[1]], 1))
  if (filetype=="xlsx") {
    dt = as.data.frame(openxlsx::read.xlsx(filename, sheet))
  }
  else if(filetype=="csv") {
    dt = read.csv(filename, stringsAsFactors=stringsAsFactors)
  }
  else stop("I don't know how to import that kind of file")

  return(dt)
}

#' Save a Table as a CSV File
#'
#' Writes a data frame or matrix to a CSV file named `<prefix>_<name>.csv`.
#' Handy for saving intermediate and final tables from an analysis with
#' consistent file names.
#'
#' @param data The data frame or matrix (including a two-way table) to save.
#' @param name The name used in the file name. If left empty, it is taken from
#'   the expression passed as `data`: `savedata(results)` uses `"results"`, and
#'   `savedata(study$results)` uses the part after the last `$`.
#' @param prefix Text put before the name, separated by `_`. Defaults to
#'   `"data"`. It may include a folder, as in `file.path("output", "table")`.
#' @return The path of the CSV file written, invisibly.
#' @details The file is written with [utils::write.csv()] into the working
#'   directory (unless `prefix` includes a folder), replacing any file of the
#'   same name. Row names are written as the first column, and `NA` is written
#'   as an empty cell. Anything other than a data frame or matrix is an error.
#'   Reports the file name with a message.
#' @family file input/output functions
#' @examples
#' results <- data.frame(feature = c("A", "B"), votes = c(12, 7))
#' path <- savedata(results, prefix = file.path(tempdir(), "table"))
#' basename(path)  # "table_results.csv"
#' @importFrom utils write.csv
#' @export
savedata = function(data, name="", prefix="data") {
  if (name == "") {
    name = strsplit(deparse(substitute(data)), "$", fixed = TRUE)[[1]]
    name = name[length(name)]
  }
  if(!is.data.frame(data) && !is.matrix(data))
    stop(paste("Data '", name, "' is of type: ", typeof(data),
               ", can only write data frames or matrices to file", sep=""))

  filenamecsv = paste(paste(prefix, name, sep="_"), ".csv", sep="")
  filenamerda = paste(paste(prefix, name, sep="_"), ".rda", sep="")
  # message("Writing data to ", filenamerda, " and ", filenamecsv, sep="")
  message("Writing data to ", filenamecsv, sep="")

  write.csv(data, file=filenamecsv, na="")
  invisible(filenamecsv)
  # write(as.matrix(data), file=filenamerda)
}


data_set.initialize = function () {
  data_set.list <<- list()
  data_set.item_count <<- 0
  data_set.name <<- ""
}

data_set.add_item = function(dtname) {
  if (dtname %in% data_set.list) {
    message(c("'", dtname, "' is already in the data set"))
  }
  else {
    message(c("Added '", dtname, "' to data set"))
    data_set.item_count <<- data_set.item_count + 1
    data_set.list <<- c(data_set.list, dtname)
  }
}

data_set.add = function(dt) {
  if(length(dt) > 1)
    for (x in dt) data_set.add_item (x)
  else
    data_set.add_item (dt)
}

data_set.remove = function(dtname) {
  if ((dtname %in% data_set.list) != TRUE) stop(c("'", dtname, "' is not in data set"))
  data_set.list <<- data_set.list[data_set.list != dtname]
  data_set.item_count <<- data_set.item_count - 1
}

data_set.export = function () {
  message (paste("Exporting ", data_set.item_count, " data tables..."))
  for (dtname in data_set.list)
    savedata(get(dtname), dtname, prefix=data_set.name)
  message("... Done")
}
