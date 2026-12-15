#' Import Data from File
#'
#' This function reads data from a file into R, supporting various file formats such as XLSX and CSV.
#'
#' @param filename The path to the file to be imported.
#' @param sheet The sheet number (for XLSX files) or name (for CSV files) to read from (defaults to 1).
#' @param replaceblanks Logical; determines whether blank values should be replaced with NA (defaults to FALSE).
#' @param stringsAsFactors Logical; determines whether character vectors should be converted to factors (defaults to FALSE).
#' @return A data frame containing the imported data.
#' @details
#' The function automatically detects the file type based on the extension and uses the appropriate read function.
#' Supported file types include XLSX and CSV. If the file type is not recognized, an error is thrown.
#'
#' For XLSX files, the `openxlsx::read.xlsx` function from the 'openxlsx' package is used to read the data.
#' For CSV files, the standard `read.csv` function is utilized.
#'
#' @examples
#' \dontrun{
#' # Importing data from an XLSX file
#' xlsx_data <- importdata("data.xlsx", sheet = 2)
#'
#' # Importing data from a CSV file, converting strings to factors
#' csv_data <- importdata("data.csv", stringsAsFactors = TRUE)
#' }
#'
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

#' Save Data to Files
#'
#' This function saves data to files in CSV and RDA formats, with customizable naming options.
#'
#' @param data The data to be saved, expected to be a data frame or matrix.
#' @param name An optional name for the data, used in the file names if provided.
#' If not specified, the name is derived from the variable name used when calling the function.
#' @param prefix A prefix to prepend to the file names (defaults to "data").
#' @return The path of the CSV file written, invisibly.
#' @details
#' The function saves the input data to two files: one in CSV format and another in RDA format.
#' The CSV file is suitable for interoperability with other software, while the RDA file preserves
#' the data structure for use within R.
#'
#' If the `name` parameter is not provided, the function attempts to extract the name of the data variable
#' from the calling environment. If the data type is not compatible with saving (not a data frame or matrix),
#' an error is thrown.
#'
#' @examples
#' \dontrun{
#' # Saving a data frame to files with custom name and prefix
#' savedata(mtcars, name = "mydata", prefix = "results")
#'
#' # Saving a matrix to files with automatic name extraction
#' my_matrix <- matrix(1:9, nrow = 3)
#' savedata(my_matrix)
#' }
#'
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
