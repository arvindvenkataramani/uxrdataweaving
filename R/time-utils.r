library(geosphere)

#' Compose POSIXlt DateTime from Date and Time Strings
#'
#' This function creates a POSIXlt datetime object from separate date and time strings according to specified formats.
#'
#' @param datestring A string representing the date.
#' @param dateformat A string that specifies the format of the `datestring`.
#' @param timestring A string representing the time.
#' @param timeformat A string that specifies the format of the `timestring`.
#' @return A POSIXlt datetime object representing the combined date and time.
#' @details
#' The function trims any leading or trailing whitespace from the input strings and formats before combining them.
#' This ensures that the datetime creation process is robust to formatting inconsistencies in the input data.
#' @examples
#' compose_time("2023-04-14", "%Y-%m-%d", "11:00:00", "%H:%M:%S")
#' # Returns a POSIXlt datetime for April 14th, 2023 at 11:00:00
#' @export
compose_time = function (datestring, dateformat, timestring, timeformat) {
  datestring = trimws(datestring)
  timestring = trimws(timestring)
  
  datetimestring = paste(datestring, timestring)
  formatstring = paste(trimws(dateformat), trimws(timeformat))
  
  return(strptime(datetimestring, formatstring))
}


#' Strip Timezone Information from a Time String
#'
#' This function removes the timezone information from a time string. It is designed to strip the last four characters
#' from a time string, which typically represent the timezone.
#'
#' @param timestring A string representing the time with timezone information.
#' @return A string representing the time without timezone information.
#' @details
#' The function first trims any leading or trailing whitespace from the `timestring`. Then, it removes the last four characters,
#' which are assumed to be the timezone specification (e.g., "-0500" for Eastern Standard Time). This is particularly useful
#' for preparing time data for systems or formats that do not support timezone specifications.
#' @examples
#' strip_timezone("2023-04-14 11:00:00 -0500")
#' # Returns "2023-04-14 11:00:00"
#' @export

strip_timezone = function (timestring) {
  timestring = trimws(timestring)
  timestring = substr(timestring, 1, nchar(timestring) - 4)
  
  return(timestring)
}


#' Convert String Column to POSIXct Time Objects
#'
#' This function converts a column of time strings in a data frame to POSIXct time objects, using a specified time format.
#' It handles strings that include timezone information by stripping it before conversion.
#'
#' @param dt A data frame containing the time string column.
#' @param timecolumn The name or index of the column in `dt` that contains the time strings.
#' @param formatstring A string that specifies the format of the time strings in `timecolumn` (timezone excluded).
#' @return A data frame with the time column converted to POSIXct time objects.
#' @details
#' The function first trims any whitespace from the `formatstring`. It iterates over each entry in the specified `timecolumn`,
#' strips any timezone information using `strip_timezone`, and then converts the cleaned time string to a POSIXct object based
#' on the provided `formatstring`. This ensures accurate time representation suitable for further time-based processing in R.
#' @examples
#' dt <- data.frame(time = c("2023-04-14 11:00:00 -0500", "2023-04-15 12:00:00 -0500"))
#' updated_dt = column.replace.str2time(dt, "time", "%Y-%m-%d %H:%M:%S")
#' # `updated_dt` will now have `time` column with POSIXct dates "2023-04-14 11:00:00", "2023-04-15 12:00:00"
#' @export

column.replace.str2time = function (dt, timecolumn, formatstring) {
  stc = dt[[timecolumn]]
  nr = length(stc)
  
  formatstring = trimws(formatstring)
  
  tc = rep(as.POSIXct(strptime("2001-01-01", "%Y-%m-%d")), nr)
  
  for (i in 1:nr) {
    tval = as.POSIXct(strptime(strip_timezone(stc[i]), formatstring))
    tc[i] = tval
  }
  
  dt[[timecolumn]] = tc
  return(dt)
}



#' Calculate Speed from Time and Distance Values in a Data Frame
#'
#' This function calculates the speed for each row in a data frame based on time and distance values.
#' It appends the calculated speed to a specified column.
#'
#' @param speed_data A data frame containing at least the time and distance columns.
#' @param speed_column The name or index of the column in `speed_data` where the calculated speeds should be stored.
#' @param time_column The name or index of the column containing time values.
#' @param distance_column The name or index of the column containing distance values.
#' @return A data frame with the `speed_column` updated to contain calculated speeds based on the provided time and distance data.
#' @details
#' The function iterates through each row, calculates the difference in distance (`dx`) and the difference in time (`dt`) from the previous row,
#' then computes the speed using the formula \( \text{speed} = \frac{dx}{dt/3600} \) (time in seconds converted to hours).
#' The first row's speed is not calculated as there's no previous row to compare with.
#' @examples
#' # Creating a data frame
#' df <- data.frame(time = as.POSIXct(c('2021-01-01 01:00:00', '2021-01-01 02:00:00')),
#'                  distance = c(0, 100))
#' df <- calc_speed(df, 'speed', 'time', 'distance')
#' # df now has a new column 'speed' with the calculated speeds
#' @export

calc_speed = function (speed_data, speed_column, time_column, distance_column) { # calculate speed from time and distance values
  
  nr = nrow(speed_data)
  
  prev_dist = speed_data[1, distance_column]
  prev_time = speed_data[1, time_column]
  
  for (i in 2:nr) {
    this_dist = speed_data[i, distance_column]
    this_time = speed_data[i, time_column]
    dx = this_dist - prev_dist
    dt = difftime(this_time, prev_time, units="secs")
    dt = as.double(dt)
    
   speed = dx / ( dt / 3600) # time in seconds converted to hours
   speed_data[i, speed_column] = speed
    
    prev_time = this_time
    prev_dist = this_dist
  }
  
  cat("\nFinished processing", nrow(dt), "rows")
  return(speed_data)
}
