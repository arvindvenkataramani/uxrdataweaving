
#' Combine Separate Date and Time Columns into One Timestamp
#'
#' Many logging and diary-study tools record the date and the time in separate
#' fields. `compose_time()` joins them into a single timestamp that can be
#' sorted, compared and subtracted.
#'
#' @param datestring Character vector of dates, such as `"2023-04-14"`.
#' @param dateformat The format of the dates, in [strptime()] notation, such
#'   as `"%Y-%m-%d"` or `"%d/%m/%Y"`.
#' @param timestring Character vector of times, such as `"11:00:00"`.
#' @param timeformat The format of the times, such as `"%H:%M:%S"` or
#'   `"%I:%M %p"`.
#' @return A POSIXct vector of timestamps, in the session's time zone. Values
#'   that don't match the formats become `NA`.
#' @details Leading and trailing spaces are trimmed from the strings and the
#'   formats first. Vectors of dates and times are combined element by element.
#' @family time functions
#' @examples
#' compose_time("2023-04-14", "%Y-%m-%d", "11:00:00", "%H:%M:%S")
#' compose_time(c("14/04/2023", "15/04/2023"), "%d/%m/%Y",
#'              c("9:30 AM", "2:15 PM"), "%I:%M %p")
#' @export
compose_time = function (datestring, dateformat, timestring, timeformat) {
  datestring = trimws(datestring)
  timestring = trimws(timestring)
  
  datetimestring = paste(datestring, timestring)
  formatstring = paste(trimws(dateformat), trimws(timeformat))
  
  return(as.POSIXct(strptime(datetimestring, formatstring)))
}


#' Remove the Time Zone from the End of a Time String
#'
#' Exports often append a UTC offset (`-0500`, `+05:30`) or `Z` to timestamps.
#' `strip_timezone()` removes it so the remaining date and time can be parsed
#' with a single format.
#'
#' @param timestring Character vector of times, with or without a time zone.
#' @return A character vector of the same length, trimmed, with any trailing
#'   offset or `Z` removed. Strings without a time zone come back otherwise
#'   unchanged.
#' @details The offset is discarded, not applied: the result is the local
#'   clock time where the event was recorded. Times from different time zones
#'   are therefore not directly comparable afterwards.
#' @family time functions
#' @examples
#' strip_timezone(c("2023-04-14 11:00:00 -0500", "2023-04-14T11:00:00Z",
#'                  "2023-04-14 11:00:00"))
#' @export
strip_timezone = function (timestring) {
  timestring = trimws(timestring)
  timestring = sub("\\s*(Z|[+-][0-9]{2}:?[0-9]{2})$", "", timestring)

  return(timestring)
}


#' Convert a Column of Time Strings into Timestamps
#'
#' Replaces a text column of times (optionally ending in a time zone) with
#' POSIXct timestamps, so the data frame can be sorted by time or used to
#' calculate durations.
#'
#' @param dt A data frame.
#' @param timecolumn Name or index of the column holding the time strings.
#' @param formatstring The format of the times without their time zone, in
#'   [strptime()] notation, such as `"%Y-%m-%d %H:%M:%S"`.
#' @return `dt`, with `timecolumn` replaced by a POSIXct column in the
#'   session's time zone. Values that don't match the format become `NA`.
#' @details Each value has its time zone removed with [strip_timezone()]
#'   before parsing, so the offset is discarded rather than applied.
#' @family time functions
#' @examples
#' sessions <- data.frame(id = 1:2,
#'                        start = c("2023-04-14 11:00:00 -0500", "2023-04-15 12:30:00"))
#' sessions <- column.replace.str2time(sessions, "start", "%Y-%m-%d %H:%M:%S")
#' sessions$start
#' @export
column.replace.str2time = function (dt, timecolumn, formatstring) {
  formatstring = trimws(formatstring)

  dt[[timecolumn]] = as.POSIXct(strptime(strip_timezone(as.character(dt[[timecolumn]])), formatstring))
  return(dt)
}



#' Calculate Speed Between Consecutive Rows
#'
#' For time-stamped location or progress logs (for example a GPS trace from a
#' driving or field study), calculates the speed between each row and the one
#' before it: distance travelled divided by time elapsed, in distance units
#' per hour.
#'
#' @param speed_data A data frame with one row per observation, in time order.
#' @param speed_column Name or index of the column to store speeds in. It is
#'   created if it doesn't exist.
#' @param time_column Name or index of the column of timestamps (POSIXct, as
#'   produced by [column.replace.str2time()] or [compose_time()]).
#' @param distance_column Name or index of the column of cumulative distance
#'   (for example odometer readings), as numbers.
#' @return `speed_data`, with `speed_column` filled in. The first row has no
#'   previous row, so its speed is left as it was (`NA` for a new column).
#' @details Speed is `(distance - previous distance) / (seconds elapsed /
#'   3600)`. Two rows with the same timestamp give `Inf` or `NaN`. Prints a
#'   one-line summary when it finishes.
#' @family time functions
#' @examples
#' trip <- data.frame(time = as.POSIXct(c("2021-01-01 01:00:00", "2021-01-01 02:00:00",
#'                                        "2021-01-01 02:30:00"), tz = "UTC"),
#'                    km = c(0, 60, 100))
#' calc_speed(trip, "kmh", "time", "km")  # NA, 60, 80
#' @export
calc_speed = function (speed_data, speed_column, time_column, distance_column) { # calculate speed from time and distance values
  
  nr = nrow(speed_data)

  if (nr > 1) {
    dist = speed_data[[distance_column]]
    time = speed_data[[time_column]]
    dx = diff(dist)
    dt = as.double(difftime(time[-1], time[-nr], units="secs"))
    speed = dx / (dt / 3600) # time in seconds converted to hours

    # the first row has no previous row, so it is left as it was (NA if the column is new)
    if (is.null(speed_data[[speed_column]])) speed_data[[speed_column]] = NA_real_
    speed_data[[speed_column]][-1] = speed
  }

  cat("Finished processing", nr, "rows\n")
  return(speed_data)
}
