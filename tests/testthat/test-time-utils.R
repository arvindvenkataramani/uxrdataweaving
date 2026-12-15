test_that("strip_timezone removes numeric offsets and Z", {
  expect_equal(strip_timezone("2023-04-14 11:00:00 -0500"), "2023-04-14 11:00:00")
  expect_equal(strip_timezone("2023-04-14 11:00:00 +05:30"), "2023-04-14 11:00:00")
  expect_equal(strip_timezone("2023-04-14T11:00:00Z"), "2023-04-14T11:00:00")
})

test_that("strip_timezone leaves strings without a timezone alone", {
  expect_equal(strip_timezone(" 2023-04-14 11:00:00 "), "2023-04-14 11:00:00")
})

test_that("column.replace.str2time parses strings with and without timezones", {
  dt <- data.frame(time = c("2023-04-14 11:00:00 -0500", "2023-04-15 12:00:00"))
  out <- column.replace.str2time(dt, "time", "%Y-%m-%d %H:%M:%S")
  expect_s3_class(out$time, "POSIXct")
  expect_false(anyNA(out$time))
  expect_equal(format(out$time, "%H:%M:%S"), c("11:00:00", "12:00:00"))
})

test_that("column.replace.str2time handles zero rows", {
  dt <- data.frame(time = character(0))
  out <- column.replace.str2time(dt, "time", "%Y-%m-%d %H:%M:%S")
  expect_equal(nrow(out), 0)
})

test_that("calc_speed computes speed per hour from the previous row", {
  df <- data.frame(time = as.POSIXct(c("2021-01-01 01:00:00", "2021-01-01 02:00:00",
                                       "2021-01-01 02:30:00"), tz = "UTC"),
                   distance = c(0, 100, 150))
  out <- suppressMessages(calc_speed(df, "speed", "time", "distance"))
  expect_equal(out$speed, c(NA, 100, 100))
})

test_that("calc_speed does not add rows to a 1-row input", {
  df <- data.frame(time = as.POSIXct("2021-01-01 01:00:00", tz = "UTC"), distance = 0)
  out <- suppressMessages(calc_speed(df, "speed", "time", "distance"))
  expect_equal(nrow(out), 1)
})

test_that("calc_speed reports the row count", {
  df <- data.frame(time = as.POSIXct(c("2021-01-01 01:00:00", "2021-01-01 02:00:00"), tz = "UTC"),
                   distance = c(0, 10))
  expect_output(calc_speed(df, "speed", "time", "distance"), "Finished processing 2 rows")
})

test_that("compose_time returns POSIXct like column.replace.str2time", {
  t <- compose_time("2023-04-14", "%Y-%m-%d", "11:00:00", "%H:%M:%S")
  expect_s3_class(t, "POSIXct")
  expect_equal(format(t, "%Y-%m-%d %H:%M:%S"), "2023-04-14 11:00:00")
})
