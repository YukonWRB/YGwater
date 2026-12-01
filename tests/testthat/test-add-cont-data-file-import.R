continuous_import_module <- function() {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/continuousData/addContData.R",
      package = "YGwater"
    ),
    envir = env
  )
  env
}

test_that("continuous CSV readers decode BOMs and count physical header lines", {
  module <- continuous_import_module()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  csv <- 'sep=,
Logger export

"TIME (h:mm:ss tt)",DATE (M/d/yyyy),Temp (\u00b0C)
071500,6/29/2026,9.758
'
  csv <- gsub("\n", "\r\n", csv, fixed = TRUE)
  encodings <- list(
    "UTF-8" = c(0xef, 0xbb, 0xbf),
    "UTF-16LE" = c(0xff, 0xfe),
    "UTF-16BE" = c(0xfe, 0xff)
  )
  for (encoding in names(encodings)) {
    bytes <- iconv(csv, to = encoding, toRaw = TRUE)[[1]]
    writeBin(c(as.raw(encodings[[encoding]]), bytes), path)
    con <- module$add_cont_data_open_csv(path)
    preview <- readLines(con)
    close(con)
    expect_identical(preview[1:3], c("sep=,", "Logger export", ""))
    expect_error(module$add_cont_data_read_csv(path, 3L), "column names")
    out <- module$add_cont_data_read_csv(path, 4L)
    expect_named(
      out,
      c("TIME (h:mm:ss tt)", "DATE (M/d/yyyy)", "Temp (\u00b0C)")
    )
    expect_identical(out[[1]], "071500")
    expect_identical(out[[3]], "9.758")
  }
})

test_that("split timestamps combine text and Excel clocks in wall-clock time", {
  combine <- continuous_import_module()$add_cont_data_combine_datetime
  date <- c("6/29/2026", "2026-05-25", "05/25/2026", "2026-05-25")
  time <- c("5:15:00 PM", "12:00 AM", "19:30:00", "12:00 pm")
  expect_identical(
    format(combine(date, time), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    c(
      "2026-06-29 17:15:00",
      "2026-05-25 00:00:00",
      "2026-05-25 19:30:00",
      "2026-05-25 12:00:00"
    )
  )

  expected <- as.POSIXct("2026-08-31 10:46:45", tz = "UTC")
  expect_identical(
    combine(as.Date("2026-08-31"), 38805 / 86400),
    expected
  )
  expect_identical(
    combine("8/31/2026", as.POSIXct("1899-12-31 10:46:45", tz = "UTC")),
    expected
  )
  expect_true(all(is.na(combine(
    c("6/29/2026", "6/29/2026", "2/30/2026", "6/29/2026"),
    c("", "24:00", "17:15:00", "1.25")
  ))))
})

test_that("explicit formats resolve ambiguous dates and nonstandard clocks", {
  combine <- continuous_import_module()$add_cont_data_combine_datetime
  expect_identical(
    combine("05/06/2026", "17:15"),
    as.POSIXct("2026-05-06 17:15:00", tz = "UTC")
  )
  expect_identical(
    combine("05/06/2026", "171500", "%d/%m/%Y", "%H%M%S"),
    as.POSIXct("2026-06-05 17:15:00", tz = "UTC")
  )
  expect_identical(
    combine("05/06/2026", "17h15", "%d/%m/%Y", "%Hh%M"),
    as.POSIXct("2026-06-05 17:15:00", tz = "UTC")
  )
})

test_that("upload offsets are applied only to measurements without their own offset", {
  module <- continuous_import_module()
  stage <- module$add_cont_data_parse_file_datetime
  to_utc <- module$add_cont_data_datetimes_to_utc
  combined <- stage(
    "2026-06-29 15:00:00 -0700",
    datetime_format = "%Y-%m-%d %H:%M:%S %z"
  )
  split <- stage(
    c("2026-06-29", "2026-06-29"),
    c("23:30 -0700", "01:00 +0530"),
    time_format = "%H:%M %z"
  )
  expect_identical(combined, "2026-06-29 22:00:00Z")
  expect_identical(
    stage("2026-06-29T22:00:00Z", datetime_format = "%Y-%m-%dT%H:%M:%SZ"),
    combined
  )
  expect_identical(split, c("2026-06-30 06:30:00Z", "2026-06-28 19:30:00Z"))
  staged <- c(
    combined, split, "2026-06-29 15:00:00", "06-29-2026",
    "2026-06-29T15:00:00-07:00"
  )
  expect_identical(
    format(to_utc(staged, -7 * 3600), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    c(
      "2026-06-29 22:00:00", "2026-06-30 06:30:00", "2026-06-28 19:30:00",
      "2026-06-29 22:00:00", "2026-06-29 07:00:00", "2026-06-29 22:00:00"
    )
  )
  expect_identical(to_utc(combined, 0), to_utc(combined, -7 * 3600))
})
