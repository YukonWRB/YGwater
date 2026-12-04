test_that("continuous upload previews recover original points when zoomed", {
  module <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/continuousData/addContData.R",
      package = "YGwater"
    ),
    envir = module
  )
  start <- as.POSIXct("2026-05-25 19:30:00", tz = "UTC")
  data <- data.table::data.table(
    datetime = c(start + (0:8887) * 900, start + 8887 * 900 + (1:29106) * 15),
    value = seq_len(37994L)
  )
  data.table::set(data, 120L, "datetime", data$datetime[119L])

  overview <- module$add_cont_data_preview_points(data)
  expect_equal(nrow(overview), 5000L)
  expect_equal(range(overview$datetime), range(data$datetime))
  expect_true(any(diff(as.numeric(overview$datetime)) == 2 * 3600))

  # Boundary duplicates and the adjacent points remain visible in the trace.
  zoom <- module$add_cont_data_preview_points(
    data,
    data$datetime[c(119L, 134L)]
  )
  expect_equal(zoom, data[118:135])

  at_limit <- module$add_cont_data_preview_points(
    data,
    data$datetime[c(501L, 5500L)]
  )
  expect_equal(at_limit, data[500:5501])

  high_frequency <- module$add_cont_data_preview_points(
    data,
    data$datetime[c(20000L, 20010L)]
  )
  expect_equal(high_frequency, data[19999:20011])
  expect_true(all(diff(as.numeric(high_frequency$datetime)) == 15))
  expect_equal(module$add_cont_data_preview_points(data), overview)
})
