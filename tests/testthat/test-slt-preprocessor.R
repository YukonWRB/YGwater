test_that("SLT discovers populated tabs and preserves field result provenance", {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/discreteData/addDiscData.R",
      package = "YGwater"
    ),
    env
  )
  adapter <- env$addDiscData_preprocessor("slt")
  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)
  book <- openxlsx::createWorkbook()
  header <- rbind(
    c(
      NA,
      "provided",
      "YYYY-MMM-DD",
      "HH:mm",
      "provided",
      "Not Taken",
      "pH",
      "oxidation reduction potential (ORP)",
      "specific conductance (calculated)",
      "depth to water",
      "depth, water column",
      "Total Dissilved Solid"
    ),
    c(
      "Sample Number",
      "Stn Code",
      "Smpl Date",
      "Time",
      "Class",
      NA,
      "pH units",
      "mV",
      "uS/cm",
      "m btoc",
      "m",
      "mg/L"
    )
  )
  rows <- rbind(
    c(NA, "MW-01", "46204", "0.5", "M", NA, "7.5", "-59", "500", "2", "1", "0"),
    c(NA, "MW-01", "46204", "12:00", "QR", NA, "7.4", NA, NA, NA, NA, NA),
    c(NA, "MW-02", "46204", NA, "M", "Yes", NA, NA, NA, "2", NA, NA),
    c(NA, "MW-03", "46204", "11:00", "QR", NA, NA, NA, NA, NA, NA, NA),
    c(NA, "MW-04", "46204", NA, "M", NA, "7", NA, NA, NA, NA, NA)
  )
  openxlsx::addWorksheet(book, "Blank template")
  openxlsx::addWorksheet(book, "Any name")
  openxlsx::writeData(book, "Blank template", header, colNames = FALSE)
  openxlsx::writeData(book, "Any name", rbind(header, rows), colNames = FALSE)
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)

  prepared <- adapter$read(file)
  expect_identical(prepared$worksheet, "Any name")
  expect_identical(
    prepared$omitted_samples,
    c("marked Not Taken" = 1L, "without readings" = 1L)
  )
  expect_setequal(prepared$source_row_number, c(3L, 4L, 7L))
  expect_length(unique(prepared$rows$Sample), 3L)
  expect_setequal(
    prepared$rows$ParameterCode,
    c(
      "pH-F",
      "ORP-F",
      "Cond-F-calculated",
      "DTW_btoc",
      "Water_Column_Depth",
      "TDS"
    )
  )
  expect_true(all(
    prepared$rows$Time[prepared$source_row_number == 3L] == "12:00:00"
  ))
  expect_true(all(
    prepared$rows$SampleType[prepared$source_row_number == 4L] ==
      "QC-sample-field replicate"
  ))

  profile <- data.frame(source_code = "SLT", timezone = "America/Whitehorse")
  profile$validation_rules <- I(list(list(preprocessor_id = adapter$id)))
  profile$column_map <- I(list(adapter$column_map))
  profile$defaults <- I(list(list()))
  preview <- env$addDiscData_parse_upload(
    file,
    profile,
    keep_processed_rows = TRUE
  )
  expect_identical(
    attr(preview, "analyte_exclusions")$preprocessing$rows,
    prepared$rows
  )
  expect_equal(preview$result[preview$source_parameter_code == "ORP-F"], -59)
  expect_equal(preview$result[preview$source_parameter_code == "TDS"], 0)
  expect_true(all(is.na(preview$lab_sample_no)))
  expect_true(all(is.na(preview$datetime[preview$source_row_number == 7L])))
  expect_true(all(
    format(
      preview$datetime[preview$source_row_number == 3L],
      "%H:%M",
      tz = "UTC"
    ) ==
      "19:00"
  ))

  openxlsx::addWorksheet(book, "Parameter legend")
  openxlsx::writeData(
    book,
    "Parameter legend",
    data.frame(
      "Param Name" = "depth, water column",
      ParamCode = "DTW_btoc",
      check.names = FALSE
    )
  )
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)
  expect_true("Water_Column_Depth" %in% adapter$read(file)$rows$ParameterCode)
  openxlsx::deleteData(
    book,
    "Any name",
    cols = 10L,
    rows = 1:7,
    gridExpand = TRUE
  )
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)
  expect_true("DTW_btoc" %in% adapter$read(file)$rows$ParameterCode)
  expect_false("Water_Column_Depth" %in% adapter$read(file)$rows$ParameterCode)

  openxlsx::writeData(
    book,
    "Blank template",
    rows,
    startRow = 3L,
    colNames = FALSE
  )
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)
  expect_error(adapter$read(file), "Blank template, Any name", fixed = TRUE)
})
