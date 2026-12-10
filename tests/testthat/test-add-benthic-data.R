benthic_workbook_module <- new.env(parent = baseenv())
benthic_workbook_module$addDiscData_as_date <- function(value) {
  suppressWarnings(as.Date(as.character(value), format = "%Y-%m-%d"))
}
sys.source(
  testthat::test_path("..", "..", "inst", "apps", "aqualink", "modules", "admin", "discreteData", "benthicWorkbook.R"),
  envir = benthic_workbook_module
)

test_that("lab raw counts stay distinct from reports, flags, and subtotals", {
  raw <- rbind(
    c("Sample:", "S1", NA),
    c("Sample Collection Date:", "11-Sep-26", NA),
    c("CC #:", "LAB1", NA),
    c("Sieve Size:", "400", NA),
    c("SubSample %:", "12", NA),
    c("| Family: Baetidae", "6", "ND"),
    c("Totals:", "6", NA),
    c("Taxa present but not included:", NA, NA),
    c("| Class: Ostracoda", "2", "Adult"),
    c("Totals:", "2", NA)
  )
  expect_identical(benthic_workbook_module$addBenthicData_sheet_type(raw), "lab observed")
  # The last sample's annotation column can be entirely blank in the header scan.
  two_samples <- cbind(raw, raw[, 2])
  expect_identical(benthic_workbook_module$addBenthicData_sheet_type(two_samples[1:5, ]), "lab observed")
  observed <- benthic_workbook_module$addBenthicData_read_lab_matrix(raw, "Raw", "lab observed")
  expect_equal(observed$samples$collection_date, as.Date("2026-09-11"))
  expect_equal(observed$samples$fraction_processed, 0.12)
  expect_identical(observed$rows$count, c(6L, 2L))
  expect_identical(observed$rows$source_row_number, c(6L, 9L))
  expect_identical(observed$rows$lab_flag, c("ND", "Excluded from report total"))
  expect_identical(observed$rows$life_stage, c(NA_character_, "Adult"))

  report <- raw[-(4:5), 1:2]
  report[4L, 2L] <- "50.125"
  reported <- benthic_workbook_module$addBenthicData_read_lab_matrix(report, "Report", "lab report")
  expect_equal(reported$rows$count, c(50.125, 6, 2, 2))
  expect_identical(reported$rows$is_subtotal, c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(reported$rows$included_in_report_total, c(TRUE, TRUE, FALSE, FALSE))
})

test_that("long import retains explicit zeros and rejects fractional observations", {
  rows <- rbind(c("Sample", "Taxon", "Count", "TSN"), c("S1", "Baetidae", "0", "100797"))
  parsed <- benthic_workbook_module$addBenthicData_read_long(rows, "Counts")
  expect_identical(parsed$rows$count, 0L)
  expect_identical(parsed$rows$itis_tsn, 100797L)
  rows[2L,3L] <- "0.5"
  expect_error(benthic_workbook_module$addBenthicData_read_long(rows, "Counts"), "row 2")
})
