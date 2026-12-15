benthic_app <- testthat::test_path("..", "..", "inst", "apps", "aqualink")
benthic_module <- new.env(parent = globalenv())
for (script in c("benthicWorkbook.R", "benthicUpload.R", "addBenthicData.R")) {
  sys.source(
    file.path(benthic_app, "modules", "admin", "discreteData", script),
    envir = benthic_module
  )
}
benthic_file <- function(name) {
  list(name = name, datapath = file.path(benthic_app, "www", "benthic", name))
}

test_that("benthic workbook offsets change only new samples using that setting", {
  clock <- new.env(parent = benthic_module)
  sys.source(
    file.path(benthic_app, "modules/admin/discreteData/addDiscData.R"),
    clock
  )
  clock$input_timezone_choices <- function() {
    c("UTC+00:00", "UTC-09:00", "UTC+05:45")
  }
  apply_clock <- benthic_module$addBenthicData_apply_clock
  environment(apply_clock) <- clock
  sample <- list(
    sample_id = NA_integer_,
    date = as.Date("2026-12-31"),
    time = "21:15",
    date_only = FALSE,
    timezone = "workbook",
    entered_note = ""
  )
  west <- apply_clock(sample, "UTC-09:00")
  expect_equal(format(west$datetime, tz = "UTC"), "2027-01-01 06:15:00")
  expect_equal(
    format(apply_clock(west, "UTC+00:00")$datetime, tz = "UTC"),
    "2026-12-31 21:15:00"
  )
  sample$date_only <- TRUE
  sample$timezone <- "UTC+05:45"
  east <- apply_clock(sample, "UTC-09:00")
  expect_equal(format(east$datetime, tz = "UTC"), "2026-12-30 18:15:00")
  expect_identical(east$date, sample$date)
  expect_match(east$note, "UTC+05:45", fixed = TRUE)
  expect_identical(
    apply_clock(list(sample_id = 1L), "UTC-09:00"),
    list(sample_id = 1L)
  )
})

# Generate small, independent files to exercise Excel types, gaps and headers.
benthic_parse <- function(counts, reports = NULL, sheet = "Counts") {
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  tabs <- stats::setNames(list(counts), sheet)
  if (!is.null(reports)) {
    tabs$Reports <- reports
  }
  openxlsx::write.xlsx(tabs, path)
  benthic_module$addBenthicData_read_workbook(list(
    name = basename(path),
    datapath = path
  ))
}

test_that("the shipped template and example agree with the importer", {
  template <- benthic_file("Template.xlsx")
  example <- benthic_file("Example.xlsx")
  for (sheet in c("Counts", "Reports")) {
    headers <- function(file) {
      names(readxl::read_xlsx(file$datapath, sheet = sheet, n_max = 0))
    }
    expect_identical(headers(template), headers(example))
  }
  expect_error(
    benthic_module$addBenthicData_read_workbook(template),
    "at least one observation"
  )
  x <- benthic_module$addBenthicData_read_workbook(example)
  expect_identical(x$rows$count, c(6L, 3L, 1L, 0L, 4L))
  expect_identical(x$rows$lab_taxon_code[2], "LAB-42A")
  expect_identical(x$rows$itis_tsn[1], 100755L)
  expect_equal(x$samples$collection_date[1], as.Date("2026-09-11"))
  expect_identical(x$samples$lab_sample_no[1], "0017")
  expect_identical(x$samples$lab_report_no[1], "LAB-26-09")
  expect_equal(x$samples$fraction_processed[1], 0.25)
  expect_equal(x$samples$sieve_size_um[1], 400)
  expect_equal(x$reports$count, c(24.125, 12, 36.125, 4))
  expect_identical(x$reports$identity_row, c(1L, 2L, NA_integer_, 3L))
  expect_identical(x$reports$is_subtotal, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(
    x$reports$included_in_report_total,
    c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_error(
    benthic_module$addBenthicData_save(NULL, example, x, list(), NULL),
    "EXAMPLE-"
  )
})

test_that("minimal counts preserve worksheet coordinates, blanks and explicit zeros", {
  x <- data.frame(
    Count = c(0, NA, 4),
    Sample = c("001", NA, "002"),
    Taxon = c("A", NA, "B")
  )
  parsed <- benthic_parse(x)
  expect_identical(parsed$rows$source_row_number, c(2L, 4L))
  expect_identical(parsed$rows$source_column_number, c(1L, 1L))
  expect_identical(parsed$rows$count, c(0L, 4L))
  expect_identical(parsed$samples$sample_key, c("001", "002"))
  expect_equal(nrow(parsed$reports), 0L)
})

test_that("unexpected structure and invalid observations fail before taxon matching", {
  x <- data.frame(Sample = "S", Taxon = "Baetidae", Count = 4)
  expect_error(benthic_parse(x, sheet = "Lab Raw"), "Use Counts")
  expect_error(benthic_parse(x[-3]), "Missing Count")
  expect_error(
    benthic_parse(transform(x, Notes = "unknown")),
    "Unexpected Notes"
  )
  expect_error(benthic_parse(rbind(x, x)), "row 3.*Duplicate")
  expect_error(benthic_parse(transform(x, Taxon = "Totals:")), "totals")
  for (bad in c(NA, " ", "-1", "0.5", "ND", "2147483648", "Inf")) {
    expect_error(benthic_parse(transform(x, Count = bad)), "row 2.*Count")
  }
  expect_error(benthic_parse(transform(x, TSN = 0)), "row 2.*TSN")
  expect_error(benthic_parse(transform(x, SieveSizeUm = 0.5)), "SieveSizeUm")
  expect_error(
    benthic_parse(transform(x, FractionProcessed = 25)),
    "FractionProcessed"
  )
  expect_error(
    benthic_parse(transform(x, CollectionDate = "2026-02-29")),
    "CollectionDate"
  )
  expect_error(
    benthic_parse(transform(rbind(x, x), LabSampleNo = c("1", "2"))),
    "metadata"
  )
  expect_error(
    benthic_module$addBenthicData_read_workbook(list(name = "raw.csv")),
    "template"
  )
})

test_that("reports validate their keys and keep unlinked labels distinct", {
  x <- data.frame(
    Sample = "S",
    Taxon = "Baetidae",
    Count = 4,
    CollectionDate = "2026-02-28"
  )
  y <- data.frame(
    Sample = "S",
    Label = "Other",
    ReportedCount = 4.125,
    Resolution = "family",
    Included = "yes",
    Subtotal = "no"
  )
  expect_equal(nrow(benthic_parse(x, y[0, ])$reports), 0L)
  expect_true(is.na(benthic_parse(x, y)$reports$identity_row))
  expect_error(
    benthic_parse(x, transform(y, Sample = "s")),
    "Reports row 2.*Sample"
  )
  expect_error(
    benthic_parse(x, transform(y, Resolution = "families")),
    "Resolution"
  )
  expect_error(benthic_parse(x, transform(y, Included = "maybe")), "Included")
  expect_error(
    benthic_parse(x, transform(y, ReportedCount = -1)),
    "ReportedCount"
  )
  expect_error(benthic_parse(x, rbind(y, y)), "Duplicate report")
})

test_that("formula cells, duplicate headers and unmarked report totals are rejected", {
  template <- openxlsx::loadWorkbook(benthic_file("Template.xlsx")$datapath)
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  openxlsx::writeData(
    template,
    "Counts",
    data.frame(Sample = "A", Taxon = "B", Count = 0),
    startRow = 2,
    colNames = FALSE
  )
  openxlsx::saveWorkbook(template, path, overwrite = TRUE)
  file <- list(name = basename(path), datapath = path)
  expect_identical(
    benthic_module$addBenthicData_read_workbook(file)$rows$count,
    0L
  )
  openxlsx::writeData(template, "Counts", "Sample", startCol = 4)
  openxlsx::saveWorkbook(template, path, overwrite = TRUE)
  expect_error(
    benthic_module$addBenthicData_read_workbook(file),
    "duplicate header"
  )
  openxlsx::writeFormula(
    template,
    "Counts",
    "SUM(1,2)",
    startCol = 3,
    startRow = 2
  )
  openxlsx::saveWorkbook(template, path, overwrite = TRUE)
  expect_error(
    benthic_module$addBenthicData_read_workbook(file),
    "formula at C2"
  )
  expect_error(
    benthic_parse(
      data.frame(Sample = "S", Taxon = "A", Count = 2),
      data.frame(
        Sample = "S",
        Label = "Total",
        ReportedCount = 2,
        Resolution = "family",
        Included = "no",
        Subtotal = "no"
      )
    ),
    "Mark totals"
  )
})

test_that("module and standalone guide point to the packaged templates", {
  ui <- benthic_module$addBenthicDataUI
  environment(ui) <- asNamespace("shiny")
  markup <- as.character(ui("check"))
  guide <- xml2::read_html(benthic_file("guide.html")$datapath)
  links <- xml2::xml_attr(xml2::xml_find_all(guide, "//a"), "href")
  expect_setequal(links, c("Template.xlsx", "Example.xlsx"))
  for (asset in c(links, "guide.html")) {
    expect_match(markup, paste0("benthic/", asset), fixed = TRUE)
    expect_true(file.exists(benthic_file(asset)$datapath))
  }
})
