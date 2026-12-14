# AquaLink benthic workbook v1. Keep this contract in sync with www/benthic.
# Anchor at A1 so source coordinates always refer to the uploaded workbook.
addBenthicData_table <- function(path, sheet, required, optional = character()) {
  cells <- as.matrix(readxl::read_xlsx(
    path, sheet = sheet, range = readxl::cell_limits(c(1L, 1L), c(NA, NA)),
    col_names = FALSE, col_types = "text", .name_repair = "minimal"
  ))
  if (!nrow(cells) || !ncol(cells)) stop(sheet, " needs headers in row 1.", call. = FALSE)
  header <- cells[1L, ]
  if (anyNA(header) || anyDuplicated(header)) {
    stop(sheet, " row 1 has a blank or duplicate header.", call. = FALSE)
  }
  missing <- setdiff(required, header)
  unknown <- setdiff(header, c(required, optional))
  if (length(missing) || length(unknown)) {
    stop(sheet, " row 1.",
      if (length(missing)) paste(" Missing", paste(missing, collapse = ", ")),
      if (length(unknown)) paste(" Unexpected", paste(unknown, collapse = ", ")),
      ". Copy the template headers exactly.", call. = FALSE)
  }
  index <- which(rowSums(!is.na(cells)) > 0L)[-1L]
  if (!length(index) && sheet == "Counts") stop("Counts needs at least one observation.", call. = FALSE)
  result <- data.table::as.data.table(cells[index, , drop = FALSE])
  data.table::setnames(result, header)
  for (field in required) {
    addBenthicData_check(is.na(result[[field]]), sheet, index, paste(field, "is required."))
  }
  for (field in setdiff(optional, header)) data.table::set(result, j = field, value = NA_character_)
  result$source_row_number <- index
  result$source_column_number <- rep.int(match(if (sheet == "Counts") "Count" else "ReportedCount", header), length(index))
  result
}

addBenthicData_check <- function(invalid, sheet, index, message) {
  if (any(invalid)) {
    stop(sheet, " row ", index[which(invalid)[1L]], ". ", message, call. = FALSE)
  }
}

addBenthicData_read_workbook <- function(file) {
  if (tolower(tools::file_ext(file$name)) != "xlsx") {
    stop("Convert the source to the AquaLink benthic .xlsx template.", call. = FALSE)
  }
  path <- file$datapath
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) {
    stop("Cannot read this workbook. Save an unprotected Excel .xlsx copy of the template.", call. = FALSE)
  })
  if (!"Counts" %in% sheets || any(!sheets %in% c("Counts", "Reports", "START.HERE"))) {
    stop("Use Counts and optionally Reports and START.HERE. Remove other sheets and check capitalization.", call. = FALSE)
  }

  # readxl returns cached formula results and turns Excel errors into blanks.
  # Reject both before an optional value or an entire row can disappear.
  parts <- utils::unzip(path, list = TRUE)$Name
  for (part in grep("^xl/worksheets/[^/]+[.]xml$", parts, value = TRUE)) {
    stream <- unz(path, part, "rb")
    doc <- tryCatch(xml2::read_xml(stream, options = "NONET"), finally = close(stream))
    bad <- xml2::xml_find_first(doc, "//*[local-name()='c'][@t='e' or *[local-name()='f']]")
    if (!inherits(bad, "xml_missing")) {
      stop("Excel error or formula at ", xml2::xml_attr(bad, "r"), " in ", basename(part),
        ". Fix errors and paste values on all sheets.", call. = FALSE)
    }
  }

  x <- addBenthicData_table(path, "Counts", c("Sample", "Taxon", "Count"),
    c("Rank", "TSN", "LifeStage", "LabFlag", "CollectionDate", "LabSampleNo",
      "LabReportNo", "Taxonomist", "FractionProcessed", "SieveSizeUm", "LabTaxonCode"))
  check <- function(invalid, message) addBenthicData_check(invalid, "Counts", x$source_row_number, message)
  for (field in c("Count", "TSN", "SieveSizeUm")) {
    value <- x[[field]]
    number <- suppressWarnings(as.numeric(value))
    minimum <- as.integer(field != "Count")
    check(!is.na(value) & (!grepl("^[0-9]+$", value) | !is.finite(number) |
      number < minimum | number > .Machine$integer.max),
      sprintf("%s must be a whole number from %d to 2147483647.", field, minimum))
    data.table::set(x, j = field, value = as.integer(number))
  }
  fraction <- suppressWarnings(as.numeric(x$FractionProcessed))
  check(!is.na(x$FractionProcessed) & (!is.finite(fraction) | fraction <= 0 | fraction > 1),
    "FractionProcessed must be greater than 0 and at most 1. Enter 0.25 for 25%.")
  check(grepl("^(grand[ ]+)?(sub[ -]?)?totals?\\b", x$Taxon, ignore.case = TRUE),
    "Put totals on Reports only.")
  # Excel dates read as text are serials. Re-read the date column with its
  # native type to respect the workbook's date system and reject plain numbers.
  date <- x$CollectionDate
  if (any(!is.na(date))) {
    col <- match("CollectionDate", names(x))
    dates <- readxl::read_xlsx(path, sheet = "Counts", col_names = FALSE, col_types = "list",
      range = readxl::cell_limits(c(2L, col), c(max(x$source_row_number), col)),
      .name_repair = "minimal")[[1L]][x$source_row_number - 1L]
    date <- vapply(dates, function(d) {
      if (inherits(d, "POSIXt") && as.numeric(d) %% 86400 == 0) format(d, "%Y-%m-%d", tz = "UTC")
      else as.character(d)
    }, character(1L))
  }
  parsed <- as.Date(date, format = "%Y-%m-%d")
  check(!is.na(date) & (is.na(parsed) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)),
    "CollectionDate must be a real Excel date or YYYY-MM-DD.")
  samples <- data.table::data.table(
    sample_key = x$Sample, label = x$Sample, collection_date = parsed,
    lab_sample_no = x$LabSampleNo, lab_report_no = x$LabReportNo, taxonomist = x$Taxonomist,
    fraction_processed = fraction, sieve_size_um = x$SieveSizeUm
  )
  check(!duplicated(samples) & duplicated(samples$sample_key),
    "Repeat the same sample metadata on every row for this Sample.")
  samples <- as.data.frame(unique(samples))
  rows <- data.frame(
    sample_key = x$Sample, taxon_name = x$Taxon, taxon_rank = tolower(x$Rank),
    itis_tsn = x$TSN, lab_taxon_code = x$LabTaxonCode, count = x$Count, life_stage = x$LifeStage, lab_flag = x$LabFlag,
    source_sheet = "Counts", source_row_number = x$source_row_number,
    source_column_number = x$source_column_number
  )
  check(duplicated(rows[c("sample_key", "taxon_name", "taxon_rank", "itis_tsn", "lab_taxon_code", "count", "life_stage", "lab_flag")]), "Duplicate observation. Check the source for repeated rows.")
  reports <- rows[FALSE, ]
  if ("Reports" %in% sheets) {
    y <- addBenthicData_table(path, "Reports",
      c("Sample", "Label", "ReportedCount", "Resolution", "Included", "Subtotal"))
    check_report <- function(invalid, message) addBenthicData_check(invalid, "Reports", y$source_row_number, message)
    check_report(!y$Sample %in% samples$sample_key, "Sample must match Counts exactly.")
    count <- suppressWarnings(as.numeric(y$ReportedCount))
    check_report(!is.finite(count) | count < 0, "ReportedCount must be a non-negative number.")
    resolutions <- c("as identified", "phylum", "subphylum", "class", "order", "family",
      "subfamily", "tribe", "genus", "species")
    check_report(!y$Resolution %in% resolutions, "Use a Resolution listed in the guide.")
    check_report(!y$Included %in% c("yes", "no") | !y$Subtotal %in% c("yes", "no"),
      "Included and Subtotal each require yes or no.")
    check_report(grepl("^(grand[ ]+)?(sub[ -]?)?totals?\\b", y$Label, ignore.case = TRUE) & y$Subtotal != "yes",
      "Mark totals with Subtotal set to yes.")
    check_report(duplicated(y, by = c("Sample", "Label", "ReportedCount", "Resolution", "Included", "Subtotal")),
      "Duplicate report row.")
    # Reuse a reviewed identity only for an unambiguous label within this
    # sample and resolution. Report-only labels and totals remain unlinked.
    first <- which(!duplicated(rows[c("sample_key", "taxon_name", "taxon_rank", "itis_tsn")]))
    ids <- rows[first, ]
    keys <- paste(ids$sample_key, ids$taxon_name, sep = "\r")
    hit <- match(paste(y$Sample, y$Label, sep = "\r"), keys)
    hit[keys[hit] %in% keys[duplicated(keys)] | (y$Resolution != "as identified" &
      (is.na(ids$taxon_rank[hit]) | y$Resolution != ids$taxon_rank[hit]))] <- NA_integer_
    reports <- data.frame(
      sample_key = y$Sample, taxon_name = y$Label, identity_row = first[hit], count = count, reporting_resolution = y$Resolution,
      included_in_report_total = y$Included == "yes", is_subtotal = y$Subtotal == "yes",
      source_sheet = rep.int("Reports", nrow(y)), source_row_number = y$source_row_number,
      source_column_number = y$source_column_number
    )
  }
  list(samples = samples, rows = rows, reports = reports, sheet = "Counts")
}
