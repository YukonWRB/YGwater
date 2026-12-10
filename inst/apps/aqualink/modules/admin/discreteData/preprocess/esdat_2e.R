# Read the sample and chemistry tables from a lab's ESdat ELDF 2e ZIP.
# Keep ordinary field-sample records in the discrete import workflow. Report
# other sample types and retain them in the original archive for review.
read_esdat_2e <- function(path) {
  members <- suppressWarnings(utils::unzip(path, list = TRUE))
  if (!is.data.frame(members)) {
    stop("Choose an ESdat 2e ZIP archive.", call. = FALSE)
  }

  read_table <- function(suffix, required) {
    matches <- members$Name[endsWith(tolower(members$Name), tolower(suffix))]
    if (length(matches) != 1L) {
      stop(
        "The ESdat ZIP must contain exactly one ",
        suffix,
        " file.",
        call. = FALSE
      )
    }
    # Read only the named CSV members. ZIP contents are never extracted to disk.
    stream <- unz(path, matches[[1]], open = "rb")
    on.exit(close(stream))
    lines <- sub(
      "^\ufeff",
      "",
      readLines(stream, warn = FALSE),
      useBytes = TRUE
    )
    if (!length(lines)) {
      stop("The ESdat CSV is empty: ", suffix, call. = FALSE)
    }
    if (!all(validUTF8(lines))) {
      lines <- iconv(lines, from = "CP1252", to = "UTF-8")
      if (anyNA(lines)) {
        stop("The ESdat CSV contains undecodable text: ", suffix, call. = FALSE)
      }
    }
    table <- withCallingHandlers(
      data.table::fread(
        text = paste(lines, collapse = "\n"),
        sep = ",",
        header = TRUE,
        colClasses = "character",
        encoding = "UTF-8",
        na.strings = NULL
      ),
      warning = function(w) {
        stop(
          "Could not read ",
          suffix,
          ": ",
          conditionMessage(w),
          call. = FALSE
        )
      }
    )
    data.table::setnames(table, trimws(names(table)))
    missing <- setdiff(required, names(table))
    if (length(missing) || anyDuplicated(names(table))) {
      stop(
        "Missing or duplicate headings in ",
        suffix,
        if (length(missing)) paste0(": ", paste(missing, collapse = ", ")),
        call. = FALSE
      )
    }
    table
  }

  samples <- read_table(
    ".Sample2e.csv",
    c(
      "SampleCode",
      "Field_ID",
      "Sampled_Date_Time",
      "Sample_Type",
      "Lab_SampleID"
    )
  )
  chemistry <- read_table(
    ".Chemistry2e.csv",
    c(
      "SampleCode",
      "ChemCode",
      "OriginalChemName",
      "Prefix",
      "Result",
      "Result_Unit"
    )
  )
  sample_codes <- trimws(samples$SampleCode)
  chemistry_codes <- trimws(chemistry$SampleCode)
  if (
    anyNA(sample_codes) ||
      any(!nzchar(sample_codes)) ||
      anyDuplicated(sample_codes)
  ) {
    stop(
      "The ESdat sample table must have a unique SampleCode for every sample.",
      call. = FALSE
    )
  }
  matched <- match(chemistry_codes, sample_codes)
  if (anyNA(matched)) {
    stop(
      "Some ESdat chemistry rows have no matching SampleCode in the sample table.",
      call. = FALSE
    )
  }
  sample_types <- toupper(trimws(samples$Sample_Type))
  if (anyNA(sample_types) || any(!nzchar(sample_types))) {
    stop("The ESdat sample table has missing sample types.", call. = FALSE)
  }
  is_field <- sample_types[matched] == "NORMAL"
  omitted <- table(sample_types[matched[!is_field]])
  sample_columns <- setdiff(names(samples), "SampleCode")
  if (length(intersect(sample_columns, names(chemistry)))) {
    stop(
      "The ESdat sample and chemistry tables have overlapping headings.",
      call. = FALSE
    )
  }
  rows <- cbind(
    chemistry[which(is_field)],
    samples[matched[is_field], sample_columns, with = FALSE]
  )
  data.table::set(rows, j = "SampleCode", value = chemistry_codes[is_field])
  prefix <- trimws(rows$Prefix)
  if (any(!is.na(prefix) & !prefix %in% c("", "<", ">"))) {
    stop(
      "The ESdat chemistry table contains an unrecognized result prefix.",
      call. = FALSE
    )
  }
  prefix[is.na(prefix)] <- ""
  result <- trimws(rows$Result)
  reported <- ifelse(
    is.na(result) | !nzchar(result),
    NA_character_,
    paste0(prefix, result)
  )
  reported[suppressWarnings(as.numeric(result)) %in% -999] <- "Aborted analysis"
  data.table::set(rows, j = "ReportedResult", value = reported)
  if (all(c("EQL", "EQL_Units") %in% names(rows))) {
    # The current long-table mapper expects limits in the result unit.
    same_unit <- !is.na(rows$EQL_Units) &
      !is.na(rows$Result_Unit) &
      trimws(rows$EQL_Units) == trimws(rows$Result_Unit)
    data.table::set(
      rows,
      j = "ReportingLimit",
      value = ifelse(same_unit, rows$EQL, NA_character_)
    )
  }
  # ESdat uses English month names. Normalize dates for the shared time-zone parser.
  normalize_dates <- function(value) {
    pattern <- "^(\\d{1,2})[ -]([A-Za-z]{3})[ -](\\d{4})(?=\\s|$)"
    full <- paste0(pattern, ".*$")
    value <- trimws(value)
    found <- grepl(pattern, value, perl = TRUE)
    month <- match(
      tolower(sub(full, "\\2", value[found], perl = TRUE)),
      tolower(month.abb)
    )
    day <- as.integer(sub(full, "\\1", value[found], perl = TRUE))
    year <- as.integer(sub(full, "\\3", value[found], perl = TRUE))
    suffix <- sub(pattern, "", value[found], perl = TRUE)
    value[found] <- ifelse(
      is.na(month),
      NA_character_,
      paste0(sprintf("%04d-%02d-%02d", year, month, day), suffix)
    )
    value
  }
  data.table::set(
    rows,
    j = "Sampled_Date_Time",
    value = normalize_dates(rows$Sampled_Date_Time)
  )
  if ("Analysed_Date" %in% names(rows)) {
    data.table::set(
      rows,
      j = "Analysed_Date",
      value = normalize_dates(rows$Analysed_Date)
    )
  }
  list(
    rows = rows,
    source_row_number = which(is_field) + 1L,
    omitted = stats::setNames(as.integer(omitted), names(omitted))
  )
}

list(
  id = "esdat_2e",
  label = "ESdat 2e (ZIP)",
  version = "1",
  extensions = ".zip",
  instructions = c(
    "Upload the original ESdat ELDF 2e ZIP. It must contain one Sample2e.csv file and one Chemistry2e.csv file. The lab's filename prefixes are fine. The Header.xml file can stay in the ZIP but is not used.",
    "The preview includes samples coded Normal and shows counts for other sample types in the ZIP."
  ),
  column_map = list(
    station_code = "Field_ID",
    sample_date = "Sampled_Date_Time",
    source_sample_id = "SampleCode",
    lab_sample_id = "Lab_SampleID",
    lab_report_no = "Lab_Report_Number",
    parameter_code = "ChemCode",
    parameter_name = "OriginalChemName",
    unit = "Result_Unit",
    result = "ReportedResult",
    result_flag = "Lab_Qualifier",
    reporting_detection_limit = "ReportingLimit",
    result_comment = "Comments",
    sample_comment = "Lab_Comments",
    analysis_datetime = "Analysed_Date",
    match_columns = c(
      "OriginalChemName",
      "Matrix_Type",
      "Sample_Type",
      "Total_or_Filtered",
      "Result_Type",
      "Method_Name"
    )
  ),
  read = read_esdat_2e
)
