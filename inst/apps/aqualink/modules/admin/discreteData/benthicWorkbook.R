# Preserve worksheet coordinates and keep observed and reported values separate.
addBenthicData_normalize <- function(value) {
  tolower(gsub("[^[:alnum:]]", "", trimws(as.character(value))))
}

addBenthicData_collection_date <- function(value) {
  parsed <- addDiscData_as_date(value)
  abbreviated <- which(is.na(parsed) & grepl("^\\d{1,2}-[a-z]{3}-\\d{2}$", value, ignore.case = TRUE))
  parsed[abbreviated] <- as.Date(value[abbreviated], format = "%d-%b-%y")
  parsed
}

addBenthicData_read_sheet <- function(path, sheet, max_rows = NA_integer_) {
  x <- readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(max_rows, NA)), .name_repair = "minimal"
  )
  as.matrix(x)
}

addBenthicData_sheet_type <- function(cells) {
  if (!nrow(cells) || ncol(cells) < 2L) return(NA_character_)
  rows <- seq_len(min(20L, nrow(cells)))
  headers <- lapply(rows, function(row) addBenthicData_normalize(cells[row, ]))
  if (any(vapply(headers, function(header) {
    all(c("sample", "taxon", "count") %in% header)
  }, logical(1L)))) return("long")

  labels <- addBenthicData_normalize(cells[rows, 1])
  sample_row <- match("sample", labels)
  date_row <- match("samplecollectiondate", labels)
  if (is.na(sample_row) || is.na(date_row)) return(NA_character_)
  sample_columns <- which(!is.na(cells[sample_row, -1L])) + 1L
  if ("subsample" %in% labels || "sievesize" %in% labels) {
    if (length(sample_columns) > 1L && all(diff(sample_columns) == 2L) ||
        length(sample_columns) == 1L && sample_columns < ncol(cells)) return("lab observed")
    return(NA_character_)
  }
  if (length(sample_columns) && all(diff(sample_columns) == 1L)) return("lab report")
  NA_character_
}

addBenthicData_taxon_columns <- function(label) {
  clean <- trimws(sub("^[|[:space:]]+", "", label))
  rank <- tolower(sub(":.*$", "", clean))
  recognized <- grepl(":", clean, fixed = TRUE) & rank %in% c(
    "kingdom", "phylum", "subphylum", "class", "subclass", "order",
    "suborder", "infraorder", "superfamily", "family", "subfamily",
    "tribe", "genus", "species", "species group", "subspecies"
  )
  data.frame(
    taxon_name = trimws(ifelse(recognized, sub("^[^:]+:", "", clean), clean)),
    taxon_rank = ifelse(recognized, rank, NA_character_)
  )
}

addBenthicData_numeric_counts <- function(value, coordinates, observed = TRUE) {
  number <- suppressWarnings(as.numeric(value))
  invalid <- !is.na(value) & (!is.finite(number) | number < 0)
  if (observed) {
    invalid <- invalid | (!is.na(number) & (number != trunc(number) | number > .Machine$integer.max))
  }
  if (any(invalid)) {
    stop("Invalid ", if (observed) "observed count" else "reported count", " at ",
         coordinates[which(invalid)[1L]], ".", call. = FALSE)
  }
  if (observed) as.integer(number) else number
}

addBenthicData_read_lab_matrix <- function(cells, sheet, type) {
  observed <- identical(type, "lab observed")
  row_labels <- cells[, 1]
  keys <- addBenthicData_normalize(row_labels)
  sample_row <- match("sample", keys)
  date_row <- match("samplecollectiondate", keys)
  lab_row <- match("cc", keys)
  columns <- which(!is.na(cells[sample_row, -1L])) + 1L
  metadata <- function(row) {
    if (is.na(row)) rep(NA_character_, length(columns)) else cells[row, columns]
  }
  labels <- metadata(sample_row)
  lab_number <- metadata(lab_row)
  reported_dates <- addBenthicData_collection_date(metadata(date_row))
  percentage <- suppressWarnings(as.numeric(sub("%$", "", metadata(match("subsample", keys)))))
  fraction <- ifelse(percentage > 0 & percentage <= 100, percentage / 100, NA_real_)
  sieve <- suppressWarnings(as.integer(metadata(match("sievesize", keys))))
  sieve[!is.na(sieve) & sieve <= 0L] <- NA_integer_
  taxonomist <- grep("^Taxonomist:", row_labels, value = TRUE, ignore.case = TRUE)
  samples <- data.frame(
    sample_key = as.character(columns), label = labels, collection_date = reported_dates,
    lab_sample_no = lab_number,
    taxonomist = if (length(taxonomist)) trimws(sub("^[^:]+:", "", taxonomist[1L])) else NA_character_,
    fraction_processed = fraction, sieve_size_um = sieve
  )
  separator <- which(keys %in% "taxapresentbutnotincluded")
  excluded_from <- if (length(separator)) separator[1L] else Inf
  total <- keys %in% c("total", "totals")
  after_header <- seq_len(nrow(cells)) > max(c(sample_row, date_row, lab_row,
    match("subsample", keys), match("sievesize", keys)), na.rm = TRUE)
  rows <- which(after_header & !is.na(row_labels) & keys != "taxapresentbutnotincluded" &
    (!observed | !total))
  values <- cells[rows, columns, drop = FALSE]
  indices <- which(!is.na(values), arr.ind = TRUE)
  source_row <- rows[indices[, 1]]
  source_col <- columns[indices[, 2]]
  counts <- addBenthicData_numeric_counts(
    values[indices], paste0(sheet, " row ", source_row, ", column ", source_col),
    observed = observed
  )
  if (observed) {
    present <- counts > 0L
    source_row <- source_row[present]
    source_col <- source_col[present]
    counts <- counts[present]
  }
  taxa <- addBenthicData_taxon_columns(row_labels[source_row])
  life_stage <- rep(NA_character_, length(counts))
  if (observed) {
    annotated <- which(source_col < ncol(cells))
    life_stage[annotated] <- cells[cbind(source_row[annotated], source_col[annotated] + 1L)]
  }
  data <- data.frame(
    sample_key = as.character(source_col), taxa, itis_tsn = rep(NA_integer_, length(counts)),
    count = counts, source_sheet = rep(sheet, length(counts)),
    source_row_number = source_row, source_column_number = source_col,
    life_stage = life_stage,
    lab_flag = ifelse(observed & source_row > excluded_from, "Excluded from report total", NA_character_),
    included_in_report_total = source_row < excluded_from, is_subtotal = total[source_row]
  )
  # The lab matrix uses ND (non-distinct) alongside ordinary life stages.
  nd <- which(toupper(data$life_stage) == "ND")
  if (length(nd)) {
    data$lab_flag[nd] <- ifelse(
      is.na(data$lab_flag[nd]), "ND", paste("ND", data$lab_flag[nd], sep = " / ")
    )
    data$life_stage[nd] <- NA_character_
  }
  list(samples = samples, rows = data)
}

addBenthicData_read_long <- function(cells, sheet) {
  header_rows <- seq_len(min(nrow(cells), 20L))
  header <- which(vapply(header_rows, function(row) {
    all(c("sample", "taxon", "count") %in% addBenthicData_normalize(cells[row, ]))
  }, logical(1L)))[1L]
  if (is.na(header)) stop("The count table needs Sample, Taxon, and Count columns.", call. = FALSE)
  keys <- addBenthicData_normalize(cells[header, ])
  sources <- which(seq_len(nrow(cells)) > header &
    rowSums(!is.na(cells)) > 0L)
  if (!length(sources)) stop("The count table has no data rows.", call. = FALSE)
  column <- function(key) {
    position <- match(key, keys)
    if (is.na(position)) rep(NA_character_, length(sources)) else cells[sources, position]
  }
  sample <- column("sample")
  taxon <- column("taxon")
  value <- column("count")
  if (anyNA(sample) || anyNA(taxon) || anyNA(value)) {
    stop("Sample, taxon, and count are required on every data row.", call. = FALSE)
  }
  tsn_text <- column("tsn")
  tsn <- addBenthicData_numeric_counts(tsn_text, paste("TSN at row", sources))
  if (any(tsn == 0L, na.rm = TRUE)) stop("ITIS TSNs must be positive.", call. = FALSE)
  samples <- unique(data.frame(
    sample_key = sample, label = sample,
    collection_date = addBenthicData_collection_date(column("collectiondate")),
    lab_sample_no = column("labsampleno"), taxonomist = column("taxonomist"),
    fraction_processed = NA_real_, sieve_size_um = NA_integer_
  ))
  if (anyDuplicated(samples$sample_key)) {
    stop("Rows with the same sample label must have the same sample metadata.", call. = FALSE)
  }
  list(
    samples = samples,
    rows = data.frame(
      sample_key = sample, taxon_name = taxon, taxon_rank = tolower(column("rank")),
      itis_tsn = tsn, count = addBenthicData_numeric_counts(value, paste("row", sources)),
      source_sheet = sheet, source_row_number = sources,
      source_column_number = match("count", keys),
      life_stage = column("lifestage"), lab_flag = column("labflag"),
      included_in_report_total = NA, is_subtotal = FALSE
    )
  )
}

addBenthicData_read_workbook <- function(file, sheet = NULL) {
  extension <- tolower(tools::file_ext(file$name))
  if (extension == "csv") {
    cells <- as.matrix(utils::read.csv(
      file$datapath, header = FALSE, colClasses = "character",
      na.strings = "", strip.white = TRUE, check.names = FALSE, fileEncoding = "UTF-8-BOM"
    ))
    data <- addBenthicData_read_long(cells, "CSV")
    data$reports <- data$rows[FALSE, ]
    data$sheet <- "CSV"
    return(data)
  }
  if (!extension %in% c("xlsx", "xls")) stop("Choose an Excel workbook or CSV.", call. = FALSE)
  sheets <- readxl::excel_sheets(file$datapath)
  headers <- stats::setNames(lapply(sheets, function(name) {
    addBenthicData_read_sheet(file$datapath, name, max_rows = 20L)
  }), sheets)
  types <- vapply(headers, addBenthicData_sheet_type, character(1L))
  candidates <- names(types)[which(types %in% c("lab observed", "long"))]
  if (!length(candidates)) {
    stop("No observed-count sheet was found. Use the lab raw matrix or a table with Sample, Taxon, and Count.", call. = FALSE)
  }
  if (is.null(sheet) || !sheet %in% candidates) sheet <- candidates[1L]
  cells <- addBenthicData_read_sheet(file$datapath, sheet)
  data <- if (types[[sheet]] == "long") {
    addBenthicData_read_long(cells, sheet)
  } else {
    addBenthicData_read_lab_matrix(cells, sheet, types[[sheet]])
  }
  data$reports <- data$rows[FALSE, ]
  report_names <- names(types)[which(types == "lab report" & grepl("^Whole Sample Data(?: Family)?$", names(types), ignore.case = TRUE, perl = TRUE))]
  if (types[[sheet]] == "lab observed" && length(report_names)) {
    reports <- lapply(report_names, function(name) {
      tab <- addBenthicData_read_lab_matrix(
        addBenthicData_read_sheet(file$datapath, name), name, "lab report"
      )
      map <- match(tab$samples$lab_sample_no, data$samples$lab_sample_no)
      needs_label <- is.na(tab$samples$lab_sample_no) | is.na(map)
      map[needs_label] <- match(
        paste(tab$samples$label, tab$samples$collection_date)[needs_label],
        paste(data$samples$label, data$samples$collection_date)
      )
      if (anyNA(map) || anyDuplicated(map)) {
        stop("Could not uniquely link the reported counts in ", name, " to the raw samples.", call. = FALSE)
      }
      tab$rows$sample_key <- data$samples$sample_key[map[match(tab$rows$sample_key, tab$samples$sample_key)]]
      tab$rows$reporting_resolution <- if (grepl("Family$", name, ignore.case = TRUE)) "family" else "as identified"
      tab$rows
    })
    data$reports <- do.call(rbind, reports)
  }
  data$sheet <- sheet
  data$candidates <- candidates
  data
}
