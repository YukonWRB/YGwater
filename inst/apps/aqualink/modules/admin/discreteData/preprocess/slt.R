# Legacy sample loading table. The headings, rather than their positions
# or worksheet name, identify the data table.
read_slt <- function(path) {
  metadata <- c(
    station = "stn code",
    date = "smpl date",
    time = "time",
    class = "class",
    id = "sample number",
    qc_target = "qc target sample no.",
    sampler = "smpld by",
    agency = "smpl agency",
    comment = "sample comments"
  )
  sheets <- readxl::excel_sheets(path)
  tables <- lapply(sheets, function(sheet) {
    header <- readxl::read_xlsx(
      path,
      sheet = sheet,
      range = readxl::cell_rows(1:2),
      col_names = FALSE,
      col_types = "text",
      .name_repair = "minimal"
    )
    reference_labels <- tolower(trimws(unlist(header[1L, ], use.names = FALSE)))
    reference_columns <- match(c("param name", "paramcode"), reference_labels)
    if (!anyNA(reference_columns)) {
      reference <- readxl::read_xlsx(
        path, sheet = sheet, col_names = TRUE, col_types = "text",
        .name_repair = "minimal"
      )
      label <- tolower(trimws(reference[[reference_columns[[1L]]]]))
      code <- tolower(trimws(reference[[reference_columns[[2L]]]]))
      return(list(depth_codes = code[label %in% "depth, water column"]))
    }
    labels <- tolower(trimws(unlist(header[2L, ], use.names = FALSE)))
    if (!all(metadata[c("station", "date", "time", "class")] %in% labels)) {
      return(NULL)
    }
    # Anchor at A3 so the source row survives empty rows and leading columns.
    data <- readxl::read_xlsx(
      path,
      sheet = sheet,
      range = readxl::cell_limits(c(3, 1), c(NA, NA)),
      col_names = FALSE,
      col_types = "text",
      .name_repair = "minimal"
    )
    if (!nrow(data) || !any(!is.na(as.matrix(data)))) {
      return(NULL)
    }
    list(header = header, labels = labels, data = data)
  })
  populated <- which(vapply(tables, function(x) !is.null(x$data), logical(1)))
  if (!length(populated)) {
    stop(
      "No populated SLT sample table was found. Row 2 must contain Stn Code, ",
      "Smpl Date, Time and Class. Sheets checked: ",
      paste(sheets, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (length(populated) > 1L) {
    stop(
      "Several sheets contain SLT sample tables: ",
      paste(sheets[populated], collapse = ", "),
      ". In an import copy, keep only the intended data table and try again.",
      call. = FALSE
    )
  }

  table <- tables[[populated]]
  data <- table$data
  heading <- trimws(unlist(table$header[1L, ], use.names = FALSE))
  length(heading) <- ncol(data)
  heading_key <- tolower(heading)
  column <- function(field) {
    i <- which(table$labels == metadata[[field]])
    if (length(i) > 1L) {
      stop("Repeated SLT heading: ", metadata[[field]], ".", call. = FALSE)
    }
    if (length(i)) trimws(data[[i]]) else rep(NA_character_, nrow(data))
  }
  station <- column("station")
  date <- column("date")
  time <- column("time")
  sample_class <- toupper(column("class"))
  sample_number <- column("id")
  comment <- column("comment")
  sampler <- column("sampler")
  agency <- column("agency")
  qc_target <- column("qc_target")

  not_taken_col <- which(heading_key %in% c("not taken", "snt"))
  not_taken <- sample_class %in% "N"
  for (i in not_taken_col) {
    not_taken <- not_taken |
      !tolower(trimws(data[[i]])) %in% c(NA, "", "0", "no", "n", "false")
  }
  # Result columns follow the sample fields. Retain new named columns for
  # mapping, even when they aren't listed on the workbook's reference tab.
  metadata_cols <- which(table$labels %in% metadata)
  result_cols <- setdiff(
    which(seq_along(heading) > max(metadata_cols)),
    not_taken_col
  )
  codes <- c(
    "specific conductance" = "Cond-F",
    "cond-f" = "Cond-F",
    "specific conductance (calculated)" = "Cond-F-calculated",
    "conductivity" = "Condy-F",
    "condy-f" = "Condy-F",
    "oxygen, dissolved" = "O-DO-F",
    "o-do-f" = "O-DO-F",
    "dissolved oxygen saturation" = "O-DO-F-sat",
    "o-do-f-sat" = "O-DO-F-sat",
    "dissolved oxygen saturation (calculated)" = "O-DO-F-sat-calculated",
    "oxidation reduction potential (orp)" = "ORP-F",
    "orp" = "ORP-F",
    "orp-f" = "ORP-F",
    "ph" = "pH-F",
    "ph-f" = "pH-F",
    "temperature, water" = "Temp-F",
    "temp-f" = "Temp-F",
    "volume of water purged from well prior to sampling" = "PurgeVol",
    "purgevol" = "PurgeVol",
    "depth to water" = "DTW_btoc",
    "dtw_btoc" = "DTW_btoc",
    "top of casing height above ground" = "TOC_Height",
    "toc_height" = "TOC_Height",
    "depth, well" = "Well_Depth",
    "well_depth" = "Well_Depth",
    "total dissilved solid" = "TDS",
    "total dissolved solid" = "TDS",
    "total dissolved solids" = "TDS",
    "tds" = "TDS",
    "salinity" = "Salinity"
  )
  # Some legends give this heading the depth-to-water code. A separate depth
  # to water column takes precedence over that alias.
  legend_depth <- unique(unlist(lapply(tables, `[[`, "depth_codes"), use.names = FALSE))
  codes["depth, water column"] <- if (!any(codes[heading_key] %in% "DTW_btoc") &&
      identical(legend_depth[!is.na(legend_depth)], "dtw_btoc")) {
    "DTW_btoc"
  } else {
    "Water_Column_Depth"
  }
  parameter <- unname(codes[heading_key])
  unknown <- is.na(parameter)
  parameter[unknown] <- heading[unknown]
  unit <- unlist(table$header[2L, ], use.names = FALSE)
  length(unit) <- ncol(data)
  unit <- gsub("[\u00B5\u03BC]", "u", trimws(unit))
  unit[unit %in% "m btoc"] <- "m"

  values <- as.matrix(data[result_cols])
  observed <- !matrix(
    tolower(trimws(values)) %in% c(NA, "", "na", "n/a", "nr", "n/r"),
    nrow(data),
    length(result_cols)
  )
  rows_without_results <- !not_taken & !rowSums(observed) & !is.na(station)
  observed[not_taken, ] <- FALSE
  index <- which(observed, arr.ind = TRUE)
  r <- index[, 1L]
  j <- result_cols[index[, 2L]]
  if (anyNA(heading[j]) || any(!nzchar(heading[j]))) {
    stop("SLT result cells have no parameter heading in row 1.", call. = FALSE)
  }
  if (anyNA(station[r])) {
    stop(
      "Missing SLT station code at Excel row ",
      paste(sort(unique(r[is.na(station[r])] + 2L)), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  type_names <- c(
    M = "sample-routine",
    QR = "QC-sample-field replicate",
    D = "QC-sample-field replicate",
    QFB = "QC-sample-field blank",
    QTB = "QC-sample-trip blank"
  )
  sample_type <- unname(type_names[sample_class])
  unexpected <- unique(sample_class[r][
    !is.na(sample_class[r]) & is.na(sample_type[r])
  ])
  if (length(unexpected)) {
    stop(
      "Unrecognized SLT sample class: ",
      paste(unexpected, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  # Reading as text preserves mixed Excel fractions and manually typed clocks.
  # Converting only numeric dates in 1904 workbooks leaves shared date parsing
  # and the import profile's time zone in charge of the resulting instant.
  if (length(r) && identical(openxlsx::getDateOrigin(path), "1904-01-01")) {
    serial <- grepl("^[0-9]+(?:[.][0-9]+)?$", date, perl = TRUE)
    date[serial] <- as.character(as.numeric(date[serial]) + 1462)
  }
  clock <- suppressWarnings(as.numeric(time))
  fraction <- which(!is.na(clock) & clock >= 0 & clock < 1)
  seconds <- round(clock[fraction] * 86400) %% 86400
  time[fraction] <- sprintf(
    "%02d:%02d:%02d",
    seconds %/% 3600,
    (seconds %% 3600) %/% 60,
    seconds %% 60
  )

  # The legacy sample number is usually blank. Use station, date and class,
  # and add the original Excel row when those fields still identify a tie.
  date_label <- date
  serial <- which(grepl("^[0-9]{5}(?:[.][0-9]+)?$", date, perl = TRUE))
  date_label[serial] <- format(as.Date(
    floor(as.numeric(date[serial])),
    origin = "1899-12-30"
  ))
  sample_id <- paste(station, date_label, sample_class, sep = " / ")
  has_id <- !is.na(sample_number)
  sample_id[has_id] <- sample_number[has_id]
  competing <- duplicated(sample_id) | duplicated(sample_id, fromLast = TRUE)
  sample_id[competing] <- paste0(
    sample_id[competing],
    " / row ",
    which(competing) + 2L
  )
  sample_note <- sub(
    "^\n+|\n+$",
    "",
    paste(
      ifelse(is.na(comment), "", comment),
      ifelse(is.na(sampler), "", paste("Sampled by", sampler)),
      ifelse(is.na(agency), "", paste("Sampling agency", agency)),
      ifelse(is.na(qc_target), "", paste("QC target sample", qc_target)),
      sep = "\n"
    ),
    perl = TRUE
  )
  sample_note <- gsub("\n{2,}", "\n", trimws(sample_note))
  calculated <- grepl("[(]calculated[)]$", heading_key[j])
  list(
    rows = data.table::data.table(
      Station = station[r],
      Date = date[r],
      Time = time[r],
      Sample = sample_id[r],
      Class = sample_class[r],
      SampleType = sample_type[r],
      ParameterCode = parameter[j],
      Parameter = heading[j],
      Unit = unit[j],
      Result = values[index],
      SampleComment = sample_note[r],
      ResultComment = ifelse(
        calculated,
        "Calculated in source workbook.",
        NA_character_
      )
    ),
    source_row_number = r + 2L,
    worksheet = sheets[[populated]],
    omitted_samples = c(
      "marked Not Taken" = sum(not_taken),
      "without readings" = sum(rows_without_results)
    )
  )
}

list(
  id = "slt",
  label = "Sample loading table (SLT Excel)",
  version = "1",
  extensions = ".xlsx",
  instructions = c(
    "Upload the original field workbook. AquaLink finds the sample table by its headings, regardless of tab name. If more than one tab contains a populated sample table, keep one data tab per import copy.",
    "Rows marked Not Taken and rows without readings are reported in the preview. Measured and calculated values have separate source codes where the workbook labels them."
  ),
  column_map = list(
    station_code = "Station",
    sample_date = "Date",
    sample_time = "Time",
    source_sample_id = "Sample",
    parameter_code = "ParameterCode",
    parameter_name = "Parameter",
    unit = "Unit",
    result = "Result",
    sample_comment = "SampleComment",
    result_comment = "ResultComment"
  ),
  sample_type_column = "SampleType",
  require_sample_time = TRUE,
  media_by_location_suffix = c(SW = "freshwater (surface)", GW = "groundwater"),
  read = read_slt
)
