# The parser runs without a database in the preview worker. Resolution happens
# only after the module has checked the profile snapshot and matched locations.
.datatable.aware <- TRUE
sheets <- list(
  Samples = c(
    "SampleKey",
    "Station",
    "CollectedAt",
    "Medium",
    "SampleType",
    "CollectionMethod",
    "Owner",
    "DepthHeightM",
    "SampleNote"
  ),
  Analytes = c(
    "AnalyteKey",
    "Parameter",
    "Matrix",
    "Unit",
    "ResultType",
    "ValueType",
    "Fraction",
    "Basis",
    "Speciation",
    "Target",
    "EndpointMode",
    "EndpointPH",
    "AnalysisConditions",
    "Protocol"
  ),
  Results = c(
    "SampleKey",
    "AnalyteKey",
    "Value",
    "Condition",
    "Limit",
    "Laboratory",
    "LabSampleNo",
    "LabReportNo",
    "AnalyzedAt",
    "ResultNote"
  )
)
required <- list(
  Samples = c("SampleKey", "Station", "CollectedAt"),
  Analytes = sheets$Analytes[1:6],
  Results = c("SampleKey", "AnalyteKey")
)

check_rows <- function(bad, sheet, index, message) {
  if (any(bad)) {
    stop(sheet, " row ", index[which(bad)[1L]], ". ", message, call. = FALSE)
  }
}

read_standard <- function(path) {
  tabs <- readxl::excel_sheets(path)
  allowed <- c(names(sheets), "Parameters", "Codes", "Examples", "START.HERE")
  if (!all(names(sheets) %in% tabs) || any(!tabs %in% allowed)) {
    stop(
      "Use the standard .xlsx template with Samples, Analytes and Results tabs. Remove extra tabs.",
      call. = FALSE
    )
  }
  # Cached formulas and error cells can look like valid values or blanks.
  parts <- utils::unzip(path, list = TRUE)$Name
  for (part in grep("^xl/worksheets/[^/]+[.]xml$", parts, value = TRUE)) {
    stream <- unz(path, part, "rb")
    doc <- tryCatch(
      xml2::read_xml(stream, options = "NONET"),
      finally = close(stream)
    )
    bad <- xml2::xml_find_first(
      doc,
      "//*[local-name()='c'][@t='e' or *[local-name()='f']]"
    )
    if (!inherits(bad, "xml_missing")) {
      stop(
        "Fix the Excel error or formula at ",
        xml2::xml_attr(bad, "r"),
        " in ",
        basename(part),
        ". Paste values on all sheets.",
        call. = FALSE
      )
    }
  }
  tables <- list()
  for (sheet in names(sheets)) {
    cells <- readxl::read_xlsx(
      path,
      sheet = sheet,
      col_types = "text",
      range = readxl::cell_limits(c(1L, 1L), c(NA, NA)),
      .name_repair = "minimal"
    )
    headers <- names(cells)
    missing <- setdiff(sheets[[sheet]], headers)
    extra <- setdiff(headers, sheets[[sheet]])
    if (length(missing) || length(extra) || anyDuplicated(headers)) {
      stop(
        sheet,
        " row 1. Keep every template header exactly once.",
        if (length(missing)) paste(" Missing", paste(missing, collapse = ", ")),
        if (length(extra)) paste(" Unexpected", paste(extra, collapse = ", ")),
        call. = FALSE
      )
    }
    keep <- which(rowSums(!is.na(cells)) > 0L)
    if (!length(keep)) {
      stop(sheet, " needs at least one data row.", call. = FALSE)
    }
    x <- data.table::as.data.table(cells)[keep]
    index <- keep + 1L
    for (field in required[[sheet]]) {
      check_rows(is.na(x[[field]]), sheet, index, paste(field, "is required."))
    }
    key <- sheets[[sheet]][1L]
    if (sheet != "Results") {
      check_rows(
        duplicated(x[[key]]),
        sheet,
        index,
        paste(key, "must be unique.")
      )
    }
    for (field in intersect(
      headers,
      c("Value", "Limit", "DepthHeightM", "EndpointPH")
    )) {
      value <- x[[field]]
      number <- suppressWarnings(as.numeric(value))
      check_rows(
        !is.na(value) & !is.finite(number),
        sheet,
        index,
        paste(field, "must be a finite number.")
      )
      data.table::set(x, j = field, value = number)
    }
    for (field in intersect(headers, c("CollectedAt", "AnalyzedAt"))) {
      # readxl can return zero columns for an entirely empty optional range.
      if (all(is.na(x[[field]]))) {
        next
      }
      # Read typed dates separately to respect Excel's 1900 and 1904 calendars.
      col <- match(field, headers)
      typed <- readxl::read_xlsx(
        path,
        sheet = sheet,
        col_types = "list",
        col_names = FALSE,
        range = readxl::cell_limits(c(2L, col), c(max(index), col)),
        .name_repair = "minimal"
      )[[1L]][keep]
      stamp <- vapply(
        typed,
        function(v) {
          if (inherits(v, "POSIXt")) {
            format(v, "%Y-%m-%d %H:%M:%S", tz = "UTC")
          } else {
            as.character(v)
          }
        },
        character(1)
      )
      valid <- grepl(
        "^[0-9]{4}-[0-9]{2}-[0-9]{2} ([01][0-9]|2[0-3]):[0-5][0-9](:[0-5][0-9])?$",
        stamp
      ) &
        !is.na(as.Date(stamp, "%Y-%m-%d"))
      check_rows(
        !is.na(stamp) & !valid,
        sheet,
        index,
        paste(
          field,
          "needs YYYY-MM-DD HH:MM in the selected workbook time zone."
        )
      )
      data.table::set(x, j = field, value = stamp)
    }
    x[[paste0(sheet, "Row")]] <- index
    tables[[sheet]] <- x
  }
  s <- tables$Samples
  a <- tables$Analytes
  r <- tables$Results
  check_rows(
    startsWith(s$SampleKey, "EXAMPLE-"),
    "Samples",
    s$SamplesRow,
    "Replace the example keys."
  )
  check_rows(
    is.na(r$Value) == is.na(r$Condition),
    "Results",
    r$ResultsRow,
    "Supply either Value or Condition, exactly one."
  )
  check_rows(
    !is.na(r$Limit) & (is.na(r$Condition) | r$Limit < 0),
    "Results",
    r$ResultsRow,
    "Limit must be non-negative and accompanied by a condition."
  )
  check_rows(
    duplicated(r[, sheets$Results, with = FALSE]),
    "Results",
    r$ResultsRow,
    "Duplicate result."
  )
  # A many-to-one lookup preserves the exact order and worksheet row of each result.
  si <- match(r$SampleKey, s$SampleKey)
  ai <- match(r$AnalyteKey, a$AnalyteKey)
  check_rows(
    is.na(si),
    "Results",
    r$ResultsRow,
    "Unknown SampleKey. Check Samples."
  )
  check_rows(
    is.na(ai),
    "Results",
    r$ResultsRow,
    "Unknown AnalyteKey. Check Analytes."
  )
  check_rows(
    !s$SampleKey %in% r$SampleKey,
    "Samples",
    s$SamplesRow,
    "No result uses this SampleKey."
  )
  check_rows(
    !a$AnalyteKey %in% r$AnalyteKey,
    "Analytes",
    a$AnalytesRow,
    "No result uses this AnalyteKey."
  )
  check_rows(
    a$ResultType[ai] == "field" &
      (!is.na(r$Laboratory) | !is.na(r$LabSampleNo) | !is.na(r$LabReportNo)),
    "Results",
    r$ResultsRow,
    "Leave laboratory fields blank for field results."
  )
  a$AnalysisConditions <- vapply(
    seq_len(nrow(a)),
    function(i) {
      tryCatch(
        AquaCache::normalizeAnalysisConditions(a$AnalysisConditions[i]),
        error = function(e) {
          stop(
            "Analytes row ",
            a$AnalytesRow[i],
            ". ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )
    },
    character(1)
  )
  rows <- cbind(
    r,
    s[si, setdiff(names(s), "SampleKey"), with = FALSE],
    a[ai, setdiff(names(a), "AnalyteKey"), with = FALSE]
  )
  # Keep condition-only rows visible to the shared long-table reader.
  rows$ResultText <- ifelse(is.na(r$Value), r$Condition, r$Value)
  list(rows = rows, source_row_number = r$ResultsRow, worksheet = "Results")
}

# Both the download and preview use the same query. Numeric IDs never cross
# the workbook boundary. Codes take precedence over labels where available.
standard_catalogue <- function(con) {
  parameters <- DBI::dbGetQuery(
    con,
    "
    SELECT p.parameter_id, p.param_name, p.cas_number,
      l.unit_name AS liquid, s.unit_name AS solid, g.unit_name AS gas,
      n.unit_name AS not_applicable, p.sample_fraction, p.reporting_basis,
      p.result_speciation, p.result_target, p.endpoint,
      to_jsonb(p.analysis_conditions_required_keys)::text AS analysis_conditions_required_keys,
      p.analysis_conditions_required_keys_by_matrix::text AS analysis_conditions_required_keys_by_matrix
    FROM public.parameters p
    LEFT JOIN public.units l ON l.unit_id = p.liquid_unit_id
    LEFT JOIN public.units s ON s.unit_id = p.solid_unit_id
    LEFT JOIN public.units g ON g.unit_id = p.gas_unit_id
    LEFT JOIN public.units n ON n.unit_id = p.not_applicable_unit_id
    ORDER BY p.param_name"
  )
  # Adapter code is sourced independently by import workers.
  if (DBI::dbGetQuery(con, "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL AS ok")$ok) {
    reserved <- DBI::dbGetQuery(con,
      "SELECT parameter_id FROM discrete.derived_parameters WHERE NOT allow_reported")$parameter_id
    parameters <- parameters[!parameters$parameter_id %in% reserved, , drop=FALSE]
  }
  codes <- DBI::dbGetQuery(
    con,
    "
    SELECT 'Basis' AS field, reporting_basis_id AS id, reporting_basis_code AS value, reporting_basis AS label
      FROM discrete.reporting_bases WHERE active
    UNION ALL SELECT 'Speciation', result_speciation_id, result_speciation_code, result_speciation
      FROM discrete.result_speciations WHERE active
    UNION ALL SELECT 'Target', result_target_id, result_target_code, result_target
      FROM discrete.result_targets WHERE active
    UNION ALL SELECT 'Matrix', matrix_state_id, matrix_state_code, matrix_state_name FROM public.matrix_states
    UNION ALL SELECT 'Fraction', sample_fraction_id, sample_fraction, NULL FROM discrete.sample_fractions
    UNION ALL SELECT 'ResultType', result_type_id, result_type, NULL FROM discrete.result_types WHERE result_type <> 'aquacache'
    UNION ALL SELECT 'ValueType', result_value_type_id, result_value_type, NULL FROM discrete.result_value_types
    UNION ALL SELECT 'Condition', result_condition_id, result_condition,
      CASE WHEN result_condition_id IN (1,2) THEN 'Limit required' ELSE 'Leave Limit blank' END
      FROM discrete.result_conditions
    UNION ALL SELECT 'Laboratory', lab_id, lab_name, NULL FROM discrete.laboratories
    UNION ALL SELECT 'Protocol', protocol_method_id, protocol_name, NULL FROM discrete.protocols_methods
    UNION ALL SELECT 'Medium', media_id, media_type, NULL FROM public.media_types
    UNION ALL SELECT 'SampleType', sample_type_id, sample_type,
      CASE WHEN requires_sample_group THEN 'Sample group required in preview' END FROM discrete.sample_types
    UNION ALL SELECT 'CollectionMethod', collection_method_id, collection_method, NULL FROM discrete.collection_methods
    UNION ALL SELECT 'Owner', organization_id, name, NULL FROM public.organizations
    ORDER BY field, value"
  )
  # Excel reads trim surrounding spaces. Use the same representation for
  # both downloads and matching, retaining duplicate keys for ambiguity checks.
  for (field in c("param_name", "liquid", "solid", "gas", "not_applicable")) {
    parameters[[field]] <- trimws(parameters[[field]])
  }
  codes$value <- trimws(codes$value)
  list(parameters = parameters, codes = codes)
}

resolve_standard <- function(rows, source, catalogue) {
  if (!identical(rows$source_row_number, source$ResultsRow)) {
    stop(
      "Standard rows changed during parsing. Use the original standard profile without exclusions.",
      call. = FALSE
    )
  }
  p <- catalogue$parameters
  codes <- catalogue$codes
  lookup <- function(value, options, sheet, field) {
    i <- match(value, options)
    bad <- !is.na(value) & (is.na(i) | value %in% options[duplicated(options)])
    if (any(bad)) {
      j <- which(bad)[1L]
      stop(
        sheet,
        " row ",
        source[[paste0(sheet, "Row")]][j],
        ". Unknown or ambiguous ",
        field,
        " '",
        value[j],
        "'. Check a fresh template.",
        call. = FALSE
      )
    }
    i[is.na(value)] <- NA_integer_
    i
  }
  param <- lookup(source$Parameter, p$param_name, "Analytes", "Parameter")
  rows$parameter_id <- p$parameter_id[param]
  fields <- c(
    Medium = "media_id",
    SampleType = "sample_type_id",
    CollectionMethod = "collection_method_id",
    Owner = "owner",
    Matrix = "matrix_state_id",
    ResultType = "result_type_id",
    ValueType = "result_value_type_id",
    Fraction = "sample_fraction_id",
    Basis = "reporting_basis_id",
    Speciation = "result_speciation_id",
    Target = "result_target_id",
    Protocol = "protocol_method_id",
    Condition = "result_condition_id",
    Laboratory = "lab_id"
  )
  for (field in names(fields)) {
    options <- codes[codes$field == field, ]
    sheet <- names(sheets)[vapply(sheets, function(x) field %in% x, logical(1))]
    index <- lookup(source[[field]], options$value, sheet, field)
    rows[[fields[[field]]]] <- options$id[index]
  }
  units <- as.matrix(p[c("liquid", "solid", "gas", "not_applicable")])
  expected <- units[cbind(param, match(source$Matrix, colnames(units)))]
  wrong <- is.na(expected) | source$Unit != expected
  if (any(wrong)) {
    i <- which(wrong)[1L]
    stop(
      "Analytes row ",
      source$AnalytesRow[i],
      ". ",
      if (is.na(expected[i])) {
        "Parameter has no unit for this matrix."
      } else {
        paste(
          "Unit must be",
          expected[i],
          "for this parameter and matrix. Convert values and limits before upload."
        )
      },
      call. = FALSE
    )
  }
  check_rows(
    (rows$result_condition_id %in% c(1L, 2L)) != !is.na(source$Limit),
    "Results",
    source$ResultsRow,
    "Check the Limit requirement on Codes."
  )
  rows$depth_height_m <- source$DepthHeightM
  rows$endpoint_mode <- source$EndpointMode
  rows$endpoint_ph <- source$EndpointPH
  rows$analysis_conditions <- source$AnalysisConditions
  rows$result <- rows$source_result <- source$Value
  rows$source_result_condition_id <- rows$result_condition_id
  rows$result_condition_value <- rows$source_result_condition_value <- source$Limit
  # Validate once per analyte, irrespective of the number of samples.
  first <- which(!duplicated(source$AnalyteKey))
  definitions <- rows[first, , drop = FALSE]
  definitions$matrix_state_code <- source$Matrix[first]
  messages <- AquaCache::validateResultChemistry(
    NULL,
    definitions,
    parameters = p[unique(param), ],
    error = FALSE
  )
  if (any(nzchar(messages))) {
    i <- which(nzchar(messages))[1L]
    stop(
      "Analytes row ",
      source$AnalytesRow[first[i]],
      ". ",
      messages[i],
      call. = FALSE
    )
  }
  rows$mapping_status <- "standard workbook"
  rows
}

write_standard <- function(con, file, template) {
  catalogue <- standard_catalogue(con)
  parameters <- catalogue$parameters[-1L]
  names(parameters) <- c(
    "Parameter",
    "CAS",
    "liquid",
    "solid",
    "gas",
    "not_applicable",
    "NeedsFraction",
    "NeedsBasis",
    "NeedsSpeciation",
    "NeedsTarget",
    "NeedsEndpoint",
    "RequiredKeys",
    "KeysByMatrix"
  )
  codes <- catalogue$codes[c("field", "value", "label")]
  names(codes) <- c("Field", "Value", "Meaning")
  book <- openxlsx::loadWorkbook(template)
  reference_style <- openxlsx::createStyle(
    fontName = "Helvetica Neue",
    fontSize = 10,
    fontColour = "#233B50",
    valign = "center"
  )
  header_style <- openxlsx::createStyle(
    fontName = "Helvetica Neue",
    fontSize = 10,
    fontColour = "#FFFFFF",
    fgFill = "#233B50",
    textDecoration = "bold",
    valign = "center"
  )
  for (tab in c("Parameters", "Codes")) {
    x <- if (tab == "Parameters") parameters else codes
    openxlsx::addWorksheet(book, tab, gridLines = FALSE)
    openxlsx::writeDataTable(book, tab, x, tableStyle = "TableStyleLight9")
    openxlsx::addStyle(
      book,
      tab,
      reference_style,
      rows = seq_len(nrow(x) + 1L),
      cols = seq_along(x),
      gridExpand = TRUE
    )
    openxlsx::addStyle(
      book,
      tab,
      header_style,
      rows = 1L,
      cols = seq_along(x),
      gridExpand = TRUE
    )
    openxlsx::setRowHeights(
      book,
      tab,
      rows = seq_len(nrow(x) + 1L),
      heights = 14
    )
    openxlsx::freezePane(book, tab, firstActiveRow = 2L, firstActiveCol = 2L)
    widths <- if (tab == "Parameters") {
      c(58, 18, rep(24, 9), 50, 75)
    } else {
      c(24, 70, 70)
    }
    openxlsx::setColWidths(book, tab, seq_along(widths), widths = widths)
    openxlsx::pageSetup(
      book,
      tab,
      orientation = "landscape",
      left = 0.25,
      right = 0.25,
      top = 0.25,
      bottom = 0.25
    )
  }
  # openxlsx adds placeholder drawing relationships even on text-only sheets.
  # Readers that follow these links (including openpyxl) fail on missing parts.
  book$worksheets_rels <- lapply(book$worksheets_rels, function(rels) {
    rels[!grepl("/drawings/", rels, fixed = TRUE)]
  })
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)
}

list(
  id = "aquacache_standard",
  label = "AquaCache standard discrete workbook v1",
  version = "1",
  extensions = ".xlsx",
  instructions = c(
    "Complete Samples, Analytes and Results. Standard v1 defaults to UTC. Select the source offset if the workbook uses local time.",
    "Copy exact names and codes from Parameters and Codes. Convert values and limits to the listed matrix unit. Negative measurements remain negative."
  ),
  column_map = list(
    station_code = "Station",
    sample_date = "CollectedAt",
    source_sample_id = "SampleKey",
    parameter_code = "AnalyteKey",
    parameter_name = "Parameter",
    unit = "Unit",
    result = "ResultText",
    lab_sample_id = "LabSampleNo",
    lab_report_no = "LabReportNo",
    analysis_datetime = "AnalyzedAt",
    sample_comment = "SampleNote",
    result_comment = "ResultNote"
  ),
  read = read_standard,
  catalogue = standard_catalogue,
  resolve = resolve_standard,
  write = write_standard
)
