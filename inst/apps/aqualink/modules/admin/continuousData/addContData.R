# UI and server code for adding new continuous measurements

add_cont_data_class_runs <- function(datetime, code) {
  empty <- data.frame(
    code = character(),
    start_datetime = character(),
    end_datetime = character(),
    stringsAsFactors = FALSE
  )
  if (length(datetime) == 0 || length(code) == 0) {
    return(empty)
  }
  if (length(datetime) != length(code)) {
    stop("'datetime' and 'code' must have the same length.")
  }

  x <- data.table::data.table(
    datetime = datetime,
    code = trimws(as.character(code))
  )
  x <- x[!is.na(datetime)]
  if (!any(nzchar(x$code, keepNA = TRUE), na.rm = TRUE)) {
    return(empty)
  }

  data.table::setorder(x, datetime)
  # Assign runs before removing blanks so an unclassified row separates
  # otherwise identical class codes into distinct database intervals.
  x[, run := data.table::rleid(code)]
  out <- x[
    !is.na(code) & nzchar(code),
    .(
      code = data.table::first(code),
      start_datetime = format(
        min(datetime),
        "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      ),
      end_datetime = format(
        max(datetime),
        "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
    ),
    by = run
  ]
  out[, run := NULL]
  as.data.frame(out)
}

add_cont_data_band_polygons <- function(ranges, y_values, label_prefix) {
  ranges <- data.table::as.data.table(ranges)
  # Keep the grouping id only in `by`; repeating it in the result creates
  # duplicate column names that Plotly rejects.
  ranges[,
    .(
      datetime = c(
        start_dt[1L],
        start_dt[1L],
        end_dt[1L],
        end_dt[1L]
      ),
      y = y_values,
      color = color[1L],
      text = paste0(
        label_prefix,
        ": ",
        code[1L],
        " (",
        description[1L],
        ")"
      )
    ),
    by = id
  ]
}

# Select original observations from a datetime-sorted trace. Keep one point
# on either side of the viewport so lines reach the edge when panning.
add_cont_data_preview_points <- function(df, xlim = NULL, max_points = 5000L) {
  if (is.null(df) || nrow(df) <= max_points) {
    return(df)
  }

  first <- 1L
  last <- nrow(df)
  visible <- last
  if (!is.null(xlim)) {
    datetime <- as.numeric(df$datetime)
    before <- findInterval(
      as.numeric(xlim[1L]),
      datetime,
      left.open = TRUE
    )
    through <- findInterval(as.numeric(xlim[2L]), datetime)
    visible <- through - before
    first <- max(1L, before)
    last <- min(last, through + 1L)
  }
  rows <- if (visible > max_points) {
    as.integer(round(seq(first, last, length.out = max_points)))
  } else {
    seq.int(first, last)
  }
  df[rows, , drop = FALSE]
}

add_cont_data_target_label <- function(target) {
  sensor_priority <- c("primary", "secondary", "tertiary")[
    match(as.character(target$sensor_priority[[1L]]), c("1", "2", "3"))
  ]
  if (is.na(sensor_priority)) {
    sensor_priority <- as.character(target$sensor_priority[[1L]])
  }

  parameter <- as.character(target$parameter[[1L]])
  units <- as.character(target$units[[1L]])
  if (!is.na(units) && nzchar(units)) {
    parameter <- paste0(parameter, " (", units, ")")
  }

  parts <- c(
    paste0(target$timeseries_id[[1L]], ": ", parameter),
    sensor_priority,
    as.character(target$aggregation[[1L]]),
    as.character(target$record_rate[[1L]])
  )
  paste(parts[!is.na(parts) & nzchar(parts)], collapse = "; ")
}

add_cont_data_prepare_notes <- function(ranges, no_source_update = TRUE) {
  empty <- data.frame(
    note = character(),
    start_datetime = as.POSIXct(character(), tz = "UTC"),
    end_datetime = as.POSIXct(character(), tz = "UTC"),
    no_source_update = logical(),
    stringsAsFactors = FALSE
  )
  if (is.null(ranges) || nrow(ranges) == 0L) {
    return(empty)
  }

  required <- c("note", "start_datetime", "end_datetime")
  missing <- setdiff(required, names(ranges))
  if (length(missing) > 0L) {
    stop(
      "Note ranges are missing required column(s): ",
      paste(missing, collapse = ", "),
      "."
    )
  }

  note <- trimws(as.character(ranges$note))
  start_datetime <- suppressWarnings(as.POSIXct(
    as.character(ranges$start_datetime),
    tz = "UTC"
  ))
  end_datetime <- suppressWarnings(as.POSIXct(
    as.character(ranges$end_datetime),
    tz = "UTC"
  ))
  invalid <- is.na(note) |
    !nzchar(note) |
    is.na(start_datetime) |
    is.na(end_datetime) |
    start_datetime > end_datetime
  if (any(invalid)) {
    stop(
      "Invalid note text or start/end datetime in row(s): ",
      paste(which(invalid), collapse = ", "),
      "."
    )
  }

  data.frame(
    note = note,
    start_datetime = start_datetime,
    end_datetime = end_datetime,
    no_source_update = rep(isTRUE(no_source_update), length(note)),
    stringsAsFactors = FALSE
  )
}

add_cont_data_open_csv <- function(path) {
  bom <- readBin(path, "raw", n = 3L)
  encoding <- if (identical(bom[1:2], as.raw(c(0xff, 0xfe)))) {
    "UTF-16LE"
  } else if (identical(bom[1:2], as.raw(c(0xfe, 0xff)))) {
    "UTF-16BE"
  } else if (identical(bom, as.raw(c(0xef, 0xbb, 0xbf)))) {
    "UTF-8-BOM"
  } else {
    ""
  }
  file(path, open = "rt", encoding = encoding)
}

add_cont_data_read_csv <- function(path, header_row) {
  con <- add_cont_data_open_csv(path)
  on.exit(close(con))
  # Count physical lines, including the blank lines in logger export preambles.
  header <- scan(
    con,
    what = character(),
    sep = "\n",
    quote = "",
    skip = header_row - 1L,
    nlines = 1L,
    blank.lines.skip = FALSE,
    quiet = TRUE
  )
  if (!length(header) || !nzchar(trimws(header))) {
    stop("Choose the line that contains the column names.", call. = FALSE)
  }
  headers <- unlist(
    utils::read.csv(
      text = header,
      header = FALSE,
      colClasses = "character",
      strip.white = TRUE
    ),
    use.names = FALSE
  )
  # Preserve timestamp strings such as 071500 for custom format parsing.
  out <- utils::read.csv(con, header = FALSE, colClasses = "character")
  length(headers) <- ncol(out)
  keep <- !is.na(headers) & nzchar(headers)
  out <- out[, keep, drop = FALSE]
  names(out) <- make.unique(headers[keep])
  out
}

add_cont_data_header_key <- function(headers) {
  # Logger headers often include a date or time format in parentheses.
  headers <- sub("\\s*\\([^)]*\\)\\s*$", "", headers)
  gsub("[ _/.-]", "", tolower(trimws(headers)))
}

add_cont_data_format_has_offset <- function(format) {
  directives <- gsub("%%", "", format, fixed = TRUE)
  grepl("%(z|O[zOou]|Z)|Z$|\\s+(UTC|GMT)$", directives)
}

add_cont_data_parse_datetime <- function(x, datetime_format = "") {
  if (inherits(x, "POSIXct")) {
    return(x)
  }
  if (inherits(x, "Date")) {
    return(as.POSIXct(x, tz = "UTC"))
  }
  if (is.list(x) && !is.null(x$date)) {
    x <- unlist(x$date, use.names = FALSE)
  }
  x <- trimws(as.character(x))
  if (nzchar(datetime_format)) {
    return(lubridate::parse_date_time(
      x,
      orders = datetime_format,
      exact = TRUE,
      quiet = TRUE,
      tz = "UTC"
    ))
  }
  # Normalize ISO datetimes and numeric offsets before automatic parsing.
  x <- sub("(?<=\\d)[Tt](?=\\d)", " ", x, perl = TRUE)
  x <- gsub("(\\d{2}:\\d{2}:\\d{2})\\.\\d+", "\\1", x)
  x <- gsub("Z$", " +0000", x)
  x <- gsub("\\s+UTC([+-]\\d{2}:?\\d{2})$", " \\1", x)
  x <- gsub("([+-]\\d{2}):(\\d{2})$", "\\1\\2", x)

  lubridate::parse_date_time(
    x,
    orders = c(
      "Ymd HMS",
      "Ymd HM",
      "mdY HMS",
      "mdY HM",
      "Ymd HMS z",
      "Ymd HM z",
      "mdY HMS z",
      "mdY HM z",
      "Ymd IMS p",
      "mdY IMS p",
      "Ymd IM p",
      "mdY IM p",
      "Ymd",
      "mdY"
    ),
    exact = FALSE,
    train = TRUE,
    tz = "UTC"
  )
}

add_cont_data_datetimes_to_utc <- function(x, offset_seconds) {
  out <- add_cont_data_parse_datetime(x)
  valid <- !is.na(out)
  if (is.character(x)) {
    # A date ending in a four-digit year is not a numeric UTC offset.
    zoned <- grepl(
      "(Z|\\s+(UTC|GMT)|\\d:\\d{2}.*[+-]\\d{2}(:?\\d{2})?)$",
      trimws(x)
    )
    valid <- valid & !zoned
  }
  out[valid] <- out[valid] - offset_seconds
  attr(out, "tzone") <- "UTC"
  out
}

add_cont_data_combine_datetime <- function(
  date,
  time,
  date_format = "",
  time_format = ""
) {
  day <- if (inherits(date, c("Date", "POSIXt"))) {
    as.POSIXct(as.Date(date, tz = "UTC"), tz = "UTC")
  } else {
    lubridate::parse_date_time(
      trimws(as.character(date)),
      orders = if (nzchar(date_format)) date_format else c("Ymd", "mdY"),
      exact = nzchar(date_format),
      train = FALSE,
      quiet = TRUE,
      tz = "UTC"
    )
  }

  # readxl represents clock-formatted cells as POSIXct on an Excel epoch date.
  # Unformatted Excel times are stored as fractions of a day.
  zoned_clock <- !inherits(time, "POSIXt") &&
    add_cont_data_format_has_offset(time_format)
  if (inherits(time, "POSIXt")) {
    seconds <- as.numeric(as.POSIXct(time)) %% 86400
  } else {
    time <- trimws(as.character(time))
    # Anchor clock-only text to a fixed day so it can be added to each date.
    if (nzchar(time_format)) {
      seconds <- rep(NA_real_, length(time))
      clock <- !is.na(time) & nzchar(time)
      orders <- time_format
    } else {
      fraction <- suppressWarnings(as.numeric(time))
      seconds <- round(fraction * 86400, 6)
      clock <- !is.na(time) & grepl(":", time, fixed = TRUE)
      time[clock] <- toupper(time[clock])
      orders <- c("%H:%M:%OS", "%H:%M", "%I:%M:%OS %p", "%I:%M %p")
    }
    if (any(clock)) {
      seconds[clock] <- as.numeric(lubridate::parse_date_time(
        paste("1970-01-01", time[clock]),
        orders = paste("%Y-%m-%d", orders),
        exact = TRUE,
        quiet = TRUE,
        tz = "UTC"
      ))
    }
  }
  if (!zoned_clock) {
    seconds[!is.finite(seconds) | seconds < 0 | seconds >= 86400] <- NA_real_
  }
  # A clock with a UTC offset can legitimately cross the anchor day.
  day + seconds
}

add_cont_data_parse_file_datetime <- function(
  datetime,
  time = NULL,
  datetime_format = "",
  date_format = "",
  time_format = ""
) {
  if (is.null(time)) {
    parsed <- add_cont_data_parse_datetime(datetime, datetime_format)
    zoned <- !inherits(datetime, c("Date", "POSIXt")) &&
      add_cont_data_format_has_offset(datetime_format)
  } else {
    zoned_date <- !inherits(datetime, c("Date", "POSIXt")) &&
      add_cont_data_format_has_offset(date_format)
    zoned_time <- !inherits(time, "POSIXt") &&
      add_cont_data_format_has_offset(time_format)
    if (zoned_date && zoned_time) {
      stop(
        "Specify the UTC offset in either the date or time format.",
        call. = FALSE
      )
    }
    parsed <- add_cont_data_combine_datetime(
      datetime,
      time,
      date_format,
      time_format
    )
    zoned <- zoned_date || zoned_time
  }

  # Retain the UTC designator when the timestamp becomes editable table text.
  if (zoned) format(parsed, "%Y-%m-%d %H:%M:%SZ", tz = "UTC") else parsed
}

addContDataUI <- function(id) {
  ns <- NS(id)
  tagList(
    YGwater:::shiny_ui_ready(ns("ui_ready")),
    tags$style(
      HTML(sprintf(
        "
     /* Add colors to the accordion. Using ns() makes it specific to this module */
      #%s.accordion {
        /* body background */
        --bs-accordion-bg:          #FFFCF5;
        /* collapsed header */
        --bs-accordion-btn-bg:      #FBE5B2;
        /* expanded header */
        --bs-accordion-active-bg:   #FBE5B2;
      }
    ",
        ns("accordion1")
      )),
      HTML(sprintf(
        "
     /* Add colors to the accordion. Using ns() makes it specific to this module */
      #%s.accordion, #%s.accordion {
        /* body background */
        --bs-accordion-bg:          #E5F4F6;
        /* collapsed header */
        --bs-accordion-btn-bg:      #0097A9;
        /* expanded header */
        --bs-accordion-active-bg:   #0097A9;
      }
    ",
        ns("accordion2"),
        ns("review_accordion")
      ))
    ),
    tags$head(tags$style(HTML(
      ".shiny-split-layout > div {overflow: visible;}"
    ))),
    page_fluid(
      uiOutput(ns("banner")),
      actionButton(
        ns("reload_module"),
        "Reload module data",
        icon = icon("refresh")
      ),
      accordion(
        id = ns("accordion1"),
        open = "ts_panel",
        accordion_panel(
          id = ns("ts_panel"),
          title = "Timeseries selection",
          actionButton(ns("addNewTS"), "Click here to add a new timeseries"),
          p(
            "For a file containing more than one timeseries, select all target basic timeseries from the same location."
          ),
          div(
            style = "margin-bottom: 8px;",
            actionButton(
              ns("reset_timeseries_selection"),
              "Reset timeseries selection",
              icon = icon("rotate-left"),
              class = "btn-secondary"
            )
          ),
          uiOutput(ns("selected_upload_targets")),
          DT::DTOutput(ns("ts_table"))
        )
      ),

      accordion(
        id = ns("accordion2"),
        open = "data_entry_panel",
        accordion_panel(
          id = ns("data_entry_panel"),
          title = "Add data",
          icon = icon("table"),
          uiOutput(ns("selected_units_warning")),
          radioButtons(
            ns("entry_mode"),
            "Input method",
            choices = c("File" = "file", "Manual" = "manual"),
            inline = TRUE
          ),
          div(
            style = "display: flex; gap: 16px; align-items: flex-start; flex-wrap: wrap;",
            conditionalPanel(
              condition = "input.entry_mode == 'file'",
              ns = ns,
              div(
                style = "flex: 1 1 520px; min-width: 320px;",
                conditionalPanel(
                  condition = "output.has_upload_target !== 'TRUE'",
                  ns = ns,
                  tags$p(
                    class = "alert alert-info",
                    role = "status",
                    "Select at least one Basic timeseries under Timeseries selection to upload a file."
                  )
                ),
                conditionalPanel(
                  condition = "output.has_upload_target === 'TRUE'",
                  ns = ns,
                  fileInput(
                    ns("file"),
                    "Upload .csv, .xlsx, Solinst .xle, InSite .html, or Onset .hobo files",
                    accept = c(
                      ".csv",
                      ".xlsx",
                      ".xle",
                      ".html",
                      ".htm",
                      ".hobo"
                    ),
                    width = "100%"
                  )
                )
              )
            ),
            div(
              style = "flex: 0 0 300px;",
              selectizeInput(
                ns("UTC_offset"),
                "UTC offset (applied to all uploaded data)",
                choices = input_timezone_choices(),
                selected = format_utc_offset(0L),
                multiple = FALSE,
                width = "100%"
              )
            )
          ),
          splitLayout(
            cellWidths = c("50%", "50%"),
            selectizeInput(
              ns("owner"),
              "Owner organization (applies to these data only)",
              choices = NULL,
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Select owner"),
              width = "100%"
            ),
            selectizeInput(
              ns("contributor"),
              "Contributor organization (applies to these data only)",
              choices = NULL,
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Select contributor"),
              width = "100%"
            )
          ),
          radioButtons(
            ns("no_source_update"),
            "Prevent updates to these data by automatic processes, such as import scripts?",
            choices = c("Yes" = "yes", "No" = "no"),
            inline = TRUE,
            selected = "yes"
          ),
          tags$div(
            "Note: data visibility is controlled by the timeseries visibility parameters."
          ),
          uiOutput(ns("multi_upload_note")),
          conditionalPanel(
            condition = "input.entry_mode == 'manual'",
            ns = ns,
            div(
              actionButton(ns("add_row"), "Add row to end"),
              actionButton(ns("add_row_above"), "Add row above selection"),
              actionButton(ns("add_row_below"), "Add row below selection"),
              actionButton(ns("delete_rows_table"), "Delete selected rows")
            ),
            tags$br()
          ),

          uiOutput(ns("data_tables_ui")),
          uiOutput(ns("data_table_note")),
          tags$br(),
          div(
            style = "margin-top: 8px;",
            actionButton(
              ns("open_unit_conversion"),
              "Convert units",
              icon = icon("calculator"),
              class = "btn-warning"
            )
          )
        )
      ),
      conditionalPanel(
        condition = "output.has_staged_data === 'TRUE'",
        ns = ns,
        style = "display: none;",
        accordion(
          id = ns("review_accordion"),
          open = FALSE,
          # accordion to hold uploaded/added data plots and deletion controls
          accordion_panel(
            id = ns("preview_panel"),
            title = "Preview and delete data",
            icon = icon("chart-line"),
            checkboxInput(
              ns("preview_historic_range"),
              "Show historic range",
              value = TRUE
            ),
            selectizeInput(
              ns("preview_utc_offset"),
              "Preview UTC offset",
              choices = input_timezone_choices(),
              selected = format_utc_offset(0L),
              multiple = FALSE,
              width = "33%"
            ),
            uiOutput(ns("plot_generation_status")),
            uiOutput(ns("preview_plot_tabs"))
          ),

          # Add delete/grade/approval/qualifier functionality within accordions
          # Add approvals panel
          accordion_panel(
            id = ns("approval_panel"),
            title = "Add/modify approval status",
            icon = icon("thumbs-up"),
            selectizeInput(
              ns("approval_utc_offset"),
              "Approval UTC offset",
              choices = input_timezone_choices(),
              selected = format_utc_offset(0L),
              multiple = FALSE,
              width = "100%"
            ),
            uiOutput(ns("approval_apply_all_ui")),
            div(
              actionButton(ns("add_approval_range"), "Add approval range"),
              actionButton(ns("edit_approval_range"), "Edit selected"),
              actionButton(ns("delete_approval_range"), "Delete selected")
            ),
            uiOutput(ns("approval_ranges_ui")),
            uiOutput(ns("approval_ranges_warning"))
          ), # End approval panel

          # Add grade panel
          accordion_panel(
            id = ns("grade_panel"),
            title = "Add/modify grades",
            icon = icon("check"),
            selectizeInput(
              ns("grade_utc_offset"),
              "Grade UTC offset",
              choices = input_timezone_choices(),
              selected = format_utc_offset(0L),
              multiple = FALSE,
              width = "100%"
            ),
            uiOutput(ns("grade_apply_all_ui")),
            div(
              actionButton(ns("add_grade_range"), "Add grade range"),
              actionButton(ns("edit_grade_range"), "Edit selected"),
              actionButton(ns("delete_grade_range"), "Delete selected")
            ),
            uiOutput(ns("grade_ranges_ui")),
            uiOutput(ns("grade_ranges_warning"))
          ), # end grade accordion panel

          # Add qualifiers panel
          accordion_panel(
            id = ns("qualifier_panel"),
            title = "Add/modify qualifiers",
            icon = icon("flag"),
            selectizeInput(
              ns("qualifier_utc_offset"),
              "Qualifier UTC offset",
              choices = input_timezone_choices(),
              selected = format_utc_offset(0L),
              multiple = FALSE,
              width = "100%"
            ),
            uiOutput(ns("qualifier_apply_all_ui")),
            div(
              actionButton(ns("add_qualifier_range"), "Add qualifier range"),
              actionButton(ns("edit_qualifier_range"), "Edit selected"),
              actionButton(ns("delete_qualifier_range"), "Delete selected")
            ),
            uiOutput(ns("qualifier_ranges_ui")),
            uiOutput(ns("qualifier_ranges_warning"))
          ), # End qualifiers accordion panel

          accordion_panel(
            id = ns("notes_panel"),
            title = "Add notes",
            icon = icon("note-sticky"),
            tags$p(
              "Add one or more free-hand notes for specific ranges within the data being uploaded."
            ),
            selectizeInput(
              ns("note_utc_offset"),
              "Note UTC offset",
              choices = input_timezone_choices(),
              selected = format_utc_offset(0L),
              multiple = FALSE,
              width = "100%"
            ),
            uiOutput(ns("note_apply_all_ui")),
            div(
              actionButton(ns("add_note_range"), "Add note range"),
              actionButton(ns("edit_note_range"), "Edit selected"),
              actionButton(ns("delete_note_range"), "Delete selected")
            ),
            uiOutput(ns("note_ranges_ui")),
            uiOutput(ns("note_ranges_warning"))
          ),
          accordion_panel(
            id = ns("deployment_plan_panel"),
            title = "Instrument deployments",
            uiOutput(ns("deployment_plan_ui"))
          )
        )
      ),

      br(),
      uiOutput(ns("selected_units_warning_last")),
      uiOutput(ns("upload_target_checkboxes")),

      bslib::input_task_button(
        ns("upload"),
        "Upload to AquaCache (no overwrite)",
        type = "primary",
        style = "font-size: 14px;",
        label_busy = "Uploading..."
      ),
      bslib::input_task_button(
        ns("upload_overwrite_all"),
        "Upload to AquaCache (replace all points in new data range)",
        type = "primary",
        style = "font-size: 14px;",
        label_busy = "Uploading..."
      ),
      bslib::input_task_button(
        ns("upload_overwrite_some"),
        "Upload to AquaCache (overwrite conflicting points only)",
        type = "primary",
        style = "font-size: 14px;",
        label_busy = "Uploading..."
      )
    )
  )
}

addContData <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "addContData"
      )
    })

    outputs <- reactiveValues() # Used to pass the user on to adding a timeseries directly

    moduleData <- reactiveValues(
      organizations = DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT organization_id, name FROM public.organizations ORDER BY name ASC"
      ),
      unit_conversions = DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT
           uc.conversion_id,
           u_from.unit_name AS from_unit,
           u_to.unit_name AS to_unit,
           uc.conversion_type,
           uc.scale_a,
           uc.scale_b
         FROM public.unit_conversions uc
         JOIN public.units u_from
           ON u_from.unit_id = uc.from_unit_id
         JOIN public.units u_to
           ON u_to.unit_id = uc.to_unit_id
        ORDER BY u_from.unit_name, u_to.unit_name"
      )
    )
    nonbasic_member_options <- reactiveVal(NULL)

    check <- DBI::dbGetQuery(
      session$userData$AquaCache,
      "SELECT has_table_privilege(current_user, 'continuous.measurements_continuous', 'INSERT') AS can_insert"
    )
    can_insert <- isTRUE(check$can_insert[[1]])
    if (!can_insert) {
      showModal(modalDialog(
        title = 'Insufficient Privileges',
        'You do not have write privileges to add measurements.',
        easyClose = TRUE,
        footer = modalButton('Close')
      ))
      shinyjs::disable('upload')
      shinyjs::disable('upload_overwrite_all')
      shinyjs::disable('upload_overwrite_some')
    }

    load_timeseries_metadata <- function() {
      dbGetQueryDT(
        session$userData$AquaCache,
        "SELECT
           md.timeseries_id,
           ts.location_id,
           ts.sub_location_id,
           ts.z_id,
           md.location_name AS location,
           l.location_code,
           sl.sub_location_name,
           lz.z_meters,
           md.parameter_name AS parameter,
           md.units,
           md.media_type AS media,
           md.aggregation_type AS aggregation,
           md.recording_rate AS record_rate,
           md.timeseries_type_code,
           md.timeseries_type,
           ts.active,
           ts.default_show,
           ts.default_owner,
           md.sensor_priority,
           md.start_datetime,
           md.end_datetime
         FROM continuous.timeseries_metadata_en md
         INNER JOIN continuous.timeseries ts
           ON md.timeseries_id = ts.timeseries_id
         INNER JOIN public.locations AS l
           ON ts.location_id = l.location_id
         LEFT JOIN public.sub_locations AS sl
           ON ts.sub_location_id = sl.sub_location_id
         LEFT JOIN public.locations_z AS lz
           ON ts.z_id = lz.z_id
         ORDER BY
           md.location_name,
           md.parameter_name,
           md.media_type,
           md.aggregation_type,
           md.recording_rate,
           md.timeseries_id"
      )
    }

    ts_meta <- reactiveVal(load_timeseries_metadata())

    load_nonbasic_member_options <- function(compound_timeseries_id) {
      DBI::dbGetQuery(
        session$userData$AquaCache,
        "
        WITH RECURSIVE dependency_tree AS (
          SELECT
            m.timeseries_id AS requested_timeseries_id,
            m.member_alias::text AS member_path,
            m.member_alias,
            m.member_timeseries_id,
            m.member_priority,
            m.use_from,
            m.use_to,
            1 AS depth,
            ARRAY[m.timeseries_id, m.member_timeseries_id] AS path_ids
          FROM continuous.timeseries_compound_members AS m
          WHERE m.timeseries_id = $1

          UNION ALL

          SELECT
            d.requested_timeseries_id,
            d.member_path || ' -> ' || m.member_alias,
            m.member_alias,
            m.member_timeseries_id,
            m.member_priority,
            m.use_from,
            m.use_to,
            d.depth + 1,
            d.path_ids || m.member_timeseries_id
          FROM dependency_tree AS d
          INNER JOIN continuous.timeseries AS parent
            ON parent.timeseries_id = d.member_timeseries_id
          INNER JOIN continuous.timeseries_compound_members AS m
            ON m.timeseries_id = d.member_timeseries_id
          WHERE parent.timeseries_type = 'compound'
            AND NOT m.member_timeseries_id = ANY(d.path_ids)
        )
        SELECT
          d.depth,
          d.member_path,
          d.member_alias,
          d.member_priority,
          d.use_from,
          d.use_to,
          md.timeseries_id,
          md.location_name AS location,
          md.parameter_name AS parameter,
          md.units,
          md.media_type AS media,
          md.aggregation_type AS aggregation,
          md.recording_rate AS record_rate,
          md.timeseries_type_code,
          md.timeseries_type,
          ts.active,
          ts.default_show,
          md.sensor_priority,
          md.start_datetime,
          md.end_datetime,
          (md.timeseries_type_code = 'basic') AS can_accept_data
        FROM dependency_tree AS d
        INNER JOIN continuous.timeseries_metadata_en AS md
          ON md.timeseries_id = d.member_timeseries_id
        INNER JOIN continuous.timeseries AS ts
          ON ts.timeseries_id = d.member_timeseries_id
        ORDER BY
          d.depth,
          d.member_path,
          d.member_priority,
          md.location_name,
          md.parameter_name,
          md.timeseries_id
        ",
        params = list(as.integer(compound_timeseries_id))
      )
    }

    # Reload module data when asked
    observeEvent(input$reload_module, {
      ts_meta(load_timeseries_metadata())
      moduleData$organizations <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT organization_id, name FROM public.organizations ORDER BY name ASC"
      )
      moduleData$unit_conversions <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT
           uc.conversion_id,
           u_from.unit_name AS from_unit,
           u_to.unit_name AS to_unit,
           uc.conversion_type,
           uc.scale_a,
           uc.scale_b
         FROM public.unit_conversions uc
         JOIN public.units u_from
           ON u_from.unit_id = uc.from_unit_id
         JOIN public.units u_to
           ON u_to.unit_id = uc.to_unit_id
         ORDER BY u_from.unit_name, u_to.unit_name"
      )
    })

    # Change to add timeseries tab when button clicked
    observeEvent(input$addNewTS, {
      outputs$change_tab <- "addTimeseries"
    })

    output$ts_table <- DT::renderDT({
      # Convert some data types to factors for better filtering in DT
      df <- ts_meta()
      df$record_rate <- as.factor(df$record_rate)
      df$location <- as.factor(df$location)
      df$media <- as.factor(df$media)
      df$aggregation <- as.factor(df$aggregation)
      df$parameter <- as.factor(df$parameter)
      df$timeseries_type <- as.factor(df$timeseries_type)
      df$active <- as.factor(df$active)
      df$default_show <- as.factor(df$default_show)
      df$sensor_priority <- as.factor(df$sensor_priority)
      df$default_owner <- as.factor(df$default_owner)

      hidden_columns <- which(
        names(df) %in%
          c(
            "timeseries_id",
            "location_id",
            "sub_location_id",
            "z_id",
            "timeseries_type_code"
          )
      ) -
        1L
      DT::datatable(
        df,
        selection = list(mode = "multiple", target = "row"),
        options = list(
          columnDefs = list(list(targets = hidden_columns, visible = FALSE)),
          scrollX = TRUE,
          initComplete = htmlwidgets::JS(
            "function(settings, json) {",
            "$(this.api().table().header()).css({",
            "  'background-color': '#079',",
            "  'color': '#fff',",
            "  'font-size': '100%',",
            "});",
            "$(this.api().table().body()).css({",
            "  'font-size': '90%',",
            "});",
            "}"
          )
        ),
        filter = 'top',
        rownames = FALSE
      )
    })

    # Observe timeseries selection and assign to reactiveVal
    timeseries <- reactiveVal(NULL)
    upload_timeseries_ids <- reactiveVal(integer())
    suppress_ts_table_selection <- reactiveVal(FALSE)
    sync_ts_table_selection <- function(ids = integer()) {
      meta <- ts_meta()
      rows <- match(as.integer(ids), meta$timeseries_id)
      rows <- rows[!is.na(rows)]
      current_rows <- isolate(input$ts_table_rows_selected)
      if (setequal(rows, as.integer(current_rows))) {
        return(invisible(FALSE))
      }
      suppress_ts_table_selection(TRUE)
      DT::dataTableProxy("ts_table", session = session) |>
        DT::selectRows(rows)
      invisible(TRUE)
    }

    accepted_timeseries_ids_from_selection <- function(sel) {
      if (length(sel) == 0) {
        return(integer())
      }
      selected <- ts_meta()[sel, , drop = FALSE]
      basic <- selected[
        selected$timeseries_type_code == "basic",
        ,
        drop = FALSE
      ]
      if (nrow(basic) == 0) {
        return(integer())
      }
      location <- basic$location[[1]]
      basic <- basic[basic$location == location, , drop = FALSE]
      as.integer(basic$timeseries_id)
    }

    staged_upload_data_exists <- function() {
      jobs <- isolate(upload_jobs())
      validation_jobs <- isolate(upload_validation$jobs)
      shared_notes <- isolate(note_ranges())
      per_target_notes <- isolate(target_note_ranges())
      nrow(isolate(data$df)) > 0 ||
        (!is.null(jobs) && length(jobs) > 0) ||
        (!is.null(validation_jobs) && length(validation_jobs) > 0) ||
        nrow(shared_notes) > 0L ||
        any(vapply(
          per_target_notes,
          function(x) nrow(x) > 0L,
          logical(1)
        ))
    }

    selection_change_requires_data_reset <- function(sel) {
      if (!staged_upload_data_exists()) {
        return(FALSE)
      }
      current_ids <- as.integer(upload_timeseries_ids())
      proposed_ids <- accepted_timeseries_ids_from_selection(sel)
      !setequal(current_ids, proposed_ids)
    }

    pending_ts_table_selection <- reactiveVal(NULL)

    show_selection_reset_modal <- function() {
      showModal(modalDialog(
        title = "Reset uploaded data?",
        tags$p(
          "Changing the selected timeseries after data have been loaded will reset the uploaded data, preview plots, grades, approvals, qualifiers, and notes."
        ),
        tags$p(
          "This prevents data mapped for one set of targets from being uploaded to a different set of targets."
        ),
        easyClose = FALSE,
        footer = tagList(
          actionButton(
            ns("cancel_timeseries_selection_reset"),
            "Keep current selection"
          ),
          actionButton(
            ns("confirm_timeseries_selection_reset"),
            "Reset data and change selection",
            class = "btn-danger"
          )
        )
      ))
    }

    apply_ts_table_selection <- function(sel) {
      upload_jobs(NULL)
      upload_validation$jobs <- NULL
      clear_deployment_plan()
      if (length(sel) > 0) {
        selected <- ts_meta()[sel, , drop = FALSE]
        if (
          length(sel) == 1 &&
            !identical(selected$timeseries_type_code[[1]], "basic")
        ) {
          timeseries(NULL)
          upload_timeseries_ids(integer())
          sync_ts_table_selection()
          nonbasic_member_options(
            load_nonbasic_member_options(selected$timeseries_id[[1]])
          )
          showModal(modalDialog(
            title = paste(
              "Cannot add data directly to",
              selected$timeseries_type[[1]],
              "timeseries"
            ),
            tags$p(
              paste(
                "Select a basic member timeseries below, then click",
                "'Use this timeseries' to add measurements to the source",
                "series instead."
              )
            ),
            DT::DTOutput(ns("nonbasic_members_table")),
            easyClose = TRUE,
            size = "xl",
            footer = tagList(
              modalButton("Cancel"),
              actionButton(
                ns("use_member_timeseries"),
                "Use this timeseries",
                class = "btn-primary"
              )
            )
          ))
        } else {
          basic <- selected[
            selected$timeseries_type_code == "basic",
            ,
            drop = FALSE
          ]
          ignored_nonbasic <- nrow(basic) < nrow(selected)
          if (nrow(basic) == 0) {
            timeseries(NULL)
            upload_timeseries_ids(integer())
            sync_ts_table_selection()
            showNotification(
              "Select at least one Basic timeseries for direct data upload.",
              type = "error",
              duration = 8
            )
            return()
          }

          location <- basic$location[[1]]
          same_location <- basic$location == location
          if (!all(same_location)) {
            showNotification(
              "Multi-timeseries uploads must target Basic timeseries from the same location. Keeping only selections from the first selected location.",
              type = "warning",
              duration = 10
            )
            basic <- basic[same_location, , drop = FALSE]
          }
          if (ignored_nonbasic) {
            showNotification(
              "Only Basic timeseries can accept direct uploads. Non-basic selections were ignored.",
              type = "warning",
              duration = 8
            )
          }

          ids <- as.integer(basic$timeseries_id)
          timeseries(ids[[1]])
          upload_timeseries_ids(ids)
          sync_ts_table_selection(ids)
        }
      } else {
        timeseries(NULL)
        upload_timeseries_ids(integer())
      }
    }

    observeEvent(input$ts_table_rows_selected, {
      if (isTRUE(suppress_ts_table_selection())) {
        suppress_ts_table_selection(FALSE)
        return()
      }

      sel <- input$ts_table_rows_selected
      if (selection_change_requires_data_reset(sel)) {
        pending_ts_table_selection(sel)
        sync_ts_table_selection(upload_timeseries_ids())
        show_selection_reset_modal()
        return()
      }

      apply_ts_table_selection(sel)
    })

    observeEvent(input$cancel_timeseries_selection_reset, {
      pending_ts_table_selection(NULL)
      sync_ts_table_selection(upload_timeseries_ids())
      removeModal()
    })

    observeEvent(input$confirm_timeseries_selection_reset, {
      sel <- pending_ts_table_selection()
      pending_ts_table_selection(NULL)
      removeModal()
      reset_upload_state()
      apply_ts_table_selection(sel)
    })

    observeEvent(input$reset_timeseries_selection, {
      timeseries(NULL)
      upload_timeseries_ids(integer())
      reset_upload_state()
      sync_ts_table_selection()
      showNotification(
        "Timeseries selection and uploaded data reset.",
        type = "message"
      )
    })

    output$nonbasic_members_table <- DT::renderDT({
      df <- nonbasic_member_options()
      if (is.null(df) || nrow(df) == 0) {
        df <- data.frame(
          message = "No member timeseries are defined for this timeseries.",
          stringsAsFactors = FALSE
        )
        return(DT::datatable(df, selection = "none", rownames = FALSE))
      }

      df$timeseries_type <- as.factor(df$timeseries_type)
      df$can_accept_data <- as.factor(df$can_accept_data)
      df$active <- as.factor(df$active)
      df$default_show <- as.factor(df$default_show)
      df$sensor_priority <- as.factor(df$sensor_priority)

      DT::datatable(
        df,
        selection = "single",
        options = list(
          columnDefs = list(
            list(
              targets = which(names(df) == "timeseries_type_code") - 1L,
              visible = FALSE
            )
          ),
          pageLength = 10,
          scrollX = TRUE
        ),
        filter = "top",
        rownames = FALSE
      )
    })

    observeEvent(input$use_member_timeseries, {
      df <- nonbasic_member_options()
      sel <- input$nonbasic_members_table_rows_selected
      if (is.null(df) || nrow(df) == 0 || is.null(sel) || length(sel) != 1) {
        showNotification(
          "Select a member timeseries first.",
          type = "error"
        )
        return()
      }

      selected <- df[sel, , drop = FALSE]
      if (!isTRUE(selected$can_accept_data[[1]])) {
        showNotification(
          "Select a Basic member timeseries. Compound members cannot accept direct uploads.",
          type = "error",
          duration = 8
        )
        return()
      }

      target_id <- as.integer(selected$timeseries_id[[1]])
      main_row <- match(target_id, ts_meta()$timeseries_id)
      if (is.na(main_row)) {
        showNotification(
          "Selected member timeseries is no longer in the main table. Reload the module and try again.",
          type = "error",
          duration = 8
        )
        return()
      }

      timeseries(target_id)
      upload_timeseries_ids(as.integer(target_id))
      upload_jobs(NULL)
      upload_validation$jobs <- NULL
      sync_ts_table_selection(target_id)
      removeModal()
      showNotification(
        paste("Selected timeseries", target_id, "for data entry."),
        type = "message"
      )
    })

    selected_timeseries_meta <- reactive({
      req(timeseries())
      meta <- ts_meta()
      meta[meta$timeseries_id == timeseries(), , drop = FALSE]
    })

    selected_upload_timeseries_meta <- reactive({
      ids <- upload_timeseries_ids()
      if (length(ids) == 0 && !is.null(timeseries())) {
        ids <- as.integer(timeseries())
      }
      meta <- ts_meta()
      out <- meta[match(ids, meta$timeseries_id), , drop = FALSE]
      out[!is.na(out$timeseries_id), , drop = FALSE]
    })

    has_upload_target <- reactive(nrow(selected_upload_timeseries_meta()) > 0L)
    output$has_upload_target <- renderText(has_upload_target())
    outputOptions(output, "has_upload_target", suspendWhenHidden = FALSE)

    multi_upload_active <- reactive({
      nrow(selected_upload_timeseries_meta()) > 1
    })

    upload_include_input_id <- function(timeseries_id) {
      paste0("upload_include_", as.integer(timeseries_id))
    }

    class_apply_all_input_id <- function(class_name) {
      paste0(class_name, "_apply_all_timeseries")
    }

    target_output_id <- function(prefix, timeseries_id) {
      paste0(prefix, "_", as.integer(timeseries_id))
    }

    class_ranges_tabset_id <- function(class_name) {
      paste0(class_name, "_ranges_tabset")
    }

    class_range_output_id <- function(class_name, timeseries_id) {
      paste0(class_name, "_ranges_table_", as.integer(timeseries_id))
    }

    note_range_output_id <- function(timeseries_id) {
      paste0("note_ranges_table_", as.integer(timeseries_id))
    }

    output$selected_upload_targets <- renderUI({
      targets <- selected_upload_timeseries_meta()
      if (nrow(targets) == 0) {
        return(NULL)
      }
      div(
        class = "alert alert-info",
        style = "padding: 8px; margin: 8px 0;",
        tags$strong(
          "Selected upload target",
          if (nrow(targets) > 1) "s" else ""
        ),
        tags$ul(lapply(seq_len(nrow(targets)), function(i) {
          tags$li(add_cont_data_target_label(targets[i, , drop = FALSE]))
        }))
      )
    })

    output$multi_upload_note <- renderUI({
      if (!isTRUE(multi_upload_active())) {
        return(NULL)
      }
      div(
        class = "alert alert-info",
        style = "padding: 8px; margin-top: 10px;",
        "Multiple upload targets are selected. Review each mapped target below and choose which targets to upload before clicking an upload button."
      )
    })

    selected_timeseries_is_basic <- reactive({
      if (is.null(timeseries())) {
        return(FALSE)
      }
      meta <- selected_timeseries_meta()
      nrow(meta) == 1 && identical(meta$timeseries_type_code[[1]], "basic")
    })

    timeseries_units <- function(ts_id) {
      meta <- ts_meta()
      meta <- meta[
        meta$timeseries_id == as.integer(ts_id),
        ,
        drop = FALSE
      ]
      if (!nrow(meta)) {
        return(NA_character_)
      }
      unit <- meta$units[[1]]
      if (is.na(unit) || !nzchar(unit)) {
        return(NA_character_)
      }
      unit
    }

    selected_timeseries_units <- reactive({
      req(timeseries())
      timeseries_units(timeseries())
    })

    selected_units_warning_tag <- function() {
      if (is.null(timeseries())) {
        if (identical(input$entry_mode, "file")) {
          return(NULL)
        }
        return(div(
          class = "alert alert-warning",
          style = "margin-bottom: 10px;",
          tags$strong("Select a timeseries before entering or uploading data."),
        ))
      }
      if (isTRUE(multi_upload_active())) {
        return(NULL)
      }

      unit <- selected_timeseries_units()
      unit_text <- if (is.na(unit)) {
        "No database unit is set for this timeseries."
      } else {
        paste0("Database unit for this timeseries: ", unit)
      }
      detail <- "Enter or convert values to this unit before upload (see yellow 'Convert units' button if needed)."

      div(
        class = if (is.na(unit)) {
          "alert alert-danger"
        } else {
          "alert alert-warning"
        },
        style = "margin-bottom: 10px;",
        tags$strong(unit_text),
        tags$div(detail)
      )
    }

    output$selected_units_warning <- renderUI({
      selected_units_warning_tag()
    })
    output$selected_units_warning_last <- renderUI({
      selected_units_warning_tag()
    })

    # Update owner and contributor selectize inputs when organizations data is loaded
    observe({
      req(input$ui_ready)
      req(moduleData$organizations)
      updateSelectizeInput(
        session,
        "owner",
        choices = stats::setNames(
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        ),
        server = TRUE
      )
      updateSelectizeInput(
        session,
        "contributor",
        choices = stats::setNames(
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        ),
        server = TRUE
      )
    })

    # When timeseries is selected, update owner and contributor to default owner from timeseries table
    observeEvent(timeseries(), {
      req(timeseries())
      default_owner <- DBI::dbGetQuery(
        session$userData$AquaCache,
        sprintf(
          "SELECT default_owner FROM continuous.timeseries WHERE timeseries_id = %s",
          as.integer(timeseries())
        )
      )
      if (nrow(default_owner) > 0) {
        updateSelectizeInput(
          session,
          "owner",
          selected = default_owner$default_owner[[1]]
        )
        updateSelectizeInput(
          session,
          "contributor",
          selected = default_owner$default_owner[[1]]
        )
      }
    })

    shift_datetime_inputs <- function(input_ids, tz_name) {
      for (input_id in input_ids) {
        shift_air_datetime_input_timezone(session, input, input_id, tz_name)
      }
    }

    shift_class_modal_inputs <- function(class_name, tz_name) {
      shift_datetime_inputs(
        c(
          paste0(class_name, "_modal_start"),
          paste0(class_name, "_modal_end")
        ),
        tz_name
      )
    }

    ### Observe the owner selectizeInput for new owners ############
    addOrgModal <- function(name) {
      # Called when adding owner or contributor
      showModal(modalDialog(
        textInput(
          ns("org_name"),
          "Organization name",
          value = input[[name]]
        ),
        textInput(ns("org_name_fr"), "Organization name French (optional)"),
        textInput(ns("org_contact_name"), "Contact name (optional)"),
        textInput(ns("org_contact_phone"), "Contact phone (optional)"),
        textInput(ns("org_contact_email"), "Contact email (optional)"),
        textInput(
          ns("org_contact_note"),
          "Contact note (optional, for context)"
        ),
        actionButton(ns(paste0("add_", name)), "Add organization")
      ))
    }
    observeEvent(
      input$owner,
      {
        # Check for new organization (not in the list already)
        if (
          input$owner %in%
            moduleData$organizations$organization_id ||
            nchar(input$owner) == 0
        ) {
          return()
        }
        # If new, show modal dialog to add organization details
        addOrgModal(name = "owner")
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$contributor,
      {
        # Check for new organization (not in the list already)
        if (
          input$contributor %in%
            moduleData$organizations$organization_id ||
            nchar(input$contributor) == 0
        ) {
          return()
        }
        # If new, show modal dialog to add organization details
        addOrgModal(name = "contributor")
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$add_owner,
      {
        # Check that mandatory fields are filled in
        if (!isTruthy(input$org_name)) {
          shinyjs::js$backgroundCol(ns("org_name"), "#fdd")
          return()
        }
        # Add the owner to the database
        df <- data.frame(
          name = input$org_name,
          name_fr = if (isTruthy(input$org_name_fr)) {
            input$org_name_fr
          } else {
            NA
          },
          contact_name = if (isTruthy(input$org_contact_name)) {
            input$org_contact_name
          } else {
            NA
          },
          phone = if (isTruthy(input$org_contact_phone)) {
            input$org_contact_phone
          } else {
            NA
          },
          email = if (isTruthy(input$org_contact_email)) {
            input$org_contact_email
          } else {
            NA
          },
          note = if (isTruthy(input$org_contact_note)) {
            input$org_contact_note
          } else {
            NA
          }
        )
        DBI::dbExecute(
          session$userData$AquaCache,
          "INSERT INTO public.organizations (name, name_fr, contact_name, phone, email, note) VALUES ($1, $2, $3, $4, $5, $6)",
          params = list(
            df$name,
            ifelse(is.na(df$name_fr), NA, df$name_fr),
            ifelse(is.na(df$contact_name), NA, df$contact_name),
            ifelse(is.na(df$phone), NA, df$phone),
            ifelse(is.na(df$email), NA, df$email),
            ifelse(is.na(df$note), NA, df$note)
          )
        )

        # Update the moduleData reactiveValues
        moduleData$organizations <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT organization_id, name FROM public.organizations"
        )
        # Update the selectizeInput to the new value
        updateSelectizeInput(
          session,
          "owner",
          choices = stats::setNames(
            moduleData$organizations$organization_id,
            moduleData$organizations$name
          ),
          selected = moduleData$organizations[
            moduleData$organizations$name == df$name,
            "organization_id"
          ]
        )
        removeModal()
        showModal(modalDialog(
          "New organization added.",
          easyClose = TRUE
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    observeEvent(
      input$add_contributor,
      {
        # Check that mandatory fields are filled in
        if (!isTruthy(input$org_name)) {
          shinyjs::js$backgroundCol(ns("org_name"), "#fdd")
          return()
        }
        # Add the owner to the database
        df <- data.frame(
          name = input$org_name,
          name_fr = if (isTruthy(input$org_name_fr)) {
            input$org_name_fr
          } else {
            NA
          },
          contact_name = if (isTruthy(input$org_contact_name)) {
            input$org_contact_name
          } else {
            NA
          },
          phone = if (isTruthy(input$org_contact_phone)) {
            input$org_contact_phone
          } else {
            NA
          },
          email = if (isTruthy(input$org_contact_email)) {
            input$org_contact_email
          } else {
            NA
          },
          note = if (isTruthy(input$org_contact_note)) {
            input$org_contact_note
          } else {
            NA
          }
        )
        DBI::dbExecute(
          session$userData$AquaCache,
          "INSERT INTO public.organizations (name, name_fr, contact_name, phone, email, note) VALUES ($1, $2, $3, $4, $5, $6)",
          params = list(
            df$name,
            ifelse(is.na(df$name_fr), NA, df$name_fr),
            ifelse(is.na(df$contact_name), NA, df$contact_name),
            ifelse(is.na(df$phone), NA, df$phone),
            ifelse(is.na(df$email), NA, df$email),
            ifelse(is.na(df$note), NA, df$note)
          )
        )

        # Update the moduleData reactiveValues
        moduleData$organizations <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT organization_id, name FROM public.organizations"
        )
        # Update the selectizeInput to the new value
        updateSelectizeInput(
          session,
          "contributor",
          choices = stats::setNames(
            moduleData$organizations$organization_id,
            moduleData$organizations$name
          ),
          selected = moduleData$organizations[
            moduleData$organizations$name == df$name,
            "organization_id"
          ]
        )
        removeModal()
        showModal(modalDialog(
          "New organization added.",
          easyClose = TRUE
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    # Reactive values to hold uploaded data and parsed data
    data <- reactiveValues(
      df = data.frame(
        datetime = character(),
        value = numeric(),
        grade = character(),
        approval = character(),
        qualifier = character(),
        stringsAsFactors = FALSE
      ),
      parsed_datetime = NULL,
      parsed_value = NULL
    )
    upload_jobs <- reactiveVal(NULL)
    upload_validation <- reactiveValues(jobs = NULL)
    deployment_plan <- reactiveVal(list())
    deployment_conflict_state <- reactiveValues(conflicts = NULL)
    deployment_state <- reactiveValues(
      access_checked = FALSE,
      can_select = FALSE,
      can_create = FALSE,
      can_update = FALSE,
      instruments = data.frame(),
      saved = FALSE,
      saved_ids = integer()
    )

    clear_deployment_plan <- function() {
      deployment_plan(list())
      deployment_conflict_state$conflicts <- NULL
      deployment_state$saved <- FALSE
      deployment_state$saved_ids <- integer()
      invisible(NULL)
    }

    deployment_target_rows <- reactive({
      if (!identical(input$entry_mode, "file") || !length(upload_jobs())) {
        return(data.frame())
      }
      jobs <- upload_review_jobs()
      if (!length(jobs)) {
        return(data.frame())
      }
      jobs <- Filter(
        function(job) {
          nrow(job$data) > 0L &&
            checkbox_current_value(
              upload_include_input_id(job$timeseries_id),
              TRUE
            )
        },
        jobs
      )
      if (!length(jobs)) {
        return(data.frame())
      }

      meta <- ts_meta()
      out <- lapply(jobs, function(job) {
        timeseries_id <- as.integer(job$timeseries_id)
        row_index <- match(timeseries_id, meta$timeseries_id)
        if (is.na(row_index)) {
          return(NULL)
        }
        target <- meta[row_index, , drop = FALSE]
        datetime <- tryCatch(
          table_datetimes_to_utc(job$data$datetime, input$UTC_offset),
          error = function(e) as.POSIXct(character(), tz = "UTC")
        )
        datetime <- as.POSIXct(datetime, tz = "UTC")
        datetime <- datetime[!is.na(datetime)]
        target$file_start <- if (length(datetime)) {
          min(datetime)
        } else {
          as.POSIXct(NA, tz = "UTC")
        }
        target$file_last_measurement <- if (length(datetime)) {
          max(datetime)
        } else {
          as.POSIXct(NA, tz = "UTC")
        }
        target$file_end <- if (length(datetime)) {
          max(datetime) + 1
        } else {
          as.POSIXct(NA, tz = "UTC")
        }
        target$upload_label <- job$label
        target
      })
      out <- Filter(Negate(is.null), out)
      if (!length(out)) {
        return(data.frame())
      }
      do.call(rbind, out)
    })

    deployment_context_key <- function(targets) {
      value <- function(x) ifelse(is.na(x), "<none>", as.character(x))
      paste(
        value(targets$location_id),
        value(targets$sub_location_id),
        value(targets$z_id),
        sep = ":"
      )
    }

    deployment_context_label <- function(targets) {
      location <- paste0(targets$location, " [", targets$location_code, "]")
      sub_location <- ifelse(
        is.na(targets$sub_location_name) | !nzchar(targets$sub_location_name),
        "site level",
        targets$sub_location_name
      )
      elevation <- ifelse(
        is.na(targets$z_meters),
        "no elevation/depth",
        paste0(format(targets$z_meters, trim = TRUE), " m")
      )
      unique(paste(location, sub_location, elevation, sep = " · "))[[1L]]
    }

    deployment_target_choices <- function(targets) {
      if (is.null(targets) || nrow(targets) == 0L) {
        return(stats::setNames(character(), character()))
      }
      labels <- vapply(
        seq_len(nrow(targets)),
        function(i) {
          target <- targets[i, , drop = FALSE]
          add_cont_data_target_label(target)
        },
        character(1)
      )
      stats::setNames(as.character(targets$timeseries_id), labels)
    }

    load_deployment_access <- function() {
      access <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT
           has_table_privilege(current_user, 'public.locations_metadata_instruments', 'SELECT') AND
           has_table_privilege(current_user, 'public.locations_metadata_instrument_timeseries', 'SELECT') AND
           has_table_privilege(current_user, 'public.locations_metadata_instrument_connections', 'SELECT') AND
           has_table_privilege(current_user, 'public.locations_metadata_instrument_connection_signals', 'SELECT') AND
           has_table_privilege(current_user, 'instruments.instruments', 'SELECT') AS can_select,
           has_table_privilege(current_user, 'public.locations_metadata_instruments', 'INSERT') AND
           has_table_privilege(current_user, 'public.locations_metadata_instrument_timeseries', 'INSERT') AS can_create,
           has_table_privilege(current_user, 'public.locations_metadata_instruments', 'UPDATE') AS can_update"
      )
      deployment_state$access_checked <- TRUE
      deployment_state$can_select <- isTRUE(access$can_select[[1L]])
      deployment_state$can_create <- deployment_state$can_select &&
        isTRUE(access$can_create[[1L]])
      deployment_state$can_update <- isTRUE(access$can_update[[1L]])
      if (deployment_state$can_select) {
        deployment_state$instruments <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT i.instrument_id, i.serial_no, mk.make, mdl.model, it.type,
                  i.date_retired
           FROM instruments.instruments AS i
           LEFT JOIN instruments.instrument_makes AS mk
             ON i.instrument_make_id = mk.make_id
           LEFT JOIN instruments.instrument_models AS mdl
             ON i.instrument_model_id = mdl.model_id
           LEFT JOIN instruments.instrument_types AS it
             ON i.instrument_type_id = it.type_id
           ORDER BY i.date_retired NULLS FIRST, i.serial_no, i.instrument_id"
        )
      }
      invisible(deployment_state$can_create)
    }

    deployment_instrument_choices <- function() {
      instruments <- deployment_state$instruments
      active <- instruments[is.na(instruments$date_retired), , drop = FALSE]
      labels <- paste(
        active$serial_no,
        active$make,
        active$model,
        active$type,
        sep = " | "
      )
      stats::setNames(as.character(active$instrument_id), labels)
    }

    deployment_timezone_value <- function() {
      timezone <- input$deployment_timezone
      if (
        is.null(timezone) ||
          !length(timezone) ||
          is.na(timezone) ||
          !nzchar(timezone)
      ) {
        return(default_input_timezone())
      }
      as.character(timezone[[1L]])
    }

    deployment_datetime_input <- function(
      input_id,
      label,
      value,
      timezone,
      preserve_current = TRUE
    ) {
      if (isTRUE(preserve_current)) {
        current <- isolate(input[[input_id]])
        current_date <- if (is.list(current) && !is.null(current$date)) {
          unlist(current$date, use.names = FALSE)
        } else if (!is.null(current)) {
          unlist(current, use.names = FALSE)
        } else {
          character()
        }
        if (length(current_date) == 1L && !is.na(current_date[[1L]])) {
          value <- current_date[[1L]]
        }
      }
      shinyWidgets::airDatepickerInput(
        ns(input_id),
        label,
        value = value,
        timepicker = TRUE,
        update_on = "change",
        tz = air_datetime_widget_timezone(timezone),
        timepickerOpts = shinyWidgets::timepickerOptions(
          minutesStep = 1,
          timeFormat = "HH:mm"
        )
      )
    }

    deployment_recoverable_conflicts <- function(conflicts) {
      if (is.null(conflicts)) {
        return(data.frame())
      }
      if (!nrow(conflicts)) {
        return(conflicts[0, , drop = FALSE])
      }
      active <- which(is.na(conflicts$existing_end_datetime))
      if (!length(active)) {
        return(conflicts[0, , drop = FALSE])
      }
      active_ids <- unique(conflicts$metadata_id[active])
      candidates <- lapply(active_ids, function(metadata_id) {
        rows <- conflicts[
          conflicts$metadata_id == metadata_id,
          ,
          drop = FALSE
        ]
        existing_instrument_id <- rows$existing_instrument_id[[1L]]
        if (
          is.na(existing_instrument_id) ||
            any(is.na(rows$proposed_instrument_id)) ||
            any(rows$proposed_instrument_id == existing_instrument_id)
        ) {
          return(NULL)
        }
        recover_before <- min(rows$proposed_start_datetime)
        if (
          is.na(recover_before) ||
            recover_before <= rows$existing_start_datetime[[1L]]
        ) {
          return(NULL)
        }
        rows <- rows[1L, , drop = FALSE]
        rows$recover_before_datetime <- as.POSIXct(recover_before, tz = "UTC")
        rows
      })
      candidates <- Filter(Negate(is.null), candidates)
      if (!length(candidates)) {
        return(conflicts[0, , drop = FALSE])
      }
      do.call(rbind, candidates)
    }

    show_deployment_conflict_modal <- function(conflicts) {
      deployment_conflict_state$conflicts <- conflicts
      recoverable <- if (isTRUE(deployment_state$can_update)) {
        deployment_recoverable_conflicts(conflicts)
      } else {
        conflicts[0, , drop = FALSE]
      }
      choices <- if (nrow(recoverable)) {
        labels <- vapply(
          seq_len(nrow(recoverable)),
          function(i) {
            instrument <- recoverable$existing_serial_no[[i]]
            if (is.na(instrument) || !nzchar(instrument)) {
              instrument <- paste(
                "instrument",
                recoverable$existing_instrument_id[[i]]
              )
            }
            paste0(
              "Deployment #",
              recoverable$metadata_id[[i]],
              " (",
              instrument,
              ") — recover by ",
              format(
                recoverable$recover_before_datetime[[i]],
                "%Y-%m-%d %H:%M UTC",
                tz = "UTC"
              )
            )
          },
          character(1)
        )
        stats::setNames(
          as.character(recoverable$metadata_id),
          labels
        )
      } else {
        character()
      }
      recovery_time <- if (nrow(recoverable)) {
        recoverable$recover_before_datetime[[1L]]
      } else {
        as.POSIXct(NA, tz = "UTC")
      }
      recovery_controls <- if (length(choices)) {
        tagList(
          div(
            class = "alert alert-warning",
            tags$strong("Recover an earlier deployment here"),
            p(
              "Choose an active deployment from a different instrument. Its recovery time must be after its start and no later than the earliest overlapping deployment in this upload."
            ),
            p(
              class = "mb-0",
              "This updates the existing deployment record. If other conflicts remain, they will be listed next."
            )
          ),
          selectInput(
            ns("recover_conflict_metadata_id"),
            "Active deployment to recover",
            choices = choices,
            selected = as.character(recoverable$metadata_id[[1L]])
          ),
          deployment_datetime_input(
            "recover_conflict_time",
            "Recovery time",
            recovery_time,
            deployment_timezone_value(),
            preserve_current = FALSE
          )
        )
      } else {
        div(
          class = "alert alert-info",
          if (!isTRUE(deployment_state$can_update)) {
            "This account can’t update existing deployment records. Ask an administrator to recover the earlier record, or adjust the planned dates in Deploy / recover."
          } else {
            "These overlaps cannot be recovered here. Review the existing deployment or adjust the planned dates in Deploy / recover."
          }
        )
      }
      showModal(modalDialog(
        title = if (length(choices)) {
          "An existing deployment overlaps"
        } else {
          "Deployment plan needs attention"
        },
        tags$pre(
          style = "white-space: pre-wrap;",
          instrument_deployment_conflict_message(conflicts)
        ),
        recovery_controls,
        easyClose = TRUE,
        footer = tagList(
          modalButton("Close"),
          if (length(choices)) {
            actionButton(
              ns("recover_conflict_and_retry"),
              "Recover and retry save",
              class = "btn-primary"
            )
          },
          actionButton(
            ns("open_deployment_editor"),
            "Open Deploy / recover page",
            class = "btn-outline-primary"
          )
        )
      ))
    }

    output$deployment_plan_ui <- renderUI({
      targets <- deployment_target_rows()
      if (!nrow(targets)) {
        return(div(
          class = "alert alert-info",
          "Load and map a file with measurements for at least one included timeseries to prepare deployments."
        ))
      }
      if (isTRUE(deployment_state$saved)) {
        return(div(
          class = "alert alert-success",
          tags$strong("Deployment records saved: "),
          paste(paste0("#", deployment_state$saved_ids), collapse = ", "),
          tags$br(),
          "The measurement upload is still staged. Continue with the upload buttons below."
        ))
      }
      save_help <- p(
        tags$strong("Save deployment records"),
        "writes deployments and their timeseries links to AquaCache immediately.",
        tags$strong("Upload to AquaCache"),
        "commits the measurements separately."
      )
      if (!isTRUE(deployment_state$access_checked)) {
        return(tagList(
          p("Add one group for each instrument and deployment period."),
          save_help,
          actionButton(
            ns("start_deployment_plan"),
            "Prepare deployment plan",
            class = "btn-primary"
          )
        ))
      }
      if (!isTRUE(deployment_state$can_create)) {
        return(div(
          class = "alert alert-warning",
          "This account can upload measurements but cannot create deployment records. Use the full Deploy / recover page or ask an administrator to grant deployment access."
        ))
      }

      plan <- deployment_plan()
      if (!length(plan)) {
        return(tagList(
          div(
            class = "alert alert-info",
            "No deployment groups have been prepared. The timeseries in this file are listed below."
          ),
          tags$ul(lapply(seq_len(nrow(targets)), function(i) {
            tags$li(targets$upload_label[[i]])
          })),
          save_help,
          actionButton(
            ns("start_deployment_plan"),
            "Create deployment groups",
            class = "btn-primary"
          )
        ))
      }

      timezone <- input$deployment_timezone
      if (is.null(timezone) || !nzchar(timezone)) {
        timezone <- default_input_timezone()
      }
      choices <- deployment_target_choices(targets)
      tagList(
        div(
          class = "alert alert-info",
          "Deployment start is suggested from the first uploaded measurement. If you mark an instrument recovered, its recovery time is suggested from the last uploaded measurement. These are editable estimates; confirm them against field records. One group represents one instrument deployment, and timeseries can be assigned to multiple groups when they cover separate deployment periods."
        ),
        selectizeInput(
          ns("deployment_timezone"),
          "Deployment time zone",
          choices = input_timezone_choices(),
          selected = timezone,
          multiple = FALSE,
          options = list(maxItems = 1)
        ),
        lapply(plan, function(card) {
          id <- as.integer(card$id)
          target_ids <- isolate(input[[paste0("deployment_timeseries_", id)]])
          if (is.null(target_ids)) {
            target_ids <- as.character(card$timeseries_ids)
          }
          instrument_id <- isolate(input[[paste0(
            "deployment_instrument_",
            id
          )]])
          if (is.null(instrument_id)) {
            instrument_id <- if (is.na(card$instrument_id)) {
              character()
            } else {
              as.character(card$instrument_id)
            }
          }
          note <- isolate(input[[paste0("deployment_note_", id)]])
          if (is.null(note)) {
            note <- card$note
          }
          has_end_id <- paste0("deployment_has_end_", id)
          has_end <- isolate(input[[has_end_id]])
          if (is.null(has_end)) {
            has_end <- FALSE
          }
          card_targets <- targets[
            targets$timeseries_id %in% as.integer(card$timeseries_ids),
            ,
            drop = FALSE
          ]
          available_starts <- card_targets$file_start[
            !is.na(card_targets$file_start)
          ]
          available_ends <- card_targets$file_last_measurement[
            !is.na(card_targets$file_last_measurement)
          ]
          first_measurement <- if (length(available_starts)) {
            min(available_starts)
          } else {
            as.POSIXct(NA, tz = "UTC")
          }
          last_measurement <- if (length(available_ends)) {
            max(available_ends)
          } else {
            as.POSIXct(NA, tz = "UTC")
          }
          suggested_range <- if (
            length(first_measurement) &&
              length(last_measurement) &&
              !is.na(first_measurement) &&
              !is.na(last_measurement)
          ) {
            paste0(
              "Measurements in this group run from ",
              format_utc_datetimes_for_display(first_measurement, timezone),
              " to ",
              format_utc_datetimes_for_display(last_measurement, timezone),
              " (",
              timezone,
              ")."
            )
          } else {
            "No uploaded timestamps are available for these timeseries."
          }
          context <- if (nrow(card_targets)) {
            deployment_context_label(card_targets)
          } else {
            "Choose timeseries from a single location, sub-location, and elevation/depth."
          }
          bslib::card(
            class = "mb-3",
            bslib::card_header(paste("Deployment group", id)),
            bslib::card_body(
              tags$p(tags$strong("Location context: "), context),
              tags$p(class = "small text-muted", suggested_range),
              selectizeInput(
                ns(paste0("deployment_instrument_", id)),
                "Instrument",
                choices = deployment_instrument_choices(),
                selected = instrument_id,
                multiple = TRUE,
                options = list(
                  maxItems = 1,
                  placeholder = "Search by serial, make, or model"
                )
              ),
              checkboxGroupInput(
                ns(paste0("deployment_timeseries_", id)),
                "Timeseries included in this deployment",
                choices = choices,
                selected = target_ids
              ),
              fluidRow(
                column(
                  6,
                  deployment_datetime_input(
                    paste0("deployment_start_", id),
                    "Deployment start",
                    card$start_datetime,
                    timezone
                  )
                ),
                column(
                  6,
                  checkboxInput(
                    ns(has_end_id),
                    "Instrument has been recovered",
                    value = isTRUE(has_end)
                  ),
                  tags$p(
                    class = "small text-muted",
                    "When selected, the recovery time is prefilled from the end of this file. Confirm or edit it before saving."
                  ),
                  conditionalPanel(
                    condition = sprintf("input.%s", has_end_id),
                    ns = ns,
                    deployment_datetime_input(
                      paste0("deployment_end_", id),
                      "Recovery time",
                      card$end_datetime,
                      timezone
                    )
                  )
                )
              ),
              textAreaInput(
                ns(paste0("deployment_note_", id)),
                "Deployment note (optional)",
                value = note,
                rows = 2
              ),
              if (id == max(vapply(plan, `[[`, integer(1), "id"))) {
                actionButton(
                  ns("remove_last_deployment"),
                  "Remove this deployment group",
                  class = "btn-outline-secondary"
                )
              }
            )
          )
        }),
        div(
          class = "d-flex gap-2 flex-wrap",
          actionButton(
            ns("add_deployment_group"),
            "Add another deployment period"
          ),
          actionButton(
            ns("save_deployment_plan"),
            "Save deployment records",
            class = "btn-primary"
          )
        ),
        p(
          class = "text-muted small mt-2",
          "Assign each timeseries that should be linked to a deployment."
        ),
        save_help
      )
    })

    unit_conversion_state <- reactiveValues(
      previous_values = list(),
      previous_label = list()
    )

    table_render_tick <- reactiveVal(0L)
    refresh_data_table <- function() {
      table_render_tick(isolate(table_render_tick()) + 1L)
    }

    observeEvent(timeseries(), {
      unit_conversion_state$previous_values <- list()
      unit_conversion_state$previous_label <- list()
    })

    unit_conversion_choices_for_unit <- function(unit) {
      req(moduleData$unit_conversions)
      if (is.na(unit)) {
        return(moduleData$unit_conversions[0, , drop = FALSE])
      }

      moduleData$unit_conversions[
        moduleData$unit_conversions$to_unit == unit,
        ,
        drop = FALSE
      ]
    }

    active_unit_conversion_timeseries <- reactive({
      jobs <- upload_review_jobs()
      if (length(jobs) > 0) {
        job_ids <- vapply(
          jobs,
          function(job) as.integer(job$timeseries_id),
          integer(1)
        )
        selected <- input$data_table_tabset
        if (isTruthy(selected)) {
          selected_id <- as.integer(sub("^timeseries_", "", selected[[1]]))
          if (!is.na(selected_id) && selected_id %in% job_ids) {
            return(selected_id)
          }
        }
        return(job_ids[[1]])
      }

      if (!is.null(timeseries())) {
        return(as.integer(timeseries()))
      }

      NA_integer_
    })

    unit_conversion_choices <- reactive({
      unit_conversion_choices_for_unit(
        timeseries_units(active_unit_conversion_timeseries())
      )
    })

    unit_conversion_controls <- function() {
      req(timeseries())
      target_id <- active_unit_conversion_timeseries()
      unit <- timeseries_units(target_id)
      if (is.na(unit)) {
        return(div(
          class = "alert alert-danger",
          "Unit conversion is unavailable because the selected timeseries has no database unit."
        ))
      }

      choices_df <- unit_conversion_choices()
      choices <- character()
      if (nrow(choices_df) > 0) {
        choices <- stats::setNames(
          as.character(choices_df$conversion_id),
          paste0(
            choices_df$from_unit,
            " to ",
            choices_df$to_unit,
            " (value * ",
            signif(as.numeric(choices_df$scale_a), 8),
            ifelse(
              as.numeric(choices_df$scale_b) == 0,
              "",
              paste0(" + ", signif(as.numeric(choices_df$scale_b), 8))
            ),
            ")"
          )
        )
      }
      default_mode <- if (length(choices) > 0) "database" else "custom"

      tagList(
        div(
          class = "well",
          style = "padding: 10px; margin-bottom: 10px;",
          tags$strong("Convert table values to database units"),
          tags$div(
            class = "text-muted small",
            paste0(
              "Use this if the selected value column is not already in ",
              unit,
              ". Only the value column is changed."
            )
          ),
          radioButtons(
            ns("unit_conversion_mode"),
            "Conversion source",
            choices = c(
              "Database conversion" = "database",
              "Custom factor" = "custom"
            ),
            selected = default_mode,
            inline = TRUE
          ),
          conditionalPanel(
            condition = "input.unit_conversion_mode == 'database'",
            ns = ns,
            if (length(choices) > 0) {
              selectizeInput(
                ns("unit_conversion_id"),
                "Convert from",
                choices = choices,
                selected = choices[[1]],
                options = list(placeholder = "No database conversion listed")
              )
            } else {
              div(
                class = "text-muted small",
                "No database conversions are listed for this unit. Use a custom factor."
              )
            }
          ),
          conditionalPanel(
            condition = "input.unit_conversion_mode == 'custom'",
            ns = ns,
            numericInput(
              ns("custom_unit_factor"),
              paste0("Custom factor to ", unit),
              value = NA_real_,
              min = 0,
              step = "any"
            )
          ),
          div(
            actionButton(ns("convert_units"), "Convert value column"),
            actionButton(ns("rollback_unit_conversion"), "Roll back conversion")
          ),
          uiOutput(ns("unit_conversion_preview")),
          uiOutput(ns("unit_conversion_status"))
        )
      )
    }

    output$unit_conversion_modal_body <- renderUI({
      unit_conversion_controls()
    })

    observeEvent(input$open_unit_conversion, {
      if (is.null(timeseries())) {
        showNotification(
          "Select a timeseries before converting units.",
          type = "error"
        )
        return()
      }

      showModal(modalDialog(
        title = "Convert table values to database units",
        uiOutput(ns("unit_conversion_modal_body")),
        easyClose = TRUE,
        footer = modalButton("Close"),
        size = "m"
      ))
    })

    build_unit_conversion <- function(values, unit) {
      if (identical(input$unit_conversion_mode, "custom")) {
        factor <- suppressWarnings(as.numeric(input$custom_unit_factor))
        if (length(factor) != 1 || is.na(factor) || factor <= 0) {
          return(list(
            ok = FALSE,
            message = "Enter a positive custom conversion factor."
          ))
        }
        return(list(
          ok = TRUE,
          values = values * factor,
          label = paste0("custom factor ", signif(factor, 8), " to ", unit)
        ))
      }

      if (!isTruthy(input$unit_conversion_id)) {
        return(list(
          ok = FALSE,
          message = paste0("No database conversion to ", unit, " is selected.")
        ))
      }
      choices_df <- unit_conversion_choices()
      idx <- match(
        as.integer(input$unit_conversion_id),
        choices_df$conversion_id
      )
      if (is.na(idx)) {
        return(list(
          ok = FALSE,
          message = paste0("No database conversion to ", unit, " is selected.")
        ))
      }

      list(
        ok = TRUE,
        values = as.numeric(choices_df$scale_a[[idx]]) *
          values +
          as.numeric(choices_df$scale_b[[idx]]),
        label = paste0(
          choices_df$from_unit[[idx]],
          " to ",
          choices_df$to_unit[[idx]]
        )
      )
    }

    output$unit_conversion_preview <- renderUI({
      target_id <- active_unit_conversion_timeseries()
      if (is.na(target_id)) {
        return(NULL)
      }
      df <- active_job_data(target_id)
      if (nrow(df) == 0) {
        return(NULL)
      }

      values <- suppressWarnings(as.numeric(df$value))
      if (any(is.na(values))) {
        return(div(
          class = "alert alert-warning",
          style = "padding: 8px; margin-top: 10px;",
          "Value column must be numeric with no missing values before conversion."
        ))
      }

      unit <- timeseries_units(target_id)
      if (is.na(unit)) {
        return(NULL)
      }
      conversion <- build_unit_conversion(values, unit)
      if (!isTRUE(conversion$ok)) {
        return(div(
          class = "text-muted small",
          style = "margin-top: 10px;",
          conversion$message
        ))
      }

      row_idx <- seq_len(min(5L, nrow(df)))
      tags$div(
        style = "margin-top: 10px;",
        tags$strong("Converted value preview"),
        tags$table(
          class = "table table-sm table-bordered",
          style = "font-size: 12px; margin-top: 4px;",
          tags$thead(tags$tr(
            tags$th("datetime"),
            tags$th("uploaded value"),
            tags$th("converted value")
          )),
          tags$tbody(lapply(row_idx, function(i) {
            tags$tr(
              tags$td(as.character(df$datetime[[i]])),
              tags$td(as.character(df$value[[i]])),
              tags$td(signif(conversion$values[[i]], 8))
            )
          }))
        )
      )
    })

    output$unit_conversion_status <- renderUI({
      target_id <- active_unit_conversion_timeseries()
      if (is.na(target_id)) {
        return(NULL)
      }
      target_key <- as.character(target_id)
      label <- unit_conversion_state$previous_label[[target_key]]
      if (is.null(label)) {
        return(NULL)
      }

      div(
        class = "text-muted small",
        paste("Last conversion for this timeseries:", label)
      )
    })

    observeEvent(input$convert_units, {
      target_id <- active_unit_conversion_timeseries()
      if (is.na(target_id)) {
        showNotification(
          "Select a timeseries before converting units.",
          type = "error"
        )
        return()
      }
      target_key <- as.character(target_id)
      if (!is.null(unit_conversion_state$previous_values[[target_key]])) {
        showNotification(
          "Values for this timeseries have already been converted. Roll back before converting again.",
          type = "error",
          duration = 8
        )
        return()
      }

      target_df <- active_job_data(target_id)
      if (nrow(target_df) == 0) {
        showNotification("No table values to convert.", type = "error")
        return()
      }

      values <- suppressWarnings(as.numeric(target_df$value))
      if (any(is.na(values))) {
        showNotification(
          "Value column must be numeric with no missing values before conversion.",
          type = "error",
          duration = 8
        )
        return()
      }

      unit <- timeseries_units(target_id)
      if (is.na(unit)) {
        showNotification(
          "No database unit is set for the selected timeseries.",
          type = "error",
          duration = 8
        )
        return()
      }

      conversion <- build_unit_conversion(values, unit)
      if (!isTRUE(conversion$ok)) {
        showNotification(conversion$message, type = "error", duration = 8)
        return()
      }

      previous_values <- unit_conversion_state$previous_values
      previous_labels <- unit_conversion_state$previous_label
      previous_values[[target_key]] <- target_df$value
      previous_labels[[target_key]] <- conversion$label
      unit_conversion_state$previous_values <- previous_values
      unit_conversion_state$previous_label <- previous_labels

      target_df$value <- conversion$values
      set_upload_job_data(target_id, target_df)
      showNotification(
        paste("Converted value column:", conversion$label),
        type = "message"
      )
    })

    observeEvent(input$rollback_unit_conversion, {
      target_id <- active_unit_conversion_timeseries()
      if (is.na(target_id)) {
        showNotification(
          "Select a timeseries before rolling back a conversion.",
          type = "error"
        )
        return()
      }
      target_key <- as.character(target_id)
      previous_values <- unit_conversion_state$previous_values[[target_key]]
      previous_label <- unit_conversion_state$previous_label[[target_key]]
      if (is.null(previous_values)) {
        showNotification("No unit conversion to roll back.", type = "message")
        return()
      }

      target_df <- active_job_data(target_id)
      if (length(previous_values) != nrow(target_df)) {
        showNotification(
          "Cannot roll back because the table row count has changed.",
          type = "error",
          duration = 8
        )
        return()
      }

      target_df$value <- previous_values
      set_upload_job_data(target_id, target_df)
      showNotification(
        paste("Rolled back conversion:", previous_label),
        type = "message"
      )
      previous_values_list <- unit_conversion_state$previous_values
      previous_labels <- unit_conversion_state$previous_label
      previous_values_list[[target_key]] <- NULL
      previous_labels[[target_key]] <- NULL
      unit_conversion_state$previous_values <- previous_values_list
      unit_conversion_state$previous_label <- previous_labels
    })

    uploaded_file_ext <- reactive({
      req(input$file)
      tolower(tools::file_ext(input$file$name))
    })

    uploaded_file_is_logger <- reactive({
      uploaded_file_ext() %in% c("xle", "html", "htm", "hobo")
    })

    logger_upload_message <- reactive({
      req(input$file)
      if (!uploaded_file_is_logger()) {
        return(NULL)
      }

      note <- attr(upload_raw(), "logger_timezone_note")
      if (is.character(note) && length(note) == 1 && nzchar(note)) {
        return(note)
      }

      "Logger datetimes were prepared as UTC for upload."
    })

    read_raw_file_preview <- function() {
      req(input$file)
      ext <- uploaded_file_ext()
      if (ext %in% c("xle", "html", "htm", "hobo")) {
        out <- utils::head(upload_raw(), 100)
        return(data.frame(Row = seq_len(nrow(out)), out, check.names = FALSE))
      }

      if (ext == "xlsx") {
        out <- readxl::read_xlsx(
          input$file$datapath,
          sheet = 1,
          col_names = FALSE,
          col_types = "list",
          n_max = 100,
          .name_repair = "minimal"
        ) |>
          as.data.frame()
        header_row <- input$raw_start_row
        if (!isTruthy(header_row) || !header_row %in% seq_len(nrow(out))) {
          header_row <- 1L
        }
        # The header cells are text. Reading each cell by type keeps Excel's
        # clock/date formatting available for the data rows in the preview.
        if (nrow(out)) {
          for (i in seq_along(out)) {
            header_key <- add_cont_data_header_key(as.character(out[[i]][[
              header_row
            ]]))
            cell_format <- switch(
              header_key,
              time = "%H:%M:%S",
              date = "%Y-%m-%d",
              "%Y-%m-%d %H:%M:%S"
            )
            out[[i]] <- vapply(
              out[[i]],
              function(cell) {
                if (inherits(cell, "POSIXt")) {
                  format(cell, cell_format, tz = "UTC")
                } else {
                  as.character(cell)
                }
              },
              character(1)
            )
          }
        }
      } else if (ext == "csv") {
        con <- add_cont_data_open_csv(input$file$datapath)
        on.exit(close(con))
        lines <- readLines(con, n = 100, warn = FALSE)
        if (length(lines) == 0) {
          return(data.frame())
        }
        rows <- lapply(lines, function(line) {
          if (!nzchar(line)) {
            return("")
          }
          tryCatch(
            read.csv(
              text = line,
              header = FALSE,
              colClasses = "character",
              check.names = FALSE
            ) |>
              unlist(use.names = FALSE),
            error = function(e) line
          )
        })
        max_cols <- max(lengths(rows), 1L)
        out <- as.data.frame(
          do.call(
            rbind,
            lapply(rows, function(row) {
              length(row) <- max_cols
              row
            })
          ),
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
      } else {
        return(NULL)
      }

      if (!ncol(out)) {
        return(data.frame())
      }
      names(out) <- paste0("Column ", seq_len(ncol(out)))
      data.frame(Line = seq_len(nrow(out)), out, check.names = FALSE)
    }

    upload_read <- reactive({
      req(has_upload_target(), input$file)
      ext <- uploaded_file_ext()
      path <- input$file$datapath
      tryCatch(
        {
          if (uploaded_file_is_logger()) {
            return(read_logger_file_data(path, file_type = ext))
          }
          header_row <- input$raw_start_row
          if (
            length(header_row) != 1L ||
              !is.finite(header_row) ||
              header_row < 1 ||
              header_row > .Machine$integer.max ||
              header_row != trunc(header_row)
          ) {
            stop(
              "Enter a positive whole number for the header row.",
              call. = FALSE
            )
          }
          switch(
            ext,
            xlsx = as.data.frame(readxl::read_xlsx(
              path,
              sheet = 1,
              skip = header_row - 1L
            )),
            csv = add_cont_data_read_csv(path, header_row),
            stop("Unsupported file extension: .", ext, call. = FALSE)
          )
        },
        error = identity
      )
    })

    upload_raw <- reactive({
      out <- upload_read()
      if (inherits(out, "error")) {
        validate(paste(
          "Could not read the uploaded file.",
          conditionMessage(out)
        ))
      }
      out
    })

    class_type_choices <- reactive({
      list(
        grade = DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT grade_type_id AS id, grade_type_code AS code, grade_type_description AS description, color_code FROM public.grade_types ORDER BY grade_type_id"
        ),
        approval = DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT approval_type_id AS id, approval_type_code AS code, approval_type_description AS description, color_code FROM public.approval_types ORDER BY approval_type_id"
        ),
        qualifier = DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT qualifier_type_id AS id, qualifier_type_code AS code, qualifier_type_description AS description, color_code FROM public.qualifier_types ORDER BY qualifier_type_id"
        )
      )
    })

    map_modal_state <- reactiveValues(
      step = "columns",
      pending_df = NULL,
      pending_jobs = NULL,
      class_values = list(
        grade = character(),
        approval = character(),
        qualifier = character()
      )
    )

    upload_mapping_input_id <- function(field, timeseries_id = NULL) {
      id <- paste0("upload_", field, "_col")
      if (is.null(timeseries_id)) {
        id
      } else {
        paste0(id, "_", as.integer(timeseries_id))
      }
    }

    pick_uploaded_col <- function(candidates, default = "") {
      uploaded_names <- names(upload_raw())
      out <- uploaded_names[tolower(uploaded_names) %in% tolower(candidates)]
      if (length(out) > 0) out[[1]] else default
    }

    guess_value_col <- function(target, used_cols = character()) {
      uploaded_names <- names(upload_raw())
      candidates <- uploaded_names[!uploaded_names %in% used_cols]
      candidates <- candidates[
        !grepl("date|time", candidates, ignore.case = TRUE)
      ]
      if (length(candidates) == 0) {
        return("")
      }

      parameter <- tolower(as.character(target$parameter[[1]]))
      patterns <- character()
      if (grepl("temperature|temp", parameter)) {
        patterns <- c(patterns, "temperature|temp")
      }
      if (grepl("conduct|specific conductance|spc", parameter)) {
        patterns <- c(patterns, "conduct|spc|specific")
      }
      if (grepl("level|water level", parameter)) {
        patterns <- c(patterns, "level")
      }
      if (grepl("pressure", parameter)) {
        patterns <- c(patterns, "pressure")
      }
      if (grepl("depth", parameter)) {
        patterns <- c(patterns, "depth")
      }

      for (pattern in patterns) {
        match <- candidates[grepl(pattern, candidates, ignore.case = TRUE)]
        if (length(match) > 0) {
          return(match[[1]])
        }
      }

      ""
    }

    missing_upload_value <- function(x) {
      if (is.factor(x)) {
        x <- as.character(x)
      }
      out <- is.na(x)
      if (is.character(x)) {
        value_text <- trimws(x)
        out <- out |
          !nzchar(value_text) |
          tolower(value_text) %in% c("na", "n/a", "nan", "null")
      }
      out
    }

    source_rows_for_modal <- function(raw, row_idx) {
      if (!length(row_idx)) {
        return(raw[0, , drop = FALSE])
      }
      data.frame(
        uploaded_row = row_idx,
        raw[row_idx, , drop = FALSE],
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }

    upload_columns <- reactive({
      raw <- upload_read()
      if (inherits(raw, "error") || ncol(raw) < 2L || nrow(raw) == 0L) {
        return(NULL)
      }
      targets <- selected_upload_timeseries_meta()
      multi_target <- nrow(targets) > 1L
      fields <- c("datetime", "time", "value")
      columns <- lapply(targets$timeseries_id, function(id) {
        cols <- vapply(
          fields,
          function(field) {
            col <- input[[upload_mapping_input_id(field, if (multi_target) id)]]
            if (is.null(col)) "" else col
          },
          character(1)
        )
        if (
          !all(cols[c("datetime", "value")] %in% names(raw)) ||
            (nzchar(cols[["time"]]) &&
              (!all(cols %in% names(raw)) || anyDuplicated(cols)))
        ) {
          return(NULL)
        }
        cols
      })
      if (length(columns) && !any(vapply(columns, is.null, logical(1)))) columns
    })

    build_upload_jobs_from_column_mapping <- function() {
      targets <- selected_upload_timeseries_meta()
      req(nrow(targets) > 0)
      multi_target <- nrow(targets) > 1
      columns <- req(upload_columns())
      raw <- upload_raw()
      formats <- vapply(
        c("datetime", "date", "time"),
        function(field) {
          trimws(c(input[[paste0("upload_", field, "_format")]], "")[[1L]])
        },
        character(1)
      )

      jobs <- vector("list", nrow(targets))
      for (i in seq_len(nrow(targets))) {
        target <- targets[i, , drop = FALSE]
        tsid <- as.integer(target$timeseries_id[[1]])
        datetime_input <- columns[[i]][["datetime"]]
        time_input <- columns[[i]][["time"]]
        value_input <- columns[[i]][["value"]]

        df_mapped <- data.frame(
          datetime = raw[[datetime_input]],
          value = raw[[value_input]]
        )

        missing_value_rows <- which(missing_upload_value(df_mapped$value))
        split <- nzchar(time_input)
        parsed <- tryCatch(
          suppressWarnings(add_cont_data_parse_file_datetime(
            df_mapped$datetime,
            if (split) raw[[time_input]],
            datetime_format = formats[["datetime"]],
            date_format = formats[["date"]],
            time_format = formats[["time"]]
          )),
          error = identity
        )
        if (inherits(parsed, "error")) {
          showNotification(
            paste(
              "Could not parse timestamps. Check the format entries.",
              conditionMessage(parsed)
            ),
            type = "error",
            duration = 10
          )
          return(NULL)
        }
        invalid <- setdiff(which(is.na(parsed)), missing_value_rows)
        if (length(invalid)) {
          showNotification(
            paste0(
              add_cont_data_target_label(target),
              " has missing or invalid timestamps in data row(s) ",
              paste(utils::head(invalid, 5L), collapse = ", "),
              if (length(invalid) > 5L) ", ...",
              ". Check the selected columns or specify Timestamp formats."
            ),
            type = "error",
            duration = 10
          )
          return(NULL)
        }
        if (split || nzchar(formats[["datetime"]])) {
          df_mapped$datetime <- parsed
        }

        for (class_name in c("grade", "approval", "qualifier")) {
          class_input <- if (multi_target) {
            input[[upload_mapping_input_id(class_name, tsid)]]
          } else {
            input[[paste0("upload_", class_name, "_col")]]
          }
          if (isTruthy(class_input) && class_input %in% names(raw)) {
            df_mapped[[class_name]] <- raw[[class_input]]
          }
        }

        dropped_missing_value <- source_rows_for_modal(raw, missing_value_rows)
        if (length(missing_value_rows) > 0) {
          df_mapped <- df_mapped[
            -missing_value_rows,
            ,
            drop = FALSE
          ]
        }

        jobs[[i]] <- list(
          timeseries_id = tsid,
          label = add_cont_data_target_label(target),
          data = df_mapped,
          dropped_missing_value = dropped_missing_value
        )
      }

      jobs
    }

    selected_class_cols <- reactive({
      cols <- c()
      if (isTRUE(multi_upload_active())) {
        targets <- selected_upload_timeseries_meta()
        for (target_id in targets$timeseries_id) {
          for (class_name in c("grade", "approval", "qualifier")) {
            if (
              isTruthy(input[[upload_mapping_input_id(class_name, target_id)]])
            ) {
              cols <- c(cols, class_name)
            }
          }
        }
      } else {
        if (isTruthy(input$upload_grade_col)) {
          cols <- c(cols, "grade")
        }
        if (isTruthy(input$upload_approval_col)) {
          cols <- c(cols, "approval")
        }
        if (isTruthy(input$upload_qualifier_col)) {
          cols <- c(cols, "qualifier")
        }
      }
      unique(cols)
    })

    observe({
      if (map_modal_state$step != "columns") {
        return()
      }

      target_id <- if (length(selected_class_cols()) > 0) {
        "next_mapping"
      } else {
        "confirm_mapping"
      }

      shinyjs::toggleState(target_id, condition = !is.null(upload_columns()))
    })

    observe({
      if (map_modal_state$step != "class_mapping") {
        return()
      }

      all_mapped <- TRUE
      for (class_name in names(map_modal_state$class_values)) {
        values <- map_modal_state$class_values[[class_name]]
        if (length(values) == 0) {
          next
        }
        for (i in seq_along(values)) {
          if (!isTruthy(input[[paste0("map_", class_name, "_", i)]])) {
            all_mapped <- FALSE
            break
          }
        }
      }

      if (all_mapped) {
        shinyjs::enable('confirm_mapping')
      } else {
        shinyjs::disable('confirm_mapping')
      }
    })

    output$map_col_inputs <- renderUI({
      raw <- upload_raw()
      validate(
        need(
          ncol(raw) >= 2,
          "Choose a header row with columns for timestamps and measurement values."
        ),
        need(
          nrow(raw) > 0,
          "There are no data rows below the selected header."
        )
      )

      uploaded_names <- names(raw)
      choices_optional <- stats::setNames(uploaded_names, uploaded_names)
      header_keys <- add_cont_data_header_key(uploaded_names)
      combined <- uploaded_names[header_keys %in% c("datetime", "timestamp")]
      date_col <- uploaded_names[header_keys == "date"]
      time_col <- uploaded_names[header_keys == "time"]
      datetime_default <- c(combined, date_col, time_col, uploaded_names)[[1]]
      time_default <- if (
        !length(combined) && length(date_col) && length(time_col)
      ) {
        time_col[[1]]
      } else {
        ""
      }
      value_candidates <- setdiff(
        uploaded_names,
        c(datetime_default, time_default)
      )
      time_choices <- c("None" = "", choices_optional)
      format_options <- if (!uploaded_file_is_logger()) {
        tags$details(
          tags$summary("Timestamp formats (optional)"),
          tags$p(
            "Leave blank to detect formats automatically. Numeric dates such as 05/06/2026 are read as month/day/year. Enter a format for day/month/year or any other layout."
          ),
          fluidRow(
            column(
              4,
              textInput(
                ns("upload_datetime_format"),
                "Combined datetime format",
                placeholder = "%d/%m/%Y %H:%M:%S"
              )
            ),
            column(
              4,
              textInput(
                ns("upload_date_format"),
                "Separate date format",
                placeholder = "%d/%m/%Y"
              )
            ),
            column(
              4,
              textInput(
                ns("upload_time_format"),
                "Separate time format",
                placeholder = "%I:%M:%S %p"
              )
            )
          )
        )
      }

      targets <- selected_upload_timeseries_meta()
      if (nrow(targets) > 1) {
        used_values <- character()
        mapping_rows <- lapply(seq_len(nrow(targets)), function(i) {
          target <- targets[i, , drop = FALSE]
          tsid <- as.integer(target$timeseries_id[[1]])
          value_default <- guess_value_col(target, used_values)
          if (!nzchar(value_default) && !nzchar(time_default)) {
            value_default <- c(setdiff(value_candidates, used_values), "")[[1]]
          }
          if (nzchar(value_default)) {
            used_values <<- c(used_values, value_default)
          }

          tags$tr(
            tags$td(add_cont_data_target_label(target)),
            tags$td(selectizeInput(
              ns(upload_mapping_input_id("datetime", tsid)),
              NULL,
              choices = uploaded_names,
              selected = datetime_default,
              width = "100%"
            )),
            tags$td(selectInput(
              ns(upload_mapping_input_id("time", tsid)),
              NULL,
              choices = time_choices,
              selected = time_default,
              selectize = FALSE,
              width = "100%"
            )),
            tags$td(selectizeInput(
              ns(upload_mapping_input_id("value", tsid)),
              NULL,
              choices = c("Select a column" = "", choices_optional),
              selected = value_default,
              width = "100%"
            )),
            tags$td(selectizeInput(
              ns(upload_mapping_input_id("grade", tsid)),
              NULL,
              choices = c("None" = "", choices_optional),
              selected = "",
              width = "100%"
            )),
            tags$td(selectizeInput(
              ns(upload_mapping_input_id("approval", tsid)),
              NULL,
              choices = c("None" = "", choices_optional),
              selected = "",
              width = "100%"
            )),
            tags$td(selectizeInput(
              ns(upload_mapping_input_id("qualifier", tsid)),
              NULL,
              choices = c("None" = "", choices_optional),
              selected = "",
              width = "100%"
            ))
          )
        })

        return(tagList(
          tags$div(
            class = "table-responsive",
            tags$table(
              class = "table table-sm table-striped align-middle",
              tags$thead(tags$tr(
                tags$th("Timeseries"),
                tags$th("Datetime or date"),
                tags$th("Time (if separate)"),
                tags$th("Value"),
                tags$th("Grade"),
                tags$th("Approval"),
                tags$th("Qualifier")
              )),
              tags$tbody(mapping_rows)
            )
          ),
          format_options
        ))
      }

      value_default <- pick_uploaded_col(
        c("value", "values", "measurement", "measured_value"),
        if (!nzchar(time_default)) {
          value_candidates[[1]]
        } else if (nrow(targets)) {
          guess_value_col(targets)
        } else {
          ""
        }
      )
      tagList(
        selectizeInput(
          ns('upload_datetime_col'),
          "Datetime or date column",
          choices = uploaded_names,
          selected = datetime_default
        ),
        selectInput(
          ns('upload_time_col'),
          "Time column (if separate)",
          choices = time_choices,
          selected = time_default,
          selectize = FALSE
        ),
        selectizeInput(
          ns('upload_value_col'),
          'Select the column for values:',
          choices = c("Select a column" = "", choices_optional),
          selected = value_default
        ),
        if (length(uploaded_names) > 2) {
          div(
            selectizeInput(
              ns('upload_grade_col'),
              'Optional: select the column for grades:',
              choices = c("None" = "", choices_optional),
              selected = ""
            ),
            selectizeInput(
              ns('upload_approval_col'),
              'Optional: select the column for approvals:',
              choices = c("None" = "", choices_optional),
              selected = ""
            ),
            selectizeInput(
              ns('upload_qualifier_col'),
              'Optional: select the column for qualifiers:',
              choices = c("None" = "", choices_optional),
              selected = ""
            )
          )
        },
        format_options
      )
    })

    output$raw_file_preview <- DT::renderDT({
      req(input$file)
      preview <- tryCatch(
        read_raw_file_preview(),
        shiny.silent.error = function(e) stop(e),
        error = identity
      )
      if (inherits(preview, "error")) {
        validate(paste(
          "Could not preview the uploaded file.",
          conditionMessage(preview)
        ))
      }
      validate(
        need(
          !is.null(preview) && nrow(preview) > 0,
          "No preview is available for this file."
        )
      )

      selected_row <- if (
        uploaded_file_is_logger() ||
          is.null(input$raw_start_row) ||
          is.na(input$raw_start_row) ||
          input$raw_start_row < 1
      ) {
        NA_integer_
      } else {
        as.integer(input$raw_start_row)
      }

      preview_table <- DT::datatable(
        preview,
        rownames = FALSE,
        class = "compact stripe",
        options = list(
          pageLength = 10,
          lengthMenu = c(5, 10, 25, 50, 100),
          scrollX = TRUE,
          autoWidth = TRUE
        )
      )

      if (!uploaded_file_is_logger() && "Line" %in% names(preview)) {
        preview_table <- preview_table |>
          DT::formatStyle(
            "Line",
            target = "row",
            backgroundColor = DT::styleEqual(selected_row, "#fff3cd"),
            fontWeight = DT::styleEqual(selected_row, "bold")
          )
      }

      preview_table
    })

    prepare_table_data <- function(df) {
      out <- df[, c("datetime", "value")]

      out$datetime <- if (inherits(out$datetime, "POSIXct")) {
        format(out$datetime, "%Y-%m-%d %H:%M:%S")
      } else {
        as.character(out$datetime)
      }

      out$value <- suppressWarnings(as.numeric(out$value))
      for (class_name in c("grade", "approval", "qualifier")) {
        out[[class_name]] <- if (class_name %in% names(df)) {
          as.character(df[[class_name]])
        } else {
          ""
        }
      }
      out
    }

    selected_offset_tz <- function(value, default = input$UTC_offset) {
      fallback <- normalize_input_timezone(
        default,
        default = format_utc_offset(0L)
      )
      normalize_input_timezone(value, default = fallback)
    }

    selected_offset_seconds <- function(value, default = input$UTC_offset) {
      parse_utc_offset_minutes(
        selected_offset_tz(value, default),
        default = "UTC+00:00"
      ) *
        60
    }

    class_offset_tz <- function(class_name) {
      selected_offset_tz(input[[paste0(class_name, "_utc_offset")]])
    }

    table_datetimes_to_utc <- function(x, tz_name = input$UTC_offset) {
      add_cont_data_datetimes_to_utc(
        x,
        selected_offset_seconds(tz_name, default = format_utc_offset(0L))
      )
    }

    parse_utc_datetime_value <- function(datetime_value) {
      if (is.null(datetime_value) || length(datetime_value) == 0) {
        return(empty_utc_datetime())
      }

      out <- tryCatch(
        suppressWarnings(coerce_utc_datetime(datetime_value)),
        error = function(e) empty_utc_datetime(length(datetime_value))
      )
      needs_parse <- is.na(out)
      if (any(needs_parse)) {
        parsed <- add_cont_data_parse_datetime(datetime_value[needs_parse])
        out[needs_parse] <- parsed
      }
      attr(out, "tzone") <- "UTC"
      out
    }

    scalar_utc_datetime_value <- function(datetime_value) {
      out <- parse_utc_datetime_value(datetime_value)
      if (!length(out) || is.na(out[1])) {
        return(empty_utc_datetime())
      }
      out[1]
    }

    input_datetime_has_timezone <- function(datetime_value) {
      if (is.null(datetime_value) || inherits(datetime_value, "POSIXct")) {
        return(TRUE)
      }
      if (is.list(datetime_value) && !is.null(datetime_value$tz)) {
        return(TRUE)
      }
      x <- trimws(as.character(datetime_value))
      any(grepl("(Z|UTC|GMT|[+-]\\d{2}:?\\d{2})$", x))
    }

    scalar_display_datetime_to_utc <- function(datetime_value, tz_name) {
      if (is.list(datetime_value) && !is.null(datetime_value$date)) {
        input_tz <- if (!is.null(datetime_value$tz)) {
          selected_offset_tz(datetime_value$tz[[1]], default = tz_name)
        } else {
          tz_name
        }
        out <- table_datetimes_to_utc(
          unlist(datetime_value$date, use.names = FALSE),
          input_tz
        )
        if (!length(out) || is.na(out[1])) {
          return(empty_utc_datetime())
        }
        return(out[1])
      }
      if (input_datetime_has_timezone(datetime_value)) {
        return(scalar_utc_datetime_value(datetime_value))
      }
      out <- table_datetimes_to_utc(datetime_value, tz_name)
      if (!length(out) || is.na(out[1])) {
        return(empty_utc_datetime())
      }
      out[1]
    }

    format_utc_datetimes_for_display <- function(datetime_value, tz_name) {
      utc_values <- parse_utc_datetime_value(datetime_value)
      out <- rep(NA_character_, length(utc_values))
      valid_idx <- !is.na(utc_values)
      if (any(valid_idx)) {
        display_values <- utc_values[valid_idx] +
          selected_offset_seconds(tz_name, default = format_utc_offset(0L))
        out[valid_idx] <- format(
          display_values,
          "%Y-%m-%d %H:%M:%S",
          tz = "UTC"
        )
      }
      out
    }

    uploaded_data_bounds <- function(tz_name = input$UTC_offset, df = data$df) {
      if (nrow(df) == 0 || !("datetime" %in% names(df))) {
        return(NULL)
      }

      utc_values <- table_datetimes_to_utc(df$datetime, input$UTC_offset)
      valid_values <- utc_values[!is.na(utc_values)]
      if (!length(valid_values)) {
        return(NULL)
      }

      tz_name <- selected_offset_tz(tz_name, default = input$UTC_offset)
      start_utc <- min(valid_values)
      end_utc <- max(valid_values)

      list(
        start_utc = start_utc,
        end_utc = end_utc,
        start_display = format_utc_datetimes_for_display(start_utc, tz_name),
        end_display = format_utc_datetimes_for_display(end_utc, tz_name),
        tz = tz_name
      )
    }

    active_preview_timeseries <- function() {
      if (!isTRUE(multi_upload_active())) {
        return(as.integer(timeseries()))
      }
      jobs <- upload_review_jobs()
      if (length(jobs) == 0) {
        return(as.integer(timeseries()))
      }
      selected <- input$preview_timeseries_tabset
      if (
        is.null(selected) || length(selected) == 0 || !nzchar(selected[[1]])
      ) {
        return(as.integer(jobs[[1]]$timeseries_id))
      }
      as.integer(sub("^timeseries_", "", selected[[1]]))
    }

    uploaded_data_bounds_summary_ui <- function(bounds) {
      if (is.null(bounds)) {
        return(tags$p(
          class = "text-muted small",
          "Uploaded data range unavailable until valid datetime rows exist."
        ))
      }

      tags$div(
        class = "text-muted small mb-2",
        tags$div(tags$strong("Uploaded data range")),
        tags$div(paste("Start:", bounds$start_display)),
        tags$div(paste("End:", bounds$end_display)),
        tags$div(paste("UTC offset:", bounds$tz)),
        if (!is.null(bounds$per_target)) {
          tags$div(
            style = "margin-top: 8px;",
            tags$div(
              tags$strong("Selected timeseries data ranges")
            ),
            tags$div(
              "These ranges reflect the current rows after any deletions."
            ),
            tags$table(
              class = "table table-sm table-bordered",
              style = "font-size: 12px; margin-top: 4px;",
              tags$thead(tags$tr(
                tags$th("Timeseries"),
                tags$th("Start"),
                tags$th("End")
              )),
              tags$tbody(lapply(seq_len(nrow(bounds$per_target)), function(i) {
                tags$tr(
                  tags$td(bounds$per_target$target[[i]]),
                  tags$td(bounds$per_target$start[[i]]),
                  tags$td(bounds$per_target$end[[i]])
                )
              }))
            )
          )
        }
      )
    }

    uploaded_data_bounds_ui <- function(class_name) {
      uploaded_data_bounds_summary_ui(class_modal_bounds(class_name))
    }

    observeEvent(input$UTC_offset, {
      master_tz <- selected_offset_tz(
        input$UTC_offset,
        default = format_utc_offset(0L)
      )

      # Keep staged values when the offset changes. It applies only to
      # timestamps without their own offset.
      for (input_id in c(
        "preview_utc_offset",
        "approval_utc_offset",
        "grade_utc_offset",
        "qualifier_utc_offset",
        "note_utc_offset"
      )) {
        updateSelectizeInput(session, input_id, selected = master_tz)
      }
    })

    observeEvent(
      input$approval_utc_offset,
      {
        update_class_modal_datetime_limits("approval")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$grade_utc_offset,
      {
        update_class_modal_datetime_limits("grade")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$qualifier_utc_offset,
      {
        update_class_modal_datetime_limits("qualifier")
      },
      ignoreInit = TRUE
    )

    empty_class_range_df <- function() {
      data.frame(
        code = character(),
        description = character(),
        start_datetime = character(),
        end_datetime = character(),
        stringsAsFactors = FALSE
      )
    }

    class_ranges <- reactiveValues(
      grade = empty_class_range_df(),
      approval = empty_class_range_df(),
      qualifier = empty_class_range_df()
    )

    target_class_ranges <- reactiveValues(
      grade = list(),
      approval = list(),
      qualifier = list()
    )

    empty_note_range_df <- function() {
      data.frame(
        note = character(),
        start_datetime = character(),
        end_datetime = character(),
        stringsAsFactors = FALSE
      )
    }

    note_ranges <- reactiveVal(empty_note_range_df())
    target_note_ranges <- reactiveVal(list())

    note_apply_all_default <- function() {
      ranges <- target_note_ranges()
      if (!length(ranges)) {
        return(TRUE)
      }
      !any(vapply(ranges, function(x) nrow(x) > 0L, logical(1)))
    }

    note_apply_all <- function() {
      !isTRUE(multi_upload_active()) ||
        checkbox_current_value(
          "note_apply_all_timeseries",
          note_apply_all_default()
        )
    }

    active_note_timeseries <- function() {
      if (!isTRUE(multi_upload_active())) {
        return(as.integer(timeseries()))
      }
      selected <- input$note_ranges_tabset
      if (
        is.null(selected) || length(selected) == 0L || !nzchar(selected[[1L]])
      ) {
        targets <- selected_upload_timeseries_meta()
        if (nrow(targets) == 0L) {
          return(as.integer(timeseries()))
        }
        return(as.integer(targets$timeseries_id[[1L]]))
      }
      as.integer(sub("^timeseries_", "", selected[[1L]]))
    }

    get_note_ranges <- function(timeseries_id = NULL) {
      if (note_apply_all() || is.null(timeseries_id)) {
        return(note_ranges())
      }
      ranges <- target_note_ranges()
      out <- ranges[[as.character(as.integer(timeseries_id))]]
      if (is.null(out)) {
        out <- empty_note_range_df()
      }
      out
    }

    set_note_ranges <- function(value, timeseries_id = NULL) {
      if (note_apply_all() || is.null(timeseries_id)) {
        note_ranges(value)
        return(invisible(NULL))
      }
      ranges <- target_note_ranges()
      ranges[[as.character(as.integer(timeseries_id))]] <- value
      target_note_ranges(ranges)
      invisible(NULL)
    }

    active_note_ranges <- function() {
      get_note_ranges(active_note_timeseries())
    }

    normalize_note_ranges <- function(ranges) {
      if (is.null(ranges) || nrow(ranges) == 0L) {
        return(empty_note_range_df())
      }
      out <- data.frame(
        note = trimws(as.character(ranges$note)),
        start_datetime = as.character(ranges$start_datetime),
        end_datetime = as.character(ranges$end_datetime),
        stringsAsFactors = FALSE
      )
      out <- out[
        order(
          out$start_datetime,
          out$end_datetime,
          out$note
        ),
        ,
        drop = FALSE
      ]
      row.names(out) <- NULL
      out
    }

    target_note_range_list <- function() {
      targets <- selected_upload_timeseries_meta()
      if (nrow(targets) == 0L) {
        return(list())
      }
      ranges <- target_note_ranges()
      stats::setNames(
        lapply(targets$timeseries_id, function(target_id) {
          out <- ranges[[as.character(as.integer(target_id))]]
          if (is.null(out)) empty_note_range_df() else out
        }),
        as.character(as.integer(targets$timeseries_id))
      )
    }

    target_note_ranges_disagree <- function() {
      ranges <- target_note_range_list()
      if (length(ranges) <= 1L) {
        return(FALSE)
      }
      first <- normalize_note_ranges(ranges[[1L]])
      any(vapply(
        ranges[-1L],
        function(x) !identical(first, normalize_note_ranges(x)),
        logical(1)
      ))
    }

    populate_target_notes_from_shared <- function() {
      targets <- selected_upload_timeseries_meta()
      shared <- note_ranges()
      ranges <- stats::setNames(
        lapply(targets$timeseries_id, function(x) shared),
        as.character(as.integer(targets$timeseries_id))
      )
      target_note_ranges(ranges)
      invisible(NULL)
    }

    promote_target_notes_to_shared <- function() {
      ranges <- target_note_range_list()
      note_ranges(if (length(ranges)) ranges[[1L]] else empty_note_range_df())
      invisible(NULL)
    }

    clear_note_ranges_for_all_targets <- function() {
      targets <- selected_upload_timeseries_meta()
      ranges <- stats::setNames(
        lapply(targets$timeseries_id, function(x) empty_note_range_df()),
        as.character(as.integer(targets$timeseries_id))
      )
      target_note_ranges(ranges)
      note_ranges(empty_note_range_df())
      invisible(NULL)
    }

    class_apply_all <- function(class_name) {
      !isTRUE(multi_upload_active()) ||
        checkbox_current_value(
          class_apply_all_input_id(class_name),
          class_apply_all_default(class_name)
        )
    }

    class_apply_all_default <- function(class_name) {
      ranges <- target_class_ranges[[class_name]]
      if (!length(ranges)) {
        return(TRUE)
      }
      !any(vapply(ranges, function(x) nrow(x) > 0, logical(1)))
    }

    active_class_timeseries <- function(class_name) {
      if (!isTRUE(multi_upload_active())) {
        return(as.integer(timeseries()))
      }
      selected <- input[[class_ranges_tabset_id(class_name)]]
      if (
        is.null(selected) || length(selected) == 0 || !nzchar(selected[[1]])
      ) {
        targets <- selected_upload_timeseries_meta()
        if (nrow(targets) == 0) {
          return(as.integer(timeseries()))
        }
        return(as.integer(targets$timeseries_id[[1]]))
      }
      as.integer(sub("^timeseries_", "", selected[[1]]))
    }

    get_class_ranges <- function(class_name, timeseries_id = NULL) {
      if (class_apply_all(class_name) || is.null(timeseries_id)) {
        return(class_ranges[[class_name]])
      }
      ranges <- target_class_ranges[[class_name]]
      out <- ranges[[as.character(as.integer(timeseries_id))]]
      if (is.null(out)) {
        out <- empty_class_range_df()
      }
      out
    }

    set_class_ranges <- function(class_name, value, timeseries_id = NULL) {
      if (class_apply_all(class_name) || is.null(timeseries_id)) {
        class_ranges[[class_name]] <- value
        return(invisible(NULL))
      }
      ranges <- target_class_ranges[[class_name]]
      ranges[[as.character(as.integer(timeseries_id))]] <- value
      target_class_ranges[[class_name]] <- ranges
      invisible(NULL)
    }

    active_class_ranges <- function(class_name) {
      get_class_ranges(class_name, active_class_timeseries(class_name))
    }

    ensure_class_cols <- function() {
      for (nm in c("grade", "approval", "qualifier")) {
        if (!(nm %in% names(data$df))) {
          data$df[[nm]] <- ""
        }
      }
    }

    code_to_desc <- function(class_name, code) {
      types <- class_type_choices()[[class_name]]
      idx <- match(as.character(code), as.character(types$code))
      ifelse(is.na(idx), "", as.character(types$description[idx]))
    }

    ranges_from_table_classes <- function(df, class_name) {
      if (!(class_name %in% names(df)) || nrow(df) == 0) {
        return(class_ranges[[class_name]][0, , drop = FALSE])
      }
      dt <- table_datetimes_to_utc(df$datetime, input$UTC_offset)
      out <- add_cont_data_class_runs(dt, df[[class_name]])
      out$description <- as.character(code_to_desc(class_name, out$code))
      out[, c("code", "description", "start_datetime", "end_datetime")]
    }

    normalize_class_ranges <- function(df) {
      if (is.null(df) || nrow(df) == 0) {
        return(data.frame(
          code = character(),
          start_datetime = character(),
          end_datetime = character(),
          stringsAsFactors = FALSE
        ))
      }
      out <- data.frame(
        code = as.character(df$code),
        start_datetime = as.character(df$start_datetime),
        end_datetime = as.character(df$end_datetime),
        stringsAsFactors = FALSE
      )
      out <- out[order(out$start_datetime, out$end_datetime, out$code), ]
      row.names(out) <- NULL
      out
    }

    class_ranges_identical <- function(a, b) {
      identical(normalize_class_ranges(a), normalize_class_ranges(b))
    }

    stored_or_data_target_class_ranges <- function(class_name, timeseries_id) {
      ranges <- target_class_ranges[[class_name]][[
        as.character(as.integer(timeseries_id))
      ]]
      job <- upload_review_job(timeseries_id)
      if (
        !is.null(job) &&
          class_name %in% names(job$data) &&
          (is.null(ranges) || nrow(ranges) == 0)
      ) {
        ranges <- ranges_from_table_classes(job$data, class_name)
      }
      if (is.null(ranges)) {
        ranges <- empty_class_range_df()
      }
      ranges
    }

    target_class_range_list <- function(class_name) {
      targets <- selected_upload_timeseries_meta()
      if (nrow(targets) == 0) {
        return(list())
      }
      stats::setNames(
        lapply(
          targets$timeseries_id,
          function(target_id) {
            stored_or_data_target_class_ranges(class_name, target_id)
          }
        ),
        as.character(as.integer(targets$timeseries_id))
      )
    }

    target_class_ranges_disagree <- function(class_name) {
      ranges <- target_class_range_list(class_name)
      if (length(ranges) <= 1) {
        return(FALSE)
      }
      first <- ranges[[1]]
      any(vapply(
        ranges[-1],
        function(x) !class_ranges_identical(first, x),
        logical(1)
      ))
    }

    promote_target_ranges_to_shared <- function(class_name) {
      ranges <- target_class_range_list(class_name)
      if (length(ranges) == 0) {
        class_ranges[[class_name]] <- empty_class_range_df()
        return(invisible(NULL))
      }
      common_ranges <- ranges[[1]]
      common_ranges$description <- code_to_desc(class_name, common_ranges$code)
      class_ranges[[class_name]] <- common_ranges
      invisible(NULL)
    }

    populate_target_ranges_from_table_data <- function(class_name) {
      jobs <- upload_review_jobs()
      ranges <- target_class_ranges[[class_name]]
      for (job in jobs) {
        target_id <- as.character(as.integer(job$timeseries_id))
        ranges[[target_id]] <- ranges_from_table_classes(job$data, class_name)
      }
      target_class_ranges[[class_name]] <- ranges
      invisible(NULL)
    }

    clear_class_ranges_for_all_targets <- function(class_name) {
      targets <- selected_upload_timeseries_meta()
      ranges <- list()
      for (target_id in targets$timeseries_id) {
        ranges[[as.character(as.integer(target_id))]] <- empty_class_range_df()
      }
      target_class_ranges[[class_name]] <- ranges
      class_ranges[[class_name]] <- empty_class_range_df()
      invisible(NULL)
    }

    validate_ranges <- function(df, class_name) {
      if (nrow(df) == 0) {
        return(character())
      }
      sdt <- parse_utc_datetime_value(df$start_datetime)
      edt <- parse_utc_datetime_value(df$end_datetime)
      msgs <- character()
      bad <- which(is.na(sdt) | is.na(edt) | edt < sdt)
      if (length(bad) > 0) {
        msgs <- c(
          msgs,
          sprintf(
            "Invalid start/end datetime row(s): %s.",
            paste(bad, collapse = ", ")
          )
        )
      }
      valid <- which(!(is.na(sdt) | is.na(edt) | edt < sdt))
      if (length(valid) > 1 && class_name %in% c("grade", "approval")) {
        o <- order(sdt[valid], edt[valid])
        v <- valid[o]
        for (i in seq_along(v)[-1]) {
          if (sdt[v[i]] <= edt[v[i - 1]]) {
            msgs <- c(
              msgs,
              sprintf(
                "Overlapping or touching %s ranges in rows %s and %s.",
                class_name,
                v[i - 1],
                v[i]
              )
            )
          }
        }
      }
      unique(msgs)
    }

    class_range_validation_messages <- function(class_name) {
      if (class_apply_all(class_name) || !isTRUE(multi_upload_active())) {
        return(validate_ranges(class_ranges[[class_name]], class_name))
      }
      targets <- selected_upload_timeseries_meta()
      msgs <- character()
      for (i in seq_len(nrow(targets))) {
        target_id <- as.integer(targets$timeseries_id[[i]])
        target_msgs <- validate_ranges(
          get_class_ranges(class_name, target_id),
          class_name
        )
        if (length(target_msgs) > 0) {
          msgs <- c(
            msgs,
            paste0(
              add_cont_data_target_label(targets[i, , drop = FALSE]),
              ": ",
              paste(target_msgs, collapse = " ")
            )
          )
        }
      }
      msgs
    }

    note_offset_tz <- function() {
      selected_offset_tz(input$note_utc_offset)
    }

    note_bounds_for_target <- function(timeseries_id) {
      uploaded_data_bounds(
        note_offset_tz(),
        active_job_data(timeseries_id)
      )
    }

    note_modal_bounds <- function() {
      if (!isTRUE(multi_upload_active()) || !note_apply_all()) {
        return(note_bounds_for_target(active_note_timeseries()))
      }

      jobs <- upload_review_jobs()
      if (length(jobs) == 0L) {
        return(NULL)
      }
      target_rows <- lapply(jobs, function(job) {
        bounds <- uploaded_data_bounds(note_offset_tz(), job$data)
        if (is.null(bounds)) {
          return(data.frame(
            target = job$label,
            start = "No valid datetimes",
            end = "No valid datetimes",
            start_utc = NA_real_,
            end_utc = NA_real_,
            stringsAsFactors = FALSE
          ))
        }
        data.frame(
          target = job$label,
          start = bounds$start_display,
          end = bounds$end_display,
          start_utc = as.numeric(bounds$start_utc),
          end_utc = as.numeric(bounds$end_utc),
          stringsAsFactors = FALSE
        )
      })
      per_target <- do.call(rbind, target_rows)
      valid <- !is.na(per_target$start_utc) & !is.na(per_target$end_utc)
      if (!any(valid)) {
        return(NULL)
      }

      start_utc <- as.POSIXct(
        max(per_target$start_utc[valid], na.rm = TRUE),
        origin = "1970-01-01",
        tz = "UTC"
      )
      end_utc <- as.POSIXct(
        min(per_target$end_utc[valid], na.rm = TRUE),
        origin = "1970-01-01",
        tz = "UTC"
      )
      if (start_utc > end_utc) {
        return(NULL)
      }
      list(
        start_utc = start_utc,
        end_utc = end_utc,
        start_display = format_utc_datetimes_for_display(
          start_utc,
          note_offset_tz()
        ),
        end_display = format_utc_datetimes_for_display(
          end_utc,
          note_offset_tz()
        ),
        tz = note_offset_tz(),
        per_target = per_target[, c("target", "start", "end"), drop = FALSE]
      )
    }

    validate_note_range_set <- function(ranges, bounds) {
      if (is.null(ranges) || nrow(ranges) == 0L) {
        return(character())
      }
      prepared <- tryCatch(
        add_cont_data_prepare_notes(ranges),
        error = function(e) e
      )
      if (inherits(prepared, "error")) {
        return(conditionMessage(prepared))
      }
      if (is.null(bounds)) {
        return("Uploaded data range is unavailable for these notes.")
      }
      outside <- which(
        prepared$start_dt < bounds$start_utc |
          prepared$end_dt > bounds$end_utc
      )
      if (length(outside) > 0L) {
        return(sprintf(
          "Note range row(s) %s must stay within the uploaded data range.",
          paste(outside, collapse = ", ")
        ))
      }
      character()
    }

    note_range_validation_messages <- function() {
      if (note_apply_all() || !isTRUE(multi_upload_active())) {
        return(validate_note_range_set(note_ranges(), note_modal_bounds()))
      }
      targets <- selected_upload_timeseries_meta()
      msgs <- character()
      for (i in seq_len(nrow(targets))) {
        target_id <- as.integer(targets$timeseries_id[[i]])
        target_msgs <- validate_note_range_set(
          get_note_ranges(target_id),
          note_bounds_for_target(target_id)
        )
        if (length(target_msgs) > 0L) {
          msgs <- c(
            msgs,
            paste0(
              add_cont_data_target_label(targets[i, , drop = FALSE]),
              ": ",
              paste(target_msgs, collapse = " ")
            )
          )
        }
      }
      msgs
    }

    ranges_valid <- reactive({
      vapply(
        c("grade", "approval", "qualifier"),
        function(nm) {
          length(class_range_validation_messages(nm)) == 0
        },
        logical(1)
      )
    })

    notes_valid <- reactive({
      length(note_range_validation_messages()) == 0L
    })

    observe({
      if (!can_insert) {
        shinyjs::disable("upload")
        shinyjs::disable("upload_overwrite_all")
        shinyjs::disable("upload_overwrite_some")
        return()
      }
      if (!isTRUE(selected_timeseries_is_basic())) {
        shinyjs::disable("upload")
        shinyjs::disable("upload_overwrite_all")
        shinyjs::disable("upload_overwrite_some")
        return()
      }
      if (all(ranges_valid()) && notes_valid()) {
        shinyjs::enable("upload")
        shinyjs::enable("upload_overwrite_all")
        shinyjs::enable("upload_overwrite_some")
      } else {
        shinyjs::disable("upload")
        shinyjs::disable("upload_overwrite_all")
        shinyjs::disable("upload_overwrite_some")
      }
    })

    output$grade_ranges_warning <- renderUI({
      msgs <- class_range_validation_messages("grade")
      if (length(msgs) == 0) {
        return(NULL)
      }
      div(style = "color:#b30000;", paste(msgs, collapse = " "))
    })
    output$approval_ranges_warning <- renderUI({
      msgs <- class_range_validation_messages("approval")
      if (length(msgs) == 0) {
        return(NULL)
      }
      div(style = "color:#b30000;", paste(msgs, collapse = " "))
    })
    output$qualifier_ranges_warning <- renderUI({
      msgs <- class_range_validation_messages("qualifier")
      if (length(msgs) == 0) {
        return(NULL)
      }
      div(style = "color:#b30000;", paste(msgs, collapse = " "))
    })
    output$note_ranges_warning <- renderUI({
      msgs <- note_range_validation_messages()
      if (length(msgs) == 0L) {
        return(NULL)
      }
      div(style = "color:#b30000;", paste(msgs, collapse = " "))
    })

    apply_class_ranges_to_df <- function(df, ranges_by_class) {
      if (nrow(df) == 0) {
        return(df)
      }
      new_df <- df
      for (nm in c("grade", "approval", "qualifier")) {
        if (!(nm %in% names(new_df))) {
          new_df[[nm]] <- ""
        }
      }
      dt <- table_datetimes_to_utc(new_df$datetime, input$UTC_offset)
      if (!any(!is.na(dt))) {
        return(new_df)
      }
      for (nm in c("grade", "approval", "qualifier")) {
        new_df[[nm]] <- ""
        rr <- ranges_by_class[[nm]]
        if (nrow(rr) == 0) {
          next
        }
        sdt <- parse_utc_datetime_value(rr$start_datetime)
        edt <- parse_utc_datetime_value(rr$end_datetime)
        for (i in seq_len(nrow(rr))) {
          if (is.na(sdt[i]) || is.na(edt[i])) {
            next
          }
          idx <- which(!is.na(dt) & dt >= sdt[i] & dt <= edt[i])
          if (length(idx) == 0) {
            next
          }
          if (nm == "qualifier") {
            existing <- trimws(as.character(new_df[[nm]][idx]))
            new_df[[nm]][idx] <- ifelse(
              nzchar(existing),
              paste0(existing, ";", rr$code[i]),
              rr$code[i]
            )
          } else {
            new_df[[nm]][idx] <- rr$code[i]
          }
        }
      }
      new_df
    }

    class_ranges_for_target <- function(timeseries_id) {
      list(
        grade = get_class_ranges("grade", timeseries_id),
        approval = get_class_ranges("approval", timeseries_id),
        qualifier = get_class_ranges("qualifier", timeseries_id)
      )
    }

    sync_table_classes_from_ranges <- function() {
      jobs <- upload_review_jobs()
      if (length(jobs) == 0) {
        if (nrow(data$df) == 0) {
          return()
        }
        new_df <- apply_class_ranges_to_df(
          data$df,
          class_ranges_for_target(timeseries())
        )
        if (!isTRUE(all.equal(data$df, new_df, check.attributes = FALSE))) {
          data$df <- new_df
          refresh_data_table()
        }
        return()
      }

      for (job in jobs) {
        target_id <- as.integer(job$timeseries_id)
        new_df <- apply_class_ranges_to_df(
          job$data,
          class_ranges_for_target(target_id)
        )
        set_upload_job_data(target_id, new_df)
      }
    }

    range_table <- function(class_name, timeseries_id = NULL) {
      out <- get_class_ranges(class_name, timeseries_id)
      out$description <- code_to_desc(class_name, out$code)
      if (nrow(out) > 0) {
        tz_name <- class_offset_tz(class_name)
        out$start_datetime <- format_utc_datetimes_for_display(
          out$start_datetime,
          tz_name
        )
        out$end_datetime <- format_utc_datetimes_for_display(
          out$end_datetime,
          tz_name
        )
      }
      out
    }

    render_range_table <- function(class_name, timeseries_id = NULL) {
      DT::datatable(
        range_table(class_name, timeseries_id),
        selection = "single",
        rownames = FALSE,
        options = list(scrollX = TRUE)
      )
    }

    output$grade_ranges_table <- DT::renderDT(
      {
        render_range_table("grade")
      },
      server = FALSE
    )
    output$approval_ranges_table <- DT::renderDT(
      {
        render_range_table("approval")
      },
      server = FALSE
    )
    output$qualifier_ranges_table <- DT::renderDT(
      {
        render_range_table("qualifier")
      },
      server = FALSE
    )

    suppress_class_apply_all_observer <- reactiveValues(
      grade = FALSE,
      approval = FALSE,
      qualifier = FALSE
    )

    show_apply_all_reset_modal <- function(class_name) {
      label <- tools::toTitleCase(class_name)
      showModal(modalDialog(
        title = paste("Apply", class_name, "to all timeseries?"),
        tags$p(
          paste(
            label,
            "ranges are not currently the same for every selected timeseries."
          )
        ),
        tags$p(
          paste(
            "Switching to 'Apply to all timeseries' will erase the already",
            "applied",
            paste0(class_name, "s"),
            "for all selected timeseries."
          )
        ),
        easyClose = TRUE,
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            ns(paste0("confirm_apply_all_", class_name)),
            paste("Erase", paste0(class_name, "s"), "and apply to all"),
            class = "btn-danger"
          )
        )
      ))
    }

    for (nm in c("grade", "approval", "qualifier")) {
      local({
        class_name <- nm
        output[[paste0(class_name, "_apply_all_ui")]] <- renderUI({
          if (!isTRUE(multi_upload_active())) {
            return(NULL)
          }
          checkboxInput(
            ns(class_apply_all_input_id(class_name)),
            "Apply to all timeseries",
            value = checkbox_current_value(
              class_apply_all_input_id(class_name),
              class_apply_all_default(class_name)
            )
          )
        })

        output[[paste0(class_name, "_ranges_ui")]] <- renderUI({
          targets <- selected_upload_timeseries_meta()
          if (!isTRUE(multi_upload_active()) || nrow(targets) <= 1) {
            return(DT::DTOutput(ns(paste0(class_name, "_ranges_table"))))
          }
          if (class_apply_all(class_name)) {
            return(tagList(
              tags$p(
                class = "text-muted small",
                paste(
                  tools::toTitleCase(class_name),
                  "ranges will be applied to every selected upload target."
                )
              ),
              DT::DTOutput(ns(paste0(class_name, "_ranges_table")))
            ))
          }
          tabs <- lapply(seq_len(nrow(targets)), function(i) {
            target <- targets[i, , drop = FALSE]
            target_id <- as.integer(target$timeseries_id[[1]])
            tabPanel(
              title = add_cont_data_target_label(target),
              value = paste0("timeseries_", target_id),
              DT::DTOutput(ns(class_range_output_id(class_name, target_id)))
            )
          })
          do.call(
            tabsetPanel,
            c(list(id = ns(class_ranges_tabset_id(class_name))), tabs)
          )
        })
        observeEvent(
          input[[class_apply_all_input_id(class_name)]],
          {
            if (isTRUE(suppress_class_apply_all_observer[[class_name]])) {
              suppress_class_apply_all_observer[[class_name]] <- FALSE
              sync_table_classes_from_ranges()
              update_class_modal_datetime_limits(class_name)
              return()
            }

            apply_all <- isTRUE(input[[class_apply_all_input_id(class_name)]])
            if (isTRUE(apply_all)) {
              if (target_class_ranges_disagree(class_name)) {
                updateCheckboxInput(
                  session,
                  class_apply_all_input_id(class_name),
                  value = FALSE
                )
                show_apply_all_reset_modal(class_name)
                return()
              }
              promote_target_ranges_to_shared(class_name)
            } else {
              populate_target_ranges_from_table_data(class_name)
            }

            sync_table_classes_from_ranges()
            update_class_modal_datetime_limits(class_name)
          },
          ignoreInit = TRUE
        )

        observeEvent(
          input[[paste0("confirm_apply_all_", class_name)]],
          {
            removeModal()
            clear_class_ranges_for_all_targets(class_name)
            sync_table_classes_from_ranges()
            suppress_class_apply_all_observer[[class_name]] <- TRUE
            updateCheckboxInput(
              session,
              class_apply_all_input_id(class_name),
              value = TRUE
            )
          },
          ignoreInit = TRUE
        )
      })
    }

    observe({
      targets <- selected_upload_timeseries_meta()
      if (nrow(targets) == 0) {
        return()
      }
      for (class_name in c("grade", "approval", "qualifier")) {
        for (target_id in targets$timeseries_id) {
          local({
            class_name_local <- class_name
            target_id_local <- as.integer(target_id)
            output_id <- class_range_output_id(
              class_name_local,
              target_id_local
            )
            output[[output_id]] <- DT::renderDT(
              {
                render_range_table(class_name_local, target_id_local)
              },
              server = FALSE
            )
          })
        }
      }
    })

    class_modal_bounds <- function(class_name) {
      tz_name <- class_offset_tz(class_name)
      if (!isTRUE(multi_upload_active()) || !class_apply_all(class_name)) {
        return(uploaded_data_bounds(
          tz_name,
          active_job_data(active_class_timeseries(class_name))
        ))
      }

      jobs <- upload_review_jobs()
      if (length(jobs) == 0) {
        return(NULL)
      }

      target_rows <- lapply(jobs, function(job) {
        bounds <- uploaded_data_bounds(tz_name, job$data)
        if (is.null(bounds)) {
          return(data.frame(
            target = job$label,
            start = "No valid datetimes",
            end = "No valid datetimes",
            start_utc = NA_real_,
            end_utc = NA_real_,
            stringsAsFactors = FALSE
          ))
        }
        data.frame(
          target = job$label,
          start = bounds$start_display,
          end = bounds$end_display,
          start_utc = as.numeric(bounds$start_utc),
          end_utc = as.numeric(bounds$end_utc),
          stringsAsFactors = FALSE
        )
      })
      per_target <- do.call(rbind, target_rows)
      valid <- !is.na(per_target$start_utc) & !is.na(per_target$end_utc)
      if (!any(valid)) {
        return(NULL)
      }

      tz_name <- selected_offset_tz(tz_name, default = input$UTC_offset)
      start_utc <- as.POSIXct(
        min(per_target$start_utc[valid], na.rm = TRUE),
        origin = "1970-01-01",
        tz = "UTC"
      )
      end_utc <- as.POSIXct(
        max(per_target$end_utc[valid], na.rm = TRUE),
        origin = "1970-01-01",
        tz = "UTC"
      )

      list(
        start_utc = start_utc,
        end_utc = end_utc,
        start_display = format_utc_datetimes_for_display(start_utc, tz_name),
        end_display = format_utc_datetimes_for_display(end_utc, tz_name),
        tz = tz_name,
        per_target = per_target[, c("target", "start", "end"), drop = FALSE]
      )
    }

    class_modal_date_options <- function(bounds) {
      if (is.null(bounds)) {
        return(list())
      }
      list(
        minDate = bounds$start_utc,
        maxDate = bounds$end_utc
      )
    }

    class_modal_datetime_value <- function(class_name, input_id) {
      scalar_display_datetime_to_utc(
        input[[input_id]],
        class_offset_tz(class_name)
      )
    }

    update_class_modal_datetime_limits <- function(class_name) {
      bounds <- class_modal_bounds(class_name)
      if (is.null(bounds)) {
        return(invisible(NULL))
      }

      update_one <- function(input_id, fallback) {
        current_value <- class_modal_datetime_value(class_name, input_id)
        if (is.na(current_value)) {
          current_value <- fallback
        }
        current_value <- min(
          max(current_value, bounds$start_utc),
          bounds$end_utc
        )
        shinyWidgets::updateAirDateInput(
          session,
          inputId = input_id,
          value = current_value,
          tz = air_datetime_widget_timezone(bounds$tz),
          options = class_modal_date_options(bounds)
        )
      }

      update_one(paste0(class_name, "_modal_start"), bounds$start_utc)
      update_one(paste0(class_name, "_modal_end"), bounds$end_utc)
      invisible(NULL)
    }

    range_inside_data_bounds <- function(st, en, bounds) {
      if (is.null(bounds)) {
        return(FALSE)
      }
      !is.na(st) &&
        !is.na(en) &&
        st >= bounds$start_utc &&
        en <= bounds$end_utc
    }

    open_range_modal <- function(
      class_name,
      mode = c("add", "edit"),
      row_idx = NULL
    ) {
      mode <- match.arg(mode)
      rows <- active_class_ranges(class_name)
      edit_row <- if (
        mode == "edit" && !is.null(row_idx) && nrow(rows) >= row_idx
      ) {
        rows[row_idx, ]
      } else {
        data.frame(code = "", start_datetime = "", end_datetime = "")
      }
      bounds <- class_modal_bounds(class_name)
      start_value <- if (nzchar(edit_row$start_datetime)) {
        scalar_utc_datetime_value(edit_row$start_datetime)
      } else if (!is.null(bounds)) {
        bounds$start_utc
      } else {
        NULL
      }
      end_value <- if (nzchar(edit_row$end_datetime)) {
        scalar_utc_datetime_value(edit_row$end_datetime)
      } else if (!is.null(bounds)) {
        bounds$end_utc
      } else {
        NULL
      }
      types <- class_type_choices()[[class_name]]
      showModal(modalDialog(
        title = paste(
          ifelse(mode == "add", "Add", "Edit"),
          class_name,
          "range"
        ),
        selectizeInput(
          ns(paste0(class_name, "_modal_code")),
          "Level",
          choices = stats::setNames(
            types$code,
            paste0(types$code, ": ", types$description)
          ),
          selected = edit_row$code,
          multiple = FALSE
        ),
        shinyWidgets::airDatepickerInput(
          ns(paste0(class_name, "_modal_start")),
          "Start datetime",
          value = start_value,
          range = FALSE,
          multiple = FALSE,
          timepicker = TRUE,
          update_on = "change",
          tz = air_datetime_widget_timezone(isolate(class_offset_tz(
            class_name
          ))),
          minDate = if (!is.null(bounds)) bounds$start_utc else NULL,
          maxDate = if (!is.null(bounds)) bounds$end_utc else NULL,
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        shinyWidgets::airDatepickerInput(
          ns(paste0(class_name, "_modal_end")),
          "End datetime",
          value = end_value,
          range = FALSE,
          multiple = FALSE,
          timepicker = TRUE,
          update_on = "change",
          tz = air_datetime_widget_timezone(isolate(class_offset_tz(
            class_name
          ))),
          minDate = if (!is.null(bounds)) bounds$start_utc else NULL,
          maxDate = if (!is.null(bounds)) bounds$end_utc else NULL,
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        uploaded_data_bounds_ui(class_name),
        tags$div(
          class = "d-flex gap-2 flex-wrap mb-3",
          actionButton(
            ns(paste0(class_name, "_modal_use_data_start")),
            "Use data start"
          ),
          actionButton(
            ns(paste0(class_name, "_modal_use_data_end")),
            "Use data end"
          )
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns(paste0("save_", class_name, "_modal")), "Save")
        )
      ))
      session$userData[[paste0("edit_", class_name, "_row")]] <- row_idx
    }

    for (nm in c("grade", "approval", "qualifier")) {
      local({
        class_name <- nm
        observeEvent(input[[paste0("add_", class_name, "_range")]], {
          open_range_modal(class_name, "add")
        })
        observeEvent(input[[paste0("edit_", class_name, "_range")]], {
          target_id <- active_class_timeseries(class_name)
          table_id <- if (
            isTRUE(multi_upload_active()) && !class_apply_all(class_name)
          ) {
            class_range_output_id(class_name, target_id)
          } else {
            paste0(class_name, "_ranges_table")
          }
          idx <- input[[paste0(table_id, "_rows_selected")]]
          req(length(idx) == 1)
          open_range_modal(class_name, "edit", idx[[1]])
        })
        observeEvent(input[[paste0("delete_", class_name, "_range")]], {
          target_id <- active_class_timeseries(class_name)
          table_id <- if (
            isTRUE(multi_upload_active()) && !class_apply_all(class_name)
          ) {
            class_range_output_id(class_name, target_id)
          } else {
            paste0(class_name, "_ranges_table")
          }
          idx <- input[[paste0(table_id, "_rows_selected")]]
          req(length(idx) == 1)
          rows <- active_class_ranges(class_name)
          set_class_ranges(
            class_name,
            rows[
              -idx[[1]],
              ,
              drop = FALSE
            ],
            target_id
          )
          sync_table_classes_from_ranges()
        })
        observeEvent(input[[paste0(class_name, "_modal_use_data_start")]], {
          bounds <- class_modal_bounds(class_name)
          if (is.null(bounds)) {
            return()
          }
          shinyWidgets::updateAirDateInput(
            session,
            inputId = paste0(class_name, "_modal_start"),
            value = bounds$start_utc,
            tz = air_datetime_widget_timezone(bounds$tz),
            options = class_modal_date_options(bounds)
          )
        })
        observeEvent(input[[paste0(class_name, "_modal_use_data_end")]], {
          bounds <- class_modal_bounds(class_name)
          if (is.null(bounds)) {
            return()
          }
          shinyWidgets::updateAirDateInput(
            session,
            inputId = paste0(class_name, "_modal_end"),
            value = bounds$end_utc,
            tz = air_datetime_widget_timezone(bounds$tz),
            options = class_modal_date_options(bounds)
          )
        })
        observeEvent(input[[paste0("save_", class_name, "_modal")]], {
          code <- as.character(input[[paste0(class_name, "_modal_code")]])
          st_value <- class_modal_datetime_value(
            class_name,
            paste0(class_name, "_modal_start")
          )
          en_value <- class_modal_datetime_value(
            class_name,
            paste0(class_name, "_modal_end")
          )
          bounds <- class_modal_bounds(class_name)

          if (
            is.na(st_value) ||
              is.na(en_value) ||
              en_value < st_value
          ) {
            showNotification(
              paste("Invalid", class_name, "start/end datetime."),
              type = "error",
              duration = 8
            )
            return()
          }

          if (!range_inside_data_bounds(st_value, en_value, bounds)) {
            showNotification(
              paste(
                "The",
                class_name,
                "range must stay within the uploaded/entered data range."
              ),
              type = "error",
              duration = 8
            )
            return()
          }

          st <- if (length(st_value) && !is.na(st_value[[1]])) {
            format(st_value[[1]], "%Y-%m-%d %H:%M:%S", tz = "UTC")
          } else {
            ""
          }
          en <- if (length(en_value) && !is.na(en_value[[1]])) {
            format(en_value[[1]], "%Y-%m-%d %H:%M:%S", tz = "UTC")
          } else {
            ""
          }
          new_row <- data.frame(
            code = code,
            description = code_to_desc(class_name, code),
            start_datetime = st,
            end_datetime = en,
            stringsAsFactors = FALSE
          )
          target_id <- active_class_timeseries(class_name)
          rows <- active_class_ranges(class_name)
          edit_idx <- session$userData[[paste0("edit_", class_name, "_row")]]
          if (
            !is.null(edit_idx) && !is.na(edit_idx) && nrow(rows) >= edit_idx
          ) {
            rows[edit_idx, ] <- new_row
          } else {
            rows <- rbind(rows, new_row)
          }

          range_msgs <- validate_ranges(rows, class_name)
          if (length(range_msgs) > 0) {
            showNotification(
              paste(range_msgs, collapse = " "),
              type = "error",
              duration = 10
            )
            return()
          }

          set_class_ranges(class_name, rows, target_id)
          removeModal()
          sync_table_classes_from_ranges()
        })
      })
    }

    note_range_table <- function(timeseries_id = NULL) {
      out <- data.table::copy(get_note_ranges(timeseries_id))
      if (nrow(out) > 0L) {
        out$start_datetime <- format_utc_datetimes_for_display(
          out$start_datetime,
          note_offset_tz()
        )
        out$end_datetime <- format_utc_datetimes_for_display(
          out$end_datetime,
          note_offset_tz()
        )
      }
      names(out) <- c("Note", "Start datetime", "End datetime")
      out
    }

    render_note_range_table <- function(timeseries_id = NULL) {
      DT::datatable(
        note_range_table(timeseries_id),
        selection = "single",
        rownames = FALSE,
        options = list(scrollX = TRUE)
      )
    }

    output$note_ranges_table <- DT::renderDT(
      {
        render_note_range_table()
      },
      server = FALSE
    )

    output$note_apply_all_ui <- renderUI({
      if (!isTRUE(multi_upload_active())) {
        return(NULL)
      }
      checkboxInput(
        ns("note_apply_all_timeseries"),
        "Apply to all timeseries",
        value = checkbox_current_value(
          "note_apply_all_timeseries",
          note_apply_all_default()
        )
      )
    })

    output$note_ranges_ui <- renderUI({
      targets <- selected_upload_timeseries_meta()
      if (!isTRUE(multi_upload_active()) || nrow(targets) <= 1L) {
        return(DT::DTOutput(ns("note_ranges_table")))
      }
      if (note_apply_all()) {
        return(tagList(
          tags$p(
            class = "text-muted small",
            "Note ranges will be applied to every selected upload target."
          ),
          DT::DTOutput(ns("note_ranges_table"))
        ))
      }
      tabs <- lapply(seq_len(nrow(targets)), function(i) {
        target <- targets[i, , drop = FALSE]
        target_id <- as.integer(target$timeseries_id[[1L]])
        tabPanel(
          title = add_cont_data_target_label(target),
          value = paste0("timeseries_", target_id),
          DT::DTOutput(ns(note_range_output_id(target_id)))
        )
      })
      do.call(
        tabsetPanel,
        c(list(id = ns("note_ranges_tabset")), tabs)
      )
    })

    suppress_note_apply_all_observer <- reactiveVal(FALSE)

    observeEvent(
      input$note_apply_all_timeseries,
      {
        if (isTRUE(suppress_note_apply_all_observer())) {
          suppress_note_apply_all_observer(FALSE)
          return()
        }

        if (isTRUE(input$note_apply_all_timeseries)) {
          if (target_note_ranges_disagree()) {
            updateCheckboxInput(
              session,
              "note_apply_all_timeseries",
              value = FALSE
            )
            showModal(modalDialog(
              title = "Apply notes to all timeseries?",
              tags$p(
                "Note ranges are not currently the same for every selected timeseries."
              ),
              tags$p(
                "Switching to 'Apply to all timeseries' will erase the existing per-timeseries notes."
              ),
              easyClose = TRUE,
              footer = tagList(
                modalButton("Cancel"),
                actionButton(
                  ns("confirm_apply_all_notes"),
                  "Erase notes and apply to all",
                  class = "btn-danger"
                )
              )
            ))
            return()
          }
          promote_target_notes_to_shared()
        } else {
          populate_target_notes_from_shared()
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$confirm_apply_all_notes,
      {
        removeModal()
        clear_note_ranges_for_all_targets()
        suppress_note_apply_all_observer(TRUE)
        updateCheckboxInput(
          session,
          "note_apply_all_timeseries",
          value = TRUE
        )
      },
      ignoreInit = TRUE
    )

    observe({
      targets <- selected_upload_timeseries_meta()
      for (target_id in targets$timeseries_id) {
        local({
          target_id_local <- as.integer(target_id)
          output[[note_range_output_id(target_id_local)]] <- DT::renderDT(
            {
              render_note_range_table(target_id_local)
            },
            server = FALSE
          )
        })
      }
    })

    note_modal_datetime_value <- function(input_id) {
      scalar_display_datetime_to_utc(input[[input_id]], note_offset_tz())
    }

    update_note_modal_datetime_limits <- function() {
      bounds <- note_modal_bounds()
      if (is.null(bounds)) {
        return(invisible(NULL))
      }
      update_one <- function(input_id, fallback) {
        current_value <- note_modal_datetime_value(input_id)
        if (is.na(current_value)) {
          current_value <- fallback
        }
        current_value <- min(
          max(current_value, bounds$start_utc),
          bounds$end_utc
        )
        shinyWidgets::updateAirDateInput(
          session,
          inputId = input_id,
          value = current_value,
          tz = air_datetime_widget_timezone(bounds$tz),
          options = class_modal_date_options(bounds)
        )
      }
      update_one("note_modal_start", bounds$start_utc)
      update_one("note_modal_end", bounds$end_utc)
      invisible(NULL)
    }

    observeEvent(
      input$note_utc_offset,
      update_note_modal_datetime_limits(),
      ignoreInit = TRUE
    )

    open_note_modal <- function(mode = c("add", "edit"), row_idx = NULL) {
      mode <- match.arg(mode)
      rows <- active_note_ranges()
      edit_row <- if (
        mode == "edit" && !is.null(row_idx) && nrow(rows) >= row_idx
      ) {
        rows[row_idx, , drop = FALSE]
      } else {
        empty_note_range_df()
      }
      bounds <- note_modal_bounds()
      start_value <- if (nrow(edit_row) && nzchar(edit_row$start_datetime)) {
        scalar_utc_datetime_value(edit_row$start_datetime)
      } else if (!is.null(bounds)) {
        bounds$start_utc
      } else {
        NULL
      }
      end_value <- if (nrow(edit_row) && nzchar(edit_row$end_datetime)) {
        scalar_utc_datetime_value(edit_row$end_datetime)
      } else if (!is.null(bounds)) {
        bounds$end_utc
      } else {
        NULL
      }
      showModal(modalDialog(
        title = if (mode == "add") "Add note range" else "Edit note range",
        textAreaInput(
          ns("note_modal_text"),
          "Note",
          value = if (nrow(edit_row)) edit_row$note[[1L]] else "",
          rows = 5,
          width = "100%",
          placeholder = "Enter a note for this time range"
        ),
        shinyWidgets::airDatepickerInput(
          ns("note_modal_start"),
          "Start datetime",
          value = start_value,
          range = FALSE,
          multiple = FALSE,
          timepicker = TRUE,
          update_on = "change",
          tz = air_datetime_widget_timezone(isolate(note_offset_tz())),
          minDate = if (!is.null(bounds)) bounds$start_utc else NULL,
          maxDate = if (!is.null(bounds)) bounds$end_utc else NULL,
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        shinyWidgets::airDatepickerInput(
          ns("note_modal_end"),
          "End datetime",
          value = end_value,
          range = FALSE,
          multiple = FALSE,
          timepicker = TRUE,
          update_on = "change",
          tz = air_datetime_widget_timezone(isolate(note_offset_tz())),
          minDate = if (!is.null(bounds)) bounds$start_utc else NULL,
          maxDate = if (!is.null(bounds)) bounds$end_utc else NULL,
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        uploaded_data_bounds_summary_ui(bounds),
        tags$div(
          class = "d-flex gap-2 flex-wrap mb-3",
          actionButton(ns("note_modal_use_data_start"), "Use data start"),
          actionButton(ns("note_modal_use_data_end"), "Use data end")
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("save_note_modal"), "Save")
        )
      ))
      session$userData$edit_note_row <- row_idx
    }

    observeEvent(input$add_note_range, {
      open_note_modal("add")
    })

    observeEvent(input$edit_note_range, {
      target_id <- active_note_timeseries()
      table_id <- if (isTRUE(multi_upload_active()) && !note_apply_all()) {
        note_range_output_id(target_id)
      } else {
        "note_ranges_table"
      }
      idx <- input[[paste0(table_id, "_rows_selected")]]
      req(length(idx) == 1L)
      open_note_modal("edit", idx[[1L]])
    })

    observeEvent(input$delete_note_range, {
      target_id <- active_note_timeseries()
      table_id <- if (isTRUE(multi_upload_active()) && !note_apply_all()) {
        note_range_output_id(target_id)
      } else {
        "note_ranges_table"
      }
      idx <- input[[paste0(table_id, "_rows_selected")]]
      req(length(idx) == 1L)
      rows <- active_note_ranges()
      set_note_ranges(rows[-idx[[1L]], , drop = FALSE], target_id)
    })

    observeEvent(input$note_modal_use_data_start, {
      bounds <- note_modal_bounds()
      if (is.null(bounds)) {
        return()
      }
      shinyWidgets::updateAirDateInput(
        session,
        inputId = "note_modal_start",
        value = bounds$start_utc,
        tz = air_datetime_widget_timezone(bounds$tz),
        options = class_modal_date_options(bounds)
      )
    })

    observeEvent(input$note_modal_use_data_end, {
      bounds <- note_modal_bounds()
      if (is.null(bounds)) {
        return()
      }
      shinyWidgets::updateAirDateInput(
        session,
        inputId = "note_modal_end",
        value = bounds$end_utc,
        tz = air_datetime_widget_timezone(bounds$tz),
        options = class_modal_date_options(bounds)
      )
    })

    observeEvent(input$save_note_modal, {
      note <- trimws(as.character(input$note_modal_text))
      start_value <- note_modal_datetime_value("note_modal_start")
      end_value <- note_modal_datetime_value("note_modal_end")
      bounds <- note_modal_bounds()
      if (!nzchar(note)) {
        showNotification(
          "Enter note text before saving.",
          type = "error",
          duration = 8
        )
        return()
      }
      if (is.na(start_value) || is.na(end_value) || end_value < start_value) {
        showNotification(
          "Invalid note start/end datetime.",
          type = "error",
          duration = 8
        )
        return()
      }
      if (!range_inside_data_bounds(start_value, end_value, bounds)) {
        showNotification(
          "The note range must stay within the uploaded/entered data range.",
          type = "error",
          duration = 8
        )
        return()
      }

      new_row <- data.frame(
        note = note,
        start_datetime = format(
          start_value,
          "%Y-%m-%d %H:%M:%S",
          tz = "UTC"
        ),
        end_datetime = format(
          end_value,
          "%Y-%m-%d %H:%M:%S",
          tz = "UTC"
        ),
        stringsAsFactors = FALSE
      )
      target_id <- active_note_timeseries()
      rows <- active_note_ranges()
      edit_idx <- session$userData$edit_note_row
      if (!is.null(edit_idx) && !is.na(edit_idx) && nrow(rows) >= edit_idx) {
        rows[edit_idx, ] <- new_row
      } else {
        rows <- rbind(rows, new_row)
      }
      range_msgs <- validate_note_range_set(rows, bounds)
      if (length(range_msgs) > 0L) {
        showNotification(
          paste(range_msgs, collapse = " "),
          type = "error",
          duration = 10
        )
        return()
      }

      set_note_ranges(rows, target_id)
      removeModal()
    })

    output$map_modal_body <- renderUI({
      if (map_modal_state$step == "columns") {
        tagList(
          "Choose a datetime column, or choose the date and time columns separately. Then select the measurement column.",
          br(),
          'Hint: if this file contains more than one timeseries, go back to the timeseries selection menu and select all applicable timeseries before uploading the file.',
          hr(),
          if (uploaded_file_is_logger()) {
            div(
              class = "alert alert-info",
              style = "padding: 8px; margin-bottom: 10px;",
              logger_upload_message()
            )
          },
          if (!uploaded_file_is_logger()) {
            tagList(
              numericInput(
                ns('raw_start_row'),
                label = 'Header Row',
                value = 1
              ) |>
                tooltip(
                  "The row number which contains your data's column names"
                )
            )
          },
          tags$div(
            style = "font-size: 11px; line-height: 1.15; margin-bottom: 10px;",
            DT::DTOutput(ns("raw_file_preview"))
          ),
          uiOutput(ns('map_col_inputs'))
        )
      } else {
        mapping_ui <- list(
          tags$p('Map your uploaded classes to database classes.')
        )

        db_types <- class_type_choices()

        for (class_name in names(map_modal_state$class_values)) {
          class_vals <- map_modal_state$class_values[[class_name]]
          if (length(class_vals) == 0) {
            next
          }

          db_df <- db_types[[class_name]]
          db_choices <- stats::setNames(
            as.character(db_df$code),
            paste0(db_df$code, ": ", db_df$description)
          )

          mapping_ui[[length(mapping_ui) + 1]] <- tags$h5(
            paste0(
              toupper(substring(class_name, 1, 1)),
              substring(class_name, 2),
              " mapping"
            )
          )

          for (i in seq_along(class_vals)) {
            mapping_ui[[length(mapping_ui) + 1]] <- selectizeInput(
              ns(paste0("map_", class_name, "_", i)),
              paste0("Uploaded '", class_vals[[i]], "' maps to:"),
              choices = db_choices,
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Select class to map to"
              )
            )
          }
        }

        do.call(tagList, mapping_ui)
      }
    })

    output$map_modal_footer <- renderUI({
      if (map_modal_state$step == "columns") {
        button_label <- if (length(selected_class_cols()) > 0) {
          "Next"
        } else {
          "Confirm"
        }
        button_id <- if (length(selected_class_cols()) > 0) {
          "next_mapping"
        } else {
          "confirm_mapping"
        }

        tagList(
          modalButton('Cancel'),
          actionButton(ns(button_id), button_label)
        )
      } else {
        tagList(
          modalButton('Cancel'),
          actionButton(ns('confirm_mapping'), 'Confirm')
        )
      }
    })

    # Show modal when user adds file
    observeEvent(input$file, {
      req(has_upload_target(), input$file)
      clear_deployment_plan()
      map_modal_state$step <- "columns"
      map_modal_state$pending_df <- NULL
      map_modal_state$pending_jobs <- NULL
      upload_jobs(NULL)
      upload_validation$jobs <- NULL
      map_modal_state$class_values <- list(
        grade = character(),
        approval = character(),
        qualifier = character()
      )
      if (
        tolower(tools::file_ext(input$file$name)) %in%
          c("xle", "html", "htm", "hobo")
      ) {
        updateSelectizeInput(
          session,
          "UTC_offset",
          selected = format_utc_offset(0L)
        )
        if (!inherits(upload_read(), "error")) {
          showNotification(
            logger_upload_message(),
            type = "message",
            duration = 8
          )
        }
      }
      showModal(map_col_modal)
    })

    # Store modal to be shown upon user uploading a tabular or logger file
    map_col_modal <- modalDialog(
      title = 'Identify columns',
      uiOutput(ns('map_modal_body')),
      easyClose = FALSE,
      size = "xl",
      footer = uiOutput(ns('map_modal_footer'))
    )

    observeEvent(input$next_mapping, {
      jobs <- req(build_upload_jobs_from_column_mapping())
      map_modal_state$pending_jobs <- jobs
      map_modal_state$pending_df <- jobs[[1]]$data
      sanitize_class_vals <- function(x) {
        vals <- trimws(as.character(x))
        sort(unique(vals[!is.na(vals) & nzchar(vals)]))
      }
      job_values <- function(class_name) {
        unlist(
          lapply(jobs, function(job) {
            if (class_name %in% names(job$data)) {
              job$data[[class_name]]
            } else {
              character()
            }
          }),
          use.names = FALSE
        )
      }
      map_modal_state$class_values <- list(
        grade = sanitize_class_vals(job_values("grade")),
        approval = sanitize_class_vals(job_values("approval")),
        qualifier = sanitize_class_vals(job_values("qualifier"))
      )
      map_modal_state$step <- "class_mapping"
    })

    observeEvent(
      input$confirm_mapping,
      {
        jobs <- if (map_modal_state$step == "class_mapping") {
          req(map_modal_state$pending_jobs)
          out_jobs <- map_modal_state$pending_jobs

          for (class_name in names(map_modal_state$class_values)) {
            class_vals <- map_modal_state$class_values[[class_name]]
            if (length(class_vals) == 0) {
              next
            }

            mapped_values <- vapply(
              seq_along(class_vals),
              function(i) {
                as.character(input[[paste0("map_", class_name, "_", i)]])
              },
              character(1)
            )
            names(mapped_values) <- class_vals

            for (job_idx in seq_along(out_jobs)) {
              if (!(class_name %in% names(out_jobs[[job_idx]]$data))) {
                next
              }
              current_vals <- trimws(as.character(out_jobs[[job_idx]]$data[[
                class_name
              ]]))
              non_missing <- !is.na(current_vals) & nzchar(current_vals)
              out_jobs[[job_idx]]$data[[class_name]][non_missing] <- unname(
                mapped_values[current_vals[non_missing]]
              )
            }
          }
          out_jobs
        } else {
          req(build_upload_jobs_from_column_mapping())
        }

        removeModal()
        upload_jobs(jobs)
        clear_all_preview_plots()
        preview_plot_queue(empty_preview_queue())
        plot_generation_status(NULL)
        df_mapped <- jobs[[1]]$data
        unit_conversion_state$previous_values <- list()
        unit_conversion_state$previous_label <- list()
        data$df <- prepare_table_data(df_mapped)
        if ("grade" %in% names(df_mapped)) {
          data$df$grade <- as.character(df_mapped$grade)
        }
        if ("approval" %in% names(df_mapped)) {
          data$df$approval <- as.character(df_mapped$approval)
        }
        if ("qualifier" %in% names(df_mapped)) {
          data$df$qualifier <- as.character(df_mapped$qualifier)
        }
        for (class_name in c("grade", "approval", "qualifier")) {
          ranges_by_target <- list()
          for (job in jobs) {
            ranges_by_target[[as.character(as.integer(job$timeseries_id))]] <-
              ranges_from_table_classes(job$data, class_name)
          }
          target_class_ranges[[class_name]] <- ranges_by_target
        }
        class_ranges$grade <- ranges_from_table_classes(data$df, "grade")
        class_ranges$approval <- ranges_from_table_classes(data$df, "approval")
        class_ranges$qualifier <- ranges_from_table_classes(
          data$df,
          "qualifier"
        )
        note_ranges(empty_note_range_df())
        target_note_ranges(list())
        sync_table_classes_from_ranges()
        refresh_data_table()
      },
      ignoreInit = TRUE
    )

    new_data_row <- function() {
      data.frame(
        datetime = format_utc_datetimes_for_display(
          coerce_utc_datetime(Sys.time()),
          selected_offset_tz(input$UTC_offset)
        )[[1]],
        value = NA_real_,
        grade = "",
        approval = "",
        qualifier = "",
        stringsAsFactors = FALSE
      )
    }

    add_row_relative_to_selection <- function(position = c("above", "below")) {
      position <- match.arg(position)
      if (nrow(data$df) == 0) {
        data$df <- new_data_row()
        refresh_data_table()
        showNotification("Table was empty; added a new row.", type = "message")
        return(invisible(NULL))
      }

      selected <- input$data_table_rows_selected
      if (length(selected) < 1) {
        showNotification(
          "Select one row first to add above or below.",
          type = "error"
        )
        return(invisible(NULL))
      }
      if (length(selected) > 1) {
        if (position == "above") {
          showNotification(
            "Multiple rows selected; using the first selected row.",
            type = "warning"
          )
          anchor <- selected[[1]]
          insert_idx <- anchor
        } else {
          showNotification(
            "Multiple rows selected; using the last selected row.",
            type = "warning"
          )
          anchor <- selected[[length(selected)]]
          insert_idx <- anchor + 1
        }
      } else {
        anchor <- selected[[1]]
        insert_idx <- if (position == "above") {
          anchor
        } else {
          anchor + 1
        }
      }

      top <- if (insert_idx > 1) {
        data$df[seq_len(insert_idx - 1), , drop = FALSE]
      } else {
        data$df[0, , drop = FALSE]
      }
      bottom <- if (insert_idx <= nrow(data$df)) {
        data$df[insert_idx:nrow(data$df), , drop = FALSE]
      } else {
        data$df[0, , drop = FALSE]
      }
      data$df <- rbind(top, new_data_row(), bottom)
      refresh_data_table()
    }

    observeEvent(input$add_row, {
      if (!identical(input$entry_mode, "manual")) {
        return()
      }
      data$df <- rbind(data$df, new_data_row())
      refresh_data_table()
    })

    observeEvent(input$add_row_above, {
      add_row_relative_to_selection("above")
    })

    observeEvent(input$add_row_below, {
      add_row_relative_to_selection("below")
    })

    observeEvent(
      input$delete_rows_table,
      {
        if (!identical(input$entry_mode, "manual")) {
          showNotification(
            "Selected row deletion is available for manual entry only.",
            type = "message"
          )
          return()
        }
        req(input$data_table_rows_selected)
        data$df <- data$df[-input$data_table_rows_selected, , drop = FALSE]
        refresh_data_table()
      },
      ignoreInit = TRUE
    )

    delete_cutoff_input_id <- function(timeseries_id) {
      target_output_id("delete_cutoff_datetime", timeseries_id)
    }

    delete_button_input_id <- function(mode, timeseries_id) {
      target_output_id(paste0("delete_", mode, "_datetime"), timeseries_id)
    }

    generate_plot_input_id <- function(timeseries_id) {
      target_output_id("generate_preview_plot", timeseries_id)
    }

    apply_datetime_cutoff <- function(
      timeseries_id,
      mode = c("before", "after")
    ) {
      mode <- match.arg(mode)
      target_id <- as.integer(timeseries_id)
      target_df <- active_job_data(target_id)
      if (nrow(target_df) == 0) {
        showNotification("No rows to delete.", type = "message")
        return(invisible(NULL))
      }

      cutoff_input <- input[[delete_cutoff_input_id(target_id)]]
      cutoff <- scalar_display_datetime_to_utc(
        cutoff_input,
        input$preview_utc_offset
      )
      if (is.na(cutoff)) {
        showNotification(
          "Invalid cutoff datetime.",
          type = "error"
        )
        return(invisible(NULL))
      }

      parsed_dt <- table_datetimes_to_utc(target_df$datetime, input$UTC_offset)
      if (any(is.na(parsed_dt))) {
        showNotification(
          "Cannot apply cutoff: one or more datetime values in the table are invalid.",
          type = "error"
        )
        return(invisible(NULL))
      }

      keep_idx <- if (mode == "before") {
        parsed_dt >= cutoff
      } else {
        parsed_dt <= cutoff
      }
      removed_n <- sum(!keep_idx)
      set_upload_job_data(target_id, target_df[keep_idx, , drop = FALSE])
      target_job <- upload_review_job(target_id)
      target_label_text <- if (is.null(target_job)) {
        paste("timeseries", target_id)
      } else {
        target_job$label
      }
      showNotification(
        sprintf("Removed %s row(s) from %s.", removed_n, target_label_text),
        type = "message"
      )
    }

    class_code_choices <- function(class_name) {
      types <- class_type_choices()[[class_name]]
      out <- as.character(types$code)
      stats::setNames(
        c("", out),
        c("", paste0(out, " - ", types$description))
      )
    }

    table_cell_input <- function(row, col, value) {
      value <- if (is.na(value)) "" else as.character(value)
      escaped_value <- htmltools::htmlEscape(value, attribute = TRUE)

      if (col %in% c("grade", "approval", "qualifier")) {
        choices <- class_code_choices(col)
        if (!(value %in% unname(choices))) {
          value <- ""
        }
        options <- paste0(
          vapply(
            seq_along(choices),
            function(i) {
              selected <- if (identical(unname(choices)[[i]], value)) {
                " selected"
              } else {
                ""
              }
              paste0(
                "<option value=\"",
                htmltools::htmlEscape(unname(choices)[[i]], attribute = TRUE),
                "\"",
                selected,
                ">",
                htmltools::htmlEscape(names(choices)[[i]]),
                "</option>"
              )
            },
            character(1)
          ),
          collapse = ""
        )
        return(paste0(
          "<select class=\"cont-data-cell cont-data-select\" style=\"width:100%;min-width:110px;box-sizing:border-box;\" data-row=\"",
          row,
          "\" data-col=\"",
          col,
          "\">",
          options,
          "</select>"
        ))
      }

      input_type <- if (identical(col, "value")) "number" else "text"
      step_attr <- if (identical(col, "value")) " step=\"any\"" else ""
      paste0(
        "<input class=\"cont-data-cell\" style=\"width:100%;min-width:110px;box-sizing:border-box;\" type=\"",
        input_type,
        "\"",
        step_attr,
        " data-row=\"",
        row,
        "\" data-col=\"",
        col,
        "\" value=\"",
        escaped_value,
        "\">"
      )
    }

    table_state_from_df <- function(df, editable) {
      if (nrow(df) == 0) {
        return(list(
          data = df,
          editable = editable,
          preview = FALSE
        ))
      }

      if (!isTRUE(editable)) {
        preview_rows_per_end <- 10L
        total_rows <- nrow(df)
        row_idx <- if (total_rows <= preview_rows_per_end * 2L) {
          seq_len(total_rows)
        } else {
          c(
            seq_len(preview_rows_per_end),
            seq.int(total_rows - preview_rows_per_end + 1L, total_rows)
          )
        }

        preview_df <- df[row_idx, , drop = FALSE]
        preview_df <- data.frame(
          row = row_idx,
          preview_df,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )

        return(list(
          data = preview_df,
          editable = FALSE,
          preview = total_rows > nrow(preview_df),
          total_rows = total_rows,
          displayed_rows = nrow(preview_df)
        ))
      }

      for (col in names(df)) {
        df[[col]] <- vapply(
          seq_len(nrow(df)),
          function(i) table_cell_input(i, col, df[[col]][[i]]),
          character(1)
        )
      }
      list(
        data = df,
        editable = TRUE,
        preview = FALSE
      )
    }

    display_table_data <- reactive({
      table_render_tick()
      df <- isolate(data$df)
      table_state_from_df(df, identical(input$entry_mode, "manual"))
    })

    upload_review_jobs <- reactive({
      jobs <- upload_jobs()
      if (is.null(jobs) || length(jobs) == 0) {
        if (is.null(timeseries()) || nrow(data$df) == 0) {
          return(list())
        }
        meta <- selected_timeseries_meta()
        label <- paste("Timeseries", timeseries())
        if (nrow(meta) == 1) {
          label <- add_cont_data_target_label(meta)
        }
        return(list(list(
          timeseries_id = as.integer(timeseries()),
          label = label,
          data = data$df
        )))
      }

      active_idx <- which(vapply(
        jobs,
        function(job) {
          identical(as.integer(job$timeseries_id), as.integer(timeseries()))
        },
        logical(1)
      ))
      if (length(active_idx) > 0) {
        jobs[[active_idx[[1]]]]$data <- data$df
      }
      jobs
    })

    output$has_staged_data <- renderText({
      if (!has_upload_target()) {
        return(FALSE)
      }
      if (length(upload_jobs()) && !identical(input$entry_mode, "manual")) {
        # File mapping checks the timestamps before staging measurements.
        return(any(vapply(
          upload_review_jobs(),
          function(job) nrow(job$data) > 0L,
          logical(1)
        )))
      }

      # A new manual row has a default timestamp and an empty measurement.
      df <- data$df
      values <- suppressWarnings(as.numeric(df$value))
      datetimes <- df$datetime[!is.na(values)]
      any(!is.na(suppressWarnings(add_cont_data_parse_datetime(datetimes))))
    })
    outputOptions(output, "has_staged_data", suspendWhenHidden = FALSE)

    upload_review_job <- function(timeseries_id) {
      jobs <- upload_review_jobs()
      idx <- which(vapply(
        jobs,
        function(job) {
          identical(
            as.integer(job$timeseries_id),
            as.integer(timeseries_id)
          )
        },
        logical(1)
      ))
      if (length(idx) == 0) {
        return(NULL)
      }
      jobs[[idx[[1]]]]
    }

    set_upload_job_data <- function(timeseries_id, df) {
      tsid <- as.integer(timeseries_id)
      if (identical(tsid, as.integer(timeseries()))) {
        data$df <- df
      }
      jobs <- upload_jobs()
      if (!is.null(jobs) && length(jobs) > 0) {
        for (i in seq_along(jobs)) {
          if (identical(as.integer(jobs[[i]]$timeseries_id), tsid)) {
            jobs[[i]]$data <- df
            break
          }
        }
        upload_jobs(jobs)
      }
      refresh_data_table()
    }

    active_job_data <- function(timeseries_id) {
      job <- upload_review_job(timeseries_id)
      if (!is.null(job)) {
        return(job$data)
      }
      data$df
    }

    render_data_table <- function(table_state) {
      DT::datatable(
        table_state$data,
        escape = !isTRUE(table_state$editable),
        selection = if (isTRUE(table_state$editable)) {
          list(
            mode = "multiple",
            target = "row",
            selector = "td:first-child"
          )
        } else {
          "none"
        },
        options = list(
          scrollX = TRUE,
          ordering = FALSE,
          columnDefs = list(list(targets = "_all", orderable = FALSE))
        ),
        callback = if (isTRUE(table_state$editable)) {
          htmlwidgets::JS(
            sprintf(
              "var ns = '%s';
              table.on('change', '.cont-data-cell', function() {
                Shiny.setInputValue(ns + 'data_table_cell_update', {
                  row: parseInt(this.dataset.row, 10),
                  col: this.dataset.col,
                  value: this.value,
                  nonce: Math.random()
                }, {priority: 'event'});
              });
              table.on('keydown', '.cont-data-cell', function(e) {
                if (e.key === 'Enter') {
                  e.preventDefault();
                  $(this).trigger('change');
                  this.blur();
                }
              });",
              ns("")
            ),
            "table.on('draw.dt', function() {",
            "  table.$('.cont-data-cell').css({",
            "    'width': '100%',",
            "    'min-width': '110px',",
            "    'box-sizing': 'border-box'",
            "  });",
            "});"
          )
        } else {
          htmlwidgets::JS("")
        },
        rownames = FALSE
      )
    }

    missing_value_note_ui <- function(job) {
      if (is.null(job) || is.null(job$dropped_missing_value)) {
        return(NULL)
      }

      removed_n <- nrow(job$dropped_missing_value)
      if (removed_n == 0) {
        return(tags$div(
          class = "text-muted small",
          style = "margin: 6px 0;",
          "0 rows were removed because of missing values for this timeseries."
        ))
      }

      tags$div(
        class = "alert alert-warning",
        style = "padding: 8px; margin: 8px 0;",
        tags$span(sprintf(
          "%s row%s removed because the mapped value was missing for this timeseries.",
          format(removed_n, big.mark = ","),
          if (removed_n == 1) " was" else "s were"
        )),
        tags$span(
          style = "margin-left: 8px;",
          actionButton(
            ns(target_output_id(
              "show_missing_value_rows",
              job$timeseries_id
            )),
            "View removed rows",
            icon = icon("table"),
            class = "btn-warning btn-sm"
          )
        )
      )
    }

    output$missing_value_note <- renderUI({
      jobs <- upload_review_jobs()
      if (length(jobs) == 0) {
        return(NULL)
      }
      active <- upload_review_job(timeseries())
      if (is.null(active)) {
        active <- jobs[[1]]
      }
      missing_value_note_ui(active)
    })

    show_missing_value_rows_modal <- function(timeseries_id) {
      job <- upload_review_job(timeseries_id)
      if (is.null(job) || is.null(job$dropped_missing_value)) {
        return(invisible(NULL))
      }

      dropped <- job$dropped_missing_value
      if (nrow(dropped) == 0) {
        showNotification(
          "No rows were removed because of missing values for this timeseries.",
          type = "message"
        )
        return(invisible(NULL))
      }

      output$missing_value_rows_modal <- DT::renderDT({
        DT::datatable(
          dropped,
          rownames = FALSE,
          class = "compact stripe",
          options = list(
            pageLength = 25,
            lengthMenu = c(10, 25, 50, 100),
            scrollX = TRUE,
            autoWidth = TRUE
          )
        )
      })

      showModal(modalDialog(
        title = paste("Rows removed for", job$label),
        tags$p(
          "These are the original uploaded rows where the mapped value column was missing."
        ),
        DT::DTOutput(ns("missing_value_rows_modal")),
        easyClose = TRUE,
        footer = modalButton("Close"),
        size = "xl"
      ))
      invisible(NULL)
    }

    missing_value_button_observers <- reactiveVal(character())
    observe({
      jobs <- upload_review_jobs()
      button_ids <- vapply(
        jobs,
        function(job) {
          target_output_id("show_missing_value_rows", job$timeseries_id)
        },
        character(1)
      )
      registered <- missing_value_button_observers()
      new_ids <- setdiff(button_ids, registered)
      for (button_id in new_ids) {
        local({
          id_local <- button_id
          tsid <- as.integer(sub("^show_missing_value_rows_", "", id_local))
          observeEvent(
            input[[id_local]],
            {
              show_missing_value_rows_modal(tsid)
            },
            ignoreInit = TRUE
          )
        })
      }
      if (length(new_ids) > 0) {
        missing_value_button_observers(c(registered, new_ids))
      }
    })

    output$data_table_note <- renderUI({
      jobs <- upload_review_jobs()
      table_state <- if (isTRUE(multi_upload_active()) && length(jobs) > 1) {
        table_state_from_df(jobs[[1]]$data, FALSE)
      } else {
        display_table_data()
      }
      if (isTRUE(table_state$editable)) {
        return(tags$div(
          "Hint: type directly in the table cells. Press Enter or leave the cell to save."
        ))
      }
      if (nrow(table_state$data) == 0) {
        return(NULL)
      }

      if (isTRUE(table_state$preview)) {
        return(tags$div(
          class = "text-muted small",
          sprintf(
            "Showing the first and last %s rows of %s uploaded rows. Use the preview plot for full-data review.",
            table_state$displayed_rows / 2L,
            format(table_state$total_rows, big.mark = ",")
          )
        ))
      }

      tags$div(
        class = "text-muted small",
        "Uploaded data are shown read-only. Use the preview plot for review."
      )
    })

    output$data_tables_ui <- renderUI({
      jobs <- upload_review_jobs()
      if (!isTRUE(multi_upload_active()) || length(jobs) <= 1) {
        return(tagList(
          uiOutput(ns("missing_value_note")),
          DT::DTOutput(ns("data_table"))
        ))
      }
      tabs <- lapply(jobs, function(job) {
        tabPanel(
          title = job$label,
          value = paste0("timeseries_", as.integer(job$timeseries_id)),
          uiOutput(ns(target_output_id(
            "missing_value_note",
            job$timeseries_id
          ))),
          DT::DTOutput(ns(target_output_id("data_table", job$timeseries_id)))
        )
      })
      do.call(
        tabsetPanel,
        c(list(id = ns("data_table_tabset")), tabs)
      )
    })

    output$data_table <- DT::renderDT(
      {
        table_state <- display_table_data()
        render_data_table(table_state)
      },
      server = FALSE
    )

    checkbox_current_value <- function(input_id, default = TRUE) {
      value <- input[[input_id]]
      if (is.null(value)) {
        return(default)
      }
      isTRUE(value)
    }

    observe({
      jobs <- upload_review_jobs()
      for (job in jobs) {
        local({
          tsid <- as.integer(job$timeseries_id)
          table_id <- target_output_id("data_table", tsid)
          output[[table_id]] <- DT::renderDT(
            {
              current_job <- upload_review_job(tsid)
              req(current_job)
              render_data_table(table_state_from_df(current_job$data, FALSE))
            },
            server = FALSE
          )
          note_id <- target_output_id("missing_value_note", tsid)
          output[[note_id]] <- renderUI({
            current_job <- upload_review_job(tsid)
            missing_value_note_ui(current_job)
          })
        })
      }
    })

    output$upload_target_checkboxes <- renderUI({
      jobs <- upload_review_jobs()
      if (length(jobs) == 0) {
        return(NULL)
      }
      div(
        class = "alert alert-secondary",
        style = "padding: 8px; margin: 8px 0;",
        tags$strong("Upload these targets"),
        div(
          style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr)); gap: 2px 16px;",
          lapply(jobs, function(job) {
            input_id <- upload_include_input_id(job$timeseries_id)
            checkboxInput(
              ns(input_id),
              job$label,
              value = checkbox_current_value(input_id, TRUE)
            )
          })
        )
      )
    })

    observeEvent(input$data_table_cell_update, {
      if (!identical(input$entry_mode, "manual")) {
        return()
      }

      info <- input$data_table_cell_update
      row <- as.integer(info$row)
      col <- as.character(info$col)
      if (
        is.na(row) ||
          row < 1 ||
          row > nrow(data$df) ||
          !(col %in% names(data$df))
      ) {
        return()
      }

      value <- as.character(info$value)
      if (identical(col, "value")) {
        data$df[[col]] <- as.character(data$df[[col]])
        data$df[[col]][row] <- value
      } else if (col %in% c("grade", "approval", "qualifier")) {
        allowed <- unname(class_code_choices(col))
        data$df[[col]][row] <- if (value %in% allowed) value else ""
        class_ranges[[col]] <- ranges_from_table_classes(data$df, col)
      } else {
        data$df[[col]][row] <- value
      }
    })

    plot_data <- reactiveValues()
    plot_data_keys <- reactiveVal(character())
    last_plot_signature <- reactiveVal(list())
    plot_generation_status <- reactiveVal(NULL)
    preview_plot_busy <- reactiveVal(FALSE)
    active_preview_plot_button <- reactiveVal(NULL)
    preview_plot_queue <- reactiveVal(data.frame(
      timeseries_id = integer(),
      force = logical()
    ))

    output$plot_generation_status <- renderUI({
      status <- plot_generation_status()
      if (is.null(status) || !nzchar(status)) {
        return(NULL)
      }
      div(
        class = "alert alert-info",
        style = "padding: 8px; margin: 8px 0;",
        status
      )
    })

    plot_request_changed <- function(req, force = FALSE) {
      if (isTRUE(force)) {
        return(TRUE)
      }
      target_key <- as.character(as.integer(req$timeseries_id))
      signatures <- isolate(last_plot_signature())
      is.null(signatures[[target_key]]) ||
        !isTRUE(all.equal(
          signatures[[target_key]],
          req$signature,
          check.attributes = FALSE
        ))
    }

    plot_key <- function(timeseries_id) {
      paste0("timeseries_", as.integer(timeseries_id))
    }

    preview_plot_value <- function(timeseries_id) {
      plot_data[[plot_key(timeseries_id)]]
    }

    preview_plot_available <- function(timeseries_id) {
      plot_key(timeseries_id) %in% plot_data_keys()
    }

    set_preview_plot <- function(timeseries_id, plot) {
      key <- plot_key(timeseries_id)
      plot_data[[key]] <- plot
      keys <- isolate(plot_data_keys())
      if (!(key %in% keys)) {
        plot_data_keys(c(keys, key))
      }
      invisible(TRUE)
    }

    clear_all_preview_plots <- function() {
      keys <- isolate(plot_data_keys())
      for (key in keys) {
        plot_data[[key]] <- NULL
      }
      plot_data_keys(character())
      last_plot_signature(list())
      invisible(TRUE)
    }

    clear_preview_plot <- function(timeseries_id) {
      key <- plot_key(timeseries_id)
      signatures <- isolate(last_plot_signature())
      changed <- FALSE
      if (!is.null(isolate(plot_data[[key]]))) {
        plot_data[[key]] <- NULL
        plot_data_keys(setdiff(isolate(plot_data_keys()), key))
        changed <- TRUE
      }
      target_key <- as.character(as.integer(timeseries_id))
      if (!is.null(signatures[[target_key]])) {
        signatures[[target_key]] <- NULL
        changed <- TRUE
      }
      if (isTRUE(changed)) {
        last_plot_signature(signatures)
      }
      invisible(changed)
    }

    preview_label <- function(timeseries_id) {
      job <- upload_review_job(as.integer(timeseries_id))
      if (is.null(job)) {
        return(paste("timeseries", as.integer(timeseries_id)))
      }
      job$label
    }

    empty_preview_queue <- function() {
      data.frame(
        timeseries_id = integer(),
        force = logical()
      )
    }

    enqueue_preview_plots <- function(timeseries_ids, force = FALSE) {
      timeseries_ids <- unique(as.integer(timeseries_ids))
      timeseries_ids <- timeseries_ids[!is.na(timeseries_ids)]
      if (!length(timeseries_ids)) {
        return(invisible(FALSE))
      }

      current <- isolate(preview_plot_queue())
      add <- data.frame(
        timeseries_id = timeseries_ids,
        force = rep(isTRUE(force), length(timeseries_ids))
      )
      queue <- rbind(current, add)
      keep <- !duplicated(queue$timeseries_id)
      out <- queue[keep, , drop = FALSE]
      out$force <- vapply(
        out$timeseries_id,
        function(target_id) {
          any(queue$force[queue$timeseries_id == target_id])
        },
        logical(1)
      )
      preview_plot_queue(out)
      invisible(TRUE)
    }

    preview_effective_data <- function(target_df) {
      if (nrow(target_df) == 0) {
        return(NULL)
      }
      parsed_dt <- table_datetimes_to_utc(
        target_df$datetime,
        input$UTC_offset
      )
      parsed_val <- suppressWarnings(as.numeric(target_df$value))
      valid_idx <- !(is.na(parsed_dt) | is.na(parsed_val))
      if (!any(valid_idx)) {
        return(NULL)
      }

      valid_dt <- parsed_dt[valid_idx]
      data_start <- min(valid_dt, na.rm = TRUE)
      data_end <- max(valid_dt, na.rm = TRUE)

      list(
        parsed_datetime = parsed_dt,
        parsed_value = parsed_val,
        valid_idx = valid_idx,
        range_start = data_start,
        range_end = data_end
      )
    }

    current_plot_signature <- function(timeseries_id) {
      target_id <- as.integer(timeseries_id)
      target_df <- active_job_data(target_id)
      effective <- preview_effective_data(target_df)
      list(
        timeseries_id = target_id,
        df = target_df,
        class_ranges = class_ranges_for_target(target_id),
        preview_historic_range = isTRUE(input$preview_historic_range),
        range_start = if (is.null(effective)) {
          NA_real_
        } else {
          effective$range_start
        },
        range_end = if (is.null(effective)) {
          NA_real_
        } else {
          effective$range_end
        },
        preview_utc_offset = input$preview_utc_offset
      )
    }

    preview_request <- function(timeseries_id = active_preview_timeseries()) {
      target_id <- as.integer(timeseries_id)
      req(target_id)
      target_df <- active_job_data(target_id)
      effective <- preview_effective_data(target_df)
      req(!is.null(effective))

      df_new <- target_df[effective$valid_idx, , drop = FALSE]
      df_new$datetime <- effective$parsed_datetime[effective$valid_idx]
      df_new$value <- effective$parsed_value[effective$valid_idx]
      df_new$source <- "New upload"
      preview_offset_seconds <- selected_offset_seconds(
        input$preview_utc_offset,
        default = input$UTC_offset
      )
      preview_tz <- selected_offset_tz(
        input$preview_utc_offset,
        default = input$UTC_offset
      )

      if ("grade" %in% names(df_new)) {
        df_new$grade <- as.character(df_new$grade)
      }
      if ("approval" %in% names(df_new)) {
        df_new$approval <- as.character(df_new$approval)
      }
      if ("qualifier" %in% names(df_new)) {
        df_new$qualifier <- as.character(df_new$qualifier)
      }

      range_start <- effective$range_start
      range_end <- effective$range_end
      in_preview_range <- df_new$datetime >= range_start &
        df_new$datetime <= range_end
      df_new <- df_new[in_preview_range, , drop = FALSE]
      req(nrow(df_new) > 0)

      list(
        timeseries_id = target_id,
        new_data = df_new,
        range_start = range_start,
        range_end = range_end,
        display_offset_seconds = preview_offset_seconds,
        display_tz = preview_tz,
        show_historic_range = isTRUE(input$preview_historic_range),
        class_ranges = class_ranges_for_target(target_id),
        class_types = class_type_choices(),
        config = session$userData$config,
        signature = current_plot_signature(target_id)
      )
    }

    make_preview_plot <- function(pv, con = NULL) {
      db_config <- pv$config
      pv$config <- NULL
      owns_connection <- is.null(con)
      if (owns_connection) {
        con <- AquaConnect(
          name = db_config$dbName,
          host = db_config$dbHost,
          port = db_config$dbPort,
          username = db_config$dbUser,
          password = db_config$dbPass,
          silent = TRUE
        )
      }
      db_config <- NULL
      on.exit(
        {
          if (owns_connection && !is.null(con) && DBI::dbIsValid(con)) {
            DBI::dbDisconnect(con)
          }
        },
        add = TRUE
      )

      extra <- dbGetQueryDT(
        con,
        "SELECT datetime, value_corrected AS value FROM continuous.measurements_continuous_corrected($1, $2, $3)",
        params = list(pv$timeseries_id, pv$range_start, pv$range_end)
      )

      if (nrow(extra) == 0) {
        extra <- NULL
      }

      hist_out <- NULL
      if (isTRUE(pv$show_historic_range)) {
        # Add a day to the end for the historic query to ensure enough ribbon.
        hist_out <- dbGetQueryDT(
          con,
          "SELECT date AS datetime, min, max, q25, q75 FROM continuous.measurements_calculated_daily WHERE timeseries_id = $1 AND date >= $2 AND date <= $3",
          params = list(pv$timeseries_id, pv$range_start, pv$range_end + 86400)
        )
      }

      pv$new_data$datetime <- pv$new_data$datetime + pv$display_offset_seconds
      new_data <- data.table::data.table(
        datetime = pv$new_data$datetime,
        value = pv$new_data$value
      )
      data.table::setorder(new_data, datetime)
      if (!is.null(extra)) {
        extra$datetime <- coerce_utc_datetime(extra$datetime) +
          pv$display_offset_seconds
        data.table::setorder(extra, datetime)
      }
      if (!is.null(hist_out) && nrow(hist_out) > 0) {
        hist_out$datetime <- coerce_utc_datetime(hist_out$datetime) +
          pv$display_offset_seconds
      }
      new_data_trace <- add_cont_data_preview_points(new_data)
      existing_trace <- add_cont_data_preview_points(extra)

      parameter <- dbGetQueryDT(
        con,
        paste(
          "SELECT p.param_name,",
          ac_parameter_unit_select_sql(
            con,
            "p",
            "unit",
            matrix_state_alias = "ts",
            media_alias = "ts"
          ),
          ", p.plot_default_y_orientation",
          "FROM public.parameters p",
          "JOIN continuous.timeseries ts ON p.parameter_id = ts.parameter_id",
          "WHERE ts.timeseries_id = $1"
        ),
        params = list(pv$timeseries_id)
      )

      pv$historic <- hist_out
      pv$parameter <- parameter
      class_ranges <- pv$class_ranges
      hovertemplate <- paste0(
        parameter$param_name,
        ": %{y:.4~f} (%{x|%Y-%m-%d %H:%M:%S})<extra></extra>"
      )

      # Start with the range ribbons. Like in plotTimeseries, create ranges within the historic range data so that discontinuous range data doesn't connect across gaps.
      historic_range <- FALSE
      if (!is.null(pv$historic)) {
        pv$historic[,
          has_stats := !is.na(q25) & !is.na(q75) & !is.na(min) & !is.na(max)
        ]

        # Create a run id that increments each time has_stats changes
        pv$historic[, run := data.table::rleid(has_stats)]

        # Keep only runs with data
        range_runs <- split(
          pv$historic[has_stats == TRUE],
          by = "run",
          keep.by = FALSE
        )
        if (length(range_runs) > 0) {
          historic_range <- TRUE
        }
      }

      plot <- plotly::plot_ly()

      if (historic_range) {
        for (rd in range_runs) {
          plot <- plot |>
            plotly::add_ribbons(
              data = rd,
              x = ~datetime,
              ymin = ~q25,
              ymax = ~q75,
              name = "IQR",
              color = I("#5f9da6"),
              line = list(width = 0.2),
              hoverinfo = "text",
              text = ~ paste0(
                "Q25: ",
                round(q25, 2),
                ", Q75: ",
                round(q75, 2),
                " (",
                as.Date(datetime),
                ")"
              ),
              showlegend = FALSE
            ) |>
            plotly::add_ribbons(
              data = rd,
              x = ~datetime,
              ymin = ~min,
              ymax = ~max,
              name = "Min-Max",
              color = I("#D4ECEF"),
              line = list(width = 0.2),
              hoverinfo = "text",
              text = ~ paste0(
                "Min: ",
                round(min, 2),
                ", Max: ",
                round(max, 2),
                " (",
                as.Date(datetime),
                ")"
              ),
              showlegend = FALSE
            )
        }

        # Add *visible* dummy legend keys (one point is enough)
        key_rd <- range_runs[[1]][1]

        plot <- plot |>
          plotly::add_ribbons(
            data = key_rd,
            x = ~datetime,
            ymin = ~q25,
            ymax = ~q75,
            name = "IQR",
            color = I("#5f9da6"),
            line = list(width = 0.2),
            hoverinfo = "none",
            showlegend = TRUE
          ) |>
          plotly::add_ribbons(
            data = key_rd,
            x = ~datetime,
            ymin = ~min,
            ymax = ~max,
            name = "Min-Max",
            color = I("#D4ECEF"),
            line = list(width = 0.2),
            hoverinfo = "none",
            showlegend = TRUE
          )
      }

      # Now add in the existing data
      if (!is.null(existing_trace)) {
        plot <- plot |>
          plotly::add_trace(
            data = existing_trace,
            x = ~datetime,
            y = ~value,
            type = if (nrow(existing_trace) > 1000) "scattergl" else "scatter",
            mode = "lines",
            line = list(width = 2.5),
            name = "Existing corrected",
            color = I("#fa9906ff"),
            hovertemplate = hovertemplate
          )
      }

      # Finally, add the new data
      plot <- plot |>
        plotly::add_trace(
          data = new_data_trace,
          x = ~datetime,
          y = ~value,
          type = if (nrow(new_data_trace) > 1000) "scattergl" else "scatter",
          mode = "lines",
          line = list(width = 2.5),
          name = "New upload",
          color = I("#00454e"),
          hovertemplate = hovertemplate
        )

      # Add class bands (grade/approval/qualifier) for newly entered data
      has_class_bands <- nrow(class_ranges$grade) > 0 ||
        nrow(class_ranges$approval) > 0 ||
        nrow(class_ranges$qualifier) > 0
      if (has_class_bands && nrow(pv$new_data) > 0) {
        mindt <- min(pv$new_data$datetime, na.rm = TRUE)
        maxdt <- max(pv$new_data$datetime, na.rm = TRUE)
        type_map <- pv$class_types
        poly_list <- list()
        new_data_dt <- sort(unique(pv$new_data$datetime))
        approval_y <- NULL
        grade_y <- NULL
        qualifier_y <- NULL

        add_band <- function(class_name, yset, label_prefix) {
          rr <- class_ranges[[class_name]]
          if (nrow(rr) == 0) {
            return(invisible(NULL))
          }
          sdt <- parse_utc_datetime_value(rr$start_datetime) +
            pv$display_offset_seconds
          edt <- parse_utc_datetime_value(rr$end_datetime) +
            pv$display_offset_seconds
          rr$start_dt <- pmax(sdt, mindt)
          rr$end_dt <- pmin(edt, maxdt)

          # Extend each class band to the next data point to avoid visible gaps
          next_idx <- findInterval(rr$end_dt, new_data_dt) + 1
          has_next <- next_idx <= length(new_data_dt)
          rr$end_dt[has_next] <- new_data_dt[next_idx[has_next]]

          rr <- rr[
            !is.na(rr$start_dt) & !is.na(rr$end_dt) & rr$end_dt >= rr$start_dt,
            ,
            drop = FALSE
          ]
          if (nrow(rr) == 0) {
            return(invisible(NULL))
          }
          rr$id <- paste0(class_name, "_", seq_len(nrow(rr)))
          idx <- match(rr$code, type_map[[class_name]]$code)
          rr$color <- ifelse(
            is.na(idx),
            "#BBBBBB",
            as.character(type_map[[class_name]]$color_code[idx])
          )
          rr$description <- ifelse(
            is.na(idx),
            rr$description,
            as.character(type_map[[class_name]]$description[idx])
          )
          poly_list[[length(poly_list) + 1]] <<-
            add_cont_data_band_polygons(rr, yset, label_prefix)
        }

        if (nrow(class_ranges$approval) > 0) {
          approval_y <- if (
            nrow(class_ranges$grade) > 0 && nrow(class_ranges$qualifier) > 0
          ) {
            c(2.2, 3.2, 3.2, 2.2)
          } else if (nrow(class_ranges$grade) > 0) {
            c(1.1, 2.1, 2.1, 1.1)
          } else {
            c(0, 1, 1, 0)
          }
          add_band("approval", approval_y, "Approval")
        }
        if (nrow(class_ranges$grade) > 0) {
          grade_y <- if (nrow(class_ranges$qualifier) > 0) {
            c(1.1, 2.1, 2.1, 1.1)
          } else {
            c(0, 1, 1, 0)
          }
          add_band("grade", grade_y, "Grade")
        }
        if (nrow(class_ranges$qualifier) > 0) {
          qualifier_y <- c(0, 1, 1, 0)
          add_band("qualifier", qualifier_y, "Qualifier")
        }

        if (length(poly_list) > 0) {
          polygons_df <- data.table::rbindlist(poly_list, use.names = TRUE)
          annotation_list <- list()
          if (!is.null(approval_y)) {
            annotation_list <- c(
              annotation_list,
              list(list(
                x = 0,
                y = mean(approval_y[c(1, 2)]),
                xref = "paper",
                yref = "y",
                text = "Approval",
                showarrow = FALSE,
                xanchor = "right",
                yanchor = "middle",
                font = list(size = 10)
              ))
            )
          }
          if (!is.null(grade_y)) {
            annotation_list <- c(
              annotation_list,
              list(list(
                x = 0,
                y = mean(grade_y[c(1, 2)]),
                xref = "paper",
                yref = "y",
                text = "Grade",
                showarrow = FALSE,
                xanchor = "right",
                yanchor = "middle",
                font = list(size = 10)
              ))
            )
          }
          if (!is.null(qualifier_y)) {
            annotation_list <- c(
              annotation_list,
              list(list(
                x = 0,
                y = mean(qualifier_y[c(1, 2)]),
                xref = "paper",
                yref = "y",
                text = "Qualifier",
                showarrow = FALSE,
                xanchor = "right",
                yanchor = "middle",
                font = list(size = 10)
              ))
            )
          }

          bands_plot <- plotly::plot_ly() |>
            plotly::add_polygons(
              data = polygons_df,
              x = ~datetime,
              y = ~y,
              split = ~id,
              fill = "toself",
              fillcolor = ~color,
              line = list(width = 1, color = "black"),
              hoverinfo = "text",
              hoveron = "fills",
              text = ~text,
              showlegend = FALSE
            ) |>
            plotly::layout(
              yaxis = list(
                showticklabels = FALSE,
                showgrid = FALSE,
                zeroline = FALSE
              ),
              xaxis = list(showgrid = FALSE, showticklabels = FALSE),
              annotations = annotation_list,
              margin = list(t = 0, b = 20, l = 80)
            )
          plot <- plotly::subplot(
            plot,
            bands_plot,
            nrows = 2,
            shareX = TRUE,
            heights = c(0.8, 0.2),
            margin = 0.02
          )
        }
      }

      plot <- plot |>
        plotly::layout(
          title = NULL,
          xaxis = list(
            type = "date",
            title = list(
              text = paste0("Datetime (", pv$display_tz, ")"),
              standoff = 0
            ),
            showgrid = FALSE,
            showline = TRUE,
            tickformat = "%b %-d '%y",
            titlefont = list(size = 14),
            tickfont = list(size = 12),
            nticks = 10,
            rangeslider = list(
              visible = FALSE
            ),
            ticks = "outside",
            ticklen = 5,
            tickwidth = 1,
            tickcolor = "black"
          ),
          # Main plot yaxis layout
          yaxis = list(
            title = list(
              text = paste0(
                pv$parameter$param_name,
                " (",
                pv$parameter$unit,
                ")"
              ),
              standoff = 10
            ),
            showgrid = FALSE,
            showline = TRUE,
            zeroline = FALSE,
            titlefont = list(size = 14),
            tickfont = list(size = 12),
            autorange = if (
              pv$parameter$plot_default_y_orientation == "inverted"
            ) {
              "reversed"
            } else {
              TRUE
            },
            ticks = "outside",
            ticklen = 5,
            tickwidth = 1,
            tickcolor = "black"
          ),
          margin = list(b = 0, t = 40, l = 50),
          hovermode = "x unified",
          legend = list(
            font = list(size = 12),
            orientation = "v"
          ),
          font = list(family = "Nunito Sans")
        ) |>
        plotly::config(locale = "en")

      # Keep only thinned measurement traces available for viewport updates.
      # Historic ribbons and classification bands stay in the initial widget.
      series <- list()
      if (!is.null(extra) && nrow(existing_trace) < nrow(extra)) {
        series[["Existing corrected"]] <- extra
      }
      if (nrow(new_data_trace) < nrow(new_data)) {
        series[["New upload"]] <- new_data
      }

      plot <- plotly::plotly_build(plot)
      trace_names <- vapply(
        plot$x$data,
        function(trace) {
          if (is.null(trace$name)) "" else trace$name
        },
        character(1)
      )
      list(
        widget = plot,
        series = series,
        trace_indices = match(names(series), trace_names) - 1L
      )
    }

    preview_plot_worker_env <- new.env(parent = asNamespace("YGwater"))
    preview_plot_worker_env$add_cont_data_preview_points <-
      add_cont_data_preview_points
    environment(preview_plot_worker_env$add_cont_data_preview_points) <-
      preview_plot_worker_env
    preview_plot_worker_env$parse_utc_datetime_value <-
      parse_utc_datetime_value
    environment(preview_plot_worker_env$parse_utc_datetime_value) <-
      preview_plot_worker_env
    preview_plot_worker_env$coerce_utc_datetime <- coerce_utc_datetime
    environment(preview_plot_worker_env$coerce_utc_datetime) <-
      preview_plot_worker_env
    preview_plot_worker_env$add_cont_data_band_polygons <-
      add_cont_data_band_polygons
    environment(preview_plot_worker_env$add_cont_data_band_polygons) <-
      preview_plot_worker_env
    preview_plot_worker_env$AquaConnect <- YGwater::AquaConnect
    preview_plot_worker_env$dbGetQueryDT <- YGwater::dbGetQueryDT
    preview_plot_worker_env$ac_parameter_unit_select_sql <-
      YGwater::ac_parameter_unit_select_sql
    preview_plot_worker_env$make_preview_plot <- make_preview_plot
    environment(preview_plot_worker_env$make_preview_plot) <-
      preview_plot_worker_env

    preview_plot_task <- ExtendedTask$new(function(req) {
      mirai::mirai(
        {
          tryCatch(
            {
              list(
                ok = TRUE,
                timeseries_id = req$timeseries_id,
                plot = preview_plot_worker_env$make_preview_plot(req),
                signature = req$signature
              )
            },
            error = function(e) {
              list(
                ok = FALSE,
                timeseries_id = req$timeseries_id,
                message = conditionMessage(e)
              )
            }
          )
        },
        req = req,
        preview_plot_worker_env = preview_plot_worker_env,
        .compute = "YGwater_aqualink"
      )
    })

    next_preview_request <- function() {
      queue <- isolate(preview_plot_queue())
      while (nrow(queue) > 0) {
        item <- queue[1, , drop = FALSE]
        target_id <- item$timeseries_id[[1]]
        force <- isTRUE(item$force[[1]])
        queue <- queue[-1, , drop = FALSE]
        preview_plot_queue(queue)

        req <- tryCatch(
          preview_request(target_id),
          error = function(e) NULL
        )
        if (is.null(req)) {
          clear_preview_plot(target_id)
          next
        }
        if (plot_request_changed(req, force = force)) {
          return(req)
        }
      }
      NULL
    }

    run_next_preview_plot <- function() {
      if (isTRUE(isolate(preview_plot_busy()))) {
        return(invisible(FALSE))
      }

      req <- next_preview_request()
      if (is.null(req)) {
        plot_generation_status(NULL)
        return(invisible(FALSE))
      }

      remaining <- nrow(isolate(preview_plot_queue()))
      preview_plot_busy(TRUE)
      plot_generation_status(sprintf(
        "Generating preview plot for %s%s...",
        preview_label(req$timeseries_id),
        if (remaining > 0) {
          sprintf(" (%s remaining)", remaining)
        } else {
          ""
        }
      ))
      active_button_id <- generate_plot_input_id(req$timeseries_id)
      active_preview_plot_button(active_button_id)
      bslib::update_task_button(active_button_id, state = "busy")
      preview_plot_task$invoke(req)
      invisible(TRUE)
    }

    generate_preview_plot <- function(timeseries_id, force = TRUE) {
      target_id <- as.integer(timeseries_id)
      job <- upload_review_job(target_id)
      if (is.null(job)) {
        showNotification(
          "No upload data are available for plotting.",
          type = "message"
        )
        return(invisible(FALSE))
      }

      enqueued <- enqueue_preview_plots(target_id, force = force)
      if (!isTRUE(enqueued)) {
        return(invisible(FALSE))
      }
      run_next_preview_plot()
      invisible(TRUE)
    }

    observeEvent(preview_plot_task$result(), {
      result <- preview_plot_task$result()
      preview_plot_busy(FALSE)
      button_id <- active_preview_plot_button()
      if (!is.null(button_id)) {
        bslib::update_task_button(button_id, state = "ready")
        active_preview_plot_button(NULL)
      }

      signatures <- last_plot_signature()
      target_key <- as.character(as.integer(result$timeseries_id))
      if (!isTRUE(result$ok)) {
        showNotification(
          paste("Preview plot failed:", result$message),
          type = "error",
          duration = 10
        )
      } else {
        set_preview_plot(result$timeseries_id, result$plot)
        signatures[[target_key]] <- result$signature
        last_plot_signature(signatures)
      }
      session$onFlushed(
        function() {
          run_next_preview_plot()
        },
        once = TRUE
      )
    })

    preview_plot_stale <- function(timeseries_id) {
      target_key <- as.character(as.integer(timeseries_id))
      signatures <- last_plot_signature()
      if (is.null(signatures[[target_key]])) {
        return(FALSE)
      }
      current_sig <- tryCatch(
        current_plot_signature(timeseries_id),
        error = function(e) NULL
      )
      !is.null(current_sig) &&
        !isTRUE(all.equal(
          signatures[[target_key]],
          current_sig,
          check.attributes = FALSE
        ))
    }

    preview_plot_controls_ui <- function(job) {
      if (is.null(job)) {
        return(NULL)
      }

      target_id <- as.integer(job$timeseries_id)
      plotted <- preview_plot_available(target_id)
      stale <- preview_plot_stale(target_id)
      message <- if (!plotted) {
        "Click Generate plot to create this preview."
      } else if (isTRUE(stale)) {
        paste(
          "The upload data, classifications, or preview settings have",
          "changed since this plot was generated."
        )
      } else {
        NULL
      }

      div(
        style = "margin: 8px 0;",
        if (!is.null(message)) {
          div(
            class = if (isTRUE(stale)) {
              "alert alert-warning"
            } else {
              "alert alert-info"
            },
            style = "padding: 8px; margin-bottom: 8px;",
            message
          )
        },
        bslib::input_task_button(
          ns(generate_plot_input_id(target_id)),
          if (plotted) "Regenerate plot" else "Generate plot",
          icon = icon("refresh"),
          label_busy = "Generating...",
          class = if (isTRUE(stale)) "btn-warning" else "btn-default"
        )
      )
    }

    preview_delete_controls_ui <- function(job) {
      if (is.null(job)) {
        return(NULL)
      }

      target_id <- as.integer(job$timeseries_id)
      tz_name <- selected_offset_tz(input$preview_utc_offset)
      bounds <- uploaded_data_bounds(
        input$preview_utc_offset,
        active_job_data(target_id)
      )
      date_value <- if (is.null(bounds)) NULL else bounds$end_utc

      div(
        class = "well",
        style = "padding: 10px; margin-top: 10px;",
        tags$strong(
          "Delete rows from this plotted timeseries. This prevents rows from being uploaded to the database: use with caution and only when there is absolutely no foreseable use for the data such as pre/post deployment data. You can also apply a delete region *correction* to suppress data without deleting it (after upload) or grade it as unusable."
        ),
        tags$div(
          class = "text-muted small",
          paste("Cutoff datetime uses", tz_name, "to match the plot.")
        ),
        shinyWidgets::airDatepickerInput(
          ns(delete_cutoff_input_id(target_id)),
          "Delete data before/after datetime",
          value = date_value,
          range = FALSE,
          multiple = FALSE,
          timepicker = TRUE,
          update_on = "change",
          tz = air_datetime_widget_timezone(tz_name),
          minDate = if (is.null(bounds)) NULL else bounds$start_utc,
          maxDate = if (is.null(bounds)) NULL else bounds$end_utc,
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        div(
          actionButton(
            ns(delete_button_input_id("before", target_id)),
            "Delete rows before datetime"
          ) |>
            tooltip(
              "Only delete data that has no possible later use, such as pre/post deployment data. Data that has a non-zero chance of being useful later should be uploaded and can be suppressed using a delete region correction or graded/qualified appropriately."
            ),
          actionButton(
            ns(delete_button_input_id("after", target_id)),
            "Delete rows after datetime"
          ) |>
            tooltip(
              "Only delete data that has no possible later use, such as pre/post deployment data. Data that has a non-zero chance of being useful later should be uploaded and can be suppressed using a delete region correction or graded/qualified appropriately."
            )
        )
      )
    }

    delete_button_observers <- reactiveVal(character())
    observe({
      jobs <- upload_review_jobs()
      button_ids <- unlist(
        lapply(jobs, function(job) {
          target_id <- as.integer(job$timeseries_id)
          c(
            delete_button_input_id("before", target_id),
            delete_button_input_id("after", target_id)
          )
        }),
        use.names = FALSE
      )
      registered <- delete_button_observers()
      new_ids <- setdiff(button_ids, registered)
      for (button_id in new_ids) {
        local({
          id_local <- button_id
          mode <- if (grepl("^delete_before_datetime_", id_local)) {
            "before"
          } else {
            "after"
          }
          tsid <- as.integer(sub(
            "^delete_(before|after)_datetime_",
            "",
            id_local
          ))
          observeEvent(
            input[[id_local]],
            {
              apply_datetime_cutoff(tsid, mode)
            },
            ignoreInit = TRUE
          )
        })
      }
      if (length(new_ids) > 0) {
        delete_button_observers(c(registered, new_ids))
      }
    })

    generate_plot_button_observers <- reactiveVal(character())
    observe({
      jobs <- upload_review_jobs()
      button_ids <- vapply(
        jobs,
        function(job) {
          generate_plot_input_id(job$timeseries_id)
        },
        character(1)
      )
      registered <- generate_plot_button_observers()
      new_ids <- setdiff(button_ids, registered)
      for (button_id in new_ids) {
        local({
          id_local <- button_id
          tsid <- as.integer(sub("^generate_preview_plot_", "", id_local))
          observeEvent(
            input[[id_local]],
            {
              generate_preview_plot(tsid, force = TRUE)
            },
            ignoreInit = TRUE
          )
        })
      }
      if (length(new_ids) > 0) {
        generate_plot_button_observers(c(registered, new_ids))
      }
    })

    output$preview_plot_tabs <- renderUI({
      jobs <- upload_review_jobs()
      if (!isTRUE(multi_upload_active()) || length(jobs) <= 1) {
        job <- if (length(jobs) == 0) NULL else jobs[[1]]
        return(tagList(
          preview_plot_controls_ui(job),
          plotly::plotlyOutput(ns("data_preview")) |>
            shinycssloaders::withSpinner(
              type = 5,
              color = "#244C5A"
            ),
          preview_delete_controls_ui(job)
        ))
      }
      tabs <- lapply(jobs, function(job) {
        tabPanel(
          title = job$label,
          value = paste0("timeseries_", as.integer(job$timeseries_id)),
          preview_plot_controls_ui(job),
          plotly::plotlyOutput(
            ns(target_output_id("data_preview", job$timeseries_id))
          ) |>
            shinycssloaders::withSpinner(
              type = 5,
              color = "#244C5A"
            ),
          preview_delete_controls_ui(job)
        )
      })
      do.call(
        tabsetPanel,
        c(list(id = ns("preview_timeseries_tabset")), tabs)
      )
    })

    register_preview_plot <- function(output_id, get_timeseries_id) {
      force(output_id)
      force(get_timeseries_id)
      source <- ns(output_id)
      output[[output_id]] <- plotly::renderPlotly({
        target_id <- get_timeseries_id()
        req(target_id)
        preview <- preview_plot_value(target_id)
        req(preview)
        widget <- preview$widget
        widget$x$source <- source
        widget
      })

      # Plotly sends namespaced sources to the root session. Wait for an
      # actual event so unopened tabs do not try to read unregistered plots.
      event_id <- paste0("plotly_relayout-", source)
      observeEvent(
        session$rootScope()$input[[event_id]],
        {
          preview <- preview_plot_value(get_timeseries_id())
          req(length(preview$series))
          relayout <- plotly::event_data(
            "plotly_relayout",
            source = source,
            session = session,
            priority = "event"
          )
          # Plotly can emit a range as an array or as two indexed values.
          range_keys <- grep(
            "^xaxis[0-9]*\\.range$",
            names(relayout),
            value = TRUE
          )
          for (key in range_keys) {
            range <- relayout[[key]]
            if (length(range) == 2L) {
              relayout[paste0(key, c("[0]", "[1]"))] <- as.list(range)
            }
          }
          xlim <- YGwater:::viewport_ribbon_relayout_xlim(relayout)
          reset_x <- any(vapply(
            relayout[grepl("^xaxis[0-9]*\\.autorange$", names(relayout))],
            isTRUE,
            logical(1)
          ))
          if (is.null(xlim) && !reset_x) {
            return()
          }

          series <- lapply(
            unname(preview$series),
            add_cont_data_preview_points,
            xlim = xlim
          )
          plotly::plotlyProxy(output_id, session) |>
            plotly::plotlyProxyInvoke(
              "restyle",
              list(
                # The datetimes already include the selected display offset.
                # Date strings keep Plotly from applying the browser's offset.
                x = lapply(series, function(df) {
                  I(format(df$datetime, "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
                }),
                y = lapply(series, function(df) I(df$value))
              ),
              as.list(preview$trace_indices)
            )
        },
        ignoreInit = TRUE
      )
    }

    register_preview_plot("data_preview", active_preview_timeseries)
    registered_preview_ids <- integer()
    observe({
      ids <- vapply(
        upload_review_jobs(),
        function(job) {
          as.integer(job$timeseries_id)
        },
        integer(1)
      )
      new_ids <- setdiff(ids, registered_preview_ids)
      for (id in new_ids) {
        local({
          tsid <- id
          register_preview_plot(
            target_output_id("data_preview", tsid),
            function() tsid
          )
        })
      }
      registered_preview_ids <<- c(registered_preview_ids, new_ids)
    })

    current_upload_jobs <- function() {
      jobs <- upload_jobs()
      if (is.null(jobs) || length(jobs) == 0) {
        label <- paste("Timeseries", timeseries())
        meta <- selected_timeseries_meta()
        if (nrow(meta) == 1) {
          label <- add_cont_data_target_label(meta)
        }
        jobs <- list(list(
          timeseries_id = as.integer(timeseries()),
          label = label,
          data = data$df
        ))
      } else {
        active_idx <- which(vapply(
          jobs,
          function(job) {
            identical(as.integer(job$timeseries_id), as.integer(timeseries()))
          },
          logical(1)
        ))
        if (length(active_idx) > 0) {
          jobs[[active_idx[[1]]]]$data <- data$df
        }
      }

      jobs <- Filter(
        function(job) {
          checkbox_current_value(
            upload_include_input_id(job$timeseries_id),
            TRUE
          )
        },
        jobs
      )
      if (length(jobs) == 0) {
        return(jobs)
      }

      for (i in seq_along(jobs)) {
        target_id <- as.integer(jobs[[i]]$timeseries_id)
        jobs[[i]]$data <- apply_class_ranges_to_df(
          jobs[[i]]$data,
          class_ranges_for_target(target_id)
        )
      }
      jobs
    }

    validate_upload_jobs <- function() {
      if (is.null(timeseries())) {
        showNotification('Please select a timeseries first.', type = 'error')
        return(NULL)
      }
      if (!isTRUE(selected_timeseries_is_basic())) {
        showNotification(
          'Data can only be added directly to Basic timeseries. Select a Basic member source timeseries first.',
          type = 'error',
          duration = 8
        )
        return(NULL)
      }
      if (is.null(input$owner) || is.null(input$contributor)) {
        showNotification(
          'Please select owner and contributor organizations.',
          type = 'error'
        )
        return(NULL)
      }

      jobs <- current_upload_jobs()
      if (length(jobs) == 0) {
        showNotification(
          'No upload targets are selected for upload.',
          type = 'error'
        )
        return(NULL)
      }

      for (i in seq_along(jobs)) {
        df <- jobs[[i]]$data
        label <- jobs[[i]]$label
        if (nrow(df) == 0) {
          showNotification(
            paste(label, "has an empty data table."),
            type = 'error'
          )
          return(NULL)
        }

        parsed_datetime <- table_datetimes_to_utc(df$datetime, input$UTC_offset)
        if (any(is.na(parsed_datetime))) {
          bad_values <- unique(trimws(as.character(
            df$datetime[is.na(parsed_datetime)]
          )))
          bad_values <- bad_values[!is.na(bad_values) & nzchar(bad_values)]
          bad_preview <- if (length(bad_values)) {
            paste(head(bad_values, 5), collapse = ", ")
          } else {
            "blank datetime value(s)"
          }
          showNotification(
            paste0(
              label,
              ": datetime column has ",
              sum(is.na(parsed_datetime)),
              " value(s) that could not be parsed. Examples: ",
              bad_preview,
              ". Expected formats include YYYY-MM-DD, YYYY-MM-DD HH:MM, or ISO 8601 timestamps."
            ),
            type = 'error',
            duration = 12
          )
          return(NULL)
        }
        df$datetime <- parsed_datetime

        duplicated_rows <- duplicated(df[, c("datetime", "value")])
        if (any(duplicated_rows)) {
          df <- df[!duplicated_rows, , drop = FALSE]
          parsed_datetime <- df$datetime
          showNotification(
            paste0(
              label,
              ": ",
              sum(duplicated_rows),
              ' duplicated row(s) were removed.'
            ),
            type = 'message',
            duration = 8
          )
        }

        parsed_value <- suppressWarnings(as.numeric(df$value))
        if (any(is.na(parsed_value))) {
          showNotification(
            paste(
              label,
              'value column must be numeric with no missing values.'
            ),
            type = 'error',
            duration = 8
          )
          return(NULL)
        }

        duplicated_datetimes <- parsed_datetime[duplicated(parsed_datetime)]
        if (length(duplicated_datetimes) > 0) {
          showNotification(
            paste0(
              label,
              ': there is more than one value for ',
              paste(
                unique(format(duplicated_datetimes, "%Y-%m-%d %H:%M:%S")),
                collapse = ', '
              )
            ),
            type = 'error',
            duration = 10
          )
          return(NULL)
        }

        df$value <- parsed_value
        df$owner <- as.integer(input$owner)
        df$contributor <- as.integer(input$contributor)
        df$no_source_update <- data.table::fifelse(
          input$no_source_update == "yes",
          TRUE,
          FALSE
        )
        prepared_notes <- tryCatch(
          add_cont_data_prepare_notes(
            get_note_ranges(jobs[[i]]$timeseries_id),
            no_source_update = identical(input$no_source_update, "yes")
          ),
          error = function(e) e
        )
        if (inherits(prepared_notes, "error")) {
          showNotification(
            paste(label, conditionMessage(prepared_notes), sep = ": "),
            type = "error",
            duration = 10
          )
          return(NULL)
        }
        if (nrow(prepared_notes) > 0L) {
          outside <- which(
            prepared_notes$start_dt < min(parsed_datetime) |
              prepared_notes$end_dt > max(parsed_datetime)
          )
          if (length(outside) > 0L) {
            showNotification(
              paste0(
                label,
                ": note range row(s) ",
                paste(outside, collapse = ", "),
                " must stay within the uploaded data range."
              ),
              type = "error",
              duration = 10
            )
            return(NULL)
          }
        }
        jobs[[i]]$notes <- prepared_notes
        jobs[[i]]$data <- df

        if (
          identical(
            as.integer(jobs[[i]]$timeseries_id),
            as.integer(timeseries())
          )
        ) {
          data$parsed_datetime <- parsed_datetime
          data$parsed_value <- parsed_value
        }
      }

      jobs
    }

    # function to check data validity before upload
    check_fx <- function() {
      jobs <- validate_upload_jobs()
      if (is.null(jobs)) {
        upload_validation$jobs <- NULL
        return(FALSE)
      }
      upload_validation$jobs <- jobs
      TRUE
    }

    new_deployment_card <- function(id, timeseries_ids = integer(), targets) {
      selected_targets <- targets[
        targets$timeseries_id %in% as.integer(timeseries_ids),
        ,
        drop = FALSE
      ]
      starts <- selected_targets$file_start[!is.na(selected_targets$file_start)]
      ends <- selected_targets$file_end[!is.na(selected_targets$file_end)]
      list(
        id = as.integer(id),
        instrument_id = NA_integer_,
        timeseries_ids = as.integer(timeseries_ids),
        start_datetime = if (length(starts)) {
          min(starts)
        } else {
          as.POSIXct(NA, tz = "UTC")
        },
        end_datetime = if (length(ends)) {
          max(ends)
        } else {
          as.POSIXct(NA, tz = "UTC")
        },
        note = ""
      )
    }

    start_deployment_plan <- function() {
      targets <- deployment_target_rows()
      if (!nrow(targets)) {
        showNotification(
          "Map a file and select at least one upload target before preparing deployment groups.",
          type = "error",
          duration = 10
        )
        return(invisible(NULL))
      }
      if (!isTRUE(deployment_state$access_checked)) {
        load_deployment_access()
      }
      if (!isTRUE(deployment_state$can_create)) {
        showNotification(
          "This account does not have the privileges needed to create deployment records.",
          type = "error",
          duration = 12
        )
        return(invisible(NULL))
      }

      groups <- split(seq_len(nrow(targets)), deployment_context_key(targets))
      plan <- lapply(seq_along(groups), function(i) {
        rows <- targets[groups[[i]], , drop = FALSE]
        new_deployment_card(i, rows$timeseries_id, targets)
      })
      deployment_plan(plan)
      deployment_state$saved <- FALSE
      deployment_state$saved_ids <- integer()
      invisible(NULL)
    }

    collect_deployment_plan <- function() {
      cards <- deployment_plan()
      targets <- deployment_target_rows()
      if (!length(cards)) {
        stop("Create at least one deployment group first.")
      }
      if (!nrow(targets)) {
        stop(
          "The staged upload targets are no longer available. Map the file again."
        )
      }

      values <- lapply(cards, function(card) {
        id <- as.integer(card$id)
        instrument_id <- suppressWarnings(as.integer(
          input[[paste0("deployment_instrument_", id)]]
        ))
        if (length(instrument_id) != 1L || is.na(instrument_id)) {
          stop(paste("Choose an instrument for deployment group", id, "."))
        }
        timeseries_ids <- suppressWarnings(as.integer(
          input[[paste0("deployment_timeseries_", id)]]
        ))
        timeseries_ids <- sort(unique(timeseries_ids[!is.na(timeseries_ids)]))
        if (!length(timeseries_ids)) {
          stop(paste(
            "Select at least one timeseries for deployment group",
            id,
            "."
          ))
        }
        if (!all(timeseries_ids %in% targets$timeseries_id)) {
          stop(paste(
            "Deployment group",
            id,
            "contains a target that is no longer included in the staged upload."
          ))
        }

        start_datetime <- scalar_display_datetime_to_utc(
          input[[paste0("deployment_start_", id)]],
          deployment_timezone_value()
        )
        if (is.na(start_datetime)) {
          stop(paste("Enter a deployment start time for group", id, "."))
        }
        has_end <- isTRUE(input[[paste0("deployment_has_end_", id)]])
        end_datetime <- if (has_end) {
          scalar_display_datetime_to_utc(
            input[[paste0("deployment_end_", id)]],
            deployment_timezone_value()
          )
        } else {
          empty_utc_datetime()
        }
        if (has_end && is.na(end_datetime)) {
          stop(paste("Enter a recovery time for deployment group", id, "."))
        }
        if (!is.na(end_datetime) && end_datetime <= start_datetime) {
          stop(paste(
            "Recovery time must be after the start time in group",
            id,
            "."
          ))
        }

        assigned_targets <- targets[
          match(timeseries_ids, targets$timeseries_id),
          ,
          drop = FALSE
        ]
        context_columns <- c("location_id", "sub_location_id", "z_id")
        same_context <- vapply(
          context_columns,
          function(column) {
            values <- assigned_targets[[column]]
            all(
              (is.na(values) & is.na(values[[1L]])) |
                (!is.na(values) & !is.na(values[[1L]]) & values == values[[1L]])
            )
          },
          logical(1)
        )
        if (!all(same_context)) {
          stop(paste(
            "Timeseries in deployment group",
            id,
            "must share one location, sub-location, and elevation/depth."
          ))
        }
        location_id <- as.integer(assigned_targets$location_id[[1L]])
        sub_location_id <- as.integer(assigned_targets$sub_location_id[[1L]])
        z_id <- as.integer(assigned_targets$z_id[[1L]])
        if (is.na(location_id)) {
          stop(paste("A location is missing for deployment group", id, "."))
        }
        note <- trimws(as.character(input[[paste0("deployment_note_", id)]]))
        if (!length(note) || is.na(note) || !nzchar(note)) {
          note <- NA_character_
        }

        list(
          plan_id = id,
          instrument_id = instrument_id,
          location_id = location_id,
          sub_location_id = sub_location_id,
          z_id = z_id,
          timeseries_ids = timeseries_ids,
          start_datetime = start_datetime,
          end_datetime = end_datetime,
          note = note,
          metadata = list(
            NA_integer_,
            NA_integer_,
            NA_character_,
            NA_character_,
            NA_integer_,
            NA_real_,
            NA_real_,
            NA_integer_
          )
        )
      })

      active_instruments <- deployment_state$instruments$instrument_id[
        is.na(deployment_state$instruments$date_retired)
      ]
      if (
        any(
          !vapply(
            values,
            function(x) x$instrument_id %in% active_instruments,
            logical(1)
          )
        )
      ) {
        stop(
          "Choose an active instrument. Retired instruments cannot be deployed."
        )
      }

      plan_rows <- lapply(values, function(value) {
        instrument_deployment_plan_from_values(value, plan_id = value$plan_id)
      })
      plan <- do.call(rbind, plan_rows)
      if (nrow(plan) > 1L) {
        for (i in seq_len(nrow(plan) - 1L)) {
          for (j in seq.int(i + 1L, nrow(plan))) {
            overlap <- instrument_deployment_ranges_overlap(
              plan$start_datetime[[i]],
              plan$end_datetime[[i]],
              plan$start_datetime[[j]],
              plan$end_datetime[[j]]
            )
            if (!overlap) {
              next
            }
            shared_timeseries <- intersect(
              plan$timeseries_ids[[i]],
              plan$timeseries_ids[[j]]
            )
            if (plan$instrument_id[[i]] == plan$instrument_id[[j]]) {
              stop(paste(
                "Deployment groups",
                plan$plan_id[[i]],
                "and",
                plan$plan_id[[j]],
                "use the same instrument at overlapping times. Combine their timeseries or correct the dates."
              ))
            }
            if (length(shared_timeseries)) {
              stop(paste(
                "Timeseries",
                paste(shared_timeseries, collapse = ", "),
                "is assigned to overlapping deployment groups. End the earlier deployment before starting the next one."
              ))
            }
          }
        }
      }
      list(values = values, plan = plan)
    }

    insert_deployment_plan_records <- function(values) {
      ids <- integer(length(values))
      for (i in seq_along(values)) {
        value <- values[[i]]
        ids[[i]] <- instrument_deployment_insert(
          session$userData$AquaCache,
          value
        )
        instrument_deployment_add_timeseries(
          session$userData$AquaCache,
          ids[[i]],
          value$timeseries_ids
        )
      }
      ids
    }

    mark_deployment_plan_saved <- function(metadata_ids) {
      deployment_state$saved_ids <- metadata_ids
      deployment_state$saved <- TRUE
      deployment_conflict_state$conflicts <- NULL
      showNotification(
        paste(
          "Saved deployment record(s)",
          paste(paste0("#", metadata_ids), collapse = ", "),
          "and linked their timeseries."
        ),
        type = "message",
        duration = 12
      )
      invisible(metadata_ids)
    }

    save_deployment_plan <- function() {
      collected <- collect_deployment_plan()
      existing_conflicts <- instrument_deployment_find_conflicts(
        session$userData$AquaCache,
        collected$plan
      )
      if (nrow(existing_conflicts)) {
        instrument_deployment_stop_for_conflicts(existing_conflicts)
      }
      metadata_ids <- instrument_deployment_with_guard(
        session$userData$AquaCache,
        collected$plan,
        action = function() {
          insert_deployment_plan_records(collected$values)
        }
      )
      mark_deployment_plan_saved(metadata_ids)
    }

    recover_conflicting_deployment_and_retry <- function() {
      collected <- collect_deployment_plan()
      conflicts <- deployment_conflict_state$conflicts
      if (is.null(conflicts) || !nrow(conflicts)) {
        stop(
          "The deployment conflict details have expired. Save the plan again."
        )
      }
      metadata_id <- suppressWarnings(as.integer(
        input$recover_conflict_metadata_id
      ))
      if (length(metadata_id) != 1L || is.na(metadata_id)) {
        stop("Choose an active deployment to recover.")
      }
      current_conflicts <- instrument_deployment_find_conflicts(
        session$userData$AquaCache,
        collected$plan
      )
      selected_conflicts <- current_conflicts[
        current_conflicts$metadata_id == metadata_id,
        ,
        drop = FALSE
      ]
      if (!nrow(selected_conflicts)) {
        stop(
          "That deployment no longer overlaps this plan. Save the plan again."
        )
      }
      existing_instrument_id <- selected_conflicts$existing_instrument_id[[1L]]
      if (
        is.na(existing_instrument_id) ||
          any(is.na(selected_conflicts$proposed_instrument_id)) ||
          any(
            selected_conflicts$proposed_instrument_id == existing_instrument_id
          )
      ) {
        stop(
          "Use the existing deployment record when the instrument is already in this plan."
        )
      }
      recover_before <- min(selected_conflicts$proposed_start_datetime)
      existing_start <- selected_conflicts$existing_start_datetime[[1L]]
      recovery_datetime <- scalar_display_datetime_to_utc(
        input$recover_conflict_time,
        deployment_timezone_value()
      )
      if (is.na(recovery_datetime)) {
        stop("Enter a recovery time for the earlier deployment.")
      }
      if (recovery_datetime <= existing_start) {
        stop("Recovery time must be after the earlier deployment start.")
      }
      if (recovery_datetime > recover_before) {
        stop(paste(
          "Recovery time must be no later than",
          format(recover_before, "%Y-%m-%d %H:%M UTC", tz = "UTC"),
          "to prevent overlap with this upload."
        ))
      }

      existing_records <- instrument_deployment_existing_records(
        session$userData$AquaCache,
        collected$plan
      )
      associated_timeseries_ids <- unique(existing_records$timeseries_id[
        existing_records$metadata_id == metadata_id &
          !is.na(existing_records$timeseries_id)
      ])
      transaction_result <- DBI::dbWithTransaction(
        session$userData$AquaCache,
        {
          instrument_deployment_acquire_locks(
            session$userData$AquaCache,
            collected$plan,
            instrument_ids = existing_instrument_id,
            timeseries_ids = associated_timeseries_ids
          )
          current_record <- DBI::dbGetQuery(
            session$userData$AquaCache,
            "SELECT instrument_id, start_datetime, end_datetime
             FROM public.locations_metadata_instruments
             WHERE metadata_id = $1
             FOR UPDATE",
            params = list(metadata_id)
          )
          if (nrow(current_record) != 1L) {
            stop(
              "The selected deployment could not be found. Reload and try again."
            )
          }
          if (!is.na(current_record$end_datetime[[1L]])) {
            stop(
              "That deployment has already been recovered. Save the plan again."
            )
          }
          if (
            as.integer(current_record$instrument_id[[1L]]) !=
              existing_instrument_id
          ) {
            stop("The selected deployment changed. Save the plan again.")
          }
          recovery_datetime <- as.POSIXct(recovery_datetime, tz = "UTC")
          current_start <- as.POSIXct(
            current_record$start_datetime[[1L]],
            tz = "UTC"
          )
          if (
            recovery_datetime <= current_start ||
              recovery_datetime > recover_before
          ) {
            stop(
              "The recovery time is no longer valid for the current deployment plan."
            )
          }
          updated <- DBI::dbExecute(
            session$userData$AquaCache,
            "UPDATE public.locations_metadata_instruments
             SET end_datetime = $1
             WHERE metadata_id = $2 AND end_datetime IS NULL",
            params = list(recovery_datetime, metadata_id)
          )
          if (updated != 1L) {
            stop(
              "The deployment was changed by another user. Save the plan again."
            )
          }

          remaining_conflicts <- instrument_deployment_find_conflicts(
            session$userData$AquaCache,
            collected$plan
          )
          metadata_ids <- if (!nrow(remaining_conflicts)) {
            insert_deployment_plan_records(collected$values)
          } else {
            integer()
          }
          list(
            remaining_conflicts = remaining_conflicts,
            metadata_ids = metadata_ids
          )
        }
      )
      if (length(transaction_result$metadata_ids)) {
        mark_deployment_plan_saved(transaction_result$metadata_ids)
        removeModal()
      } else {
        showNotification(
          paste0(
            "Recovered deployment #",
            metadata_id,
            ". Review the remaining overlaps below."
          ),
          type = "message",
          duration = 10
        )
        show_deployment_conflict_modal(transaction_result$remaining_conflicts)
      }
      invisible(transaction_result)
    }

    observeEvent(
      input$start_deployment_plan,
      {
        tryCatch(
          start_deployment_plan(),
          error = function(e) {
            showNotification(
              paste(
                "Unable to prepare the deployment plan:",
                conditionMessage(e)
              ),
              type = "error",
              duration = 12
            )
          }
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$add_deployment_group,
      {
        plan <- deployment_plan()
        targets <- deployment_target_rows()
        next_id <- if (length(plan)) {
          max(vapply(plan, `[[`, integer(1), "id")) + 1L
        } else {
          1L
        }
        plan[[length(plan) + 1L]] <- new_deployment_card(
          next_id,
          integer(),
          targets
        )
        deployment_plan(plan)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$remove_last_deployment,
      {
        plan <- deployment_plan()
        if (length(plan)) {
          deployment_plan(plan[-length(plan)])
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$save_deployment_plan,
      {
        tryCatch(
          save_deployment_plan(),
          error = function(e) {
            conflict_message <- conditionMessage(e)
            if (inherits(e, "instrument_deployment_conflict")) {
              show_deployment_conflict_modal(e$conflicts)
            } else {
              showNotification(
                conflict_message,
                type = "error",
                duration = 12
              )
            }
          }
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$recover_conflict_and_retry,
      {
        tryCatch(
          recover_conflicting_deployment_and_retry(),
          error = function(e) {
            showNotification(
              conditionMessage(e),
              type = "error",
              duration = 12
            )
          }
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$open_deployment_editor,
      {
        removeModal()
        outputs$change_tab <- "deploy_recover"
      },
      ignoreInit = TRUE
    )

    empty_continuous_upload_df <- function() {
      data.frame(
        datetime = character(),
        value = numeric(),
        grade = character(),
        approval = character(),
        qualifier = character(),
        stringsAsFactors = FALSE
      )
    }

    reset_upload_state <- function() {
      clear_deployment_plan()
      data$df <- empty_continuous_upload_df()
      data$parsed_datetime <- NULL
      data$parsed_value <- NULL
      upload_jobs(NULL)
      upload_validation$jobs <- NULL
      unit_conversion_state$previous_values <- list()
      unit_conversion_state$previous_label <- list()
      class_ranges$grade <- class_ranges$grade[0, , drop = FALSE]
      class_ranges$approval <- class_ranges$approval[0, , drop = FALSE]
      class_ranges$qualifier <- class_ranges$qualifier[0, , drop = FALSE]
      target_class_ranges$grade <- list()
      target_class_ranges$approval <- list()
      target_class_ranges$qualifier <- list()
      note_ranges(empty_note_range_df())
      target_note_ranges(list())
      clear_all_preview_plots()
      plot_generation_status(NULL)
      preview_plot_busy(FALSE)
      active_preview_plot_button(NULL)
      preview_plot_queue(empty_preview_queue())
      refresh_data_table()
    }

    format_qc_rule_argument <- function(argument, values) {
      value <- values[[argument$name]]
      if (is.null(value)) {
        value <- argument$default
      }
      if (is.null(value)) {
        return(NULL)
      }
      if (is.logical(value)) {
        value <- ifelse(value, "yes", "no")
      }
      label <- argument$label
      if (is.null(label) || !nzchar(label)) {
        label <- argument$name
      }
      units <- argument$units
      if (!is.null(units) && nzchar(units)) {
        units <- paste0(" ", units)
      } else {
        units <- ""
      }
      paste0(label, ": ", paste(as.character(value), collapse = ", "), units)
    }

    qc_rule_ui <- function(rule) {
      schema <- rule$argument_schema[[1L]]
      values <- rule$rule_args[[1L]]
      arguments <- schema$arguments
      configured <- if (length(arguments)) {
        Filter(
          Negate(is.null),
          lapply(arguments, format_qc_rule_argument, values = values)
        )
      } else {
        character()
      }
      outputs <- as.character(unlist(rule$emits[[1L]], use.names = FALSE))
      tags$li(
        tags$strong(paste0(
          rule$rule_fx[[1L]],
          " v",
          rule$rule_version[[1L]],
          ": "
        )),
        rule$description[[1L]],
        if (!is.na(rule$note[[1L]]) && nzchar(rule$note[[1L]])) {
          tags$div(
            class = "text-muted small",
            paste("Upload rule note:", rule$note[[1L]])
          )
        },
        if (length(outputs)) {
          tags$div(
            class = "text-muted small",
            paste("Qualifier code(s):", paste(outputs, collapse = ", "))
          )
        },
        if (length(configured)) {
          tags$div(
            class = "text-muted small",
            paste("Configured behavior:", paste(configured, collapse = "; "))
          )
        }
      )
    }

    upload_qc_rules_ui <- function(req) {
      tags$div(
        tags$strong("Automatic QC: "),
        "Active rules run on these timeseries as part of this upload, before the upload transaction commits. QC runs only where approval is unknown (UNK), unspecified (UNS), or not reviewed (N); other approval levels are preserved and skipped. Screened readings receive approval S (auto screened, no human review). Rule descriptions and configured outputs come from the database.",
        tags$ul(lapply(req$jobs, function(job) {
          target_id <- as.character(as.integer(job$timeseries_id))
          rules <- req$qc_rules[[target_id]]
          if (inherits(rules, "error")) {
            return(tags$li(
              tags$strong(job$label, ": "),
              paste("Could not load rule assignments:", conditionMessage(rules))
            ))
          }
          rules <- rules[rules$active & rules$enabled, , drop = FALSE]
          if (!nrow(rules)) {
            return(tags$li(
              tags$strong(job$label, ": "),
              "No active automatic QC rules are assigned."
            ))
          }
          tags$li(
            tags$strong(job$label, ":"),
            tags$ul(lapply(seq_len(nrow(rules)), function(i) {
              qc_rule_ui(rules[i, , drop = FALSE])
            }))
          )
        }))
      )
    }

    build_upload_request <- function(overwrite) {
      req(upload_validation$jobs)
      jobs <- upload_validation$jobs
      qc_rules <- lapply(jobs, function(job) {
        tryCatch(
          AquaCache::getTimeseriesQCRules(
            con = session$userData$AquaCache,
            timeseries_id = as.integer(job$timeseries_id)
          ),
          error = function(e) e
        )
      })
      names(qc_rules) <- vapply(
        jobs,
        function(job) as.character(as.integer(job$timeseries_id)),
        character(1)
      )

      list(
        jobs = jobs,
        qc_rules = qc_rules,
        overwrite = overwrite,
        config = session$userData$config
      )
    }

    upload_task <- ExtendedTask$new(function(req) {
      mirai::mirai(
        {
          warnings <- character()
          messages <- character()

          tryCatch(
            {
              con <- YGwater::AquaConnect(
                name = req$config$dbName,
                host = req$config$dbHost,
                port = req$config$dbPort,
                username = req$config$dbUser,
                password = req$config$dbPass,
                silent = TRUE
              )
              on.exit(DBI::dbDisconnect(con), add = TRUE)

              DBI::dbBegin(con)
              committed <- FALSE
              on.exit(
                {
                  if (!committed) {
                    try(DBI::dbRollback(con), silent = TRUE)
                  }
                },
                add = TRUE
              )

              for (job in req$jobs) {
                withCallingHandlers(
                  {
                    AquaCache::addNewContinuous(
                      tsid = job$timeseries_id,
                      df = job$data,
                      con = con,
                      overwrite = req$overwrite
                    )
                    if (nrow(job$notes) > 0L) {
                      note_ids <- AquaCache::adjust_note(
                        con = con,
                        timeseries_id = job$timeseries_id,
                        data = job$notes
                      )
                      if (length(note_ids) != nrow(job$notes)) {
                        detail <- if (length(warnings) > 0L) {
                          warnings[[length(warnings)]]
                        } else {
                          "One or more note ranges could not be saved."
                        }
                        stop(detail)
                      }
                    }
                  },
                  warning = function(w) {
                    warnings <<- c(
                      warnings,
                      paste(job$label, conditionMessage(w), sep = ": ")
                    )
                    invokeRestart("muffleWarning")
                  },
                  message = function(m) {
                    messages <<- c(
                      messages,
                      paste(job$label, conditionMessage(m), sep = ": ")
                    )
                    invokeRestart("muffleMessage")
                  }
                )
              }
              DBI::dbCommit(con)
              committed <- TRUE

              list(
                ok = TRUE,
                overwrite = req$overwrite,
                n_jobs = length(req$jobs),
                n_notes = sum(vapply(
                  req$jobs,
                  function(job) nrow(job$notes),
                  integer(1)
                )),
                warnings = unique(warnings),
                messages = unique(messages)
              )
            },
            error = function(e) {
              list(
                ok = FALSE,
                message = conditionMessage(e)
              )
            }
          )
        },
        req = req,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("upload") |>
      bslib::bind_task_button("upload_overwrite_all") |>
      bslib::bind_task_button("upload_overwrite_some") |>
      bslib::bind_task_button("confirm_upload_reminder")

    pending_upload_request <- reactiveVal(NULL)

    set_upload_action_buttons_enabled <- function(enabled = TRUE) {
      button_ids <- c(
        "upload",
        "upload_overwrite_all",
        "upload_overwrite_some"
      )
      for (button_id in button_ids) {
        if (isTRUE(enabled)) {
          shinyjs::enable(button_id)
        } else {
          shinyjs::disable(button_id)
        }
      }
    }

    show_upload_reminder_modal <- function(req) {
      target_labels <- vapply(
        req$jobs,
        function(job) job$label,
        character(1)
      )
      note_count <- sum(vapply(
        req$jobs,
        function(job) nrow(job$notes),
        integer(1)
      ))
      showModal(modalDialog(
        title = "Confirm upload details",
        tags$p(
          "Before uploading these data to AquaCache, confirm:"
        ),
        tags$ol(
          tags$li(
            tags$strong("UTC offset: "),
            "the data are being interpreted with the correct UTC offset.",
            tags$div(
              class = "text-muted small",
              paste("Current selection:", selected_offset_tz(input$UTC_offset))
            )
          ),
          tags$li(
            tags$strong("Units: "),
            "the values are already in, or have been converted to, the units expected by the database for the selected timeseries."
          ),
          tags$li(upload_qc_rules_ui(req)),
          if (note_count > 0L) {
            tags$li(
              tags$strong("Notes: "),
              paste(
                note_count,
                if (note_count == 1L) "note range will" else "note ranges will",
                "be saved with this upload."
              )
            )
          }
        ),
        tags$div(
          class = "text-muted small",
          tags$strong("Upload target(s):"),
          tags$ul(lapply(target_labels, tags$li))
        ),
        easyClose = FALSE,
        footer = tagList(
          actionButton(
            ns("cancel_upload_reminder"),
            "Cancel",
            class = "btn-default"
          ),
          bslib::input_task_button(
            ns("confirm_upload_reminder"),
            "Upload data",
            label_busy = "Uploading...",
            class = "btn-primary"
          )
        )
      ))
    }

    invoke_upload_task <- function(overwrite) {
      check <- check_fx()
      if (!check) {
        return()
      }

      req <- build_upload_request(overwrite)
      pending_upload_request(req)
      set_upload_action_buttons_enabled(FALSE)
      show_upload_reminder_modal(req)
    }

    observeEvent(input$upload, {
      invoke_upload_task("no")
    })

    observeEvent(input$cancel_upload_reminder, {
      pending_upload_request(NULL)
      removeModal()
      set_upload_action_buttons_enabled(TRUE)
    })

    observeEvent(input$confirm_upload_reminder, {
      req <- pending_upload_request()
      if (is.null(req)) {
        removeModal()
        set_upload_action_buttons_enabled(TRUE)
        return()
      }
      pending_upload_request(NULL)
      upload_task$invoke(req)
    })

    observeEvent(upload_task$result(), {
      result <- upload_task$result()
      removeModal()
      set_upload_action_buttons_enabled(TRUE)

      if (!isTRUE(result$ok)) {
        showNotification(
          paste('Upload failed:', result$message),
          type = 'error',
          duration = 10
        )
        return()
      }

      if (length(result$warnings)) {
        showNotification(
          paste('Warning on upload:', paste(result$warnings, collapse = " ")),
          type = 'warning',
          duration = 10
        )
      }
      if (length(result$messages)) {
        showNotification(
          paste('Message on upload:', paste(result$messages, collapse = " ")),
          type = 'message',
          duration = 8
        )
      }

      notification <- switch(
        result$overwrite,
        all = 'Data added with overwrite.',
        conflict = 'Data added with selective overwrite.',
        'Data added.'
      )
      if (!is.null(result$n_jobs) && result$n_jobs > 1) {
        notification <- paste0(
          notification,
          " Uploaded ",
          result$n_jobs,
          " timeseries."
        )
      }
      if (!is.null(result$n_notes) && result$n_notes > 0L) {
        notification <- paste0(
          notification,
          " Saved ",
          result$n_notes,
          if (result$n_notes == 1L) " note range." else " note ranges."
        )
      }
      showNotification(notification, type = 'message')
      reset_upload_state()
    })

    observeEvent(input$upload_overwrite_all, {
      check <- check_fx()
      if (!check) {
        return()
      }
      # Show a modal dialog to confirm overwritting all points in time range of new data
      showModal(modalDialog(
        title = 'Confirm Overwrite',
        'This will overwrite all points in the time range of the new data, including any points that do not conflict with the new data (if any). Are you sure?',
        easyClose = TRUE,
        footer = tagList(
          modalButton('Cancel'),
          actionButton(
            ns('confirm_overwrite_all'),
            'Confirm Overwrite',
            class = 'btn-danger'
          )
        )
      ))
    })
    observeEvent(input$confirm_overwrite_all, {
      removeModal() # Close the modal dialog
      invoke_upload_task("all")
    })

    observeEvent(input$upload_overwrite_some, {
      check <- check_fx()
      if (!check) {
        return()
      }
      # Show a modal dialog to confirm overwriting conflicting points only
      showModal(modalDialog(
        title = 'Confirm Selective Overwrite',
        'This will overwrite only the points in the new data that conflict with existing points in the time range of the new data. Are you sure?',
        easyClose = TRUE,
        footer = tagList(
          modalButton('Cancel'),
          actionButton(
            ns('confirm_overwrite_some'),
            'Confirm Selective Overwrite',
            class = 'btn-warning'
          )
        )
      ))
    })
    observeEvent(input$confirm_overwrite_some, {
      removeModal() # Close the modal dialog
      invoke_upload_task("conflict")
    })

    return(outputs)
  }) # End of moduleServer
}
