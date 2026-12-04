# UI and server code for reviewing and editing continuous data attributes

continuousDataReviewUI <- function(id) {
  ns <- NS(id)

  tagList(
    YGwater:::shiny_ui_ready(ns("ui_ready")),
    tags$style(
      HTML(sprintf(
        "\n      #%s.accordion {\n        --bs-accordion-bg:          #FFFCF5;\n        --bs-accordion-btn-bg:      #FBE5B2;\n        --bs-accordion-active-bg:   #FBE5B2;\n      }\n    ",
        ns("accordion_ts")
      )),
      HTML(sprintf(
        "\n      #%s.accordion {\n        --bs-accordion-bg:          #E5F4F6;\n        --bs-accordion-btn-bg:      #0097A9;\n        --bs-accordion-active-bg:   #0097A9;\n      }\n    ",
        ns("accordion_review")
      )),
      HTML(sprintf(
        "\n      #%s.accordion {\n        --bs-accordion-bg:          #F1F4E5;\n        --bs-accordion-btn-bg:      #7A9A01;\n        --bs-accordion-active-bg:   #7A9A01;\n      }\n    ",
        ns("accordion_manage")
      ))
    ),
    page_fluid(
      uiOutput(ns("banner")),
      accordion(
        id = ns("accordion_ts"),
        open = "ts_panel",
        accordion_panel(
          id = ns("ts_panel"),
          title = "Timeseries selection",
          p(
            class = "text-muted",
            "Select a timeseries to review its raw and corrected values. The plot opens on the latest year of available data."
          ),
          DT::DTOutput(ns("ts_table"))
        )
      ),
      accordion(
        id = ns("accordion_review"),
        open = FALSE,
        accordion_panel(
          id = ns("review_panel"),
          title = "Review data and choose a date range",
          fluidRow(
            column(
              width = 4,
              selectizeInput(
                ns("timezone"),
                "Display and input timezone",
                choices = input_timezone_choices(),
                selected = default_input_timezone(),
                multiple = FALSE,
                width = "100%"
              ),
              shinyWidgets::airDatepickerInput(
                ns("start_dt"),
                "Review start datetime",
                value = NULL,
                range = FALSE,
                multiple = FALSE,
                timepicker = TRUE,
                update_on = "change",
                tz = air_datetime_widget_timezone(default_input_timezone()),
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 15,
                  timeFormat = "HH:mm"
                )
              ),
              actionButton(
                ns("pick_start_dt"),
                "Pick start from plot",
                class = "btn-outline-primary btn-sm w-100 mb-2"
              ),
              shinyWidgets::airDatepickerInput(
                ns("end_dt"),
                "Review end datetime",
                value = NULL,
                range = FALSE,
                multiple = FALSE,
                timepicker = TRUE,
                update_on = "change",
                tz = air_datetime_widget_timezone(default_input_timezone()),
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 15,
                  timeFormat = "HH:mm"
                )
              ),
              actionButton(
                ns("pick_end_dt"),
                "Pick end from plot",
                class = "btn-outline-primary btn-sm w-100 mb-2"
              ),
              actionButton(
                ns("pick_range_dt"),
                "Drag range on plot",
                class = "btn-outline-primary btn-sm w-100 mb-2"
              ),
              actionButton(
                ns("clear_review_range"),
                "Clear review range",
                class = "btn-outline-secondary btn-sm w-100 mb-2"
              ),
              div(
                class = "text-muted small",
                textOutput(ns("range_feedback"))
              ),
              p(
                class = "text-muted small mt-2",
                "The review range filters the overlapping-records list and shades the plot. It does not set the dates saved with a grade, approval, qualifier, or correction. Set saved dates in the record form below."
              ),
              div(
                class = "text-muted small mt-2",
                textOutput(ns("click_feedback"))
              ),
              hr(),
              checkboxInput(
                ns("show_attribute_bands"),
                "Show grades, approvals, qualifiers, and corrections",
                value = TRUE
              ),
              selectizeInput(
                ns("historic_range_period"),
                "Historic range",
                choices = c(
                  "None" = "none",
                  "All years" = "full",
                  "Past 30 years" = "30yr"
                ),
                selected = "30yr",
                multiple = FALSE,
                width = "100%"
              ),
              checkboxInput(
                ns("show_field_readings"),
                "Show field readings",
                value = TRUE
              ),
              checkboxInput(
                ns("show_lab_readings"),
                "Show laboratory readings",
                value = FALSE
              ),
              checkboxInput(
                ns("show_instrument_events"),
                "Show instrument checks / calibrations",
                value = TRUE
              ),
              hr(),
              actionButton(ns("last_year"), label = "Show latest year"),
              actionButton(ns("entire_ts"), label = "Show full timeseries"),
              hr(),
              h5("Snap range"),
              DT::DTOutput(ns("snap_events")),
              fluidRow(
                column(4, actionButton(ns("snap_start"), "Set start")),
                column(4, actionButton(ns("snap_end"), "Set end")),
                column(4, actionButton(ns("snap_range"), "Set range"))
              )
            ),
            column(
              width = 8,
              plotly::plotlyOutput(ns("ts_plot"), height = "620px"),
              div(
                class = "text-muted small mt-2",
                "Use the plot toolbar at the top right on hover to zoom, pan, reset, or zoom out. If you zoom beyond the loaded time window, the plot will load the wider range."
              )
            )
          )
        )
      ),
      accordion(
        id = ns("accordion_manage"),
        open = FALSE,
        accordion_panel(
          id = ns("manage_panel"),
          title = "Manage grades, approvals, qualifiers, and corrections",
          fluidRow(
            column(
              width = 4,
              h5("Dates saved with this record"),
              uiOutput(ns("record_date_guidance")),
              shinyWidgets::airDatepickerInput(
                ns("record_start_dt"),
                "Record start datetime",
                value = NULL,
                range = FALSE,
                multiple = FALSE,
                timepicker = TRUE,
                update_on = "change",
                tz = air_datetime_widget_timezone(default_input_timezone()),
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 15,
                  timeFormat = "HH:mm"
                )
              ),
              shinyWidgets::airDatepickerInput(
                ns("record_end_dt"),
                "Record end datetime",
                value = NULL,
                range = FALSE,
                multiple = FALSE,
                timepicker = TRUE,
                update_on = "change",
                tz = air_datetime_widget_timezone(default_input_timezone()),
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 15,
                  timeFormat = "HH:mm"
                )
              ),
              actionButton(
                ns("copy_review_range"),
                "Copy review range to record dates",
                class = "btn-outline-primary btn-sm w-100 mb-3"
              ),
              radioButtons(
                ns("attribute_kind"),
                "Record type to add or edit",
                choices = c(
                  "Grades" = "grade",
                  "Approvals" = "approval",
                  "Qualifiers" = "qualifier",
                  "Corrections" = "correction"
                ),
                inline = FALSE
              ),
              conditionalPanel(
                ns = ns,
                condition = "input.attribute_kind != 'correction'",
                selectizeInput(
                  ns("attribute_value"),
                  "Grade, approval, or qualifier",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(placeholder = "Select a value")
                )
              ),
              conditionalPanel(
                ns = ns,
                condition = "input.attribute_kind != 'correction'",
                checkboxInput(
                  ns("no_source_update"),
                  "Prevent remote sources from changing this grade, approval, or qualifier",
                  value = TRUE
                ),
                p(
                  class = "text-muted small",
                  "Leave this unchecked if you want a remote source to update it later."
                )
              ),
              conditionalPanel(
                ns = ns,
                condition = "input.attribute_kind == 'grade' || input.attribute_kind == 'approval'",
                p(
                  class = "text-muted small",
                  "A new or edited grade/approval replaces overlapping dates. Existing ranges are trimmed or split to keep any dates outside the new range; a fully covered record is removed."
                )
              ),
              conditionalPanel(
                ns = ns,
                condition = "input.attribute_kind == 'qualifier'",
                p(
                  class = "text-muted small",
                  "Different qualifiers may overlap in time. Applying the same qualifier to an overlapping or directly adjoining range merges those ranges into one."
                )
              ),
              conditionalPanel(
                ns = ns,
                condition = "input.attribute_kind == 'correction'",
                selectizeInput(
                  ns("correction_type"),
                  "Correction type",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(placeholder = "Select a correction")
                ),
                numericInput(
                  ns("correction_value1"),
                  "Value 1",
                  value = NA,
                  width = "100%"
                ),
                numericInput(
                  ns("correction_value2"),
                  "Value 2",
                  value = NA,
                  width = "100%"
                ),
                numericInput(
                  ns("correction_window"),
                  "Time window (seconds)",
                  value = NA,
                  width = "100%"
                ),
                textInput(
                  ns("correction_equation"),
                  "Equation",
                  width = "100%"
                ),
                p(
                  class = "text-muted small",
                  "The fields shown depend on the correction type. Corrections can stack and are applied in priority order."
                )
              ),
              actionButton(ns("clear_selection"), "Clear selected record"),
              br(),
              br(),
              actionButton(
                ns("apply_attribute"),
                "Add grade",
                class = "btn-primary w-100"
              ),
              actionButton(
                ns("delete_attribute"),
                "Delete selected record",
                class = "btn-danger w-100 mt-2"
              )
            ),
            column(
              width = 8,
              h5(textOutput(ns("active_table_title"))),
              p(
                class = "text-muted small",
                "Select a row here to load its saved values and dates into the form. Change only the fields you intend to update."
              ),
              DT::DTOutput(ns("active_assignments")),
              br(),
              h5("Records overlapping the review range"),
              DT::DTOutput(ns("selected_range_records")),
              br(),
              accordion(
                id = ns("existing_overview"),
                open = NULL,
                accordion_panel(
                  id = ns("existing_grades"),
                  title = "Existing grades",
                  DT::DTOutput(ns("grades_table"))
                ),
                accordion_panel(
                  id = ns("existing_approvals"),
                  title = "Existing approvals",
                  DT::DTOutput(ns("approvals_table"))
                ),
                accordion_panel(
                  id = ns("existing_qualifiers"),
                  title = "Existing qualifiers",
                  DT::DTOutput(ns("qualifiers_table"))
                ),
                accordion_panel(
                  id = ns("existing_corrections"),
                  title = "Existing corrections",
                  DT::DTOutput(ns("corrections_table"))
                )
              )
            )
          )
        )
      )
    )
  )
}

continuousDataReview <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "continuousDataReview"
      )
    })

    format_datetime <- function(value) {
      if (is.null(value) || !length(value) || is.na(value)) {
        return("")
      }
      value <- as.POSIXct(value, tz = "UTC")
      format(
        value,
        "%Y-%m-%d %H:%M:%S",
        tz = air_datetime_widget_timezone(input$timezone)
      )
    }

    format_number <- function(value) {
      if (is.null(value) || !length(value) || is.na(value)) {
        return("")
      }
      format(value, trim = TRUE, scientific = FALSE)
    }

    to_posix_from_event <- function(value) {
      if (inherits(value, "POSIXt")) {
        return(as.POSIXct(value, tz = "UTC"))
      }
      if (is.numeric(value)) {
        if (abs(value) > 1e12) {
          value <- value / 1000
        }
        return(as.POSIXct(value, origin = "1970-01-01", tz = "UTC"))
      }
      if (is.character(value)) {
        suppressWarnings({
          parsed <- as.POSIXct(value, tz = "UTC")
        })
        if (!is.na(parsed)) {
          return(parsed)
        }
      }
      NA
    }

    safe_query <- function(expr) {
      tryCatch(expr, error = function(e) {
        warning(conditionMessage(e))
        data.frame()
      })
    }

    most_recent_year_range <- function(row) {
      end_dt <- if (!is.na(row$end_datetime[[1]])) {
        as.POSIXct(row$end_datetime[[1]], tz = "UTC")
      } else {
        Sys.time()
      }
      start_dt <- end_dt - 365 * 24 * 3600
      if (!is.na(row$start_datetime[[1]])) {
        ts_start <- as.POSIXct(row$start_datetime[[1]], tz = "UTC")
        if (!is.na(ts_start) && start_dt < ts_start) {
          start_dt <- ts_start
        }
      }
      if (
        !is.finite(as.numeric(start_dt)) ||
          !is.finite(as.numeric(end_dt))
      ) {
        end_dt <- Sys.time()
        start_dt <- end_dt - 7 * 24 * 3600
      }
      if (start_dt >= end_dt) {
        start_dt <- end_dt - 3600
      }
      list(start = start_dt, end = end_dt)
    }

    shift_range_datetime_inputs <- function(tz_name) {
      shift_air_datetime_input_timezone(session, input, "start_dt", tz_name)
      shift_air_datetime_input_timezone(session, input, "end_dt", tz_name)
      shift_air_datetime_input_timezone(
        session,
        input,
        "record_start_dt",
        tz_name
      )
      shift_air_datetime_input_timezone(
        session,
        input,
        "record_end_dt",
        tz_name
      )
    }

    set_datetime_input <- function(input_id, value) {
      if (is.null(value) || !length(value) || all(is.na(value))) {
        shinyWidgets::updateAirDateInput(
          session,
          input_id,
          clear = TRUE,
          tz = air_datetime_widget_timezone(input$timezone)
        )
        return(invisible(NULL))
      }
      shinyWidgets::updateAirDateInput(
        session,
        input_id,
        value = coerce_utc_datetime(value),
        tz = air_datetime_widget_timezone(input$timezone)
      )
    }

    set_range_inputs <- function(start_dt, end_dt) {
      set_datetime_input("start_dt", start_dt)
      set_datetime_input("end_dt", end_dt)
      next_edge("start")
      plot_click_target(NULL)
      plot_dragmode("zoom")
      loaded_plot_range(NULL)
      visible_plot_range(NULL)
    }

    set_record_range_inputs <- function(start_dt, end_dt) {
      set_datetime_input("record_start_dt", start_dt)
      set_datetime_input("record_end_dt", end_dt)
    }

    load_privileges <- function() {
      query <- "SELECT
        has_table_privilege(current_user, 'continuous.grades', 'INSERT') AS grade_insert,
        has_table_privilege(current_user, 'continuous.grades', 'UPDATE') AS grade_update,
        has_table_privilege(current_user, 'continuous.grades', 'DELETE') AS grade_delete,
        has_table_privilege(current_user, 'continuous.approvals', 'INSERT') AS approval_insert,
        has_table_privilege(current_user, 'continuous.approvals', 'UPDATE') AS approval_update,
        has_table_privilege(current_user, 'continuous.approvals', 'DELETE') AS approval_delete,
        has_table_privilege(current_user, 'continuous.qualifiers', 'INSERT') AS qualifier_insert,
        has_table_privilege(current_user, 'continuous.qualifiers', 'UPDATE') AS qualifier_update,
        has_table_privilege(current_user, 'continuous.qualifiers', 'DELETE') AS qualifier_delete,
        has_table_privilege(current_user, 'continuous.corrections', 'INSERT') AS correction_insert,
        has_table_privilege(current_user, 'continuous.corrections', 'UPDATE') AS correction_update,
        has_table_privilege(current_user, 'continuous.corrections', 'DELETE') AS correction_delete"
      DBI::dbGetQuery(session$userData$AquaCache, query)
    }

    privileges_row <- safe_query(load_privileges())
    privileges <- if (nrow(privileges_row)) {
      as.list(privileges_row[1, , drop = FALSE])
    } else {
      list()
    }

    if (!any(unlist(privileges))) {
      showModal(
        modalDialog(
          title = "Insufficient privileges",
          "You do not have write privileges for the grades, approvals, qualifiers, or corrections tables.",
          easyClose = TRUE,
          footer = modalButton("Close")
        )
      )
    }

    module_data <- reactiveValues(
      grade_types = safe_query(
        DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT grade_type_id, grade_type_description,
                  COALESCE(color_code, '#4E79A7') AS color_code
           FROM public.grade_types
           ORDER BY grade_type_description"
        )
      ),
      approval_types = safe_query(
        DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT approval_type_id, approval_type_code,
                  approval_type_description,
                  COALESCE(color_code, '#F28E2B') AS color_code
           FROM public.approval_types
           ORDER BY approval_type_description"
        )
      ),
      qualifier_types = safe_query(
        DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT qualifier_type_id, qualifier_type_code,
                  qualifier_type_description,
                  COALESCE(color_code, '#E15759') AS color_code
           FROM public.qualifier_types
           ORDER BY qualifier_type_description"
        )
      ),
      correction_types = safe_query(
        DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT correction_type_id, correction_type, description, priority,
                  value1, value1_description, value2, value2_description,
                  timestep_window, equation
           FROM continuous.correction_types
           ORDER BY priority, correction_type"
        )
      ),
      privileges = privileges
    )

    ts_meta <- reactive({
      dbGetQueryDT(
        session$userData$AquaCache,
        "SELECT tm.timeseries_id,
                ts.location_id,
                ts.sub_location_id,
                ts.parameter_id,
                tm.location_name AS location,
                tm.parameter_name AS parameter,
                tm.media_type AS media,
                tm.aggregation_type AS aggregation,
                tm.recording_rate,
                tm.start_datetime,
                tm.end_datetime
         FROM continuous.timeseries_metadata_en AS tm
         INNER JOIN continuous.timeseries AS ts
           ON ts.timeseries_id = tm.timeseries_id"
      )
    })

    output$ts_table <- DT::renderDT({
      df <- as.data.frame(ts_meta())
      if (!nrow(df)) {
        return(DT::datatable(
          data.frame(Message = "No timeseries available."),
          options = list(dom = 't'),
          selection = 'none'
        ))
      }
      df$location <- as.factor(df$location)
      df$recording_rate <- as.factor(df$recording_rate)
      df$media <- as.factor(df$media)
      df$aggregation <- as.factor(df$aggregation)
      df$parameter <- as.factor(df$parameter)
      DT::datatable(
        df,
        selection = 'single',
        options = list(
          columnDefs = list(list(targets = 0:4, visible = FALSE)),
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
        filter = 'top'
      )
    })

    selected_ts <- reactiveVal(NULL)
    selected_record <- reactiveVal(NULL)
    default_plot_range <- reactiveVal(NULL)
    assignment_refresh <- reactiveVal(0)
    next_edge <- reactiveVal("start")
    pending_action <- reactiveVal(NULL)
    plot_click_target <- reactiveVal(NULL)
    plot_dragmode <- reactiveVal("zoom")
    loaded_plot_range <- reactiveVal(NULL)
    visible_plot_range <- reactiveVal(NULL)

    reset_plot_view <- function(reset_mode = FALSE) {
      loaded_plot_range(NULL)
      visible_plot_range(NULL)
      if (isTRUE(reset_mode)) {
        plot_click_target(NULL)
        plot_dragmode("zoom")
      }
    }

    set_plot_dragmode <- function(mode) {
      plot_dragmode(mode)
      try(
        plotly::plotlyProxy("ts_plot", session) |>
          plotly::plotlyProxyInvoke("relayout", list(dragmode = mode)),
        silent = TRUE
      )
    }

    observeEvent(
      input$ts_table_rows_selected,
      {
        selection <- input$ts_table_rows_selected
        updateCheckboxInput(session, "no_source_update", value = TRUE)
        if (length(selection)) {
          row <- ts_meta()[selection, ]
          tsid <- row$timeseries_id[[1]]
          selected_ts(tsid)
          assignment_refresh(assignment_refresh() + 1)
          selected_record(NULL)
          set_record_range_inputs(NULL, NULL)
          next_edge("start")
          default_plot_range(most_recent_year_range(row))
          set_range_inputs(NULL, NULL)
        } else {
          selected_ts(NULL)
          selected_record(NULL)
          default_plot_range(NULL)
          set_range_inputs(NULL, NULL)
          set_record_range_inputs(NULL, NULL)
        }
      },
      ignoreNULL = FALSE
    )

    observeEvent(
      input$timezone,
      {
        shift_range_datetime_inputs(normalize_input_timezone(input$timezone))
      },
      ignoreInit = TRUE
    )

    observeEvent(input$entire_ts, {
      req(selected_ts())
      row <- ts_meta()[ts_meta()$timeseries_id == selected_ts(), ]
      if (!nrow(row)) {
        return()
      }
      ts_start <- if (!is.na(row$start_datetime[[1]])) {
        as.POSIXct(row$start_datetime[[1]], tz = "UTC")
      } else {
        Sys.time() - 60 * 24 * 3600
      }
      ts_end <- if (!is.na(row$end_datetime[[1]])) {
        as.POSIXct(row$end_datetime[[1]], tz = "UTC")
      } else {
        Sys.time()
      }
      if (
        !is.finite(as.numeric(ts_start)) ||
          !is.finite(as.numeric(ts_end))
      ) {
        ts_start <- Sys.time() - 7 * 24 * 3600
        ts_end <- Sys.time()
      }
      if (ts_start >= ts_end) {
        ts_start <- ts_end - 1 * 3600
      }
      full_range <- list(start = ts_start, end = ts_end)
      visible_plot_range(full_range)
      expand_loaded_plot_range(full_range)
      plot_click_target(NULL)
      set_plot_dragmode("zoom")
    })

    observeEvent(input$last_year, {
      req(selected_ts())
      row <- ts_meta()[ts_meta()$timeseries_id == selected_ts(), ]
      if (!nrow(row)) {
        return()
      }
      latest_year <- most_recent_year_range(row)
      if (!is.na(row$start_datetime[[1]])) {
        ts_start <- as.POSIXct(row$start_datetime[[1]], tz = "UTC")
        if (latest_year$start == ts_start) {
          showNotification(sprintf(
            "Earliest entry in time series displayed (%s)",
            ts_start
          ))
        }
      }
      loaded_plot_range(NULL)
      visible_plot_range(latest_year)
      expand_loaded_plot_range(latest_year)
      plot_click_target(NULL)
      set_plot_dragmode("zoom")
    })

    range_error <- reactive({
      if (is.null(selected_ts())) {
        return(NULL)
      }
      start_dt <- scalar_utc_datetime(input$start_dt)
      end_dt <- scalar_utc_datetime(input$end_dt)
      if (is.na(start_dt) && is.na(end_dt)) {
        return(NULL)
      }
      if (is.na(start_dt) || is.na(end_dt)) {
        return("Choose both review dates, or clear the review range.")
      }
      if (start_dt >= end_dt) {
        return("Review start datetime must be before the end datetime.")
      }
      NULL
    })

    selected_range <- reactive({
      err <- range_error()
      if (!is.null(err)) {
        return(NULL)
      }
      start_dt <- scalar_utc_datetime(input$start_dt)
      end_dt <- scalar_utc_datetime(input$end_dt)
      if (is.na(start_dt) && is.na(end_dt)) {
        return(NULL)
      }
      list(
        start = start_dt,
        end = end_dt
      )
    })

    record_range_error <- reactive({
      start_dt <- scalar_utc_datetime(input$record_start_dt)
      end_dt <- scalar_utc_datetime(input$record_end_dt)
      if (is.na(start_dt) || is.na(end_dt)) {
        return("Enter both record start and end datetimes.")
      }
      if (start_dt >= end_dt) {
        return("Record start datetime must be before the end datetime.")
      }
      NULL
    })

    record_range <- reactive({
      if (!is.null(record_range_error())) {
        return(NULL)
      }
      list(
        start = scalar_utc_datetime(input$record_start_dt),
        end = scalar_utc_datetime(input$record_end_dt)
      )
    })

    observeEvent(input$copy_review_range, {
      rng <- selected_range()
      if (is.null(rng)) {
        message <- range_error()
        if (is.null(message)) {
          message <- "Choose a review start and end datetime first."
        }
        showNotification(message, type = "warning")
        return()
      }
      set_record_range_inputs(rng$start, rng$end)
    })

    observeEvent(input$clear_review_range, {
      set_range_inputs(NULL, NULL)
    })

    context_plot_range <- reactive({
      rng <- selected_range()
      if (is.null(rng)) {
        return(default_plot_range())
      }
      span <- as.numeric(difftime(rng$end, rng$start, units = "secs"))
      if (!is.finite(span) || span <= 0) {
        span <- 24 * 3600
      }
      pad <- max(0.2 * span, 3600)
      view_start <- rng$start - pad
      view_end <- rng$end + pad

      meta_row <- ts_meta()[ts_meta()$timeseries_id == selected_ts(), ]
      if (nrow(meta_row)) {
        if (!is.na(meta_row$start_datetime[[1]])) {
          ts_start <- as.POSIXct(meta_row$start_datetime[[1]], tz = "UTC")
          if (!is.na(ts_start) && view_start < ts_start) {
            view_start <- min(ts_start, rng$start)
          }
        }
        if (!is.na(meta_row$end_datetime[[1]])) {
          ts_end <- as.POSIXct(meta_row$end_datetime[[1]], tz = "UTC")
          if (!is.na(ts_end) && view_end > ts_end) {
            view_end <- max(ts_end, rng$end)
          }
        }
      }
      if (view_start >= view_end) {
        view_start <- rng$start
        view_end <- rng$end
      }
      list(start = view_start, end = view_end)
    })

    plot_range <- reactive({
      context <- context_plot_range()
      if (is.null(context)) {
        return(NULL)
      }
      loaded <- loaded_plot_range()
      if (is.null(loaded)) {
        return(context)
      }
      list(
        start = min(context$start, loaded$start, na.rm = TRUE),
        end = max(context$end, loaded$end, na.rm = TRUE)
      )
    })

    plot_visible_range <- reactive({
      visible <- visible_plot_range()
      if (!is.null(visible)) {
        return(visible)
      }
      plot_range()
    })

    observeEvent(
      list(input$start_dt, input$end_dt),
      {
        reset_plot_view()
      },
      ignoreInit = TRUE
    )

    output$range_feedback <- renderText({
      msg <- range_error()
      if (!is.null(msg)) {
        return(msg)
      }
      if (is.null(selected_range())) {
        return(
          "No review range selected. The plot shows the latest year of data."
        )
      }
      "The selected review interval filters the overlapping-records list."
    })

    output$record_date_guidance <- renderUI({
      if (is.null(selected_record())) {
        return(p(
          class = "text-muted small",
          "These dates are saved with a new record. Enter them here, or copy the review range above. The review range is only for finding and viewing records."
        ))
      }
      p(
        class = "text-muted small",
        "These are the selected record's saved dates. Leave them as shown to keep its time interval; change either date here when needed."
      )
    })

    output$click_feedback <- renderText({
      if (is.null(selected_ts())) {
        return("")
      }
      target <- plot_click_target()
      if (!is.null(target)) {
        return(paste0(
          "Click anywhere in the plot area to set the ",
          target,
          " review datetime."
        ))
      }
      if (identical(plot_dragmode(), "select")) {
        return(
          "Drag across the plot to set both review dates."
        )
      }
      "Use the plot to set review dates and find matching records. Set record dates separately in the form below."
    })

    load_assignments <- function(kind, tsid) {
      if (is.null(tsid)) {
        return(data.frame())
      }
      query <- switch(
        kind,
        grade = "SELECT g.grade_id AS record_id,
                        g.grade_type_id AS type_id,
                        gt.grade_type_description AS description,
                        COALESCE(gt.color_code, '#4E79A7') AS color_code,
                        COALESCE(g.no_source_update, FALSE) AS no_source_update,
                        g.start_datetime AS start_dt, g.end_datetime AS end_dt, g.created, g.modified AS updated
                 FROM continuous.grades AS g
                 LEFT JOIN public.grade_types AS gt
                   ON g.grade_type_id = gt.grade_type_id
                 WHERE g.timeseries_id = $1
                 ORDER BY g.start_datetime",
        approval = "SELECT a.approval_id AS record_id,
                           a.approval_type_id AS type_id,
                           at.approval_type_code AS type_code,
                           at.approval_type_description AS description,
                           COALESCE(at.color_code, '#F28E2B') AS color_code,
                           COALESCE(a.no_source_update, FALSE) AS no_source_update,
                           a.start_datetime AS start_dt, a.end_datetime AS end_dt, a.created, a.modified AS updated
                    FROM continuous.approvals AS a
                    LEFT JOIN public.approval_types AS at
                      ON a.approval_type_id = at.approval_type_id
                    WHERE a.timeseries_id = $1
                    ORDER BY a.start_datetime",
        qualifier = "SELECT q.qualifier_id AS record_id,
                            q.qualifier_type_id AS type_id,
                            qt.qualifier_type_code AS type_code,
                            qt.qualifier_type_description AS description,
                            COALESCE(qt.color_code, '#E15759') AS color_code,
                            COALESCE(q.no_source_update, FALSE) AS no_source_update,
                            q.start_datetime AS start_dt, q.end_datetime AS end_dt, q.created, q.modified AS updated
                     FROM continuous.qualifiers AS q
                     LEFT JOIN public.qualifier_types AS qt
                       ON q.qualifier_type_id = qt.qualifier_type_id
                     WHERE q.timeseries_id = $1
                     ORDER BY q.start_datetime",
        correction = "SELECT c.correction_id AS record_id,
                             c.correction_type AS type_id,
                             ct.correction_type AS description,
                             '#7A9A01' AS color_code,
                             c.start_datetime AS start_dt, c.end_datetime AS end_dt,
                             c.created, c.modified AS updated,
                             ct.priority, c.value1, c.value2,
                             EXTRACT(EPOCH FROM c.timestep_window)::integer
                               AS timestep_window_seconds,
                             c.equation
                      FROM continuous.corrections AS c
                      LEFT JOIN continuous.correction_types AS ct
                        ON ct.correction_type_id = c.correction_type
                      WHERE c.timeseries_id = $1
                      ORDER BY c.start_datetime, ct.priority, c.correction_id"
      )
      df <- safe_query(DBI::dbGetQuery(
        session$userData$AquaCache,
        query,
        params = list(tsid)
      ))
      if (!nrow(df)) {
        return(df)
      }
      cols <- intersect(
        c("start_dt", "end_dt", "created", "updated"),
        names(df)
      )
      for (col in cols) {
        df[[col]] <- as.POSIXct(df[[col]], tz = "UTC")
      }
      df
    }

    assignments <- reactive({
      req(selected_ts())
      assignment_refresh()
      tsid <- selected_ts()
      list(
        grades = load_assignments("grade", tsid),
        approvals = load_assignments("approval", tsid),
        qualifiers = load_assignments("qualifier", tsid),
        corrections = load_assignments("correction", tsid)
      )
    })

    plot_payload <- reactive({
      if (is.null(selected_ts())) {
        return(NULL)
      }
      rng <- plot_range()
      if (is.null(rng)) {
        return(NULL)
      }
      historic_period <- input$historic_range_period
      if (is.null(historic_period) || !nzchar(historic_period)) {
        historic_period <- "30yr"
      }
      payload <- tryCatch(
        plotTimeseries(
          timeseries_id = selected_ts(),
          start_date = rng$start,
          end_date = rng$end,
          historic_range = !identical(historic_period, "none"),
          raw = TRUE,
          unusable = TRUE,
          slider = FALSE,
          title = FALSE,
          tzone = "UTC",
          data = TRUE,
          build_plot = FALSE,
          con = session$userData$AquaCache,
          stats_period = if (identical(historic_period, "30yr")) {
            "30yr"
          } else {
            "full"
          }
        ),
        error = function(e) {
          warning(conditionMessage(e))
          NULL
        }
      )
      payload
    })

    ts_data <- reactive({
      payload <- plot_payload()
      if (is.null(payload) || is.null(payload$data$trace_data)) {
        return(data.frame())
      }
      df <- as.data.frame(payload$data$trace_data)
      if (!nrow(df)) {
        return(df)
      }
      df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
      if ("value" %in% names(df)) {
        names(df)[names(df) == "value"] <- "value_corrected"
      }
      if (!"value_raw" %in% names(df)) {
        df$value_raw <- NA_real_
      }
      df
    })

    historic_range_data <- reactive({
      payload <- plot_payload()
      if (
        is.null(payload) ||
          is.null(payload$data$range_data) ||
          !nrow(payload$data$range_data)
      ) {
        return(data.frame())
      }
      df <- as.data.frame(payload$data$range_data)
      df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
      df
    })

    field_visits <- reactive({
      if (is.null(selected_ts()) || !isTRUE(input$show_field_readings)) {
        return(data.frame())
      }
      rng <- plot_range()
      if (is.null(rng)) {
        return(data.frame())
      }
      df <- safe_query(DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT v.field_visit_id AS record_id,
                v.start_datetime AS start_dt,
                COALESCE(v.end_datetime, v.start_datetime) AS end_dt,
                COALESCE(NULLIF(v.purpose, ''), 'Field visit') AS description
         FROM field.field_visits AS v
         INNER JOIN continuous.timeseries AS ts
           ON ts.timeseries_id = $1
         WHERE v.location_id = ts.location_id
           AND v.sub_location_id IS NOT DISTINCT FROM ts.sub_location_id
           AND v.start_datetime <= $3
           AND COALESCE(v.end_datetime, v.start_datetime) >= $2
         ORDER BY v.start_datetime",
        params = list(selected_ts(), rng$start, rng$end)
      ))
      if (nrow(df)) {
        df$start_dt <- as.POSIXct(df$start_dt, tz = "UTC")
        df$end_dt <- as.POSIXct(df$end_dt, tz = "UTC")
      }
      df
    })

    discrete_readings <- reactive({
      show_field <- isTRUE(input$show_field_readings)
      show_lab <- isTRUE(input$show_lab_readings)
      if (is.null(selected_ts()) || !(show_field || show_lab)) {
        return(data.frame())
      }
      rng <- plot_range()
      if (is.null(rng)) {
        return(data.frame())
      }
      df <- safe_query(DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT s.datetime,
                r.result::numeric AS value,
                CASE rt.result_type
                  WHEN 'field' THEN 'Field reading'
                  ELSE 'Laboratory reading'
                END AS reading_type,
                COALESCE(NULLIF(r.note, ''), NULLIF(s.note, '')) AS note
         FROM discrete.samples AS s
         INNER JOIN discrete.results AS r
           ON r.sample_id = s.sample_id
         INNER JOIN discrete.result_types AS rt
           ON rt.result_type_id = r.result_type_id
         INNER JOIN continuous.timeseries AS ts
           ON ts.timeseries_id = $1
         LEFT JOIN public.locations_z AS z
           ON z.z_id = ts.z_id
         WHERE s.location_id = ts.location_id
           AND s.sub_location_id IS NOT DISTINCT FROM ts.sub_location_id
           AND (ts.z_id IS NULL OR s.depth_height_m = z.z_meters)
           AND r.parameter_id = ts.parameter_id
           AND s.datetime BETWEEN $2 AND $3
           AND r.result IS NOT NULL
           AND (($4 AND rt.result_type = 'field')
             OR ($5 AND rt.result_type = 'lab'))
         ORDER BY s.datetime, r.result_id",
        params = list(selected_ts(), rng$start, rng$end, show_field, show_lab)
      ))
      if (nrow(df)) {
        df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
      }
      df
    })

    instrument_events <- reactive({
      if (is.null(selected_ts()) || !isTRUE(input$show_instrument_events)) {
        return(data.frame())
      }
      rng <- plot_range()
      if (is.null(rng)) {
        return(data.frame())
      }
      df <- safe_query(DBI::dbGetQuery(
        session$userData$AquaCache,
        "WITH associations AS (
           SELECT lmi.metadata_id, lmi.instrument_id, lmi.start_datetime, lmi.end_datetime
           FROM public.locations_metadata_instrument_timeseries AS lmit
           INNER JOIN public.locations_metadata_instruments AS lmi
             ON lmi.metadata_id = lmit.metadata_id
           WHERE lmit.timeseries_id = $1
           UNION
           SELECT lmi.metadata_id, lmi.instrument_id,
                  GREATEST(lmi.start_datetime, link.start_datetime),
                  -- LEAST uses the finite end when only one bound is NULL.
                  LEAST(lmi.end_datetime, link.end_datetime)
           FROM public.locations_metadata_instrument_connection_signals AS s
           INNER JOIN public.locations_metadata_instrument_connections AS link
             ON link.connection_id = s.connection_id
           INNER JOIN public.locations_metadata_instruments AS lmi
             ON lmi.metadata_id = link.instrument_metadata_id
           WHERE s.timeseries_id = $1
         )
         SELECT c.calibration_id AS record_id,
                c.obs_datetime AS datetime,
                CASE
                  WHEN BOOL_OR(COALESCE(parts.check_only, FALSE))
                    THEN 'Instrument check'
                  ELSE 'Instrument calibration'
                END AS event_type,
                COALESCE(NULLIF(c.purpose, ''), 'No purpose') AS purpose,
                COALESCE(i.serial_no, i.asset_tag, c.sensor_holder_instrument_id::text)
                  AS instrument,
                STRING_AGG(DISTINCT parts.component, ', ' ORDER BY parts.component)
                  AS components
         FROM instruments.calibrations AS c
         INNER JOIN associations AS a
           ON (c.sensor_holder_instrument_id = a.instrument_id
               OR c.handheld_meter_instrument_id = a.instrument_id)
          AND c.obs_datetime >= a.start_datetime - INTERVAL '168 hours'
          AND (a.end_datetime IS NULL
               OR c.obs_datetime <= a.end_datetime + INTERVAL '168 hours')
         INNER JOIN LATERAL (
           -- Prefer the active deployment, then the closest deployment boundary.
           -- Equal-distance deployments leave the event unassigned.
           SELECT MIN(nearest.metadata_id) AS metadata_id
           FROM (
             SELECT d.metadata_id
             FROM public.locations_metadata_instruments AS d
             WHERE d.instrument_id = a.instrument_id
               AND d.start_datetime <= c.obs_datetime + INTERVAL '168 hours'
               AND (d.end_datetime IS NULL
                    OR d.end_datetime >= c.obs_datetime - INTERVAL '168 hours')
             ORDER BY (c.obs_datetime >= d.start_datetime
                       AND (d.end_datetime IS NULL OR c.obs_datetime < d.end_datetime)) DESC,
                      GREATEST(d.start_datetime - c.obs_datetime,
                               c.obs_datetime - d.end_datetime)
             FETCH FIRST 1 ROW WITH TIES
           ) AS nearest
           HAVING COUNT(*) = 1
         ) AS deployment ON deployment.metadata_id = a.metadata_id
         LEFT JOIN instruments.instruments AS i
           ON i.instrument_id = a.instrument_id
         LEFT JOIN LATERAL (
           SELECT 'temperature' AS component, FALSE AS check_only
           FROM instruments.calibrate_temperature AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'specific conductance', COALESCE(x.check_only, FALSE)
           FROM instruments.calibrate_specific_conductance AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'pH', COALESCE(x.check_only, FALSE)
           FROM instruments.calibrate_ph AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'ORP', COALESCE(x.check_only, FALSE)
           FROM instruments.calibrate_orp AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'turbidity', COALESCE(x.check_only, FALSE)
           FROM instruments.calibrate_turbidity AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'dissolved oxygen', COALESCE(x.check_only, FALSE)
           FROM instruments.calibrate_dissolved_oxygen AS x
           WHERE x.calibration_id = c.calibration_id
           UNION ALL
           SELECT 'depth', TRUE
           FROM instruments.calibrate_depth AS x
           WHERE x.calibration_id = c.calibration_id
         ) AS parts ON TRUE
         WHERE c.complete IS TRUE
           AND c.obs_datetime BETWEEN $2 AND $3
         GROUP BY c.calibration_id, c.obs_datetime, c.purpose,
                  i.serial_no, i.asset_tag, c.sensor_holder_instrument_id
         ORDER BY c.obs_datetime",
        params = list(selected_ts(), rng$start, rng$end)
      ))
      if (nrow(df)) {
        df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
        df$components[is.na(df$components)] <- ""
      }
      df
    })

    active_kind <- reactive({
      kind <- input$attribute_kind
      if (is.null(kind) || !nzchar(kind)) {
        "grade"
      } else {
        kind
      }
    })

    correction_type_row <- reactive({
      req(active_kind() == "correction")
      type_id <- input$correction_type
      types <- module_data$correction_types
      if (is.null(type_id) || !length(type_id) || !nrow(types)) {
        return(NULL)
      }
      types[types$correction_type_id == as.integer(type_id), , drop = FALSE]
    })

    observe({
      req(input$ui_ready)
      kind <- active_kind()
      if (identical(kind, "correction")) {
        types <- module_data$correction_types
        choices <- if (!is.null(types) && nrow(types)) {
          stats::setNames(
            as.character(types$correction_type_id),
            paste0(types$correction_type, " (priority ", types$priority, ")")
          )
        } else {
          character(0)
        }
        current <- selected_record()
        selected_value <- if (!is.null(current) && !is.null(current$type_id)) {
          as.character(current$type_id)
        } else {
          character(0)
        }
        updateSelectizeInput(
          session,
          "correction_type",
          choices = choices,
          selected = selected_value,
          server = TRUE
        )
        return()
      }

      types <- switch(
        kind,
        grade = module_data$grade_types,
        approval = module_data$approval_types,
        qualifier = module_data$qualifier_types
      )
      if (is.null(types) || !nrow(types)) {
        updateSelectizeInput(
          session,
          "attribute_value",
          choices = character(0),
          selected = character(0)
        )
      } else {
        id_col <- switch(
          kind,
          grade = "grade_type_id",
          approval = "approval_type_id",
          qualifier = "qualifier_type_id"
        )
        label_col <- switch(
          kind,
          grade = "grade_type_description",
          approval = "approval_type_description",
          qualifier = "qualifier_type_description"
        )
        choices <- stats::setNames(
          as.character(types[[id_col]]),
          types[[label_col]]
        )
        current <- selected_record()
        selected_value <- if (!is.null(current) && !is.null(current$type_id)) {
          as.character(current$type_id)
        } else {
          character(0)
        }
        updateSelectizeInput(
          session,
          "attribute_value",
          choices = choices,
          selected = selected_value,
          server = TRUE
        )
      }
    })

    update_correction_inputs <- function(record = NULL) {
      row <- correction_type_row()
      if (is.null(row) || !nrow(row)) {
        return(invisible(NULL))
      }
      show_input <- function(input_id, show) {
        if (isTRUE(show)) {
          shinyjs::show(input_id)
        } else {
          shinyjs::hide(input_id)
        }
      }

      show_input("correction_value1", isTRUE(row$value1[[1]]))
      show_input(
        "correction_value2",
        isTRUE(row$value2[[1]]) || is.na(row$value2[[1]])
      )
      show_input("correction_window", isTRUE(row$timestep_window[[1]]))
      show_input("correction_equation", isTRUE(row$equation[[1]]))

      if (isTRUE(row$value1[[1]])) {
        updateNumericInput(
          session,
          "correction_value1",
          label = row$value1_description[[1]]
        )
      }
      if (isTRUE(row$value2[[1]]) || is.na(row$value2[[1]])) {
        label <- row$value2_description[[1]]
        if (is.na(row$value2[[1]])) {
          label <- paste0(label, " (optional)")
        }
        updateNumericInput(session, "correction_value2", label = label)
      }
      updateNumericInput(
        session,
        "correction_window",
        label = "Time window (seconds)"
      )

      if (!is.null(record)) {
        updateNumericInput(session, "correction_value1", value = record$value1)
        updateNumericInput(session, "correction_value2", value = record$value2)
        updateNumericInput(
          session,
          "correction_window",
          value = record$timestep_window_seconds
        )
        updateTextInput(
          session,
          "correction_equation",
          value = if (is.na(record$equation)) "" else record$equation
        )
      }
      invisible(NULL)
    }

    clear_correction_form <- function() {
      updateSelectizeInput(session, "correction_type", selected = character(0))
      updateNumericInput(session, "correction_value1", value = NA)
      updateNumericInput(session, "correction_value2", value = NA)
      updateNumericInput(session, "correction_window", value = NA)
      updateTextInput(session, "correction_equation", value = "")
    }

    observeEvent(
      input$correction_type,
      {
        update_correction_inputs()
      },
      ignoreNULL = TRUE
    )

    observeEvent(
      active_kind(),
      {
        if (!is.null(selected_record())) {
          set_record_range_inputs(NULL, NULL)
        }
        selected_record(NULL)
        updateCheckboxInput(session, "no_source_update", value = TRUE)
        if (!identical(active_kind(), "correction")) {
          clear_correction_form()
        }
        next_edge("start")
        proxy <- DT::dataTableProxy("active_assignments")
        DT::selectRows(proxy, NULL)
      },
      ignoreNULL = FALSE
    )

    output$active_table_title <- renderText({
      switch(
        active_kind(),
        grade = "Grade records for this timeseries",
        approval = "Approval records for this timeseries",
        qualifier = "Qualifier records for this timeseries",
        correction = "Corrections for this timeseries"
      )
    })

    active_assignments_data <- reactive({
      data <- assignments()
      switch(
        active_kind(),
        grade = data$grades,
        approval = data$approvals,
        qualifier = data$qualifiers,
        correction = data$corrections
      )
    })

    render_active_table <- function(df, label, kind) {
      if (is.null(df) || !nrow(df)) {
        msg <- sprintf("No %s have been recorded for this timeseries.", label)
        return(DT::datatable(
          data.frame(Message = msg),
          options = list(dom = 't'),
          selection = 'none'
        ))
      }
      display <- df
      display$Start <- vapply(display$start_dt, format_datetime, character(1))
      display$End <- vapply(display$end_dt, format_datetime, character(1))
      display$Created <- vapply(display$created, format_datetime, character(1))
      display$Updated <- vapply(display$updated, format_datetime, character(1))

      if (identical(kind, "correction")) {
        display$Value1 <- vapply(display$value1, format_number, character(1))
        display$Value2 <- vapply(display$value2, format_number, character(1))
        display$Window_seconds <- vapply(
          display$timestep_window_seconds,
          format_number,
          character(1)
        )
        display$Equation <- ifelse(
          is.na(display$equation),
          "",
          display$equation
        )
        display <- display[, c(
          "record_id",
          "type_id",
          "description",
          "priority",
          "Start",
          "End",
          "Value1",
          "Value2",
          "Window_seconds",
          "Equation",
          "Created",
          "Updated"
        )]
        names(display) <- c(
          "record_id",
          "type_id",
          "Correction",
          "Priority",
          "Start",
          "End",
          "Value 1",
          "Value 2",
          "Window seconds",
          "Equation",
          "Created",
          "Updated"
        )
        return(DT::datatable(
          display,
          selection = 'single',
          options = list(
            columnDefs = list(list(targets = c(0, 1), visible = FALSE)),
            pageLength = 5,
            lengthChange = FALSE,
            scrollX = TRUE
          ),
          escape = TRUE
        ))
      }

      display$Color <- sprintf(
        '<span style="display:inline-block;width:18px;height:18px;border:1px solid #444;background-color:%s;"></span>',
        display$color_code
      )
      display <- display[, c(
        "record_id",
        "type_id",
        "description",
        "Start",
        "End",
        "Created",
        "Updated",
        "Color"
      )]
      names(display) <- c(
        "record_id",
        "type_id",
        "Description",
        "Start",
        "End",
        "Created",
        "Updated",
        "Color"
      )
      DT::datatable(
        display,
        selection = 'single',
        options = list(
          columnDefs = list(
            list(targets = c(0, 1), visible = FALSE),
            list(targets = 7, orderable = FALSE)
          ),
          pageLength = 5,
          lengthChange = FALSE,
          scrollX = TRUE
        ),
        escape = FALSE
      )
    }

    render_overview_table <- function(df, label, kind) {
      if (is.null(df) || !nrow(df)) {
        msg <- sprintf("No %s have been recorded for this timeseries.", label)
        return(DT::datatable(
          data.frame(Message = msg),
          options = list(dom = 't'),
          selection = 'none'
        ))
      }

      if (identical(kind, "correction")) {
        display <- data.frame(
          Correction = df$description,
          Priority = df$priority,
          Start = vapply(df$start_dt, format_datetime, character(1)),
          End = vapply(df$end_dt, format_datetime, character(1)),
          Value1 = vapply(df$value1, format_number, character(1)),
          Value2 = vapply(df$value2, format_number, character(1)),
          Window_seconds = vapply(
            df$timestep_window_seconds,
            format_number,
            character(1)
          ),
          Equation = ifelse(is.na(df$equation), "", df$equation),
          stringsAsFactors = FALSE
        )
        return(DT::datatable(
          display,
          selection = 'none',
          options = list(
            pageLength = 5,
            lengthChange = FALSE,
            scrollX = TRUE
          )
        ))
      }

      display <- data.frame(
        Description = df$description,
        Start = vapply(df$start_dt, format_datetime, character(1)),
        End = vapply(df$end_dt, format_datetime, character(1)),
        Created = vapply(df$created, format_datetime, character(1)),
        Updated = vapply(df$updated, format_datetime, character(1)),
        Color = sprintf(
          '<span style="display:inline-block;width:18px;height:18px;border:1px solid #444;background-color:%s;"></span>',
          df$color_code
        ),
        stringsAsFactors = FALSE
      )
      DT::datatable(
        display,
        selection = 'none',
        options = list(
          columnDefs = list(list(targets = 5, orderable = FALSE)),
          pageLength = 5,
          lengthChange = FALSE,
          scrollX = TRUE
        ),
        escape = FALSE
      )
    }

    output$active_assignments <- DT::renderDT({
      req(selected_ts())
      kind <- active_kind()
      label <- switch(
        kind,
        grade = "grades",
        approval = "approvals",
        qualifier = "qualifiers",
        correction = "corrections"
      )
      render_active_table(active_assignments_data(), label, kind)
    })

    output$grades_table <- DT::renderDT({
      req(selected_ts())
      render_overview_table(assignments()$grades, "grades", "grade")
    })

    output$approvals_table <- DT::renderDT({
      req(selected_ts())
      render_overview_table(assignments()$approvals, "approvals", "approval")
    })

    output$qualifiers_table <- DT::renderDT({
      req(selected_ts())
      render_overview_table(assignments()$qualifiers, "qualifiers", "qualifier")
    })

    output$corrections_table <- DT::renderDT({
      req(selected_ts())
      render_overview_table(
        assignments()$corrections,
        "corrections",
        "correction"
      )
    })

    overlap_records <- function(df, start_dt, end_dt, exclude_id = NULL) {
      if (is.null(df) || !nrow(df)) {
        return(df)
      }
      # These records use the database's half-open [start, end) interval
      # semantics, so ranges that only touch at one endpoint do not overlap.
      keep <- df$start_dt < end_dt & df$end_dt > start_dt
      keep[is.na(keep)] <- FALSE
      if (!is.null(exclude_id) && "record_id" %in% names(df)) {
        keep <- keep & df$record_id != exclude_id
      }
      df[keep, , drop = FALSE]
    }

    selected_range_records_data <- reactive({
      req(selected_ts())
      rng <- selected_range()
      if (is.null(rng)) {
        message <- range_error()
        if (is.null(message)) {
          message <- "Choose a review range above to list records that overlap it."
        }
        return(data.frame(Message = message, stringsAsFactors = FALSE))
      }
      data <- assignments()
      bind_rows <- list(
        grade = overlap_records(data$grades, rng$start, rng$end),
        approval = overlap_records(data$approvals, rng$start, rng$end),
        qualifier = overlap_records(data$qualifiers, rng$start, rng$end),
        correction = overlap_records(data$corrections, rng$start, rng$end)
      )
      out <- data.frame()
      for (kind in names(bind_rows)) {
        df <- bind_rows[[kind]]
        if (is.null(df) || !nrow(df)) {
          next
        }
        tmp <- data.frame(
          Type = kind,
          Description = df$description,
          Start = vapply(df$start_dt, format_datetime, character(1)),
          End = vapply(df$end_dt, format_datetime, character(1)),
          stringsAsFactors = FALSE
        )
        out <- rbind(out, tmp)
      }
      out
    })

    output$selected_range_records <- DT::renderDT({
      df <- selected_range_records_data()
      if ("Message" %in% names(df)) {
        return(DT::datatable(
          df,
          options = list(dom = 't'),
          selection = 'none'
        ))
      }
      if (!nrow(df)) {
        return(DT::datatable(
          data.frame(Message = "No records overlap this review interval."),
          options = list(dom = 't'),
          selection = 'none'
        ))
      }
      DT::datatable(
        df,
        selection = 'none',
        options = list(pageLength = 5, lengthChange = FALSE, scrollX = TRUE)
      )
    })

    observeEvent(
      input$active_assignments_rows_selected,
      {
        idx <- input$active_assignments_rows_selected
        df <- active_assignments_data()
        if (length(idx) == 1 && nrow(df) >= idx) {
          row <- df[idx, , drop = FALSE]
          record <- as.list(row)
          selected_record(record)

          if (identical(active_kind(), "correction")) {
            updateSelectizeInput(
              session,
              "correction_type",
              selected = as.character(row$type_id)
            )
            update_correction_inputs(record)
          } else {
            updateSelectizeInput(
              session,
              "attribute_value",
              selected = as.character(row$type_id)
            )
            updateCheckboxInput(
              session,
              "no_source_update",
              value = isTRUE(row$no_source_update[[1]])
            )
          }
          set_record_range_inputs(row$start_dt, row$end_dt)
        }
      },
      ignoreNULL = TRUE
    )

    observeEvent(input$clear_selection, {
      selected_record(NULL)
      set_record_range_inputs(NULL, NULL)
      updateCheckboxInput(session, "no_source_update", value = TRUE)
      proxy <- DT::dataTableProxy("active_assignments")
      DT::selectRows(proxy, NULL)
      updateSelectizeInput(session, "attribute_value", selected = character(0))
      clear_correction_form()
    })

    observe({
      verb <- if (is.null(selected_record())) "Add" else "Update"
      label <- paste(
        verb,
        switch(
          active_kind(),
          grade = "grade",
          approval = "approval",
          qualifier = "qualifier",
          correction = "correction"
        )
      )
      shiny::updateActionButton(session, "apply_attribute", label = label)
    })

    correction_form_values <- function() {
      row <- correction_type_row()
      if (is.null(row) || !nrow(row)) {
        stop("Select a correction type before applying.")
      }

      value1 <- if (isTRUE(row$value1[[1]])) {
        input$correction_value1
      } else {
        NA_real_
      }
      value2 <- if (isTRUE(row$value2[[1]]) || is.na(row$value2[[1]])) {
        input$correction_value2
      } else {
        NA_real_
      }
      window <- if (isTRUE(row$timestep_window[[1]])) {
        input$correction_window
      } else {
        NA_integer_
      }
      equation <- if (
        isTRUE(row$equation[[1]]) && nzchar(input$correction_equation)
      ) {
        input$correction_equation
      } else {
        NA_character_
      }

      if (isTRUE(row$value1[[1]]) && is.na(value1)) {
        stop("Value 1 is required for this correction type.")
      }
      if (isTRUE(row$value2[[1]]) && is.na(value2)) {
        stop("Value 2 is required for this correction type.")
      }
      if (isTRUE(row$timestep_window[[1]]) && is.na(window)) {
        stop("Time window is required for this correction type.")
      }
      if (isTRUE(row$equation[[1]]) && is.na(equation)) {
        stop("Equation is required for this correction type.")
      }
      if (!is.na(equation)) {
        YGwater:::validate_numeric_sql_expression(
          equation,
          allowed_placeholders = c(1L, 2L),
          label = "Correction equation"
        )
      }

      list(
        type_id = as.integer(input$correction_type),
        priority = row$priority[[1]],
        type_label = row$correction_type[[1]],
        value1 = value1,
        value2 = value2,
        window = if (is.na(window)) NA_integer_ else as.integer(window),
        equation = equation
      )
    }

    describe_overlaps <- function(df) {
      if (is.null(df) || !nrow(df)) {
        return(character())
      }
      shown <- utils::head(df, 5)
      lines <- paste0(
        shown$description,
        " (",
        vapply(shown$start_dt, format_datetime, character(1)),
        " to ",
        vapply(shown$end_dt, format_datetime, character(1)),
        ")"
      )
      if (nrow(df) > nrow(shown)) {
        lines <- c(lines, sprintf("...and %d more.", nrow(df) - nrow(shown)))
      }
      lines
    }

    describe_replacement_effects <- function(df, start_dt, end_dt) {
      if (is.null(df) || !nrow(df)) {
        return(character())
      }
      start_num <- as.numeric(start_dt)
      end_num <- as.numeric(end_dt)
      vapply(
        seq_len(nrow(df)),
        function(i) {
          old_start <- df$start_dt[i]
          old_end <- df$end_dt[i]
          keeps_left <- as.numeric(old_start) < start_num
          keeps_right <- as.numeric(old_end) > end_num
          effect <- if (keeps_left && keeps_right) {
            sprintf(
              "will split into [%s, %s) and [%s, %s)",
              format_datetime(old_start),
              format_datetime(start_dt),
              format_datetime(end_dt),
              format_datetime(old_end)
            )
          } else if (keeps_left) {
            sprintf("will end at %s", format_datetime(start_dt))
          } else if (keeps_right) {
            sprintf("will start at %s", format_datetime(end_dt))
          } else {
            "will be removed because the new range covers it"
          }
          sprintf(
            "%s (%s to %s): %s",
            df$description[i],
            format_datetime(old_start),
            format_datetime(old_end),
            effect
          )
        },
        character(1)
      )
    }

    qualifier_merge_component <- function(
      df,
      type_id,
      start_dt,
      end_dt,
      exclude_id = NULL
    ) {
      empty <- if (is.null(df)) data.frame() else df[0, , drop = FALSE]
      start_num <- as.numeric(start_dt)
      end_num <- as.numeric(end_dt)
      if (is.null(df) || !nrow(df)) {
        return(list(rows = empty, start = start_dt, end = end_dt))
      }

      keep <- !is.na(df$type_id) &
        as.character(df$type_id) == as.character(type_id) &
        !is.na(df$start_dt) &
        !is.na(df$end_dt)
      if (!is.null(exclude_id) && "record_id" %in% names(df)) {
        keep <- keep & as.character(df$record_id) != as.character(exclude_id)
      }
      candidates <- df[which(keep), , drop = FALSE]
      if (!nrow(candidates)) {
        return(list(rows = empty, start = start_dt, end = end_dt))
      }

      candidate_start <- as.numeric(candidates$start_dt)
      candidate_end <- as.numeric(candidates$end_dt)
      selected <- rep(FALSE, nrow(candidates))
      repeat {
        idx <- which(
          !selected &
            candidate_start <= end_num &
            candidate_end >= start_num
        )
        if (!length(idx)) {
          break
        }
        selected[idx] <- TRUE
        start_num <- min(start_num, candidate_start[idx])
        end_num <- max(end_num, candidate_end[idx])
      }

      list(
        rows = candidates[selected, , drop = FALSE],
        start = as.POSIXct(start_num, origin = "1970-01-01", tz = "UTC"),
        end = as.POSIXct(end_num, origin = "1970-01-01", tz = "UTC")
      )
    }

    confirmation_message <- function(action) {
      data <- assignments()
      current <- switch(
        action$kind,
        grade = data$grades,
        approval = data$approvals,
        qualifier = data$qualifiers,
        correction = data$corrections
      )
      exclude_id <- if (!is.null(action$record)) {
        action$record$record_id
      } else {
        NULL
      }
      overlaps <- overlap_records(
        current,
        action$start_dt,
        action$end_dt,
        exclude_id = exclude_id
      )
      auto_screened_notice <- NULL
      if (action$kind %in% c("grade", "qualifier")) {
        screened <- data$approvals[
          data$approvals$type_code == "S" &
            data$approvals$start_dt < action$end_dt &
            data$approvals$end_dt > action$start_dt,
          ,
          drop = FALSE
        ]
        if (nrow(screened)) {
          auto_screened_notice <- tags$div(
            class = "alert alert-warning",
            "This manual change overlaps approval 'Auto screened, no human review'. If this edit reflects human review, consider changing the approval as well. The approval will remain unchanged unless you edit it separately."
          )
        }
      }

      if (action$kind %in% c("grade", "approval") && nrow(overlaps)) {
        return(tagList(
          p(sprintf(
            "The new %s range [%s, %s) replaces the overlapping portion of these records. Dates outside the new range are kept by trimming or splitting existing ranges; a fully covered record is removed.",
            action$kind,
            format_datetime(action$start_dt),
            format_datetime(action$end_dt)
          )),
          tags$ul(lapply(
            describe_replacement_effects(
              overlaps,
              action$start_dt,
              action$end_dt
            ),
            tags$li
          )),
          auto_screened_notice
        ))
      }

      if (identical(action$kind, "qualifier")) {
        merge <- qualifier_merge_component(
          current,
          action$type_id,
          action$start_dt,
          action$end_dt,
          exclude_id = exclude_id
        )
        if (!nrow(merge$rows)) {
          return(auto_screened_notice)
        }
        return(tagList(
          p(sprintf(
            "This %s qualifier will merge with the listed range(s) for the same qualifier into one range: [%s, %s). Different specific qualifier types may overlap; UNK and UNS cannot overlap any other qualifier.",
            if (is.null(action$record)) "new" else "edited",
            format_datetime(merge$start),
            format_datetime(merge$end)
          )),
          tags$ul(lapply(describe_overlaps(merge$rows), tags$li)),
          auto_screened_notice
        ))
      }

      if (identical(action$kind, "correction")) {
        overlap_text <- if (nrow(overlaps)) {
          tags$ul(lapply(describe_overlaps(overlaps), tags$li))
        } else {
          p("No existing corrections overlap this range.")
        }
        verb <- if (is.null(action$record)) "added" else "updated"
        return(tagList(
          p(sprintf(
            "This correction will be %s for the record dates above. Corrections can stack and are evaluated in priority order; this type has priority %s.",
            verb,
            action$correction$priority
          )),
          overlap_text
        ))
      }

      auto_screened_notice
    }

    write_range_assignment <- function(action) {
      spec <- switch(
        action$kind,
        grade = list(
          table = "continuous.grades",
          id = "grade_id",
          type = "grade_type_id"
        ),
        approval = list(
          table = "continuous.approvals",
          id = "approval_id",
          type = "approval_type_id"
        ),
        qualifier = list(
          table = "continuous.qualifiers",
          id = "qualifier_id",
          type = "qualifier_type_id"
        )
      )
      con <- session$userData$AquaCache
      ts_id <- selected_ts()

      DBI::dbWithTransaction(con, {
        # Serialize these edits per timeseries so a second admin cannot insert
        # an overlapping range between the check and its bound adjustments.
        DBI::dbGetQuery(
          con,
          "WITH range_lock AS MATERIALIZED (
             SELECT pg_advisory_xact_lock(
               hashtext($1)::integer,
               hashtext($2)::integer
             )
           )
           SELECT 1 AS locked FROM range_lock",
          params = list(
            paste0("YGwater range ", spec$table),
            as.character(ts_id)
          )
        )
        existing <- DBI::dbGetQuery(
          con,
          sprintf(
            "SELECT %s AS record_id, %s AS type_id, start_datetime AS start_dt, end_datetime AS end_dt,
                    COALESCE(no_source_update, FALSE) AS no_source_update
             FROM %s WHERE timeseries_id = $1",
            spec$id,
            spec$type,
            spec$table
          ),
          params = list(ts_id)
        )
        if (identical(action$kind, "qualifier")) {
          existing$type_code <- module_data$qualifier_types$qualifier_type_code[
            match(
              existing$type_id,
              module_data$qualifier_types$qualifier_type_id
            )
          ]
          editing_row <- if (is.null(action$record)) {
            rep(TRUE, nrow(existing))
          } else {
            as.character(existing$record_id) !=
              as.character(action$record$record_id)
          }
          conflict_start <- action$start_dt
          conflict_end <- action$end_dt
          merge <- qualifier_merge_component(
            existing,
            action$type_id,
            action$start_dt,
            action$end_dt,
            exclude_id = if (is.null(action$record)) {
              NULL
            } else {
              action$record$record_id
            }
          )
          if (nrow(merge$rows)) {
            conflict_start <- merge$start
            conflict_end <- merge$end
          }
          interval_overlap <-
            as.numeric(existing$start_dt) < as.numeric(conflict_end) &
            as.numeric(existing$end_dt) > as.numeric(conflict_start)
          conflict <- if (action$type_code %in% c("UNK", "UNS")) {
            editing_row &
              interval_overlap &
              existing$type_code != action$type_code
          } else {
            editing_row &
              interval_overlap &
              existing$type_code %in% c("UNK", "UNS")
          }
          if (any(conflict, na.rm = TRUE)) {
            stop(
              "Unknown (UNK) and unspecified (UNS) qualifiers cannot overlap any other qualifier. Remove or trim the conflicting qualifier range first."
            )
          }
        }

        record <- action$record
        record_id <- if (is.null(record)) NULL else record$record_id
        if (action$kind %in% c("grade", "approval")) {
          not_current <- if (is.null(record_id)) {
            rep(TRUE, nrow(existing))
          } else {
            as.character(existing$record_id) != as.character(record_id)
          }
          conflict_idx <- which(
            not_current &
              !is.na(existing$start_dt) &
              !is.na(existing$end_dt) &
              as.numeric(existing$start_dt) < as.numeric(action$end_dt) &
              as.numeric(existing$end_dt) > as.numeric(action$start_dt)
          )

          for (i in conflict_idx) {
            old_start <- existing$start_dt[i]
            old_end <- existing$end_dt[i]
            keeps_left <- as.numeric(old_start) < as.numeric(action$start_dt)
            keeps_right <- as.numeric(old_end) > as.numeric(action$end_dt)
            if (keeps_left && keeps_right) {
              DBI::dbExecute(
                con,
                sprintf(
                  "UPDATE %s SET end_datetime = $1 WHERE %s = $2",
                  spec$table,
                  spec$id
                ),
                params = list(action$start_dt, existing$record_id[i])
              )
              DBI::dbExecute(
                con,
                sprintf(
                  "INSERT INTO %s (timeseries_id, %s, start_datetime, end_datetime,
                                  no_source_update)
                   VALUES ($1, $2, $3, $4, $5)",
                  spec$table,
                  spec$type
                ),
                params = list(
                  ts_id,
                  existing$type_id[i],
                  action$end_dt,
                  old_end,
                  existing$no_source_update[i]
                )
              )
            } else if (keeps_left) {
              DBI::dbExecute(
                con,
                sprintf(
                  "UPDATE %s SET end_datetime = $1 WHERE %s = $2",
                  spec$table,
                  spec$id
                ),
                params = list(action$start_dt, existing$record_id[i])
              )
            } else if (keeps_right) {
              DBI::dbExecute(
                con,
                sprintf(
                  "UPDATE %s SET start_datetime = $1 WHERE %s = $2",
                  spec$table,
                  spec$id
                ),
                params = list(action$end_dt, existing$record_id[i])
              )
            } else {
              DBI::dbExecute(
                con,
                sprintf(
                  "DELETE FROM %s WHERE %s = $1",
                  spec$table,
                  spec$id
                ),
                params = list(existing$record_id[i])
              )
            }
          }

          if (is.null(record_id)) {
            DBI::dbExecute(
              con,
              sprintf(
                "INSERT INTO %s (timeseries_id, %s, start_datetime, end_datetime,
                                no_source_update)
                 VALUES ($1, $2, $3, $4, $5)",
                spec$table,
                spec$type
              ),
              params = list(
                ts_id,
                as.integer(action$type_id),
                action$start_dt,
                action$end_dt,
                action$no_source_update
              )
            )
          } else {
            DBI::dbExecute(
              con,
              sprintf(
                "UPDATE %s SET %s = $1, start_datetime = $2, end_datetime = $3,
                               no_source_update = $4
                 WHERE %s = $5",
                spec$table,
                spec$type,
                spec$id
              ),
              params = list(
                as.integer(action$type_id),
                action$start_dt,
                action$end_dt,
                action$no_source_update,
                record_id
              )
            )
          }
          list(merged = 0L)
        } else {
          merge <- qualifier_merge_component(
            existing,
            action$type_id,
            action$start_dt,
            action$end_dt,
            exclude_id = record_id
          )
          merged_ids <- merge$rows$record_id
          if (!is.null(record_id)) {
            keeper_id <- record_id
          } else if (length(merged_ids)) {
            order_idx <- order(
              as.numeric(merge$rows$start_dt),
              as.character(merged_ids)
            )
            keeper_id <- merged_ids[order_idx[1]]
          } else {
            keeper_id <- NULL
          }

          if (!is.null(keeper_id)) {
            if (length(merged_ids)) {
              delete_ids <- merged_ids[
                as.character(merged_ids) != as.character(keeper_id)
              ]
              for (id in delete_ids) {
                DBI::dbExecute(
                  con,
                  sprintf(
                    "DELETE FROM %s WHERE %s = $1",
                    spec$table,
                    spec$id
                  ),
                  params = list(id)
                )
              }
            }
            DBI::dbExecute(
              con,
              sprintf(
                "UPDATE %s SET %s = $1, start_datetime = $2, end_datetime = $3,
                               no_source_update = $4
                 WHERE %s = $5",
                spec$table,
                spec$type,
                spec$id
              ),
              params = list(
                as.integer(action$type_id),
                merge$start,
                merge$end,
                action$no_source_update,
                keeper_id
              )
            )
          } else {
            DBI::dbExecute(
              con,
              sprintf(
                "INSERT INTO %s (timeseries_id, %s, start_datetime, end_datetime,
                                no_source_update)
                 VALUES ($1, $2, $3, $4, $5)",
                spec$table,
                spec$type
              ),
              params = list(
                ts_id,
                as.integer(action$type_id),
                action$start_dt,
                action$end_dt,
                action$no_source_update
              )
            )
          }
          list(merged = as.integer(length(merged_ids)))
        }
      })
    }

    commit_action <- function(action) {
      kind <- action$kind
      record <- action$record

      if (is.null(record)) {
        if (!isTRUE(module_data$privileges[[paste0(kind, "_insert")]])) {
          showNotification(
            "You do not have permission to add records to this table.",
            type = "error"
          )
          return(FALSE)
        }
      } else {
        if (!isTRUE(module_data$privileges[[paste0(kind, "_update")]])) {
          showNotification(
            "You do not have permission to update this record.",
            type = "error"
          )
          return(FALSE)
        }
      }

      if (identical(kind, "correction")) {
        correction <- action$correction
        if (is.null(record)) {
          query <- paste(
            "INSERT INTO continuous.corrections",
            "(timeseries_id, start_datetime, end_datetime, correction_type, value1,",
            " value2, timestep_window, equation)",
            "VALUES ($1, $2, $3, $4, $5, $6,",
            " CASE WHEN $7::integer IS NULL THEN NULL",
            "      ELSE make_interval(secs => $7::integer) END,",
            " $8)"
          )
          params <- list(
            selected_ts(),
            action$start_dt,
            action$end_dt,
            correction$type_id,
            correction$value1,
            correction$value2,
            correction$window,
            correction$equation
          )
        } else {
          query <- paste(
            "UPDATE continuous.corrections",
            "SET correction_type = $1, start_datetime = $2, end_datetime = $3,",
            "    value1 = $4, value2 = $5,",
            "    timestep_window = CASE WHEN $6::integer IS NULL THEN NULL",
            "      ELSE make_interval(secs => $6::integer) END,",
            "    equation = $7",
            "WHERE correction_id = $8"
          )
          params <- list(
            correction$type_id,
            action$start_dt,
            action$end_dt,
            correction$value1,
            correction$value2,
            correction$window,
            correction$equation,
            record$record_id
          )
        }
        res <- tryCatch(
          DBI::dbExecute(
            session$userData$AquaCache,
            query,
            params = params
          ),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error")
            NULL
          }
        )
      } else {
        res <- tryCatch(
          write_range_assignment(action),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error")
            NULL
          }
        )
      }
      if (is.null(res)) {
        return(FALSE)
      }

      showNotification(
        if (identical(kind, "qualifier") && res$merged > 0L) {
          "Qualifier ranges merged successfully."
        } else if (is.null(record)) {
          "Record added successfully."
        } else {
          "Record updated successfully."
        },
        type = "message"
      )
      assignment_refresh(assignment_refresh() + 1)
      selected_record(NULL)
      if (identical(kind, "correction")) {
        clear_correction_form()
      } else {
        updateSelectizeInput(
          session,
          "attribute_value",
          selected = character(0)
        )
        updateCheckboxInput(session, "no_source_update", value = TRUE)
      }
      proxy <- DT::dataTableProxy(ns("active_assignments"), session = session)
      DT::selectRows(proxy, NULL)
      TRUE
    }

    observeEvent(input$apply_attribute, {
      req(selected_ts())
      err <- record_range_error()
      if (!is.null(err)) {
        showNotification(err, type = "error")
        return()
      }
      rng <- record_range()
      if (is.null(rng)) {
        showNotification(
          "Enter valid record start and end datetimes.",
          type = "error"
        )
        return()
      }

      kind <- active_kind()
      record <- selected_record()
      action <- list(
        kind = kind,
        record = record,
        start_dt = rng$start,
        end_dt = rng$end
      )

      if (identical(kind, "correction")) {
        correction <- tryCatch(
          correction_form_values(),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error")
            NULL
          }
        )
        if (is.null(correction)) {
          return()
        }
        action$correction <- correction
      } else {
        type_id <- input$attribute_value
        type_ids <- switch(
          kind,
          grade = module_data$grade_types$grade_type_id,
          approval = module_data$approval_types$approval_type_id,
          qualifier = module_data$qualifier_types$qualifier_type_id
        )
        if (
          is.null(type_id) ||
            length(type_id) != 1L ||
            is.na(type_id) ||
            !as.character(type_id) %in% as.character(type_ids)
        ) {
          showNotification(
            "Select an attribute value before applying.",
            type = "warning"
          )
          return()
        }
        action$type_id <- as.integer(type_id)
        if (identical(kind, "qualifier")) {
          action$type_code <- module_data$qualifier_types$qualifier_type_code[
            match(
              action$type_id,
              module_data$qualifier_types$qualifier_type_id
            )
          ]
        }
        action$no_source_update <- !identical(input$no_source_update, FALSE)
      }

      msg <- confirmation_message(action)
      if (!is.null(msg)) {
        pending_action(action)
        showModal(modalDialog(
          title = "Confirm change",
          msg,
          footer = tagList(
            modalButton("Cancel"),
            actionButton(ns("confirm_apply_attribute"), "Apply")
          )
        ))
        return()
      }

      commit_action(action)
    })

    observeEvent(input$confirm_apply_attribute, {
      action <- pending_action()
      removeModal()
      pending_action(NULL)
      if (!is.null(action)) {
        commit_action(action)
      }
    })

    observeEvent(input$delete_attribute, {
      req(selected_ts())
      record <- selected_record()
      if (is.null(record)) {
        showNotification("Select a record to delete.", type = "warning")
        return()
      }
      kind <- active_kind()
      if (!isTRUE(module_data$privileges[[paste0(kind, "_delete")]])) {
        showNotification(
          "You do not have permission to delete this record.",
          type = "error"
        )
        return()
      }
      table_name <- switch(
        kind,
        grade = "continuous.grades",
        approval = "continuous.approvals",
        qualifier = "continuous.qualifiers",
        correction = "continuous.corrections"
      )
      id_col <- switch(
        kind,
        grade = "grade_id",
        approval = "approval_id",
        qualifier = "qualifier_id",
        correction = "correction_id"
      )
      query <- sprintf("DELETE FROM %s WHERE %s = $1", table_name, id_col)
      res <- tryCatch(
        DBI::dbExecute(
          session$userData$AquaCache,
          query,
          params = list(record$record_id)
        ),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (!is.null(res)) {
        showNotification("Record deleted successfully.", type = "message")
        assignment_refresh(assignment_refresh() + 1)
        selected_record(NULL)
        proxy <- DT::dataTableProxy("active_assignments")
        DT::selectRows(proxy, NULL)
      }
    })

    snap_events <- reactive({
      req(selected_ts())
      data <- assignments()
      out <- data.frame()

      add_interval_events <- function(df, source) {
        if (is.null(df) || !nrow(df)) {
          return(data.frame())
        }
        data.frame(
          Source = source,
          Description = df$description,
          start_dt = df$start_dt,
          end_dt = df$end_dt,
          stringsAsFactors = FALSE
        )
      }

      out <- rbind(
        out,
        add_interval_events(data$grades, "Grade"),
        add_interval_events(data$approvals, "Approval"),
        add_interval_events(data$qualifiers, "Qualifier"),
        add_interval_events(data$corrections, "Correction"),
        add_interval_events(field_visits(), "Field visit")
      )

      readings <- discrete_readings()
      if (!is.null(readings) && nrow(readings)) {
        out <- rbind(
          out,
          data.frame(
            Source = readings$reading_type,
            Description = ifelse(
              is.na(readings$note),
              readings$reading_type,
              readings$note
            ),
            start_dt = readings$datetime,
            end_dt = as.POSIXct(NA, tz = "UTC"),
            stringsAsFactors = FALSE
          )
        )
      }

      events <- instrument_events()
      if (!is.null(events) && nrow(events)) {
        out <- rbind(
          out,
          data.frame(
            Source = events$event_type,
            Description = paste(events$instrument, events$components),
            start_dt = events$datetime,
            end_dt = as.POSIXct(NA, tz = "UTC"),
            stringsAsFactors = FALSE
          )
        )
      }

      if (!nrow(out)) {
        return(out)
      }
      out$start_dt <- as.POSIXct(out$start_dt, tz = "UTC")
      out$end_dt <- as.POSIXct(out$end_dt, tz = "UTC")
      out <- out[order(out$start_dt, out$Source), , drop = FALSE]
      row.names(out) <- NULL
      out
    })

    output$snap_events <- DT::renderDT({
      df <- snap_events()
      if (is.null(df) || !nrow(df)) {
        return(DT::datatable(
          data.frame(Message = "No snap points available for this selection."),
          options = list(dom = 't'),
          selection = 'none'
        ))
      }
      display <- data.frame(
        Source = df$Source,
        Description = df$Description,
        Start = vapply(df$start_dt, format_datetime, character(1)),
        End = vapply(df$end_dt, format_datetime, character(1)),
        stringsAsFactors = FALSE
      )
      DT::datatable(
        display,
        selection = 'single',
        options = list(
          pageLength = 5,
          lengthChange = FALSE,
          scrollX = TRUE
        )
      )
    })

    selected_snap_event <- reactive({
      idx <- input$snap_events_rows_selected
      df <- snap_events()
      if (!length(idx) || is.null(df) || !nrow(df) || idx > nrow(df)) {
        return(NULL)
      }
      df[idx, , drop = FALSE]
    })

    observeEvent(input$snap_start, {
      event <- selected_snap_event()
      if (is.null(event)) {
        showNotification("Select a snap row first.", type = "warning")
        return()
      }
      set_datetime_input("start_dt", event$start_dt)
      next_edge("end")
    })

    observeEvent(input$snap_end, {
      event <- selected_snap_event()
      if (is.null(event)) {
        showNotification("Select a snap row first.", type = "warning")
        return()
      }
      end_value <- if (!is.na(event$end_dt)) event$end_dt else event$start_dt
      set_datetime_input("end_dt", end_value)
      next_edge("start")
    })

    observeEvent(input$snap_range, {
      event <- selected_snap_event()
      if (is.null(event)) {
        showNotification("Select a snap row first.", type = "warning")
        return()
      }
      if (is.na(event$end_dt) || event$start_dt >= event$end_dt) {
        showNotification(
          "The selected snap row is a point event. Use Set start or Set end.",
          type = "warning"
        )
        return()
      }
      set_range_inputs(event$start_dt, event$end_dt)
    })

    observeEvent(input$pick_start_dt, {
      req(selected_ts())
      plot_click_target("start")
      set_plot_dragmode("zoom")
    })

    observeEvent(input$pick_end_dt, {
      req(selected_ts())
      plot_click_target("end")
      set_plot_dragmode("zoom")
    })

    observeEvent(input$pick_range_dt, {
      req(selected_ts())
      plot_click_target(NULL)
      set_plot_dragmode("select")
    })

    handle_plot_selection <- function(selection) {
      if (!identical(plot_dragmode(), "select")) {
        return()
      }
      if (is.null(selection) || !length(selection) || is.null(selection$x)) {
        return()
      }
      times <- vapply(selection$x, to_posix_from_event, as.POSIXct(NA))
      times <- times[!is.na(times)]
      if (!length(times)) {
        return()
      }
      times <- sort(times)
      set_range_inputs(times[1], times[length(times)])
      set_plot_dragmode("zoom")
    }

    update_datetime_from_plot_click <- function(click) {
      target <- plot_click_target()
      if (is.null(target)) {
        return()
      }
      if (is.null(click) || is.null(click$x)) {
        return()
      }
      dt <- to_posix_from_event(click$x)
      if (is.na(dt)) {
        return()
      }
      if (identical(target, "start")) {
        set_datetime_input("start_dt", dt)
      } else {
        set_datetime_input("end_dt", dt)
      }
      plot_click_target(NULL)
    }

    relayout_x_range <- function(relayout) {
      if (is.null(relayout) || !length(relayout)) {
        return(NULL)
      }
      start_value <- relayout[["xaxis.range[0]"]]
      end_value <- relayout[["xaxis.range[1]"]]
      if (
        (is.null(start_value) || is.null(end_value)) &&
          !is.null(relayout[["xaxis.range"]]) &&
          length(relayout[["xaxis.range"]]) >= 2
      ) {
        start_value <- relayout[["xaxis.range"]][[1]]
        end_value <- relayout[["xaxis.range"]][[2]]
      }
      if (is.null(start_value) || is.null(end_value)) {
        return(NULL)
      }
      start_dt <- to_posix_from_event(start_value)
      end_dt <- to_posix_from_event(end_value)
      if (is.na(start_dt) || is.na(end_dt)) {
        return(NULL)
      }
      if (start_dt > end_dt) {
        tmp <- start_dt
        start_dt <- end_dt
        end_dt <- tmp
      }
      list(start = start_dt, end = end_dt)
    }

    clamp_to_timeseries_range <- function(rng) {
      if (is.null(rng)) {
        return(NULL)
      }
      row <- ts_meta()[ts_meta()$timeseries_id == selected_ts(), ]
      if (nrow(row)) {
        if (!is.na(row$start_datetime[[1]])) {
          ts_start <- as.POSIXct(row$start_datetime[[1]], tz = "UTC")
          if (!is.na(ts_start) && rng$start < ts_start) {
            rng$start <- ts_start
          }
        }
        if (!is.na(row$end_datetime[[1]])) {
          ts_end <- as.POSIXct(row$end_datetime[[1]], tz = "UTC")
          if (!is.na(ts_end) && rng$end > ts_end) {
            rng$end <- ts_end
          }
        }
      }
      if (rng$start >= rng$end) {
        return(NULL)
      }
      rng
    }

    expand_loaded_plot_range <- function(requested) {
      requested <- clamp_to_timeseries_range(requested)
      if (is.null(requested)) {
        return()
      }
      current <- plot_range()
      if (is.null(current)) {
        loaded_plot_range(requested)
        return()
      }
      span <- as.numeric(difftime(current$end, current$start, units = "secs"))
      tolerance <- if (is.finite(span)) max(span * 0.01, 60) else 60
      outside <- requested$start < current$start - tolerance ||
        requested$end > current$end + tolerance
      if (!outside) {
        return()
      }
      expanded <- list(
        start = min(current$start, requested$start, na.rm = TRUE),
        end = max(current$end, requested$end, na.rm = TRUE)
      )
      loaded_plot_range(clamp_to_timeseries_range(expanded))
    }

    observeEvent(
      plotly::event_data("plotly_brushed", source = ns("ts_plot")),
      {
        req(selected_ts())
        handle_plot_selection(
          plotly::event_data("plotly_brushed", source = ns("ts_plot"))
        )
      },
      ignoreNULL = TRUE
    )

    observeEvent(
      plotly::event_data("plotly_selected", source = ns("ts_plot")),
      {
        req(selected_ts())
        handle_plot_selection(
          plotly::event_data("plotly_selected", source = ns("ts_plot"))
        )
      },
      ignoreNULL = TRUE
    )

    observeEvent(
      input$plot_area_click,
      {
        req(selected_ts())
        update_datetime_from_plot_click(input$plot_area_click)
      },
      ignoreNULL = TRUE
    )

    observeEvent(
      plotly::event_data("plotly_relayout", source = ns("ts_plot")),
      {
        req(selected_ts())
        relayout <- plotly::event_data(
          "plotly_relayout",
          source = ns("ts_plot")
        )
        if (is.null(relayout) || !length(relayout)) {
          return()
        }
        if (isTRUE(relayout[["xaxis.autorange"]])) {
          visible_plot_range(NULL)
          return()
        }
        rng <- relayout_x_range(relayout)
        if (is.null(rng)) {
          return()
        }
        visible_plot_range(rng)
        expand_loaded_plot_range(rng)
      },
      ignoreNULL = TRUE
    )

    add_interval_shapes <- function(shapes, df, opacity = 0.12) {
      if (is.null(df) || !nrow(df)) {
        return(shapes)
      }
      for (i in seq_len(nrow(df))) {
        row <- df[i, ]
        if (is.na(row$start_dt) || is.na(row$end_dt)) {
          next
        }
        fill_col <- tryCatch(
          grDevices::adjustcolor(row$color_code, alpha.f = opacity),
          error = function(e) {
            grDevices::adjustcolor("#cccccc", alpha.f = opacity)
          }
        )
        shapes[[length(shapes) + 1]] <- list(
          type = "rect",
          x0 = row$start_dt,
          x1 = row$end_dt,
          y0 = 0,
          y1 = 1,
          xref = "x",
          yref = "paper",
          fillcolor = fill_col,
          line = list(width = 0),
          layer = "below"
        )
      }
      shapes
    }

    build_status_bands_plot <- function(assignments_list, plot_source) {
      rng <- plot_range()
      if (is.null(rng)) {
        return(NULL)
      }
      bands <- plotly::plot_ly(source = plot_source)
      rows <- data.frame(
        kind = c("approval", "grade", "qualifier"),
        label = c("Approval", "Grade", "Qualifier"),
        y0 = c(2.2, 1.1, 0),
        y1 = c(3.2, 2.1, 1),
        stringsAsFactors = FALSE
      )
      polygons <- data.frame()

      add_kind <- function(df, kind, y0, y1) {
        if (is.null(df) || !nrow(df)) {
          return(data.frame())
        }
        df <- df[
          !is.na(df$start_dt) &
            !is.na(df$end_dt) &
            df$start_dt <= rng$end &
            df$end_dt >= rng$start,
          ,
          drop = FALSE
        ]
        if (!nrow(df)) {
          return(data.frame())
        }
        out <- data.frame()
        for (i in seq_len(nrow(df))) {
          start_dt <- max(df$start_dt[i], rng$start, na.rm = TRUE)
          end_dt <- min(df$end_dt[i], rng$end, na.rm = TRUE)
          if (start_dt >= end_dt) {
            next
          }
          id <- paste(kind, i, sep = "_")
          out <- rbind(
            out,
            data.frame(
              id = id,
              datetime = c(start_dt, start_dt, end_dt, end_dt),
              y = c(y0, y1, y1, y0),
              color = df$color_code[i],
              text = paste0(
                tools::toTitleCase(kind),
                ": ",
                df$description[i]
              ),
              stringsAsFactors = FALSE
            )
          )
        }
        out
      }

      for (i in seq_len(nrow(rows))) {
        df <- switch(
          rows$kind[i],
          approval = assignments_list$approvals,
          grade = assignments_list$grades,
          qualifier = assignments_list$qualifiers
        )
        polygons <- rbind(
          polygons,
          add_kind(df, rows$kind[i], rows$y0[i], rows$y1[i])
        )
      }

      if (nrow(polygons)) {
        polygons$datetime <- as.POSIXct(polygons$datetime, tz = "UTC")
        bands <- plotly::add_polygons(
          bands,
          data = polygons,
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
        )
      }

      annotations <- lapply(seq_len(nrow(rows)), function(i) {
        list(
          x = 0,
          y = (rows$y0[i] + rows$y1[i]) / 2,
          xref = "paper",
          yref = "y",
          text = rows$label[i],
          showarrow = FALSE,
          xanchor = "right",
          yanchor = "middle",
          font = list(size = 10)
        )
      })

      plotly::layout(
        bands,
        xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE),
        yaxis = list(
          range = c(0, 3.2),
          showticklabels = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          fixedrange = TRUE
        ),
        annotations = annotations,
        margin = list(t = 0, b = 20),
        font = list(family = "Nunito Sans")
      )
    }

    add_plot_area_click_handler <- function(plot) {
      htmlwidgets::onRender(
        plot,
        sprintf(
          "function(el, x) {
            if (el._ygPlotRangeClickBound) return;
            el._ygPlotRangeClickBound = true;
            var down = null;
            el.addEventListener('mousedown', function(evt) {
              down = {x: evt.clientX, y: evt.clientY};
            }, true);
            el.addEventListener('click', function(evt) {
              if (!window.Shiny || !down) return;
              if (evt.target && evt.target.closest && evt.target.closest('.modebar')) return;
              if (Math.abs(evt.clientX - down.x) > 4 || Math.abs(evt.clientY - down.y) > 4) return;
              var gd = document.getElementById(el.id);
              if (!gd || !gd._fullLayout || !gd._fullLayout.xaxis) return;
              var xaxis = gd._fullLayout.xaxis;
              var rect = gd.getBoundingClientRect();
              var offset = xaxis._offset || gd._fullLayout.margin.l || 0;
              var length = xaxis._length || 0;
              var px = evt.clientX - rect.left - offset;
              if (px < 0 || px > length) return;
              var value = null;
              if (typeof xaxis.p2d === 'function') {
                value = xaxis.p2d(px);
              } else if (typeof xaxis.p2l === 'function') {
                value = xaxis.p2l(px);
              } else if (typeof xaxis.p2c === 'function') {
                value = xaxis.p2c(px);
              }
              if (value === null || value === undefined) return;
              Shiny.setInputValue('%s', {x: value, nonce: Date.now() + Math.random()}, {priority: 'event'});
            }, true);
          }",
          ns("plot_area_click")
        )
      )
    }

    output$ts_plot <- plotly::renderPlotly({
      req(selected_ts())
      rng <- selected_range()
      view_rng <- plot_visible_range()
      req(view_rng)
      df <- ts_data()
      plot_source <- ns("ts_plot")
      readings <- discrete_readings()
      events <- instrument_events()

      if (!nrow(df) && !nrow(readings) && !nrow(events)) {
        empty_plot <- plotly::plotly_empty(
          type = "scatter",
          mode = "lines",
          source = plot_source
        ) |>
          plotly::layout(
            title = NULL,
            xaxis = list(
              title = "Datetime",
              range = c(view_rng$start, view_rng$end)
            ),
            yaxis = list(title = "Value"),
            dragmode = plot_dragmode()
          )
        return(add_plot_area_click_handler(empty_plot))
      }

      visits <- field_visits()
      assignments_list <- assignments()
      y_vals <- c(df$value_raw, df$value_corrected, readings$value)
      y_vals <- y_vals[is.finite(y_vals)]
      y_range <- if (length(y_vals)) range(y_vals) else c(0, 1)
      if (diff(y_range) == 0) {
        y_range <- y_range + c(-0.5, 0.5)
      }
      event_y <- y_range[1] + 0.04 * diff(y_range)

      shapes <- list()
      if (!is.null(rng)) {
        shapes[[1]] <- list(
          type = "rect",
          x0 = rng$start,
          x1 = rng$end,
          y0 = 0,
          y1 = 1,
          xref = "x",
          yref = "paper",
          fillcolor = grDevices::adjustcolor("#FBE5B2", alpha.f = 0.35),
          line = list(color = "#A66F00", width = 1, dash = "dot"),
          layer = "below"
        )
      }

      if (isTRUE(input$show_attribute_bands)) {
        shapes <- add_interval_shapes(
          shapes,
          assignments_list$corrections,
          0.08
        )
      }

      if (isTRUE(input$show_field_readings) && nrow(visits)) {
        visit_shapes <- visits
        visit_shapes$color_code <- "#6C757D"
        shapes <- add_interval_shapes(shapes, visit_shapes, 0.08)
      }

      if (isTRUE(input$show_instrument_events) && nrow(events)) {
        for (i in seq_len(nrow(events))) {
          shapes[[length(shapes) + 1]] <- list(
            type = "line",
            x0 = events$datetime[i],
            x1 = events$datetime[i],
            y0 = 0,
            y1 = 1,
            xref = "x",
            yref = "paper",
            line = list(color = "#7A9A01", width = 1, dash = "dash"),
            layer = "below"
          )
        }
      }

      p <- plotly::plot_ly(source = plot_source)
      hist <- historic_range_data()
      if (nrow(hist)) {
        p <- plotly::add_ribbons(
          p,
          data = hist,
          x = ~datetime,
          ymin = ~min,
          ymax = ~max,
          name = "Min-Max",
          fillcolor = "rgba(212, 236, 239, 0.85)",
          line = list(color = "rgba(212, 236, 239, 1)", width = 0.2),
          hoverinfo = "text",
          text = ~ paste0(
            "Min: ",
            round(min, 2),
            ", Max: ",
            round(max, 2),
            " (",
            as.Date(datetime),
            ")"
          )
        )
        p <- plotly::add_ribbons(
          p,
          data = hist,
          x = ~datetime,
          ymin = ~q25,
          ymax = ~q75,
          name = if (identical(input$historic_range_period, "30yr")) {
            "Typical 30 yrs"
          } else {
            "Typical"
          },
          fillcolor = "rgba(95, 157, 166, 0.45)",
          line = list(color = "rgba(95, 157, 166, 0.85)", width = 0.2),
          hoverinfo = "text",
          text = ~ paste0(
            "Q25: ",
            round(q25, 2),
            ", Q75: ",
            round(q75, 2),
            " (",
            as.Date(datetime),
            ")"
          )
        )
      }

      if ("value_raw" %in% names(df) && any(!is.na(df$value_raw))) {
        p <- plotly::add_lines(
          p,
          data = df,
          x = ~datetime,
          y = ~value_raw,
          name = "Raw",
          line = list(color = "#6C757D"),
          hoverinfo = "text",
          text = ~ paste0("Raw: ", round(value_raw, 4), " (", datetime, ")")
        )
      }
      if (nrow(df)) {
        p <- plotly::add_lines(
          p,
          data = df,
          x = ~datetime,
          y = ~value_corrected,
          name = "Corrected",
          line = list(color = "#0072B2"),
          hoverinfo = "text",
          text = ~ paste0(
            "Corrected: ",
            round(value_corrected, 4),
            " (",
            datetime,
            ")"
          )
        )
      }

      reading_types <- intersect(
        c("Field reading", "Laboratory reading"),
        readings$reading_type
      )
      for (reading_type in reading_types) {
        is_field <- reading_type == "Field reading"
        p <- plotly::add_markers(
          p,
          data = readings[
            readings$reading_type == reading_type,
            ,
            drop = FALSE
          ],
          x = ~datetime,
          y = ~value,
          name = paste0(reading_type, "s"),
          marker = list(
            symbol = if (is_field) "diamond" else "square",
            size = 9,
            color = if (is_field) "#D55E00" else "#7551A6",
            line = list(width = 1, color = "#FFFFFF")
          ),
          hoverinfo = "text",
          text = ~ paste0(reading_type, ": ", value, " (", datetime, ")")
        )
      }

      if (isTRUE(input$show_instrument_events) && nrow(events)) {
        events$plot_y <- event_y
        p <- plotly::add_markers(
          p,
          data = events,
          x = ~datetime,
          y = ~plot_y,
          name = "Instrument checks / calibrations",
          marker = list(
            symbol = "triangle-up",
            size = 10,
            color = "#7A9A01",
            line = list(width = 1, color = "#FFFFFF")
          ),
          hoverinfo = "text",
          text = ~ paste0(
            event_type,
            ": ",
            instrument,
            " ",
            components,
            " (",
            datetime,
            ")"
          )
        )
      }

      p <- plotly::layout(
        p,
        title = NULL,
        shapes = shapes,
        xaxis = list(
          title = "Datetime",
          range = c(view_rng$start, view_rng$end)
        ),
        yaxis = list(title = "Value"),
        dragmode = plot_dragmode(),
        hovermode = "x unified",
        legend = list(orientation = "h", yanchor = "bottom", y = 1.02),
        margin = list(t = 30)
      )

      if (isTRUE(input$show_attribute_bands)) {
        bands <- build_status_bands_plot(assignments_list, plot_source)
        if (!is.null(bands)) {
          p <- plotly::subplot(
            p,
            bands,
            nrows = 2,
            shareX = TRUE,
            margin = 0,
            heights = c(0.86, 0.14)
          )
          p <- plotly::layout(
            p,
            xaxis = list(range = c(view_rng$start, view_rng$end)),
            xaxis2 = list(range = c(view_rng$start, view_rng$end))
          )
        }
      }

      add_plot_area_click_handler(
        plotly::config(
          p,
          displaylogo = FALSE,
          modeBarButtonsToAdd = list("select2d"),
          modeBarButtonsToRemove = list("lasso2d")
        )
      )
    })
  })
}
