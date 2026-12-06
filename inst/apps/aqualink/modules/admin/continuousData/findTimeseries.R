# Search the enabled sources for an existing location, then hand an available
# candidate to the normal Add Timeseries workflow.
findTimeseriesUI <- function(id) {
  ns <- NS(id)
  page_fluid(
    YGwater:::shiny_ui_ready(ns("ready")),
    tags$h3("Find available timeseries"),
    fluidRow(
      column(
        6,
        selectizeInput(
          ns("location"),
          "AquaCache location",
          character(),
          width = "100%"
        )
      ),
      column(
        6,
        selectInput(
          ns("sources"),
          "Sources",
          choices = character(),
          multiple = TRUE,
          width = "100%"
        )
      )
    ),
    uiOutput(ns("provider_settings")),
    bslib::input_task_button(
      ns("check"),
      "Check sources",
      label_busy = "Checking sources..."
    ),
    uiOutput(ns("checks")),
    DT::DTOutput(ns("candidates")),
    uiOutput(ns("use_candidate"))
  )
}

findTimeseries <- function(id, on_select) {
  moduleServer(id, function(input, output, session) {
    req(isTRUE(session$userData$admin_privs$addTimeseries))
    locations <- DBI::dbGetQuery(
      session$userData$AquaCache,
      "SELECT location_id, name FROM public.locations ORDER BY name, location_id"
    )
    capabilities <- tryCatch(
      {
        sources <- getExportedValue(
          "AquaCache",
          "getTimeseriesDiscoverySources"
        )
        sources(session$userData$AquaCache)
      },
      error = function(e) NULL
    )
    source_labels <- if (is.null(capabilities)) {
      character()
    } else {
      stats::setNames(capabilities$label, capabilities$source_fx)
    }
    credential_fields <- stats::setNames(
      lapply(seq_len(NROW(capabilities)), function(i) {
        source_adapter_credential_arguments(capabilities[i, ])
      }),
      capabilities$source_fx
    )
    option_capabilities <- stats::setNames(
      lapply(seq_len(NROW(capabilities)), function(i) {
        adapter <- capabilities[i, ]
        adapter$argument_schema <- adapter$discovery_argument_schema
        adapter
      }),
      capabilities$source_fx
    )
    observeEvent(input$ready, {
      updateSelectizeInput(
        session,
        "location",
        choices = c(
          "Select a location" = "",
          stats::setNames(locations$location_id, locations$name)
        ),
        selected = "",
        server = TRUE
      )
      updateSelectInput(
        session,
        "sources",
        choices = stats::setNames(names(source_labels), source_labels),
        selected = names(source_labels)
      )
    })
    output$provider_settings <- renderUI({
      tagList(lapply(names(source_labels), function(source) {
        fields <- credential_fields[[source]]
        arguments <- source_adapter_argument_schema(option_capabilities[[
          source
        ]])$arguments
        if (!length(fields) && !length(arguments)) {
          return(NULL)
        }
        prefix <- paste0(source, "_")
        conditionalPanel(
          sprintf("(input.sources || []).includes('%s')", source),
          ns = session$ns,
          tags$details(
            tags$summary(paste(source_labels[[source]], "search settings")),
            lapply(arguments, function(argument) {
              source_adapter_argument_control(
                session$ns,
                argument,
                list(),
                input_prefix = prefix
              )
            }),
            if (length(fields)) {
              tagList(
                source_adapter_credentials_ui(session$ns, prefix, fields),
                tags$p(
                  class = "text-muted",
                  "Credentials entered here are used for this search only."
                )
              )
            }
          )
        )
      }))
    })
    status_labels <- c(
      available = "Available to add",
      registered = "Already registered",
      inactive = "Existing, inactive",
      historical = "Historical only",
      needs_review = "Needs review"
    )
    result <- reactiveVal(NULL)
    error_message <- reactiveVal(NULL)

    task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          tryCatch(
            {
              discover <- getExportedValue("AquaCache", "discoverTimeseries")
              con <- AquaCache::AquaConnect(
                name = request$config$dbName,
                host = request$config$dbHost,
                port = request$config$dbPort,
                username = request$config$dbUser,
                password = request$config$dbPass,
                silent = TRUE,
                check = FALSE
              )
              on.exit(DBI::dbDisconnect(con), add = TRUE)
              DBI::dbExecute(con, "SET default_transaction_read_only = on")
              args <- request$args
              args$con <- con
              list(value = do.call(discover, args))
            },
            error = function(e) {
              list(
                error = "Timeseries discovery failed. Check the AquaCache connection and installed package version."
              )
            }
          )
        },
        request = request,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("check")

    observeEvent(input$check, {
      req(isTRUE(session$userData$admin_privs$addTimeseries))
      req(!identical(task$status(), "running"))
      result(NULL)
      error_message(NULL)
      DT::selectRows(DT::dataTableProxy("candidates"), NULL)
      if (
        !isTruthy(input$location) ||
          !as.character(input$location) %in%
            as.character(locations$location_id) ||
          !length(input$sources) ||
          !all(input$sources %in% names(source_labels))
      ) {
        error_message("Select an AquaCache location and at least one source.")
        return()
      }
      args <- list(
        location_id = as.integer(input$location),
        sources = input$sources,
        source_options = list(),
        source_credentials = list()
      )
      for (source in input$sources) {
        prefix <- paste0(source, "_")
        options <- tryCatch(
          source_adapter_collect_args(
            input,
            option_capabilities[[source]],
            input_prefix = prefix
          ),
          error = identity
        )
        if (inherits(options, "error")) {
          error_message(conditionMessage(options))
          return()
        }
        args$source_options[[source]] <- options
        credentials <- tryCatch(
          source_adapter_temporary_credentials(
            input,
            prefix,
            credential_fields[[source]]
          ),
          error = identity
        )
        if (inherits(credentials, "error")) {
          error_message(conditionMessage(credentials))
          return()
        }
        if (length(credentials)) {
          args$source_credentials[[source]] <- credentials
        }
      }
      for (source in names(args$source_credentials)) {
        updateCheckboxInput(session, paste0(source, "_enabled"), value = FALSE)
        updateTextInput(session, paste0(source, "_username"), value = "")
        updateTextInput(session, paste0(source, "_password"), value = "")
      }
      config <- session$userData$config
      task$invoke(list(
        args = args,
        config = config[c("dbName", "dbHost", "dbPort", "dbUser", "dbPass")]
      ))
    })

    observe({
      outcome <- task$result()
      result(outcome$value)
      error_message(outcome$error)
    }) |>
      bindEvent(task$result())

    output$checks <- renderUI({
      if (is.null(capabilities)) {
        return(tags$p(
          class = "alert alert-warning mt-3",
          "Timeseries discovery requires the discovery functions in the AquaCache package."
        ))
      }
      if (!NROW(capabilities)) {
        return(tags$p(
          class = "alert alert-info mt-3",
          "No enabled source adapters support discovery."
        ))
      }
      if (isTruthy(error_message())) {
        return(tags$p(class = "alert alert-danger mt-3", error_message()))
      }
      outcome <- result()
      req(!is.null(outcome))
      tags$ul(
        class = "mt-3",
        lapply(seq_len(nrow(outcome$checks)), function(i) {
          row <- outcome$checks[i, ]
          tags$li(paste(
            c(
              source_labels[[row$source_fx]],
              row$target[nzchar(row$target)],
              row$message
            ),
            collapse = " | "
          ))
        })
      )
    })

    output$candidates <- DT::renderDT({
      candidates <- result()$candidates
      req(NROW(candidates) > 0L)
      DT::datatable(
        data.frame(
          Source = unname(source_labels[candidates$source_fx]),
          Station = candidates$station,
          Series = candidates$label,
          Units = candidates$unit,
          Details = candidates$details,
          Status = unname(status_labels[candidates$status]),
          `AquaCache ID` = candidates$timeseries_id,
          Evidence = candidates$evidence,
          `Numeric readings` = candidates$observation_count,
          `Last observed (UTC)` = format(
            candidates$last_seen,
            "%Y-%m-%d %H:%M",
            tz = "UTC"
          ),
          check.names = FALSE
        ),
        selection = "single",
        rownames = FALSE,
        options = list(pageLength = 15L, scrollX = TRUE)
      )
    })

    selected <- reactive({
      candidates <- result()$candidates
      row <- input$candidates_rows_selected
      req(length(row) == 1L, row >= 1L, row <= NROW(candidates))
      candidate <- candidates[row, ]
      req(
        identical(candidate$status, "available"),
        identical(candidate$location_id, as.integer(input$location))
      )
      candidate
    })
    output$use_candidate <- renderUI({
      selected()
      actionButton(
        session$ns("add_candidate"),
        "Open in Add Timeseries",
        class = "btn-primary mt-2"
      )
    })
    observeEvent(input$add_candidate, {
      req(isTRUE(session$userData$admin_privs$addTimeseries))
      row <- selected()
      on_select(list(
        token = YGwater:::shiny_ui_ready_token(),
        location_id = row$location_id,
        source_fx = row$source_fx,
        label = row$label,
        unit = row$unit,
        source_fx_args = row$source_fx_args[[1L]],
        form_values = row$form_values[[1L]]
      ))
    })
  })
}
