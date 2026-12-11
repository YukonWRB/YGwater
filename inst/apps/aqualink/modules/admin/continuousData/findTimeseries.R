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
    conditionalPanel(
      "output.has_results",
      ns = ns,
      tags$p(
        class = "text-muted small mb-2",
        tags$strong("Numeric readings"),
        "counts the numeric values found during discovery. Time windows and limits vary by source. A blank means the lookup did not count readings."
      ),
      tags$h4("Already registered"),
      DT::DTOutput(ns("registered")),
      tags$h4(class = "mt-4", "Available to add"),
      conditionalPanel(
        "output.has_other_results",
        ns = ns,
        checkboxInput(
          ns("include_other"),
          "Show historical results and results that need review"
        )
      ),
      DT::DTOutput(ns("candidates")),
      uiOutput(ns("use_candidate"))
    )
  )
}

findTimeseries <- function(id, on_select) {
  moduleServer(id, function(input, output, session) {
    req(isTRUE(session$userData$admin_privs$addTimeseries))
    locations <- DBI::dbGetQuery(
      session$userData$AquaCache,
      "SELECT location_id, name FROM public.locations ORDER BY name, location_id"
    )
    capabilities <- AquaCache::getTimeseriesDiscoverySources(
      session$userData$AquaCache
    )
    source_labels <- stats::setNames(capabilities$label, capabilities$source_fx)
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
    location_generation <- reactiveVal(0L)

    clear_results <- function() {
      result(NULL)
      error_message(NULL)
      updateCheckboxInput(session, "include_other", value = FALSE)
      DT::selectRows(DT::dataTableProxy("candidates"), NULL)
    }

    observeEvent(
      input$location,
      {
        # Invalidate the search even if the user switches back before it finishes.
        location_generation(location_generation() + 1L)
        clear_results()
      },
      ignoreNULL = FALSE,
      priority = 100
    )

    task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          outcome <- tryCatch(
            {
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
              list(value = do.call(AquaCache::discoverTimeseries, args))
            },
            error = function(e) {
              list(
                error = "Timeseries discovery failed. Check the AquaCache connection and try again."
              )
            }
          )
          outcome$location_generation <- request$location_generation
          outcome
        },
        request = request,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("check")

    observeEvent(input$check, {
      req(isTRUE(session$userData$admin_privs$addTimeseries))
      req(!identical(task$status(), "running"))
      clear_results()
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
        location_generation = location_generation(),
        args = args,
        config = config[c("dbName", "dbHost", "dbPort", "dbUser", "dbPass")]
      ))
    })

    observe({
      outcome <- task$result()
      req(identical(outcome$location_generation, location_generation()))
      result(outcome$value)
      error_message(outcome$error)
    }) |>
      bindEvent(task$result())

    output$checks <- renderUI({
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
      if (is.null(outcome)) {
        if (isTruthy(input$location) && !identical(task$status(), "running")) {
          return(tags$p(
            class = "text-muted mt-3",
            "Click Check sources to search this location."
          ))
        }
        return(NULL)
      }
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

    result_rows <- reactive({
      rows <- req(result())$candidates
      registered <- rows$status %in% c("registered", "inactive")
      available <- rows$status %in% "available"
      list(
        registered = rows[registered, ],
        available = rows[available, ],
        other = rows[!registered & !available, ]
      )
    })

    output$has_results <- reactive(!is.null(result()))
    outputOptions(output, "has_results", suspendWhenHidden = FALSE)

    output$has_other_results <- reactive({
      !is.null(result()) && nrow(result_rows()$other) > 0L
    })
    outputOptions(output, "has_other_results", suspendWhenHidden = FALSE)

    candidate_rows <- reactive({
      rows <- result_rows()
      # Appending other results keeps available row indices stable when toggled.
      if (isTRUE(input$include_other)) {
        return(data.table::rbindlist(list(rows$available, rows$other)))
      }
      rows$available
    })

    result_table <- function(rows, selection) {
      display <- data.frame(
        Source = factor(unname(source_labels[rows$source_fx])),
        Station = factor(rows$station),
        Series = rows$label,
        Units = factor(rows$unit),
        Details = factor(rows$details),
        Status = factor(unname(status_labels[rows$status])),
        `AquaCache ID` = rows$timeseries_id,
        Evidence = rows$evidence,
        `Numeric readings` = rows$observation_count,
        `Last observed (UTC)` = format(
          rows$last_seen,
          "%Y-%m-%d %H:%M",
          tz = "UTC"
        ),
        check.names = FALSE
      )
      DT::datatable(
        display,
        filter = "top",
        selection = selection,
        rownames = FALSE,
        # The results panel may still be hidden when DT receives fresh data.
        lazyRender = FALSE,
        options = list(pageLength = 15L, scrollX = TRUE)
      )
    }

    output$registered <- DT::renderDT({
      rows <- result_rows()$registered
      validate(need(
        nrow(rows) > 0L,
        "No registered timeseries matched this search."
      ))
      result_table(rows, selection = "none")
    })
    outputOptions(output, "registered", suspendWhenHidden = FALSE)

    output$candidates <- DT::renderDT({
      rows <- candidate_rows()
      validate(need(
        nrow(rows) > 0L,
        "No timeseries were found that are ready to add."
      ))
      result_table(rows, selection = "single")
    })
    outputOptions(output, "candidates", suspendWhenHidden = FALSE)

    selected <- reactive({
      candidates <- candidate_rows()
      row <- input$candidates_rows_selected
      req(
        length(row) == 1L,
        row >= 1L,
        row <= NROW(candidates),
        row %in% input$candidates_rows_all
      )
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
