syncContUI <- function(id) {
  ns <- NS(id)
  page_fluid(
    uiOutput(ns("banner")),
    h3("Synchronize continuous timeseries"),
    tooltip(
      checkboxInput(ns("all_ts"), "All timeseries", FALSE),
      "Selects all timeseries in the database. If unchecked, you can select specific timeseries from the table below.",
      placement = "right"
    ),
    conditionalPanel(
      condition = "input.all_ts == false",
      ns = ns,
      DT::DTOutput(ns("ts_table")),
      checkboxInput(
        ns("select_filtered_ts"),
        "Select all filtered records",
        FALSE
      )
    ),
    dateInput(ns("start"), "Start datetime", value = Sys.Date() - 30),
    selectInput(
      ns("active"),
      "Active status behavior",
      choices = stats::setNames(
        c("default", "all"),
        c("Labelled 'active' = TRUE only", "All")
      ),
      selected = "default"
    ),
    checkboxInput(ns("parallel"), "Run in parallel", FALSE),
    input_task_button(ns("run"), "Synchronize"),
    # Small divider
    hr(),
    DT::DTOutput(ns("result"))
  )
}

syncCont <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "syncCont"
      )
    })

    check <- DBI::dbGetQuery(
      session$userData$AquaCache,
      "SELECT has_table_privilege(current_user, 'continuous.timeseries', 'UPDATE') AS can_update"
    )

    if (!check$can_update) {
      showModal(modalDialog(
        title = "Insufficient Privileges",
        "You do not have the necessary privileges to synchronize this database.",
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      shinyjs::disable("run")
    }

    ts_meta <- reactive({
      res <- dbGetQueryDT(
        session$userData$AquaCache,
        "SELECT
          md.timeseries_id,
          md.location_name AS location,
          md.parameter_name AS parameter,
          md.media_type AS media,
          md.aggregation_type AS aggregation,
          md.recording_rate AS nominal_record_rate,
          source.source_fx,
          md.note
        FROM continuous.timeseries_metadata_en md
        JOIN continuous.timeseries ts ON md.timeseries_id = ts.timeseries_id
        LEFT JOIN LATERAL (
          SELECT tsa.source_fx
          FROM continuous.timeseries_source_adapters tsa
          WHERE tsa.timeseries_id = ts.timeseries_id
            AND tsa.active
            AND tsa.synchronize_priority IS NOT NULL
          ORDER BY tsa.synchronize_priority,
                   tsa.timeseries_source_adapter_id
          LIMIT 1
        ) source ON TRUE"
      )
      # Make columns factors for better filtering in DT
      res[, timeseries_id := as.integer(timeseries_id)]
      res[, location := as.factor(location)]
      res[, parameter := as.factor(parameter)]
      res[, media := as.factor(media)]
      res[, aggregation := as.factor(aggregation)]
      res[, nominal_record_rate := as.factor(nominal_record_rate)]
      res[, source_fx := as.factor(source_fx)]
      res
    })

    output$ts_table <- DT::renderDT({
      DT::datatable(
        ts_meta(),
        selection = 'multiple',
        options = list(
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

    observeEvent(
      input$select_filtered_ts,
      {
        proxy <- DT::dataTableProxy("ts_table", session = session)
        if (isTRUE(input$select_filtered_ts)) {
          DT::selectRows(proxy, input$ts_table_rows_all)
        } else {
          DT::selectRows(proxy, NULL)
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$ts_table_rows_all,
      {
        req(isTRUE(input$select_filtered_ts))
        DT::dataTableProxy("ts_table", session = session) |>
          DT::selectRows(input$ts_table_rows_all)
      },
      ignoreInit = TRUE
    )

    task <- ExtendedTask$new(function(
      ts_ids,
      start_dt,
      active,
      parallel,
      config
    ) {
      mirai::mirai(
        {
          con <- NULL
          if (!parallel) {
            con <- YGwater::AquaConnect(
              name = config$dbName,
              host = config$dbHost,
              port = config$dbPort,
              username = config$dbUser,
              password = config$dbPass,
              silent = TRUE
            )
            on.exit(DBI::dbDisconnect(con))
          }
          AquaCache::synchronize_continuous(
            con = con,
            timeseries_id = ts_ids,
            start_datetime = start_dt,
            active = active,
            dbName = if (parallel) config$dbName else NULL,
            dbHost = if (parallel) config$dbHost else NULL,
            dbPort = if (parallel) config$dbPort else NULL,
            dbUser = if (parallel) config$dbUser else NULL,
            dbPass = if (parallel) config$dbPass else NULL
          )
        },
        ts_ids = ts_ids,
        start_dt = start_dt,
        active = active,
        parallel = parallel,
        config = config,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bind_task_button("run")

    observeEvent(
      input$run,
      {
        req(input$start)
        if (isTRUE(input$all_ts)) {
          ids <- "all"
        } else {
          # Ensure that at least one row is selected
          if (
            is.null(input$ts_table_rows_selected) ||
              length(input$ts_table_rows_selected) == 0
          ) {
            showModal(modalDialog(
              title = "No Timeseries Selected",
              "Please select at least one timeseries to synchronize, or check the 'All timeseries' box above the data table.",
              easyClose = TRUE,
              footer = modalButton("Close")
            ))
            return()
          }

          ids <- ts_meta()[input$ts_table_rows_selected, "timeseries_id"][[1]]
          if (length(ids) == 0) {
            showModal(modalDialog(
              title = "No Timeseries Selected",
              "Please select at least one timeseries to synchronize.",
              easyClose = TRUE,
              footer = modalButton("Close")
            ))
            return()
          }
        }
        task$invoke(
          ids,
          input$start,
          input$active,
          input$parallel,
          session$userData$config
        )
      },
      ignoreInit = TRUE
    )

    output$result <- DT::renderDT({
      req(task$result())
      DT::datatable(
        task$result(),
        rownames = FALSE,
        selection = "none",
        filter = "none",
        options = list(
          scrollx = TRUE,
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
        )
      )
    })
  })
}
