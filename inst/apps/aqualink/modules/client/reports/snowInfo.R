snowInfoUIMod <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("banner")),
    # Custom CSS below is for consistency with the sidebarPanel look elsewhere in the app.
    tags$head(tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/card_background.css"
    )),
    uiOutput(ns("info")), # Information about this module, rendered in the same manner as 'banner'
    card(
      card_body(
        class = "custom-card",
        uiOutput(ns("menu")) # UI is rendered in the server function below so that it can use database information as well as language selections.
      )
    )
  )
}

snowInfoMod <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns # Used to create UI elements in the server code

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "snowInfo"
      )
    })

    output$info <- renderUI({
      req(language$language)
      text <- HTML(tr("gen_snowInfo_info", language$language))
      dismissible_banner_ui(
        ns = ns,
        msg_text = text,
        banner_id = "snowInfo_info",
        banner_key_prefix = "snowInfo_info",
      )
    })

    moduleData <- reactiveValues(
      locs = dbGetQueryDT(
        session$userData$AquaCache,
        "SELECT DISTINCT l.location_id, l.location_code AS location, l.name, l.name_fr
         FROM public.locations AS l
         JOIN public.locations_networks AS ln ON l.location_id = ln.location_id
         JOIN public.networks AS n ON ln.network_id = n.network_id
         JOIN discrete.samples AS s ON l.location_id = s.location_id
         WHERE n.name = 'Yukon Snow and Meteorological Monitoring Network'
         ORDER BY l.name;"
      )
    )

    # Create reactiveValues to store the user's selections. Used if switching between languages.
    selections <- reactiveValues(
      loc = "all",
      inactive = FALSE,
      complete = TRUE,
      stats = TRUE,
      plots = TRUE,
      plot_type = "combined"
    )

    # This observe block is used to render the UI elements for the menu. It is reactive to the language selection.
    output$menu <- renderUI({
      req(moduleData, language$language, language$abbrev)
      tagList(
        # selector for location
        selectizeInput(
          ns("loc"),
          label = tr("gen_loc_select", language$language),
          choices = stats::setNames(
            c("all", moduleData$locs$location),
            c(
              tr("all_locs", language$language),
              moduleData$locs[[tr("generic_name_col", language$language)]]
            )
          ),
          selected = selections$loc,
          multiple = TRUE,
          width = "100%"
        ),
        # Inactive locations?
        checkboxInput(
          ns("inactive"),
          label = tr("gen_snowInfo_inactive", language$language),
          value = selections$inactive,
          width = "100%"
        ),
        # Complete years only?
        checkboxInput(
          ns("complete"),
          label = tr("gen_snowInfo_complete", language$language),
          value = selections$complete,
          width = "100%"
        ),
        # Generate stats?
        # Left blank for now (default TRUE)
        # Generate plots?
        checkboxInput(
          ns("plots"),
          label = tr("gen_generate_plots", language$language),
          value = selections$plots,
          width = "100%"
        ),

        # Type of plot
        selectizeInput(
          ns("ptype"),
          label = tr("gen_snowInfo_ptype", language$language),
          choices = stats::setNames(
            c("combined", "separate"),
            c(
              tr("gen_snowInfo_ptype_combine", language$language),
              tr("separate", language$language)
            )
          ),
          selected = selections$plot_type,
          multiple = FALSE,
          width = "100%"
        ),

        # Make it happen
        bslib::input_task_button(
          ns("go"),
          label = tr("create_report", language$language),
          label_busy = tr("generating_working", language$language)
        ),
        downloadButton(
          ns("download"),
          tr("download_button", language$language),
          style = "visibility: hidden;"
        ) # Hidden; triggered automatically but left hidden if 'go' is successful
      ) # End tagList
    }) %>% # End renderUI
      bindEvent(language$language, moduleData$locs) # Re-render the UI if the language or moduleData changes

    # Observe inputs and store in object 'selections'
    observeEvent(
      input$loc,
      {
        selections$loc <- input$loc
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$inactive,
      {
        selections$inactive <- input$inactive
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$complete,
      {
        selections$complete <- input$complete
      },
      ignoreInit = TRUE
    )
    # observeEvent(input$stats, {
    #   selections$stats <- input$stats
    # }, ignoreInit = TRUE)
    observeEvent(
      input$plots,
      {
        selections$plots <- input$plots
        if (input$plots) {
          shinyjs::show("ptype")
        } else {
          shinyjs::hide("ptype")
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$ptype,
      {
        selections$plot_type <- input$ptype
      },
      ignoreInit = TRUE
    )

    # Adjust filter selections based on if 'all' is selected (remove selections other than 'all') ################
    observeFilterInput <- function(inputId) {
      observeEvent(
        input[[inputId]],
        {
          values <- input[[inputId]]
          if (is.null(values) || length(values) == 0) {
            updateSelectizeInput(session, inputId, selected = "all")
            return()
          }
          values <- as.character(values)
          if (length(values) > 1 && "all" %in% values) {
            selected <- if (identical(values[[length(values)]], "all")) {
              "all"
            } else {
              setdiff(values, "all")
            }
            updateSelectizeInput(session, inputId, selected = selected)
          }
        },
        ignoreNULL = FALSE
      )
    }
    observeFilterInput("loc")

    download_bundle <- reactiveVal(NULL)

    show_validation_modal <- function(messages) {
      messages <- unique(messages[!is.na(messages) & nzchar(messages)])
      if (!length(messages)) {
        return(invisible(FALSE))
      }

      showModal(modalDialog(
        title = tr("snow_info_validation_title", language$language),
        tags$p(tr("report_validation_intro", language$language)),
        tags$ul(lapply(messages, function(msg) tags$li(msg))),
        easyClose = TRUE,
        footer = modalButton(tr("close", language$language))
      ))

      invisible(TRUE)
    }

    validate_report_request <- function() {
      issues <- character()

      if (
        is.null(selections$loc) ||
          length(selections$loc) == 0 ||
          all(is.na(selections$loc)) ||
          !any(nzchar(selections$loc))
      ) {
        issues <- c(
          issues,
          tr("snow_info_location_required", language$language)
        )
      }

      if (
        isTRUE(selections$plots) &&
          (is.null(selections$plot_type) ||
            length(selections$plot_type) == 0 ||
            anyNA(selections$plot_type) ||
            !nzchar(selections$plot_type[[1]]))
      ) {
        issues <- c(
          issues,
          tr("report_plot_type_required", language$language)
        )
      }

      unique(issues)
    }

    cleanup_download_bundle <- function(bundle) {
      if (is.null(bundle) || is.null(bundle$path)) {
        return(invisible(NULL))
      }

      bundle_dir <- dirname(bundle$path)
      if (dir.exists(bundle_dir)) {
        unlink(bundle_dir, recursive = TRUE, force = TRUE)
      } else if (file.exists(bundle$path)) {
        unlink(bundle$path, force = TRUE)
      }

      invisible(NULL)
    }

    trigger_download <- function(output_id) {
      session$onFlushed(
        function() {
          shinyjs::runjs(sprintf(
            "var el = document.getElementById('%s'); if (el) { el.click(); }",
            ns(output_id)
          ))
        },
        once = TRUE
      )
    }

    session$onSessionEnded(function() {
      cleanup_download_bundle(download_bundle())
    })

    report_task <- ExtendedTask$new(function(req, config) {
      mirai::mirai(
        {
          tryCatch(
            {
              con <- YGwater::AquaConnect(
                name = config$dbName,
                host = config$dbHost,
                port = config$dbPort,
                username = config$dbUser,
                password = config$dbPass,
                silent = TRUE
              )
              on.exit(DBI::dbDisconnect(con), add = TRUE)

              work_dir <- tempfile("snowInfoOutput_")
              dir.create(work_dir, recursive = TRUE)

              suppressWarnings(YGwater::snowInfo(
                con = con,
                locations = req$loc,
                inactive = req$inactive,
                stats = req$stats,
                complete_yrs = req$complete,
                plots = req$plots,
                plot_type = req$plot_type,
                save_path = work_dir,
                quiet = TRUE
              ))

              files <- list.files(work_dir, full.names = FALSE)
              if (!length(files)) {
                stop(
                  tr("report_error_no_files", req$ui_language),
                  call. = FALSE
                )
              }

              zip_path <- file.path(work_dir, "report.zip")
              zip::zip(
                zipfile = zip_path,
                files = files,
                mode = "cherry-pick",
                include_directories = FALSE,
                root = work_dir
              )

              list(
                path = zip_path,
                filename = sprintf(
                  YGwater:::tr("snow_info_filename", req$ui_language),
                  Sys.Date()
                )
              )
            },
            error = function(e) {
              e$message
            }
          )
        },
        req = req,
        config = config,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bind_task_button("go")

    observeEvent(
      input$go,
      {
        if (show_validation_modal(validate_report_request())) {
          return()
        }

        report_task$invoke(
          req = list(
            loc = selections$loc,
            inactive = selections$inactive,
            stats = selections$stats,
            complete = selections$complete,
            plots = selections$plots,
            plot_type = selections$plot_type,
            ui_language = language$language
          ),
          config = session$userData$config
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(report_task$result(), {
      result <- report_task$result()

      if (inherits(result, "character")) {
        showNotification(
          paste(tr("snow_info_error_prefix", language$language), result),
          type = "error",
          duration = NULL,
          closeButton = TRUE
        )
        return()
      }

      if (is.null(result$path) || !file.exists(result$path)) {
        showNotification(
          tr("report_download_archive_missing", language$language),
          type = "error",
          duration = NULL,
          closeButton = TRUE
        )
        return()
      }

      cleanup_download_bundle(download_bundle())
      download_bundle(result)
      trigger_download("download")
    })

    # Listen for the 'go' and make the report when called
    output$download <- downloadHandler(
      filename = function() {
        req(download_bundle())
        download_bundle()$filename
      },
      content = function(file) {
        bundle <- download_bundle()
        req(bundle)

        if (!file.exists(bundle$path)) {
          stop(tr("report_download_source_missing", language$language))
        }

        copied <- file.copy(bundle$path, file, overwrite = TRUE)
        if (!isTRUE(copied)) {
          stop(
            tr("report_download_copy_failed", language$language)
          )
        }
      }, # End content
      contentType = "application/zip"
    ) # End downloadHandler
    outputOptions(output, "download", suspendWhenHidden = FALSE)
  }) # End moduleServer
} # End snowInfoServer
