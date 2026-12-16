# UI and server code for add new location module

addTimeseriesUI <- function(id) {
  ns <- NS(id)

  tagList(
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
      #%s.accordion {
        /* body background */
        --bs-accordion-bg:          #E5F4F6;
        /* collapsed header */
        --bs-accordion-btn-bg:      #0097A9;
        /* expanded header */
        --bs-accordion-active-bg:   #0097A9;
      }
    ",
        ns("accordion2")
      ))
    ),
    tags$head(tags$style(HTML(
      "
      .shiny-split-layout > div {
        overflow: visible;
        white-space: normal;
        overflow-wrap: anywhere;
      }
      "
    ))),
    page_fluid(
      uiOutput(ns("banner")),
      uiOutput(ns("ui"))
    )
  )
}

addTimeseries <- function(id, language, discovery_prefill = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "addTimeseries"
      )
    })

    moduleData <- reactiveValues()
    selected_tsid <- reactiveVal(NULL)
    aggregation_method_editor <- reactiveVal(NULL)
    pending_aggregation_methods <- reactiveVal(list())
    submitted_aggregation_methods <- reactiveVal(NULL)
    aggregation_period_recalc_pending <- reactiveVal(NULL)
    instrument_association_cleared <- reactiveVal(FALSE)
    pending_default_owner_selection <- reactiveVal(character(0))
    pending_default_owner_new <- reactiveVal(NULL)
    pending_transmission_mapping <- reactiveVal(NULL)
    preferred_transmission_route_id <- reactiveVal(NULL)
    preferred_secondary_transmission_route_id <- reactiveVal(NULL)
    discovery_draft <- reactiveVal(NULL)
    rendered_discovery <- NULL
    route_creation_target <- reactiveVal("primary")
    route_edit_id <- reactiveVal(NULL)
    route_modal_config <- reactiveVal("{}")
    transmission_choices_version <- reactiveVal(0L)
    source_args_existing <- reactiveVal(NA_character_)
    source_args_existing_source <- reactiveVal(NA_character_)
    source_args_secondary_existing <- reactiveVal(NA_character_)
    source_args_secondary_existing_source <- reactiveVal(NA_character_)
    source_test_role <- reactiveVal("primary")
    source_test_run_id <- reactiveVal(0L)
    source_test_state <- reactiveVal(list(status = "ready"))
    qc_assignments_draft <- reactiveVal(list())
    qc_assignments_load_error <- reactiveVal(NULL)
    qc_preview_result <- reactiveVal(NULL)

    qc_remove_pending <- reactiveVal(NULL)
    qc_remove_running <- reactiveVal(FALSE)

    safe_text <- function(x) {
      if (is.null(x) || length(x) == 0L) {
        return("")
      }
      ifelse(is.na(x), "", as.character(x))
    }

    aggregation_step_value <- function(step, field) {
      value <- step[[field]]
      if (is.null(value) || length(value) == 0L || is.na(value[[1L]])) {
        return(NULL)
      }
      if (is.character(value)) {
        value <- trimws(value[[1L]])
        if (!nzchar(value)) {
          return(NULL)
        }
      } else {
        value <- value[[1L]]
      }
      value
    }

    aggregation_step_or <- function(step, field, default) {
      value <- aggregation_step_value(step, field)
      if (is.null(value)) default else value
    }

    aggregation_steps_to_json <- function(metadata, method_id) {
      steps <- metadata$steps[
        metadata$steps$aggregation_method_id == as.character(method_id),
      ]
      if (nrow(steps) == 0L) {
        return("[]")
      }

      inputs <- metadata$inputs[
        metadata$inputs$aggregation_method_id == as.character(method_id),
      ]
      step_keys <- stats::setNames(
        paste0("step_", steps$step_id),
        steps$step_id
      )
      step_json <- lapply(seq_len(nrow(steps)), function(i) {
        step_id <- steps$step_id[[i]]
        step_inputs <- inputs[inputs$step_id == step_id, , drop = FALSE]
        input_json <- lapply(seq_len(nrow(step_inputs)), function(j) {
          list(
            step_key = unname(step_keys[[step_inputs$input_step_id[[j]]]]),
            component_weight = as.numeric(step_inputs$component_weight[[j]])
          )
        })

        list(
          key = unname(step_keys[[step_id]]),
          stage_number = as.integer(steps$stage_number[[i]]),
          operation_type = steps$operation_type[[i]],
          aggregation_type_id = as.integer(
            steps$aggregation_type_id[[i]]
          ),
          window_start_offset = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "window_start_offset"
          ),
          window_end_offset = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "window_end_offset"
          ),
          evaluation_interval = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "evaluation_interval"
          ),
          evaluation_anchor = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "evaluation_anchor"
          ),
          evaluation_timezone = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "evaluation_timezone"
          ),
          expected_input_interval = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "expected_input_interval"
          ),
          input_weighting = steps$input_weighting[[i]],
          minimum_input_count = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "minimum_input_count"
          ),
          minimum_coverage = aggregation_step_value(
            as.list(steps[i, , drop = FALSE]),
            "minimum_coverage"
          ),
          missing_data_policy = steps$missing_data_policy[[i]],
          calculation_parameters_json = steps$calculation_parameters[[i]],
          inputs = input_json
        )
      })

      as.character(jsonlite::toJSON(
        step_json,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        na = "null"
      ))
    }

    aggregation_datetime_input_value <- function(value) {
      if (is.null(value) || !length(value) || is.na(value[[1L]])) {
        return(NULL)
      }
      value <- value[[1L]]
      if (inherits(value, "POSIXt")) {
        if (is.infinite(as.numeric(value))) {
          return(NULL)
        }
        return(as.POSIXct(value, tz = "UTC"))
      }
      value <- trimws(as.character(value))
      if (!nzchar(value)) {
        return(NULL)
      }
      if (grepl("^(infinity|-infinity)$", value, ignore.case = TRUE)) {
        return(NULL)
      }

      formats <- c(
        "%Y-%m-%dT%H:%M:%OSZ",
        "%Y-%m-%dT%H:%M:%OS",
        "%Y-%m-%d %H:%M:%OS",
        "%Y-%m-%d"
      )
      for (format in formats) {
        parsed <- as.POSIXct(value, format = format, tz = "UTC")
        if (!is.na(parsed)) {
          return(parsed)
        }
      }
      NULL
    }

    aggregation_datetime_db_value <- function(value, unbounded, boundary) {
      if (isTRUE(unbounded)) {
        return(if (identical(boundary, "from")) "-infinity" else "infinity")
      }
      parsed <- aggregation_datetime_input_value(value)
      if (is.null(parsed) || is.na(parsed)) {
        stop("Enter a valid UTC date and time or select the unbounded option.")
      }
      parsed
    }

    aggregation_datetime_picker_value <- function(value) {
      parsed <- aggregation_datetime_input_value(value)
      if (is.null(parsed)) {
        return(as.POSIXct(Sys.time(), tz = "UTC"))
      }
      parsed
    }

    aggregation_boundary_is_unbounded <- function(value, boundary) {
      if (is.null(value) || !length(value) || is.na(value[[1L]])) {
        return(FALSE)
      }
      if (inherits(value, "POSIXt") && is.infinite(as.numeric(value[[1L]]))) {
        return(
          if (identical(boundary, "from")) {
            as.numeric(value[[1L]]) < 0
          } else {
            as.numeric(value[[1L]]) > 0
          }
        )
      }
      sentinel <- if (identical(boundary, "from")) "-infinity" else "infinity"
      identical(tolower(as.character(value[[1L]])), sentinel)
    }

    aggregation_boundary_epoch <- function(value, boundary) {
      if (is.character(value) && identical(tolower(value[[1L]]), "-infinity")) {
        return(-Inf)
      }
      if (is.character(value) && identical(tolower(value[[1L]]), "infinity")) {
        return(Inf)
      }
      parsed <- aggregation_datetime_input_value(value)
      if (is.null(parsed) || is.na(parsed)) {
        stop("Enter valid UTC start and end date-times.")
      }
      as.numeric(parsed)
    }

    default_aggregation_method_period <- function(methods) {
      if (is.list(methods) && "methods" %in% names(methods)) {
        methods <- methods$methods
      }
      method_count <- if (is.data.frame(methods)) {
        nrow(methods)
      } else {
        length(methods)
      }
      if (method_count == 0L) {
        return(list(from = "-infinity", until = "infinity"))
      }

      last_until <- if (is.data.frame(methods)) {
        methods$applicable_until[[method_count]]
      } else {
        methods[[method_count]]$applicable_until
      }
      last_until_is_infinite <- if (inherits(last_until, "POSIXt")) {
        is.infinite(as.numeric(last_until[[1L]])) &&
          as.numeric(last_until[[1L]]) > 0
      } else {
        identical(tolower(as.character(last_until)), "infinity")
      }
      if (last_until_is_infinite) {
        return(list(
          from = as.POSIXct(Sys.time(), tz = "UTC"),
          until = "infinity"
        ))
      }

      list(
        from = aggregation_datetime_input_value(last_until),
        until = "infinity"
      )
    }

    default_aggregation_step <- function(
      step_number,
      aggregation_type_id,
      key = paste0("new_step_", step_number)
    ) {
      list(
        key = key,
        stage_number = as.integer(step_number),
        operation_type = "window_aggregate",
        aggregation_type_id = as.integer(aggregation_type_id),
        window_start_offset = "-1 day",
        window_end_offset = "0 seconds",
        evaluation_interval = NULL,
        evaluation_anchor = NULL,
        evaluation_timezone = "UTC",
        expected_input_interval = NULL,
        input_weighting = "equal",
        minimum_input_count = NULL,
        minimum_coverage = NULL,
        missing_data_policy = "ignore",
        calculation_parameters_json = "{}",
        inputs = list()
      )
    }

    aggregation_method_form_defaults <- function(editor, method_id) {
      if (identical(method_id, "__new__")) {
        period <- default_aggregation_method_period(
          if (identical(editor$mode, "add")) {
            editor$pending_methods
          } else {
            editor$metadata
          }
        )
        parent_aggregation_type <- nullable_integer(input$aggregation_type)
        if (is.na(parent_aggregation_type)) {
          parent_aggregation_type <- NA_integer_
        }
        return(list(
          applicable_from = period$from,
          applicable_until = period$until,
          source_name = "",
          source_reference = "",
          note = "",
          steps = list(default_aggregation_step(
            1L,
            parent_aggregation_type
          ))
        ))
      }

      if (identical(editor$mode, "add")) {
        method_index <- match(
          method_id,
          vapply(editor$pending_methods, `[[`, character(1), "key")
        )
        if (is.na(method_index)) {
          return(NULL)
        }
        return(editor$pending_methods[[method_index]])
      }

      method <- editor$metadata$methods[
        editor$metadata$methods$aggregation_method_id == method_id,
      ]
      if (nrow(method) == 0L) {
        return(NULL)
      }
      list(
        key = method_id,
        applicable_from = method$applicable_from[[1L]],
        applicable_until = method$applicable_until[[1L]],
        source_name = safe_text(method$source_name[[1L]]),
        source_reference = safe_text(method$source_reference[[1L]]),
        note = safe_text(method$note[[1L]]),
        steps = aggregation_steps_from_json(
          aggregation_steps_to_json(editor$metadata, method_id)
        )
      )
    }

    aggregation_step_input_id <- function(step_key, suffix) {
      safe_key <- gsub("[^A-Za-z0-9_]", "_", step_key)
      paste0("aggregation_step_", safe_key, "_", suffix)
    }

    aggregation_steps_from_json <- function(value) {
      steps <- jsonlite::fromJSON(value, simplifyVector = FALSE)
      if (!is.list(steps) || length(steps) == 0L) {
        return(list())
      }
      steps
    }

    aggregation_step_drafts_from_input <- function(editor) {
      steps <- editor$steps
      step_keys <- vapply(steps, `[[`, character(1), "key")
      for (i in seq_along(steps)) {
        step <- steps[[i]]
        key <- as.character(step$key)
        read_input <- function(field) {
          input[[aggregation_step_input_id(key, field)]]
        }
        step$operation_type <- nullable_text(read_input("operation_type"))
        step$aggregation_type_id <- nullable_integer(
          read_input("aggregation_type_id")
        )
        for (field in c(
          "window_start_offset",
          "window_end_offset",
          "evaluation_interval",
          "evaluation_anchor",
          "evaluation_timezone",
          "expected_input_interval"
        )) {
          step[[field]] <- nullable_text(read_input(field))
        }
        if (identical(step$operation_type, "arithmetic_mean")) {
          # Means combine linked outputs; window/cadence fields apply only to
          # window operations and must be NULL under the Patch 65 constraints.
          for (field in c(
            "window_start_offset",
            "window_end_offset",
            "evaluation_interval",
            "evaluation_anchor",
            "evaluation_timezone",
            "expected_input_interval"
          )) {
            step[[field]] <- NA_character_
          }
        }
        step$input_weighting <- aggregation_step_or(
          list(input_weighting = read_input("input_weighting")),
          "input_weighting",
          "equal"
        )
        step$minimum_input_count <- nullable_integer(
          read_input("minimum_input_count")
        )
        step$minimum_coverage <- nullable_numeric(
          read_input("minimum_coverage")
        )
        step$missing_data_policy <- aggregation_step_or(
          list(missing_data_policy = read_input("missing_data_policy")),
          "missing_data_policy",
          "ignore"
        )
        step$calculation_parameters_json <- nullable_text(
          read_input("calculation_parameters_json")
        )
        if (is.na(step$calculation_parameters_json)) {
          step$calculation_parameters_json <- "{}"
        }

        step_inputs <- list()
        if (i > 1L) {
          for (j in seq_len(i - 1L)) {
            previous_key <- as.character(steps[[j]]$key)
            use_input <- input[[aggregation_step_input_id(
              key,
              paste0("use_", gsub("[^A-Za-z0-9_]", "_", previous_key))
            )]]
            if (!isTRUE(use_input)) {
              next
            }
            weight <- nullable_numeric(input[[aggregation_step_input_id(
              key,
              paste0("weight_", gsub("[^A-Za-z0-9_]", "_", previous_key))
            )]])
            if (is.na(weight)) {
              weight <- 1
            }
            step_inputs[[length(step_inputs) + 1L]] <- list(
              step_key = previous_key,
              component_weight = weight
            )
          }
        }
        step$inputs <- step_inputs
        # Display order identifies steps. Derive calculation layers from links:
        # source operations are stage 1; a consumer follows its latest input.
        step$stage_number <- if (length(step_inputs)) {
          max(vapply(
            step_inputs,
            function(link) {
              previous_index <- match(link$step_key, step_keys)
              as.integer(steps[[previous_index]]$stage_number)
            },
            integer(1)
          )) +
            1L
        } else {
          1L
        }
        steps[[i]] <- step
      }
      steps
    }

    aggregation_output_choices <- function(operation_type) {
      types <- moduleData$aggregation_types
      if (identical(operation_type, "arithmetic_mean")) {
        types <- types[
          tolower(trimws(types$aggregation_type)) %in%
            c("mean", "arithmetic mean", "(min+max)/2"),
          ,
          drop = FALSE
        ]
      }
      stats::setNames(
        as.character(types$aggregation_type_id),
        types$aggregation_type
      )
    }

    aggregation_step_fields_ui <- function(editor) {
      steps <- editor$steps
      operation_choices <- c(
        "Window aggregate" = "window_aggregate",
        "Arithmetic mean" = "arithmetic_mean"
      )
      # Reuse numeric labels from the upload module. Patch 65 requires names in
      # pg_timezone_names, so use fixed Etc/GMT zones (whose signs are reversed).
      # Fractional offsets have no corresponding fixed IANA name in this schema.
      offsets <- input_timezone_choices()
      offset_minutes <- vapply(
        unname(offsets),
        parse_utc_offset_minutes,
        integer(1)
      )
      offsets <- offsets[offset_minutes %% 60L == 0L]
      offset_minutes <- offset_minutes[offset_minutes %% 60L == 0L]
      timezone_choices <- c(
        "Unspecified (elapsed durations only)" = "",
        stats::setNames(
          vapply(
            offset_minutes,
            function(minutes) {
              if (minutes == 0L) {
                "UTC"
              } else {
                sprintf("Etc/GMT%+d", -(minutes %/% 60L))
              }
            },
            character(1)
          ),
          names(offsets)
        )
      )

      tagList(
        fluidRow(
          column(
            width = 4,
            actionButton(
              ns("add_aggregation_step"),
              "Add calculation step",
              icon = icon("plus")
            )
          ),
          column(
            width = 5,
            selectInput(
              ns("remove_aggregation_step_key"),
              "Remove step",
              choices = if (length(steps)) {
                stats::setNames(
                  vapply(steps, `[[`, character(1), "key"),
                  paste("Step", seq_along(steps))
                )
              } else {
                character(0)
              }
            )
          ),
          column(
            width = 3,
            actionButton(
              ns("remove_aggregation_step"),
              "Remove",
              icon = icon("trash"),
              disabled = length(steps) == 0L
            )
          )
        ),
        if (length(steps) == 0L) {
          tags$p("Add at least one calculation step.", class = "text-muted")
        },
        lapply(seq_along(steps), function(i) {
          step <- steps[[i]]
          key <- as.character(step$key)
          step_id <- function(field) ns(aggregation_step_input_id(key, field))
          window_condition <- sprintf(
            "input['%s'] == 'window_aggregate'",
            step_id("operation_type")
          )
          current_inputs <- vapply(
            step$inputs,
            function(link) as.character(link$step_key),
            character(1)
          )
          step_timezone <- nullable_text(step$evaluation_timezone)
          step_timezone_choices <- timezone_choices
          if (!is.na(step_timezone) && !step_timezone %in% timezone_choices) {
            # Preserve an existing named zone, including its historical/DST
            # rules, until the user explicitly replaces it with a fixed offset.
            step_timezone_choices <- c(
              timezone_choices,
              stats::setNames(
                step_timezone,
                paste0(
                  step_timezone,
                  " (existing named timezone)"
                )
              )
            )
          }
          step_card <- tagList(
            tags$hr(),
            tags$h5(paste("Step", i)),
            fluidRow(
              column(
                width = 6,
                selectInput(
                  step_id("operation_type"),
                  "Operation",
                  choices = operation_choices,
                  selected = step$operation_type
                ) |>
                  tooltip(
                    "Window aggregate summarizes values in a time window using the output aggregation type. Arithmetic mean combines two or more linked step outputs using their component weights; equal weights on a minimum and maximum give (minimum + maximum) / 2."
                  )
              ),
              column(
                width = 6,
                selectInput(
                  step_id("aggregation_type_id"),
                  "Output aggregation type",
                  choices = aggregation_output_choices(step$operation_type),
                  selected = as.character(step$aggregation_type_id)
                ) |>
                  tooltip(
                    "Describes what this step produces. A window can produce a minimum, maximum, sum, or mean. Arithmetic mean produces a mean, even when its inputs are minima and maxima. Choose (min+max)/2 only for that specific calculation. The final output must match the timeseries aggregation type."
                  )
              )
            ),
            conditionalPanel(
              condition = window_condition,
              fluidRow(
                column(
                  width = 6,
                  textInput(
                    step_id("window_start_offset"),
                    "Window start offset",
                    value = safe_text(step$window_start_offset),
                    placeholder = "-1 day"
                  )
                ),
                column(
                  width = 6,
                  textInput(
                    step_id("window_end_offset"),
                    "Window end offset",
                    value = safe_text(step$window_end_offset),
                    placeholder = "0 seconds"
                  )
                )
              )
            ),
            conditionalPanel(
              condition = window_condition,
              fluidRow(
                column(
                  width = 4,
                  textInput(
                    step_id("evaluation_interval"),
                    "Evaluation interval",
                    value = safe_text(step$evaluation_interval),
                    placeholder = "1 day"
                  )
                ),
                column(
                  width = 4,
                  textInput(
                    step_id("evaluation_anchor"),
                    "Evaluation anchor (selected UTC offset)",
                    value = safe_text(step$evaluation_anchor),
                    placeholder = "1970-01-02 06:00:00"
                  )
                ),
                column(
                  width = 4,
                  selectizeInput(
                    step_id("evaluation_timezone"),
                    "Evaluation UTC offset",
                    choices = step_timezone_choices,
                    selected = if (is.na(step_timezone)) {
                      ""
                    } else {
                      step_timezone
                    },
                    options = list(create = FALSE, allowEmptyOption = TRUE)
                  ) |>
                    tooltip(
                      "Numeric UTC offsets stay fixed throughout the year, without daylight saving. The evaluation anchor is a wall-clock time at this offset. Patch 65 supports fixed whole-hour offsets; a retained existing named timezone keeps its historical and daylight-saving rules. Calendar windows or intervals require an explicit timezone."
                    )
                )
              )
            ),
            fluidRow(
              column(
                width = 4,
                conditionalPanel(
                  condition = window_condition,
                  textInput(
                    step_id("expected_input_interval"),
                    "Expected input interval",
                    value = safe_text(step$expected_input_interval),
                    placeholder = "1 hour"
                  )
                )
              ),
              column(
                width = 4,
                selectInput(
                  step_id("input_weighting"),
                  "Input weighting",
                  choices = c(
                    "Equal" = "equal",
                    "Duration weighted" = "duration_weighted"
                  ),
                  selected = step$input_weighting
                )
              ),
              column(
                width = 4,
                selectInput(
                  step_id("missing_data_policy"),
                  "Missing data policy",
                  choices = c(
                    "Ignore missing values" = "ignore",
                    "Propagate missing values" = "propagate",
                    if (!identical(step$operation_type, "arithmetic_mean")) {
                      c("Require complete inputs" = "require_complete")
                    }
                  ),
                  selected = step$missing_data_policy
                )
              )
            ),
            fluidRow(
              column(
                width = 6,
                numericInput(
                  step_id("minimum_input_count"),
                  "Minimum input count (optional)",
                  value = if (is.null(step$minimum_input_count)) {
                    NA
                  } else {
                    as.numeric(step$minimum_input_count)
                  },
                  min = 1,
                  step = 1
                )
              ),
              column(
                width = 6,
                numericInput(
                  step_id("minimum_coverage"),
                  "Minimum coverage from 0 to 1 (optional)",
                  value = if (is.null(step$minimum_coverage)) {
                    NA
                  } else {
                    as.numeric(step$minimum_coverage)
                  },
                  min = 0,
                  max = 1,
                  step = 0.05
                )
              )
            )
          )

          if (i > 1L) {
            input_rows <- lapply(seq_len(i - 1L), function(j) {
              previous_key <- as.character(steps[[j]]$key)
              safe_previous_key <- gsub("[^A-Za-z0-9_]", "_", previous_key)
              selected_link <- previous_key %in% current_inputs
              previous_weight <- vapply(
                step$inputs,
                function(link) {
                  if (identical(as.character(link$step_key), previous_key)) {
                    if (is.null(link$component_weight)) {
                      1
                    } else {
                      as.numeric(link$component_weight)
                    }
                  } else {
                    NA_real_
                  }
                },
                numeric(1)
              )
              previous_weight <- previous_weight[!is.na(previous_weight)]
              fluidRow(
                column(
                  width = 6,
                  checkboxInput(
                    step_id(paste0("use_", safe_previous_key)),
                    paste("Use Step", j, "as an input"),
                    value = selected_link
                  )
                ),
                column(
                  width = 6,
                  numericInput(
                    step_id(paste0("weight_", safe_previous_key)),
                    paste("Step", j, "component weight"),
                    value = if (length(previous_weight)) {
                      previous_weight[[1L]]
                    } else {
                      1
                    },
                    min = 0.000001,
                    step = 0.1
                  )
                )
              )
            })
            step_card <- tagList(
              step_card,
              tags$h6("Input links (choose earlier steps)"),
              input_rows
            )
          }

          tags$div(
            class = "aggregation-step-editor",
            step_card,
            tags$details(
              tags$summary("Advanced calculation parameters (JSON)"),
              textAreaInput(
                step_id("calculation_parameters_json"),
                "Calculation parameters",
                value = if (
                  is.null(step$calculation_parameters_json) ||
                    is.na(step$calculation_parameters_json)
                ) {
                  "{}"
                } else {
                  step$calculation_parameters_json
                },
                rows = 3,
                width = "100%"
              )
            )
          )
        })
      )
    }

    insert_aggregation_method_draft <- function(con, timeseries_id, method) {
      method_id <- DBI::dbGetQuery(
        con,
        paste(
          "INSERT INTO continuous.timeseries_aggregation_methods (",
          "timeseries_id, applicable_from, applicable_until,",
          "source_name, source_reference, note",
          ") VALUES ($1, $2::timestamptz, $3::timestamptz, $4, $5, $6)",
          "RETURNING aggregation_method_id::text AS aggregation_method_id"
        ),
        params = list(
          as.integer(timeseries_id),
          method$applicable_from,
          method$applicable_until,
          method$source_name,
          method$source_reference,
          method$note
        )
      )$aggregation_method_id[[1L]]

      steps <- method$steps
      step_ids <- stats::setNames(
        character(length(steps)),
        vapply(
          steps,
          function(step) as.character(step$key),
          character(1)
        )
      )
      for (i in seq_along(steps)) {
        step <- steps[[i]]
        parameters_json <- aggregation_step_or(
          step,
          "calculation_parameters_json",
          "{}"
        )
        inserted_step <- DBI::dbGetQuery(
          con,
          paste(
            "INSERT INTO continuous.timeseries_aggregation_method_steps (",
            "aggregation_method_id, stage_number, operation_type,",
            "aggregation_type_id, window_start_offset, window_end_offset,",
            "evaluation_interval, evaluation_anchor, evaluation_timezone,",
            "expected_input_interval, input_weighting, minimum_input_count,",
            "minimum_coverage, missing_data_policy, calculation_parameters",
            ") VALUES (",
            "$1::bigint, $2, $3, $4, $5::interval, $6::interval,",
            "$7::interval, $8::timestamp, $9, $10::interval,",
            "$11, $12, $13, $14, $15::jsonb",
            ") RETURNING step_id::text AS step_id"
          ),
          params = list(
            method_id,
            as.integer(step$stage_number),
            as.character(step$operation_type),
            as.integer(step$aggregation_type_id),
            aggregation_step_value(step, "window_start_offset"),
            aggregation_step_value(step, "window_end_offset"),
            aggregation_step_value(step, "evaluation_interval"),
            aggregation_step_value(step, "evaluation_anchor"),
            nullable_text(aggregation_step_value(step, "evaluation_timezone")),
            aggregation_step_value(step, "expected_input_interval"),
            aggregation_step_or(step, "input_weighting", "equal"),
            nullable_integer(aggregation_step_value(
              step,
              "minimum_input_count"
            )),
            nullable_numeric(aggregation_step_value(step, "minimum_coverage")),
            aggregation_step_or(step, "missing_data_policy", "ignore"),
            parameters_json
          )
        )
        step_ids[[as.character(step$key)]] <- inserted_step$step_id[[1L]]
      }

      for (step in steps) {
        step_inputs <- step$inputs
        if (is.null(step_inputs) || length(step_inputs) == 0L) {
          next
        }
        for (j in seq_along(step_inputs)) {
          link <- step_inputs[[j]]
          DBI::dbExecute(
            con,
            paste(
              "INSERT INTO continuous.timeseries_aggregation_method_step_inputs (",
              "aggregation_method_id, step_id, input_number, input_step_id,",
              "component_weight",
              ") VALUES ($1::bigint, $2::bigint, $3, $4::bigint, $5::numeric)"
            ),
            params = list(
              method_id,
              step_ids[[as.character(step$key)]],
              as.integer(j),
              step_ids[[as.character(link$step_key)]],
              as.numeric(aggregation_step_or(link, "component_weight", 1))
            )
          )
        }
      }
      invisible(method_id)
    }

    nullable_text <- function(x) {
      if (is.null(x) || !length(x)) {
        return(NA_character_)
      }

      value <- x[[1]]
      if (is.na(value)) {
        return(NA_character_)
      }

      value <- trimws(as.character(value))
      if (!nzchar(value)) {
        return(NA_character_)
      }

      value
    }

    nullable_integer <- function(x) {
      if (is.null(x) || !length(x)) {
        return(NA_integer_)
      }

      value <- x[[1]]
      if (is.character(value)) {
        value <- trimws(value)
        if (!nzchar(value)) {
          return(NA_integer_)
        }
      }
      if (is.na(value)) {
        return(NA_integer_)
      }

      as.integer(value)
    }

    source_args_transmission_route_id <- function(source_fx_args) {
      source_fx_args <- nullable_text(source_fx_args)
      if (is.na(source_fx_args) || !jsonlite::validate(source_fx_args)) {
        return(NA_integer_)
      }
      args <- tryCatch(
        jsonlite::fromJSON(source_fx_args, simplifyVector = FALSE),
        error = function(e) NULL
      )
      if (is.null(args) || is.null(args$transmission_route_id)) {
        return(NA_integer_)
      }
      nullable_integer(args$transmission_route_id)
    }

    normalize_integer_vector <- function(x) {
      if (is.null(x) || length(x) == 0) {
        return(integer(0))
      }
      if (is.list(x) && length(x) == 1) {
        x <- x[[1]]
      }
      if (is.null(x) || length(x) == 0) {
        return(integer(0))
      }
      if (is.character(x) && length(x) == 1 && grepl("^\\{.*\\}$", x)) {
        x <- strsplit(sub("^\\{(.*)\\}$", "\\1", x), ",", fixed = TRUE)[[1]]
      }

      x <- x[!is.na(x)]
      if (!length(x)) {
        return(integer(0))
      }

      sort(unique(as.integer(x)))
    }

    row_has_timeseries <- function(row, timeseries_id, column_name) {
      timeseries_id <- nullable_integer(timeseries_id)
      if (
        is.na(timeseries_id) ||
          is.null(row) ||
          nrow(row) == 0 ||
          !column_name %in% names(row)
      ) {
        return(FALSE)
      }

      timeseries_id %in% normalize_integer_vector(row[[column_name]][[1]])
    }

    nullable_numeric <- function(x) {
      if (is.null(x) || !length(x)) {
        return(NA_real_)
      }

      value <- x[[1]]
      if (is.numeric(value)) {
        if (is.na(value)) {
          return(NA_real_)
        }

        return(as.numeric(value))
      }

      value <- trimws(as.character(value))
      if (!nzchar(value) || identical(tolower(value), "na")) {
        return(NA_real_)
      }

      value_num <- suppressWarnings(as.numeric(value))
      if (is.na(value_num)) {
        return(NA_real_)
      }

      value_num
    }

    update_default_owner_selectize <- function(selected = character(0)) {
      updateSelectizeInput(
        session,
        "default_owner",
        choices = stats::setNames(
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        ),
        selected = normalize_selectize_values(selected)
      )
    }

    matrix_state_label <- function(matrix_state_id) {
      matrix_state_id <- nullable_integer(matrix_state_id)
      if (
        is.na(matrix_state_id) ||
          is.null(moduleData$matrix_states) ||
          nrow(moduleData$matrix_states) == 0
      ) {
        return(NA_character_)
      }

      row <- moduleData$matrix_states[
        moduleData$matrix_states$matrix_state_id == matrix_state_id,
        ,
        drop = FALSE
      ]
      if (nrow(row) == 0) {
        return(NA_character_)
      }

      row$matrix_state_name[[1]]
    }

    parameter_matrix_state_unit <- function(parameter_id, matrix_state_id) {
      parameter_id <- nullable_integer(parameter_id)
      matrix_state_id <- nullable_integer(matrix_state_id)

      if (
        is.na(parameter_id) ||
          is.na(matrix_state_id) ||
          is.null(moduleData$parameters) ||
          nrow(moduleData$parameters) == 0 ||
          is.null(moduleData$matrix_states) ||
          nrow(moduleData$matrix_states) == 0
      ) {
        return(NA_character_)
      }

      param_row <- moduleData$parameters[
        moduleData$parameters$parameter_id == parameter_id,
        ,
        drop = FALSE
      ]
      state_row <- moduleData$matrix_states[
        moduleData$matrix_states$matrix_state_id == matrix_state_id,
        ,
        drop = FALSE
      ]

      if (nrow(param_row) == 0 || nrow(state_row) == 0) {
        return(NA_character_)
      }

      unit_col <- paste0("units_", state_row$matrix_state_code[[1]])
      if (!unit_col %in% names(param_row)) {
        return(NA_character_)
      }

      unit_value <- param_row[[unit_col]][[1]]
      if (is.null(unit_value) || is.na(unit_value) || !nzchar(unit_value)) {
        return(NA_character_)
      }

      unit_value
    }

    supported_matrix_state_ids <- function(parameter_id) {
      parameter_id <- nullable_integer(parameter_id)
      if (
        is.na(parameter_id) ||
          is.null(moduleData$parameters) ||
          nrow(moduleData$parameters) == 0 ||
          is.null(moduleData$matrix_states) ||
          nrow(moduleData$matrix_states) == 0
      ) {
        return(integer(0))
      }

      param_row <- moduleData$parameters[
        moduleData$parameters$parameter_id == parameter_id,
        ,
        drop = FALSE
      ]
      if (nrow(param_row) == 0) {
        return(integer(0))
      }

      supported <- vapply(
        seq_len(nrow(moduleData$matrix_states)),
        function(i) {
          unit_col <- paste0(
            "units_",
            moduleData$matrix_states$matrix_state_code[[i]]
          )
          unit_col %in%
            names(param_row) &&
            !is.na(param_row[[unit_col]][[1]]) &&
            nzchar(param_row[[unit_col]][[1]])
        },
        logical(1)
      )

      as.integer(moduleData$matrix_states$matrix_state_id[supported])
    }

    resolve_matrix_state_selection <- function(
      parameter_id = nullable_integer(input$parameter),
      media_id = nullable_integer(input$media),
      current_matrix_state_id = nullable_integer(input$matrix_state)
    ) {
      # A location can suggest a matrix before a parameter narrows the choices.
      if (is.na(parameter_id)) {
        if (!is.na(current_matrix_state_id)) return(current_matrix_state_id)
        return(medium_matrix(moduleData$media, media_id))
      }
      supported_states <- supported_matrix_state_ids(parameter_id)
      if (!length(supported_states)) {
        return(NA_integer_)
      }

      if (
        !is.na(current_matrix_state_id) &&
          current_matrix_state_id %in% supported_states
      ) {
        return(current_matrix_state_id)
      }

      media_default <- NA_integer_
      if (
        !is.na(media_id) &&
          !is.null(moduleData$media) &&
          nrow(moduleData$media) > 0
      ) {
        media_row <- moduleData$media[
          moduleData$media$media_id == media_id,
          ,
          drop = FALSE
        ]
        if (nrow(media_row) == 1) {
          media_default <- nullable_integer(media_row$default_matrix_state_id)
        }
      }

      if (!is.na(media_default) && media_default %in% supported_states) {
        return(media_default)
      }

      if (length(supported_states) == 1) {
        return(supported_states[[1]])
      }

      NA_integer_
    }

    update_matrix_state_selectize <- function(
      selected = nullable_integer(input$matrix_state),
      parameter_id = nullable_integer(input$parameter)
    ) {
      available_ids <- supported_matrix_state_ids(parameter_id)
      if (!length(available_ids) && !is.na(parameter_id)) {
        available_ids <- integer(0)
      } else if (!length(available_ids)) {
        available_ids <- as.integer(moduleData$matrix_states$matrix_state_id)
      }

      matrix_rows <- moduleData$matrix_states[
        moduleData$matrix_states$matrix_state_id %in% available_ids,
        ,
        drop = FALSE
      ]
      matrix_rows <- matrix_rows[
        order(matrix_rows$matrix_state_name),
        ,
        drop = FALSE
      ]

      updateSelectizeInput(
        session,
        "matrix_state",
        choices = stats::setNames(
          matrix_rows$matrix_state_id,
          matrix_rows$matrix_state_name
        ),
        selected = if (is.na(selected)) character(0) else selected
      )
    }

    same_nullable_integer <- function(x, y) {
      x <- nullable_integer(x)
      y <- nullable_integer(y)

      if (is.na(x) && is.na(y)) {
        return(TRUE)
      }
      if (is.na(x) || is.na(y)) {
        return(FALSE)
      }

      identical(x, y)
    }

    same_nullable_text <- function(x, y) {
      x <- nullable_text(x)
      y <- nullable_text(y)

      if (is.na(x) && is.na(y)) {
        return(TRUE)
      }
      if (is.na(x) || is.na(y)) {
        return(FALSE)
      }

      identical(x, y)
    }

    same_nullable_numeric <- function(x, y, tol = 1e-9) {
      x <- nullable_numeric(x)
      y <- nullable_numeric(y)

      if (is.na(x) && is.na(y)) {
        return(TRUE)
      }
      if (is.na(x) || is.na(y)) {
        return(FALSE)
      }

      abs(x - y) < tol
    }

    format_z_value <- function(x) {
      x <- as.numeric(x)
      x <- x[!is.na(x)]
      if (!length(x)) {
        return(character(0))
      }

      trimws(format(
        x,
        scientific = FALSE,
        digits = 15,
        trim = TRUE
      ))
    }

    update_z_selectize <- function(
      selected = input$z,
      location_id = nullable_integer(input$location),
      sub_location_id = nullable_integer(input$sub_location)
    ) {
      z_values <- numeric(0)

      if (
        !is.null(moduleData$locations_z) &&
          nrow(moduleData$locations_z) > 0 &&
          !is.na(location_id)
      ) {
        z_rows <- moduleData$locations_z[
          moduleData$locations_z$location_id == location_id,
          ,
          drop = FALSE
        ]

        if (is.na(sub_location_id)) {
          z_rows <- z_rows[is.na(z_rows$sub_location_id), , drop = FALSE]
        } else {
          z_rows <- z_rows[
            z_rows$sub_location_id == sub_location_id,
            ,
            drop = FALSE
          ]
        }

        if (nrow(z_rows) > 0) {
          z_values <- sort(unique(as.numeric(z_rows$z_meters)))
        }
      }

      selected_numeric <- nullable_numeric(selected)
      if (!is.na(selected_numeric)) {
        z_values <- sort(unique(c(z_values, selected_numeric)))
      }

      choice_labels <- format_z_value(z_values)

      updateSelectizeInput(
        session,
        "z",
        choices = stats::setNames(choice_labels, choice_labels),
        selected = if (is.na(selected_numeric)) {
          character(0)
        } else {
          format_z_value(selected_numeric)
        }
      )
    }

    validate_timeseries_matrix_state <- function(
      parameter_id,
      media_id,
      matrix_state_id
    ) {
      parameter_id <- nullable_integer(parameter_id)
      media_id <- nullable_integer(media_id)
      matrix_state_id <- nullable_integer(matrix_state_id)

      if (is.na(parameter_id)) {
        return("Please select a parameter.")
      }
      if (is.na(media_id)) {
        return("Please select a media type.")
      }
      if (is.na(matrix_state_id)) {
        return(
          paste(
            "Please select a matrix state that matches the parameter",
            "and media type."
          )
        )
      }

      supported_states <- supported_matrix_state_ids(parameter_id)
      if (!matrix_state_id %in% supported_states) {
        parameter_name <- moduleData$parameters$param_name[
          match(parameter_id, moduleData$parameters$parameter_id)
        ]
        return(
          sprintf(
            "The selected matrix state does not have units configured for %s.",
            parameter_name
          )
        )
      }

      NULL
    }

    empty_deployed_instruments <- function() {
      if (!is.null(moduleData$deployed_instruments)) {
        return(moduleData$deployed_instruments[0, , drop = FALSE])
      }

      data.frame(
        metadata_id = integer(0),
        location_id = integer(0),
        sub_location_id = integer(0),
        z_id = integer(0),
        z_meters = numeric(0),
        direct_timeseries_count = integer(0),
        direct_timeseries_ids = I(vector("list", 0)),
        signal_timeseries_ids = I(vector("list", 0)),
        associated_timeseries_ids = I(vector("list", 0)),
        associated_timeseries_id = integer(0),
        connection_count = integer(0),
        signal_row_count = integer(0),
        mapped_signal_count = integer(0),
        distinct_signal_timeseries_count = integer(0),
        instrument_id = integer(0),
        serial_no = character(0),
        make = character(0),
        model = character(0),
        instrument_type = character(0),
        start_datetime = as.POSIXct(character(0), tz = "UTC"),
        stringsAsFactors = FALSE
      )
    }

    active_deployment_association_rows <- function(
      con,
      metadata_id = NA_integer_
    ) {
      metadata_id <- nullable_integer(metadata_id)

      sql <- paste(
        "SELECT",
        "  lmi.metadata_id,",
        "  COALESCE(lmit.timeseries_count, 0) AS direct_timeseries_count,",
        paste(
          "COALESCE(lmit.timeseries_ids, ARRAY[]::integer[])",
          "AS direct_timeseries_ids,"
        ),
        paste(
          "COALESCE(sig.signal_timeseries_ids, ARRAY[]::integer[])",
          "AS signal_timeseries_ids,"
        ),
        paste(
          "ARRAY(SELECT unnest(lmit.timeseries_ids)",
          "UNION SELECT unnest(sig.signal_timeseries_ids)) AS associated_timeseries_ids,"
        ),
        paste(
          "CASE",
          "  WHEN COALESCE(lmit.timeseries_count, 0) = 0 AND",
          "    COALESCE(sig.distinct_signal_timeseries_count, 0) = 1",
          "    THEN sig.signal_timeseries_id",
          "  WHEN COALESCE(sig.distinct_signal_timeseries_count, 0) = 0 AND",
          "    COALESCE(lmit.timeseries_count, 0) = 1",
          "    THEN lmit.single_timeseries_id",
          "END AS associated_timeseries_id,"
        ),
        "  COALESCE(sig.connection_count, 0) AS connection_count,",
        "  COALESCE(sig.signal_row_count, 0) AS signal_row_count,",
        "  COALESCE(sig.mapped_signal_count, 0) AS mapped_signal_count,",
        paste(
          "COALESCE(sig.distinct_signal_timeseries_count, 0)",
          "AS distinct_signal_timeseries_count"
        ),
        "FROM public.locations_metadata_instruments AS lmi",
        "LEFT JOIN LATERAL (",
        "  SELECT",
        "    COUNT(DISTINCT c.connection_id) AS connection_count,",
        "    COUNT(s.connection_signal_id) AS signal_row_count,",
        paste(
          "COUNT(*) FILTER (WHERE s.timeseries_id IS NOT NULL)",
          "AS mapped_signal_count,"
        ),
        paste(
          "COUNT(DISTINCT s.timeseries_id)",
          "FILTER (WHERE s.timeseries_id IS NOT NULL)",
          "AS distinct_signal_timeseries_count,"
        ),
        paste(
          "MIN(s.timeseries_id)",
          "FILTER (WHERE s.timeseries_id IS NOT NULL)",
          "AS signal_timeseries_id,"
        ),
        paste(
          "ARRAY_AGG(DISTINCT s.timeseries_id ORDER BY s.timeseries_id)",
          "FILTER (WHERE s.timeseries_id IS NOT NULL)",
          "AS signal_timeseries_ids"
        ),
        "  FROM public.locations_metadata_instrument_connections AS c",
        "  LEFT JOIN public.locations_metadata_instrument_connection_signals AS s",
        "    ON s.connection_id = c.connection_id",
        "  WHERE c.instrument_metadata_id = lmi.metadata_id",
        "    AND c.start_datetime <= NOW()",
        "    AND (c.end_datetime IS NULL OR c.end_datetime > NOW())",
        ") AS sig ON TRUE",
        "LEFT JOIN LATERAL (",
        "  SELECT",
        "    COUNT(*)::integer AS timeseries_count,",
        "    MIN(lmit.timeseries_id) AS single_timeseries_id,",
        paste(
          "ARRAY_AGG(lmit.timeseries_id ORDER BY lmit.timeseries_id)",
          "AS timeseries_ids"
        ),
        "  FROM public.locations_metadata_instrument_timeseries AS lmit",
        "  WHERE lmit.metadata_id = lmi.metadata_id",
        ") AS lmit ON TRUE",
        "WHERE lmi.start_datetime <= NOW()",
        "  AND (lmi.end_datetime IS NULL OR lmi.end_datetime > NOW())",
        if (is.na(metadata_id)) {
          ""
        } else {
          "  AND lmi.metadata_id = $1"
        }
      )

      DBI::dbGetQuery(
        con,
        sql,
        params = if (is.na(metadata_id)) NULL else list(metadata_id)
      )
    }

    get_or_create_location_z_id <- function(
      con,
      location_id,
      sub_location_id = NA_integer_,
      z_value
    ) {
      location_id <- nullable_integer(location_id)
      sub_location_id <- nullable_integer(sub_location_id)
      z_value <- nullable_numeric(z_value)

      if (is.na(z_value)) {
        return(NA_integer_)
      }
      if (is.na(location_id)) {
        stop("A location is required to resolve elevation/depth.")
      }

      existing <- DBI::dbGetQuery(
        con,
        "
        SELECT z_id
        FROM public.locations_z
        WHERE location_id = $1
          AND sub_location_id IS NOT DISTINCT FROM $2
          AND z_meters = $3
        ",
        params = list(location_id, sub_location_id, z_value)
      )

      if (nrow(existing) > 0) {
        return(as.integer(existing$z_id[[1]]))
      }

      as.integer(DBI::dbGetQuery(
        con,
        "INSERT INTO public.locations_z (location_id, sub_location_id, z_meters) VALUES ($1, $2, $3) RETURNING z_id;",
        params = list(location_id, sub_location_id, z_value)
      )[1, 1])
    }

    deployment_has_signal_rows <- function(record) {
      !is.null(record) &&
        nrow(record) > 0 &&
        !is.na(record$signal_row_count[[1]]) &&
        record$signal_row_count[[1]] > 0
    }

    current_z_value <- reactive({
      nullable_numeric(input$z)
    })

    current_z_has_input <- reactive({
      length(normalize_selectize_values(input$z)) > 0
    })

    current_timeseries_id_for_association <- reactive({
      if (identical(input$mode, "modify")) {
        return(nullable_integer(selected_tsid()))
      }

      NA_integer_
    })

    current_timeseries_association <- reactive({
      tsid <- current_timeseries_id_for_association()

      if (
        is.na(tsid) ||
          is.null(moduleData$deployed_instruments) ||
          nrow(moduleData$deployed_instruments) == 0
      ) {
        return(empty_deployed_instruments())
      }

      rows <- vapply(
        seq_len(nrow(moduleData$deployed_instruments)),
        function(i) {
          row_has_timeseries(
            moduleData$deployed_instruments[i, , drop = FALSE],
            tsid,
            "associated_timeseries_ids"
          )
        },
        logical(1)
      )

      moduleData$deployed_instruments[rows, , drop = FALSE]
    })

    available_instrument_deployments <- reactive({
      location_id <- nullable_integer(input$location)
      sub_location_id <- nullable_integer(input$sub_location)
      z_value <- current_z_value()
      current_tsid <- current_timeseries_id_for_association()

      if (
        is.na(location_id) ||
          is.null(moduleData$deployed_instruments) ||
          nrow(moduleData$deployed_instruments) == 0
      ) {
        return(empty_deployed_instruments())
      }

      available <- moduleData$deployed_instruments[
        moduleData$deployed_instruments$location_id == location_id,
        ,
        drop = FALSE
      ]

      if (is.na(sub_location_id)) {
        available <- available[is.na(available$sub_location_id), , drop = FALSE]
      } else {
        available <- available[
          available$sub_location_id == sub_location_id,
          ,
          drop = FALSE
        ]
      }

      if (is.na(z_value)) {
        available <- available[is.na(available$z_id), , drop = FALSE]
      } else {
        available <- available[
          !is.na(available$z_meters) &
            abs(as.numeric(available$z_meters) - z_value) < 1e-9,
          ,
          drop = FALSE
        ]
      }

      if (nrow(available) == 0) {
        return(available)
      }

      available[
        order(
          available$serial_no,
          safe_text(available$make),
          safe_text(available$model),
          safe_text(available$instrument_type),
          available$metadata_id
        ),
        ,
        drop = FALSE
      ]
    })

    build_instrument_association_choices <- function(
      df,
      current_tsid = NA_integer_
    ) {
      if (is.null(df) || nrow(df) == 0) {
        return(character(0))
      }

      labels <- sprintf(
        "%s | %s | %s | %s | deployed %s",
        df$serial_no,
        safe_text(df$make),
        safe_text(df$model),
        safe_text(df$instrument_type),
        format(as.POSIXct(df$start_datetime, tz = "UTC"), "%Y-%m-%d")
      )

      signal_idx <- !is.na(df$signal_row_count) & df$signal_row_count > 0
      if (any(signal_idx, na.rm = TRUE)) {
        labels[signal_idx] <- paste0(labels[signal_idx], " [signal metadata]")
      }

      current_idx <- if (is.na(current_tsid)) {
        rep(FALSE, nrow(df))
      } else {
        vapply(
          seq_len(nrow(df)),
          function(i) {
            row_has_timeseries(
              df[i, , drop = FALSE],
              current_tsid,
              "associated_timeseries_ids"
            )
          },
          logical(1)
        )
      }
      if (any(current_idx, na.rm = TRUE)) {
        labels[current_idx] <- paste0(
          labels[current_idx],
          " [currently associated]"
        )
      }

      stats::setNames(df$metadata_id, labels)
    }

    update_timeseries_instrument_association <- function(
      con,
      timeseries_id,
      deployment_metadata_id = NA_integer_
    ) {
      timeseries_id <- nullable_integer(timeseries_id)
      deployment_metadata_id <- nullable_integer(deployment_metadata_id)

      if (is.na(timeseries_id)) {
        stop("A timeseries_id is required to update instrument associations.")
      }

      active_deployments <- active_deployment_association_rows(con)

      if (is.na(deployment_metadata_id)) {
        current_signal_assoc <- if (nrow(active_deployments) == 0) {
          active_deployments
        } else {
          active_deployments[
            vapply(
              seq_len(nrow(active_deployments)),
              function(i) {
                row <- active_deployments[i, , drop = FALSE]
                deployment_has_signal_rows(row) &&
                  row_has_timeseries(
                    row,
                    timeseries_id,
                    "signal_timeseries_ids"
                  )
              },
              logical(1)
            ),
            ,
            drop = FALSE
          ]
        }

        if (nrow(current_signal_assoc) > 0) {
          stop(
            paste(
              "This timeseries is associated through signal-level connection",
              "metadata. Manage that association under",
              "Acquisition / telemetry -> Connection signals."
            )
          )
        }

        DBI::dbExecute(
          con,
          "
          DELETE FROM public.locations_metadata_instrument_timeseries AS lmit
          USING public.locations_metadata_instruments AS lmi
          WHERE lmit.metadata_id = lmi.metadata_id
            AND lmit.timeseries_id = $1
            AND lmi.start_datetime <= NOW()
            AND (lmi.end_datetime IS NULL OR lmi.end_datetime > NOW())
          ",
          params = list(timeseries_id)
        )
        return(invisible(NULL))
      }

      selected_deployment <- active_deployment_association_rows(
        con,
        metadata_id = deployment_metadata_id
      )

      if (nrow(selected_deployment) == 0) {
        stop(
          paste(
            "The selected instrument deployment is no longer currently deployed.",
            "Reload the module and try again."
          )
        )
      }

      if (
        row_has_timeseries(
          selected_deployment,
          timeseries_id,
          "signal_timeseries_ids"
        )
      ) {
        return(invisible(NULL))
      }

      other_signal_assoc <- if (nrow(active_deployments) == 0) {
        active_deployments
      } else {
        active_deployments[
          active_deployments$metadata_id != deployment_metadata_id &
            vapply(
              seq_len(nrow(active_deployments)),
              function(i) {
                row <- active_deployments[i, , drop = FALSE]
                deployment_has_signal_rows(row) &&
                  row_has_timeseries(
                    row,
                    timeseries_id,
                    "signal_timeseries_ids"
                  )
              },
              logical(1)
            ),
          ,
          drop = FALSE
        ]
      }

      if (nrow(other_signal_assoc) > 0) {
        stop(
          paste(
            "This timeseries is already linked through signal-level",
            "connection metadata. Reassign it in",
            "Acquisition / telemetry -> Connection signals."
          )
        )
      }

      selected_record <- DBI::dbGetQuery(
        con,
        "SELECT instrument_id, start_datetime, end_datetime
         FROM public.locations_metadata_instruments
         WHERE metadata_id = $1",
        params = list(deployment_metadata_id)
      )
      if (nrow(selected_record) != 1L) {
        stop(
          "The selected deployment record could not be found. Reload the module and try again."
        )
      }
      proposed_plan <- instrument_deployment_plan_from_values(list(
        instrument_id = selected_record$instrument_id[[1L]],
        start_datetime = selected_record$start_datetime[[1L]],
        end_datetime = selected_record$end_datetime[[1L]],
        timeseries_ids = timeseries_id
      ))
      instrument_deployment_assert_no_conflicts(
        con,
        proposed_plan,
        exclude_metadata_ids = deployment_metadata_id
      )

      DBI::dbExecute(
        con,
        "
        DELETE FROM public.locations_metadata_instrument_timeseries AS lmit
        USING public.locations_metadata_instruments AS lmi
        WHERE lmit.metadata_id = lmi.metadata_id
          AND lmit.timeseries_id = $1
          AND lmit.metadata_id <> $2
          AND lmi.start_datetime <= NOW()
          AND (lmi.end_datetime IS NULL OR lmi.end_datetime > NOW())
        ",
        params = list(timeseries_id, deployment_metadata_id)
      )

      DBI::dbExecute(
        con,
        "
        INSERT INTO public.locations_metadata_instrument_timeseries (
          metadata_id,
          timeseries_id
        ) VALUES ($1, $2)
        ON CONFLICT (metadata_id, timeseries_id) DO NOTHING
        ",
        params = list(deployment_metadata_id, timeseries_id)
      )

      invisible(NULL)
    }

    getModuleData <- function() {
      source_capabilities <- tryCatch(
        AquaCache::getSourceAdapterCapabilities(
          con = session$userData$AquaCache,
          data_domain = "continuous"
        ),
        error = function(e) e
      )
      moduleData$source_adapters_error <- if (
        inherits(source_capabilities, "error")
      ) {
        conditionMessage(source_capabilities)
      } else {
        NULL
      }
      moduleData$source_adapters <- if (
        inherits(source_capabilities, "error")
      ) {
        data.frame(source_fx = character(), stringsAsFactors = FALSE)
      } else {
        source_capabilities
      }
      moduleData$source_fx <- sort(unique(
        as.character(moduleData$source_adapters$source_fx)
      ))
      moduleData$timeseries <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT ts.timeseries_id, ts.location_id, ts.sub_location_id,",
          "ts.timezone_daily_calc, lz.z_meters AS z, ts.z_id, ts.media_id,",
          "ts.parameter_id, ts.matrix_state_id, ts.aggregation_type_id,",
          "ts.sensor_priority, ts.default_owner, ts.record_rate,",
          "ts.share_with, source.source_fx, source.source_fx_args, ts.note,",
          "ts.default_data_sharing_agreement_id",
          "FROM continuous.timeseries ts",
          "LEFT JOIN LATERAL (",
          "  SELECT source_fx, source_fx_args",
          "  FROM continuous.timeseries_source_adapters tsa",
          "  WHERE tsa.timeseries_id = ts.timeseries_id",
          "  ORDER BY COALESCE(fetch_priority, 32767),",
          "    COALESCE(synchronize_priority, 32767),",
          "    timeseries_source_adapter_id",
          "  LIMIT 1",
          ") source ON TRUE",
          "LEFT JOIN public.locations_z lz ON ts.z_id = lz.z_id"
        )
      )
      moduleData$timeseries_source_assignments <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT *",
          "FROM continuous.timeseries_source_adapters",
          "ORDER BY timeseries_id, COALESCE(fetch_priority, 32767),",
          "COALESCE(synchronize_priority, 32767),",
          "timeseries_source_adapter_id"
        )
      )
      qc_capabilities <- tryCatch(
        AquaCache::getQCRuleCapabilities(
          con = session$userData$AquaCache,
          enabled_only = FALSE
        ),
        error = function(e) e
      )
      moduleData$qc_rules_available <- !inherits(qc_capabilities, "error")
      moduleData$qc_rule_capabilities <- if (moduleData$qc_rules_available) {
        qc_capabilities
      } else {
        data.frame()
      }
      moduleData$qc_rules_error <- if (inherits(qc_capabilities, "error")) {
        conditionMessage(qc_capabilities)
      } else {
        NULL
      }
      moduleData$locations <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT l.location_id, l.name, lt.type, (to_jsonb(lt)->>'default_media_id')::integer AS default_media_id, l.latitude, l.longitude FROM public.locations l INNER JOIN public.location_types lt ON l.location_type = lt.type_id ORDER BY l.name ASC"
      )
      moduleData$sub_locations <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT sub_location_id, sub_location_name, location_id FROM public.sub_locations ORDER BY sub_location_name ASC"
      )
      moduleData$locations_z <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT z_id, location_id, sub_location_id, z_meters",
          "FROM public.locations_z",
          "ORDER BY location_id ASC, sub_location_id ASC NULLS FIRST, z_meters ASC"
        )
      )
      moduleData$matrix_states <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT matrix_state_id, matrix_state_code, matrix_state_name",
          "FROM public.matrix_states",
          "ORDER BY matrix_state_name ASC"
        )
      )
      moduleData$parameters <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT p.parameter_id, p.param_name,",
          "ul.unit_name AS units_liquid,",
          "us.unit_name AS units_solid,",
          "ug.unit_name AS units_gas,",
          "una.unit_name AS units_na,",
          "una.unit_name AS units_not_applicable",
          "FROM public.parameters p",
          "LEFT JOIN public.units ul ON p.liquid_unit_id = ul.unit_id",
          "LEFT JOIN public.units us ON p.solid_unit_id = us.unit_id",
          "LEFT JOIN public.units ug ON p.gas_unit_id = ug.unit_id",
          "LEFT JOIN public.units una ON p.not_applicable_unit_id = una.unit_id",
          "ORDER BY p.param_name ASC"
        )
      ) |> entry_parameters(con = session$userData$AquaCache)
      moduleData$media <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT media_id, media_type, default_matrix_state_id",
          "FROM public.media_types ORDER BY media_type ASC"
        )
      )
      moduleData$aggregation_types <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT aggregation_type_id, aggregation_type FROM continuous.aggregation_types ORDER BY aggregation_type ASC"
      )
      moduleData$correction_types <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT correction_type_id, correction_type, description, priority,",
          "value1, value1_description, value2, value2_description,",
          "timestep_window, equation",
          "FROM continuous.correction_types",
          "WHERE correction_type IN ('trim', 'offset linear')",
          "ORDER BY priority"
        )
      )
      moduleData$organizations <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT organization_id, name FROM public.organizations ORDER BY name ASC"
      )
      moduleData$users <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM public.get_shareable_principals_for('continuous.timeseries') ORDER BY role_name ASC;"
      ) # This is a helper function run with SECURITY DEFINER and created by postgres that pulls all user groups (plus public_reader) with select privileges on a table

      moduleData$timeseries_display <- DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT ts.timeseries_id, l.name AS location_name,",
          "sl.sub_location_name, ts.timezone_daily_calc AS time_zone,",
          "p.param_name AS parameter,",
          ac_parameter_unit_select_sql(
            session$userData$AquaCache,
            "p",
            "units",
            matrix_state_alias = "ts",
            media_alias = "ts"
          ),
          ", ms.matrix_state_name AS matrix_state, m.media_type AS media,",
          "at.aggregation_type, lz.z_meters AS depth_height_m,",
          "ts.sensor_priority, o.name AS owner, ts.record_rate",
          "FROM continuous.timeseries ts",
          "INNER JOIN public.locations l ON ts.location_id = l.location_id",
          "LEFT JOIN public.sub_locations sl ON ts.sub_location_id = sl.sub_location_id",
          "LEFT JOIN public.locations_z lz ON ts.z_id = lz.z_id",
          "INNER JOIN public.parameters p ON ts.parameter_id = p.parameter_id",
          "LEFT JOIN public.matrix_states ms",
          "ON ts.matrix_state_id = ms.matrix_state_id",
          "INNER JOIN public.media_types m ON ts.media_id = m.media_id",
          "INNER JOIN continuous.aggregation_types at",
          "ON ts.aggregation_type_id = at.aggregation_type_id",
          "INNER JOIN public.organizations o ON ts.default_owner = o.organization_id"
        )
      )
      # Join on files.document_types.document_type_en = 'data sharing agreement' to get only data sharing agreements
      moduleData$agreements <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM files.documents as f LEFT JOIN files.document_types as dt ON f.document_type_id = dt.document_type_id WHERE dt.document_type_en = 'data sharing agreement';"
      )
      moduleData$owners_agreements <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM public.organization_data_sharing_agreements;"
      )
      moduleData$deployed_instruments <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "
        SELECT
          lmi.metadata_id,
          lmi.location_id,
          lmi.sub_location_id,
          lmi.z_id,
          lz.z_meters,
          COALESCE(lmit.timeseries_count, 0) AS direct_timeseries_count,
          COALESCE(lmit.timeseries_ids, ARRAY[]::integer[])
            AS direct_timeseries_ids,
          COALESCE(sig.signal_timeseries_ids, ARRAY[]::integer[])
            AS signal_timeseries_ids,
          ARRAY(SELECT unnest(lmit.timeseries_ids)
                UNION SELECT unnest(sig.signal_timeseries_ids)) AS associated_timeseries_ids,
          CASE
            WHEN COALESCE(lmit.timeseries_count, 0) = 0 AND
              COALESCE(sig.distinct_signal_timeseries_count, 0) = 1
              THEN sig.signal_timeseries_id
            WHEN COALESCE(sig.distinct_signal_timeseries_count, 0) = 0 AND
              COALESCE(lmit.timeseries_count, 0) = 1
              THEN lmit.single_timeseries_id
          END AS associated_timeseries_id,
          COALESCE(sig.connection_count, 0) AS connection_count,
          COALESCE(sig.signal_row_count, 0) AS signal_row_count,
          COALESCE(sig.mapped_signal_count, 0) AS mapped_signal_count,
          COALESCE(sig.distinct_signal_timeseries_count, 0)
            AS distinct_signal_timeseries_count,
          lmi.instrument_id,
          i.serial_no,
          mk.make,
          mdl.model,
          it.type AS instrument_type,
          lmi.start_datetime
        FROM public.locations_metadata_instruments AS lmi
        LEFT JOIN LATERAL (
          SELECT
            COUNT(DISTINCT c.connection_id) AS connection_count,
            COUNT(s.connection_signal_id) AS signal_row_count,
            COUNT(*) FILTER (WHERE s.timeseries_id IS NOT NULL)
              AS mapped_signal_count,
            COUNT(DISTINCT s.timeseries_id)
              FILTER (WHERE s.timeseries_id IS NOT NULL)
              AS distinct_signal_timeseries_count,
            MIN(s.timeseries_id)
              FILTER (WHERE s.timeseries_id IS NOT NULL)
              AS signal_timeseries_id,
            ARRAY_AGG(DISTINCT s.timeseries_id ORDER BY s.timeseries_id)
              FILTER (WHERE s.timeseries_id IS NOT NULL)
              AS signal_timeseries_ids
          FROM public.locations_metadata_instrument_connections AS c
          LEFT JOIN public.locations_metadata_instrument_connection_signals AS s
            ON s.connection_id = c.connection_id
          WHERE c.instrument_metadata_id = lmi.metadata_id
            AND c.start_datetime <= NOW()
            AND (c.end_datetime IS NULL OR c.end_datetime > NOW())
        ) AS sig ON TRUE
        LEFT JOIN LATERAL (
          SELECT
            COUNT(*)::integer AS timeseries_count,
            MIN(lmit.timeseries_id) AS single_timeseries_id,
            ARRAY_AGG(lmit.timeseries_id ORDER BY lmit.timeseries_id)
              AS timeseries_ids
          FROM public.locations_metadata_instrument_timeseries AS lmit
          WHERE lmit.metadata_id = lmi.metadata_id
        ) AS lmit ON TRUE
        INNER JOIN instruments.instruments AS i
          ON lmi.instrument_id = i.instrument_id
        LEFT JOIN instruments.instrument_makes AS mk
          ON i.instrument_make_id = mk.make_id
        LEFT JOIN instruments.instrument_models AS mdl
          ON i.instrument_model_id = mdl.model_id
        LEFT JOIN instruments.instrument_types AS it
          ON i.instrument_type_id = it.type_id
        LEFT JOIN public.locations_z AS lz
          ON lmi.z_id = lz.z_id
        WHERE lmi.start_datetime <= NOW()
          AND (lmi.end_datetime IS NULL OR lmi.end_datetime > NOW())
        ORDER BY i.serial_no ASC, lmi.start_datetime DESC, lmi.metadata_id DESC
        "
      )
    }

    getModuleData() # Initial data load

    if (!is.null(discovery_prefill)) {
      observeEvent(
        discovery_prefill(),
        {
          draft <- discovery_prefill()
          req(draft$source_fx %in% moduleData$source_fx)
          selected_tsid(NULL)
          pending_aggregation_methods(list())
          pending_transmission_mapping(NULL)
          preferred_transmission_route_id(NULL)
          preferred_secondary_transmission_route_id(NULL)
          source_args_secondary_existing(NA_character_)
          source_args_secondary_existing_source(NA_character_)
          source_args_existing(source_adapter_args_json(draft$source_fx_args))
          source_args_existing_source(draft$source_fx)
          discovery_draft(draft)
        },
        priority = 50
      )

      # Start watching edits once the browser has bound the prefilled form.
      observeEvent(
        list(input$main_ready, input$location, input$source_fx, input$mode),
        {
          draft <- discovery_draft()
          if (
            !is.null(draft) &&
              identical(input$main_ready, draft$token) &&
              (!identical(input$mode, "add") ||
                !identical(
                  nullable_integer(input$location),
                  draft$location_id
                ) ||
                !identical(nullable_text(input$source_fx), draft$source_fx))
          ) {
            discovery_draft(NULL)
            if (identical(source_args_existing_source(), draft$source_fx)) {
              source_args_existing(NA_character_)
              source_args_existing_source(NA_character_)
            }
          }
        },
        ignoreInit = TRUE
      )
    }

    qc_target_parameter_name <- function() {
      if (identical(input$mode, "modify")) {
        selected_rows <- input$ts_table_rows_selected
        if (length(selected_rows) == 1L) {
          row <- suppressWarnings(as.integer(selected_rows[[1L]]))
          if (
            length(row) == 1L &&
              !is.na(row) &&
              row >= 1L &&
              row <= nrow(moduleData$timeseries_display)
          ) {
            return(as.character(
              moduleData$timeseries_display$parameter[[row]]
            ))
          }
        }
        return(NULL)
      }

      parameter_id <- nullable_integer(input$parameter)
      if (is.na(parameter_id)) {
        return(NULL)
      }
      row <- match(parameter_id, moduleData$parameters$parameter_id)
      if (is.na(row)) {
        return(NULL)
      }
      as.character(moduleData$parameters$param_name[[row]])
    }

    available_qc_rule_choices <- function() {
      draft <- qc_assignments_draft()
      configured_rule_fx <- if (length(draft)) {
        vapply(draft, function(rule) as.character(rule$rule_fx), character(1))
      } else {
        character()
      }
      qc_rule_capability_choices(
        moduleData$qc_rule_capabilities,
        primary_parameter = qc_target_parameter_name(),
        exclude_rule_fx = configured_rule_fx
      )
    }

    observeEvent(
      list(
        input$main_ready,
        input$mode,
        input$parameter,
        input$ts_table_rows_selected,
        qc_assignments_draft()
      ),
      {
        req(input$main_ready)
        choices <- available_qc_rule_choices()
        selected <- nullable_text(input$qc_new_rule)
        if (is.na(selected) || !selected %in% unname(choices)) {
          selected <- character()
        }
        updateSelectizeInput(
          session,
          "qc_new_rule",
          choices = choices,
          selected = selected
        )
      },
      ignoreInit = FALSE
    )

    load_qc_assignments <- function(timeseries_id) {
      if (!isTRUE(moduleData$qc_rules_available)) {
        qc_assignments_load_error(NULL)
        qc_assignments_draft(list())
        return(invisible(NULL))
      }
      rows <- tryCatch(
        AquaCache::getTimeseriesQCRules(
          session$userData$AquaCache,
          timeseries_id
        ),
        error = function(e) e
      )
      if (inherits(rows, "error")) {
        qc_assignments_load_error(conditionMessage(rows))
        qc_assignments_draft(list())
        showNotification(
          paste(
            "Could not load automatic QC assignments:",
            conditionMessage(rows)
          ),
          type = "error",
          duration = 10
        )
        return(invisible(NULL))
      }
      qc_assignments_load_error(NULL)
      qc_assignments_draft(lapply(seq_len(nrow(rows)), function(i) {
        qc_rule_assignment_from_row(rows, i)
      }))
      qc_preview_result(NULL)
      invisible(NULL)
    }

    observeEvent(
      input$qc_add_rule_button,
      {
        capabilities <- as.data.frame(
          moduleData$qc_rule_capabilities,
          stringsAsFactors = FALSE
        )
        rule_key <- nullable_text(input$qc_new_rule)
        if (
          !isTRUE(moduleData$qc_rules_available) ||
            is.na(rule_key) ||
            nrow(capabilities) == 0L
        ) {
          showNotification(
            "Select an available automatic QC rule first.",
            type = "error",
            duration = 8
          )
          return()
        }

        draft <- qc_assignments_draft()
        draft <- tryCatch(
          qc_rule_collect_draft_values(
            shiny::reactiveValuesToList(input),
            draft
          ),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 8)
            NULL
          }
        )
        if (is.null(draft)) {
          return()
        }

        configured_rule_fx <- if (length(draft)) {
          vapply(draft, function(rule) as.character(rule$rule_fx), character(1))
        } else {
          character()
        }
        available_rule_keys <- unname(qc_rule_capability_choices(
          moduleData$qc_rule_capabilities,
          primary_parameter = qc_target_parameter_name(),
          exclude_rule_fx = configured_rule_fx
        ))
        if (!rule_key %in% available_rule_keys) {
          showNotification(
            "This QC rule is already configured or is incompatible with the selected parameter.",
            type = "error",
            duration = 8
          )
          return()
        }

        matches <- which(
          paste0(capabilities$rule_fx, "@", capabilities$rule_version) ==
            rule_key &
            capabilities$enabled
        )
        if (length(matches) != 1L) {
          showNotification(
            "The selected QC rule version is no longer available.",
            type = "error",
            duration = 8
          )
          return()
        }
        capability <- capabilities[matches, , drop = FALSE]
        order_values <- vapply(
          draft,
          function(x) {
            suppressWarnings(as.integer(x$run_order))
          },
          integer(1)
        )
        schema <- capability$argument_schema[[1L]]
        draft[[length(draft) + 1L]] <- list(
          timeseries_qc_rule_id = NA_integer_,
          rule_fx = as.character(capability$rule_fx[[1L]]),
          rule_version = as.integer(capability$rule_version[[1L]]),
          argument_schema = schema,
          rule_args = qc_rule_schema_defaults(schema),
          companion_timeseries = list(),
          run_order = if (length(order_values)) {
            max(order_values, na.rm = TRUE) + 1L
          } else {
            1L
          },
          active = TRUE,
          note = NA_character_,
          description = as.character(capability$description[[1L]]),
          enabled = isTRUE(capability$enabled[[1L]])
        )
        qc_assignments_draft(draft)
        updateSelectizeInput(session, "qc_new_rule", selected = character())
      },
      ignoreInit = TRUE
    )

    qc_rule_draft_ids <- function(rules) {
      vapply(
        rules,
        function(rule) {
          value <- rule$timeseries_qc_rule_id
          if (is.null(value) || !length(value) || is.na(value[[1L]])) {
            return(NA_integer_)
          }
          suppressWarnings(as.integer(value[[1L]]))
        },
        integer(1)
      )
    }

    qc_remove_task <- ExtendedTask$new(function(request, db_config) {
      mirai::mirai(
        {
          con <- NULL
          tryCatch(
            {
              con <- YGwater::AquaConnect(
                name = db_config$dbName,
                host = db_config$dbHost,
                port = db_config$dbPort,
                username = db_config$dbUser,
                password = db_config$dbPass,
                silent = TRUE
              )
              on.exit(
                {
                  if (!is.null(con)) {
                    try(DBI::dbDisconnect(con), silent = TRUE)
                  }
                },
                add = TRUE
              )
              DBI::dbExecute(
                con,
                "SET application_name TO 'YGwater_shiny'"
              )
              cleanup <- AquaCache::removeTimeseriesQCRule(
                con,
                timeseries_id = request$timeseries_id,
                timeseries_qc_rule_id = request$rule_id,
                action = request$action
              )
              list(ok = TRUE, request = request, cleanup = cleanup)
            },
            error = function(error) {
              list(
                ok = FALSE,
                request = request,
                message = conditionMessage(error)
              )
            }
          )
        },
        request = request,
        db_config = db_config,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("qc_remove_confirm")

    output$qc_remove_cancel_ui <- renderUI({
      if (
        is.null(qc_remove_pending()) ||
          isTRUE(qc_remove_running())
      ) {
        return(NULL)
      }
      actionButton(
        ns("qc_remove_cancel"),
        "Cancel",
        class = "btn btn-secondary"
      )
    })

    observeEvent(
      input$qc_remove_cancel,
      {
        if (isTRUE(qc_remove_running())) {
          return()
        }
        qc_remove_pending(NULL)
        removeModal()
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$qc_remove_rule_button,
      {
        draft <- qc_assignments_draft()
        index <- suppressWarnings(as.integer(input$qc_remove_rule))
        if (
          length(index) != 1L ||
            is.na(index) ||
            index < 1L ||
            index > length(draft)
        ) {
          showNotification(
            "Select a configured rule to remove.",
            type = "error",
            duration = 8
          )
          return()
        }
        draft <- tryCatch(
          qc_rule_collect_draft_values(
            shiny::reactiveValuesToList(input),
            draft
          ),
          error = function(error) {
            showNotification(
              conditionMessage(error),
              type = "error",
              duration = 8
            )
            NULL
          }
        )
        if (is.null(draft)) {
          return()
        }
        qc_assignments_draft(draft)

        rule_ids <- qc_rule_draft_ids(draft)
        rule_id <- rule_ids[[index]]
        if (is.na(rule_id)) {
          pending <- list(kind = "draft", index = index)
          body <- tags$div(
            class = "alert alert-info",
            "This rule has not been saved. Confirmation removes it from the editor only. No database entry or qualifier is changed."
          )
          confirm_label <- "Discard unsaved rule"
        } else {
          timeseries_id <- nullable_integer(selected_tsid())
          if (is.na(timeseries_id)) {
            showNotification(
              "Select an existing timeseries before removing a saved QC rule.",
              type = "error",
              duration = 8
            )
            return()
          }
          remaining_saved <- sum(!is.na(rule_ids[-index]))
          actions <- c("best_effort", "leave")
          if (remaining_saved > 0L) {
            actions <- c(actions, "regrade_remaining")
          } else {
            actions <- c(actions, "clear_unprotected")
          }
          action_labels <- c(
            "Attempt to remove qualifier ranges uniquely predicted by this rule.",
            "Remove the rule only and leave existing qualifiers unchanged.",
            if (remaining_saved > 0L) {
              "Remove the rule then delete all unprotected qualifiers and re-grade using the remaining saved rules."
            } else {
              "Remove the final rule and delete all unprotected qualifiers without re-grading."
            }
          )
          pending <- list(
            kind = "saved",
            index = index,
            rule_id = rule_id,
            timeseries_id = timeseries_id,
            actions = actions
          )
          body <- tagList(
            tags$p(
              "Confirming removes the saved rule immediately. You do not need to click Modify timeseries. This operation may take a little while."
            ),
            tags$p(
              "Cleanup uses the rule settings currently saved in the database. Other edits on this form remain unsaved."
            ),
            radioButtons(
              ns("qc_remove_action"),
              "What should happen to existing qualifiers?",
              choices = stats::setNames(actions, action_labels),
              selected = "best_effort"
            ),
            tags$div(
              class = "alert alert-warning",
              tags$p(
                "Qualifiers do not record which rule created them. A matching unprotected manual qualifier may be removed and an old output no longer predicted by the rule may remain."
              ),
              tags$p(
                "Re-grade and clear actions delete all unprotected qualifiers on this timeseries including user-entered qualifiers. Protected qualifiers are retained."
              )
            ),
            tags$p(
              class = "text-muted",
              "Current QC workflows write qualifier outputs. If future QC workflows also write grades or approvals, these choices could be extended to cover those outputs."
            )
          )
          confirm_label <- "Confirm removal now"
        }

        qc_remove_running(FALSE)
        qc_remove_pending(pending)
        showModal(modalDialog(
          title = "Remove automatic QC rule",
          body,
          footer = tagList(
            uiOutput(ns("qc_remove_cancel_ui")),
            bslib::input_task_button(
              ns("qc_remove_confirm"),
              confirm_label
            )
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$qc_remove_confirm,
      {
        pending <- qc_remove_pending()
        if (is.null(pending) || isTRUE(qc_remove_running())) {
          return()
        }

        if (identical(pending$kind, "draft")) {
          draft <- qc_assignments_draft()
          if (
            length(pending$index) == 1L &&
              pending$index >= 1L &&
              pending$index <= length(draft)
          ) {
            draft <- draft[-pending$index]
            qc_assignments_draft(draft)
          }
          qc_remove_pending(NULL)
          removeModal()
          showNotification(
            "Unsaved rule removed from the editor. No database change was made.",
            type = "message",
            duration = 8
          )
          return()
        }

        action <- nullable_text(input$qc_remove_action)
        if (is.na(action) || !action %in% pending$actions) {
          showNotification(
            "Select what should happen to existing qualifiers.",
            type = "error",
            duration = 8
          )
          return()
        }

        config <- session$userData$config
        db_config <- list(
          dbName = config$dbName,
          dbHost = config$dbHost,
          dbPort = config$dbPort,
          dbUser = config$dbUser,
          dbPass = config$dbPass
        )
        qc_remove_running(TRUE)
        tryCatch(
          qc_remove_task$invoke(
            request = list(
              timeseries_id = pending$timeseries_id,
              rule_id = pending$rule_id,
              action = action
            ),
            db_config = db_config
          ),
          error = function(error) {
            qc_remove_running(FALSE)
            showNotification(
              paste(
                "Could not remove QC rule:",
                conditionMessage(error)
              ),
              type = "error",
              duration = NULL
            )
          }
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      qc_remove_task$result(),
      {
        result <- qc_remove_task$result()
        if (is.null(result)) {
          return()
        }
        qc_remove_running(FALSE)
        if (!is.list(result) || !isTRUE(result$ok)) {
          message <- if (is.list(result) && !is.null(result$message)) {
            result$message
          } else {
            "The removal task returned an invalid result."
          }
          showNotification(
            paste("Could not remove QC rule:", message),
            type = "error",
            duration = NULL
          )
          return()
        }

        request <- result$request
        draft <- qc_assignments_draft()
        rule_ids <- qc_rule_draft_ids(draft)
        qc_assignments_draft(
          draft[is.na(rule_ids) | rule_ids != request$rule_id]
        )
        qc_preview_result(NULL)
        qc_remove_pending(NULL)
        removeModal()

        cleanup <- result$cleanup
        message <- switch(
          request$action,
          best_effort = sprintf(
            "Best-effort cleanup deleted %s qualifier rows; adjusted %s rows; added %s split segments.",
            cleanup$qualifier_rows_deleted,
            cleanup$qualifier_rows_updated,
            cleanup$qualifier_segments_inserted
          ),
          leave = "The rule was removed. Existing qualifiers were left unchanged.",
          regrade_remaining = "All unprotected qualifiers were cleared then the remaining saved rules were re-graded.",
          clear_unprotected = "All unprotected qualifiers were cleared."
        )
        showNotification(message, type = "message", duration = 12)
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$qc_preview,
      {
        timeseries_id <- nullable_integer(selected_tsid())
        if (is.na(timeseries_id)) {
          showNotification(
            "Select an existing timeseries before previewing its QC grading.",
            type = "error",
            duration = 8
          )
          return()
        }
        assignments <- tryCatch(
          qc_rule_collect_assignments(
            shiny::isolate(shiny::reactiveValuesToList(input)),
            qc_assignments_draft()
          ),
          error = function(e) e
        )
        if (inherits(assignments, "error")) {
          qc_preview_result(list(error = conditionMessage(assignments)))
          return()
        }
        result <- tryCatch(
          {
            bounds <- DBI::dbGetQuery(
              session$userData$AquaCache,
              "SELECT max(datetime) AS latest
           FROM continuous.measurements_continuous
           WHERE timeseries_id = $1",
              params = list(timeseries_id)
            )
            if (nrow(bounds) != 1L || is.na(bounds$latest[[1L]])) {
              NULL
            } else {
              latest <- as.POSIXct(bounds$latest[[1L]], tz = "UTC")
              AquaCache::gradeContinuous(
                session$userData$AquaCache,
                timeseries_id,
                from = latest - 7 * 24 * 3600,
                to = latest,
                write = FALSE,
                assignments = assignments
              )
            }
          },
          error = function(e) e
        )
        qc_preview_result(
          if (inherits(result, "error")) {
            list(error = conditionMessage(result))
          } else {
            list(value = result)
          }
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$mode,
      {
        if (identical(input$mode, "add")) {
          selected_tsid(NULL)
          qc_assignments_load_error(NULL)
          qc_assignments_draft(list())
          qc_preview_result(NULL)
        } else {
          selected_rows <- input$ts_table_rows_selected
          if (length(selected_rows) == 1L) {
            timeseries_id <- moduleData$timeseries_display[
              selected_rows,
              "timeseries_id"
            ]
            selected_tsid(timeseries_id)
            load_qc_assignments(timeseries_id)
          }
        }
      },
      ignoreInit = TRUE
    )

    output$qc_rules_editor_ui <- renderUI({
      if (!isTRUE(moduleData$qc_rules_available)) {
        return(tags$div(
          class = "alert alert-warning",
          "Automatic QC configuration is unavailable. Install the QC schema patch and load a compatible AquaCache package to enable it."
        ))
      }
      assignments <- qc_assignments_draft()
      location_id <- nullable_integer(input$location)
      target_timeseries_id <- nullable_integer(selected_tsid())
      input_snapshot <- shiny::isolate(
        shiny::reactiveValuesToList(input)
      )
      controls_ready <- length(assignments) == 0L ||
        all(vapply(
          seq_along(assignments),
          function(i) !is.null(input_snapshot[[paste0("qc_", i, "_active")]]),
          logical(1)
        ))
      if (controls_ready) {
        assignments <- tryCatch(
          qc_rule_collect_draft_values(input_snapshot, assignments),
          error = function(e) assignments
        )
      }
      if (!length(assignments)) {
        return(tags$div(
          class = "alert alert-secondary",
          "No automatic QC rules are assigned. Add a rule above to configure grading for this timeseries."
        ))
      }
      do.call(
        tagList,
        lapply(seq_along(assignments), function(i) {
          qc_rule_assignment_ui(
            ns,
            assignments[[i]],
            index = i,
            con = session$userData$AquaCache,
            location_id = if (is.na(location_id)) NULL else location_id,
            target_timeseries_id = if (is.na(target_timeseries_id)) {
              NULL
            } else {
              target_timeseries_id
            }
          )
        })
      )
    })

    output$qc_remove_rule_selector_ui <- renderUI({
      assignments <- qc_assignments_draft()
      choices <- if (!length(assignments)) {
        character()
      } else {
        stats::setNames(
          as.character(seq_along(assignments)),
          vapply(
            seq_along(assignments),
            function(i) {
              paste0(
                assignments[[i]]$description,
                " (v",
                assignments[[i]]$rule_version,
                ", order ",
                assignments[[i]]$run_order,
                ")"
              )
            },
            character(1)
          )
        )
      }
      selectizeInput(
        ns("qc_remove_rule"),
        "Remove a rule from this configuration",
        choices = choices,
        multiple = FALSE,
        options = list(placeholder = "Select a configured rule"),
        width = "100%"
      )
    })

    output$qc_preview_ui <- renderUI({
      result <- qc_preview_result()
      if (is.null(result)) {
        return(tags$p(
          class = "text-muted",
          "Preview the most recent seven days using the current form values. Previewing does not save rules or write qualifiers."
        ))
      }
      if (!is.null(result$error)) {
        return(tags$div(class = "alert alert-danger", result$error))
      }
      if (is.null(result$value)) {
        return(tags$div(
          class = "alert alert-secondary",
          "No active QC rules or no readings are available for preview."
        ))
      }
      preview <- result$value
      counts <- if (is.null(preview$readings) || !nrow(preview$readings)) {
        data.frame()
      } else {
        as.data.frame(
          table(
            qualifier = preview$readings$code,
            useNA = "ifany"
          ),
          stringsAsFactors = FALSE
        )
      }
      tagList(
        tags$p(
          paste0(
            "Preview covers ",
            nrow(preview$readings),
            " readings; ",
            nrow(preview$ranges),
            " qualifier range(s) would be written. No data were changed."
          )
        ),
        if (nrow(counts)) DT::datatable(counts, rownames = FALSE) else NULL
      )
    })

    current_adapter_capability <- reactive({
      source_fx <- nullable_text(input$source_fx)
      if (
        is.na(source_fx) ||
          is.null(moduleData$source_adapters) ||
          nrow(moduleData$source_adapters) == 0L
      ) {
        return(NULL)
      }

      timeseries_source_adapter_capability(
        moduleData$source_adapters,
        source_fx
      )
    })

    current_stored_source_args <- reactive({
      source_fx <- nullable_text(input$source_fx)
      if (
        !is.na(source_fx) &&
          identical(source_fx, source_args_existing_source())
      ) {
        source_args_existing()
      } else {
        NA_character_
      }
    })

    output$source_fx_args_ui <- renderUI({
      capability <- current_adapter_capability()
      if (is.null(capability)) {
        return(tags$div(
          class = "alert alert-secondary",
          "Select a source function to see its arguments."
        ))
      }
      source_adapter_argument_ui(
        ns,
        capability,
        current_stored_source_args()
      )
    })

    collect_source_fx_args <- function() {
      source_adapter_args_json(source_adapter_collect_args(
        input,
        current_adapter_capability(),
        current_stored_source_args()
      ))
    }

    secondary_adapter_capability <- reactive({
      if (!isTRUE(input$source_secondary_enabled)) {
        return(NULL)
      }
      source_fx <- nullable_text(input$source_fx_secondary)
      if (
        is.na(source_fx) ||
          is.null(moduleData$source_adapters) ||
          nrow(moduleData$source_adapters) == 0L
      ) {
        return(NULL)
      }
      timeseries_source_adapter_capability(
        moduleData$source_adapters,
        source_fx
      )
    })

    secondary_stored_source_args <- reactive({
      source_fx <- nullable_text(input$source_fx_secondary)
      if (
        !is.na(source_fx) &&
          identical(source_fx, source_args_secondary_existing_source())
      ) {
        source_args_secondary_existing()
      } else {
        NA_character_
      }
    })

    output$source_fx_secondary_args_ui <- renderUI({
      capability <- secondary_adapter_capability()
      if (is.null(capability)) {
        return(tags$div(
          class = "alert alert-secondary",
          "Select a secondary source function to see its arguments."
        ))
      }
      source_adapter_argument_ui(
        ns,
        capability,
        secondary_stored_source_args(),
        input_prefix = "secondary_"
      )
    })

    collect_secondary_source_fx_args <- function() {
      source_adapter_args_json(source_adapter_collect_args(
        input,
        secondary_adapter_capability(),
        secondary_stored_source_args(),
        input_prefix = "secondary_"
      ))
    }

    collect_source_assignments <- function() {
      if (isTRUE(input$source_secondary_enabled)) {
        if (is.na(nullable_text(input$source_fx))) {
          stop(
            "Select a primary source before configuring a secondary source."
          )
        }
        if (is.na(nullable_text(input$source_fx_secondary))) {
          stop(
            "Select a secondary source function or turn off the secondary ",
            "source adapter."
          )
        }
      }
      rows <- list()
      add_assignment <- function(
        source_fx,
        args,
        fetch_enabled,
        fetch_priority,
        synchronize_enabled,
        synchronize_priority,
        active,
        requires_transmission_mapping = FALSE,
        transmission_route_id = NULL
      ) {
        source_fx <- nullable_text(source_fx)
        if (is.na(source_fx)) {
          return(NULL)
        }
        if (!isTRUE(fetch_enabled) && !isTRUE(synchronize_enabled)) {
          stop(
            "Each configured source must be enabled for fetching, ",
            "synchronization, or both."
          )
        }
        if (isTRUE(requires_transmission_mapping)) {
          args <- timeseries_source_args_with_transmission_route(
            args,
            transmission_route_id
          )
        }
        data.frame(
          source_fx = source_fx,
          source_fx_args = args,
          fetch_priority = if (isTRUE(fetch_enabled)) {
            as.integer(fetch_priority)
          } else {
            NA_integer_
          },
          synchronize_priority = if (isTRUE(synchronize_enabled)) {
            as.integer(synchronize_priority)
          } else {
            NA_integer_
          },
          active = isTRUE(active),
          stringsAsFactors = FALSE
        )
      }
      rows[[1L]] <- add_assignment(
        input$source_fx,
        collect_source_fx_args(),
        input$source_fetch_enabled,
        input$source_fetch_priority,
        input$source_sync_enabled,
        input$source_sync_priority,
        input$source_active,
        requires_transmission_mapping = !is.null(
          current_adapter_capability()
        ) &&
          isTRUE(
            current_adapter_capability()$requires_transmission_mapping[[1L]]
          ),
        transmission_route_id = input$transmission_route
      )
      rows[[2L]] <- if (isTRUE(input$source_secondary_enabled)) {
        add_assignment(
          input$source_fx_secondary,
          collect_secondary_source_fx_args(),
          input$source_secondary_fetch_enabled,
          input$source_secondary_fetch_priority,
          input$source_secondary_sync_enabled,
          input$source_secondary_sync_priority,
          input$source_secondary_active,
          requires_transmission_mapping = !is.null(
            secondary_adapter_capability()
          ) &&
            isTRUE(
              secondary_adapter_capability()$requires_transmission_mapping[[1L]]
            ),
          transmission_route_id = input$secondary_transmission_route
        )
      } else {
        NULL
      }
      rows <- Filter(Negate(is.null), rows)
      if (!length(rows)) {
        return(data.frame())
      }
      assignments <- do.call(rbind, rows)
      active_assignments <- assignments[assignments$active, , drop = FALSE]
      for (column in c("fetch_priority", "synchronize_priority")) {
        priority <- active_assignments[[column]]
        priority <- priority[!is.na(priority)]
        if (anyDuplicated(priority)) {
          stop("Active source assignments cannot repeat ", column, ".")
        }
      }
      assignments
    }

    collect_qc_assignments <- function() {
      draft <- qc_assignments_draft()
      if (
        identical(input$mode, "modify") &&
          isTRUE(moduleData$qc_rules_available) &&
          !is.null(qc_assignments_load_error())
      ) {
        stop(
          "Existing QC rules could not be loaded. Reload module data or",
          " reselect the timeseries before saving."
        )
      }
      if (!isTRUE(moduleData$qc_rules_available)) {
        if (length(draft)) {
          stop("Automatic QC configuration is unavailable in this database.")
        }
        return(data.frame())
      }
      assignments <- qc_rule_collect_assignments(input, draft)
      active_assignments <- assignments[assignments$active, , drop = FALSE]
      if (anyDuplicated(active_assignments$run_order)) {
        stop("Active QC assignments cannot repeat run order.")
      }
      assignments
    }

    transmission_adapter <- reactive({
      capability <- current_adapter_capability()
      if (
        is.null(capability) ||
          !isTRUE(capability$requires_transmission_mapping[[1L]])
      ) {
        return(NULL)
      }
      capability
    })

    secondary_transmission_adapter <- reactive({
      capability <- secondary_adapter_capability()
      if (
        is.null(capability) ||
          !isTRUE(capability$requires_transmission_mapping[[1L]])
      ) {
        return(NULL)
      }
      capability
    })

    uses_transmission_mapping <- reactive({
      !is.null(transmission_adapter())
    })

    secondary_uses_transmission_mapping <- reactive({
      !is.null(secondary_transmission_adapter())
    })

    adapter_ui_default <- function(
      name,
      default = "",
      capability = transmission_adapter()
    ) {
      if (is.null(capability)) {
        return(default)
      }
      ui_config <- capability$ui_config[[1]]
      value <- ui_config[[name]]
      if (is.null(value) || !length(value) || is.na(value[[1]])) {
        return(default)
      }
      as.character(value[[1]])
    }

    route_modal_capability <- function() {
      if (identical(route_creation_target(), "secondary")) {
        secondary_transmission_adapter()
      } else {
        transmission_adapter()
      }
    }

    output$new_route_config_fields <- renderUI({
      capability <- route_modal_capability()
      fields <- timeseries_route_config_fields(
        capability,
        input$new_route_message_format
      )
      if (!length(fields)) {
        return(NULL)
      }

      controls <- lapply(fields, function(field) {
        name <- as.character(field$name[[1L]])
        label <- as.character(field$label[[1L]])
        control <- as.character(field$control[[1L]])
        value <- timeseries_route_config_field_value(
          route_modal_config(),
          field$path
        )
        if (is.null(value)) {
          value <- field$default
        }
        input_id <- ns(paste0("new_route_config_", name))

        input_control <- switch(
          control,
          numeric = do.call(
            numericInput,
            Filter(
              Negate(is.null),
              list(
                inputId = input_id,
                label = label,
                value = if (is.null(value)) NA else as.numeric(value[[1L]]),
                min = if (is.null(field$minimum)) {
                  NULL
                } else {
                  as.numeric(field$minimum[[1L]])
                },
                max = if (is.null(field$maximum)) {
                  NULL
                } else {
                  as.numeric(field$maximum[[1L]])
                },
                step = if (is.null(field$step)) {
                  "any"
                } else {
                  as.numeric(field$step[[1L]])
                },
                width = "100%"
              )
            )
          ),
          checkbox = checkboxInput(
            input_id,
            label,
            value = if (is.null(value)) FALSE else isTRUE(value[[1L]])
          ),
          select = selectizeInput(
            input_id,
            label,
            choices = as.character(unlist(field$choices, use.names = FALSE)),
            selected = if (is.null(value)) character() else value[[1L]],
            width = "100%"
          ),
          textInput(
            input_id,
            label,
            value = if (is.null(value)) "" else as.character(value[[1L]]),
            placeholder = if (is.null(field$placeholder)) {
              ""
            } else {
              as.character(field$placeholder[[1L]])
            },
            width = "100%"
          )
        )

        tags$div(
          class = "mb-3",
          input_control,
          tags$p(
            class = "text-muted small mb-0",
            as.character(field$help[[1L]])
          )
        )
      })

      tagList(
        tags$div(
          class = "alert alert-info",
          paste(
            "Observation timing settings belong to the transmission route,",
            "so they apply to every timeseries mapped to this route."
          )
        ),
        controls
      )
    })

    transmission_choices_for <- function(capability) {
      transmission_choices_version()
      if (is.null(capability)) {
        return(list(
          routes = data.frame(),
          setups = data.frame(),
          loggers = data.frame(),
          methods = data.frame()
        ))
      }

      location_id <- nullable_integer(input$location)
      source_fx <- if (is.null(capability)) {
        NA_character_
      } else {
        as.character(capability$source_fx[[1L]])
      }
      if (is.na(location_id) || is.na(source_fx)) {
        return(list(
          routes = data.frame(),
          setups = data.frame(),
          loggers = data.frame(),
          methods = data.frame()
        ))
      }

      timeseries_transmission_choices(
        con = session$userData$AquaCache,
        location_id = location_id,
        source_fx = source_fx
      )
    }

    transmission_choices <- reactive({
      transmission_choices_for(transmission_adapter())
    })

    secondary_transmission_choices <- reactive({
      transmission_choices_for(secondary_transmission_adapter())
    })

    transmission_mapping_input <- function(input_prefix = "") {
      timeseries_normalize_transmission_mapping(
        route_id = input[[paste0(input_prefix, "transmission_route")]],
        source_field = input[[paste0(
          input_prefix,
          "transmission_source_field"
        )]],
        value_multiplier = input[[paste0(
          input_prefix,
          "transmission_value_multiplier"
        )]],
        value_offset = input[[paste0(
          input_prefix,
          "transmission_value_offset"
        )]],
        missing_values = input[[paste0(
          input_prefix,
          "transmission_missing_values"
        )]],
        mapping_config = input[[paste0(
          input_prefix,
          "transmission_mapping_config"
        )]]
      )
    }

    current_transmission_mappings_input <- function() {
      mappings <- list()
      if (uses_transmission_mapping()) {
        mappings[[length(mappings) + 1L]] <- transmission_mapping_input()
      }
      if (secondary_uses_transmission_mapping()) {
        mappings[[length(mappings) + 1L]] <- transmission_mapping_input(
          "secondary_"
        )
      }
      if (length(mappings) > 1L) {
        route_ids <- vapply(
          mappings,
          function(x) as.integer(x$transmission_route_id),
          integer(1)
        )
        if (anyDuplicated(route_ids)) {
          stop(
            "Primary and secondary transmission sources must use different ",
            "routes."
          )
        }
      }
      mappings
    }

    same_transmission_mapping_row <- function(mapping, existing) {
      existing_missing <- tryCatch(
        as.character(jsonlite::fromJSON(existing$missing_values[[1]])),
        error = function(e) character()
      )
      input_missing <- tryCatch(
        as.character(jsonlite::fromJSON(mapping$missing_values)),
        error = function(e) character()
      )
      existing_config <- tryCatch(
        jsonlite::fromJSON(
          existing$mapping_config[[1]],
          simplifyVector = FALSE
        ),
        error = function(e) NULL
      )
      input_config <- tryCatch(
        jsonlite::fromJSON(mapping$mapping_config, simplifyVector = FALSE),
        error = function(e) NULL
      )

      same_nullable_integer(
        mapping$transmission_route_id,
        existing$transmission_route_id[[1]]
      ) &&
        identical(
          mapping$source_field,
          trimws(existing$source_field[[1]])
        ) &&
        same_nullable_numeric(
          mapping$value_multiplier,
          existing$value_multiplier[[1]]
        ) &&
        same_nullable_numeric(
          mapping$value_offset,
          existing$value_offset[[1]]
        ) &&
        identical(existing_missing, input_missing) &&
        identical(existing_config, input_config) &&
        isTRUE(existing$enabled[[1]])
    }

    same_transmission_mappings <- function(mappings, existing_rows) {
      if (is.null(existing_rows)) {
        existing_rows <- data.frame()
      }
      if (length(mappings) != nrow(existing_rows)) {
        return(FALSE)
      }
      if (!length(mappings)) {
        return(TRUE)
      }

      existing_route_ids <- as.integer(existing_rows$transmission_route_id)
      all(vapply(
        mappings,
        function(mapping) {
          row_index <- match(
            as.integer(mapping$transmission_route_id),
            existing_route_ids
          )
          !is.na(row_index) &&
            same_transmission_mapping_row(
              mapping,
              existing_rows[row_index, , drop = FALSE]
            )
        },
        logical(1)
      ))
    }

    correction_type_row <- function(correction_type) {
      if (
        is.null(moduleData$correction_types) ||
          nrow(moduleData$correction_types) == 0
      ) {
        return(data.frame())
      }

      moduleData$correction_types[
        moduleData$correction_types$correction_type == correction_type,
        ,
        drop = FALSE
      ]
    }

    correction_type_id <- function(correction_type) {
      row <- correction_type_row(correction_type)
      if (nrow(row) != 1) {
        return(NA_integer_)
      }

      as.integer(row$correction_type_id[[1]])
    }

    correction_description <- function(correction_type, fallback) {
      row <- correction_type_row(correction_type)
      if (
        nrow(row) != 1 ||
          is.na(row$description[[1]]) ||
          !nzchar(row$description[[1]])
      ) {
        return(fallback)
      }

      row$description[[1]]
    }

    default_correction_bounds <- function() {
      list(
        start_dt = as.POSIXct("1800-01-01 00:00:00", tz = "UTC"),
        end_dt = as.POSIXct("2100-01-01 00:00:00", tz = "UTC")
      )
    }

    empty_default_corrections <- function() {
      data.frame(
        correction_type = integer(0),
        correction_type_name = character(0),
        start_dt = as.POSIXct(character(0), tz = "UTC"),
        end_dt = as.POSIXct(character(0), tz = "UTC"),
        value1 = numeric(0),
        value2 = numeric(0),
        stringsAsFactors = FALSE
      )
    }

    build_default_corrections <- function() {
      bounds <- default_correction_bounds()
      corrections <- empty_default_corrections()

      if (isTRUE(input$add_trim_correction)) {
        trim_id <- correction_type_id("trim")
        trim_min <- nullable_numeric(input$trim_value_min)
        trim_max <- nullable_numeric(input$trim_value_max)

        if (is.na(trim_id)) {
          stop("Correction type 'trim' is not available in the database.")
        }
        if (is.na(trim_min)) {
          stop("Enter a lower trim bound before adding a trim correction.")
        }
        if (!is.na(trim_max) && trim_max <= trim_min) {
          stop("The upper trim bound must be greater than the lower bound.")
        }

        corrections <- rbind(
          corrections,
          data.frame(
            correction_type = trim_id,
            correction_type_name = "trim",
            start_dt = bounds$start_dt,
            end_dt = bounds$end_dt,
            value1 = trim_min,
            value2 = trim_max,
            stringsAsFactors = FALSE
          )
        )
      }

      if (isTRUE(input$add_offset_linear_correction)) {
        offset_id <- correction_type_id("offset linear")
        offset_value <- nullable_numeric(input$offset_linear_value)

        if (is.na(offset_id)) {
          stop(
            "Correction type 'offset linear' is not available in the database."
          )
        }
        if (is.na(offset_value)) {
          stop(
            "Enter an offset value before adding an offset linear correction."
          )
        }

        corrections <- rbind(
          corrections,
          data.frame(
            correction_type = offset_id,
            correction_type_name = "offset linear",
            start_dt = bounds$start_dt,
            end_dt = bounds$end_dt,
            value1 = offset_value,
            value2 = NA_real_,
            stringsAsFactors = FALSE
          )
        )
      }

      corrections
    }

    default_corrections_display <- function(corrections) {
      if (is.null(corrections) || nrow(corrections) == 0) {
        return(data.frame(
          message = "No default corrections selected.",
          stringsAsFactors = FALSE
        ))
      }

      out <- corrections
      names(out) <- c(
        "Correction type ID",
        "Correction type",
        "Start datetime",
        "End datetime",
        "Value 1",
        "Value 2"
      )
      out[["Start datetime"]] <- format(
        out[["Start datetime"]],
        "%Y-%m-%d %H:%M:%S %Z",
        tz = "UTC"
      )
      out[["End datetime"]] <- format(
        out[["End datetime"]],
        "%Y-%m-%d %H:%M:%S %Z",
        tz = "UTC"
      )
      out
    }

    existing_corrections <- reactive({
      tsid <- nullable_integer(selected_tsid())
      if (is.na(tsid)) {
        return(data.frame())
      }

      DBI::dbGetQuery(
        session$userData$AquaCache,
        paste(
          "SELECT c.correction_id, c.start_datetime AS start_dt, c.end_datetime AS end_dt,",
          "ct.priority, ct.correction_type, c.value1, c.value2,",
          "c.timestep_window, c.equation",
          "FROM continuous.corrections c",
          "LEFT JOIN continuous.correction_types ct",
          "ON ct.correction_type_id = c.correction_type",
          "WHERE c.timeseries_id = $1",
          "ORDER BY c.start_datetime, ct.priority, c.correction_id"
        ),
        params = list(tsid)
      )
    })

    output$ui <- renderUI({
      orgs <- isolate(moduleData$organizations)

      req(
        moduleData$locations,
        moduleData$parameters,
        moduleData$matrix_states,
        moduleData$media,
        moduleData$aggregation_types,
        moduleData$organizations,
        moduleData$users,
        moduleData$timeseries,
        moduleData$locations_z,
        moduleData$correction_types,
        moduleData$source_adapters,
        orgs,
        moduleData$agreements
      )
      trim_description <- correction_description(
        "trim",
        "Remove data points outside of a specified value range."
      )
      offset_description <- correction_description(
        "offset linear",
        "Apply a linear offset correction."
      )
      bounds <- default_correction_bounds()
      # Dedicated forecast series can share the attributes of their observed
      # counterpart. Offer the existing priorities and the next free number.
      priorities <- moduleData$timeseries$sensor_priority
      additional_priorities <- sort(unique(c(
        4L,
        priorities[priorities > 3L],
        max(c(3L, priorities), na.rm = TRUE) + 1L
      )))
      draft <- if (is.null(discovery_prefill)) NULL else discovery_prefill()
      if (identical(draft$token, rendered_discovery)) {
        draft <- NULL
      }
      if (!is.null(draft) && !draft$source_fx %in% moduleData$source_fx) {
        draft <- NULL
      }
      if (!is.null(draft)) {
        rendered_discovery <<- draft$token
      }
      tagList(
        YGwater:::shiny_ui_ready(
          ns("main_ready"),
          token = draft$token %||% YGwater:::shiny_ui_ready_token()
        ),
        if (!is.null(draft)) {
          tags$p(
            class = "alert alert-info",
            paste("Source selected from discovery", draft$label),
            if (isTruthy(draft$unit)) paste0(" (", draft$unit, ")"),
            tags$br(),
            "Review the location, parameter, units, and source settings before adding the timeseries."
          )
        },
        actionButton(
          ns("reload_module"),
          "Reload module data",
          icon = icon("refresh")
        ),
        radioButtons(
          ns("mode"),
          NULL,
          choices = c(
            "Add new timeseries" = "add",
            "Modify existing timeseries" = "modify"
          ),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.mode == 'modify'",
          ns = ns,
          accordion(
            id = ns("accordion1"),
            open = "timeseries_table_panel",
            accordion_panel(
              id = ns("timeseries_table_panel"),
              title = "Select timeseries to modify",
              DT::DTOutput(ns("ts_table"))
            )
          )
        ),
        conditionalPanel(
          condition = "input.mode == 'add'",
          ns = ns,
          tags$div(
            class = "alert alert-info",
            "Tip: if you add a new timeseries with a source_fx and appropriate arguments,
            data will automatically be fetched from the source when you click 'Add timeseries'.
            If you leave the source_fx blank, you can enter data manually or use other methods.
            Configure value derivation methods beside Aggregation type before saving the
            timeseries. WSC timeseries will also get historical daily mean measurements as
            well as the available realtime measurements."
          )
        ),
        fluidRow(
          column(
            width = 4,
            selectizeInput(
              ns("location"),
              "Location (add new under the 'locations' menu)",
              choices = stats::setNames(
                moduleData$locations$location_id,
                moduleData$locations$name
              ),
              selected = draft$location_id,
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = 'Select a location'),
              width = "100%"
            )
          ),
          column(
            4,
            selectizeInput(
              ns("sub_location"),
              "Sub-location (add new under the 'locations' menu)",
              choices = stats::setNames(
                moduleData$sub_locations$sub_location_id,
                moduleData$sub_locations$sub_location_name
              ),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = 'Optional'),
              width = "100%"
            )
          ),
          column(
            4,
            selectizeInput(
              ns("tz"),
              "Timezone for daily aggregation",
              choices = c(-12:14),
              selected = -7 # Default to MST (UTC-7)
            )
          ) |>
            tooltip(
              "The timezone used for calculating daily statistics. This should usually be the local timezone of the location.  Used to set the UTC times to capture a day. Note that this does not affect the timestamps of the raw data and is applied year-round (no daylight savings time adjustment)."
            )
        ),
        selectizeInput(
          ns("z"),
          "Elevation or depth, m (choose existing or type a new value)",
          choices = character(0),
          multiple = TRUE,
          options = list(
            maxItems = 1,
            placeholder = "Optional",
            create = TRUE,
            createFilter = "^-?(?:[0-9]+|[0-9]*[.][0-9]+)$",
            createOnBlur = TRUE,
            persist = FALSE,
            plugins = list("clear_button")
          ),
          width = "100%"
        ) |>
          tooltip(
            paste(
              "If the height/depth at which this timeseries is measured is",
              "important to the data interpretation (e.g., wind tower",
              "anemometer height), specify it here. Existing values for the",
              "selected location/sub-location are listed, and you can type a",
              "new number if needed."
            )
          ),

        splitLayout(
          cellWidths = c("34%", "33%", "33%"),
          selectizeInput(
            ns("parameter"),
            "Parameter",
            choices = stats::setNames(
              moduleData$parameters$parameter_id,
              moduleData$parameters$param_name
            ),
            multiple = TRUE,
            options = list(maxItems = 1, placeholder = 'Select a parameter'),
            width = "100%"
          ),
          selectizeInput(
            ns("media"),
            "Media",
            choices = stats::setNames(
              moduleData$media$media_id,
              moduleData$media$media_type
            ),
            multiple = TRUE,
            options = list(maxItems = 1, placeholder = 'Select media type'),
            width = "100%"
          ),
          conditionalPanel(
            condition = "input.mode === 'modify' || (input.location && input.location.length > 0)",
            ns = ns,
            selectizeInput(
            ns("matrix_state"),
            tagList(
              "Matrix state ",
              tooltip(
                trigger = list(
                  tags$span(
                    "Why can't I see other states?",
                    style = paste(
                      "font-weight: normal;",
                      "font-size: 85%;",
                      "margin-left: 4px;"
                    )
                  ),
                  bsicons::bs_icon("info-circle-fill")
                ),
                paste(
                  "Matrix states are only visible if units have been",
                  "specified for this parameter in these states. Go to",
                  "the Reference data -> Parameters to add units. You'll",
                  "have to reload this module afterwards."
                )
              )
            ),
            choices = stats::setNames(
              moduleData$matrix_states$matrix_state_id,
              moduleData$matrix_states$matrix_state_name
            ),
            multiple = TRUE,
            options = list(maxItems = 1, placeholder = 'Select matrix state'),
            width = "100%"
            )
          )
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          div(
            selectizeInput(
              ns("aggregation_type"),
              "Aggregation type",
              choices = stats::setNames(
                moduleData$aggregation_types$aggregation_type_id,
                moduleData$aggregation_types$aggregation_type
              ),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = 'Select aggregation type'
              ),
              width = "100%"
            ) |>
              tooltip(
                "Choose what each stored value represents: a direct reading or a period summary. Use Configure value derivation methods to define how raw readings become that value."
              ),
            uiOutput(ns("aggregation_method_button_ui"))
          ),
          textInput(
            ns("record_rate"),
            "Rough record rate (5 minutes, 1 hour, 1 day, 1 week, etc.)",
            value = "",
            width = "100%"
          ) |>
            tooltip(
              "This should be reasonably accurate for the **recent** data collection period. Specifying a record rate greater than '1 day' will result in the timeseries having no calculated historical ranges."
            )
        ),
        selectizeInput(
          ns("sensor_priority"),
          "Sensor priority",
          choices = c(
            "Primary" = 1,
            "Secondary" = 2,
            "Tertiary" = 3,
            additional_priorities
          ),
          selected = 1,
          multiple = TRUE,
          options = list(maxItems = 1, placeholder = 'Select sensor priority'),
          width = "100%"
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          selectizeInput(
            ns("default_owner"),
            "Default owner (type your own if not in list)",
            choices = stats::setNames(
              orgs$organization_id,
              orgs$name
            ),
            multiple = TRUE,
            options = list(
              maxItems = 1,
              placeholder = 'Select default owner',
              create = TRUE
            ),
            width = "100%"
          ) |>
            tooltip(
              "This is used to set the owner for uploaded data if it's not specified at upload time."
            ),
          selectizeInput(
            ns("data_sharing_agreement"),
            "Default data sharing agreement",
            choices = stats::setNames(
              moduleData$agreements$document_id,
              moduleData$agreements$name
            ),
            options = list(
              placeholder = "Optional - add the document first if needed",
              render = I(list(
                option = htmlwidgets::JS(
                  "function(item, escape) { return item.label; }"
                )
              ))
            ),
            width = "100%",
            multiple = FALSE
          ) |>
            tooltip(
              "Linking a default data sharing agreement will help us track compliance with data sharing agreements. Note that a different data sharing agreement can always be assigned when needed."
            )
        ),
        selectizeInput(
          ns("share_with"),
          "Share with groups (1 or more, or 'public_reader' to share with everyone)",
          choices = moduleData$users$role_name,
          selected = "public_reader",
          multiple = TRUE,
          width = "100%"
        ) |>
          tooltip(
            "Select the user groups that should have access to this timeseries data. 'public_reader' allows anyone with access to the system to view the data. You can select multiple groups IF public_reader is not one of them."
          ),
        accordion(
          id = ns("accordion2"),
          open = if (is.null(draft)) FALSE else "source_fx_panel",
          accordion_panel(
            id = ns("instrument_association_panel"),
            title = "Instrument association (optional)",
            uiOutput(ns("instrument_association_ui")),
            selectizeInput(
              ns("instrument_deployment"),
              paste(
                "Associate this timeseries with a currently deployed",
                "instrument"
              ),
              choices = NULL,
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Optional - select a deployed instrument",
                plugins = list("clear_button")
              ),
              width = "100%"
            ),
            actionButton(
              ns("remove_instrument_association"),
              "Remove instrument association",
              width = "100%"
            )
          ),
          accordion_panel(
            id = ns("source_fx_panel"),
            title = "Auto-download options",
            value = "source_fx_panel",
            splitLayout(
              cellWidths = c("50%", "50%"),
              verticalLayout(
                if (!is.null(moduleData$source_adapters_error)) {
                  div(
                    class = "alert alert-warning",
                    tags$strong("Auto-download options are unavailable. "),
                    "This database lists a source function that the installed AquaCache package cannot load. Basic timeseries settings remain available; ask an administrator to reconcile the source-function catalog with the installed package."
                  )
                },
                # htmlOutput to tell the user when they should use the source functions and what the arguments are
                tags$div(
                  class = "alert alert-info",
                  "The source function is used to download data using the AquaCache R package. Leave blank if entering data manually or using other methods. For more information refer to the AquaCache package documentation."
                ),
                selectizeInput(
                  ns("source_fx"),
                  "Primary source function",
                  choices = moduleData$source_fx,
                  selected = draft$source_fx,
                  multiple = TRUE,
                  options = list(
                    maxItems = 1,
                    placeholder = 'Select source function (optional)'
                  ),
                  width = "100%"
                ),
                checkboxInput(
                  ns("source_active"),
                  "Assignment active",
                  value = TRUE
                ),
                fluidRow(
                  column(
                    6,
                    checkboxInput(
                      ns("source_fetch_enabled"),
                      "Use for fetching",
                      value = TRUE
                    ),
                    numericInput(
                      ns("source_fetch_priority"),
                      "Fetch priority",
                      value = 1,
                      min = 1,
                      step = 1
                    )
                  ),
                  column(
                    6,
                    checkboxInput(
                      ns("source_sync_enabled"),
                      "Use for synchronization",
                      value = TRUE
                    ),
                    numericInput(
                      ns("source_sync_priority"),
                      "Synchronization priority",
                      value = 1,
                      min = 1,
                      step = 1
                    )
                  ),
                  tags$p(
                    class = "text-muted small",
                    "Missing download function? Download functions must be ",
                    "registered in the database's ",
                    tags$code("public.source_adapter_capabilities"),
                    " table to show up here. Developers: see AquaCache::registerSourceAdapterArguments()."
                  )
                ),
                actionButton(
                  ns("source_fx_doc"),
                  "Open function documentation"
                ),
                actionButton(
                  ns("test_primary_source"),
                  "Test primary response",
                  icon = icon("flask")
                )
              ),
              verticalLayout(
                tags$div(
                  class = "alert alert-info",
                  "Enter the catalogued source arguments below. AquaCache supplies the read-only managed arguments automatically. Transmission route and field settings, if applicable, remain separate."
                ),
                uiOutput(ns("source_fx_args_ui")),
                actionButton(
                  ns("args_example"),
                  "Show example arguments"
                )
              )
            ),
            uiOutput(ns("transmission_mapping_ui")),
            tags$hr(),
            checkboxInput(
              ns("source_secondary_enabled"),
              "Configure a secondary source adapter",
              value = FALSE
            ),
            conditionalPanel(
              condition = "input.source_secondary_enabled",
              ns = ns,
              tags$h5("Secondary source adapter"),
              splitLayout(
                cellWidths = c("50%", "50%"),
                verticalLayout(
                  selectizeInput(
                    ns("source_fx_secondary"),
                    "Secondary source function",
                    choices = moduleData$source_fx,
                    multiple = TRUE,
                    options = list(
                      maxItems = 1,
                      placeholder = "Select secondary source"
                    ),
                    width = "100%"
                  ),
                  checkboxInput(
                    ns("source_secondary_active"),
                    "Assignment active",
                    value = TRUE
                  ),
                  fluidRow(
                    column(
                      6,
                      checkboxInput(
                        ns("source_secondary_fetch_enabled"),
                        "Use for fetching",
                        value = FALSE
                      ),
                      numericInput(
                        ns("source_secondary_fetch_priority"),
                        "Fetch priority",
                        value = 2,
                        min = 1,
                        step = 1
                      )
                    ),
                    column(
                      6,
                      checkboxInput(
                        ns("source_secondary_sync_enabled"),
                        "Use for synchronization",
                        value = TRUE
                      ),
                      numericInput(
                        ns("source_secondary_sync_priority"),
                        "Synchronization priority",
                        value = 1,
                        min = 1,
                        step = 1
                      )
                    )
                  )
                ),
                verticalLayout(
                  tags$div(
                    class = "alert alert-info",
                    "Secondary arguments are stored independently from the primary adapter."
                  ),
                  uiOutput(ns("source_fx_secondary_args_ui")),
                  actionButton(
                    ns("test_secondary_source"),
                    "Test secondary response",
                    icon = icon("flask")
                  )
                )
              ),
              uiOutput(ns("secondary_transmission_mapping_ui"))
            )
          ),
          accordion_panel(
            id = ns("corrections_panel"),
            title = "Automatic corrections/filters",
            tags$p(
              class = "text-muted",
              paste(
                "Default corrections are inserted when creating a new",
                "timeseries. Existing corrections are shown when modifying",
                "a timeseries so you can avoid adding duplicates elsewhere."
              )
            ),
            conditionalPanel(
              condition = "input.mode == 'add'",
              ns = ns,
              tags$p(
                class = "text-muted small",
                paste(
                  "New default corrections use broad datetime bounds:",
                  format(bounds$start_dt, "%Y-%m-%d %H:%M:%S %Z", tz = "UTC"),
                  "to",
                  format(bounds$end_dt, "%Y-%m-%d %H:%M:%S %Z", tz = "UTC")
                )
              ),
              checkboxInput(
                ns("add_trim_correction"),
                "Add trim correction",
                value = FALSE
              ),
              conditionalPanel(
                condition = "input.add_trim_correction",
                ns = ns,
                tags$p(class = "text-muted small", trim_description),
                splitLayout(
                  cellWidths = c("50%", "50%"),
                  numericInput(
                    ns("trim_value_min"),
                    "Lower bound",
                    value = NA,
                    step = "any",
                    width = "100%"
                  ),
                  numericInput(
                    ns("trim_value_max"),
                    "Upper bound (optional)",
                    value = NA,
                    step = "any",
                    width = "100%"
                  )
                )
              ),
              checkboxInput(
                ns("add_offset_linear_correction"),
                "Add offset linear correction",
                value = FALSE
              ),
              conditionalPanel(
                condition = "input.add_offset_linear_correction",
                ns = ns,
                tags$p(class = "text-muted small", offset_description),
                numericInput(
                  ns("offset_linear_value"),
                  "Shift for linear offset",
                  value = NA,
                  step = "any",
                  width = "100%"
                )
              ),
              uiOutput(ns("default_corrections_warning")),
              DT::DTOutput(ns("default_corrections_preview"))
            ),
            conditionalPanel(
              condition = "input.mode == 'modify'",
              ns = ns,
              uiOutput(ns("existing_corrections_message")),
              DT::DTOutput(ns("existing_corrections_table"))
            )
          ),
          accordion_panel(
            id = ns("qc_rules_panel"),
            title = "Automatic QC grading",
            tags$p(
              class = "text-muted",
              paste(
                "Active QC rules run after new measurements are imported.",
                "Their argument forms and companion-series roles come from",
                "the versioned AquaCache rule catalogue."
              )
            ),
            if (!isTRUE(moduleData$qc_rules_available)) {
              tags$div(
                class = "alert alert-warning",
                "Automatic QC configuration is unavailable. Apply the QC schema patch and use the matching AquaCache package version first."
              )
            } else {
              tagList(
                fluidRow(
                  column(
                    8,
                    selectizeInput(
                      ns("qc_new_rule"),
                      "Add a grading rule",
                      choices = character(),
                      selected = character(),
                      multiple = FALSE,
                      options = list(placeholder = "Select a rule"),
                      width = "100%"
                    )
                  ),
                  column(
                    4,
                    actionButton(
                      ns("qc_add_rule_button"),
                      "Add rule",
                      icon = icon("plus"),
                      width = "100%"
                    )
                  )
                ),
                fluidRow(
                  column(
                    8,
                    uiOutput(ns("qc_remove_rule_selector_ui"))
                  ),
                  column(
                    4,
                    actionButton(
                      ns("qc_remove_rule_button"),
                      "Remove rule",
                      icon = icon("trash"),
                      width = "100%"
                    )
                  )
                ),
                uiOutput(ns("qc_rules_editor_ui")),
                conditionalPanel(
                  condition = "input.mode == 'modify'",
                  ns = ns,
                  actionButton(
                    ns("qc_preview"),
                    "Preview current grading",
                    icon = icon("eye")
                  ),
                  uiOutput(ns("qc_preview_ui"))
                )
              )
            }
          )
        ),
        textAreaInput(
          ns("note"),
          "Note (optional)",
          value = "",
          rows = 3,
          placeholder = "Any additional information about this timeseries (optional)",
          width = "100%"
        ),
        conditionalPanel(
          condition = "input.mode == 'add'",
          ns = ns,
          bslib::input_task_button(
            ns("add_timeseries"),
            label = "Add timeseries"
          )
        ),
        conditionalPanel(
          condition = "input.mode == 'modify'",
          ns = ns,
          bslib::input_task_button(
            ns("modify_timeseries"),
            label = "Modify timeseries"
          )
        )
      )
    }) # End of output$ui

    transmission_mapping_ui <- function(
      role = c("primary", "secondary")
    ) {
      role <- match.arg(role)
      secondary <- identical(role, "secondary")
      uses_mapping <- if (secondary) {
        secondary_uses_transmission_mapping()
      } else {
        uses_transmission_mapping()
      }
      if (!uses_mapping) {
        return(NULL)
      }

      input_prefix <- if (secondary) "secondary_" else ""
      capability <- if (secondary) {
        secondary_transmission_adapter()
      } else {
        transmission_adapter()
      }

      location_id <- nullable_integer(input$location)
      mapping_rows <- pending_transmission_mapping()
      selected_route <- if (secondary) {
        preferred_secondary_transmission_route_id()
      } else {
        preferred_transmission_route_id()
      }
      if (is.null(selected_route)) {
        stored_route <- source_args_transmission_route_id(
          if (secondary) {
            secondary_stored_source_args()
          } else {
            current_stored_source_args()
          }
        )
        if (!is.na(stored_route)) {
          selected_route <- stored_route
        }
      }
      mapping <- NULL
      if (!is.null(mapping_rows) && nrow(mapping_rows) > 0L) {
        row_index <- if (!is.null(selected_route)) {
          match(
            as.integer(selected_route),
            as.integer(mapping_rows$transmission_route_id)
          )
        } else if (
          secondary &&
            uses_transmission_mapping() &&
            !is.null(preferred_transmission_route_id())
        ) {
          candidates <- which(
            as.integer(mapping_rows$transmission_route_id) !=
              as.integer(preferred_transmission_route_id())
          )
          if (length(candidates)) candidates[[1L]] else NA_integer_
        } else {
          1L
        }
        if (!is.na(row_index)) {
          mapping <- mapping_rows[row_index, , drop = FALSE]
        }
      }

      if (is.null(selected_route) && !is.null(mapping)) {
        if (
          is.na(location_id) ||
            identical(
              as.integer(mapping$route_location_id[[1]]),
              location_id
            )
        ) {
          selected_route <- mapping$transmission_route_id[[1]]
        }
      }

      choices <- if (secondary) {
        secondary_transmission_choices()
      } else {
        transmission_choices()
      }
      route_values <- choices$routes$transmission_route_id
      route_labels <- choices$routes$label
      if (
        !is.null(selected_route) &&
          length(selected_route) == 1L &&
          !is.na(selected_route) &&
          !selected_route %in% route_values
      ) {
        route_values <- c(route_values, selected_route)
        route_labels <- c(
          route_labels,
          if (!is.null(mapping)) {
            paste0(
              mapping$route_label[[1]],
              " (not currently effective)"
            )
          } else {
            paste0(
              "Current route #",
              selected_route,
              " (not currently effective)"
            )
          }
        )
      }

      missing_values <- ""
      mapping_config <- "{}"
      source_field <- ""
      value_multiplier <- 1
      value_offset <- 0
      draft <- discovery_draft()
      if (
        !secondary &&
          is.null(mapping) &&
          !is.null(draft) &&
          identical(input$mode, "add") &&
          identical(location_id, draft$location_id) &&
          identical(
            as.integer(selected_route),
            draft$form_values$transmission_route_id
          ) &&
          identical(nullable_text(input$source_fx), draft$source_fx)
      ) {
        source_field <- safe_text(draft$form_values$source_field)
      }
      if (!is.null(mapping)) {
        source_field <- safe_text(mapping$source_field[[1]])
        value_multiplier <- as.numeric(mapping$value_multiplier[[1]])
        value_offset <- as.numeric(mapping$value_offset[[1]])
        mapping_config <- safe_text(mapping$mapping_config[[1]])
        parsed_missing <- tryCatch(
          jsonlite::fromJSON(mapping$missing_values[[1]]),
          error = function(e) character()
        )
        missing_values <- paste(parsed_missing, collapse = ", ")
      }

      tagList(
        tags$hr(),
        tags$h5(paste(
          if (secondary) "Secondary" else "Primary",
          "transmission route and field mapping"
        )),
        tags$div(
          class = "alert alert-info",
          paste(
            "One transmission route can feed many timeseries. This form",
            "adds only the field mapping for the current timeseries; route",
            "and provider settings remain shared."
          )
        ),
        if (is.na(location_id)) {
          tags$div(
            class = "alert alert-warning",
            "Select a location before choosing or creating a transmission route."
          )
        },
        if (
          !is.na(location_id) &&
            nrow(choices$routes) == 0L
        ) {
          tags$div(
            class = "alert alert-warning",
            paste(
              "No currently effective compatible route exists at this",
              "location. Create one below."
            )
          )
        },
        if (
          !is.null(mapping) &&
            !is.na(location_id) &&
            !identical(
              as.integer(mapping$route_location_id[[1]]),
              location_id
            )
        ) {
          tags$div(
            class = "alert alert-warning",
            paste(
              "The existing mapping belongs to another location.",
              "Select a compatible route before saving."
            )
          )
        },
        selectizeInput(
          ns(paste0(input_prefix, "transmission_route")),
          "Transmission route",
          choices = stats::setNames(route_values, route_labels),
          selected = selected_route,
          multiple = TRUE,
          options = list(
            maxItems = 1,
            placeholder = "Select a compatible route",
            plugins = list("clear_button")
          ),
          width = "100%"
        ),
        tags$div(
          class = "d-flex gap-2 flex-wrap",
          actionButton(
            ns(paste0(input_prefix, "new_transmission_route")),
            "Create transmission route",
            icon = icon("plus"),
            disabled = is.na(location_id)
          ),
          actionButton(
            ns(paste0(input_prefix, "edit_transmission_route")),
            "Edit selected route",
            icon = icon("pencil")
          ) |>
            tooltip(
              paste(
                "Transmission routes are shared. Editing one changes parser",
                "and timing settings for every mapped timeseries."
              )
            )
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          textInput(
            ns(paste0(input_prefix, "transmission_source_field")),
            adapter_ui_default(
              "source_field_label",
              "Provider field",
              capability = capability
            ),
            value = source_field,
            placeholder = "Exact payload field name",
            width = "100%"
          ),
          textInput(
            ns(paste0(input_prefix, "transmission_missing_values")),
            "Missing-value codes",
            value = missing_values,
            placeholder = "-9999, MISSING",
            width = "100%"
          )
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          numericInput(
            ns(paste0(input_prefix, "transmission_value_multiplier")),
            "Value multiplier",
            value = value_multiplier,
            step = "any",
            width = "100%"
          ),
          numericInput(
            ns(paste0(input_prefix, "transmission_value_offset")),
            "Value offset",
            value = value_offset,
            step = "any",
            width = "100%"
          )
        ),
        textAreaInput(
          ns(paste0(input_prefix, "transmission_mapping_config")),
          "Advanced mapping configuration (JSON object)",
          value = mapping_config,
          rows = 3,
          width = "100%"
        )
      )
    }

    output$transmission_mapping_ui <- renderUI({
      transmission_mapping_ui("primary")
    })

    output$secondary_transmission_mapping_ui <- renderUI({
      transmission_mapping_ui("secondary")
    })

    observeEvent(
      list(input$location, input$source_fx),
      {
        preferred_transmission_route_id(NULL)
        if (identical(input$mode, "add")) {
          pending_transmission_mapping(NULL)
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      list(
        input$location,
        input$source_secondary_enabled,
        input$source_fx_secondary
      ),
      {
        preferred_secondary_transmission_route_id(NULL)
        if (identical(input$mode, "add")) {
          pending_transmission_mapping(NULL)
        }
      },
      ignoreInit = TRUE
    )

    show_transmission_route_modal <- function(
      role = c("primary", "secondary"),
      route_id = NULL
    ) {
      role <- match.arg(role)
      secondary <- identical(role, "secondary")
      capability <- if (secondary) {
        secondary_transmission_adapter()
      } else {
        transmission_adapter()
      }
      req(!is.null(capability))
      route_creation_target(role)
      choices <- if (secondary) {
        secondary_transmission_choices()
      } else {
        transmission_choices()
      }
      location_id <- nullable_integer(input$location)
      req(!is.na(location_id))
      route_id <- nullable_integer(route_id)
      editing <- !is.na(route_id)
      route <- NULL
      if (editing) {
        route_index <- match(
          route_id,
          as.integer(choices$routes$transmission_route_id)
        )
        if (is.na(route_index)) {
          showNotification(
            "The selected route is not currently available at this location.",
            type = "error",
            duration = 8
          )
          return(invisible(NULL))
        }
        route <- choices$routes[route_index, , drop = FALSE]
      }
      route_edit_id(if (editing) route_id else NULL)
      route_modal_config(
        if (editing) safe_text(route$route_config[[1L]]) else "{}"
      )

      setup_choices <- c(
        "Create a new transmission setup" = "__new__",
        stats::setNames(
          choices$setups$transmission_setup_id,
          choices$setups$label
        )
      )
      logger_choices <- c(
        "No deployed logger recorded" = "",
        stats::setNames(
          choices$loggers$metadata_id,
          choices$loggers$label
        )
      )
      method_choices <- stats::setNames(
        choices$methods$transmission_method_id,
        choices$methods$method_name
      )
      setup_start <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")

      showModal(modalDialog(
        title = if (editing) {
          "Edit transmission route"
        } else {
          "Create transmission route"
        },
        size = "xl",
        easyClose = FALSE,
        if (editing) {
          tags$div(
            class = "alert alert-warning",
            paste(
              "This route is shared. Saving changes updates parsing and timing",
              "for every timeseries that uses it; it does not affect only the",
              "timeseries currently being modified."
            )
          )
        } else {
          tagList(
            selectizeInput(
              ns("new_route_setup"),
              "Transmission setup",
              choices = setup_choices,
              selected = if (nrow(choices$setups) > 0L) {
                choices$setups$transmission_setup_id[[1]]
              } else {
                "__new__"
              },
              width = "100%"
            ),
            conditionalPanel(
              condition = "input.new_route_setup == '__new__'",
              ns = ns,
              tags$div(
                class = "alert alert-info",
                paste(
                  "A setup identifies the location, provider, platform, and",
                  "optional logger. A route describes one message format and",
                  "delivery schedule from that setup."
                )
              ),
              splitLayout(
                cellWidths = c("50%", "50%"),
                selectizeInput(
                  ns("new_route_logger"),
                  "Deployed logger (optional)",
                  choices = logger_choices,
                  selected = "",
                  multiple = TRUE,
                  options = list(
                    maxItems = 1,
                    placeholder = "Optional: select a logger"
                  ),
                  width = "100%"
                ) |>
                  tooltip(
                    "Optional logger deployment that originates this transmission. The route remains attached to the selected location when no logger is recorded."
                  ),
                selectizeInput(
                  ns("new_route_method"),
                  "Transmission method",
                  choices = method_choices,
                  multiple = TRUE,
                  options = list(
                    maxItems = 1,
                    placeholder = "Select a method"
                  ),
                  width = "100%"
                )
              ),
              splitLayout(
                cellWidths = c("50%", "50%"),
                textInput(
                  ns("new_route_provider"),
                  "Provider",
                  value = adapter_ui_default(
                    "provider_name",
                    "",
                    capability = capability
                  )
                ),
                textInput(
                  ns("new_route_platform"),
                  "Platform identifier",
                  value = "",
                  placeholder = "DCP address, IMEI, terminal ID, etc."
                ) |>
                  tooltip(
                    "Transmission platform identifier. For GOES DCS, enter the eight-character DCP address."
                  )
              ),
              textInput(
                ns("new_route_setup_start"),
                "Setup start datetime (UTC)",
                value = setup_start,
                placeholder = "YYYY-MM-DD HH:MM:SS"
              ),
              textAreaInput(
                ns("new_route_transmission_config"),
                "Advanced setup configuration (JSON object)",
                value = "{}",
                rows = 2
              ) |>
                tooltip(
                  "Provider-wide JSON settings shared by every route in this transmission setup. Usually left as {} for GOES."
                )
            )
          )
        },
        tags$hr(),
        tags$div(
          class = "alert alert-info",
          paste(
            "Choose the message format used in the received payload, not the",
            "file extension. For downloadNESDIS, common values are SHEF, BLM,",
            "and comma-delimited. Delivery schedule fields describe when the",
            "provider sends messages; they do not necessarily identify when",
            "the measurements were observed. Format-specific observation-time",
            "settings appear below when they are needed."
          )
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          textInput(
            ns("new_route_name"),
            "Route name",
            value = if (editing) {
              safe_text(route$route_name[[1L]])
            } else {
              paste(
                if (secondary) "Secondary" else "Primary",
                "transmission route"
              )
            }
          ),
          textInput(
            ns("new_route_endpoint"),
            "Endpoint or route identifier",
            value = if (editing) {
              safe_text(route$endpoint_identifier[[1L]])
            } else {
              ""
            }
          )
        ),
        splitLayout(
          cellWidths = c("50%", "50%"),
          textInput(
            ns("new_route_message_format"),
            "Message format",
            value = if (editing) {
              safe_text(route$message_format[[1L]])
            } else {
              ""
            },
            placeholder = "For example: SHEF, BLM, or comma-delimited"
          ) |>
            tooltip(
              paste(
                "This selects the payload parser. Use the provider's message",
                "format or inspect a raw message; do not infer it from the",
                "download function name."
              )
            ),
          textInput(
            ns("new_route_schedule_reference"),
            "Schedule reference time (UTC, if known)",
            value = if (editing) {
              safe_text(route$schedule_reference_time_utc[[1L]])
            } else {
              ""
            },
            placeholder = "HH:MM:SS (optional)"
          ) |>
            tooltip(
              paste(
                "Scheduled UTC delivery time for this route. This describes",
                "the transmission schedule and is not automatically used as",
                "the observation timestamp."
              )
            )
        ),
        splitLayout(
          cellWidths = c("34%", "33%", "33%"),
          numericInput(
            ns("new_route_interval"),
            "Transmit interval, seconds",
            value = if (editing) {
              route$transmit_interval_seconds[[1L]]
            } else {
              NA
            },
            min = 1
          ) |>
            tooltip(
              paste(
                "Expected time between transmissions. For an hourly GOES",
                "message enter 3600. This may differ from the interval between",
                "measurements contained in each message."
              )
            ),
          numericInput(
            ns("new_route_window"),
            "Transmit window, seconds (if known)",
            value = if (editing) {
              route$transmit_window_seconds[[1L]]
            } else {
              NA
            },
            min = 0
          ),
          numericInput(
            ns("new_route_payload_size"),
            "Payload size, bytes (if known)",
            value = if (editing) route$payload_size_bytes[[1L]] else NA,
            min = 1
          )
        ),
        uiOutput(ns("new_route_config_fields")),
        textAreaInput(
          ns("new_route_config"),
          "Advanced route configuration (JSON object)",
          value = route_modal_config(),
          rows = 3,
          width = "100%"
        ) |>
          tooltip(
            paste(
              "Additional route-specific parser and retrieval settings.",
              "Use the labelled fields above for catalogued settings; this",
              "JSON box is for settings not yet represented by the form.",
              "SHEF normally uses {}; max_days defaults to 14."
            )
          ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            ns("save_transmission_route"),
            if (editing) "Save route" else "Create route",
            class = "btn-primary"
          )
        )
      ))
    }

    observeEvent(input$new_transmission_route, {
      show_transmission_route_modal("primary")
    })

    observeEvent(input$secondary_new_transmission_route, {
      show_transmission_route_modal("secondary")
    })

    observeEvent(input$edit_transmission_route, {
      route_id <- nullable_integer(input$transmission_route)
      if (is.na(route_id)) {
        showNotification(
          "Select a primary transmission route to edit.",
          type = "warning"
        )
        return()
      }
      show_transmission_route_modal("primary", route_id)
    })

    observeEvent(input$secondary_edit_transmission_route, {
      route_id <- nullable_integer(input$secondary_transmission_route)
      if (is.na(route_id)) {
        showNotification(
          "Select a secondary transmission route to edit.",
          type = "warning"
        )
        return()
      }
      show_transmission_route_modal("secondary", route_id)
    })

    observeEvent(input$save_transmission_route, {
      route_id <- tryCatch(
        {
          capability <- route_modal_capability()
          if (
            is.null(route_edit_id()) &&
              identical(input$new_route_setup, "__new__") &&
              !is.null(capability) &&
              identical(
                capability$parallel_group_strategy[[1]],
                "transmission_platform"
              ) &&
              is.na(nullable_text(input$new_route_platform))
          ) {
            stop("Enter the provider platform identifier for this setup.")
          }

          visible_fields <- timeseries_route_config_fields(
            capability,
            input$new_route_message_format
          )
          all_fields <- timeseries_route_config_fields(capability)
          visible_names <- vapply(
            visible_fields,
            function(field) as.character(field$name[[1L]]),
            character(1)
          )
          field_values <- stats::setNames(
            lapply(all_fields, function(field) {
              name <- as.character(field$name[[1L]])
              if (!name %in% visible_names) {
                return(NULL)
              }
              input[[paste0("new_route_config_", name)]]
            }),
            vapply(
              all_fields,
              function(field) as.character(field$name[[1L]]),
              character(1)
            )
          )
          route_config <- timeseries_route_config_with_ui_fields(
            safe_text(input$new_route_config),
            all_fields,
            field_values
          )

          timeseries_save_transmission_route(
            con = session$userData$AquaCache,
            location_id = nullable_integer(input$location),
            setup_id = if (!is.null(route_edit_id())) {
              NA_integer_
            } else if (identical(input$new_route_setup, "__new__")) {
              NA_integer_
            } else {
              nullable_integer(input$new_route_setup)
            },
            logger_metadata_id = nullable_integer(input$new_route_logger),
            transmission_method_id = nullable_integer(input$new_route_method),
            provider_name = safe_text(input$new_route_provider),
            platform_identifier = safe_text(input$new_route_platform),
            setup_start_datetime = safe_text(input$new_route_setup_start),
            transmission_config = safe_text(
              input$new_route_transmission_config
            ),
            route_name = safe_text(input$new_route_name),
            endpoint_identifier = safe_text(input$new_route_endpoint),
            message_format = safe_text(input$new_route_message_format),
            schedule_reference_time_utc = safe_text(
              input$new_route_schedule_reference
            ),
            transmit_interval_seconds = input$new_route_interval,
            transmit_window_seconds = input$new_route_window,
            payload_size_bytes = input$new_route_payload_size,
            route_config = route_config,
            route_id = route_edit_id()
          )
        },
        error = function(e) {
          showNotification(
            conditionMessage(e),
            type = "error",
            duration = 10
          )
          NA_integer_
        }
      )
      if (is.na(route_id)) {
        return()
      }

      target <- route_creation_target()
      if (identical(target, "secondary")) {
        preferred_secondary_transmission_route_id(route_id)
      } else {
        preferred_transmission_route_id(route_id)
      }
      transmission_choices_version(transmission_choices_version() + 1L)
      removeModal()
      session$onFlushed(
        function() {
          updateSelectizeInput(
            session,
            if (identical(target, "secondary")) {
              "secondary_transmission_route"
            } else {
              "transmission_route"
            },
            selected = route_id
          )
        },
        once = TRUE
      )
      showNotification(
        paste(
          "Transmission route",
          route_id,
          if (is.null(route_edit_id())) "created." else "updated."
        ),
        type = "message"
      )
      route_edit_id(NULL)
      route_modal_config("{}")
    })

    output$default_corrections_warning <- renderUI({
      tryCatch(
        {
          build_default_corrections()
          NULL
        },
        error = function(e) {
          tags$div(
            class = "text-danger small mb-2",
            conditionMessage(e)
          )
        }
      )
    })

    output$default_corrections_preview <- DT::renderDT({
      corrections <- tryCatch(
        build_default_corrections(),
        error = function(e) empty_default_corrections()
      )

      DT::datatable(
        default_corrections_display(corrections),
        rownames = FALSE,
        selection = "none",
        options = list(
          dom = "t",
          paging = FALSE,
          searching = FALSE,
          info = FALSE,
          scrollX = TRUE
        )
      )
    })

    output$existing_corrections_message <- renderUI({
      if (!identical(input$mode, "modify")) {
        return(NULL)
      }
      if (is.na(nullable_integer(selected_tsid()))) {
        return(tags$p(
          class = "text-muted small",
          "Select a timeseries to see its existing corrections."
        ))
      }
      if (nrow(existing_corrections()) == 0) {
        return(tags$p(
          class = "text-muted small",
          "No existing corrections for this timeseries."
        ))
      }

      tags$p(
        class = "text-muted small",
        paste(nrow(existing_corrections()), "existing correction(s).")
      )
    })

    output$existing_corrections_table <- DT::renderDT({
      corrections <- existing_corrections()
      hide_first_column <- TRUE
      if (nrow(corrections) == 0) {
        corrections <- data.frame(
          message = "No existing corrections to display.",
          stringsAsFactors = FALSE
        )
        hide_first_column <- FALSE
      } else {
        keep <- colSums(is.na(corrections)) < nrow(corrections)
        corrections <- corrections[, keep, drop = FALSE]
      }

      DT::datatable(
        corrections,
        rownames = FALSE,
        selection = "none",
        options = list(
          columnDefs = if (hide_first_column) {
            list(list(targets = 0, visible = FALSE))
          } else {
            list()
          },
          pageLength = 5,
          lengthChange = FALSE,
          scrollX = TRUE
        )
      )
    })

    # Render the timeseries table for modification
    output$ts_table <- DT::renderDT({
      # Convert some data types to factors for better filtering in DT
      df <- moduleData$timeseries_display
      df$location_name <- as.factor(df$location_name)
      df$record_rate <- as.factor(df$record_rate)
      df$media <- as.factor(df$media)
      df$matrix_state <- as.factor(df$matrix_state)
      df$units <- as.factor(df$units)
      df$aggregation_type <- as.factor(df$aggregation_type)
      df$parameter <- as.factor(df$parameter)
      df$owner <- as.factor(df$owner)
      df$sensor_priority <- as.factor(df$sensor_priority)
      df$time_zone <- as.factor(df$time_zone)
      df$z_id <- NULL # remove z_id as it's not useful to the user

      column_labels <- c(
        timeseries_id = "Timeseries ID",
        location_name = "Location",
        sub_location_name = "Sub-location",
        time_zone = "Daily calculation time zone",
        parameter = "Parameter",
        units = "Units",
        matrix_state = "Matrix",
        media = "Medium",
        aggregation_type = "Aggregation type",
        depth_height_m = "Depth/height (m)",
        sensor_priority = "Sensor priority",
        owner = "Owner",
        record_rate = "Recording interval"
      )
      labels <- unname(column_labels[names(df)])
      missing_labels <- is.na(labels)
      if (any(missing_labels)) {
        labels[missing_labels] <- tools::toTitleCase(gsub(
          "_",
          " ",
          names(df)[missing_labels],
          fixed = TRUE
        ))
      }
      names(df) <- labels

      DT::datatable(
        df,
        selection = "single",
        options = list(
          columnDefs = list(list(targets = 0, visible = FALSE)), # hide the id column
          scrollX = TRUE,
          initComplete = htmlwidgets::JS(
            "function(settings, json) {",
            "$(this.api().table().header()).css({",
            "  'background-color': '#079',",
            "  'color': '#fff',",
            "  'font-size': '90%',",
            "});",
            "$(this.api().table().body()).css({",
            "  'font-size': '80%',",
            "});",
            "}"
          )
        ),
        filter = 'top',
        rownames = FALSE
      )
    }) |>
      bindEvent(moduleData$timeseries_display)

    output$instrument_association_ui <- renderUI({
      available <- available_instrument_deployments()
      current_assoc <- current_timeseries_association()
      z_value <- current_z_value()
      z_has_input <- current_z_has_input()
      current_tsid <- current_timeseries_id_for_association()

      tagList(
        div(
          class = "alert alert-info",
          tags$p(
            paste(
              "This list only includes instruments that are currently deployed",
              "at the same location, sub-location, and elevation/depth."
            )
          ),
          tags$p(
            paste(
              "For new deployments, re-deployments, or changing instrument",
              "timeseries associations outside this form, use",
              "Equipment -> Deploy/recover instruments."
            )
          ),
          tags$p(
            paste(
              "If a deployment already has connection-signal metadata, manage",
              "the timeseries link in",
              "Acquisition / telemetry -> Connection signals."
            )
          )
        ),
        if (identical(input$mode, "modify") && is.na(current_tsid)) {
          div(
            class = "alert alert-warning",
            "Select a timeseries to modify before changing its instrument association."
          )
        },
        if (
          identical(input$mode, "modify") &&
            !is.na(current_tsid) &&
            nrow(current_assoc) > 0
        ) {
          div(
            class = "alert alert-primary",
            tags$strong("Current deployed association"),
            tags$br(),
            sprintf(
              "%s | %s | %s | %s",
              current_assoc$serial_no[[1]],
              safe_text(current_assoc$make[[1]]),
              safe_text(current_assoc$model[[1]]),
              safe_text(current_assoc$instrument_type[[1]])
            ),
            tags$br(),
            paste("Deployment metadata_id:", current_assoc$metadata_id[[1]]),
            if (
              row_has_timeseries(
                current_assoc,
                current_tsid,
                "signal_timeseries_ids"
              )
            ) {
              tagList(
                tags$br(),
                tags$em(
                  paste(
                    "This association is managed through signal-level",
                    "connection metadata."
                  )
                )
              )
            }
          )
        } else if (identical(input$mode, "modify") && !is.na(current_tsid)) {
          div(
            class = "alert alert-secondary",
            "No deployed instruments associated with this timeseries."
          )
        },
        if (is.na(nullable_integer(input$location))) {
          div(
            class = "alert alert-warning",
            "Select a location to load eligible deployed instruments."
          )
        } else if (z_has_input && is.na(z_value)) {
          div(
            class = "alert alert-warning",
            "Elevation/depth must be a number."
          )
        } else if (nrow(available) == 0) {
          div(
            class = "alert alert-warning",
            paste(
              "No currently deployed instruments match the current location, sub-location, and",
              "elevation/depth."
            )
          )
        } else {
          div(
            class = "alert alert-success",
            paste(
              nrow(available),
              "eligible deployed instrument(s) match the current location,",
              "sub-location, and elevation/depth."
            )
          )
        }
      )
    })

    observe({
      req(input$main_ready)
      available <- available_instrument_deployments()
      current_tsid <- current_timeseries_id_for_association()
      current_input <- if (is.null(input$instrument_deployment)) {
        character(0)
      } else {
        as.character(input$instrument_deployment)
      }
      choices <- build_instrument_association_choices(available, current_tsid)
      choice_values <- unname(as.character(available$metadata_id))

      preferred <- character(0)
      current_assoc <- current_timeseries_association()
      if (nrow(current_assoc) > 0) {
        preferred <- as.character(current_assoc$metadata_id[[1]])
      }

      selected <- if (
        length(current_input) &&
          current_input[[1]] %in% choice_values
      ) {
        current_input[[1]]
      } else if (isTRUE(instrument_association_cleared())) {
        character(0)
      } else if (
        length(preferred) &&
          preferred[[1]] %in% choice_values
      ) {
        preferred[[1]]
      } else {
        character(0)
      }

      updateSelectizeInput(
        session,
        "instrument_deployment",
        choices = choices,
        selected = selected
      )
    })

    observeEvent(
      input$instrument_deployment,
      {
        if (length(input$instrument_deployment)) {
          instrument_association_cleared(FALSE)
        } else {
          instrument_association_cleared(TRUE)
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$remove_instrument_association,
      {
        instrument_association_cleared(TRUE)
        updateSelectizeInput(
          session,
          "instrument_deployment",
          selected = character(0)
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      selected_tsid(),
      {
        instrument_association_cleared(FALSE)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$mode,
      {
        instrument_association_cleared(FALSE)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$reload_module,
      {
        instrument_association_cleared(FALSE)
        getModuleData()
        selected_tsid(NULL)
        # Clear table row selection
        DT::dataTableProxy("ts_table") |>
          DT::selectRows(NULL)
        updateSelectizeInput(
          session,
          "location",
          choices = stats::setNames(
            moduleData$locations$location_id,
            moduleData$locations$name
          )
        )
        updateSelectizeInput(
          session,
          "parameter",
          choices = stats::setNames(
            moduleData$parameters$parameter_id,
            moduleData$parameters$param_name
          )
        )
        updateSelectizeInput(
          session,
          "media",
          choices = stats::setNames(
            moduleData$media$media_id,
            moduleData$media$media_type
          )
        )
        update_matrix_state_selectize(selected = NA_integer_)
        updateSelectizeInput(
          session,
          "aggregation_type",
          choices = stats::setNames(
            moduleData$aggregation_types$aggregation_type_id,
            moduleData$aggregation_types$aggregation_type
          )
        )
        updateTextInput(session, "record_rate", value = "")
        updateSelectizeInput(
          session,
          "default_owner",
          choices = stats::setNames(
            moduleData$organizations$organization_id,
            moduleData$organizations$name
          )
        )
        updateSelectizeInput(
          session,
          "data_sharing_agreement",
          selected = character(0)
        )
        updateSelectizeInput(
          session,
          "share_with",
          choices = moduleData$users$role_name
        )
        updateSelectizeInput(
          session,
          "source_fx",
          choices = moduleData$source_fx
        )
        showNotification("Module reloaded", type = "message")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      list(input$location, input$sub_location, moduleData$locations_z),
      {
        update_z_selectize()
      }
    )

    # observe the location and limit the sub-locations based on those already existing
    observeEvent(
      input$location,
      {
        possibilities <- moduleData$sub_locations[
          moduleData$sub_locations$location_id == input$location,
        ]
        updateSelectizeInput(
          session,
          "sub_location",
          choices = stats::setNames(
            possibilities$sub_location_id,
            possibilities$sub_location_name
          )
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(list(input$location, input$mode), {
      req(identical(input$mode, "add"), moduleData$locations)
      suggested <- location_medium(moduleData$locations, input$location)
      updateSelectizeInput(session, "media",
        selected = if (is.na(suggested)) character() else as.character(suggested))
    })
    observeEvent(input$media, {
      req(identical(input$mode, "add"), moduleData$media)
      state <- medium_matrix(moduleData$media, input$media)
      if (!is.na(state)) {
        update_matrix_state_selectize(selected = resolve_matrix_state_selection(
          current_matrix_state_id = state
        ))
      }
    }, priority = -1)
    observe({
      req(
        moduleData$parameters,
        moduleData$media,
        moduleData$matrix_states
      )

      selected_state <- resolve_matrix_state_selection(
        parameter_id = nullable_integer(input$parameter),
        media_id = nullable_integer(input$media),
        current_matrix_state_id = nullable_integer(input$matrix_state)
      )
      update_matrix_state_selectize(
        selected = selected_state,
        parameter_id = nullable_integer(input$parameter)
      )
    })

    # Make sure share_with is either public_reader or other groups, not both
    observeEvent(
      input$share_with,
      {
        if (
          length(input$share_with) > 1 & 'public_reader' %in% input$share_with
        ) {
          showModal(modalDialog(
            "If public_reader is selected it must be the only group selected.",
            easyClose = TRUE
          ))
          updateSelectizeInput(
            session,
            "share_with",
            selected = "public_reader"
          )
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    show_source_test_modal <- function(role = c("primary", "secondary")) {
      role <- match.arg(role)
      if (identical(source_test_task$status(), "running")) {
        showNotification(
          "A source test is already underway. Wait for it to finish.",
          type = "warning",
          duration = 8
        )
        return(invisible(NULL))
      }
      secondary <- identical(role, "secondary")
      source_fx <- nullable_text(
        if (secondary) {
          input$source_fx_secondary
        } else {
          input$source_fx
        }
      )
      if (is.na(source_fx)) {
        showNotification(
          paste("Select a", role, "source function to test."),
          type = "warning",
          duration = 8
        )
        return(invisible(NULL))
      }

      capability <- if (secondary) {
        secondary_adapter_capability()
      } else {
        current_adapter_capability()
      }
      credential_arguments <- source_adapter_credential_arguments(capability)

      source_test_role(role)
      source_test_run_id(source_test_run_id() + 1L)
      source_test_state(list(status = "ready"))
      end_datetime <- as.POSIXct(Sys.time(), tz = "UTC")
      start_datetime <- end_datetime - 24 * 60 * 60
      showModal(modalDialog(
        title = paste("Test", role, "source response"),
        size = "xl",
        easyClose = TRUE,
        tags$div(
          class = "alert alert-info",
          paste(
            "This calls",
            source_fx,
            "with the source arguments currently shown in the form. The",
            "assignment's active setting and fetch priority are ignored, and",
            "the test does not save returned measurements or import history."
          )
        ),
        if (length(credential_arguments)) {
          tagList(
            source_adapter_credentials_ui(
              ns,
              "source_test_",
              credential_arguments
            ),
            tags$p(
              class = "text-muted",
              "Credentials entered here are used for this test only."
            )
          )
        },
        splitLayout(
          cellWidths = c("50%", "50%"),
          shinyWidgets::airDatepickerInput(
            ns("source_test_start"),
            "Start datetime (UTC)",
            value = start_datetime,
            range = FALSE,
            multiple = FALSE,
            timepicker = TRUE,
            update_on = "change",
            tz = "UTC",
            timepickerOpts = shinyWidgets::timepickerOptions(
              minutesStep = 1,
              timeFormat = "HH:mm"
            )
          ),
          shinyWidgets::airDatepickerInput(
            ns("source_test_end"),
            "End datetime (UTC)",
            value = end_datetime,
            range = FALSE,
            multiple = FALSE,
            timepicker = TRUE,
            update_on = "change",
            tz = "UTC",
            timepickerOpts = shinyWidgets::timepickerOptions(
              minutesStep = 1,
              timeFormat = "HH:mm"
            )
          )
        ),
        uiOutput(ns("source_test_result_ui")),
        footer = tagList(
          modalButton("Close"),
          bslib::input_task_button(
            ns("run_source_test"),
            "Run test",
            icon = icon("play"),
            label_busy = "Testing..."
          )
        )
      ))
    }

    observeEvent(input$test_primary_source, {
      show_source_test_modal("primary")
    })

    observeEvent(input$test_secondary_source, {
      show_source_test_modal("secondary")
    })

    output$source_test_result_ui <- renderUI({
      state <- source_test_state()
      if (identical(state$status, "ready")) {
        return(tags$p(
          class = "text-muted",
          "Choose a UTC window and click Run test."
        ))
      }
      if (identical(state$status, "running")) {
        return(tags$div(
          class = "alert alert-secondary",
          icon("spinner", class = "fa-spin"),
          paste("Testing", state$source_fx, "...")
        ))
      }
      if (identical(state$status, "error")) {
        return(tagList(
          tags$div(
            class = "alert alert-danger",
            tags$strong("Source test failed.")
          ),
          tags$pre(
            style = "max-height: 50vh; overflow: auto; white-space: pre-wrap;",
            state$message
          )
        ))
      }

      tagList(
        tags$div(
          class = "alert alert-success",
          paste(
            state$source_fx,
            "completed for",
            format(state$start_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
            "to",
            format(state$end_datetime, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
          )
        ),
        if (length(state$warnings)) {
          tags$div(
            class = "alert alert-warning",
            tags$strong("Warnings:"),
            tags$ul(lapply(unique(state$warnings), tags$li))
          )
        },
        tags$pre(
          style = "max-height: 55vh; overflow: auto; white-space: pre;",
          state$output
        )
      )
    })

    source_test_worker_env <- new.env(parent = asNamespace("YGwater"))
    source_test_worker_env$source_adapter_decode_args <-
      source_adapter_decode_args
    environment(source_test_worker_env$source_adapter_decode_args) <-
      source_test_worker_env
    source_test_worker_env$source_adapter_test <- source_adapter_test
    environment(source_test_worker_env$source_adapter_test) <-
      source_test_worker_env
    source_test_worker_env$source_adapter_test_result_text <-
      source_adapter_test_result_text
    environment(source_test_worker_env$source_adapter_test_result_text) <-
      source_test_worker_env

    source_test_task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          tryCatch(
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
              test_warnings <- character()
              result <- withCallingHandlers(
                source_test_worker_env$source_adapter_test(
                  source_fx = request$source_fx,
                  source_fx_args = request$source_fx_args,
                  start_datetime = request$start_datetime,
                  end_datetime = request$end_datetime,
                  con = con,
                  temporary_args = request$temporary_args
                ),
                warning = function(warning) {
                  if (!length(request$temporary_args)) {
                    test_warnings <<- c(
                      test_warnings,
                      conditionMessage(warning)
                    )
                  }
                  invokeRestart("muffleWarning")
                }
              )
              list(
                ok = TRUE,
                run_id = request$run_id,
                source_fx = request$source_fx,
                start_datetime = request$start_datetime,
                end_datetime = request$end_datetime,
                output = source_test_worker_env$source_adapter_test_result_text(
                  result
                ),
                warnings = test_warnings
              )
            },
            error = function(error) {
              list(
                ok = FALSE,
                run_id = request$run_id,
                message = if (length(request$temporary_args)) {
                  "The source test failed. Check the source settings, credentials, and selected dates."
                } else {
                  conditionMessage(error)
                }
              )
            }
          )
        },
        request = request,
        source_test_worker_env = source_test_worker_env,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("run_source_test")

    observe({
      role <- source_test_role()
      secondary <- identical(role, "secondary")
      run_id <- source_test_run_id() + 1L
      source_test_run_id(run_id)
      test_request <- tryCatch(
        {
          capability <- if (secondary) {
            secondary_adapter_capability()
          } else {
            current_adapter_capability()
          }
          if (is.null(capability)) {
            stop(
              "The selected source function is not available in the registry."
            )
          }
          source_fx <- nullable_text(
            if (secondary) {
              input$source_fx_secondary
            } else {
              input$source_fx
            }
          )
          source_fx_args <- if (secondary) {
            collect_secondary_source_fx_args()
          } else {
            collect_source_fx_args()
          }
          if (isTRUE(capability$requires_transmission_mapping[[1L]])) {
            source_fx_args <- timeseries_source_args_with_transmission_route(
              source_fx_args,
              if (secondary) {
                input$secondary_transmission_route
              } else {
                input$transmission_route
              }
            )
          }
          start_datetime <- timeseries_parse_utc_datetime(
            input$source_test_start,
            "Start datetime"
          )
          end_datetime <- timeseries_parse_utc_datetime(
            input$source_test_end,
            "End datetime"
          )
          if (start_datetime >= end_datetime) {
            stop("Start datetime must precede end datetime.")
          }
          task_config <- session$userData$config[c(
            "dbName",
            "dbHost",
            "dbPort",
            "dbUser",
            "dbPass"
          )]
          temporary_args <- source_adapter_temporary_credentials(
            input,
            "source_test_",
            source_adapter_credential_arguments(capability)
          )
          list(
            run_id = run_id,
            config = task_config,
            source_fx = source_fx,
            source_fx_args = source_fx_args,
            temporary_args = temporary_args,
            start_datetime = start_datetime,
            end_datetime = end_datetime
          )
        },
        error = function(error) {
          source_test_state(list(
            status = "error",
            message = conditionMessage(error)
          ))
          NULL
        }
      )
      if (is.null(test_request)) {
        return()
      }
      if (length(test_request$temporary_args)) {
        updateCheckboxInput(session, "source_test_enabled", value = FALSE)
        updateTextInput(session, "source_test_username", value = "")
        updateTextInput(session, "source_test_password", value = "")
      }

      source_test_state(list(
        status = "running",
        source_fx = test_request$source_fx,
        start_datetime = test_request$start_datetime,
        end_datetime = test_request$end_datetime
      ))
      source_test_task$invoke(test_request)
    }) |>
      bindEvent(input$run_source_test, ignoreInit = TRUE)

    observe({
      result <- source_test_task$result()
      if (!identical(result$run_id, source_test_run_id())) {
        return()
      }
      if (!isTRUE(result$ok)) {
        source_test_state(list(
          status = "error",
          message = result$message
        ))
        return()
      }
      source_test_state(c(
        list(status = "success"),
        result[c(
          "source_fx",
          "start_datetime",
          "end_datetime",
          "output",
          "warnings"
        )]
      ))
    }) |>
      bindEvent(source_test_task$result())

    # Show the user a modal with example arguments for the selected source function
    observeEvent(input$args_example, {
      if (is.null(input$source_fx) || input$source_fx == "") {
        showModal(modalDialog(
          "Select a source function to view example arguments.",
          easyClose = TRUE
        ))
        return()
      }
      ex_args <- moduleData$timeseries[
        moduleData$timeseries$source_fx == input$source_fx,
        "source_fx_args"
      ]
      ex_args <- ex_args[!is.na(ex_args)][1:10]
      ex_args <- ex_args[nzchar(ex_args)]
      # strip the [], {}, and "" from the json strings
      ex_args <- gsub("\\[|\\]|\\{|\\}|\"", "", ex_args)
      showModal(modalDialog(
        title = paste("Example arguments for", input$source_fx),
        if (length(ex_args) > 0) {
          tags$pre(paste(unique(ex_args), collapse = "\n"))
        } else {
          "No example arguments found in existing timeseries. Please refer to the AquaCache package documentation for details on the required arguments."
        },
        easyClose = TRUE
      ))
    })

    # Open the documentation for the selected source function in a new browser tab
    observeEvent(input$source_fx_doc, {
      if (is.null(input$source_fx) || input$source_fx == "") {
        showModal(modalDialog(
          "Please select a source function to see its documentation.",
          easyClose = TRUE
        ))
        return()
      }
      package <- tools::Rd_db("AquaCache")
      file <- paste0(input$source_fx, ".Rd")
      if (!file %in% names(package)) {
        showModal(modalDialog(
          "Documentation not found for the selected function.",
          easyClose = TRUE
        ))
        return()
      }
      # output path under the served directory, set up in globals
      out <- file.path(.rd_dir, paste0(input$source_fx, ".html"))
      tools::Rd2HTML(
        package[[file]],
        out,
        no_links = TRUE,
        package = "AquaCache"
      )
      # URL that the client can reach
      rdoc_url <- function(session, filename) {
        path <- session$clientData$url_pathname
        if (is.null(path) || !nzchar(path)) {
          path <- "/"
        }
        if (!grepl("/$", path)) {
          path <- paste0(path, "/")
        }
        paste0(path, "rdocs/", filename)
      }
      url <- rdoc_url(session, basename(out)) # not namespaced
      shinyjs::runjs(sprintf("window.open('%s','_blank');", url))
    })

    output$aggregation_method_button_ui <- renderUI({
      selected_aggregation <- nullable_integer(input$aggregation_type)
      aggregation_row <- if (!is.na(selected_aggregation)) {
        moduleData$aggregation_types[
          moduleData$aggregation_types$aggregation_type_id ==
            selected_aggregation,
          ,
          drop = FALSE
        ]
      } else {
        moduleData$aggregation_types[0, , drop = FALSE]
      }
      selected_name <- if (nrow(aggregation_row) == 1L) {
        as.character(aggregation_row$aggregation_type[[1L]])
      } else {
        NA_character_
      }
      instant <- is.na(selected_name) ||
        identical(tolower(trimws(selected_name)), "instantaneous")
      no_selected_timeseries <- identical(input$mode, "modify") &&
        is.na(nullable_integer(selected_tsid()))
      disabled <- instant || no_selected_timeseries
      pending_count <- length(pending_aggregation_methods())
      label <- if (identical(input$mode, "add")) {
        if (pending_count > 0L) {
          paste0(
            "Configure value derivation methods (",
            pending_count,
            " staged)"
          )
        } else {
          "Configure value derivation methods"
        }
      } else {
        "Manage value derivation methods"
      }
      tags$div(
        style = "margin-top: 0.25rem;",
        tagList(
          actionButton(
            ns("manage_aggregation_methods"),
            label,
            icon = icon("sliders"),
            disabled = disabled
          ),
          if (identical(input$mode, "add") && pending_count > 0L) {
            actionButton(
              ns("clear_staged_aggregation_methods"),
              "Clear staged methods",
              class = "btn-link"
            )
          }
        )
      )
    })

    observeEvent(
      input$clear_staged_aggregation_methods,
      {
        pending_aggregation_methods(list())
        showNotification(
          "Staged value derivation methods were cleared.",
          type = "message"
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(input$manage_aggregation_methods, {
      mode <- as.character(input$mode)
      timeseries_id <- nullable_integer(selected_tsid())
      if (identical(mode, "modify") && is.na(timeseries_id)) {
        showNotification(
          "Select a timeseries before managing value derivation methods.",
          type = "warning"
        )
        return()
      }

      if (identical(mode, "modify")) {
        metadata <- tryCatch(
          YGwater:::fetch_timeseries_aggregation_metadata(
            session$userData$AquaCache,
            timeseries_id
          ),
          error = function(e) NULL
        )
        if (is.null(metadata) || !isTRUE(metadata$available)) {
          showNotification(
            "Value derivation metadata is unavailable. Apply AquaCache Patch 65 first.",
            type = "error",
            duration = 10
          )
          return()
        }
        editor <- list(
          mode = "modify",
          timeseries_id = timeseries_id,
          metadata = metadata,
          pending_methods = list()
        )
        methods <- metadata$methods
        method_labels <- if (nrow(methods) > 0L) {
          paste(
            methods$aggregation_method_id,
            methods$applicable_from,
            "to",
            methods$applicable_until,
            ifelse(is.na(methods$source_name), "", methods$source_name)
          )
        } else {
          character(0)
        }
        method_choices <- c(
          "Add a new method version" = "__new__",
          stats::setNames(methods$aggregation_method_id, method_labels)
        )
        selected_method_id <- if (nrow(methods) > 0L) {
          methods$aggregation_method_id[[nrow(methods)]]
        } else {
          "__new__"
        }
      } else {
        metadata <- list(
          available = TRUE,
          methods = data.table::data.table(),
          steps = data.table::data.table(),
          inputs = data.table::data.table()
        )
        staged <- pending_aggregation_methods()
        editor <- list(
          mode = "add",
          timeseries_id = NA_integer_,
          metadata = metadata,
          pending_methods = staged
        )
        staged_labels <- if (length(staged)) {
          vapply(
            staged,
            function(method) {
              paste(
                method$key,
                method$applicable_from,
                "to",
                method$applicable_until,
                safe_text(method$source_name)
              )
            },
            character(1)
          )
        } else {
          character(0)
        }
        method_choices <- c(
          "Add a new method version" = "__new__",
          stats::setNames(
            vapply(staged, `[[`, character(1), "key"),
            staged_labels
          )
        )
        selected_method_id <- "__new__"
      }

      form <- aggregation_method_form_defaults(editor, selected_method_id)
      editor$selected_method_id <- selected_method_id
      editor$steps <- form$steps
      aggregation_method_editor(editor)
      from_unbounded <- aggregation_boundary_is_unbounded(
        form$applicable_from,
        "from"
      )
      until_unbounded <- aggregation_boundary_is_unbounded(
        form$applicable_until,
        "until"
      )

      showModal(modalDialog(
        title = "Value derivation methods",
        size = "xl",
        easyClose = FALSE,
        fluidRow(
          column(
            width = 8,
            selectizeInput(
              ns("aggregation_method_id"),
              "Method version",
              choices = method_choices,
              selected = selected_method_id,
              options = list(allowEmptyOption = FALSE)
            )
          ),
          column(
            width = 4,
            actionButton(
              ns("new_aggregation_method"),
              "Add method version",
              icon = icon("plus"),
              style = "margin-top: 1.8rem;"
            )
          )
        ),
        fluidRow(
          column(
            width = 6,
            checkboxInput(
              ns("aggregation_from_unbounded"),
              "No start limit (-infinity)",
              value = from_unbounded
            ),
            conditionalPanel(
              condition = "input.aggregation_from_unbounded === false",
              ns = ns,
              shinyWidgets::airDatepickerInput(
                ns("aggregation_applicable_from"),
                "Applicable from (UTC; inclusive)",
                value = aggregation_datetime_picker_value(
                  form$applicable_from
                ),
                timepicker = TRUE,
                update_on = "change",
                tz = "UTC",
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 1,
                  timeFormat = "HH:mm"
                )
              )
            )
          ),
          column(
            width = 6,
            checkboxInput(
              ns("aggregation_until_unbounded"),
              "No end limit (+infinity)",
              value = until_unbounded
            ),
            conditionalPanel(
              condition = "input.aggregation_until_unbounded === false",
              ns = ns,
              shinyWidgets::airDatepickerInput(
                ns("aggregation_applicable_until"),
                "Applicable until (UTC; exclusive)",
                value = aggregation_datetime_picker_value(
                  form$applicable_until
                ),
                timepicker = TRUE,
                update_on = "change",
                tz = "UTC",
                timepickerOpts = shinyWidgets::timepickerOptions(
                  minutesStep = 1,
                  timeFormat = "HH:mm"
                )
              )
            )
          )
        ),
        fluidRow(
          column(
            width = 6,
            textInput(
              ns("aggregation_source_name"),
              "Source name",
              value = safe_text(form$source_name)
            )
          ),
          column(
            width = 6,
            textInput(
              ns("aggregation_source_reference"),
              "Source reference",
              value = safe_text(form$source_reference)
            )
          )
        ),
        textAreaInput(
          ns("aggregation_method_note"),
          "Notes",
          value = safe_text(form$note),
          rows = 2,
          width = "100%"
        ),
        tags$div(
          class = "alert alert-info",
          tags$h5(tr("aggregation_quick_start", language$language)),
          tags$p(tr("aggregation_quick_start_help", language$language)),
          fluidRow(
            column(
              width = 6,
              actionButton(
                ns("use_hourly_mean_example"),
                tr("aggregation_hourly_mean", language$language),
                icon = icon("clock")
              )
            ),
            column(
              width = 6,
              actionButton(
                ns("use_daily_mean_example"),
                tr("aggregation_daily_mean", language$language),
                icon = icon("calendar")
              )
            )
          ),
          tags$small(tr(
            "aggregation_quick_start_assumptions",
            language$language
          ))
        ),
        tags$p(
          "Add ordered steps below. Steps without input links read source values; linked steps use earlier outputs. Calculation stages are assigned automatically from these links. The final step's aggregation type must match the timeseries.",
          class = "text-muted"
        ),
        uiOutput(ns("aggregation_steps_editor_ui")),
        tags$p(
          "Applicability uses an inclusive start and exclusive end. Leave either limit open when it has no boundary. Versions for one timeseries cannot overlap.",
          class = "text-muted"
        ),
        footer = tagList(
          actionButton(
            ns("save_aggregation_method"),
            if (identical(mode, "add")) {
              "Stage method for new timeseries"
            } else {
              "Save method"
            },
            icon = icon("save")
          ),
          modalButton("Close")
        )
      ))
    })

    output$aggregation_steps_editor_ui <- renderUI({
      editor <- aggregation_method_editor()
      req(editor)
      aggregation_step_fields_ui(editor)
    })

    observe({
      editor <- aggregation_method_editor()
      if (is.null(editor)) {
        return()
      }
      for (step in editor$steps) {
        operation <- input[[aggregation_step_input_id(
          step$key,
          "operation_type"
        )]]
        if (is.null(operation)) {
          next
        }
        choices <- aggregation_output_choices(operation)
        output_id <- aggregation_step_input_id(step$key, "aggregation_type_id")
        selected <- isolate(input[[output_id]])
        if (is.null(selected) || !selected %in% choices) {
          parent_type <- isolate(as.character(input$aggregation_type))
          selected <- if (
            length(parent_type) == 1L && parent_type %in% choices
          ) {
            parent_type
          } else if (length(choices)) {
            unname(choices[[1L]])
          } else {
            character(0)
          }
        }
        updateSelectInput(
          session,
          output_id,
          choices = choices,
          selected = selected
        )

        # require_complete needs an expected input interval, which the schema
        # excludes for arithmetic means. Mean missingness uses ignore/propagate.
        policies <- c(
          "Ignore missing values" = "ignore",
          "Propagate missing values" = "propagate"
        )
        if (identical(operation, "window_aggregate")) {
          policies <- c(
            policies,
            "Require complete inputs" = "require_complete"
          )
        }
        policy_id <- aggregation_step_input_id(step$key, "missing_data_policy")
        policy <- isolate(input[[policy_id]])
        if (is.null(policy) || !policy %in% policies) {
          policy <- "ignore"
        }
        updateSelectInput(
          session,
          policy_id,
          choices = policies,
          selected = policy
        )
      }
    })

    observeEvent(
      input$new_aggregation_method,
      {
        updateSelectizeInput(
          session,
          "aggregation_method_id",
          selected = "__new__"
        )
      },
      ignoreInit = TRUE
    )

    apply_aggregation_mean_example <- function(window_offset, interval) {
      editor <- aggregation_method_editor()
      if (is.null(editor)) {
        return()
      }
      if (!identical(as.character(editor$selected_method_id), "__new__")) {
        showNotification(
          tr("aggregation_quick_start_new_method", language$language),
          type = "warning"
        )
        return()
      }

      aggregation_types <- moduleData$aggregation_types
      mean_rows <- aggregation_types[
        tolower(trimws(aggregation_types$aggregation_type)) == "mean",
        ,
        drop = FALSE
      ]
      parent_id <- nullable_integer(input$aggregation_type)
      if (is.na(parent_id)) {
        showNotification(
          tr("aggregation_quick_start_requires_mean", language$language),
          type = "warning"
        )
        return()
      }
      parent_row <- aggregation_types[
        aggregation_types$aggregation_type_id == parent_id,
        ,
        drop = FALSE
      ]
      if (
        nrow(mean_rows) != 1L ||
          nrow(parent_row) != 1L ||
          tolower(trimws(parent_row$aggregation_type[[1L]])) != "mean"
      ) {
        showNotification(
          tr("aggregation_quick_start_requires_mean", language$language),
          type = "warning",
          duration = 10
        )
        return()
      }

      current_steps <- aggregation_step_drafts_from_input(editor)
      starter_step <- if (length(current_steps) == 1L) {
        current_steps[[1L]]
      } else {
        NULL
      }
      is_untouched_starter <- !is.null(starter_step) &&
        identical(starter_step$stage_number, 1L) &&
        identical(starter_step$operation_type, "window_aggregate") &&
        identical(
          as.integer(starter_step$aggregation_type_id),
          as.integer(parent_id)
        ) &&
        identical(starter_step$window_start_offset, "-1 day") &&
        identical(starter_step$window_end_offset, "0 seconds") &&
        is.na(starter_step$evaluation_interval) &&
        is.na(starter_step$evaluation_anchor) &&
        identical(starter_step$evaluation_timezone, "UTC") &&
        is.na(starter_step$expected_input_interval) &&
        identical(starter_step$input_weighting, "equal") &&
        is.na(starter_step$minimum_input_count) &&
        is.na(starter_step$minimum_coverage) &&
        identical(starter_step$missing_data_policy, "ignore") &&
        identical(starter_step$calculation_parameters_json, "{}") &&
        !length(starter_step$inputs)
      if (length(current_steps) && !is_untouched_starter) {
        showNotification(
          tr("aggregation_quick_start_has_steps", language$language),
          type = "warning",
          duration = 10
        )
        return()
      }
      key <- paste0(
        "quick_",
        gsub("[^a-z0-9]", "_", interval),
        "_",
        "1_",
        as.integer(Sys.time())
      )
      step <- default_aggregation_step(
        1L,
        as.integer(mean_rows$aggregation_type_id[[1L]]),
        key = key
      )
      step$window_start_offset <- window_offset
      step$window_end_offset <- "0 seconds"
      step$evaluation_interval <- interval
      step$evaluation_anchor <- "1970-01-01 00:00:00"
      step$evaluation_timezone <- "UTC"
      step$input_weighting <- "equal"
      step$missing_data_policy <- "ignore"
      editor$steps <- list(step)
      aggregation_method_editor(editor)
      showNotification(
        tr("aggregation_quick_start_staged", language$language),
        type = "message",
        duration = 8
      )
    }

    observeEvent(
      input$use_hourly_mean_example,
      {
        apply_aggregation_mean_example("-1 hour", "1 hour")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$use_daily_mean_example,
      {
        apply_aggregation_mean_example("-1 day", "1 day")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$add_aggregation_step,
      {
        editor <- aggregation_method_editor()
        if (is.null(editor)) {
          return()
        }
        editor$steps <- aggregation_step_drafts_from_input(editor)
        used_keys <- vapply(editor$steps, `[[`, character(1), "key")
        next_number <- 1L
        new_key <- paste0("new_step_", next_number)
        while (new_key %in% used_keys) {
          next_number <- next_number + 1L
          new_key <- paste0("new_step_", next_number)
        }
        editor$steps[[length(editor$steps) + 1L]] <- default_aggregation_step(
          1L,
          nullable_integer(input$aggregation_type),
          key = new_key
        )
        aggregation_method_editor(editor)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$remove_aggregation_step,
      {
        editor <- aggregation_method_editor()
        key_to_remove <- as.character(input$remove_aggregation_step_key)
        if (is.null(editor)) {
          return()
        }
        if (
          length(key_to_remove) != 1L ||
            is.na(key_to_remove) ||
            !nzchar(key_to_remove)
        ) {
          return()
        }
        editor$steps <- aggregation_step_drafts_from_input(editor)
        editor$steps <- Filter(
          function(step) !identical(as.character(step$key), key_to_remove),
          editor$steps
        )
        for (i in seq_along(editor$steps)) {
          editor$steps[[i]]$inputs <- Filter(
            function(link) {
              !identical(as.character(link$step_key), key_to_remove)
            },
            editor$steps[[i]]$inputs
          )
        }
        aggregation_method_editor(editor)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$aggregation_method_id,
      {
        editor <- aggregation_method_editor()
        if (is.null(editor) || is.null(input$aggregation_method_id)) {
          return()
        }

        method_id <- as.character(input$aggregation_method_id)
        form <- aggregation_method_form_defaults(editor, method_id)
        if (is.null(form)) {
          return()
        }

        editor$selected_method_id <- method_id
        editor$steps <- form$steps
        aggregation_method_editor(editor)
        updateCheckboxInput(
          session,
          "aggregation_from_unbounded",
          value = aggregation_boundary_is_unbounded(
            form$applicable_from,
            "from"
          )
        )
        updateCheckboxInput(
          session,
          "aggregation_until_unbounded",
          value = aggregation_boundary_is_unbounded(
            form$applicable_until,
            "until"
          )
        )
        shinyWidgets::updateAirDateInput(
          session,
          "aggregation_applicable_from",
          value = aggregation_datetime_picker_value(form$applicable_from),
          tz = "UTC"
        )
        shinyWidgets::updateAirDateInput(
          session,
          "aggregation_applicable_until",
          value = aggregation_datetime_picker_value(form$applicable_until),
          tz = "UTC"
        )
        updateTextInput(
          session,
          "aggregation_source_name",
          value = safe_text(form$source_name)
        )
        updateTextInput(
          session,
          "aggregation_source_reference",
          value = safe_text(form$source_reference)
        )
        updateTextAreaInput(
          session,
          "aggregation_method_note",
          value = safe_text(form$note)
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$save_aggregation_method,
      {
        editor <- aggregation_method_editor()
        if (is.null(editor)) {
          return()
        }

        save_error <- tryCatch(
          {
            method_from <- aggregation_datetime_db_value(
              input$aggregation_applicable_from,
              isTRUE(input$aggregation_from_unbounded),
              "from"
            )
            method_until <- aggregation_datetime_db_value(
              input$aggregation_applicable_until,
              isTRUE(input$aggregation_until_unbounded),
              "until"
            )
            if (
              aggregation_boundary_epoch(method_from, "from") >=
                aggregation_boundary_epoch(method_until, "until")
            ) {
              stop("The method start must be earlier than its exclusive end.")
            }

            input_steps <- aggregation_step_drafts_from_input(editor)
            json_text <- as.character(jsonlite::toJSON(
              input_steps,
              auto_unbox = TRUE,
              pretty = TRUE,
              null = "null",
              na = "null"
            ))
            if (!startsWith(json_text, "[") || !jsonlite::validate(json_text)) {
              stop("Enter the calculation steps using the fields shown.")
            }
            steps <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
            if (!is.list(steps) || length(steps) == 0L) {
              stop("An aggregation method needs at least one calculation step.")
            }

            allowed_fields <- c(
              "key",
              "stage_number",
              "operation_type",
              "aggregation_type_id",
              "window_start_offset",
              "window_end_offset",
              "evaluation_interval",
              "evaluation_anchor",
              "evaluation_timezone",
              "expected_input_interval",
              "input_weighting",
              "minimum_input_count",
              "minimum_coverage",
              "missing_data_policy",
              "calculation_parameters_json",
              "inputs"
            )
            step_keys <- character(length(steps))
            stage_numbers <- integer(length(steps))
            aggregation_type_ids <- integer(length(steps))
            for (i in seq_along(steps)) {
              step <- steps[[i]]
              if (
                !is.list(step) ||
                  is.null(names(step)) ||
                  length(setdiff(names(step), allowed_fields)) > 0L
              ) {
                stop(
                  "Each step must be an object using the documented fields only."
                )
              }
              key_value <- aggregation_step_value(step, "key")
              stage_value <- aggregation_step_value(step, "stage_number")
              aggregation_type_value <- aggregation_step_value(
                step,
                "aggregation_type_id"
              )
              operation_type <- aggregation_step_value(step, "operation_type")
              if (
                is.null(key_value) ||
                  is.null(stage_value) ||
                  is.null(aggregation_type_value) ||
                  is.null(operation_type)
              ) {
                stop(
                  "Every step needs key, stage_number, operation_type, and aggregation_type_id."
                )
              }
              step_keys[[i]] <- as.character(key_value)
              stage_numbers[[i]] <- suppressWarnings(as.integer(
                stage_value
              ))
              aggregation_type_ids[[i]] <- suppressWarnings(as.integer(
                aggregation_type_value
              ))
              if (
                is.na(step_keys[[i]]) ||
                  !nzchar(trimws(step_keys[[i]])) ||
                  is.na(stage_numbers[[i]]) ||
                  stage_numbers[[i]] < 1L ||
                  is.na(aggregation_type_ids[[i]]) ||
                  !operation_type %in% c("window_aggregate", "arithmetic_mean")
              ) {
                stop(
                  "Every step needs a unique key, positive stage number, recognized operation, and aggregation type ID."
                )
              }
              if (
                !aggregation_type_ids[[i]] %in%
                  as.integer(
                    moduleData$aggregation_types$aggregation_type_id
                  )
              ) {
                stop("A step uses an unknown aggregation_type_id.")
              }
              if (
                operation_type == "arithmetic_mean" &&
                  !as.character(aggregation_type_ids[[i]]) %in%
                    aggregation_output_choices(operation_type)
              ) {
                stop(
                  "An arithmetic mean must use a mean output aggregation type."
                )
              }
              if (
                operation_type == "arithmetic_mean" &&
                  identical(step$missing_data_policy, "require_complete")
              ) {
                stop(
                  "For an arithmetic mean, choose Ignore missing values or Propagate missing values."
                )
              }

              parameters_json <- aggregation_step_value(
                step,
                "calculation_parameters_json"
              )
              if (is.null(parameters_json)) {
                parameters_json <- "{}"
              }
              parameters_json <- trimws(as.character(parameters_json))
              if (
                !startsWith(parameters_json, "{") ||
                  !jsonlite::validate(parameters_json)
              ) {
                stop(
                  "calculation_parameters_json must contain a valid JSON object."
                )
              }
              step$calculation_parameters_json <- parameters_json
              steps[[i]] <- step

              window_start <- aggregation_step_value(
                step,
                "window_start_offset"
              )
              window_end <- aggregation_step_value(step, "window_end_offset")
              if (
                operation_type == "window_aggregate" &&
                  (is.null(window_start) || is.null(window_end))
              ) {
                stop(
                  "Window aggregation steps need window_start_offset and window_end_offset."
                )
              }
              if (
                operation_type == "arithmetic_mean" &&
                  (!is.null(window_start) || !is.null(window_end))
              ) {
                stop("Arithmetic mean steps cannot set window offsets.")
              }
            }
            if (anyDuplicated(step_keys)) {
              stop("Step keys must be unique.")
            }
            if (
              !identical(
                sort(unique(stage_numbers)),
                seq_len(max(stage_numbers))
              )
            ) {
              stop("Stage numbers must be contiguous starting at 1.")
            }

            referenced_keys <- character(0)
            for (i in seq_along(steps)) {
              step_inputs <- steps[[i]]$inputs
              if (is.null(step_inputs)) {
                step_inputs <- list()
              }
              if (!is.list(step_inputs)) {
                stop("Each step's inputs must be a JSON array.")
              }
              input_keys <- character(length(step_inputs))
              for (j in seq_along(step_inputs)) {
                input <- step_inputs[[j]]
                if (
                  !is.list(input) ||
                    is.null(names(input)) ||
                    length(setdiff(
                      names(input),
                      c("step_key", "component_weight")
                    )) >
                      0L
                ) {
                  stop(
                    "Each input must be an object with step_key and optional component_weight."
                  )
                }
                input_key_value <- aggregation_step_value(
                  input,
                  "step_key"
                )
                if (is.null(input_key_value)) {
                  stop("Each input needs a step_key.")
                }
                input_key <- as.character(input_key_value)
                weight <- suppressWarnings(as.numeric(
                  aggregation_step_or(input, "component_weight", 1)
                ))
                input_index <- match(input_key, step_keys)
                if (
                  is.na(input_index) ||
                    stage_numbers[[input_index]] >= stage_numbers[[i]] ||
                    is.na(weight) ||
                    weight <= 0
                ) {
                  stop(
                    "Each input must reference an earlier step and use a positive component_weight."
                  )
                }
                input_keys[[j]] <- input_key
              }
              if (anyDuplicated(input_keys)) {
                stop("A step cannot use the same input more than once.")
              }
              if (stage_numbers[[i]] > 1L && length(step_inputs) == 0L) {
                stop("Steps after stage 1 must reference earlier step outputs.")
              }
              if (
                steps[[i]]$operation_type == "arithmetic_mean" &&
                  length(step_inputs) < 2L
              ) {
                stop("Arithmetic mean steps need at least two inputs.")
              }
              referenced_keys <- c(referenced_keys, input_keys)
            }
            terminal <- which(!step_keys %in% referenced_keys)
            parent_aggregation_type_id <- if (identical(editor$mode, "add")) {
              nullable_integer(input$aggregation_type)
            } else {
              parent <- moduleData$timeseries[
                moduleData$timeseries$timeseries_id == editor$timeseries_id,
              ]
              if (nrow(parent) == 1L) {
                as.integer(parent$aggregation_type_id[[1L]])
              } else {
                NA_integer_
              }
            }
            if (
              is.na(parent_aggregation_type_id) ||
                length(terminal) != 1L ||
                aggregation_type_ids[[terminal[[1L]]]] !=
                  parent_aggregation_type_id
            ) {
              stop(
                "The calculation graph must have one final output matching the timeseries aggregation type."
              )
            }

            aggregation_type_row <- moduleData$aggregation_types[
              moduleData$aggregation_types$aggregation_type_id ==
                parent_aggregation_type_id,
              ,
              drop = FALSE
            ]
            if (
              nrow(aggregation_type_row) == 0L ||
                identical(
                  tolower(trimws(aggregation_type_row$aggregation_type[[1L]])),
                  "instantaneous"
                )
            ) {
              stop(
                "Instantaneous timeseries cannot have value derivation methods."
              )
            }

            selected_method_id <- as.character(input$aggregation_method_id)
            if (identical(editor$mode, "add")) {
              staged_methods <- editor$pending_methods
              existing_index <- if (identical(selected_method_id, "__new__")) {
                NA_integer_
              } else {
                match(
                  selected_method_id,
                  vapply(staged_methods, `[[`, character(1), "key")
                )
              }
              method_key <- if (is.na(existing_index)) {
                number <- 1L
                candidate <- paste0("draft_method_", number)
                existing_keys <- vapply(
                  staged_methods,
                  `[[`,
                  character(1),
                  "key"
                )
                while (candidate %in% existing_keys) {
                  number <- number + 1L
                  candidate <- paste0("draft_method_", number)
                }
                candidate
              } else {
                selected_method_id
              }
              method_draft <- list(
                key = method_key,
                applicable_from = method_from,
                applicable_until = method_until,
                source_name = nullable_text(input$aggregation_source_name),
                source_reference = nullable_text(
                  input$aggregation_source_reference
                ),
                note = nullable_text(input$aggregation_method_note),
                steps = steps
              )
              if (!is.na(existing_index)) {
                staged_methods[[existing_index]] <- method_draft
              } else {
                staged_methods[[length(staged_methods) + 1L]] <- method_draft
              }

              method_epochs <- lapply(staged_methods, function(method) {
                c(
                  aggregation_boundary_epoch(method$applicable_from, "from"),
                  aggregation_boundary_epoch(method$applicable_until, "until")
                )
              })
              for (i in seq_along(method_epochs)) {
                for (j in seq_along(method_epochs)) {
                  if (
                    i < j &&
                      method_epochs[[i]][[1L]] < method_epochs[[j]][[2L]] &&
                      method_epochs[[j]][[1L]] < method_epochs[[i]][[2L]]
                  ) {
                    stop(
                      "Method versions for a timeseries cannot overlap. Adjust their UTC boundaries."
                    )
                  }
                }
              }
              pending_aggregation_methods(staged_methods)
              removeModal()
              showNotification(
                "Value derivation method staged; it will be saved with the new timeseries.",
                type = "message",
                duration = 8
              )
              return()
            }

            con <- session$userData$AquaCache
            DBI::dbWithTransaction(con, {
              existing_step_ids <- character(0)
              existing_inputs <- data.table::data.table(
                aggregation_method_id = character(),
                step_id = character(),
                input_number = integer(),
                input_step_id = character(),
                component_weight = character()
              )
              if (identical(selected_method_id, "__new__")) {
                method_id <- DBI::dbGetQuery(
                  con,
                  paste(
                    "INSERT INTO continuous.timeseries_aggregation_methods (",
                    "timeseries_id, applicable_from, applicable_until,",
                    "source_name, source_reference, note",
                    ") VALUES ($1, $2::timestamptz, $3::timestamptz, $4, $5, $6)",
                    "RETURNING aggregation_method_id::text AS aggregation_method_id"
                  ),
                  params = list(
                    editor$timeseries_id,
                    method_from,
                    method_until,
                    nullable_text(input$aggregation_source_name),
                    nullable_text(input$aggregation_source_reference),
                    nullable_text(input$aggregation_method_note)
                  )
                )$aggregation_method_id[[1L]]
              } else {
                method_id <- selected_method_id
                updated <- DBI::dbExecute(
                  con,
                  paste(
                    "UPDATE continuous.timeseries_aggregation_methods",
                    "SET applicable_from = $1::timestamptz,",
                    "applicable_until = $2::timestamptz, source_name = $3,",
                    "source_reference = $4, note = $5",
                    "WHERE aggregation_method_id = $6::bigint",
                    "AND timeseries_id = $7"
                  ),
                  params = list(
                    method_from,
                    method_until,
                    nullable_text(input$aggregation_source_name),
                    nullable_text(input$aggregation_source_reference),
                    nullable_text(input$aggregation_method_note),
                    method_id,
                    editor$timeseries_id
                  )
                )
                if (updated != 1L) {
                  stop(
                    "The selected aggregation method no longer exists for this timeseries."
                  )
                }
                existing_steps <- editor$metadata$steps[
                  editor$metadata$steps$aggregation_method_id == method_id,
                ]
                existing_step_ids <- stats::setNames(
                  existing_steps$step_id,
                  paste0("step_", existing_steps$step_id)
                )
                existing_inputs <- editor$metadata$inputs[
                  editor$metadata$inputs$aggregation_method_id == method_id,
                ]
              }

              step_ids <- stats::setNames(character(length(steps)), step_keys)
              for (i in seq_along(steps)) {
                step <- steps[[i]]
                operation_type <- as.character(step$operation_type)
                parameters_json <- as.character(
                  step$calculation_parameters_json
                )
                step_parameters <- list(
                  stage_numbers[[i]],
                  operation_type,
                  aggregation_type_ids[[i]],
                  aggregation_step_value(step, "window_start_offset"),
                  aggregation_step_value(step, "window_end_offset"),
                  aggregation_step_value(step, "evaluation_interval"),
                  aggregation_step_value(step, "evaluation_anchor"),
                  nullable_text(aggregation_step_value(
                    step,
                    "evaluation_timezone"
                  )),
                  aggregation_step_value(step, "expected_input_interval"),
                  aggregation_step_or(step, "input_weighting", "equal"),
                  nullable_integer(aggregation_step_value(
                    step,
                    "minimum_input_count"
                  )),
                  nullable_numeric(aggregation_step_value(
                    step,
                    "minimum_coverage"
                  )),
                  aggregation_step_or(step, "missing_data_policy", "ignore"),
                  parameters_json
                )
                existing_step_id <- if (
                  step_keys[[i]] %in% names(existing_step_ids)
                ) {
                  unname(existing_step_ids[[step_keys[[i]]]])
                } else {
                  NULL
                }
                if (is.null(existing_step_id)) {
                  inserted_step <- DBI::dbGetQuery(
                    con,
                    paste(
                      "INSERT INTO continuous.timeseries_aggregation_method_steps (",
                      "aggregation_method_id, stage_number, operation_type,",
                      "aggregation_type_id, window_start_offset,",
                      "window_end_offset, evaluation_interval, evaluation_anchor,",
                      "evaluation_timezone, expected_input_interval,",
                      "input_weighting, minimum_input_count, minimum_coverage,",
                      "missing_data_policy, calculation_parameters",
                      ") VALUES (",
                      "$1::bigint, $2, $3, $4, $5::interval, $6::interval,",
                      "$7::interval, $8::timestamp, $9, $10::interval,",
                      "$11, $12, $13, $14, $15::jsonb",
                      ") RETURNING step_id::text AS step_id"
                    ),
                    params = c(list(method_id), step_parameters)
                  )
                  step_ids[[step_keys[[i]]]] <- inserted_step$step_id[[1L]]
                } else {
                  DBI::dbExecute(
                    con,
                    paste(
                      "UPDATE continuous.timeseries_aggregation_method_steps SET",
                      "stage_number = $1, operation_type = $2,",
                      "aggregation_type_id = $3, window_start_offset = $4::interval,",
                      "window_end_offset = $5::interval, evaluation_interval = $6::interval,",
                      "evaluation_anchor = $7::timestamp, evaluation_timezone = $8,",
                      "expected_input_interval = $9::interval, input_weighting = $10,",
                      "minimum_input_count = $11, minimum_coverage = $12,",
                      "missing_data_policy = $13, calculation_parameters = $14::jsonb",
                      "WHERE aggregation_method_id = $15::bigint AND step_id = $16::bigint"
                    ),
                    params = c(
                      step_parameters,
                      list(method_id, existing_step_id)
                    )
                  )
                  step_ids[[step_keys[[i]]]] <- as.character(existing_step_id)
                }
              }

              removed_step_ids <- setdiff(
                unname(existing_step_ids),
                unname(step_ids)
              )
              for (step_id in removed_step_ids) {
                DBI::dbExecute(
                  con,
                  paste(
                    "DELETE FROM continuous.timeseries_aggregation_method_steps",
                    "WHERE aggregation_method_id = $1::bigint",
                    "AND step_id = $2::bigint"
                  ),
                  params = list(method_id, step_id)
                )
              }

              desired_inputs <- list()
              for (i in seq_along(steps)) {
                step_inputs <- steps[[i]]$inputs
                if (is.null(step_inputs) || length(step_inputs) == 0L) {
                  next
                }
                for (j in seq_along(step_inputs)) {
                  input <- step_inputs[[j]]
                  desired_inputs[[length(desired_inputs) + 1L]] <- list(
                    step_id = step_ids[[step_keys[[i]]]],
                    input_number = as.integer(j),
                    input_step_id = step_ids[[as.character(input$step_key)]],
                    component_weight = as.numeric(aggregation_step_or(
                      input,
                      "component_weight",
                      1
                    ))
                  )
                }
              }
              desired_inputs <- if (length(desired_inputs) > 0L) {
                data.table::rbindlist(desired_inputs)
              } else {
                data.table::data.table(
                  step_id = character(),
                  input_number = integer(),
                  input_step_id = character(),
                  component_weight = numeric()
                )
              }
              desired_inputs[,
                input_key := paste(step_id, input_number, sep = "|")
              ]
              existing_inputs[,
                input_key := paste(
                  step_id,
                  input_number,
                  sep = "|"
                )
              ]

              for (i in seq_len(nrow(desired_inputs))) {
                desired <- desired_inputs[i]
                existing_index <- match(
                  desired$input_key[[1L]],
                  existing_inputs$input_key
                )
                if (!is.na(existing_index)) {
                  existing <- existing_inputs[existing_index]
                  unchanged <- identical(
                    as.character(existing$input_step_id[[1L]]),
                    as.character(desired$input_step_id[[1L]])
                  ) &&
                    isTRUE(all.equal(
                      as.numeric(existing$component_weight[[1L]]),
                      as.numeric(desired$component_weight[[1L]])
                    ))
                  if (unchanged) {
                    next
                  }
                  updated <- DBI::dbExecute(
                    con,
                    paste(
                      "UPDATE continuous.timeseries_aggregation_method_step_inputs",
                      "SET input_step_id = $1::bigint, component_weight = $2::numeric",
                      "WHERE aggregation_method_id = $3::bigint",
                      "AND step_id = $4::bigint AND input_number = $5"
                    ),
                    params = list(
                      desired$input_step_id[[1L]],
                      desired$component_weight[[1L]],
                      method_id,
                      desired$step_id[[1L]],
                      desired$input_number[[1L]]
                    )
                  )
                  if (updated == 1L) {
                    next
                  }
                }

                DBI::dbExecute(
                  con,
                  paste(
                    "INSERT INTO continuous.timeseries_aggregation_method_step_inputs (",
                    "aggregation_method_id, step_id, input_number,",
                    "input_step_id, component_weight",
                    ") VALUES ($1::bigint, $2::bigint, $3, $4::bigint, $5::numeric)"
                  ),
                  params = list(
                    method_id,
                    desired_inputs$step_id[[i]],
                    desired_inputs$input_number[[i]],
                    desired_inputs$input_step_id[[i]],
                    desired_inputs$component_weight[[i]]
                  )
                )
              }

              removed_input_keys <- setdiff(
                existing_inputs$input_key,
                desired_inputs$input_key
              )
              for (input_key in removed_input_keys) {
                existing <- existing_inputs[
                  existing_inputs$input_key == input_key,
                ]
                DBI::dbExecute(
                  con,
                  paste(
                    "DELETE FROM continuous.timeseries_aggregation_method_step_inputs",
                    "WHERE aggregation_method_id = $1::bigint",
                    "AND step_id = $2::bigint AND input_number = $3"
                  ),
                  params = list(
                    method_id,
                    existing$step_id[[1L]],
                    existing$input_number[[1L]]
                  )
                )
              }
            })

            NULL
          },
          error = function(e) e
        )

        if (inherits(save_error, "error")) {
          showNotification(
            paste(
              "Could not save value derivation method:",
              conditionMessage(save_error)
            ),
            type = "error",
            duration = 12
          )
          return()
        }

        aggregation_period_recalc_pending(editor$timeseries_id)
        showModal(modalDialog(
          title = "Recalculate existing measurement periods?",
          tags$p(
            "The value derivation method was saved. You can now back-correct",
            tags$code("measurements_continuous.period"),
            "for existing measurements covered by its applicable dates. For a window step, the period is the window duration. For an arithmetic mean, it is inferred only when all leaf window durations match.",
            "Measurements outside resolvable method periods will be left unchanged."
          ),
          footer = tagList(
            actionButton(
              ns("recalculate_aggregation_periods"),
              "Recalculate periods",
              icon = icon("rotate")
            ),
            actionButton(
              ns("leave_aggregation_periods"),
              "Leave periods unchanged",
              class = "btn-default"
            )
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$leave_aggregation_periods,
      {
        aggregation_period_recalc_pending(NULL)
        removeModal()
        showNotification(
          "Value derivation method saved. Existing measurement periods were left unchanged.",
          type = "message"
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$recalculate_aggregation_periods,
      {
        timeseries_id <- aggregation_period_recalc_pending()
        if (is.null(timeseries_id)) {
          removeModal()
          return()
        }

        con <- session$userData$AquaCache
        recalculated_rows <- tryCatch(
          DBI::dbWithTransaction(con, {
            DBI::dbExecute(
              con,
              paste(
                "WITH terminal_steps AS (",
                "  SELECT step.aggregation_method_id, step.operation_type,",
                "    step.window_start_offset, step.window_end_offset",
                "  FROM continuous.timeseries_aggregation_method_steps step",
                "  WHERE NOT EXISTS (",
                "    SELECT 1 FROM continuous.timeseries_aggregation_method_step_inputs input",
                "    WHERE input.aggregation_method_id = step.aggregation_method_id",
                "      AND input.input_step_id = step.step_id",
                "  )",
                "), leaf_periods AS (",
                "  SELECT step.aggregation_method_id,",
                "    count(*) FILTER (WHERE leaf_period.period IS NULL) AS unresolved_period_count,",
                "    count(DISTINCT leaf_period.period) AS period_count,",
                "    min(leaf_period.period) AS period",
                "  FROM continuous.timeseries_aggregation_method_steps step",
                "  CROSS JOIN LATERAL (",
                "    SELECT CASE WHEN step.window_start_offset IS NOT NULL",
                "      AND step.window_end_offset IS NOT NULL",
                "      THEN step.window_end_offset - step.window_start_offset END AS period",
                "  ) leaf_period",
                "  WHERE NOT EXISTS (",
                "    SELECT 1 FROM continuous.timeseries_aggregation_method_step_inputs input",
                "    WHERE input.aggregation_method_id = step.aggregation_method_id",
                "      AND input.step_id = step.step_id",
                "  )",
                "  GROUP BY step.aggregation_method_id",
                "), resolved_periods AS (",
                "  SELECT method.timeseries_id, method.applicable_from,",
                "    method.applicable_until, CASE",
                "      WHEN terminal.operation_type = 'window_aggregate'",
                "        AND terminal.window_start_offset IS NOT NULL",
                "        AND terminal.window_end_offset IS NOT NULL",
                "      THEN terminal.window_end_offset - terminal.window_start_offset",
                "      WHEN terminal.operation_type = 'arithmetic_mean'",
                "        AND leaves.unresolved_period_count = 0",
                "        AND leaves.period_count = 1 THEN leaves.period END AS period",
                "  FROM continuous.timeseries_aggregation_methods method",
                "  LEFT JOIN terminal_steps terminal USING (aggregation_method_id)",
                "  LEFT JOIN leaf_periods leaves USING (aggregation_method_id)",
                ")",
                "UPDATE continuous.measurements_continuous measurement",
                "SET period = assignment.period",
                "FROM resolved_periods assignment",
                "WHERE assignment.timeseries_id = $1",
                "  AND assignment.period > INTERVAL '0'",
                "  AND measurement.timeseries_id = assignment.timeseries_id",
                "  AND measurement.datetime >= assignment.applicable_from",
                "  AND measurement.datetime < assignment.applicable_until",
                "  AND measurement.period IS DISTINCT FROM assignment.period"
              ),
              params = list(as.integer(timeseries_id))
            )
          }),
          error = function(e) e
        )

        aggregation_period_recalc_pending(NULL)
        removeModal()
        if (inherits(recalculated_rows, "error")) {
          showNotification(
            paste(
              "The value derivation method was saved, but measurement-period recalculation failed:",
              conditionMessage(recalculated_rows)
            ),
            type = "error",
            duration = 12
          )
          return()
        }

        showNotification(
          paste(
            "Value derivation method saved. Recalculated measurement periods for",
            recalculated_rows,
            "existing row(s)."
          ),
          type = "message",
          duration = 8
        )
      },
      ignoreInit = TRUE
    )

    # Observe row selection and update inputs accordingly
    observeEvent(input$ts_table_rows_selected, {
      req(identical(input$mode, "modify"))
      sel <- input$ts_table_rows_selected
      if (length(sel) > 0) {
        tsid <- moduleData$timeseries_display[sel, "timeseries_id"]
        selected_tsid(tsid)
        load_qc_assignments(tsid)
        # Fetch the record from the basic timeseries table, not the timeseries_display as we need the numeric keys
        details <- moduleData$timeseries[
          moduleData$timeseries$timeseries_id == tsid,
        ]
        if (nrow(details) > 0) {
          mapping_rows <- timeseries_transmission_mapping(
            session$userData$AquaCache,
            tsid
          )
          pending_transmission_mapping(mapping_rows)
          preferred_transmission_route_id(NULL)
          preferred_secondary_transmission_route_id(NULL)

          # Update inputs with the selected timeseries details
          updateSelectizeInput(
            session,
            "location",
            selected = details$location_id
          )
          updateSelectizeInput(
            session,
            "sub_location",
            selected = details$sub_location_id
          )
          updateSelectizeInput(
            session,
            "tz",
            selected = details$timezone_daily_calc
          )
          update_z_selectize(
            selected = details$z,
            location_id = details$location_id,
            sub_location_id = details$sub_location_id
          )
          updateSelectizeInput(
            session,
            "parameter",
            selected = details$parameter_id
          )
          updateSelectizeInput(session, "media", selected = details$media_id)
          update_matrix_state_selectize(
            selected = details$matrix_state_id,
            parameter_id = details$parameter_id
          )
          updateSelectizeInput(
            session,
            "aggregation_type",
            selected = details$aggregation_type_id
          )
          updateTextInput(
            session,
            "record_rate",
            value = ifelse(is.na(details$record_rate), "", details$record_rate)
          )
          updateSelectizeInput(
            session,
            "sensor_priority",
            selected = details$sensor_priority
          )
          updateSelectizeInput(
            session,
            "default_owner",
            selected = details$default_owner
          )

          # Based on the default owner, find the associated agreements if any
          owner_agreements <- moduleData$owners_agreements[
            moduleData$owners_agreements$organization_id ==
              details$default_owner,
            "document_id"
          ]
          owner_agreements <- unique(owner_agreements)
          owner_agreements <- owner_agreements[!is.na(owner_agreements)]

          agreements_df <- moduleData$agreements
          agreements_df$name <- as.character(agreements_df$name)

          is_owner <- agreements_df$document_id %in% owner_agreements
          agreements_df <- agreements_df[order(!is_owner, agreements_df$name), ]

          # Create labels with (recommended) for owner agreements
          labels <- ifelse(
            is_owner[match(
              agreements_df$document_id,
              moduleData$agreements$document_id
            )],
            paste0(
              "<b>",
              htmltools::htmlEscape(agreements_df$name),
              " (associated with default owner)</b>"
            ),
            htmltools::htmlEscape(agreements_df$name)
          )

          updateSelectizeInput(
            session,
            "data_sharing_agreement",
            choices = stats::setNames(agreements_df$document_id, labels),
            selected = details$data_sharing_agreement_id
          )

          updateSelectizeInput(
            session,
            "share_with",
            selected = array_to_text(details$share_with)
          )
          assignments <- moduleData$timeseries_source_assignments[
            moduleData$timeseries_source_assignments$timeseries_id == tsid,
            ,
            drop = FALSE
          ]
          if (nrow(assignments) > 2L) {
            showNotification(
              "This timeseries has more than two source assignments. The first two are shown; remove or consolidate the additional assignments before modifying it here.",
              type = "warning",
              duration = 10
            )
          }
          primary_assignment <- if (nrow(assignments) >= 1L) {
            assignments[1L, , drop = FALSE]
          } else {
            NULL
          }
          secondary_assignment <- if (nrow(assignments) >= 2L) {
            assignments[2L, , drop = FALSE]
          } else {
            NULL
          }
          assignment_requires_mapping <- function(assignment) {
            if (is.null(assignment)) {
              return(FALSE)
            }
            capability <- timeseries_source_adapter_capability(
              moduleData$source_adapters,
              assignment$source_fx[[1L]]
            )
            !is.null(capability) &&
              isTRUE(capability$requires_transmission_mapping[[1L]])
          }
          primary_route_id <- if (is.null(primary_assignment)) {
            NA_integer_
          } else {
            source_args_transmission_route_id(
              primary_assignment$source_fx_args[[1L]]
            )
          }
          secondary_route_id <- if (is.null(secondary_assignment)) {
            NA_integer_
          } else {
            source_args_transmission_route_id(
              secondary_assignment$source_fx_args[[1L]]
            )
          }
          available_route_ids <- if (nrow(mapping_rows)) {
            as.integer(mapping_rows$transmission_route_id)
          } else {
            integer()
          }
          if (
            is.na(primary_route_id) &&
              assignment_requires_mapping(primary_assignment) &&
              length(available_route_ids)
          ) {
            primary_route_id <- available_route_ids[[1L]]
          }
          if (
            is.na(secondary_route_id) &&
              assignment_requires_mapping(secondary_assignment)
          ) {
            secondary_candidates <- setdiff(
              available_route_ids,
              primary_route_id
            )
            if (length(secondary_candidates)) {
              secondary_route_id <- secondary_candidates[[1L]]
            }
          }
          preferred_transmission_route_id(
            if (is.na(primary_route_id)) NULL else primary_route_id
          )
          preferred_secondary_transmission_route_id(
            if (is.na(secondary_route_id)) NULL else secondary_route_id
          )
          updateCheckboxInput(
            session,
            "source_secondary_enabled",
            value = !is.null(secondary_assignment)
          )
          source_args_existing(
            if (is.null(primary_assignment)) {
              NA_character_
            } else {
              primary_assignment$source_fx_args
            }
          )
          source_args_existing_source(
            if (is.null(primary_assignment)) {
              NA_character_
            } else {
              as.character(primary_assignment$source_fx)
            }
          )
          updateSelectizeInput(
            session,
            "source_fx",
            selected = if (is.null(primary_assignment)) {
              character(0)
            } else {
              primary_assignment$source_fx
            }
          )
          updateCheckboxInput(
            session,
            "source_active",
            value = is.null(primary_assignment) ||
              isTRUE(primary_assignment$active)
          )
          updateCheckboxInput(
            session,
            "source_fetch_enabled",
            value = !is.null(primary_assignment) &&
              !is.na(primary_assignment$fetch_priority)
          )
          updateNumericInput(
            session,
            "source_fetch_priority",
            value = if (
              is.null(primary_assignment) ||
                is.na(primary_assignment$fetch_priority)
            ) {
              1
            } else {
              primary_assignment$fetch_priority
            }
          )
          updateCheckboxInput(
            session,
            "source_sync_enabled",
            value = !is.null(primary_assignment) &&
              !is.na(primary_assignment$synchronize_priority)
          )
          updateNumericInput(
            session,
            "source_sync_priority",
            value = if (
              is.null(primary_assignment) ||
                is.na(primary_assignment$synchronize_priority)
            ) {
              1
            } else {
              primary_assignment$synchronize_priority
            }
          )
          source_args_secondary_existing(
            if (is.null(secondary_assignment)) {
              NA_character_
            } else {
              secondary_assignment$source_fx_args
            }
          )
          source_args_secondary_existing_source(
            if (is.null(secondary_assignment)) {
              NA_character_
            } else {
              as.character(secondary_assignment$source_fx)
            }
          )
          updateSelectizeInput(
            session,
            "source_fx_secondary",
            selected = if (is.null(secondary_assignment)) {
              character(0)
            } else {
              secondary_assignment$source_fx
            }
          )
          updateCheckboxInput(
            session,
            "source_secondary_active",
            value = is.null(secondary_assignment) ||
              isTRUE(secondary_assignment$active)
          )
          updateCheckboxInput(
            session,
            "source_secondary_fetch_enabled",
            value = !is.null(secondary_assignment) &&
              !is.na(secondary_assignment$fetch_priority)
          )
          updateNumericInput(
            session,
            "source_secondary_fetch_priority",
            value = if (
              is.null(secondary_assignment) ||
                is.na(secondary_assignment$fetch_priority)
            ) {
              2
            } else {
              secondary_assignment$fetch_priority
            }
          )
          updateCheckboxInput(
            session,
            "source_secondary_sync_enabled",
            value = !is.null(secondary_assignment) &&
              !is.na(secondary_assignment$synchronize_priority)
          )
          updateNumericInput(
            session,
            "source_secondary_sync_priority",
            value = if (
              is.null(secondary_assignment) ||
                is.na(secondary_assignment$synchronize_priority)
            ) {
              1
            } else {
              secondary_assignment$synchronize_priority
            }
          )
          updateTextAreaInput(
            session,
            "note",
            value = ifelse(is.na(details$note), "", details$note)
          )
        } else {
          showNotification(
            "Selected timeseries not found in the database.",
            type = "error"
          )
        }
      } else {
        selected_tsid(NULL)
        qc_assignments_load_error(NULL)
        qc_assignments_draft(list())
        qc_preview_result(NULL)
        pending_transmission_mapping(NULL)
        preferred_transmission_route_id(NULL)
        preferred_secondary_transmission_route_id(NULL)
        updateCheckboxInput(
          session,
          "source_secondary_enabled",
          value = FALSE
        )
        source_args_existing(NA_character_)
        source_args_existing_source(NA_character_)
        source_args_secondary_existing(NA_character_)
        source_args_secondary_existing_source(NA_character_)
      }
    })

    ### Observe the owner selectizeInput for new owners. If owner exists, find associated agreements and update selectizeInput ############
    observeEvent(
      input$default_owner,
      {
        resolved <- resolve_selectize_lookup_values(
          input$default_owner,
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        )
        pending_default_owner_selection(resolved$existing_selection)

        if (!length(resolved$submitted_values)) {
          pending_default_owner_new(NULL)
          return()
        }

        if (length(resolved$new_values)) {
          pending_default_owner_new(resolved$last_new_value)
          showModal(
            modalDialog(
              title = "Add new owner",
              textInput(
                ns("owner_name"),
                "Owner name",
                value = resolved$last_new_value
              ),
              textInput(ns("owner_name_fr"), "Owner name French (optional)"),
              textInput(ns("contact_name"), "Contact name (optional)"),
              textInput(ns("contact_phone"), "Contact phone (optional)"),
              textInput(ns("contact_email"), "Contact email (optional)"),
              textInput(
                ns("contact_note"),
                "Contact note (optional, for context)"
              ),
              footer = tagList(
                actionButton(ns("cancel_add_owner"), "Cancel"),
                actionButton(ns("add_owner"), "Add owner")
              ),
              easyClose = FALSE
            )
          )
          return()
        }

        pending_default_owner_new(NULL)
        if (resolved$used_label_match) {
          update_default_owner_selectize(resolved$existing_selection)
          return()
        } else {
          # Find associated agreements for this owner
          owner_id <- as.numeric(resolved$existing_selection[[1]])
          owner_agreements <- moduleData$owners_agreements[
            moduleData$owners_agreements$organization_id == owner_id,
            "document_id"
          ]
          owner_agreements <- unique(owner_agreements)
          owner_agreements <- owner_agreements[!is.na(owner_agreements)]

          agreements_df <- moduleData$agreements
          agreements_df$name <- as.character(agreements_df$name)

          is_owner <- agreements_df$document_id %in% owner_agreements
          agreements_df <- agreements_df[order(!is_owner, agreements_df$name), ]

          # Create labels with (recommended) for owner agreements
          labels <- ifelse(
            is_owner[match(
              agreements_df$document_id,
              moduleData$agreements$document_id
            )],
            paste0(
              "<b>",
              htmltools::htmlEscape(agreements_df$name),
              " (associated with default owner)</b>"
            ),
            htmltools::htmlEscape(agreements_df$name)
          )

          updateSelectizeInput(
            session,
            "data_sharing_agreement",
            choices = stats::setNames(agreements_df$document_id, labels)
          )
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    observeEvent(
      input$cancel_add_owner,
      {
        update_default_owner_selectize(pending_default_owner_selection())
        pending_default_owner_new(NULL)
        removeModal()
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    observeEvent(
      input$add_owner,
      {
        # Check that mandatory fields are filled in
        if (!isTruthy(input$owner_name)) {
          shinyjs::js$backgroundCol(ns("owner_name"), "#fdd")
          return()
        }
        owner_name <- trimws(input$owner_name)
        existing_id <- match_lookup_id_by_label(
          owner_name,
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        )
        if (length(existing_id)) {
          update_default_owner_selectize(existing_id[[1]])
          pending_default_owner_selection(existing_id[[1]])
          pending_default_owner_new(NULL)
          removeModal()
          showNotification("Existing owner selected.", type = "message")
          return()
        }
        # Add the owner to the database
        df <- data.frame(
          name = owner_name,
          name_fr = if (isTruthy(input$owner_name_fr)) {
            trimws(input$owner_name_fr)
          } else {
            NA
          },
          contact_name = if (isTruthy(input$contact_name)) {
            trimws(input$contact_name)
          } else {
            NA
          },
          phone = if (isTruthy(input$contact_phone)) {
            trimws(input$contact_phone)
          } else {
            NA
          },
          email = if (isTruthy(input$contact_email)) {
            trimws(input$contact_email)
          } else {
            NA
          },
          note = if (isTruthy(input$contact_note)) {
            trimws(input$contact_note)
          } else {
            NA
          }
        )
        DBI::dbExecute(
          session$userData$AquaCache,
          "INSERT INTO public.organizations (name, name_fr, contact_name, phone, email, note) VALUES ($1, $2, $3, $4, $5, $6);",
          params = list(
            df$name,
            df$name_fr,
            df$contact_name,
            df$phone,
            df$email,
            df$note
          )
        )

        # Update the moduleData reactiveValues
        moduleData$organizations <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT organization_id, name FROM public.organizations"
        )
        # Update the selectizeInput to the new value
        new_id <- match_lookup_id_by_label(
          df$name,
          moduleData$organizations$organization_id,
          moduleData$organizations$name
        )
        update_default_owner_selectize(new_id)
        pending_default_owner_selection(new_id)
        pending_default_owner_new(NULL)
        showModal(modalDialog(
          "New owner added.",
          easyClose = TRUE
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    # These helpers are sourced into the app environment rather than the
    # package namespace. Bind them locally so the isolated worker environment
    # can copy their definitions and dependencies explicitly.
    share_with_to_array <- share_with_to_array
    timeseries_transmission_mapping <- timeseries_transmission_mapping
    timeseries_sync_transmission_mapping <- timeseries_sync_transmission_mapping

    add_timeseries_worker_env <- YGwater:::mirai_worker_environment(
      helper_names = c(
        "aggregation_step_or",
        "aggregation_step_value",
        "active_deployment_association_rows",
        "deployment_has_signal_rows",
        "get_or_create_location_z_id",
        "insert_aggregation_method_draft",
        "instrument_deployment_assert_no_conflicts",
        "instrument_deployment_plan_from_values",
        "nullable_integer",
        "nullable_numeric",
        "nullable_text",
        "row_has_timeseries",
        "share_with_to_array",
        "timeseries_sync_transmission_mapping",
        "update_timeseries_instrument_association"
      ),
      source_env = environment()
    )

    # Add a new timeseries #############
    # Create an extendedTask to add a new timeseries
    addNewTimeseries <- ExtendedTask$new(
      function(
        config,
        loc,
        sub_loc,
        tz,
        z,
        parameter,
        media,
        matrix_state,
        priority,
        agg_type,
        rate,
        owner,
        note,
        source_assignments,
        qc_assignments,
        allow_empty_initial_fetch,
        transmission_mappings,
        instrument_deployment,
        data,
        share_with,
        default_corrections,
        aggregation_methods
      ) {
        mirai::mirai(
          with(add_timeseries_worker_env, {
            con <- NULL
            transaction_active <- FALSE
            timeseries_saved <- FALSE
            worker_step <- "connecting to the database"
            tryCatch(
              {
                # Make a connection
                con <- YGwater::AquaConnect(
                  name = config$dbName,
                  host = config$dbHost,
                  port = config$dbPort,
                  username = config$dbUser,
                  password = config$dbPass,
                  silent = TRUE
                )
                on.exit(DBI::dbDisconnect(con)) # Disconnect when done

                # start a transaction
                worker_step <- "starting the database transaction"
                DBI::dbBegin(con)
                transaction_active <- TRUE

                if (is.null(sub_loc)) {
                  sub_loc <- NA
                } else if (nzchar(sub_loc)) {
                  sub_loc <- as.numeric(sub_loc)
                } else {
                  sub_loc <- NA
                }

                active_fetch <- source_assignments[
                  source_assignments$active &
                    !is.na(source_assignments$fetch_priority),
                  ,
                  drop = FALSE
                ]
                if (nrow(active_fetch) > 0L) {
                  active_fetch <- active_fetch[
                    order(active_fetch$fetch_priority),
                    ,
                    drop = FALSE
                  ]
                  source_fx <- active_fetch$source_fx[[1L]]
                  if (source_fx == "downloadECCCPrognos") {
                    end_datetime <- NA
                  } else if (source_fx == "downloadNWIS") {
                    # NWIS data is only available from 2007 onwards, and errors if a date in the 1900s or earlier is specified.
                    end_datetime <- "2000-01-01"
                  } else {
                    end_datetime <- "1800-01-01"
                  }
                } else {
                  source_fx <- NA
                  end_datetime <- NA
                }

                z <- nullable_numeric(z)
                worker_step <- "resolving elevation or depth"
                existing_z <- get_or_create_location_z_id(
                  con = con,
                  location_id = loc,
                  sub_location_id = sub_loc,
                  z_value = z
                )

                # Make a new entry to the timeseries table
                worker_step <- "inserting the timeseries"
                new_timeseries <- DBI::dbGetQuery(
                  con,
                  "INSERT INTO continuous.timeseries (location_id, sub_location_id, timezone_daily_calc, z_id, parameter_id, media_id, matrix_state_id, sensor_priority, aggregation_type_id, record_rate, default_owner, share_with, note, end_datetime) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14) ON CONFLICT ON CONSTRAINT timeseries_unique DO NOTHING RETURNING timeseries_id;",
                  params = list(
                    as.numeric(loc),
                    ifelse(is.na(sub_loc), NA, sub_loc),
                    as.numeric(tz),
                    ifelse(is.na(existing_z), NA, existing_z),
                    as.numeric(parameter),
                    as.numeric(media),
                    as.numeric(matrix_state),
                    as.numeric(priority),
                    as.numeric(agg_type),
                    rate,
                    as.numeric(owner),
                    share_with_to_array(share_with),
                    if (nzchar(note)) note else NA,
                    ifelse(is.na(end_datetime), NA, end_datetime)
                  )
                )

                if (nrow(new_timeseries) == 0L) {
                  DBI::dbRollback(con)
                  transaction_active <- FALSE
                  return(list(
                    status = "error",
                    timeseries_id = NA_integer_,
                    message = "A timeseries already exists with this combination. Timeseries must be unique by location, parameter, aggregation type, media, matrix state, record rate, elevation/depth (z), sensor priority, sub-location, and timeseries type. Change at least one of these fields or modify the existing timeseries."
                  ))
                }

                new_timeseries_id <- new_timeseries[1, 1]
                if (identical(source_fx, "downloadECCCPrognos")) {
                  DBI::dbExecute(
                    con,
                    "UPDATE continuous.timeseries SET default_show = FALSE WHERE timeseries_id = $1",
                    params = list(new_timeseries_id)
                  )
                }

                if (length(aggregation_methods) > 0L) {
                  worker_step <- "saving aggregation methods"
                  for (method in aggregation_methods) {
                    insert_aggregation_method_draft(
                      con,
                      new_timeseries_id,
                      method
                    )
                  }
                }

                if (nrow(source_assignments) > 0L) {
                  worker_step <- "saving source adapter settings"
                  for (row_idx in seq_len(nrow(source_assignments))) {
                    DBI::dbExecute(
                      con,
                      "INSERT INTO continuous.timeseries_source_adapters (
                       timeseries_id, source_fx, source_fx_args,
                       fetch_priority, synchronize_priority, active
                     ) VALUES ($1, $2, $3::jsonb, $4, $5, $6)",
                      params = list(
                        new_timeseries_id,
                        source_assignments$source_fx[[row_idx]],
                        source_assignments$source_fx_args[[row_idx]],
                        source_assignments$fetch_priority[[row_idx]],
                        source_assignments$synchronize_priority[[row_idx]],
                        source_assignments$active[[row_idx]]
                      )
                    )
                  }
                }

                if (nrow(qc_assignments) > 0L) {
                  worker_step <- "saving quality control settings"
                  AquaCache::setTimeseriesQCRules(
                    con,
                    new_timeseries_id,
                    qc_assignments
                  )
                }

                worker_step <- "saving transmission mappings"
                timeseries_sync_transmission_mapping(
                  con = con,
                  timeseries_id = new_timeseries_id,
                  mapping = transmission_mappings
                )

                worker_step <- "saving the instrument association"
                update_timeseries_instrument_association(
                  con = con,
                  timeseries_id = new_timeseries_id,
                  deployment_metadata_id = instrument_deployment
                )

                if (
                  !is.null(default_corrections) &&
                    nrow(default_corrections) > 0
                ) {
                  worker_step <- "saving automatic corrections"
                  for (row_idx in seq_len(nrow(default_corrections))) {
                    DBI::dbExecute(
                      con,
                      paste(
                        "INSERT INTO continuous.corrections",
                        "(timeseries_id, start_datetime, end_datetime, correction_type,",
                        " value1, value2, timestep_window, equation)",
                        "VALUES ($1, $2, $3, $4, $5, $6, NULL, NULL)"
                      ),
                      params = list(
                        as.integer(new_timeseries_id),
                        default_corrections$start_dt[[row_idx]],
                        default_corrections$end_dt[[row_idx]],
                        as.integer(default_corrections$correction_type[[
                          row_idx
                        ]]),
                        as.numeric(default_corrections$value1[[row_idx]]),
                        if (is.na(default_corrections$value2[[row_idx]])) {
                          NA_real_
                        } else {
                          as.numeric(default_corrections$value2[[row_idx]])
                        }
                      )
                    )
                  }
                }

                # Commit configuration before external network work. A temporary
                # provider failure must not erase a valid timeseries and mapping.
                worker_step <- "committing the timeseries configuration"
                DBI::dbCommit(con)
                transaction_active <- FALSE
                timeseries_saved <- TRUE

                if (identical(source_fx, "downloadECCCPrognos")) {
                  forecasts <- AquaCache::updateECCCPrognos(
                    con = con,
                    timeseries_ids = new_timeseries_id
                  )
                  saved <- sum(forecasts$rows_written, na.rm = TRUE)
                  return(list(
                    status = if (saved > 0L) "saved_data" else "saved_no_data",
                    timeseries_id = as.integer(new_timeseries_id),
                    message = sprintf(
                      "Forecast timeseries configured. %s forecast value(s) were saved.",
                      saved
                    )
                  ))
                }

                # Fetch historical data if source_fx is provided.
                if (!is.na(source_fx)) {
                  AquaCache::getNewContinuous(
                    con = con,
                    timeseries_id = new_timeseries_id
                  )
                  new_start <- DBI::dbGetQuery(
                    con,
                    "SELECT MIN(datetime) FROM continuous.measurements_continuous WHERE timeseries_id = $1",
                    params = list(new_timeseries_id)
                  )[1, 1]
                  # If new_start is NA if means there's no data, so set it to end_datetime
                  if (!is.na(new_start)) {
                    DBI::dbExecute(
                      con,
                      "UPDATE continuous.timeseries SET start_datetime = $1 WHERE timeseries_id = $2",
                      params = list(new_start, new_timeseries_id)
                    )
                  }

                  # Now conditionally check for HYDAT historical data
                  if (source_fx == "downloadWSC") {
                    param_name <- data$parameters[
                      data$parameters$parameter_id == parameter,
                      "param_name"
                    ]
                    if (param_name %in% c("water level", "water flow")) {
                      suppressMessages(AquaCache::update_hydat(
                        timeseries_id = new_timeseries_id,
                        force_update = TRUE,
                        con = con
                      ))
                    }
                  }

                  # Ensure that there are records in measurements_continuous and/or measurements_calculated_daily
                  mcd <- DBI::dbGetQuery(
                    con,
                    "SELECT MIN(date) FROM continuous.measurements_calculated_daily WHERE timeseries_id = $1",
                    params = list(new_timeseries_id)
                  )[1, 1]
                  mc <- DBI::dbGetQuery(
                    con,
                    "SELECT MIN(datetime) FROM continuous.measurements_continuous WHERE timeseries_id = $1",
                    params = list(new_timeseries_id)
                  )[1, 1]

                  if (is.na(mcd) && is.na(mc)) {
                    return(list(
                      status = "saved_no_data",
                      timeseries_id = as.integer(new_timeseries_id),
                      message = if (isTRUE(allow_empty_initial_fetch)) {
                        paste(
                          "Timeseries configuration was saved. The source had",
                          "no measurements available in the current retrieval",
                          "window."
                        )
                      } else {
                        paste(
                          "Timeseries configuration was saved, but the source",
                          "returned no measurements. Verify its arguments."
                        )
                      }
                    ))
                  }
                  return(list(
                    status = "saved_data",
                    timeseries_id = as.integer(new_timeseries_id),
                    message = "Timeseries and initial measurements were saved."
                  ))
                } else {
                  return(list(
                    status = "saved_no_source",
                    timeseries_id = as.integer(new_timeseries_id),
                    message = "Timeseries was saved without an automatic source."
                  ))
                }
              },
              error = function(e) {
                if (
                  isTRUE(transaction_active) &&
                    !is.null(con) &&
                    DBI::dbIsValid(con)
                ) {
                  try(DBI::dbRollback(con), silent = TRUE)
                }
                if (timeseries_saved) {
                  return(list(
                    status = "saved_fetch_failed",
                    timeseries_id = as.integer(new_timeseries_id),
                    message = paste(
                      "Timeseries configuration was saved, but the initial",
                      "fetch failed:",
                      conditionMessage(e)
                    )
                  ))
                } else {
                  return(list(
                    status = "error",
                    timeseries_id = NA_integer_,
                    message = sprintf(
                      "Could not add the timeseries while %s. %s",
                      worker_step,
                      conditionMessage(e)
                    )
                  ))
                }
              }
            )
          }),
          config = config,
          loc = loc,
          sub_loc = sub_loc,
          tz = tz,
          z = z,
          parameter = parameter,
          media = media,
          matrix_state = matrix_state,
          priority = priority,
          agg_type = agg_type,
          rate = rate,
          owner = owner,
          note = note,
          source_assignments = source_assignments,
          qc_assignments = qc_assignments,
          allow_empty_initial_fetch = allow_empty_initial_fetch,
          transmission_mappings = transmission_mappings,
          instrument_deployment = instrument_deployment,
          data = data,
          share_with = share_with,
          default_corrections = default_corrections,
          aggregation_methods = aggregation_methods,
          add_timeseries_worker_env = add_timeseries_worker_env,
          .compute = "YGwater_aqualink"
        )
      } # end of ExtendedTask$new
    ) |>
      bslib::bind_task_button("add_timeseries")
    # End of ExtendedTask$new

    notify_add_timeseries_error <- function(message) {
      showNotification(
        message,
        id = ns("add_timeseries_error"),
        type = "error",
        duration = NULL,
        session = session
      )
    }

    submit_new_timeseries <- function() {
      if (!identical(input$mode, "add")) {
        stop("Select 'Add new' mode to add a timeseries.", call. = FALSE)
      }

      required_fields <- c(
        location = "Location",
        tz = "Timezone for daily aggregation",
        parameter = "Parameter",
        media = "Media",
        matrix_state = "Matrix state",
        aggregation_type = "Aggregation type",
        record_rate = "Rough record rate",
        sensor_priority = "Sensor priority",
        default_owner = "Default owner"
      )
      missing_fields <- vapply(
        names(required_fields),
        function(id) is.na(nullable_text(input[[id]])),
        logical(1)
      )
      if (any(missing_fields)) {
        notify_add_timeseries_error(tagList(
          tags$p(
            class = "mb-1",
            "Complete these required fields to add the timeseries."
          ),
          tags$ul(
            class = "mb-0",
            lapply(unname(required_fields[missing_fields]), tags$li)
          )
        ))
        return()
      }

      owner_ids <- as.character(moduleData$organizations$organization_id)
      if (!nullable_text(input$default_owner) %in% owner_ids) {
        stop(
          "Select an existing Default owner or finish adding the new owner.",
          call. = FALSE
        )
      }

      matrix_state_error <- validate_timeseries_matrix_state(
        parameter_id = input$parameter,
        media_id = input$media,
        matrix_state_id = input$matrix_state
      )
      if (!is.null(matrix_state_error)) {
        stop(matrix_state_error, call. = FALSE)
      }

      methods_to_save <- pending_aggregation_methods()
      if (length(methods_to_save) > 0L) {
        parent_aggregation_type_id <- nullable_integer(input$aggregation_type)
        parent_aggregation_type <- if (is.na(parent_aggregation_type_id)) {
          moduleData$aggregation_types[0, , drop = FALSE]
        } else {
          moduleData$aggregation_types[
            moduleData$aggregation_types$aggregation_type_id ==
              parent_aggregation_type_id,
            ,
            drop = FALSE
          ]
        }
        if (
          nrow(parent_aggregation_type) != 1L ||
            identical(
              tolower(trimws(parent_aggregation_type$aggregation_type[[1L]])),
              "instantaneous"
            )
        ) {
          stop(
            "Instantaneous timeseries cannot have value derivation methods.",
            call. = FALSE
          )
        }

        methods_match_aggregation <- vapply(
          methods_to_save,
          function(method) {
            steps <- method$steps
            if (!is.list(steps) || length(steps) == 0L) {
              return(FALSE)
            }
            step_keys <- vapply(
              steps,
              function(step) as.character(step$key),
              character(1)
            )
            referenced_keys <- unlist(
              lapply(steps, function(step) {
                links <- step$inputs
                if (is.null(links) || length(links) == 0L) {
                  return(character(0))
                }
                vapply(
                  links,
                  function(link) as.character(link$step_key),
                  character(1)
                )
              }),
              use.names = FALSE
            )
            terminal <- which(!step_keys %in% referenced_keys)
            length(terminal) == 1L &&
              identical(
                suppressWarnings(as.integer(
                  steps[[terminal[[1L]]]]$aggregation_type_id
                )),
                parent_aggregation_type_id
              )
          },
          logical(1)
        )
        if (!all(methods_match_aggregation)) {
          stop(
            "Each staged method must end with the aggregation type currently selected. ",
            "Reopen the methods to adjust them, or clear the staged methods before saving.",
            call. = FALSE
          )
        }
      }

      if (current_z_has_input() && is.na(current_z_value())) {
        stop("Elevation/depth must be numeric.", call. = FALSE)
      }

      selected_source_fx <- nullable_text(input$source_fx)
      if (
        !is.na(selected_source_fx) &&
          is.null(current_adapter_capability())
      ) {
        stop(
          "Source function '",
          selected_source_fx,
          "' is not enabled in the source-adapter registry.",
          call. = FALSE
        )
      }
      selected_secondary_source_fx <- if (
        isTRUE(
          input$source_secondary_enabled
        )
      ) {
        nullable_text(input$source_fx_secondary)
      } else {
        NA_character_
      }
      if (
        !is.na(selected_secondary_source_fx) &&
          is.null(secondary_adapter_capability())
      ) {
        stop(
          "Secondary source function '",
          selected_secondary_source_fx,
          "' is not enabled in the source-adapter registry.",
          call. = FALSE
        )
      }

      source_assignments <- collect_source_assignments()
      qc_assignments <- collect_qc_assignments()
      transmission_mappings <- current_transmission_mappings_input()
      default_corrections <- build_default_corrections()

      # Call the extendedTask to add a new timeseries
      fetch_source <- if (nrow(source_assignments)) {
        fetch_rows <- source_assignments[
          source_assignments$active &
            !is.na(source_assignments$fetch_priority),
          ,
          drop = FALSE
        ]
        if (nrow(fetch_rows)) {
          fetch_rows <- fetch_rows[
            order(fetch_rows$fetch_priority),
            ,
            drop = FALSE
          ]
          fetch_rows$source_fx[[1L]]
        } else {
          NA_character_
        }
      } else {
        NA_character_
      }
      capability <- if (is.na(fetch_source)) {
        NULL
      } else {
        timeseries_source_adapter_capability(
          moduleData$source_adapters,
          fetch_source
        )
      }
      submitted_aggregation_methods(methods_to_save)
      addNewTimeseries$invoke(
        config = session$userData$config,
        loc = input$location,
        sub_loc = input$sub_location,
        tz = input$tz,
        z = current_z_value(),
        parameter = input$parameter,
        media = input$media,
        matrix_state = input$matrix_state,
        priority = input$sensor_priority,
        agg_type = input$aggregation_type,
        rate = input$record_rate,
        owner = input$default_owner,
        note = input$note,
        source_assignments = source_assignments,
        qc_assignments = qc_assignments,
        allow_empty_initial_fetch = !is.null(capability) &&
          isTRUE(capability$allow_empty_initial_fetch[[1]]),
        transmission_mappings = transmission_mappings,
        instrument_deployment = input$instrument_deployment,
        data = reactiveValuesToList(moduleData),
        share_with = input$share_with,
        default_corrections = default_corrections,
        aggregation_methods = methods_to_save
      )
    }

    observeEvent(input$add_timeseries, {
      removeNotification(ns("add_timeseries_error"), session = session)
      tryCatch(
        submit_new_timeseries(),
        error = function(e) {
          submitted_aggregation_methods(NULL)
          message <- conditionMessage(e)
          if (!nzchar(message)) {
            message <- "The form is still loading. Wait for the fields to finish loading and try again."
          }
          notify_add_timeseries_error(message)
        }
      )
    })

    observeEvent(addNewTimeseries$status(), {
      status <- addNewTimeseries$status()
      if (identical(status, "error")) {
        submitted_aggregation_methods(NULL)
        notify_add_timeseries_error(
          "The add timeseries task did not return a result. Check the timeseries list before retrying."
        )
        return()
      }
      if (!identical(status, "success")) {
        return()
      }
      result <- addNewTimeseries$result()
      if (
        !is.list(result) ||
          !isTruthy(result$status)
      ) {
        submitted_aggregation_methods(NULL)
        notify_add_timeseries_error(
          "The timeseries task returned an invalid result."
        )
        return()
      }
      if (identical(result$status, "error")) {
        submitted_aggregation_methods(NULL)
        notify_add_timeseries_error(result$message)
        return()
      }

      if (identical(result$status, "saved_data")) {
        showNotification(
          paste0(result$message, " Timeseries ID: ", result$timeseries_id, "."),
          type = "message",
          duration = 10
        )
      } else if (identical(result$status, "saved_no_source")) {
        showNotification(
          paste0(result$message, " Timeseries ID: ", result$timeseries_id, "."),
          type = "warning",
          duration = 10
        )
      } else {
        showNotification(
          paste0(
            result$message,
            " Timeseries ID: ",
            result$timeseries_id,
            ". The configuration remains available for retry."
          ),
          type = "warning",
          duration = 15
        )
      }

      submitted_methods <- submitted_aggregation_methods()
      if (
        !is.null(submitted_methods) &&
          identical(pending_aggregation_methods(), submitted_methods)
      ) {
        pending_aggregation_methods(list())
      }
      submitted_aggregation_methods(NULL)

      getModuleData()
      qc_assignments_draft(list())
      qc_preview_result(NULL)
      pending_transmission_mapping(NULL)
      preferred_transmission_route_id(NULL)
      preferred_secondary_transmission_route_id(NULL)
      discovery_draft(NULL)

      # Reset all fields
      updateSelectizeInput(session, "location", selected = character(0))
      updateSelectizeInput(session, "sub_location", selected = character(0))
      updateSelectizeInput(session, "tz", selected = -7)
      updateSelectizeInput(session, "z", selected = character(0))
      updateSelectizeInput(session, "parameter", selected = character(0))
      updateSelectizeInput(session, "media", selected = character(0))
      update_matrix_state_selectize(selected = NA_integer_)
      updateSelectizeInput(
        session,
        "aggregation_type",
        selected = character(0)
      )
      updateTextInput(session, "record_rate", value = "")
      updateSelectizeInput(session, "sensor_priority", selected = 1)
      updateSelectizeInput(session, "default_owner", selected = character(0))
      updateSelectizeInput(
        session,
        "data_sharing_agreement",
        selected = character(0)
      )
      updateSelectizeInput(session, "share_with", selected = "public_reader")
      updateSelectizeInput(session, "source_fx", selected = character(0))
      source_args_existing(NA_character_)
      source_args_existing_source(NA_character_)
      updateSelectizeInput(
        session,
        "source_fx_secondary",
        selected = character(0)
      )
      updateCheckboxInput(
        session,
        "source_secondary_enabled",
        value = FALSE
      )
      source_args_secondary_existing(NA_character_)
      source_args_secondary_existing_source(NA_character_)
      updateCheckboxInput(session, "source_active", value = TRUE)
      updateCheckboxInput(session, "source_fetch_enabled", value = TRUE)
      updateNumericInput(session, "source_fetch_priority", value = 1)
      updateCheckboxInput(session, "source_sync_enabled", value = TRUE)
      updateNumericInput(session, "source_sync_priority", value = 1)
      updateCheckboxInput(session, "source_secondary_active", value = TRUE)
      updateCheckboxInput(
        session,
        "source_secondary_fetch_enabled",
        value = FALSE
      )
      updateNumericInput(
        session,
        "source_secondary_fetch_priority",
        value = 2
      )
      updateCheckboxInput(
        session,
        "source_secondary_sync_enabled",
        value = TRUE
      )
      updateNumericInput(
        session,
        "source_secondary_sync_priority",
        value = 1
      )
      updateCheckboxInput(session, "add_trim_correction", value = FALSE)
      updateNumericInput(session, "trim_value_min", value = NA)
      updateNumericInput(session, "trim_value_max", value = NA)
      updateCheckboxInput(
        session,
        "add_offset_linear_correction",
        value = FALSE
      )
      updateNumericInput(session, "offset_linear_value", value = NA)
      updateSelectizeInput(
        session,
        "instrument_deployment",
        selected = character(0)
      )
      updateTextAreaInput(session, "note", value = "")
    })

    fetch_modified_task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          con <- NULL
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
              result <- if (identical(source_fx, "downloadECCCPrognos")) {
                AquaCache::updateECCCPrognos(
                  con = con,
                  timeseries_ids = timeseries_id
                )
              } else {
                AquaCache::getNewContinuous(
                  con = con,
                  timeseries_id = timeseries_id
                )
              }
              list(ok = TRUE, result = result)
            },
            error = function(error) {
              list(ok = FALSE, message = conditionMessage(error))
            }
          )
        },
        config = request$config,
        timeseries_id = request$timeseries_id,
        source_fx = request$source_fx,
        .compute = "YGwater_aqualink"
      )
    })

    observeEvent(fetch_modified_task$result(), {
      result <- fetch_modified_task$result()
      if (is.null(result)) {
        return()
      }
      if (!isTRUE(result$ok)) {
        showNotification(
          paste(
            "Timeseries configuration was saved, but the source fetch",
            "failed:",
            result$message
          ),
          type = "warning",
          duration = 15
        )
        return()
      }

      fetch_result <- result$result
      added <- if (
        is.data.frame(fetch_result) &&
          "rows_added" %in% names(fetch_result)
      ) {
        sum(fetch_result$rows_added, na.rm = TRUE)
      } else {
        NA_integer_
      }
      showNotification(
        if (is.na(added)) {
          paste(
            "Timeseries updated and the source fetch completed.",
            "Review synchronization history for details."
          )
        } else {
          paste(
            "Timeseries updated and source fetch completed:",
            added,
            "new measurement(s)."
          )
        },
        type = "message",
        duration = 10
      )
    })

    fetch_modified_timeseries <- function(timeseries_id, source_fx) {
      config <- session$userData$config[c(
        "dbName",
        "dbHost",
        "dbPort",
        "dbUser",
        "dbPass"
      )]
      fetch_modified_task$invoke(list(
        config = config,
        timeseries_id = timeseries_id,
        source_fx = source_fx
      ))
      invisible(NULL)
    }

    # Modify existing timeseries ###############
    observeEvent(
      input$modify_timeseries,
      {
        required_errors <- c(
          if (!isTruthy(input$location)) "Please select a location.",
          if (!isTruthy(input$parameter)) "Please select a parameter.",
          if (!isTruthy(input$media)) "Please select a media type.",
          if (!isTruthy(input$matrix_state)) "Please select a matrix state.",
          if (!isTruthy(input$aggregation_type)) {
            "Please select an aggregation type."
          },
          if (!isTruthy(input$default_owner)) {
            "Please select a default owner."
          },
          if (!isTruthy(input$sensor_priority)) {
            "Please select a sensor priority."
          }
        )
        if (length(required_errors) > 0) {
          showNotification(
            required_errors[[1]],
            type = "error",
            duration = 8
          )
          return()
        }

        matrix_state_error <- validate_timeseries_matrix_state(
          parameter_id = input$parameter,
          media_id = input$media,
          matrix_state_id = input$matrix_state
        )
        if (!is.null(matrix_state_error)) {
          showNotification(
            matrix_state_error,
            type = "error",
            duration = 8
          )
          return()
        }

        if (input$mode != "modify") {
          # This is an error: show the user a notification to select 'modify' mode
          showNotification(
            "Please select 'Modify existing' mode to modify a timeseries.",
            type = "error",
            duration = 8
          )
          return()
        }

        if (current_z_has_input() && is.na(current_z_value())) {
          showNotification(
            "Elevation/depth must be numeric.",
            type = "error",
            duration = 8
          )
          return()
        }

        selected_source_fx <- nullable_text(input$source_fx)
        if (
          !is.na(selected_source_fx) &&
            is.null(current_adapter_capability())
        ) {
          showNotification(
            paste0(
              "Source function '",
              selected_source_fx,
              "' is not enabled in the source-adapter registry."
            ),
            type = "error",
            duration = 8
          )
          return()
        }

        # If we are modifying an existing timeseries, we need to check if it exists
        selected_row <- input$ts_table_rows_selected
        if (is.null(selected_row) || length(selected_row) != 1) {
          showNotification(
            "Please select a single timeseries to modify.",
            type = "error",
            duration = 8
          )
          return()
        }
        tsid <- moduleData$timeseries_display[selected_row, "timeseries_id"]
        existing_assignment_count <- sum(
          moduleData$timeseries_source_assignments$timeseries_id == tsid
        )
        if (existing_assignment_count > 2L) {
          showNotification(
            "This editor supports two assignments and will not overwrite a timeseries that currently has more than two.",
            type = "error",
            duration = 10
          )
          return()
        }
        selected_timeseries <- moduleData$timeseries[
          moduleData$timeseries$timeseries_id == tsid,
        ]
        # Check if the timeseries already exists
        existing_timeseries <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT * FROM continuous.timeseries WHERE timeseries_id = $1;",
          params = list(selected_timeseries$timeseries_id)
        )
        if (nrow(existing_timeseries) == 0) {
          showNotification(
            "Selected timeseries does not exist in the database.",
            type = "error",
            duration = 8
          )
          return()
        }
        selected_secondary_source_fx <- if (
          isTRUE(
            input$source_secondary_enabled
          )
        ) {
          nullable_text(input$source_fx_secondary)
        } else {
          NA_character_
        }
        if (
          !is.na(selected_secondary_source_fx) &&
            is.null(secondary_adapter_capability())
        ) {
          showNotification(
            paste0(
              "Secondary source function '",
              selected_secondary_source_fx,
              "' is not enabled in the source-adapter registry."
            ),
            type = "error",
            duration = 8
          )
          return()
        }

        input_source_assignments <- tryCatch(
          collect_source_assignments(),
          error = function(e) {
            showNotification(e$message, type = "error", duration = 8)
            NULL
          }
        )
        if (is.null(input_source_assignments)) {
          return()
        }

        input_qc_assignments <- tryCatch(
          collect_qc_assignments(),
          error = function(e) {
            showNotification(
              conditionMessage(e),
              type = "error",
              duration = 8
            )
            NULL
          }
        )
        if (is.null(input_qc_assignments)) {
          return()
        }

        transmission_mappings <- tryCatch(
          current_transmission_mappings_input(),
          error = function(e) {
            showNotification(
              conditionMessage(e),
              type = "error",
              duration = 10
            )
            structure(list(), class = "transmission_mapping_error")
          }
        )
        if (inherits(transmission_mappings, "transmission_mapping_error")) {
          return()
        }
        existing_mapping_rows <- timeseries_transmission_mapping(
          session$userData$AquaCache,
          selected_timeseries$timeseries_id
        )
        existing_source_assignments <-
          moduleData$timeseries_source_assignments[
            moduleData$timeseries_source_assignments$timeseries_id ==
              selected_timeseries$timeseries_id,
            c(
              "source_fx",
              "source_fx_args",
              "fetch_priority",
              "synchronize_priority",
              "active"
            ),
            drop = FALSE
          ]
        assignment_signature <- function(x) {
          if (!nrow(x)) {
            return("[]")
          }
          x <- x[
            order(
              ifelse(is.na(x$fetch_priority), 32767, x$fetch_priority),
              ifelse(
                is.na(x$synchronize_priority),
                32767,
                x$synchronize_priority
              ),
              x$source_fx
            ),
            ,
            drop = FALSE
          ]
          as.character(jsonlite::toJSON(x, dataframe = "rows", na = "null"))
        }
        fetch_after_update <- (!identical(
          assignment_signature(input_source_assignments),
          assignment_signature(existing_source_assignments)
        ) ||
          !same_transmission_mappings(
            transmission_mappings,
            existing_mapping_rows
          ))

        # If it exists, update the timeseries
        DBI::dbBegin(session$userData$AquaCache)

        tryCatch(
          {
            input_location_id <- nullable_integer(input$location)
            input_sub_location_id <- nullable_integer(input$sub_location)
            selected_timeseries_id <- nullable_integer(
              selected_timeseries$timeseries_id
            )
            input_parameter_id <- nullable_integer(input$parameter)
            input_media_id <- nullable_integer(input$media)
            input_matrix_state_id <- nullable_integer(input$matrix_state)
            input_aggregation_type_id <- nullable_integer(
              input$aggregation_type
            )
            input_sensor_priority <- nullable_integer(input$sensor_priority)
            input_default_owner <- nullable_integer(input$default_owner)
            input_data_sharing_agreement_id <- nullable_integer(
              input$data_sharing_agreement
            )
            input_record_rate <- nullable_text(input$record_rate)
            active_fetch <- input_source_assignments[
              input_source_assignments$active &
                !is.na(input_source_assignments$fetch_priority),
              ,
              drop = FALSE
            ]
            input_source_fx <- if (nrow(active_fetch)) {
              active_fetch <- active_fetch[
                order(active_fetch$fetch_priority),
                ,
                drop = FALSE
              ]
              active_fetch$source_fx[[1L]]
            } else {
              NA_character_
            }
            input_note <- nullable_text(input$note)
            input_z_value <- current_z_value()
            input_share_with_values <- if (
              is.null(input$share_with) || !length(input$share_with)
            ) {
              character(0)
            } else {
              as.character(input$share_with)
            }

            if (
              !same_nullable_integer(
                input_location_id,
                selected_timeseries$location_id
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE continuous.timeseries SET location_id = $1 WHERE timeseries_id = $2;",
                params = list(input_location_id, selected_timeseries_id)
              )
            }

            if (
              !same_nullable_integer(
                input_sub_location_id,
                selected_timeseries$sub_location_id
              )
            ) {
              if (is.na(input_sub_location_id)) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET sub_location_id = NULL WHERE timeseries_id = $1;",
                  params = list(selected_timeseries_id)
                )
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET sub_location_id = $1 WHERE timeseries_id = $2;",
                  params = list(
                    input_sub_location_id,
                    selected_timeseries_id
                  )
                )
              }
            }

            refresh_daily_stats <- FALSE
            if (input$tz != selected_timeseries$timezone_daily_calc) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE continuous.timeseries SET timezone_daily_calc = $1 WHERE timeseries_id = $2;",
                params = list(input$tz, selected_timeseries$timeseries_id)
              )
              refresh_daily_stats <- TRUE
            }

            if (!is.na(input_z_value)) {
              target_z_id <- get_or_create_location_z_id(
                con = session$userData$AquaCache,
                location_id = input_location_id,
                sub_location_id = input_sub_location_id,
                z_value = input_z_value
              )

              if (
                !same_nullable_integer(target_z_id, selected_timeseries$z_id) ||
                  !same_nullable_integer(
                    input_location_id,
                    selected_timeseries$location_id
                  ) ||
                  !same_nullable_integer(
                    input_sub_location_id,
                    selected_timeseries$sub_location_id
                  ) ||
                  !same_nullable_numeric(input_z_value, selected_timeseries$z)
              ) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET z_id = $1 WHERE timeseries_id = $2",
                  params = list(target_z_id, selected_timeseries$timeseries_id)
                )
              }
            } else {
              if (!is.na(selected_timeseries$z_id)) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET z_id = NULL WHERE timeseries_id = $1",
                  params = list(selected_timeseries_id)
                )
              }
            }

            if (
              !same_nullable_integer(
                input_parameter_id,
                selected_timeseries$parameter_id
              ) ||
                !same_nullable_integer(
                  input_media_id,
                  selected_timeseries$media_id
                ) ||
                !same_nullable_integer(
                  input_matrix_state_id,
                  selected_timeseries$matrix_state_id
                )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                paste(
                  "UPDATE continuous.timeseries",
                  "SET parameter_id = $1, media_id = $2, matrix_state_id = $3",
                  "WHERE timeseries_id = $4"
                ),
                params = list(
                  input_parameter_id,
                  input_media_id,
                  input_matrix_state_id,
                  selected_timeseries_id
                )
              )
            }

            if (
              !same_nullable_integer(
                input_aggregation_type_id,
                selected_timeseries$aggregation_type_id
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE continuous.timeseries SET aggregation_type_id = $1 WHERE timeseries_id = $2",
                params = list(
                  input_aggregation_type_id,
                  selected_timeseries_id
                )
              )
            }

            if (
              !same_nullable_text(
                input_record_rate,
                selected_timeseries$record_rate
              )
            ) {
              if (!is.na(input_record_rate)) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET record_rate = $1 WHERE timeseries_id = $2",
                  params = list(
                    input_record_rate,
                    selected_timeseries_id
                  )
                )
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET record_rate = NULL WHERE timeseries_id = $1",
                  params = list(selected_timeseries_id)
                )
              }
            }

            if (
              !same_nullable_integer(
                input_sensor_priority,
                selected_timeseries$sensor_priority
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE continuous.timeseries SET sensor_priority = $1 WHERE timeseries_id = $2",
                params = list(
                  input_sensor_priority,
                  selected_timeseries_id
                )
              )
            }

            # Changes to default_owner
            if (
              !same_nullable_integer(
                input_default_owner,
                selected_timeseries$default_owner
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE continuous.timeseries SET default_owner = $1 WHERE timeseries_id = $2",
                params = list(
                  input_default_owner,
                  selected_timeseries_id
                )
              )
            }

            # Changes to data sharing agreement
            if (
              !same_nullable_integer(
                input_data_sharing_agreement_id,
                selected_timeseries$default_data_sharing_agreement_id
              )
            ) {
              if (is.na(input_data_sharing_agreement_id)) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET default_data_sharing_agreement_id = NULL WHERE timeseries_id = $1",
                  params = list(selected_timeseries_id)
                )
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET default_data_sharing_agreement_id = $1 WHERE timeseries_id = $2",
                  params = list(
                    input_data_sharing_agreement_id,
                    selected_timeseries_id
                  )
                )
              }
            }

            # Changes to share_with
            parsed_exist_share_with <- array_to_text(
              selected_timeseries$share_with
            )
            parsed_exist_share_with <- if (
              is.null(parsed_exist_share_with) ||
                length(parsed_exist_share_with) == 0
            ) {
              character(0)
            } else {
              as.character(parsed_exist_share_with[
                !is.na(parsed_exist_share_with)
              ])
            }

            if (
              !identical(
                sort(unique(input_share_with_values)),
                sort(unique(parsed_exist_share_with))
              )
            ) {
              input_share_with <- share_with_to_array(input_share_with_values)
              if (
                is.null(input_share_with) ||
                  length(input_share_with) == 0 ||
                  (length(input_share_with) == 1 && is.na(input_share_with))
              ) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET share_with = NULL WHERE timeseries_id = $1;",
                  params = list(selected_timeseries_id)
                )
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET share_with = $1 WHERE timeseries_id = $2;",
                  params = list(
                    input_share_with,
                    selected_timeseries_id
                  )
                )
              }
            }

            DBI::dbExecute(
              session$userData$AquaCache,
              "DELETE FROM continuous.timeseries_source_adapters
               WHERE timeseries_id = $1",
              params = list(selected_timeseries_id)
            )
            if (nrow(input_source_assignments) > 0L) {
              for (row_idx in seq_len(nrow(input_source_assignments))) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "INSERT INTO continuous.timeseries_source_adapters (
                     timeseries_id, source_fx, source_fx_args,
                     fetch_priority, synchronize_priority, active
                   ) VALUES ($1, $2, $3::jsonb, $4, $5, $6)",
                  params = list(
                    selected_timeseries_id,
                    input_source_assignments$source_fx[[row_idx]],
                    input_source_assignments$source_fx_args[[row_idx]],
                    input_source_assignments$fetch_priority[[row_idx]],
                    input_source_assignments$synchronize_priority[[row_idx]],
                    input_source_assignments$active[[row_idx]]
                  )
                )
              }
            }

            if (isTRUE(moduleData$qc_rules_available)) {
              AquaCache::setTimeseriesQCRules(
                session$userData$AquaCache,
                selected_timeseries_id,
                input_qc_assignments
              )
            }

            timeseries_sync_transmission_mapping(
              con = session$userData$AquaCache,
              timeseries_id = selected_timeseries_id,
              mapping = transmission_mappings
            )

            if (!same_nullable_text(input_note, selected_timeseries$note)) {
              if (!is.na(input_note)) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET note = $1 WHERE timeseries_id = $2",
                  params = list(
                    input_note,
                    selected_timeseries_id
                  )
                )
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE continuous.timeseries SET note = NULL WHERE timeseries_id = $1",
                  params = list(
                    selected_timeseries_id
                  )
                )
              }
            }

            update_timeseries_instrument_association(
              con = session$userData$AquaCache,
              timeseries_id = selected_timeseries$timeseries_id,
              deployment_metadata_id = input$instrument_deployment
            )

            if (refresh_daily_stats) {
              showNotification(
                "Refreshing daily calculations from the beginning of the timeseries due to timezone change. Please be patient.",
                type = "message",
                duration = 8
              )
              DBI::dbGetQuery(
                session$userData$AquaCache,
                "SELECT continuous.refresh_calculated_daily($1::integer, NULL::date, NULL::date);",
                params = list(selected_timeseries$timeseries_id)
              )
            }

            DBI::dbCommit(session$userData$AquaCache)
            if (fetch_after_update && !is.na(input_source_fx)) {
              showNotification(
                paste(
                  "Timeseries configuration updated successfully.",
                  "Fetching from the source in the background."
                ),
                type = "message",
                duration = 8
              )
              fetch_modified_timeseries(selected_timeseries_id, input_source_fx)
            } else {
              showNotification(
                "Timeseries updated successfully!",
                type = "message"
              )
            }
            getModuleData()
            load_qc_assignments(selected_timeseries_id)
          },
          error = function(e) {
            DBI::dbRollback(session$userData$AquaCache)
            showNotification(
              paste("Error updating timeseries:", e$message),
              type = "error",
              duration = 10
            )
          }
        )
      },
      ignoreInit = TRUE
    )

    # HEADS UP! find the modules which depend on timeseries. These will have cached data, which will need to be cleared when a new location or timeseries is added using the clear_cached function (R/app_cache.R)
  }) # End of moduleServer
}
