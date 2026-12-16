# Restore the report's controls in browser-binding order. Reuse the report's
# sample and guideline queries so applying a set and choosing values by hand
# use the same availability and access rules.
wqReportSavedSets <- function(
  input,
  session,
  language,
  saved_inputs,
  source,
  eqwin_available,
  metadata_loaded,
  metadata,
  selector_results,
  choose_selectors,
  choices_from_metadata,
  guideline_request,
  guidelines_current,
  guidelines,
  guideline_failure,
  guideline_retry,
  selector_choice_cache,
  main_ready,
  selectors_ready,
  tolerances_ready,
  guidelines_ready
) {
  translate <- function(key) tr(key, language$language)
  clean <- function(value) {
    value <- as.character(unlist(value, use.names = FALSE))
    unique(value[!is.na(value) & nzchar(value)])
  }
  date_value <- function(value) {
    value <- clean(value)
    if (length(value) != 1L || !grepl("^\\d{4}-\\d{2}-\\d{2}$", value)) {
      return(NULL)
    }
    date <- as.Date(value, format = "%Y-%m-%d")
    if (is.na(date) || format(date, "%Y-%m-%d") != value) NULL else value
  }
  number <- function(value, min, integer = FALSE) {
    value <- suppressWarnings(as.numeric(clean(value)))
    if (
      length(value) != 1L ||
        !is.finite(value) ||
        value < min ||
        (integer && (value > .Machine$integer.max || value != trunc(value)))
    ) {
      return(NULL)
    }
    value
  }
  # Nested JSON objects come back as lists. Preserve ISO dates in date ranges
  # and use their strings as keys for date-specific matching windows.
  date_pair <- function(start, end) {
    setNames(list(date_value(start), date_value(end)), c("start", "end"))
  }
  date_ids <- function(dates) {
    paste0("date_approx_", gsub("-", "", dates, fixed = TRUE))
  }

  data_fields <- c(
    locations = "locations_AC",
    parameters = "parameters_AC",
    matrix_states = "matrix_states_AC",
    sample_fractions = "sample_fractions_AC",
    guidelines = "guidelines_AC"
  )
  choose_columns <- c(
    parameters = "parameter_id",
    matrix_states = "matrix_state_id",
    sample_fractions = "sample_fraction_id"
  )
  localized_column <- function(table, column) {
    localized <- paste0(column, "_", language$abbrev)
    if (localized %in% names(table)) localized else column
  }
  field_choices <- function(key, keys = NULL) {
    switch(
      key,
      locations = {
        x <- metadata$AC_locs
        if (!nrow(x)) {
          return(character())
        }
        labels <- x[[localized_column(x, "name")]]
        labels <- ifelse(
          is.na(labels) | !nzchar(labels),
          "",
          paste0(" (", labels, ")")
        )
        setNames(as.character(x$location_id), paste0(x$location_code, labels))
      },
      parameters = choices_from_metadata(
        keys,
        metadata$AC_params,
        "parameter_id",
        localized_column(metadata$AC_params, "param_name"),
        "param_name"
      ),
      matrix_states = choices_from_metadata(
        keys,
        metadata$AC_matrix_states,
        "matrix_state_id",
        "matrix_state_name"
      ),
      sample_fractions = choices_from_metadata(
        keys,
        metadata$AC_sample_fractions,
        "sample_fraction_id",
        "sample_fraction"
      ),
      guidelines = {
        x <- guidelines()
        if (!nrow(x)) {
          return(character())
        }
        setNames(
          as.character(x$guideline_id),
          paste0(x$guideline_name, " (", x$param_name, ")")
        )
      }
    )
  }
  all_choices <- function(key) {
    ids <- switch(
      key,
      parameters = metadata$AC_params$parameter_id,
      matrix_states = metadata$AC_matrix_states$matrix_state_id,
      sample_fractions = metadata$AC_sample_fractions$sample_fraction_id
    )
    field_choices(key, ids)
  }
  describe <- function(values, choices) {
    values <- clean(values)
    if (!length(values)) {
      return(translate("saved_sets_empty"))
    }
    labels <- if (length(choices)) {
      names(choices)[match(values, unname(choices))]
    } else {
      rep(NA_character_, length(values))
    }
    labels[is.na(labels)] <- values[is.na(labels)]
    paste(
      c(
        head(labels, 8L),
        if (length(labels) > 8L) paste0("+", length(labels) - 8L)
      ),
      collapse = ", "
    )
  }
  layouts <- function() {
    setNames(
      c("by_date", "by_location", "by_parameter"),
      c(
        translate("wq_workbook_by_date"),
        translate("wq_workbook_by_location"),
        translate("wq_workbook_by_parameter")
      )
    )
  }
  fields <- function() {
    dates <- clean(input$dates_AC)
    data_group <- translate("wq_saved_sets_data_selection")
    date_group <- translate("wq_saved_sets_dates")
    report_group <- translate("wq_saved_sets_report_options")
    acquisition <- identical(source(), "AC")
    data <- Map(
      function(key, label) {
        values <- clean(input[[data_fields[[key]]]])
        choices <- if (metadata_loaded()) all_choices(key) else character()
        list(
          label = translate(label),
          group = data_group,
          value = values,
          preview = describe(values, choices),
          describe = function(x) describe(x, choices),
          available = acquisition &&
            metadata_loaded() &&
            (key != "guidelines" || guidelines_current()),
          checked = length(values) > 0L
        )
      },
      names(data_fields),
      c(
        "select_locs",
        "select_params",
        "wq_matrix_states",
        "sample_fraction(s)",
        "wq_select_guidelines"
      )
    )
    names(data) <- names(data_fields)
    range <- identical(input$date_mode_AC, "range")
    period <- if (range) {
      c(
        list(mode = "range"),
        date_pair(input$date_range_start_AC, input$date_range_end_AC)
      )
    } else {
      list(mode = "specific", dates = dates)
    }
    per_date <- identical(input$date_approx_mode_AC, "per_date")
    windows <- if (per_date) {
      setNames(
        lapply(date_ids(dates), function(id) number(input[[id]], 0, TRUE)),
        dates
      )
    } else {
      number(input$date_approx_ac, 0, TRUE)
    }
    layout_choices <- layouts()
    c(
      data,
      list(
        result_origin = list(
          label = translate("disc_origin"),
          group = report_group,
          value = input$result_origin,
          preview = describe(
            input$result_origin,
            result_origin_choices(language$language)
          ),
          describe = function(x) {
            describe(x, result_origin_choices(language$language))
          },
          available = acquisition && length(input$result_origin) == 1L
        ),
        workbook_layout = list(
          label = translate("workbook_layout"),
          group = report_group,
          value = input$format_AC,
          preview = describe(input$format_AC, layout_choices),
          describe = function(x) describe(x, layout_choices),
          available = acquisition && length(input$format_AC) == 1L
        ),
        stats_threshold = list(
          label = translate("wq_sd_threshold"),
          group = report_group,
          value = number(input$SD_SD, 0),
          checked = !is.null(number(input$SD_SD, 0)),
          available = acquisition
        ),
        report_dates = list(
          label = translate("wq_report_dates"),
          group = date_group,
          value = period,
          preview = describe(period[names(period) != "mode"], character()),
          describe = function(x) describe(x[names(x) != "mode"], character()),
          checked = FALSE,
          available = acquisition && length(input$date_mode_AC) == 1L
        ),
        date_matching = list(
          label = translate("wq_saved_sets_date_matching"),
          group = date_group,
          value = list(
            mode = if (per_date) "per_date" else "shared",
            days = windows
          ),
          preview = describe(windows, character()),
          describe = function(x) {
            if (is.list(x) && identical(x$mode, "per_date")) {
              valid <- Filter(Negate(is.null), x$days)
              describe(
                if (length(valid)) {
                  paste(names(valid), unlist(valid), sep = " \u00b7 ")
                } else {
                  NULL
                },
                character()
              )
            } else {
              describe(if (is.list(x)) x$days else x, character())
            }
          },
          checked = FALSE,
          available = acquisition && !range && length(dates) > 0L
        ),
        stats_period = list(
          label = translate("wq_saved_sets_stats_period"),
          group = date_group,
          value = date_pair(input$SD_start, input$SD_end),
          checked = FALSE,
          available = acquisition
        ),
        stats_season = list(
          label = translate("wq_sd_day_range"),
          group = date_group,
          value = date_pair(input$SD_date_range[1L], input$SD_date_range[2L]),
          checked = FALSE,
          available = acquisition
        )
      )
    )
  }

  pending <- reactiveVal(NULL)
  restore <- function(values, finish, current) {
    pending(list(
      step = "base",
      values = values,
      finish = finish,
      current = current,
      problems = list(),
      remaining = names(values),
      deadline = Sys.time() + 30
    ))
    if (eqwin_available && !identical(source(), "AC")) {
      updateRadioButtons(session, "data_source", selected = "AC")
    }
  }
  savedInputSets(
    "saved_sets",
    "wqreport",
    function() language$language,
    fields,
    restore,
    can_capture = function() identical(source(), "AC"),
    context_label = function() {
      if (identical(source(), "AC")) {
        return("AquaCache")
      }
      translate("wq_saved_sets_eqwin_context")
    }
  )

  # Readiness markers come from the renderUI subtree that owns each input.
  # Check the browser's values before advancing to a dependent query.
  bound <- function(id, token) {
    !is.null(token()) && identical(input[[id]], token())
  }
  matching <- function(expected) {
    vapply(
      names(expected),
      function(id) identical(clean(input[[id]]), clean(expected[[id]])),
      logical(1)
    )
  }
  send <- function(id, value, type, choices = NULL) {
    saved_inputs[[id]] <- value
    switch(
      type,
      select = updateSelectInput(session, id, selected = value),
      multi = updateSelectizeInput(
        session,
        id,
        choices = choices,
        selected = value
      ),
      date = if (nzchar(value)) {
        updateDateInput(session, id, value = value)
      } else {
        session$sendInputMessage(id, list(value = NULL))
      },
      range = updateDateRangeInput(
        session,
        id,
        start = value[1L],
        end = value[2L]
      ),
      number = updateNumericInput(session, id, value = value)
    )
  }

  observe(
    {
      state <- pending()
      req(state)
      if (!state$current()) {
        pending(NULL)
        return()
      }
      values <- state$values
      unavailable <- translate("wq_saved_sets_value_unavailable")
      no_match <- translate("wq_saved_sets_value_outside_context")
      retry <- translate("wq_saved_sets_apply_retry")
      add_issue <- function(key, detail) {
        state$problems[[key]] <<- unique(c(state$problems[[key]], detail))
      }
      next_step <- function(step, expected = list(), keys = character()) {
        state$step <- step
        state$expected <- expected
        state$expected_keys <- keys
        pending(state)
      }
      finish <- function() {
        pending(NULL)
        state$finish(state$problems)
      }
      done <- function(keys) state$remaining <<- setdiff(state$remaining, keys)
      skipped <- function(key, missing, choices, explanation) {
        if (length(missing)) {
          add_issue(
            key,
            paste(describe(missing, choices), "\u00b7", explanation)
          )
        }
      }
      if (Sys.time() > state$deadline) {
        for (key in state$remaining) {
          add_issue(key, retry)
        }
        finish()
        return()
      }
      invalidateLater(250, session)

      if (state$step == "base") {
        req(identical(source(), "AC"), bound("main_ready", main_ready))
        expected <- list()
        waiting <- character()
        set <- function(key, id, value, type, choices = NULL) {
          send(id, value, type, choices)
          expected[[id]] <<- value
          waiting <<- c(waiting, key)
        }
        for (key in intersect(
          names(values),
          c(
            "locations",
            "result_origin",
            "workbook_layout",
            "stats_threshold",
            "report_dates",
            "stats_period",
            "stats_season"
          )
        )) {
          value <- values[[key]]
          if (key == "locations") {
            if (!metadata_loaded()) {
              add_issue(key, retry)
              next
            }
            choices <- all_choices(key)
            wanted <- clean(value)
            valid <- intersect(wanted, unname(choices))
            skipped(key, setdiff(wanted, valid), choices, unavailable)
            if (!length(wanted) || length(valid)) {
              # Saved locations are explicit. Clear temporary picker filters
              # so restored locations remain visible even across networks.
              send("networks_AC", character(), "multi")
              send("projects_AC", character(), "multi")
              set(key, data_fields[[key]], valid, "multi", choices)
            }
          } else if (key == "result_origin") {
            valid <- intersect(
              clean(value),
              unname(result_origin_choices(language$language))
            )
            if (length(valid) == 1L) {
              set(key, "result_origin", valid, "select")
            } else {
              add_issue(key, unavailable)
            }
          } else if (key == "workbook_layout") {
            valid <- intersect(clean(value), unname(layouts()))
            if (length(valid) == 1L) {
              set(key, "format_AC", valid, "select")
            } else {
              add_issue(key, unavailable)
            }
          } else if (key == "stats_threshold") {
            valid <- number(value, .Machine$double.xmin)
            if (is.null(value) || !is.null(valid)) {
              set(key, "SD_SD", if (is.null(valid)) "" else valid, "number")
            } else {
              add_issue(key, unavailable)
            }
          } else if (is.list(value)) {
            start <- date_value(value$start)
            end <- date_value(value$end)
            if (key == "report_dates" && identical(value$mode, "specific")) {
              requested <- clean(value$dates)
              valid <- unlist(lapply(requested, date_value), use.names = FALSE)
              if (!length(valid) && length(requested)) {
                add_issue(key, unavailable)
              } else {
                skipped(
                  key,
                  setdiff(requested, valid),
                  character(),
                  unavailable
                )
                valid <- as.character(valid)
                set(key, "dates_AC", valid, "multi", setNames(valid, valid))
                set(key, "date_mode_AC", "specific", "select")
              }
            } else if (
              key == "report_dates" &&
                identical(value$mode, "range") &&
                length(start) &&
                length(end) &&
                start <= end
            ) {
              set(key, "date_range_start_AC", start, "date")
              set(key, "date_range_end_AC", end, "date")
              set(key, "date_mode_AC", "range", "select")
            } else if (
              key == "stats_season" &&
                length(start) &&
                length(end) &&
                start <= end
            ) {
              set(key, "SD_date_range", c(start, end), "range")
            } else if (
              key == "stats_period" &&
                (is.null(value$start) || length(start)) &&
                (is.null(value$end) || length(end)) &&
                (!length(start) || !length(end) || start <= end)
            ) {
              set(key, "SD_start", if (length(start)) start else "", "date")
              set(key, "SD_end", if (length(end)) end else "", "date")
            } else {
              add_issue(key, unavailable)
            }
          } else {
            add_issue(key, unavailable)
          }
        }
        done(setdiff(
          intersect(
            names(values),
            c(
              "locations",
              "result_origin",
              "workbook_layout",
              "stats_threshold",
              "report_dates",
              "stats_period",
              "stats_season"
            )
          ),
          waiting
        ))
        next_step("date_mode", expected, waiting)
        return()
      }

      req(identical(source(), "AC"), all(matching(state$expected)))
      done(state$expected_keys)
      if (state$step == "date_mode") {
        value <- values$date_matching
        if (is.null(value) || !"date_matching" %in% names(values)) {
          done("date_matching")
          next_step("selectors")
        } else if (
          !is.list(value) ||
            !is.character(value$mode) ||
            length(value$mode) != 1L ||
            !value$mode %in% c("shared", "per_date")
        ) {
          add_issue("date_matching", unavailable)
          done("date_matching")
          next_step("selectors")
        } else if (
          identical(input$date_mode_AC, "range") ||
            !length(clean(input$dates_AC))
        ) {
          add_issue("date_matching", no_match)
          done("date_matching")
          next_step("selectors")
        } else {
          send("date_approx_mode_AC", value$mode, "select")
          next_step("date_windows", list(date_approx_mode_AC = value$mode))
        }
        return()
      }
      if (state$step == "date_windows") {
        req(bound("tolerances_ready", tolerances_ready))
        value <- values$date_matching
        windows <- if (identical(value$mode, "shared")) {
          list(date_approx_ac = number(value$days, 0, TRUE))
        } else {
          days <- value$days
          valid_dates <- intersect(clean(input$dates_AC), names(days))
          skipped(
            "date_matching",
            setdiff(names(days), valid_dates),
            character(),
            no_match
          )
          stats::setNames(
            lapply(days[valid_dates], number, min = 0, integer = TRUE),
            date_ids(valid_dates)
          )
        }
        if (any(lengths(windows) == 0L)) {
          add_issue("date_matching", unavailable)
        }
        windows <- Filter(Negate(is.null), windows)
        for (id in names(windows)) {
          send(id, windows[[id]], "number")
        }
        next_step("selectors", windows, "date_matching")
        return()
      }
      if (state$step == "selectors") {
        targets <- intersect(names(choose_columns), names(values))
        if (
          length(intersect(c(targets, "guidelines"), names(values))) &&
            identical(input$date_mode_AC, "specific") &&
            length(clean(input$dates_AC))
        ) {
          req(bound("tolerances_ready", tolerances_ready))
        }
        available <- if (length(targets)) selector_results() else NULL
        if (!length(targets)) {
          next_step("guideline_query")
        } else if (
          !metadata_loaded() || isTRUE(attr(available, "query_failed"))
        ) {
          for (key in targets) {
            add_issue(key, retry)
          }
          done(targets)
          next_step("guideline_query")
        } else if (is.null(available)) {
          for (key in targets) {
            add_issue(key, no_match)
          }
          done(targets)
          next_step("guideline_query")
        } else {
          req(bound("selectors_ready", selectors_ready))
          existing <- lapply(data_fields[names(choose_columns)], function(id) {
            clean(input[[id]])
          })
          proposed <- existing
          # Preserve an omitted filter where possible. Then intersect each saved
          # filter with rows compatible with the previously retained filters.
          candidates <- available
          for (key in c(setdiff(names(choose_columns), targets), targets)) {
            wanted <- if (key %in% targets) {
              clean(values[[key]])
            } else {
              existing[[key]]
            }
            allowed <- as.character(candidates[[choose_columns[[key]]]])
            compatible <- intersect(wanted, allowed)
            if (length(wanted) && !length(compatible)) {
              compatible <- intersect(existing[[key]], allowed)
            }
            proposed[[key]] <- compatible
            if (length(compatible)) {
              candidates <- candidates[
                candidates[[choose_columns[[key]]]] %in% compatible,
                ,
                drop = FALSE
              ]
            }
          }
          choices <- choose_selectors(
            available,
            proposed$parameters,
            proposed$matrix_states,
            proposed$sample_fractions
          )
          expected <- list()
          for (key in names(choose_columns)) {
            id <- data_fields[[key]]
            valid <- intersect(proposed[[key]], as.character(choices[[key]]))
            if (key %in% targets) {
              wanted <- clean(values[[key]])
              labels <- all_choices(key)
              gone <- setdiff(wanted, unname(labels))
              skipped(key, gone, labels, unavailable)
              skipped(key, setdiff(wanted, c(valid, gone)), labels, no_match)
            }
            if (!identical(valid, existing[[key]])) {
              choices_for_field <- field_choices(key, choices[[key]])
              selector_choice_cache[[id]] <- choices_for_field
              send(id, valid, "multi", choices_for_field)
              expected[[id]] <- valid
            }
          }
          next_step("guideline_query", expected, targets)
        }
        return()
      }
      if (state$step == "guideline_query") {
        if (!"guidelines" %in% names(values)) {
          finish()
          return()
        }
        wanted <- clean(values$guidelines)
        request <- guideline_request()
        if (is.null(request)) {
          if (length(wanted)) {
            add_issue("guidelines", if (metadata_loaded()) no_match else retry)
          }
          finish()
          return()
        }
        if (identical(request$key, guideline_failure())) {
          guideline_retry(guideline_retry() + 1L)
          request <- guideline_request()
        }
        state$guideline_key <- request$key
        next_step("guidelines")
        return()
      }
      if (state$step == "guidelines") {
        key <- guideline_request()$key
        if (
          !identical(key, state$guideline_key) ||
            identical(key, guideline_failure())
        ) {
          add_issue("guidelines", retry)
          finish()
          return()
        }
        req(guidelines_current(), bound("guidelines_ready", guidelines_ready))
        wanted <- clean(values$guidelines)
        labels <- all_choices("guidelines")
        valid <- intersect(wanted, unname(labels))
        missing <- setdiff(wanted, valid)
        if (length(missing)) {
          known <- tryCatch(
            DBI::dbGetQuery(
              session$userData$AquaCache,
              "SELECT g.guideline_id, g.guideline_name
            FROM criteria.guidelines g
            WHERE g.active AND g.review_status = 'approved'
              AND g.guideline_id::text IN (SELECT jsonb_array_elements_text($1::jsonb))",
              params = list(as.character(jsonlite::toJSON(missing)))
            ),
            error = function(e) NULL
          )
          if (is.null(known)) {
            skipped("guidelines", missing, labels, retry)
          } else {
            known_labels <- setNames(
              as.character(known$guideline_id),
              known$guideline_name
            )
            skipped(
              "guidelines",
              intersect(missing, unname(known_labels)),
              known_labels,
              no_match
            )
            skipped(
              "guidelines",
              setdiff(missing, unname(known_labels)),
              labels,
              unavailable
            )
          }
        }
        if (length(valid) || !length(wanted)) {
          send("guidelines_AC", valid, "multi")
          next_step("complete", list(guidelines_AC = valid), "guidelines")
        } else {
          finish()
        }
        return()
      }
      finish()
    },
    priority = -10L
  )
}
