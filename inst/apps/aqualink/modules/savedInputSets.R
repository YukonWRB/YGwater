savedInputSetsUI <- function(id) {
  shiny::uiOutput(shiny::NS(id, "button"), inline = TRUE)
}

# The module supplies stable field keys. Each field has a label, group, value,
# and optional preview, checked and available attributes. NULL is an explicit
# blank value. Omitted keys leave the form alone. The restore callback can
# complete asynchronously and reports issues by field via finish().
savedInputSets <- function(
  id,
  module_key,
  language,
  fields,
  restore,
  can_capture = function() TRUE,
  context_label = NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    translate <- function(key) tr(key, language())
    connection_version <- session$userData$AquaCache_version
    operation <- shiny::reactiveVal(0L)
    selected_id <- shiny::reactiveVal(NULL)
    editing <- shiny::reactiveVal(NULL)

    enabled <- shiny::reactive({
      if (is.function(connection_version)) {
        connection_version()
      }
      con <- session$userData$AquaCache
      if (
        !isTRUE(session$userData$user_logged_in) ||
          is.null(con) ||
          !DBI::dbIsValid(con)
      ) {
        return(FALSE)
      }
      tryCatch(
        isTRUE(DBI::dbGetQuery(
          con,
          "SELECT
          SESSION_USER <> 'public_reader'
          AND to_regprocedure('application.list_saved_input_sets(text)') IS NOT NULL
          AS enabled"
        )$enabled[[1L]]),
        error = function(e) FALSE
      )
    })
    if (is.function(connection_version)) {
      shiny::observeEvent(
        connection_version(),
        {
          operation(operation() + 1L)
          selected_id(NULL)
          editing(NULL)
        },
        ignoreInit = TRUE,
        ignoreNULL = FALSE
      )
    }

    output$button <- shiny::renderUI({
      if (enabled()) {
        shiny::actionButton(
          ns("open"),
          translate("saved_sets")
        )
      }
    })

    query <- function(sql, params = list()) {
      shiny::req(enabled(), isTRUE(session$userData$user_logged_in))
      tryCatch(
        DBI::dbGetQuery(
          session$userData$AquaCache,
          sql,
          params = c(list(module_key), params)
        ),
        error = function(e) {
          message <- if (
            grepl("duplicate key", conditionMessage(e), fixed = TRUE)
          ) {
            translate("saved_sets_duplicate_name")
          } else {
            translate("saved_sets_access_failed")
          }
          shiny::showNotification(message, type = "error")
          NULL
        }
      )
    }
    load_set <- function(set_id) {
      shiny::req(length(set_id), nzchar(set_id))
      row <- query(
        "SELECT set_id::text, set_name, revision, fields::text
         FROM application.get_saved_input_set($1, $2::bigint)",
        list(set_id)
      )
      if (is.null(row)) {
        return(NULL)
      }
      if (!nrow(row)) {
        shiny::showNotification(
          translate("saved_sets_missing"),
          type = "warning"
        )
        return(NULL)
      }
      list(
        id = row$set_id[[1L]],
        name = row$set_name[[1L]],
        revision = row$revision[[1L]],
        fields = jsonlite::fromJSON(row$fields[[1L]], simplifyVector = FALSE)
      )
    }

    show_manager <- function() {
      rows <- query(
        "SELECT set_id::text, set_name FROM application.list_saved_input_sets($1)"
      )
      if (is.null(rows)) {
        return()
      }
      chosen <- selected_id()
      if (!length(chosen) || !chosen %in% rows$set_id) {
        chosen <- head(rows$set_id, 1L)
      }
      shiny::showModal(shiny::modalDialog(
        title = translate("saved_sets"),
        if (!is.null(context_label)) shiny::tags$p(context_label()),
        if (nrow(rows)) {
          shiny::selectInput(
            ns("choice"),
            translate("saved_sets_set"),
            stats::setNames(rows$set_id, rows$set_name),
            selected = chosen
          )
        } else {
          shiny::tags$p(translate("saved_sets_none"))
        },
        if (nrow(rows)) {
          shiny::tagList(
            shiny::actionButton(
              ns("apply"),
              translate("apply"),
              class = "btn-primary"
            ),
            shiny::actionButton(ns("edit"), translate("saved_sets_edit")),
            shiny::actionButton(
              ns("confirm_delete"),
              translate("delete")
            )
          )
        },
        if (can_capture()) {
          shiny::actionButton(
            ns("new"),
            translate("saved_sets_save_current")
          )
        },
        footer = shiny::modalButton(translate("close")),
        easyClose = TRUE
      ))
    }
    shiny::observeEvent(input$open, show_manager())

    preview <- function(value) {
      if (is.null(value) || !length(value)) {
        return(translate("saved_sets_empty"))
      }
      value <- as.character(unlist(value, use.names = FALSE))
      paste(
        c(
          head(value, 8L),
          if (length(value) > 8L) paste0("+", length(value) - 8L)
        ),
        collapse = ", "
      )
    }

    show_editor <- function(set = NULL) {
      shiny::req(enabled())
      current <- fields()
      saved <- set$fields
      keys <- union(
        names(saved),
        names(Filter(
          function(field) !identical(field$available, FALSE),
          current
        ))
      )
      editing(list(set = set, snapshot = current, keys = keys))
      if (!length(keys)) {
        shiny::showNotification(
          translate("saved_sets_no_fields_available"),
          type = "warning"
        )
        return()
      }
      groups <- split(
        keys,
        vapply(
          keys,
          function(key) {
            field <- current[[key]]
            if (is.null(field)) {
              translate("saved_sets_needs_review")
            } else {
              field$group
            }
          },
          character(1)
        ),
        drop = TRUE
      )
      panels <- lapply(names(groups), function(group) {
        bslib::accordion_panel(
          group,
          lapply(groups[[group]], function(key) {
            field <- current[[key]]
            stored <- key %in% names(saved)
            available <- !is.null(field) && !identical(field$available, FALSE)
            shiny::tags$div(
              class = "mb-3",
              shiny::checkboxInput(
                ns(paste0("keep_", key)),
                if (is.null(field)) key else field$label,
                value = stored ||
                  (is.null(set) && !identical(field$checked, FALSE))
              ),
              if (stored) {
                shiny::tags$div(
                  translate("saved_sets_saved"),
                  " \u00b7 ",
                  if (is.function(field$describe)) {
                    field$describe(saved[[key]])
                  } else {
                    preview(saved[[key]])
                  }
                )
              },
              if (available) {
                shiny::tags$div(
                  if (stored) {
                    shiny::span(translate("saved_sets_current"), " \u00b7 ")
                  },
                  if (is.null(field$preview)) {
                    preview(field$value)
                  } else {
                    field$preview
                  }
                )
              },
              if (stored && available) {
                shiny::checkboxInput(
                  ns(paste0("replace_", key)),
                  translate("saved_sets_use_current")
                )
              }
            )
          })
        )
      })
      shiny::showModal(shiny::modalDialog(
        title = if (is.null(set)) {
          translate("saved_sets_save_current")
        } else {
          translate("saved_sets_edit_set")
        },
        shiny::textInput(
          ns("set_name"),
          translate("name"),
          value = if (is.null(set)) "" else set$name,
          updateOn = "blur"
        ),
        do.call(bslib::accordion, c(panels, list(open = names(groups)[[1L]]))),
        size = "l",
        footer = shiny::tagList(
          shiny::actionButton(ns("back"), translate("saved_sets_back")),
          shiny::actionButton(
            ns("save"),
            translate("save"),
            class = "btn-primary"
          )
        )
      ))
    }
    shiny::observeEvent(input$back, show_manager())
    shiny::observeEvent(input$new, {
      shiny::req(can_capture())
      show_editor()
    })
    shiny::observeEvent(input$edit, {
      set <- load_set(input$choice)
      if (!is.null(set)) show_editor(set)
    })
    shiny::observeEvent(input$save, {
      draft <- shiny::req(editing())
      name <- if (is.null(input$set_name)) "" else trimws(input$set_name)
      if (!nzchar(name) || nchar(name) > 100L) {
        shiny::showNotification(
          translate("saved_sets_invalid_name"),
          type = "warning"
        )
        return()
      }
      kept <- Filter(
        function(key) isTRUE(input[[paste0("keep_", key)]]),
        draft$keys
      )
      if (!length(kept)) {
        shiny::showNotification(
          translate("saved_sets_choose_field"),
          type = "warning"
        )
        return()
      }
      values <- stats::setNames(
        lapply(kept, function(key) {
          if (
            key %in%
              names(draft$set$fields) &&
              !isTRUE(input[[paste0("replace_", key)]])
          ) {
            return(draft$set$fields[[key]])
          }
          draft$snapshot[[key]]$value
        }),
        kept
      )
      payload <- jsonlite::toJSON(values, auto_unbox = TRUE, null = "null")
      result <- query(
        "SELECT application.save_input_set($1, $2::bigint, $3::integer, $4, $5::jsonb)::text AS id",
        list(
          if (is.null(draft$set)) NA_character_ else draft$set$id,
          if (is.null(draft$set)) NA_integer_ else draft$set$revision,
          name,
          as.character(payload)
        )
      )
      if (is.null(result)) {
        return()
      }
      if (is.na(result$id[[1L]])) {
        shiny::showNotification(
          translate("saved_sets_save_conflict"),
          type = "warning"
        )
        return()
      }
      selected_id(result$id[[1L]])
      editing(NULL)
      show_manager()
    })
    shiny::observeEvent(input$confirm_delete, {
      set <- load_set(input$choice)
      if (is.null(set)) {
        return()
      }
      editing(list(set = set))
      shiny::showModal(shiny::modalDialog(
        title = translate("saved_sets_confirm_delete"),
        shiny::tags$p(set$name),
        footer = shiny::tagList(
          shiny::actionButton(ns("back"), translate("saved_sets_back")),
          shiny::actionButton(
            ns("delete"),
            translate("delete"),
            class = "btn-danger"
          )
        )
      ))
    })
    shiny::observeEvent(input$delete, {
      set <- shiny::req(editing()$set)
      result <- query(
        "SELECT application.delete_saved_input_set($1, $2::bigint, $3::integer) AS deleted",
        list(set$id, set$revision)
      )
      if (is.null(result)) {
        return()
      }
      editing(NULL)
      if (!isTRUE(result$deleted[[1L]])) {
        shiny::showNotification(
          translate("saved_sets_delete_conflict"),
          type = "warning"
        )
      }
      show_manager()
    })

    review_set <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$review, {
      set <- load_set(review_set())
      if (!is.null(set)) show_editor(set)
    })
    shiny::observeEvent(input$apply, {
      set <- load_set(input$choice)
      if (is.null(set)) {
        return()
      }
      selected_id(set$id)
      generation <- operation() + 1L
      operation(generation)
      epoch <- if (is.function(connection_version)) connection_version()
      current <- function() {
        shiny::isolate(
          identical(generation, operation()) &&
            (!is.function(connection_version) ||
              identical(epoch, connection_version())) &&
            enabled()
        )
      }
      fields_now <- fields()
      known <- intersect(names(set$fields), names(fields_now))
      retired <- setdiff(names(set$fields), known)
      issues <- stats::setNames(
        rep(
          list(translate("saved_sets_field_removed")),
          length(retired)
        ),
        retired
      )
      finish <- function(problems = list()) {
        if (!current()) {
          return(invisible(NULL))
        }
        operation(generation + 1L)
        problems <- c(issues, problems)
        if (!length(problems)) {
          shiny::showNotification(
            translate("saved_sets_applied"),
            type = "message"
          )
          return(invisible(NULL))
        }
        review_set(set$id)
        shiny::showModal(shiny::modalDialog(
          title = translate("saved_sets_review_applied"),
          shiny::tags$p(set$name),
          shiny::tags$ul(Map(
            function(key, detail) {
              label <- fields_now[[key]]$label
              shiny::tags$li(
                if (is.null(label)) key else label,
                " \u00b7 ",
                paste(detail, collapse = " ")
              )
            },
            names(problems),
            problems
          )),
          footer = shiny::tagList(
            shiny::modalButton(translate("close")),
            shiny::actionButton(
              ns("review"),
              translate("saved_sets_edit_set")
            )
          ),
          easyClose = TRUE
        ))
      }
      shiny::removeModal()
      if (length(known)) {
        restore(set$fields[known], finish, current)
      } else {
        finish()
      }
    })
  })
}
