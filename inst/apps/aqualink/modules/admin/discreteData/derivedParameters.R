# Patch 79. The registry is intentionally small. Read all three relations in
# a single snapshot so the editor can reject concurrent changes at save time.
calculation_registry <- function(con) {
  sql <- "SELECT d.*, p.param_name,
      ARRAY(SELECT matrix_state_id FROM discrete.derived_parameter_matrices m
            WHERE m.parameter_id=d.parameter_id ORDER BY 1)::text AS matrices,
      (SELECT json_agg(i ORDER BY input_parameter_id)::text
       FROM discrete.derived_parameter_inputs i WHERE i.parameter_id=d.parameter_id) AS inputs
    FROM discrete.derived_parameters d JOIN public.parameters p USING(parameter_id)
    ORDER BY p.param_name"
  DBI::dbGetQuery(con, sql)
}

save_calculation <- function(con, draft, original, delete = FALSE) {
  DBI::dbWithTransaction(con, {
    # Serialize editors before comparing snapshots. Let PostgreSQL enforce
    # the user's grants and validate chemistry, units and dependency cycles.
    DBI::dbExecute(con, "SET LOCAL lock_timeout='5s'")
    DBI::dbExecute(
      con,
      "LOCK TABLE discrete.derived_parameters,
      discrete.derived_parameter_inputs, discrete.derived_parameter_matrices
      IN SHARE ROW EXCLUSIVE MODE"
    )
    if (!identical(calculation_registry(con), original)) {
      stop("Definitions changed. Reload and review your edits.")
    }
    id <- draft$id
    exists <- id %in% original$parameter_id
    if (delete) {
      if (!exists) {
        stop("Select an existing definition.")
      }
      DBI::dbExecute(
        con,
        "DELETE FROM discrete.derived_parameters WHERE parameter_id=$1",
        params = list(id)
      )
    } else {
      if (
        !nzchar(draft$description) ||
          !length(draft$matrices) ||
          !nrow(draft$inputs)
      ) {
        stop("Enter a description, at least one matrix and at least one input.")
      }
      if (
        anyDuplicated(draft$inputs$input_parameter_id) ||
          id %in% draft$inputs$input_parameter_id
      ) {
        stop("Use each input once and exclude the output parameter.")
      }
      # Avoid retiring generated IDs for a settings-only edit. Structural
      # changes require an inactive rule while its inputs are replaced.
      replace <- !exists ||
        !identical(draft$inputs, draft$original_inputs) ||
        !setequal(draft$matrices, draft$original_matrices)
      if (exists && replace) {
        DBI::dbExecute(
          con,
          "UPDATE discrete.derived_parameters SET active=false
          WHERE parameter_id=$1",
          params = list(id)
        )
        DBI::dbExecute(
          con,
          "DELETE FROM discrete.derived_parameter_inputs
          WHERE parameter_id=$1",
          params = list(id)
        )
        DBI::dbExecute(
          con,
          "DELETE FROM discrete.derived_parameter_matrices
          WHERE parameter_id=$1",
          params = list(id)
        )
      }
      values <- list(
        id,
        draft$method,
        draft$reported,
        draft$paired,
        nrow(draft$inputs),
        draft$basis,
        draft$description,
        draft$duplicates,
        draft$active && !replace
      )
      sql <- if (exists) {
        "UPDATE discrete.derived_parameters SET calculation_type=$2, allow_reported=$3,
           same_origin=$4, expected_inputs=$5, reporting_basis_id=$6, description=$7,
           duplicate_policy=$8, active=$9 WHERE parameter_id=$1"
      } else {
        "INSERT INTO discrete.derived_parameters
         (parameter_id,calculation_type,allow_reported,same_origin,expected_inputs,
          reporting_basis_id,description,duplicate_policy,active)
         VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9)"
      }
      DBI::dbExecute(con, sql, params = values)
      if (replace) {
        rows <- draft$inputs
        rows$parameter_id <- id
        DBI::dbAppendTable(
          con,
          DBI::Id(schema = "discrete", table = "derived_parameter_inputs"),
          rows
        )
        DBI::dbAppendTable(
          con,
          DBI::Id(schema = "discrete", table = "derived_parameter_matrices"),
          data.frame(parameter_id = id, matrix_state_id = draft$matrices)
        )
        if (draft$active) {
          DBI::dbExecute(
            con,
            "UPDATE discrete.derived_parameters SET active=true
            WHERE parameter_id=$1",
            params = list(id)
          )
        }
      }
    }
  })
}

derivedParametersUI <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Calculated parameters"),
    helpText(
      "Select a definition to review or edit it. Changes apply to historical samples."
    ),
    fluidRow(
      column(8, selectInput(ns("rule"), "Calculation", choices = NULL)),
      column(
        4,
        tags$div(
          class = "mt-4",
          actionButton(ns("reload"), "Reload definitions")
        )
      )
    ),
    uiOutput(ns("definition"))
  )
}

derivedParameters <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    registry <- reactiveVal(NULL)
    catalogue <- reactiveVal(NULL)
    items <- reactiveVal(NULL)
    pending <- reactiveVal(NULL)
    permitted <- function() {
      isTRUE(session$userData$admin_privs$derivedParameters)
    }
    reload <- function(selected = NULL) {
      req(permitted())
      con <- session$userData$AquaCache
      choices <- function(sql) {
        x <- DBI::dbGetQuery(con, sql)
        stats::setNames(x[[1]], x[[2]])
      }
      catalogue(list(
        parameters = choices(
          "SELECT parameter_id,param_name FROM public.parameters ORDER BY 2"
        ),
        matrices = choices(
          "SELECT matrix_state_id,matrix_state_name FROM public.matrix_states ORDER BY 2"
        ),
        fractions = choices(
          "SELECT sample_fraction_id,sample_fraction FROM discrete.sample_fractions ORDER BY 2"
        ),
        bases = choices(
          "SELECT reporting_basis_id,reporting_basis FROM discrete.reporting_bases ORDER BY 2"
        )
      ))
      x <- calculation_registry(con)
      registry(x)
      pending(NULL)
      updateSelectInput(
        session,
        "rule",
        choices = c(
          "Create a calculation" = "new",
          stats::setNames(x$parameter_id, x$param_name)
        ),
        selected = if (length(selected) && selected %in% x$parameter_id) {
          as.character(selected)
        } else {
          "new"
        }
      )
    }
    observeEvent(list(input$reload, session$userData$AquaCache_version()), {
      registry(NULL)
      reload(input$rule)
    })
    current <- reactive({
      x <- req(registry())
      key <- req(input$rule)
      new <- key == "new"
      row <- x[x$parameter_id == key, , drop = FALSE]
      req(new || nrow(row) == 1L)
      fields <- data.frame(
        input_parameter_id = integer(),
        coefficient = numeric(),
        required = logical(),
        denominator = logical(),
        omit_unusable = logical(),
        sample_fraction_id = integer(),
        reporting_basis_id = integer(),
        endpoint_ph = numeric()
      )
      if (!new && !is.na(row$inputs)) {
        fields <- jsonlite::fromJSON(row$inputs)[names(fields)]
      }
      matrices <- if (new || row$matrices == "{}") {
        integer()
      } else {
        as.integer(strsplit(gsub("[{}]", "", row$matrices), ",")[[1]])
      }
      list(new = new, row = row, inputs = fields, matrices = matrices)
    })
    observeEvent(
      current(),
      {
        items(current()$inputs)
        pending(NULL)
      },
      priority = 10
    )
    output$definition <- renderUI({
      state <- current()
      row <- state$row
      look <- catalogue()
      value <- function(field, fallback) {
        if (state$new || is.na(row[[field]])) fallback else row[[field]]
      }
      tagList(
        fluidRow(
          column(
            5,
            if (state$new) {
              selectizeInput(
                ns("target"),
                "Output parameter",
                choices = c(
                  "Choose a parameter" = "",
                  look$parameters[!look$parameters %in% registry()$parameter_id]
                )
              )
            } else {
              tags$div(tags$strong("Output parameter"), tags$p(row$param_name))
            }
          ),
          column(
            3,
            selectInput(
              ns("method"),
              "Method",
              c(
                "Weighted sum" = "weighted_sum",
                "Ratio" = "ratio",
                "Ion sum" = "ion_sum",
                "Ion balance" = "ion_balance"
              ),
              selected = value("calculation_type", "weighted_sum")
            )
          ),
          column(
            4,
            selectInput(
              ns("duplicates"),
              "Repeated measurements",
              c(
                "Skip calculation" = "skip",
                "Mean" = "mean",
                "Minimum" = "min",
                "Maximum" = "max"
              ),
              selected = value("duplicate_policy", "skip")
            )
          )
        ),
        textAreaInput(
          ns("description"),
          "Description",
          value("description", ""),
          width = "100%",
          rows = 2
        ),
        fluidRow(
          column(
            6,
            checkboxGroupInput(
              ns("matrices"),
              "Allowed matrices",
              look$matrices,
              selected = state$matrices,
              inline = TRUE
            )
          ),
          column(
            3,
            selectInput(
              ns("basis"),
              "Output reporting basis",
              c("None" = "", look$bases),
              selected = value("reporting_basis_id", "")
            )
          ),
          column(
            3,
            checkboxInput(
              ns("reported"),
              "Allow reported results",
              value("allow_reported", FALSE)
            ),
            checkboxInput(
              ns("paired"),
              "Require one origin",
              value("same_origin", FALSE)
            ),
            checkboxInput(ns("active"), "Active", value("active", FALSE))
          )
        ),
        h4("Contributing measurements"),
        helpText(
          "For a weighted sum or ion sum, all inputs can be optional. At least one usable measurement must be present. Zero counts. Select Omit unusable to ignore an optional measurement that is censored or rejected."
        ),
        helpText(
          "Select a row to edit it. Ion sums use input fractions, bases and fixed endpoints. For ratios, choose the same fraction for every input or leave all unset. A ratio with a % output is automatically multiplied by 100."
        ),
        DT::DTOutput(ns("inputs")),
        actionButton(ns("add"), "Add input"),
        actionButton(ns("edit"), "Edit selected"),
        actionButton(ns("remove"), "Remove selected"),
        tags$hr(),
        actionButton(ns("save"), "Review and save", class = "btn-primary"),
        if (!state$new) {
          actionButton(
            ns("delete"),
            "Delete definition",
            class = "btn-outline-danger"
          )
        }
      )
    })
    output$inputs <- DT::renderDT({
      x <- items()
      req(!is.null(x))
      look <- catalogue()
      label <- function(values, ids) names(values)[match(ids, values)]
      DT::datatable(
        data.frame(
          Parameter = label(look$parameters, x$input_parameter_id),
          Coefficient = x$coefficient,
          Required = x$required,
          Denominator = x$denominator,
          "Omit unusable" = x$omit_unusable,
          Fraction = label(look$fractions, x$sample_fraction_id),
          Basis = label(look$bases, x$reporting_basis_id),
          "Fixed pH" = x$endpoint_ph,
          check.names = FALSE
        ),
        rownames = FALSE,
        selection = "single",
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      )
    })
    editing <- reactiveVal(0L)
    input_dialog <- function(index) {
      look <- catalogue()
      editing(index)
      row <- items()[index, , drop = FALSE]
      field <- function(name, fallback = "") {
        if (!index || is.na(row[[name]])) fallback else row[[name]]
      }
      showModal(modalDialog(
        title = if (index) "Edit input" else "Add input",
        selectizeInput(
          ns("source"),
          "Parameter",
          c("Choose a parameter" = "", look$parameters),
          selected = field("input_parameter_id")
        ),
        numericInput(ns("factor"), "Coefficient", field("coefficient", 1)),
        checkboxInput(ns("required"), "Required", field("required", TRUE)),
        checkboxInput(
          ns("denominator"),
          "Denominator (negative term for ion balance)",
          field("denominator", FALSE)
        ),
        checkboxInput(
          ns("omit"),
          "Omit unusable measurements of this optional input",
          field("omit_unusable", FALSE)
        ),
        selectInput(
          ns("fraction"),
          "Fraction (ion sum or ratio)",
          c("None" = "", look$fractions),
          selected = field("sample_fraction_id")
        ),
        selectInput(
          ns("input_basis"),
          "Ion sum reporting basis",
          c("None" = "", look$bases),
          selected = field("reporting_basis_id")
        ),
        numericInput(
          ns("ph"),
          "Fixed endpoint pH (optional)",
          field("endpoint_ph", NA_real_)
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("apply"), "Apply input")
        )
      ))
    }
    observeEvent(input$add, input_dialog(0L))
    observeEvent(input$edit, input_dialog(req(input$inputs_rows_selected)))
    observeEvent(input$remove, {
      items(items()[-req(input$inputs_rows_selected), , drop = FALSE])
    })
    observeEvent(input$apply, {
      x <- items()
      id <- as.integer(input$source)
      index <- editing()
      if (
        is.na(id) ||
          id %in% x$input_parameter_id[seq_len(nrow(x)) != index] ||
          !is.finite(input$factor) ||
          input$factor == 0 ||
          (input$denominator && !input$required) ||
          (input$required && input$omit)
      ) {
        showNotification(
          "Choose a unique input and a nonzero coefficient. Denominators must be required. Only optional inputs can omit unusable values.",
          type = "error"
        )
        return()
      }
      x[if (index) index else nrow(x) + 1L, ] <- list(
        id,
        input$factor,
        input$required,
        input$denominator,
        input$omit,
        as.integer(input$fraction),
        as.integer(input$input_basis),
        input$ph
      )
      items(x)
      removeModal()
    })
    review <- function(delete) {
      req(permitted())
      state <- current()
      id <- if (state$new) as.integer(input$target) else state$row$parameter_id
      if (
        !length(id) ||
          is.na(id) ||
          (state$new && id %in% registry()$parameter_id)
      ) {
        showNotification("Choose an unused output parameter.", type = "error")
        return()
      }
      draft <- list(
        id = id,
        method = input$method,
        description = trimws(input$description),
        reported = input$reported,
        paired = input$paired,
        duplicates = input$duplicates,
        matrices = as.integer(input$matrices),
        basis = as.integer(input$basis),
        active = input$active,
        inputs = items(),
        original_inputs = state$inputs,
        original_matrices = state$matrices
      )
      pending(list(
        draft = draft,
        original = registry(),
        delete = delete,
        version = session$userData$AquaCache_version()
      ))
      choices <- catalogue()$parameters
      showModal(modalDialog(
        title = paste(
          if (delete) "Delete" else "Save",
          names(choices)[match(id, choices)]
        ),
        if (delete) {
          "This releases the parameter for direct entry and removes its generated results."
        } else {
          sprintf(
            "%s definition with %d inputs and %d matrices.",
            if (draft$active) "Active" else "Inactive",
            nrow(draft$inputs),
            length(draft$matrices)
          )
        },
        p(
          "Historical samples will be recalculated. Structural changes can replace generated result IDs. Inactive definitions have no generated results."
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm"), if (delete) "Delete" else "Save")
        )
      ))
    }
    observeEvent(input$save, review(FALSE))
    observeEvent(input$delete, review(TRUE))
    observeEvent(input$confirm, {
      job <- req(pending())
      pending(NULL)
      removeModal()
      req(
        permitted(),
        identical(job$version, session$userData$AquaCache_version())
      )
      tryCatch(
        {
          save_calculation(
            session$userData$AquaCache,
            job$draft,
            job$original,
            job$delete
          )
          reload(job$draft$id)
          showNotification("Calculation registry updated.", type = "message")
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
        }
      )
    })
  })
}
