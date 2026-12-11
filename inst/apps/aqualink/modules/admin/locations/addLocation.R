# UI and server code for add new location module

addLocationUI <- function(id) {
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
      )),
      HTML(
        ".shiny-split-layout > div {overflow: visible;}"
      )
    ),
    page_fluid(
      uiOutput(ns("banner")),
      uiOutput(ns("ui"))
    )
  )
}


addLocation <- function(id, inputs, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Location code auto-generation logic
    source(system.file(
      "apps/aqualink/modules/admin/locations/loc_code_auto_generate.R",
      package = "YGwater"
    ))

    auto_generate_server(input, session, ns, moduleData)

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "addLocation"
      )
    })

    # Assign the input value to a reactive right away (passed in from the main server) as it's reset to NULL as soon as this module is loaded
    moduleInputs <- reactiveValues(
      location = if (!is.null(inputs$location)) inputs$location else NULL
    )

    ensure_character <- function(x) {
      if (is.null(x)) {
        character(0)
      } else {
        as.character(x)
      }
    }

    parse_ids <- function(x) {
      vals <- ensure_character(x)
      vals <- vals[nzchar(vals)]
      if (!length(vals)) {
        integer(0)
      } else {
        out <- suppressWarnings(as.integer(vals))
        unique(out[!is.na(out)])
      }
    }

    normalize_optional_text <- function(x) {
      if (
        is.null(x) || !length(x) || is.na(x) || !nzchar(trimws(as.character(x)))
      ) {
        NA_character_
      } else {
        as.character(x)
      }
    }

    missing_numeric_input <- function(x) {
      is.null(x) || !length(x) || is.na(suppressWarnings(as.numeric(x)))
    }

    fetched_elevation <- reactiveVal(NULL)
    applied_elevation <- reactiveVal(FALSE)

    find_elevation_datum <- function(datum_name) {
      normalize <- function(x) {
        toupper(gsub("[^A-Z0-9]", "", trimws(as.character(x))))
      }
      target <- normalize(datum_name)
      datums <- moduleData$datums
      exact <- which(normalize(datums$datum_name_en) == target)
      if (length(exact)) {
        return(datums$datum_id[[exact[[1]]]])
      }
      # Canadian DEM services report CGVD28; use AquaCache's derived-elevation
      # datum when present rather than a year-specific HYDAT datum.
      if (identical(target, "CGVD28")) {
        approximate <- which(
          normalize(datums$datum_name_en) == "CGVD28APPROXIMATE"
        )
        if (length(approximate)) {
          return(datums$datum_id[[approximate[[1]]]])
        }
      }
      NA_integer_
    }

    collect_fn_modal_rows <- function(n_rows) {
      parsed_rows <- lapply(seq_len(n_rows), function(i) {
        lang <- input[[paste0("fn_language_", i)]]
        nm <- input[[paste0("fn_location_name_", i)]]
        data.frame(
          language_id = if (isTruthy(lang)) as.integer(lang) else NA_integer_,
          name = if (is.null(nm)) "" else as.character(nm),
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, parsed_rows)
    }

    pending_network_selection <- reactiveVal(character(0))
    pending_network_new <- reactiveVal(NULL)
    pending_project_selection <- reactiveVal(character(0))
    pending_project_new <- reactiveVal(NULL)
    fn_name_row_count <- reactiveVal(1L)
    fn_names <- reactiveVal(data.frame(
      language_id = integer(0),
      name = character(0)
    ))
    fn_names_draft <- reactiveVal(data.frame(
      language_id = integer(0),
      name = character(0)
    ))

    # Get some data from aquacache
    moduleData <- reactiveValues()

    getModuleData <- function() {
      moduleData$exist_locs <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT l.location_id, l.location_code, l.name, l.name_fr, l.alias, l.latitude, l.longitude, l.note, l.contact, l.share_with, l.location_type AS location_type_id, lt.type AS location_type, l.install_purpose, l.current_purpose, l.jurisdictional_relevance, l.anthropogenic_influence, l.sentinel_location, COALESCE(string_agg(DISTINCT n.name, ', ' ORDER BY n.name), '') AS network 
        FROM public.locations l
        LEFT JOIN public.location_types lt ON l.location_type = lt.type_id
        LEFT JOIN public.locations_networks ln ON l.location_id = ln.location_id
        LEFT JOIN public.networks n ON ln.network_id = n.network_id
        GROUP BY l.location_id, l.location_code, l.name, l.name_fr, l.alias, l.latitude, l.longitude, l.note, l.contact, l.share_with, l.location_type, lt.type, l.install_purpose, l.current_purpose, l.jurisdictional_relevance, l.anthropogenic_influence, l.sentinel_location"
      )
      moduleData$exist_locs$network <- factor(
        ifelse(
          is.na(moduleData$exist_locs$network),
          "",
          moduleData$exist_locs$network
        )
      )
      moduleData$loc_types <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM public.location_types"
      )
      moduleData$organizations <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT organization_id, name FROM public.organizations"
      )
      # limit documents to those that are data sharing agreements, which requires a join on table document_types
      moduleData$agreements <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT document_id, name, description FROM files.documents WHERE document_type_id = (SELECT document_type_id FROM files.document_types WHERE document_type_en = 'data sharing agreement')"
      )
      moduleData$datums <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT datum_id, datum_name_en FROM public.datum_list"
      )
      moduleData$datum_conversions <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM public.datum_conversions WHERE current IS TRUE"
      )
      moduleData$networks <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT network_id, name FROM public.networks"
      )
      moduleData$projects <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT project_id, name FROM public.projects"
      )
      moduleData$users <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT * FROM public.get_shareable_principals_for('public.locations');"
      ) # This is a helper function run with SECURITY DEFINER and created by postgres that pulls all user groups (plus public_reader) with select privileges on a table
      moduleData$languages <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT language_id, language_name_en, language_name_fr FROM public.languages ORDER BY language_name_en"
      )
    }

    getModuleData() # Initial data load

    update_network_selectize <- function(selected = character(0)) {
      updateSelectizeInput(
        session,
        "network",
        choices = stats::setNames(
          moduleData$networks$network_id,
          moduleData$networks$name
        ),
        selected = ensure_character(selected)
      )
    }

    update_project_selectize <- function(selected = character(0)) {
      updateSelectizeInput(
        session,
        "project",
        choices = stats::setNames(
          moduleData$projects$project_id,
          moduleData$projects$name
        ),
        selected = ensure_character(selected)
      )
    }

    output$ui <- renderUI({
      networks <- isolate(moduleData$networks)
      projects <- isolate(moduleData$projects)

      req(
        moduleData$exist_locs,
        moduleData$loc_types,
        moduleData$organizations,
        moduleData$agreements,
        moduleData$datums,
        networks,
        projects,
        moduleData$users,
        moduleData$languages
      )
      tagList(
        radioButtons(
          ns("mode"),
          NULL,
          choices = c(
            "Add new location" = "add",
            "Modify existing location" = "modify"
          ),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.mode == 'modify'",
          ns = ns,
          accordion(
            id = ns("accordion1"),
            open = "locations_table_panel",
            accordion_panel(
              id = ns("locations_table_panel"),
              title = "Select location to modify",
              DT::DTOutput(ns("loc_table"))
            )
          )
        ),
        # Add toggle for WSC/ not WSC location, which will dictate order of fields and which fields are shown
        conditionalPanel(
          condition = "input.mode == 'add'",
          ns = ns,
          radioButtons(
            ns("wsc_location"),
            "Is this a Water Survey of Canada location?",
            choices = c("Yes" = "yes", "No" = "no"),
            selected = "no",
            inline = TRUE
          )
        ),
        hr(),
        # Placeholder uiOutput for conditional panel with a different order depending on if WSC or not and with some different fields
        uiOutput(ns("wsc_conditional_panel")),

        splitLayout(
          cellWidths = c("33.3%", "33.3%", "33.3%"),
          selectizeInput(
            ns("from_datum_id"),
            "Vertical datum from (Assumed datum is station 0)",
            choices = stats::setNames(
              moduleData$datums$datum_id,
              titleCase(moduleData$datums$datum_name_en, "en")
            ),
            selected = 10,
            width = "100%",
            multiple = FALSE
          ) |>
            tooltip(
              "This should almost always be 'Assumed Datum', the local measurements."
            ),
          selectizeInput(
            ns("to_datum_id"),
            "Vertical datum to (Use assumed datum if no conversion to apply)",
            choices = stats::setNames(
              moduleData$datums$datum_id,
              titleCase(moduleData$datums$datum_name_en, "en")
            ),
            selected = 10,
            width = "100%",
            multiple = FALSE
          ) |>
            tooltip(
              "This is the datum you want to convert to. Use 'Assumed Datum' if no conversion is needed."
            ),
          numericInput(
            ns("elev"),
            "Elevation conversion (meters)",
            value = 0,
            width = "100%"
          )
        ),
        helpText(
          "If the elevation is unknown or of poor accuracy, leave it blank to estimate it automatically when the location is added, or fetch an estimate now to review its source and datum."
        ),
        conditionalPanel(
          condition = "input.mode == 'add'",
          ns = ns,
          bslib::input_task_button(
            ns("fetch_elevation"),
            "Fetch elevation estimate"
          )
        ),
        uiOutput(ns("elev_warning")),

        hr(),
        # Add UI for well association
        uiOutput(ns("saved_well_note")),
        checkboxInput(
          ns("associate_well"),
          "Associate with nearby well",
          value = FALSE
        ),
        conditionalPanel(
          condition = "input.associate_well == true",
          ns = ns,
          splitLayout(
            cellWidths = c("40%", "40%", "20%"),
            numericInput(
              ns("well_radius_m"),
              "Well search radius (meters)",
              value = 500,
              min = 0,
              width = "100%"
            ),
            uiOutput(ns("nearby_well_count")),
            actionButton(
              ns("choose_well"),
              "Select a nearby well",
              width = "100%"
            )
          ),
          uiOutput(ns("selected_well_note")),
        ),
        hr(),

        selectizeInput(
          ns("share_with"),
          "Share with groups (1 or more, type your own if not in list)",
          choices = moduleData$users$role_name,
          selected = "public_reader",
          multiple = TRUE,
          options = list(create = TRUE),
          width = "100%"
        ) |>
          tooltip(
            "Select the user groups that should have access to this timeseries data. 'public_reader' allows anyone with access to the system to view the data. You can select multiple groups IF public_reader is not one of them."
          ),

        textInput(
          ns("loc_contact"),
          "Contact details (optional)",
          width = "100%"
        ),

        splitLayout(
          cellWidths = c("50%", "50%"),
          selectizeInput(
            ns("network"),
            "Network(s) (type your own if not in list)",
            choices = stats::setNames(
              networks$network_id,
              networks$name
            ),
            multiple = TRUE,
            options = list(
              create = TRUE,
              placeholder = "Optional but recommended"
            ), # With a choice to allow users to add a network
            width = "100%"
          ),
          selectizeInput(
            ns("project"),
            "Project(s) (type your own if not in list)",
            choices = stats::setNames(
              projects$project_id,
              projects$name
            ),
            multiple = TRUE,
            options = list(
              create = TRUE,
              placeholder = "Optional"
            ), # With a choice to allow users to add a project
            width = "100%"
          )
        ),

        splitLayout(
          cellWidths = c("50%", "50%"),
          checkboxInput(
            ns("loc_jurisdictional_relevance"),
            "Publicly relevant (i.e. should be seen by the public)",
            value = TRUE
          ),
          checkboxInput(
            ns("loc_anthropogenic_influence"),
            "Influenced by human activity (dams, upstream mining, etc.)",
            value = FALSE
          )
        ),

        textInput(
          ns("loc_install_purpose"),
          "Installation or establishment purpose (optional)",
          placeholder = "Optional",
          width = "100%"
        ),
        textInput(
          ns("loc_current_purpose"),
          "Current purpose (optional)",
          placeholder = "Optional",
          width = "100%"
        ),
        textInput(
          ns("loc_note"),
          "Location note",
          placeholder = "Optional",
          width = "100%"
        ),
        actionButton(ns("add_loc"), "Add location", width = "100%")
      )
    }) # End of renderUI for main UI

    # Don't show the WSC-specific layout if modifying a location.
    observeEvent(input$mode, {
      if (input$mode == "modify") {
        updateRadioButtons(session, "wsc_location", selected = "no")
      }
    })

    # Show different field order and some different fields if it's a WSC location, since for WSC locations we can auto-populate some fields from HYDAT. If it's not a WSC location, show the auto-generate button for location codes and put it at the bottom since it's less relevant if not using HYDAT codes.
    observeEvent(input$wsc_location, {
      req(input$wsc_location)
      req(input$mode)
      req(hydat$exists)

      if (input$wsc_location == 'yes' && hydat$exists && input$mode == "add") {
        # It's a WSC location and we're adding a new location and hydat is available.
        output$wsc_conditional_panel <- renderUI({
          tagList(
            htmlOutput(ns("hydat_note")),
            splitLayout(
              cellWidths = c("60%", "40%"),
              textInput(
                ns("loc_code"),
                "Location code (must not exist already)",
                width = "100%"
              ),
              # Don't show the HYDAT button unless we detect HYDAT is available
              actionButton(
                ns("hydat_fill"),
                "Auto-fill fields from HYDAT",
                style = "display: none; margin-top: 30px;",
                width = "100%",
              )
            ),
            splitLayout(
              cellWidths = c("33%", "33%", "33%"),
              textInput(
                ns("loc_name"),
                "Location name (must not exist already)",
                if (isTruthy(moduleInputs$location)) {
                  moduleInputs$location
                } else {
                  NULL
                },
                width = "100%"
              ),
              textInput(
                ns("loc_name_fr"),
                "French location name (leave blank if unable to translate)",
                width = "100%"
              ),
              textInput(
                ns("alias"),
                "Alias (optional)",
                width = "100%"
              )
            ),
            uiOutput(ns("fn_names_summary")),
            actionButton(
              ns("open_fn_names_modal"),
              "Add/Modify names in other languages",
              width = "100%"
            ),
            hr(),
            selectizeInput(
              ns("loc_type"),
              "Location type",
              choices = stats::setNames(
                moduleData$loc_types$type_id,
                moduleData$loc_types$type
              ),
              multiple = TRUE, # This is to force a default of nothing selected - overridden with options
              options = list(maxItems = 1),
              width = "100%"
            ),
            uiOutput(ns("nearby_location_warning")),
            splitLayout(
              cellWidths = c("40%", "40%", "20%"),
              numericInput(
                ns("lat"),
                "Latitude (decimal degrees, WGS84)",
                value = NA,
                width = "100%"
              ) |>
                tooltip(
                  "Latitude in decimal degrees, e.g. 62.1234. Positive values indicate northern hemisphere."
                ),
              numericInput(
                ns("lon"),
                "Longitude (decimal degrees, WGS84)",
                value = NA,
                width = "100%",
              ) |>
                tooltip(
                  "Longitude in decimal degrees, e.g. -135.1234. Negative values indicate western hemisphere."
                ),
              actionButton(
                ns("open_map"),
                "Choose or show coordinates on map",
                icon = icon("map-location-dot"),
                width = "100%",
                # Bump it down a bit to align with numericInputs
                style = "margin-top: 30px;"
              )
            ),
            uiOutput(ns("lat_warning")),
            uiOutput(ns("lon_warning"))
          )
        })
      } else {
        # Not a WSC location, or modifying an existing location, so show the regular fields and auto-generate button at the bottom
        output$wsc_conditional_panel <- renderUI({
          tagList(
            splitLayout(
              cellWidths = c("33%", "33%", "33%"),
              textInput(
                ns("loc_name"),
                "Location name (must not exist already)",
                if (isTruthy(moduleInputs$location)) {
                  moduleInputs$location
                } else {
                  NULL
                },
                width = "100%"
              ),
              textInput(
                ns("loc_name_fr"),
                "French location name (leave blank if unable to translate)",
                width = "100%"
              ),
              textInput(
                ns("alias"),
                "Alias (optional)",
                width = "100%"
              )
            ),
            uiOutput(ns("fn_names_summary")),
            actionButton(
              ns("open_fn_names_modal"),
              "Add/Modify names in other languages",
              width = "100%"
            ),
            hr(),
            selectizeInput(
              ns("loc_type"),
              "Location type",
              choices = stats::setNames(
                moduleData$loc_types$type_id,
                moduleData$loc_types$type
              ),
              multiple = TRUE, # This is to force a default of nothing selected - overridden with options
              options = list(maxItems = 1),
              width = "100%"
            ),
            uiOutput(ns("nearby_location_warning")),
            splitLayout(
              cellWidths = c("40%", "40%", "20%"),
              numericInput(
                ns("lat"),
                "Latitude (decimal degrees, WGS84)",
                value = NA,
                width = "100%"
              ) |>
                tooltip(
                  "Latitude in decimal degrees, e.g. 62.1234. Positive values indicate northern hemisphere."
                ),
              numericInput(
                ns("lon"),
                "Longitude (decimal degrees, WGS84)",
                value = NA,
                width = "100%",
              ) |>
                tooltip(
                  "Longitude in decimal degrees, e.g. -135.1234. Negative values indicate western hemisphere."
                ),
              actionButton(
                ns("open_map"),
                "Choose or show coordinates on map",
                icon = icon("map-location-dot"),
                width = "100%",
                # Bump it down a bit to align with numericInputs
                style = "margin-top: 30px;"
              )
            ),
            uiOutput(ns("lat_warning")),
            uiOutput(ns("lon_warning")),

            # Tell the user that they should auto-generate unless they have a good reason not to, and the code they want uses national hydro network codes already
            tags$div(
              strong(
                "Important: use the auto-generate button to create a unique location code UNLESS you have a specific code to use AND it's based on National Hydro Network codes."
              ),
              style = "margin-bottom: 10px; font-style: bold; color: #555;"
            ),
            splitLayout(
              cellWidths = c("60%", "40%"),
              textInput(
                ns("loc_code"),
                "Location code (must not exist already)",
                width = "100%"
              ),
              # Auto-generate button, from file 'loc_code_auto_generate.R' for auto-generating location codes from NHN basins (not applicable if WSC location)
              auto_generate_ui(ns = ns)
            )
          )
        })
      }
    })

    ## Observers to modify existing entry ##########################################
    selected_loc <- reactiveVal(NULL)

    output$loc_table <- DT::renderDT({
      tbl <- moduleData$exist_locs
      tbl$location_code <- as.factor(tbl$location_code)
      tbl$name <- as.factor(tbl$name)
      tbl$name_fr <- as.factor(tbl$name_fr)
      tbl$location_type <- as.factor(tbl$location_type)
      # Truncate the notes to 30 characters
      tbl$note <- paste0(substr(tbl$note, 1, 30), "...")
      DT::datatable(
        tbl,
        selection = "single",
        options = list(
          columnDefs = list(list(targets = c(0, 9), visible = FALSE)), # Hide location_id and location_type_id columns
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
      bindEvent(moduleData$exist_locs)

    # Observe row selection and update inputs accordingly
    observeEvent(input$loc_table_rows_selected, {
      sel <- input$loc_table_rows_selected
      if (length(sel) > 0) {
        loc_id <- moduleData$exist_locs[sel, "location_id"]
        selected_loc(loc_id)
        details <- moduleData$exist_locs[
          moduleData$exist_locs$location_id == loc_id,
        ]
        datum_details <- moduleData$datum_conversions[
          moduleData$datum_conversions$location_id == loc_id,
        ]
        if (nrow(datum_details) == 0) {
          datum_details <- data.frame(
            from_datum_id = 10,
            to_datum_id = 10,
            conversion_m = 0
          )
        }

        if (nrow(details) > 0) {
          updateTextInput(session, "loc_code", value = details$location_code)
          updateTextInput(session, "loc_name", value = details$name)

          existing_fn_names <- DBI::dbGetQuery(
            session$userData$AquaCache,
            "SELECT language_id, name FROM public.location_names WHERE location_id = $1 ORDER BY language_id",
            params = list(loc_id)
          )
          fn_names(existing_fn_names)
          fn_names_draft(existing_fn_names)
          fn_name_row_count(max(1L, nrow(existing_fn_names)))
          updateTextInput(session, "loc_name_fr", value = details$name_fr)
          updateTextInput(session, "alias", value = details$alias)
          updateSelectizeInput(
            session,
            "loc_type",
            selected = details$location_type_id
          )
          updateNumericInput(session, "lat", value = details$latitude)
          updateNumericInput(session, "lon", value = details$longitude)
          updateSelectizeInput(
            session,
            "share_with",
            selected = array_to_text(details$share_with)
          )

          updateTextInput(session, "loc_contact", value = details$contact)
          updateSelectizeInput(
            session,
            "from_datum_id",
            selected = datum_details$from_datum_id
          )
          updateSelectizeInput(
            session,
            "to_datum_id",
            selected = datum_details$to_datum_id
          )
          updateNumericInput(
            session,
            "elev",
            value = datum_details$conversion_m
          )
          nids <- DBI::dbGetQuery(
            session$userData$AquaCache,
            sprintf(
              "SELECT network_id FROM public.locations_networks WHERE location_id = %d",
              loc_id
            )
          )
          updateSelectizeInput(session, "network", selected = nids$network_id)
          pids <- DBI::dbGetQuery(
            session$userData$AquaCache,
            sprintf(
              "SELECT project_id FROM public.locations_projects WHERE location_id = %d",
              loc_id
            )
          )
          updateSelectizeInput(session, "project", selected = pids$project_id)
          updateCheckboxInput(
            session,
            "loc_jurisdictional_relevance",
            value = details$jurisdictional_relevance
          )
          updateCheckboxInput(
            session,
            "loc_anthropogenic_influence",
            value = details$anthropogenic_influence
          )
          updateTextInput(
            session,
            "loc_install_purpose",
            value = details$install_purpose
          )
          updateTextInput(
            session,
            "loc_current_purpose",
            value = details$current_purpose
          )
          updateTextInput(session, "loc_note", value = details$note)
        }
      } else {
        selected_loc(NULL)
        fn_names(data.frame(language_id = integer(0), name = character(0)))
        fn_names_draft(data.frame(
          language_id = integer(0),
          name = character(0)
        ))
        fn_name_row_count(1L)
      }
    })

    observeEvent(input$mode, {
      if (input$mode == "modify") {
        updateActionButton(session, "add_loc", label = "Update location")
      } else {
        # Adding a new station
        updateActionButton(session, "add_loc", label = "Add location")

        # If was on 'modify' prior, show a modal to the user asking if they want to clear fields
        if (!is.null(selected_loc())) {
          if (!just_updated()) {
            showModal(modalDialog(
              title = "Clear fields?",
              "You have switched to 'add new' mode. Do you want to clear all fields to add a new location?",
              easyClose = TRUE,
              footer = tagList(
                actionButton(ns("close"), "No, keep current values"),
                actionButton(
                  ns("confirm_clear_fields"),
                  "Yes, clear fields"
                )
              )
            ))
          } else {
            just_updated(FALSE)
          }
        }
      }
    })

    observeEvent(input$confirm_clear_fields, {
      # Clear all fields
      updateTextInput(session, "loc_code", value = "")
      updateTextInput(session, "loc_name", value = "")
      updateTextInput(session, "loc_name_fr", value = "")
      updateTextInput(session, "alias", value = "")
      updateNumericInput(session, "lat", value = NA)
      updateNumericInput(session, "lon", value = NA)
      updateSelectizeInput(session, "loc_type", selected = character(0))
      updateSelectizeInput(
        session,
        "share_with",
        selected = "public_reader"
      )
      updateTextInput(session, "loc_contact", value = "")
      updateSelectizeInput(session, "from_datum_id", selected = 10)
      updateSelectizeInput(session, "to_datum_id", selected = character(0))
      updateNumericInput(session, "elev", value = NA)
      updateSelectizeInput(session, "network", selected = character(0))
      updateSelectizeInput(session, "project", selected = character(0))
      updateCheckboxInput(
        session,
        "loc_jurisdictional_relevance",
        value = TRUE
      )
      updateCheckboxInput(
        session,
        "loc_anthropogenic_influence",
        value = FALSE
      )
      updateTextInput(session, "loc_install_purpose", value = "")
      updateTextInput(session, "loc_current_purpose", value = "")
      updateTextInput(session, "loc_note", value = "")
      updateCheckboxInput(session, "associate_well", value = FALSE)
      removeModal()
      selected_loc(NULL)
    })

    observeEvent(input$close, {
      removeModal()
    })

    ## Hydat fill ###############################################################
    # Detect if the user's location code is present in hydat. If so, show a button to enable them to auto-populate fields with hydat info
    hydat <- reactiveValues(exists = FALSE, stns = NULL)

    safe <- function(expr) tryCatch(expr, error = function(e) NULL)

    # Download hydat from Shiny, bypassing tidyhydat downloader because it's blocked on a HEAD request
    download_hydat <- function() {
      dest_dir <- tidyhydat::hy_dir()
      dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)
      remote_ver <- tidyhydat::hy_remote() # e.g. "20250701"
      # hy_base_url() is internal; fetch it safely
      hy_base_url <- get("hy_base_url", asNamespace("tidyhydat"))()
      url <- paste0(hy_base_url, "Hydat_sqlite3_", remote_ver, ".zip")

      tmp_zip <- tempfile("hydat_", fileext = ".zip")
      ex_dir <- file.path(tempdir(), "hydat_extracted")
      dir.create(ex_dir, showWarnings = FALSE)

      # Use GET (works when HEAD is blocked)
      curl::curl_download(
        url,
        destfile = tmp_zip,
        handle = curl::new_handle(
          useragent = "Mozilla/5.0",
          followlocation = TRUE
        )
      )
      utils::unzip(tmp_zip, exdir = ex_dir, overwrite = TRUE)

      # Copy the sqlite DB into place (name inside the zip can vary)
      sqlite_src <- list.files(
        ex_dir,
        pattern = "\\.sqlite3$",
        full.names = TRUE
      )
      if (length(sqlite_src) == 0) {
        stop("HYDAT zip did not contain a .sqlite3 file")
      }
      hydat_path <- file.path(dest_dir, "Hydat.sqlite3")
      file.copy(sqlite_src[1], hydat_path, overwrite = TRUE)
      unlink(c(tmp_zip, ex_dir), recursive = TRUE)
    }

    db_path <- safe(tidyhydat::hy_downloaded_db())
    download_new_hydat <- FALSE
    if (!is.null(db_path)) {
      if (file.exists(db_path)) {
        # Compare versions safely
        local_ver <- safe(as.Date(tidyhydat::hy_version(db_path)$Date))
        local_ver <- gsub("-", "", as.character(local_ver))
        remote_ver <- safe(tidyhydat::hy_remote())
        if (!is.null(local_ver) && !is.null(remote_ver)) {
          if (local_ver != remote_ver) {
            showNotification(
              "A newer HYDAT is available. Attempting update, please be patient. A success message will appear once the download is complete.",
              type = "warning",
              duration = 20
            )
            safe(download_hydat()) # Download new version
            # try to refresh version
            db_path <- safe(tidyhydat::hy_downloaded_db())
            local_ver <- if (!is.null(db_path)) {
              safe(as.Date(tidyhydat::hy_version(db_path)$Date)) |>
                gsub("-", "", x = _)
            } else {
              NULL
            }
            if (!is.null(local_ver) && !is.null(remote_ver)) {
              if (identical(local_ver, remote_ver)) {
                showNotification("HYDAT updated.", type = "message")
              } else {
                showNotification(
                  "HYDAT update failed; using existing local copy.",
                  type = "error"
                )
              }
            } else {
              showNotification(
                "HYDAT update failed; using existing local copy.",
                type = "error"
              )
            }
          }
        }
        stns <- safe(tidyhydat::hy_stations())
        if (!is.null(stns)) {
          hydat$stns <- stns$STATION_NUMBER
          hydat$exists <- TRUE
        } else {
          hydat$stns <- character(0)
          hydat$exists <- TRUE
        }
      } else {
        download_new_hydat <- TRUE
      }
    } else {
      download_new_hydat <- TRUE
    }

    if (download_new_hydat) {
      showNotification(
        "No local HYDAT found. Attempting download, please be patient. A success message will appear once the download is complete.",
        type = "warning",
        duration = 20
      )
      safe(download_hydat()) # Download new version
      db_path <- safe(tidyhydat::hy_downloaded_db())
      if (!is.null(db_path)) {
        if (file.exists(db_path)) {
          stns <- safe(tidyhydat::hy_stations())
          if (!is.null(stns)) {
            hydat$stns <- stns$STATION_NUMBER
            hydat$exists <- TRUE
            showNotification("HYDAT downloaded.", type = "message")
          } else {
            hydat$stns <- character(0)
            hydat$exists <- TRUE
            showNotification(
              "HYDAT (Water Survey of Canada database) download failed; related functions will not be available.",
              type = "error"
            )
          }
        }
      } else {
        hydat$stns <- character(0)
        hydat$exists <- FALSE
        showNotification(
          "HYDAT (Water Survey of Canada database) download failed; related functions will not be available.",
          type = "error"
        )
      }
    }

    if (hydat$exists) {
      output$hydat_note <- renderUI({
        HTML(
          "<b>Entering a Water Survey of Canada code will allow you to auto-populate fields with their information if the location code exists.</b><br>"
        )
      })
      # Show the 'Is this a Water Survey of Canada location?' question if HYDAT is available, since it allows auto-population of fields for WSC stations. If HYDAT is not available, hide the question and related button.
      shinyjs::show("wsc_location")
    } else {
      shinyjs::hide("wsc_location")
      updateRadioButtons(session, "wsc_location", selected = "no")
    }

    observeEvent(
      input$loc_code,
      {
        # Observe loc_code inputs and, if possible, show the button to auto-populate fields
        req(input$loc_code)
        if (hydat$exists) {
          if (input$loc_code %in% hydat$stns) {
            shinyjs::show("hydat_fill")
          } else {
            shinyjs::hide("hydat_fill")
          }
        } else {
          shinyjs::hide("hydat_fill") # If HYDAT is not available, hide the button
        }

        # Check if the location code already exists in the database. If yes, make the selectizeInput pink
        if (input$mode == "modify") {
          shinyjs::js$backgroundCol(ns("loc_code"), "#fff")
        } else {
          if (input$loc_code %in% moduleData$exist_locs$location_code) {
            shinyjs::js$backgroundCol(ns("loc_code"), "#fdd")
            showNotification(
              "This location code already exists and you're on the 'add new timeseries' mode.",
              type = "warning",
              duration = 10
            )
          } else {
            shinyjs::js$backgroundCol(ns("loc_code"), "#fff")
          }
        }
      },
      ignoreInit = TRUE
    )

    ## Validation helpers for other inputs -----------------------------------
    observeEvent(
      input$loc_name,
      {
        req(input$loc_name)
        if (input$mode == "modify") {
          shinyjs::js$backgroundCol(ns("loc_name"), "#fff")
        } else {
          if (input$loc_name %in% moduleData$exist_locs$name) {
            shinyjs::js$backgroundCol(ns("loc_name"), "#fdd")
          } else {
            shinyjs::js$backgroundCol(ns("loc_name"), "#fff")
          }
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$hydat_fill,
      {
        req(input$loc_code, hydat$exists)
        # Get the station info from hydat
        stn <- tidyhydat::hy_stations(input$loc_code)
        if (nrow(stn) == 0) {
          return()
        }
        if (hydat$exists) {
          datum <- tidyhydat::hy_stn_datum_conv(input$loc_code)
        } else {
          datum <- data.frame()
        }
        if (nrow(datum) == 0) {
          showModal(modalDialog(
            "No datum conversion found for this station in HYDAT.",
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
          updateSelectizeInput(session, "from_datum_id", selected = 10)
          updateSelectizeInput(
            session,
            "to_datum_id",
            selected = character(0)
          )
          updateNumericInput(session, "elev", value = NA)
        } else {
          datum_list <- tidyhydat::hy_datum_list()
          # Replace DATUM_FROM with DATUM_ID
          datum$DATUM_FROM_ID <- datum_list$DATUM_ID[match(
            datum$DATUM_FROM,
            datum_list$DATUM_EN
          )]
          # Replace DATUM_TO with DATUM_ID
          datum$DATUM_TO_ID <- datum_list$DATUM_ID[match(
            datum$DATUM_TO,
            datum_list$DATUM_EN
          )]

          # Drop original DATUM_FROM and DATUM_TO columns
          datum <- datum[, c(
            "STATION_NUMBER",
            "DATUM_FROM_ID",
            "DATUM_TO_ID",
            "CONVERSION_FACTOR"
          )]
          updateSelectizeInput(
            session,
            "from_datum_id",
            selected = datum$DATUM_FROM_ID[nrow(datum)]
          )
          updateSelectizeInput(
            session,
            "to_datum_id",
            selected = datum$DATUM_TO_ID[nrow(datum)]
          )
          updateNumericInput(
            session,
            "elev",
            value = datum$CONVERSION_FACTOR[nrow(datum)]
          )
        }

        updateTextInput(
          session,
          "loc_name",
          value = titleCase(stn$STATION_NAME, "en")
        )
        updateNumericInput(session, "lat", value = stn$LATITUDE)
        updateNumericInput(session, "lon", value = stn$LONGITUDE)

        updateTextInput(
          session,
          "loc_note",
          value = paste0(
            "Station metadata from HYDAT version ",
            substr(tidyhydat::hy_version()$Date[1], 1, 10)
          )
        )
        updateSelectizeInput(
          session,
          "network",
          selected = moduleData$networks[
            moduleData$networks$name == "Canada Yukon Hydrometric Network",
            "network_id"
          ]
        )
      },
      ignoreInit = TRUE
    )

    ## Make messages for lat/lon warnings #########################################
    # Reactive values to track warnings
    warnings <- reactiveValues(lat = NULL, lon = NULL, elev = NULL)

    elevation_lookup <- aqualink_elevation_lookup(function() {
      list(
        lat = suppressWarnings(as.numeric(input$lat)),
        lon = suppressWarnings(as.numeric(input$lon)),
        mode = input$mode
      )
    })

    observeEvent(
      input$fetch_elevation,
      {
        request <- elevation_lookup$coordinates()
        lat <- request$lat
        lon <- request$lon
        if (
          !identical(request$mode, "add") ||
            length(lat) != 1L ||
            length(lon) != 1L ||
            !is.finite(lat) ||
            !is.finite(lon) ||
            lat < -90 ||
            lat > 90 ||
            lon < -180 ||
            lon > 180
        ) {
          showModal(modalDialog(
            "Enter valid latitude and longitude before fetching an elevation.",
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
          return()
        }

        fetched_elevation(NULL)
        applied_elevation(FALSE)
        elevation_lookup$task$invoke(request)
      },
      ignoreInit = TRUE
    )

    observeEvent(
      elevation_lookup$result(),
      {
        result <- elevation_lookup$result()
        if (!is.null(result$error)) {
          fetched_elevation(NULL)
          showModal(modalDialog(
            paste("Elevation lookup failed:", result$error),
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
          return()
        }
        details <- result$details
        if (
          is.null(details) ||
            length(details$elevation) != 1L ||
            !is.finite(details$elevation)
        ) {
          fetched_elevation(NULL)
          showModal(modalDialog(
            "No elevation was returned by the available services. You can leave the field blank and AquaCache will retry when the location is added.",
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
          return()
        }

        datum_id <- find_elevation_datum(details$vertical_datum)
        fetched_elevation(list(
          details = details,
          request = result$request,
          datum_id = datum_id
        ))
        metadata_row <- function(label, value) {
          tags$tr(tags$th(label), tags$td(value))
        }
        metadata <- tagList(
          tags$p(
            "Review the elevation estimate before applying it to the form."
          ),
          tags$table(
            class = "table table-sm",
            tags$tbody(
              metadata_row("Elevation", paste0(details$elevation, " m")),
              metadata_row("Source", details$source),
              metadata_row("Resolution", paste0(details$resolution, " m")),
              metadata_row("Vertical datum", details$vertical_datum)
            )
          )
        )
        if (is.na(datum_id)) {
          metadata <- tagAppendChildren(
            metadata,
            tags$p(
              "This datum is not in the current datum list. It will be added automatically when you add the location."
            )
          )
        }
        showModal(modalDialog(
          title = "Elevation estimate",
          metadata,
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("use_fetched_elevation"), "Use this elevation"),
            modalButton("Close")
          )
        ))
      }
    )

    observeEvent(
      input$use_fetched_elevation,
      {
        estimate <- fetched_elevation()
        req(estimate)
        if (!identical(estimate$request, elevation_lookup$coordinates())) {
          showModal(modalDialog(
            "The coordinates changed after this estimate was fetched. Fetch a new estimate for the current coordinates.",
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
          return()
        }

        updateSelectizeInput(session, "from_datum_id", selected = 10)
        if (is.na(estimate$datum_id)) {
          updateSelectizeInput(session, "to_datum_id", selected = character(0))
        } else {
          updateSelectizeInput(
            session,
            "to_datum_id",
            selected = estimate$datum_id
          )
        }
        updateNumericInput(
          session,
          "elev",
          value = estimate$details$elevation
        )
        applied_elevation(TRUE)
        removeModal()
      },
      ignoreInit = TRUE
    )

    # Update reactive values for latitude warning
    observe({
      req(input$lat)
      if (input$lat < 0) {
        warnings$lat <- "Warning: Latitude is negative. Are you sure your location is in the southern hemisphere?"
        shinyjs::js$backgroundCol(ns("lat"), "#fdd")
      } else if (input$lat > 90 || input$lat < -90) {
        warnings$lat <- "Error: Latitude cannot exceed + or - 90 degrees."
        shinyjs::js$backgroundCol(ns("lat"), "#fdd")
      } else {
        warnings$lat <- NULL
        shinyjs::js$backgroundCol(ns("lat"), "#fff")
      }
    })
    # Update reactive values for longitude warning
    observe({
      req(input$lon)
      if (input$lon < -180 || input$lon > 180) {
        warnings$lon <- "Error: Longitude must be between -180 and 180 degrees."
        shinyjs::js$backgroundCol(ns("lon"), "#fdd")
      } else if (input$lon > 0) {
        warnings$lon <- "Warning: Longitude is positive. Are you sure your location is east of the prime meridian?"
        shinyjs::js$backgroundCol(ns("lon"), "#fdd")
      } else {
        warnings$lon <- NULL
        shinyjs::js$backgroundCol(ns("lon"), "#fff")
      }
    })

    # Render latitude and longitude warnings dynamically
    output$lat_warning <- renderUI({
      if (!is.null(warnings$lat)) {
        div(
          style = "color: red; font-size: 12px; margin-top: -10px; margin-bottom: 10px",
          warnings$lat
        )
      }
    })
    output$lon_warning <- renderUI({
      if (!is.null(warnings$lon)) {
        div(
          style = "color: red; font-size: 12px; margin-top: -10px; margin-bottom: 10px;",
          warnings$lon
        )
      }
    })

    distance_meters <- function(lat1, lon1, lat2, lon2) {
      earth_radius <- 6371000
      to_rad <- pi / 180
      lat1 <- lat1 * to_rad
      lon1 <- lon1 * to_rad
      lat2 <- lat2 * to_rad
      lon2 <- lon2 * to_rad
      delta_lat <- lat2 - lat1
      delta_lon <- lon2 - lon1
      a <- sin(delta_lat / 2)^2 +
        cos(lat1) * cos(lat2) * sin(delta_lon / 2)^2
      c <- 2 * atan2(sqrt(a), sqrt(1 - a))
      earth_radius * c
    }

    nearby_existing_location <- reactive({
      lat <- suppressWarnings(as.numeric(input$lat))
      lon <- suppressWarnings(as.numeric(input$lon))
      if (
        length(lat) == 0 ||
          length(lon) == 0 ||
          is.na(lat) ||
          is.na(lon) ||
          lat < -90 ||
          lat > 90 ||
          lon < -180 ||
          lon > 180
      ) {
        return(NULL)
      }

      locs <- moduleData$exist_locs
      if (is.null(locs) || nrow(locs) == 0) {
        return(NULL)
      }

      locs$latitude <- as.numeric(locs$latitude)
      locs$longitude <- as.numeric(locs$longitude)
      locs <- locs[
        is.finite(locs$latitude) &
          is.finite(locs$longitude) &
          locs$latitude >= -90 &
          locs$latitude <= 90 &
          locs$longitude >= -180 &
          locs$longitude <= 180,
      ]

      current_location_id <- selected_loc()
      if (!is.null(current_location_id)) {
        locs <- locs[locs$location_id != current_location_id, ]
      }
      if (nrow(locs) == 0) {
        return(NULL)
      }

      locs$distance_m <- distance_meters(
        lat,
        lon,
        locs$latitude,
        locs$longitude
      )
      locs <- locs[order(locs$distance_m), ]
      if (nrow(locs) == 0 || locs$distance_m[1] > 100) {
        return(NULL)
      }

      locs[1, ]
    })

    output$nearby_location_warning <- renderUI({
      loc <- nearby_existing_location()
      if (is.null(loc)) {
        return(NULL)
      }

      location_label <- sprintf(
        "%s (%s)",
        as.character(loc$name),
        as.character(loc$location_code)
      )
      msg <- sprintf(
        "Existing location nearby: %s is %.0f meters from these coordinates.",
        location_label,
        loc$distance_m
      )

      if (loc$distance_m <= 50) {
        return(div(
          style = paste(
            "color: #842029;",
            "background-color: #f8d7da;",
            "border: 1px solid #f5c2c7;",
            "border-radius: 4px;",
            "padding: 8px;",
            "margin-bottom: 8px;",
            "font-weight: 600;"
          ),
          paste(
            msg,
            "Consider using an existing nearby location instead of creating a new one."
          )
        ))
      }

      div(
        style = paste(
          "color: #8a4b00;",
          "background-color: #fff4e5;",
          "border: 1px solid #ffcc80;",
          "border-radius: 4px;",
          "padding: 8px;",
          "margin-bottom: 8px;"
        ),
        msg
      )
    })

    ## Map picker ##############################################################
    map_center <- reactiveVal(list(lat = 64.0, lon = -135.0, zoom = 4))
    map_selection <- reactiveVal(NULL)

    existing_location_map_data <- function() {
      locs <- moduleData$exist_locs
      if (is.null(locs) || nrow(locs) == 0) {
        return(data.frame())
      }

      locs$latitude <- as.numeric(locs$latitude)
      locs$longitude <- as.numeric(locs$longitude)
      locs <- locs[
        is.finite(locs$latitude) &
          is.finite(locs$longitude) &
          locs$latitude >= -90 &
          locs$latitude <= 90 &
          locs$longitude >= -180 &
          locs$longitude <= 180,
      ]
      if (nrow(locs) == 0) {
        return(locs)
      }

      clean_text <- function(x) {
        x <- as.character(x)
        x[is.na(x)] <- ""
        x
      }

      locs$map_label <- sprintf(
        "%s (%s)",
        clean_text(locs$name),
        clean_text(locs$location_code)
      )
      locs$map_popup <- sprintf(
        "<strong>%s</strong><br/>Code: %s<br/>Type: %s<br/>Network: %s",
        htmltools::htmlEscape(clean_text(locs$name)),
        htmltools::htmlEscape(clean_text(locs$location_code)),
        htmltools::htmlEscape(clean_text(locs$location_type)),
        htmltools::htmlEscape(clean_text(locs$network))
      )

      locs
    }

    output$location_map <- leaflet::renderLeaflet({
      center <- map_center()
      sel <- isolate(map_selection())
      existing_locs <- existing_location_map_data()

      m <- leaflet::leaflet(options = leaflet::leafletOptions(maxZoom = 19)) %>%
        leaflet::addProviderTiles(leaflet::providers$Esri.WorldTopoMap) %>%
        leaflet::addProviderTiles(
          leaflet::providers$Esri.WorldImagery,
          group = "Satellite"
        ) %>%
        leaflet::addLayersControl(
          baseGroups = c("Esri.WorldTopoMap", "Satellite"),
          overlayGroups = "Existing locations",
          options = leaflet::layersControlOptions(collapsed = FALSE)
        ) %>%
        leaflet::addScaleBar(
          options = leaflet::scaleBarOptions(imperial = FALSE)
        ) %>%
        leaflet::setView(lng = center$lon, lat = center$lat, zoom = center$zoom)

      if (nrow(existing_locs) > 0) {
        m <- m %>%
          leaflet::addCircleMarkers(
            data = existing_locs,
            lng = ~longitude,
            lat = ~latitude,
            radius = 5,
            color = "#DC4405",
            weight = 2,
            opacity = 0.9,
            fillColor = "#F2A900",
            fillOpacity = 0.65,
            group = "Existing locations",
            label = ~map_label,
            popup = ~map_popup,
            layerId = ~ paste0("existing_location_", location_id),
            labelOptions = leaflet::labelOptions(direction = "auto")
          )
      }

      if (!is.null(sel)) {
        m <- m %>%
          leaflet::addCircleMarkers(
            lng = sel$lon,
            lat = sel$lat,
            radius = 6,
            color = "#007B8A",
            fillOpacity = 0.9,
            group = "selected_point"
          )
      }

      m %>%
        leaflet::addLegend(
          position = "bottomright",
          colors = c("#DC4405", "#007B8A"),
          labels = c("Existing locations", "Selected location"),
          opacity = 1
        )
    }) %>%
      bindEvent(input$open_map)

    draw_selected_point <- function() {
      sel <- isolate(map_selection())
      if (is.null(sel)) {
        return(invisible(NULL))
      }

      leaflet::leafletProxy(ns("location_map"), session = session) %>%
        leaflet::clearGroup("selected_point") %>%
        leaflet::addCircleMarkers(
          lng = sel$lon,
          lat = sel$lat,
          radius = 6,
          color = "#007B8A",
          fillOpacity = 0.9,
          group = "selected_point"
        )
    }

    output$map_zoom_note <- renderUI({
      zoom <- input$location_map_zoom
      if (is.null(zoom)) {
        return(NULL)
      }
      if (zoom < 14) {
        div(
          style = "color: #b42318; font-size: 14px; margin-top: 8px;",
          "Zoom in to level 14 or higher to save this location."
        )
      } else {
        div(
          style = "color: #027a48; font-size: 14px; margin-top: 8px;",
          "Zoom level is sufficient to save."
        )
      }
    })

    observeEvent(input$open_map, {
      current_lat <- input$lat
      current_lon <- input$lon

      if (isTruthy(current_lat) && isTruthy(current_lon)) {
        map_center(list(lat = current_lat, lon = current_lon, zoom = 12))
        map_selection(list(lat = current_lat, lon = current_lon))
      } else {
        map_center(list(lat = 64.0, lon = -135.0, zoom = 4))
        map_selection(NULL)
      }

      showModal(modalDialog(
        title = "Select location on map",
        leaflet::leafletOutput(ns("location_map"), height = "400px"),
        uiOutput(ns("map_zoom_note")),
        footer = tagList(
          actionButton(ns("close"), "Cancel"),
          actionButton(ns("save_location_map"), "Use selected location")
        ),
        size = "l",
        easyClose = TRUE
      ))
    })

    observeEvent(input$location_map_click, {
      click <- input$location_map_click
      map_selection(list(lat = click$lat, lon = click$lng))
      draw_selected_point()
    })

    observeEvent(input$location_map_zoom, {
      req(input$location_map_zoom)
      if (input$location_map_zoom < 14) {
        shinyjs::disable("save_location_map")
      } else {
        shinyjs::enable("save_location_map")
      }
    })

    observeEvent(input$save_location_map, {
      if (is.null(input$location_map_zoom) || input$location_map_zoom < 14) {
        showNotification(
          "Zoom in to level 14 or higher before saving.",
          type = "warning"
        )
        return()
      }
      selection <- map_selection()
      if (is.null(selection)) {
        showNotification("Click a point on the map to select a location.")
        return()
      }
      updateNumericInput(session, "lat", value = selection$lat)
      updateNumericInput(session, "lon", value = selection$lon)
      removeModal()
    })

    # Elevation conversion warning ################################################
    observe({
      if (
        missing_numeric_input(input$elev) ||
          !isTruthy(input$from_datum_id) ||
          !isTruthy(input$to_datum_id)
      ) {
        shinyjs::js$backgroundCol(ns("elev"), "#fff")
        warnings$elev <- NULL
        return()
      }
      if (input$from_datum_id == input$to_datum_id && input$elev != 0) {
        shinyjs::js$backgroundCol(ns("elev"), "#fdd")
        warnings$elev <- "Warning: Elevation conversion is set to a non-zero value but the from/to datums are the same. Are you sure you want to do this?"
      } else {
        shinyjs::js$backgroundCol(ns("elev"), "#fff")
        warnings$elev <- NULL
      }
    })
    output$elev_warning <- renderUI({
      if (!is.null(warnings$elev)) {
        div(
          style = "color: red; font-size: 12px; margin-top: -10px; margin-bottom: 10px;",
          warnings$elev
        )
      }
    })

    # Well selection ##############################################################
    selected_well_id <- reactiveVal(NULL)
    selected_well_label <- reactiveVal(NULL)

    # Saved links belong to the location, regardless of its coordinates or search radius.
    saved_wells <- reactive({
      req(input$mode == "modify", selected_loc())
      session$userData$AquaCache_version()
      moduleData$exist_locs # Refresh after a successful save.
      safe(DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT borehole_id AS well_id, borehole_name AS well_name
         FROM boreholes.boreholes
         WHERE location_id = $1
         ORDER BY borehole_id;",
        params = list(selected_loc())
      ))
    })

    observeEvent(
      list(input$mode, selected_loc(), session$userData$AquaCache_version()),
      {
        selected_well_id(NULL)
        selected_well_label(NULL)
        linked <- identical(input$mode, "modify") && isTruthy(selected_loc()) &&
          NROW(saved_wells()) > 0L
        updateCheckboxInput(session, "associate_well", value = linked)
      }
    )

    well_identity <- function(rows) {
      name <- rows$well_name
      name[is.na(name) | !nzchar(trimws(name))] <- "Unnamed borehole"
      sprintf("ID %s - %s", rows$well_id, name)
    }

    saved_well_note <- function() {
      if (!identical(input$mode, "modify") || !isTruthy(selected_loc())) {
        return(NULL)
      }
      rows <- saved_wells()
      if (is.null(rows)) {
        return(div("Could not check existing borehole or well associations."))
      }
      if (nrow(rows) > 0L) {
        div(
          strong("Boreholes or wells already linked to this location"),
          lapply(well_identity(rows), div)
        )
      }
    }

    output$saved_well_note <- renderUI({
      saved_well_note()
    })

    format_well_label <- function(row) {
      location_label <- if (
        is.na(row$location_code) || !nzchar(row$location_code)
      ) {
        "unlinked"
      } else {
        paste("linked to", row$location_code)
      }
      paste0(
        well_identity(row),
        " (",
        round(row$distance_m),
        " m, ",
        location_label,
        ")"
      )
    }

    nearby_wells <- reactive({
      session$userData$AquaCache_version()
      req(isTruthy(input$lat), isTruthy(input$lon))
      radius <- suppressWarnings(as.numeric(input$well_radius_m))
      if (is.na(radius) || radius <= 0) {
        return(data.frame())
      }
      safe(DBI::dbGetQuery(
        session$userData$AquaCache,
        "SELECT b.borehole_id AS well_id,
                  b.borehole_name AS well_name,
                  b.location_id,
                  l.location_code,
                  l.name AS location_name,
                  ST_Distance(
                    ST_SetSRID(ST_MakePoint(b.longitude, b.latitude), 4326)::geography,
                    ST_SetSRID(ST_MakePoint($1, $2), 4326)::geography
                  ) AS distance_m
           FROM boreholes.boreholes b
           INNER JOIN boreholes.wells w
             ON w.borehole_id = b.borehole_id
           LEFT JOIN public.locations l
             ON b.location_id = l.location_id
           WHERE ST_DWithin(
             ST_SetSRID(ST_MakePoint(b.longitude, b.latitude), 4326)::geography,
             ST_SetSRID(ST_MakePoint($3, $4), 4326)::geography,
             $5
           )
           ORDER BY distance_m;",
        params = list(
          input$lon,
          input$lat,
          input$lon,
          input$lat,
          radius
        )
      ))
    })

    output$nearby_well_count <- renderUI({
      if (!isTruthy(input$lat) || !isTruthy(input$lon)) {
        return(div("Enter coordinates to check nearby wells."))
      }
      radius <- suppressWarnings(as.numeric(input$well_radius_m))
      if (is.na(radius) || radius <= 0) {
        return(div("Set a radius to check nearby wells."))
      }
      wells <- nearby_wells()
      if (is.null(wells)) {
        return(div("Could not load nearby wells."))
      }
      count <- nrow(wells)
      div(sprintf("Wells within radius: %d", count))
    })

    output$selected_well_note <- renderUI({
      label <- selected_well_label()
      if (!is.null(label)) {
        div(
          strong("Well to link when you save"),
          div(label)
        )
      }
    })

    observe({
      current <- selected_well_id()
      req(current)
      wells <- nearby_wells()
      if (!is.null(wells) && !current %in% wells$well_id) {
        selected_well_id(NULL)
        selected_well_label(NULL)
      }
    })

    observeEvent(input$choose_well, {
      wells <- nearby_wells()
      saved_note <- saved_well_note()
      if (is.null(wells) || nrow(wells) == 0L) {
        showModal(modalDialog(
          saved_note,
          if (is.null(wells)) "Could not load nearby wells."
          else "No wells found within the selected radius.",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }
      labels <- vapply(
        seq_len(nrow(wells)),
        function(i) format_well_label(wells[i, ]),
        character(1)
      )
      linked_ids <- if (
        identical(input$mode, "modify") && isTruthy(selected_loc())
      ) {
        saved_wells()$well_id
      }
      selected <- c(
        selected_well_id(),
        intersect(linked_ids, wells$well_id),
        ""
      )[[1L]]
      showModal(modalDialog(
        title = "Associate nearby well",
        saved_note,
        selectizeInput(
          ns("nearby_well_select"),
          "Well",
          choices = stats::setNames(
            c("", wells$well_id),
            c("Choose a well", labels)
          ),
          selected = selected,
          options = list(maxItems = 1)
        ),
        footer = tagList(
          actionButton(ns("confirm_well_selection"), "Associate well"),
          actionButton(ns("clear_well_selection"), "Clear selection"),
          actionButton(ns("close"), "Cancel")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_well_selection, {
      wells <- nearby_wells()
      index <- match(input$nearby_well_select %||% "", wells$well_id)
      row <- if (!is.na(index)) wells[index, , drop = FALSE]
      # Only an explicit new selection should stage a write when the location is saved.
      if (
        identical(input$mode, "modify") && isTruthy(selected_loc()) &&
          isTRUE(row$location_id == selected_loc())
      ) {
        row <- NULL
      }
      selected_well_id(row$well_id)
      selected_well_label(
        if (!is.null(row)) format_well_label(row)
      )
      removeModal()
    })

    observeEvent(input$clear_well_selection, {
      selected_well_id(NULL)
      selected_well_label(NULL)
      removeModal()
    })
    ## Allow users to add a few things to the DB besides locations ###################################
    ## If user types in their own network/project/share_with, bring up a modal to add it to the database. This requires updating moduleData and the selectizeInput choices

    ### Observe the network selectizeInput for new networks #######################
    observeEvent(
      input$network,
      {
        resolved <- resolve_selectize_lookup_values(
          input$network,
          moduleData$networks$network_id,
          moduleData$networks$name
        )
        pending_network_selection(resolved$existing_selection)

        if (!length(resolved$new_values)) {
          pending_network_new(NULL)
          if (resolved$used_label_match) {
            update_network_selectize(resolved$existing_selection)
          }
          return()
        }

        new_val <- resolved$last_new_value
        pending_network_new(new_val)

        net_types <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT id, name FROM public.network_project_types"
        )
        showModal(modalDialog(
          textInput(
            ns("network_name"),
            "Network name",
            value = if (nzchar(new_val)) new_val else input$loc_name
          ),
          textInput(ns("network_name_fr"), "Network name French (optional)"),
          textInput(ns("network_description"), "Network description"),
          textInput(
            ns("network_description_fr"),
            "Network description French (optional)"
          ),
          selectizeInput(
            ns("network_type"),
            "Network type",
            stats::setNames(net_types$id, net_types$name),
            multiple = FALSE
          ),
          footer = tagList(
            actionButton(ns("cancel_add_network"), "Cancel"),
            actionButton(ns("add_network"), "Add network")
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$cancel_add_network,
      {
        update_network_selectize(pending_network_selection())
        pending_network_new(NULL)
        removeModal()
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$add_network,
      {
        # Close the modal dialog
        # Check that mandatory fields are filled in
        if (!isTruthy(input$network_name)) {
          shinyjs::js$backgroundCol(ns("network_name"), "#fdd")
          return()
        }
        if (!isTruthy(input$network_description)) {
          shinyjs::js$backgroundCol(ns("network_description"), "#fdd")
          return()
        }
        network_name <- trimws(input$network_name)
        existing_id <- match_lookup_id_by_label(
          network_name,
          moduleData$networks$network_id,
          moduleData$networks$name
        )
        prior_selection <- ensure_character(pending_network_selection())
        if (length(existing_id)) {
          selected_values <- unique(c(prior_selection, existing_id[[1]]))
          update_network_selectize(selected_values)
          pending_network_selection(selected_values)
          pending_network_new(NULL)
          removeModal()
          showNotification("Existing network selected.", type = "message")
          return()
        }
        # Add the network to the database
        df <- data.frame(
          name = network_name,
          name_fr = if (isTruthy(input$network_name_fr)) {
            trimws(input$network_name_fr)
          } else {
            NA
          },
          description = trimws(input$network_description),
          description_fr = if (isTruthy(input$network_description_fr)) {
            trimws(input$network_description_fr)
          } else {
            NA
          },
          type = input$network_type
        )
        DBI::dbExecute(
          session$userData$AquaCache,
          "INSERT INTO public.networks (name, name_fr, description, description_fr, type) VALUES ($1, $2, $3, $4, $5)",
          params = list(
            df$name,
            ifelse(is.na(df$name_fr), NA, df$name_fr),
            df$description,
            ifelse(is.na(df$description_fr), NA, df$description_fr),
            df$type
          )
        )

        # Update the moduleData reactiveValues
        moduleData$networks <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT network_id, name FROM public.networks"
        )
        # Update the selectizeInput to the new value
        new_id <- match_lookup_id_by_label(
          df$name,
          moduleData$networks$network_id,
          moduleData$networks$name
        )
        new_value <- pending_network_new()
        retained <- prior_selection[prior_selection != new_value]
        retained <- retained[nzchar(retained)]
        selected_values <- unique(c(retained, ensure_character(new_id)))
        update_network_selectize(selected_values)
        pending_network_selection(selected_values)
        pending_network_new(NULL)
        showModal(modalDialog(
          "New network added.",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    ### Observe the project selectizeInput for new projects #######################
    observeEvent(
      input$project,
      {
        resolved <- resolve_selectize_lookup_values(
          input$project,
          moduleData$projects$project_id,
          moduleData$projects$name
        )
        pending_project_selection(resolved$existing_selection)

        if (!length(resolved$new_values)) {
          pending_project_new(NULL)
          if (resolved$used_label_match) {
            update_project_selectize(resolved$existing_selection)
          }
          return()
        }

        new_val <- resolved$last_new_value
        pending_project_new(new_val)

        proj_types <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT id, name FROM public.network_project_types"
        )

        showModal(modalDialog(
          textInput(
            ns("project_name"),
            "Project name",
            value = if (nzchar(new_val)) new_val else input$loc_name
          ),
          textInput(ns("project_name_fr"), "Project name French (optional)"),
          textInput(ns("project_description"), "Project description"),
          textInput(
            ns("project_description_fr"),
            "Project description French (optional)"
          ),
          selectizeInput(
            ns("project_type"),
            "Project type",
            stats::setNames(proj_types$id, proj_types$name),
            multiple = FALSE
          ),
          footer = tagList(
            actionButton(ns("cancel_add_project"), "Cancel"),
            actionButton(ns("add_project"), "Add project")
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$cancel_add_project,
      {
        update_project_selectize(pending_project_selection())
        pending_project_new(NULL)
        removeModal()
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )
    observeEvent(
      input$add_project,
      {
        # Check that mandatory fields are filled in
        if (!isTruthy(input$project_name)) {
          shinyjs::js$backgroundCol(ns("project_name"), "#fdd")
          return()
        }
        if (!isTruthy(input$project_description)) {
          shinyjs::js$backgroundCol(ns("project_description"), "#fdd")
          return()
        }
        project_name <- trimws(input$project_name)
        existing_id <- match_lookup_id_by_label(
          project_name,
          moduleData$projects$project_id,
          moduleData$projects$name
        )
        prior_selection <- ensure_character(pending_project_selection())
        if (length(existing_id)) {
          selected_values <- unique(c(prior_selection, existing_id[[1]]))
          update_project_selectize(selected_values)
          pending_project_selection(selected_values)
          pending_project_new(NULL)
          removeModal()
          showNotification("Existing project selected.", type = "message")
          return()
        }
        # Add the project to the database
        df <- data.frame(
          name = project_name,
          name_fr = if (isTruthy(input$project_name_fr)) {
            trimws(input$project_name_fr)
          } else {
            NA
          },
          description = trimws(input$project_description),
          description_fr = if (isTruthy(input$project_description_fr)) {
            trimws(input$project_description_fr)
          } else {
            NA
          },
          type = input$project_type
        )
        DBI::dbExecute(
          session$userData$AquaCache,
          "INSERT INTO public.projects (name, name_fr, description, description_fr, type) VALUES ($1, $2, $3, $4, $5)",
          params = list(
            df$name,
            ifelse(is.na(df$name_fr), NA, df$name_fr),
            df$description,
            ifelse(is.na(df$description_fr), NA, df$description_fr),
            df$type
          )
        )

        # Update the moduleData reactiveValues
        moduleData$projects <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT project_id, name FROM public.projects"
        )
        # Update the selectizeInput to the new value
        new_id <- match_lookup_id_by_label(
          df$name,
          moduleData$projects$project_id,
          moduleData$projects$name
        )
        new_value <- pending_project_new()
        retained <- prior_selection[prior_selection != new_value]
        retained <- retained[nzchar(retained)]
        selected_values <- unique(c(retained, ensure_character(new_id)))
        update_project_selectize(selected_values)
        pending_project_selection(selected_values)
        pending_project_new(NULL)
        showModal(modalDialog(
          "New project added.",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    language_choices <- reactive({
      req(moduleData$languages)
      labels <- ifelse(
        is.na(moduleData$languages$language_name_fr) |
          !nzchar(moduleData$languages$language_name_fr),
        moduleData$languages$language_name_en,
        paste0(
          moduleData$languages$language_name_en,
          " / ",
          moduleData$languages$language_name_fr
        )
      )

      stats::setNames(
        moduleData$languages$language_id,
        labels
      )
    })

    output$fn_names_summary <- renderUI({
      entries <- fn_names()
      if (!nrow(entries)) {
        return(div(
          strong("Names in other languages:"),
          " none"
        ))
      }

      labels <- vapply(
        seq_len(nrow(entries)),
        function(i) {
          code <- entries$language_id[i]
          lang_row <- moduleData$languages[
            moduleData$languages$language_id == code,
            ,
            drop = FALSE
          ]
          lang_label <- if (nrow(lang_row)) {
            if (
              is.na(lang_row$language_name_fr[1]) ||
                !nzchar(lang_row$language_name_fr[1])
            ) {
              lang_row$language_name_en[1]
            } else {
              paste0(
                lang_row$language_name_en[1],
                " / ",
                lang_row$language_name_fr[1]
              )
            }
          } else {
            as.character(code)
          }

          paste0(lang_label, ": ", entries$name[i])
        },
        character(1)
      )

      tagList(
        strong("Names in other languages:"),
        tags$ul(lapply(labels, tags$li))
      )
    })

    fn_language_rows_ui <- function(n_rows, saved, choices) {
      tagList(lapply(seq_len(n_rows), function(i) {
        div(
          style = "margin-bottom: 8px;",
          splitLayout(
            cellWidths = c("40%", "45%", "15%"),
            selectizeInput(
              ns(paste0("fn_language_", i)),
              if (i == 1) "Language" else NULL,
              choices = choices,
              selected = if (nrow(saved) >= i) saved$language_id[i] else NULL,
              options = list(maxItems = 1),
              width = "100%"
            ),
            textInput(
              ns(paste0("fn_location_name_", i)),
              if (i == 1) "Location name" else NULL,
              value = if (nrow(saved) >= i) saved$name[i] else "",
              width = "100%"
            ),
            actionButton(
              ns(paste0("fn_remove_row_", i)),
              "Remove",
              style = "margin-top: 30px;",
              width = "100%"
            )
          )
        )
      }))
    }

    show_fn_names_modal <- function() {
      choices <- isolate(language_choices())
      n_rows <- isolate(fn_name_row_count())
      saved <- isolate(fn_names_draft())
      showModal(modalDialog(
        title = "Location names in other languages",
        size = "l",
        fn_language_rows_ui(n_rows, saved, choices),
        actionButton(
          ns("add_fn_language_row"),
          "Add another language and name"
        ),
        easyClose = TRUE,
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("save_fn_names"), "Save names")
        )
      ))
    }

    observeEvent(input$open_fn_names_modal, {
      saved <- fn_names()
      fn_names_draft(saved)
      fn_name_row_count(max(1L, nrow(saved)))
      show_fn_names_modal()
    })

    observeEvent(input$add_fn_language_row, {
      current <- collect_fn_modal_rows(fn_name_row_count())
      fn_names_draft(current)
      fn_name_row_count(fn_name_row_count() + 1L)
      show_fn_names_modal()
    })

    observe({
      n_rows <- fn_name_row_count()
      lapply(seq_len(n_rows), function(i) {
        observeEvent(
          input[[paste0("fn_remove_row_", i)]],
          {
            current <- collect_fn_modal_rows(fn_name_row_count())
            if (nrow(current) <= 1) {
              fn_names_draft(data.frame(
                language_id = integer(0),
                name = character(0)
              ))
              fn_name_row_count(1L)
              return()
            }

            if (nrow(current) >= i) {
              current <- current[-i, , drop = FALSE]
            }
            fn_names_draft(current)
            fn_name_row_count(max(1L, nrow(current)))
          },
          ignoreInit = TRUE
        )
      })
    })

    observeEvent(input$save_fn_names, {
      n_rows <- fn_name_row_count()
      parsed_rows <- lapply(seq_len(n_rows), function(i) {
        lang <- input[[paste0("fn_language_", i)]]
        nm <- input[[paste0("fn_location_name_", i)]]
        list(language_id = lang, name = nm)
      })

      # If single language provided with no name flage, such that user may go back to having no additional names
      all_empty <- if (
        length(parsed_rows) == 1 && parsed_rows[[1]]$name == ""
      ) {
        TRUE
      } else {
        FALSE
      }

      has_any_value <- vapply(
        parsed_rows,
        function(x) {
          isTruthy(x$language_id) || isTruthy(x$name)
        },
        logical(1)
      )

      if (!any(has_any_value) || all_empty) {
        empty_df <- data.frame(language_id = integer(0), name = character(0))
        fn_names(empty_df)
        fn_names_draft(empty_df)
        removeModal()
        return()
      }

      incomplete <- vapply(
        parsed_rows[has_any_value],
        function(x) {
          !isTruthy(x$language_id) || !isTruthy(x$name)
        },
        logical(1)
      )

      if (any(incomplete)) {
        showNotification(
          "Each language row must include both a language and a location name.",
          type = "error"
        )
        return()
      }

      parsed_df <- do.call(
        rbind,
        lapply(parsed_rows[has_any_value], function(x) {
          data.frame(
            language_id = as.integer(x$language_id),
            name = as.character(x$name),
            stringsAsFactors = FALSE
          )
        })
      )

      if (anyDuplicated(parsed_df$language_id)) {
        showNotification(
          "Each language can only be selected once.",
          type = "error"
        )
        return()
      }

      fn_names(parsed_df)
      fn_names_draft(parsed_df)
      removeModal()
    })

    ### Observe the share_with selectizeInput for new user groups ##############################
    observeEvent(
      input$share_with,
      {
        if (
          length(input$share_with) > 1 & 'public_reader' %in% input$share_with
        ) {
          showModal(modalDialog(
            "If public_reader is selected it must be the only group selected.",
            easyClose = TRUE,
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
          updateSelectizeInput(
            session,
            "share_with",
            selected = "public_reader"
          )
        }

        if (
          input$share_with[length(input$share_with)] %in%
            moduleData$users$role_name ||
            nchar(input$share_with[length(input$share_with)]) == 0
        ) {
          return()
        }
        showModal(modalDialog(
          "Ask a database admin to create a new user or user group",
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
      },
      ignoreInit = TRUE,
      ignoreNULL = TRUE
    )

    ## Observe the add_location click #################
    # Run checks, if everything passes call AquaCache::addACLocation or update the location details
    just_updated <- reactiveVal(FALSE) # Prevents showing superfluous message of mode change after modification
    observeEvent(input$add_loc, {
      # Disable the button to prevent multiple clicks
      shinyjs::disable("add_loc")
      on.exit(shinyjs::enable("add_loc")) # Re-enable the button when the observer exits

      # Ensure lat + lon are truthy
      if (!isTruthy(input$lat) || !isTruthy(input$lon)) {
        showModal(modalDialog(
          "Latitude and longitude are mandatory",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }
      # Check that lat and lon are within bounds. For lat, -90 to 90. For lon, -180 to 180
      if (input$lat < -90 || input$lat > 90) {
        showModal(modalDialog(
          "Latitude must be between -90 and 90 degrees",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }
      if (input$lon < -180 || input$lon > 180) {
        showModal(modalDialog(
          "Longitude must be between -180 and 180 degrees",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }

      applied_estimate <- fetched_elevation()
      estimate_applied <- isTRUE(applied_elevation()) &&
        !is.null(applied_estimate) &&
        isTRUE(all.equal(
          as.numeric(input$lat),
          applied_estimate$request$lat
        )) &&
        isTRUE(all.equal(
          as.numeric(input$lon),
          applied_estimate$request$lon
        )) &&
        isTRUE(all.equal(
          suppressWarnings(as.numeric(input$elev)),
          as.numeric(applied_estimate$details$elevation)
        )) &&
        identical(as.character(input$from_datum_id), "10") &&
        if (is.na(applied_estimate$datum_id)) {
          !isTruthy(input$to_datum_id)
        } else {
          isTRUE(all.equal(
            suppressWarnings(as.numeric(input$to_datum_id)),
            as.numeric(applied_estimate$datum_id)
          ))
        }
      automatic_elevation <- identical(input$mode, "add") &&
        (missing_numeric_input(input$elev) || estimate_applied)

      # Manual conversions and edits require complete datum information.
      if (
        !automatic_elevation &&
          (!isTruthy(input$from_datum_id) || !isTruthy(input$to_datum_id))
      ) {
        showModal(modalDialog(
          "Datum ID from and to are mandatory (use assumed datum for both if there is no conversion to apply)",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }

      if (!automatic_elevation && missing_numeric_input(input$elev)) {
        showModal(modalDialog(
          "Elevation conversion is mandatory when modifying a location.",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }

      # If datums are both the same make sure elevation is 0
      if (
        !automatic_elevation &&
          input$from_datum_id == input$to_datum_id &&
          input$elev != 0
      ) {
        showModal(modalDialog(
          "Elevation conversion must be 0 if the datums are the same",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }

      if (input$mode == "modify") {
        req(selected_loc())

        # Start a transaction
        DBI::dbBegin(session$userData$AquaCache)
        tryCatch(
          {
            # Check each field to see if it's been modified; if so, update the DB entry by targeting the location_id and appropriate column name
            # Changes to the location code
            if (
              !identical(
                as.character(input$loc_code),
                as.character(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "location_code"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET location_code = $1 WHERE location_id = $2;",
                params = list(input$loc_code, selected_loc())
              )
              # Update the corresponding entry in the 'vectors' table. the layer_name is 'Locations', should match on 'feature_name' = input$loc_code
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE spatial.vectors SET feature_name = $1 WHERE layer_name = 'Locations' AND feature_name = $2;",
                params = list(
                  input$loc_code,
                  moduleData$exist_locs[
                    which(moduleData$exist_locs$location_id == selected_loc()),
                    'location_code'
                  ]
                )
              )
            }

            # Changes to the location english name
            if (
              !identical(
                as.character(input$loc_name),
                as.character(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "name"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET name = $1 WHERE location_id = $2;",
                params = list(input$loc_name, selected_loc())
              )
              # Update the corresponding entry in the 'vectors' table. the layer_name is 'Locations', should match on 'feature_name' = input$loc_code
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE spatial.vectors SET description = $1 WHERE layer_name = 'Locations' AND feature_name = $2;",
                params = list(input$loc_name, input$loc_code)
              )
            }

            # Changes to the location french name
            if (
              !identical(
                normalize_optional_text(input$loc_name_fr),
                normalize_optional_text(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "name_fr"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET name_fr = $1 WHERE location_id = $2;",
                params = list(input$loc_name_fr, selected_loc())
              )
            }

            # Changes to the alias
            existing_alias <- moduleData$exist_locs[
              which(moduleData$exist_locs$location_id == selected_loc()),
              "alias"
            ]
            if (
              !identical(
                normalize_optional_text(input$alias),
                normalize_optional_text(existing_alias)
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET alias = $1 WHERE location_id = $2;",
                params = list(input$alias, selected_loc())
              )
            }

            # Changes to the location type
            if (
              !identical(
                as.character(input$loc_type),
                as.character(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "location_type_id"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET location_type = $1 WHERE location_id = $2;",
                params = list(input$loc_type, selected_loc())
              )
            }

            # Changes to coordinates
            updated_coords <- FALSE
            if (
              !identical(
                as.numeric(input$lat),
                as.numeric(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "latitude"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET latitude = $1 WHERE location_id = $2;",
                params = list(input$lat, selected_loc())
              )
              updated_coords <- TRUE
            }
            if (
              !identical(
                as.numeric(input$lon),
                as.numeric(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "longitude"
                ])
              )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET longitude = $1 WHERE location_id = $2;",
                params = list(input$lon, selected_loc())
              )
              updated_coords <- TRUE
            }
            if (updated_coords) {
              # Update the corresponding entry in the 'vectors' table. the layer_name is 'Locations', match it on 'feature_name' = input$loc_code. the 'geom' field (geometry data type) will be updated with the new coordinates
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE spatial.vectors SET geom = ST_SetSRID(ST_MakePoint($1, $2), 4269) WHERE layer_name = 'Locations' AND feature_name = $3;",
                params = list(input$lon, input$lat, input$loc_code)
              )
            }

            # Changes to share_with
            if (
              !paste0("{", paste(input$share_with, collapse = ","), "}") ==
                moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "share_with"
                ]
            ) {
              share_with_sql <- DBI::SQL(paste0(
                "{",
                paste(input$share_with, collapse = ", "),
                "}"
              ))
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.locations SET share_with = $1 WHERE location_id = $2;",
                params = list(share_with_sql, selected_loc())
              )
            }

            # Changes to contact
            if (isTruthy(input$loc_contact)) {
              if (
                !is.na(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "contact"
                ])
              ) {
                # If the contact is not empty, update it
                if (
                  input$loc_contact !=
                    moduleData$exist_locs[
                      which(
                        moduleData$exist_locs$location_id == selected_loc()
                      ),
                      "contact"
                    ]
                ) {
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "UPDATE public.locations SET contact = $1 WHERE location_id = $2",
                    params = list(input$loc_contact, selected_loc())
                  )
                }
              } else {
                # If the contact is empty, insert it
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET contact = $1 WHERE location_id = $2",
                  params = list(input$loc_contact, selected_loc())
                )
              }
            }

            # datum and elevation changes
            from_datum_id <- as.numeric(input$from_datum_id)
            to_datum_id <- as.numeric(input$to_datum_id)
            conversion_m <- as.numeric(input$elev)
            existing_datum <- moduleData$datum_conversions[
              moduleData$datum_conversions$location_id == selected_loc(),
            ]
            if (nrow(existing_datum) == 0) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "INSERT INTO public.datum_conversions (location_id, from_datum_id, to_datum_id, conversion_m, current) VALUES ($1, $2, $3, $4, TRUE);",
                params = list(
                  selected_loc(),
                  from_datum_id,
                  to_datum_id,
                  conversion_m
                )
              )
            } else if (
              !identical(
                from_datum_id,
                as.numeric(existing_datum$from_datum_id[[1]])
              ) ||
                !identical(
                  to_datum_id,
                  as.numeric(existing_datum$to_datum_id[[1]])
                ) ||
                !identical(
                  conversion_m,
                  as.numeric(existing_datum$conversion_m[[1]])
                )
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE public.datum_conversions SET from_datum_id = $1, to_datum_id = $2, conversion_m = $3 WHERE location_id = $4 AND current IS TRUE;",
                params = list(
                  from_datum_id,
                  to_datum_id,
                  conversion_m,
                  selected_loc()
                )
              )
            }

            # Changes to network
            desired_networks <- parse_ids(input$network)
            existing_networks <- DBI::dbGetQuery(
              session$userData$AquaCache,
              sprintf(
                "SELECT network_id FROM public.locations_networks WHERE location_id = %d",
                selected_loc()
              )
            )$network_id
            existing_networks <- parse_ids(existing_networks)
            if (!identical(sort(existing_networks), sort(desired_networks))) {
              # NOTE: This will fail if the user doesn't have DELETE privileges on locations_networks. The main server checks DO NOT verify for this privilege to not otherwise block the rest of the module's functionality.
              DBI::dbExecute(
                session$userData$AquaCache,
                sprintf(
                  "DELETE FROM public.locations_networks WHERE location_id = %d",
                  selected_loc()
                )
              )
              if (length(desired_networks)) {
                for (i in seq_along(desired_networks)) {
                  net <- desired_networks[i]
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "INSERT INTO public.locations_networks (network_id, location_id) VALUES ($1, $2)",
                    params = list(
                      net,
                      selected_loc()
                    )
                  )
                }
              }
            }

            # Changes to project
            desired_projects <- parse_ids(input$project)
            existing_projects <- DBI::dbGetQuery(
              session$userData$AquaCache,
              sprintf(
                "SELECT project_id FROM public.locations_projects WHERE location_id = %d",
                selected_loc()
              )
            )$project_id
            existing_projects <- parse_ids(existing_projects)
            if (!identical(sort(existing_projects), sort(desired_projects))) {
              # NOTE: This will fail if the user doesn't have DELETE privileges on locations_projects. The main server checks DO NOT verify for this privilege to not otherwise block the rest of the module's functionality.
              DBI::dbExecute(
                session$userData$AquaCache,
                sprintf(
                  "DELETE FROM public.locations_projects WHERE location_id = %d",
                  selected_loc()
                )
              )
              if (length(desired_projects)) {
                for (i in seq_along(desired_projects)) {
                  proj <- desired_projects[i]
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "INSERT INTO public.locations_projects (project_id, location_id) VALUES ($1, $2)",
                    params = list(
                      proj,
                      selected_loc()
                    )
                  )
                }
              }
            }

            if (
              isTruthy(input$associate_well) && isTruthy(selected_well_id())
            ) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE boreholes.boreholes SET location_id = $1 WHERE borehole_id = $2",
                params = list(selected_loc(), selected_well_id())
              )
            }

            # Changes to jurisdictional relevance
            if (isTruthy(input$loc_jurisdictional_relevance)) {
              if (
                !identical(
                  as.logical(input$loc_jurisdictional_relevance),
                  as.logical(moduleData$exist_locs[
                    which(moduleData$exist_locs$location_id == selected_loc()),
                    "jurisdictional_relevance"
                  ])
                )
              ) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET jurisdictional_relevance = $1 WHERE location_id = $2",
                  params = list(
                    as.logical(input$loc_jurisdictional_relevance),
                    selected_loc()
                  )
                )
              }
            }

            # Changes to anthropogenic influence
            if (isTruthy(input$loc_anthropogenic_influence)) {
              if (
                !identical(
                  as.logical(input$loc_anthropogenic_influence),
                  as.logical(moduleData$exist_locs[
                    which(moduleData$exist_locs$location_id == selected_loc()),
                    "anthropogenic_influence"
                  ])
                )
              ) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET anthropogenic_influence = $1 WHERE location_id = $2",
                  params = list(
                    as.logical(input$loc_anthropogenic_influence),
                    selected_loc()
                  )
                )
              }
            }

            # Changes to install purpose
            if (isTruthy(input$loc_install_purpose)) {
              # If the current install_purpose is not NA, check if it has changed
              if (
                !is.na(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "install_purpose"
                ])
              ) {
                if (
                  input$loc_install_purpose !=
                    moduleData$exist_locs[
                      which(
                        moduleData$exist_locs$location_id == selected_loc()
                      ),
                      "install_purpose"
                    ]
                ) {
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "UPDATE public.locations SET install_purpose = $1 WHERE location_id = $2",
                    params = list(input$loc_install_purpose, selected_loc())
                  )
                }
              } else {
                # If the install_purpose was NA, just set it
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET install_purpose = $1 WHERE location_id = $2",
                  params = list(input$loc_install_purpose, selected_loc())
                )
              }
            }

            # Changes to current purpose
            if (isTruthy(input$loc_current_purpose)) {
              # If the current purpose is not NA, check if it has changed
              if (
                !is.na(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "current_purpose"
                ])
              ) {
                if (
                  input$loc_current_purpose !=
                    moduleData$exist_locs[
                      which(
                        moduleData$exist_locs$location_id == selected_loc()
                      ),
                      "current_purpose"
                    ]
                ) {
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "UPDATE public.locations SET current_purpose = $1 WHERE location_id = $2",
                    params = list(input$loc_current_purpose, selected_loc())
                  )
                }
              } else {
                # If the current purpose was NA, just set it
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET current_purpose = $1 WHERE location_id = $2",
                  params = list(input$loc_current_purpose, selected_loc())
                )
              }
            }

            # Changes to note
            if (isTruthy(input$loc_note)) {
              if (
                !is.na(moduleData$exist_locs[
                  which(moduleData$exist_locs$location_id == selected_loc()),
                  "note"
                ])
              ) {
                # There might not be a note already
                if (
                  input$loc_note !=
                    moduleData$exist_locs[
                      which(
                        moduleData$exist_locs$location_id == selected_loc()
                      ),
                      "note"
                    ]
                ) {
                  DBI::dbExecute(
                    session$userData$AquaCache,
                    "UPDATE public.locations SET note = $1 WHERE location_id = $2",
                    params = list(input$loc_note, selected_loc())
                  )
                }
              } else {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "UPDATE public.locations SET note = $1 WHERE location_id = $2",
                  params = list(input$loc_note, selected_loc())
                )
              }
            }

            DBI::dbExecute(
              session$userData$AquaCache,
              "DELETE FROM public.location_names WHERE location_id = $1",
              params = list(selected_loc())
            )

            fn_name_values <- fn_names()
            if (nrow(fn_name_values) > 0) {
              for (i in seq_len(nrow(fn_name_values))) {
                DBI::dbExecute(
                  session$userData$AquaCache,
                  "INSERT INTO public.location_names (location_id, language_id, name) VALUES ($1, $2, $3)",
                  params = list(
                    selected_loc(),
                    fn_name_values$language_id[i],
                    fn_name_values$name[i]
                  )
                )
              }
            }

            # Show a notification that the location was updated
            showNotification("Location updated successfully", type = "message")
            # Commit the transaction
            DBI::dbCommit(session$userData$AquaCache)

            # Update the moduleData reactiveValues
            just_updated(TRUE) # Prevents superfluous message of mode change and reset
            getModuleData() # This should trigger an update to the table
          },
          error = function(e) {
            # If there was an error, rollback the transaction
            DBI::dbRollback(session$userData$AquaCache)
            showModal(modalDialog(
              paste0("Error updating location: ", e$message),
              footer = tagList(
                actionButton(ns("close"), "Close")
              )
            ))
          }
        )

        return()
      }

      # At this point we're not modifying, we're creating
      if (!isTruthy(input$loc_code)) {
        showModal(modalDialog(
          "Location code is mandatory",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      } else {
        if (
          input$loc_code %in%
            moduleData$exist_locs[
              moduleData$exist_locs$location_code != input$loc_code,
              "location_code"
            ]
        ) {
          showModal(modalDialog(
            "Location code already exists",
            easyClose = TRUE,
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
          return()
        }
      }
      if (!isTruthy(input$loc_name)) {
        showModal(modalDialog(
          "Location name is mandatory",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      } else {
        if (input$loc_name %in% moduleData$exist_locs$name) {
          showModal(modalDialog(
            "Location name already exists",
            easyClose = TRUE,
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
          return()
        }
      }
      name_fr <- input$loc_name_fr
      if (!isTruthy(name_fr)) {
        name_fr <- "Traduction requise!"
      } else {
        if (name_fr %in% moduleData$exist_locs$name_fr) {
          showModal(modalDialog(
            "Location name (French) already exists",
            easyClose = TRUE,
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
          return()
        }
      }
      # alias is optional and non-unique, no need to check
      if (!isTruthy(input$loc_type)) {
        showModal(modalDialog(
          "Location type is mandatory",
          easyClose = TRUE,
          footer = tagList(
            actionButton(ns("close"), "Close")
          )
        ))
        return()
      }

      # If we are here, we are adding a new location
      network_ids <- parse_ids(input$network)
      project_ids <- parse_ids(input$project)
      # Make a data.frame to pass to addACLocation
      df <- data.frame(
        location_code = input$loc_code,
        name = input$loc_name,
        name_fr = name_fr,
        alias = if (isTruthy(input$alias)) input$alias else NA,
        latitude = input$lat,
        longitude = input$lon,
        share_with = input$share_with,
        location_type = as.numeric(input$loc_type),
        note = if (isTruthy(input$loc_note)) input$loc_note else NA,
        contact = if (isTruthy(input$loc_contact)) input$loc_contact else NA,
        from_datum_id = if (automatic_elevation) {
          NA_real_
        } else {
          as.numeric(input$from_datum_id)
        },
        to_datum_id = if (automatic_elevation) {
          NA_real_
        } else {
          as.numeric(input$to_datum_id)
        },
        conversion_m = if (automatic_elevation) NA_real_ else input$elev,
        current = TRUE,
        network = if (length(network_ids)) {
          network_ids[1]
        } else {
          NA_integer_
        },
        project = if (length(project_ids)) {
          project_ids[1]
        } else {
          NA_integer_
        },
        jurisdictional_relevance = if (
          isTruthy(input$loc_jurisdictional_relevance)
        ) {
          input$loc_jurisdictional_relevance
        } else {
          NA
        },
        anthropogenic_influence = if (
          isTruthy(input$loc_anthropogenic_influence)
        ) {
          input$loc_anthropogenic_influence
        } else {
          NA
        },
        install_purpose = if (isTruthy(input$loc_install_purpose)) {
          input$loc_install_purpose
        } else {
          NA
        },
        current_purpose = if (isTruthy(input$loc_current_purpose)) {
          input$loc_current_purpose
        } else {
          NA
        }
      )

      if (estimate_applied) {
        # Sending the estimate details in the data frame lets AquaCache create
        # an unmatched datum within its location transaction.
        df$from_datum_id <- NA_real_
        df$to_datum_id <- NA_real_
        df$conversion_m <- NA_real_
        df$elevation_details <- list(applied_estimate$details)
      }

      tryCatch(
        {
          # addACLocation is all done within a transaction, including additions to accessory tables
          added_location <- AquaCache::addACLocation(
            con = session$userData$AquaCache,
            df = df
          )

          new_loc_id <- DBI::dbGetQuery(
            session$userData$AquaCache,
            "SELECT location_id FROM public.locations WHERE location_code = $1",
            params = list(input$loc_code)
          )$location_id

          fn_name_values <- fn_names()
          if (length(new_loc_id) && nrow(fn_name_values) > 0) {
            for (i in seq_len(nrow(fn_name_values))) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "INSERT INTO public.location_names (location_id, language_id, name) VALUES ($1, $2, $3)",
                params = list(
                  new_loc_id[1],
                  fn_name_values$language_id[i],
                  fn_name_values$name[i]
                )
              )
            }
          }

          if (isTruthy(input$associate_well) && isTruthy(selected_well_id())) {
            if (length(new_loc_id)) {
              DBI::dbExecute(
                session$userData$AquaCache,
                "UPDATE boreholes.boreholes SET location_id = $1 WHERE borehole_id = $2",
                params = list(new_loc_id[1], selected_well_id())
              )
            }
          }

          # Show a modal to the user that the location was added
          success_message <- "Location added successfully."
          if (
            automatic_elevation &&
              is.data.frame(added_location) &&
              nrow(added_location) == 1
          ) {
            success_message <- paste0(
              success_message,
              " Estimated elevation: ",
              round(added_location$elevation_m[[1]], 1),
              " m (",
              added_location$vertical_datum[[1]],
              ", source: ",
              added_location$elevation_source[[1]],
              ")."
            )
          }
          showModal(modalDialog(
            success_message,
            easyClose = TRUE,
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))

          # Update the moduleData reactiveValues
          getModuleData() # This should trigger an update to the table
          if ("elevation_details" %in% names(df)) {
            updateSelectizeInput(
              session,
              "to_datum_id",
              choices = stats::setNames(
                c(moduleData$datums$datum_id, added_location$to_datum_id[[1]]),
                c(
                  titleCase(moduleData$datums$datum_name_en, "en"),
                  titleCase(applied_estimate$details$vertical_datum, "en")
                )
              ),
              selected = added_location$to_datum_id[[1]]
            )
          }

          # Reset all fields
          updateTextInput(session, "loc_code", value = character(0))
          updateTextInput(session, "loc_name", value = character(0))
          updateTextInput(session, "loc_name_fr", value = character(0))
          updateTextInput(session, "alias", value = character(0))
          updateSelectizeInput(session, "loc_type", selected = character(0))
          updateNumericInput(session, "lat", value = NA)
          updateNumericInput(session, "lon", value = NA)
          updateSelectizeInput(session, "viz", selected = "exact")
          updateSelectizeInput(
            session,
            "share_with",
            selected = "public_reader"
          )
          updateTextInput(session, "loc_contact", value = character(0))
          updateSelectizeInput(session, "from_datum_id", selected = 10)
          updateSelectizeInput(
            session,
            "to_datum_id",
            selected = character(0)
          )
          updateNumericInput(session, "elev", value = NA)
          updateSelectizeInput(session, "network", selected = character(0))
          updateSelectizeInput(session, "project", selected = character(0))
          updateTextInput(session, "loc_note", value = character(0))
          updateCheckboxInput(
            session,
            "loc_jurisdictional_relevance",
            value = FALSE
          )
          updateCheckboxInput(
            session,
            "loc_anthropogenic_influence",
            value = FALSE
          )
          updateTextInput(session, "loc_install_purpose", value = "")
          updateTextInput(session, "loc_current_purpose", value = "")
          updateCheckboxInput(session, "associate_well", value = FALSE)
          pending_network_selection(character(0))
          pending_network_new(NULL)
          pending_project_selection(character(0))
          pending_project_new(NULL)
          selected_well_id(NULL)
          selected_well_label(NULL)
          fn_names(data.frame(language_id = integer(0), name = character(0)))
          fn_names_draft(data.frame(
            language_id = integer(0),
            name = character(0)
          ))
          fn_name_row_count(1L)
        },
        error = function(e) {
          # Rollback already happens within AquaCache::addACLocation
          showModal(modalDialog(
            paste0("Error adding location: ", e$message),
            footer = tagList(
              actionButton(ns("close"), "Close")
            )
          ))
        }
      )
    })
  }) # End of moduleServer
}
