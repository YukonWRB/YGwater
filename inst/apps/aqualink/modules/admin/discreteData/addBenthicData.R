addBenthicDataUI <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    h2("Add benthic analyses"),
    uiOutput(ns("itis_update_status")),
    p("Use one row per observed taxon and sample. Put laboratory estimates and totals on the optional Reports sheet."),
    p(
      tags$a(href = "benthic/guide.html", target = "_blank", rel = "noopener", "Conversion and upload guide"),
      " | ", tags$a(href = "benthic/Template.xlsx", download = "Template.xlsx", "Blank template (.xlsx)"),
      " | ", tags$a(href = "benthic/Example.xlsx", download = "Example.xlsx", "Worked example (.xlsx)")
    ),
    uiOutput(ns("workbook_ui")),
    uiOutput(ns("review_ui")),
    uiOutput(ns("receipt"))
  )
}

# Rebuild from the original clock each time. Never shift a UTC instant twice
# or change the reported collection date or an existing sample.
addBenthicData_apply_clock <- function(target, workbook_zone) {
  if (!is.na(target$sample_id)) return(target)
  zone <- if (identical(target$timezone, "workbook")) workbook_zone else target$timezone
  if (length(zone) != 1L || !zone %in% c(input_timezone_choices(), OlsonNames())) {
    stop("Choose a valid source time zone.", call. = FALSE)
  }
  time <- if (target$date_only) "00:00" else target$time
  target$datetime <- addDiscData_datetime(target$date, time, tz = zone)
  if (length(target$datetime) != 1L || is.na(target$datetime)) {
    stop("Choose a valid collection date and time zone.", call. = FALSE)
  }
  target$source_zone <- zone
  note <- target$entered_note
  if (target$date_only) {
    note <- trimws(paste(note, "Collection time unknown. Timestamp records midnight in", zone))
  }
  target$note <- if (length(note) && !is.na(note) && nzchar(trimws(note))) note else NA_character_
  target
}

addBenthicData <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    data <- reactiveVal(NULL)
    review <- reactiveVal(NULL)
    lookup <- reactiveVal(NULL)
    assignments <- reactiveVal(list())
    measurements <- reactiveVal(list())
    sample_matches <- reactiveVal(NULL)
    receipt <- reactiveVal(NULL)
    # A fresh input ID prevents the browser's previous file selection from
    # being submitted with a replacement workbook or after Clear.
    document_batch <- reactiveVal(0L)
    supporting_files <- reactive(input[[paste0("supporting_", document_batch())]])

    choices <- function(rows, id, label, prompt = "Choose a value") {
      c(stats::setNames("", prompt), stats::setNames(as.character(rows[[id]]), rows[[label]]))
    }
    notify_error <- function(error) showNotification(conditionMessage(error), type = "error", duration = NULL)
    choice_id <- function(value) addDiscData_int(value)[1L]
    has_value <- function(value) length(value) == 1L && !is.na(value) && nzchar(value)
    observeEvent(session$userData$AquaCache_version(), {
      lookup(NULL)
      data(NULL)
      review(NULL)
      assignments(list())
      measurements(list())
      sample_matches(NULL)
      receipt(NULL)
    }, ignoreInit = TRUE, priority = 100)
    enabled <- reactive({
      session$userData$AquaCache_version()
      all(c("previewACBenthicTaxa", "addACBenthicTaxa") %in% getNamespaceExports("AquaCache")) &&
        DBI::dbGetQuery(session$userData$AquaCache, "
          SELECT to_regclass('discrete.benthic_itis_reference') IS NOT NULL
            AND EXISTS (SELECT FROM discrete.import_sources WHERE source_code='benthic_workbook' AND active) AS ready
        ")$ready[[1L]]
    })

    itis_check <- ExtendedTask$new(function(db) {
      mirai::mirai(
        {
          tryCatch({
            con <- YGwater::AquaConnect(
              name = db$dbName, host = db$dbHost, port = db$dbPort,
              username = db$dbUser, password = db$dbPass, silent = TRUE
            )
            tryCatch(
              AquaCache::syncACBenthicITIS(con, refresh = FALSE),
              finally = DBI::dbDisconnect(con)
            )
          }, error = function(e) list(status = "check_failed"))
        },
        db = db, .compute = "YGwater_aqualink"
      )
    })
    observeEvent(enabled(), {
      req(enabled(), "syncACBenthicITIS" %in% getNamespaceExports("AquaCache"))
      config <- session$userData$config
      connection_fields <- c("dbName", "dbHost", "dbPort", "dbUser", "dbPass")
      req(all(connection_fields %in% names(config)))
      itis_check$invoke(config[connection_fields])
    }, once = TRUE)

    output$itis_update_status <- renderUI({
      check <- itis_check$result()
      if (identical(check$status, "update_available")) {
        div(class = "alert alert-info", role = "status",
          "An ITIS lookup update is available. Imports use the currently installed release.")
      } else if (identical(check$status, "check_failed")) {
        div(class = "alert alert-warning", role = "status",
          "The ITIS release check could not finish. The installed lookup is available for imports.")
      } else if (identical(check$status, "maintenance_connection_required")) {
        div(class = "alert alert-info", role = "status",
          "The ITIS release check is due and requires an AquaCache maintenance connection.")
      }
    })

    output$workbook_ui <- renderUI({
      validate(need(enabled(), "Benthic imports require the AquaCache patch 76 lookup and import source."))
      bslib::card(
        bslib::card_header("Workbook"),
        fileInput(ns("file"), "AquaLink benthic workbook (.xlsx)", accept = ".xlsx"),
        selectInput(ns("workbook_timezone"), "Workbook time zone (UTC offset)",
          choices = input_timezone_choices(), selected = "UTC+00:00", selectize = FALSE),
        uiOutput(ns("workbook_clock_status")),
        helpText("Paste values only. Uploading another file clears the current assignments and taxon choices.")
      )
    })

    load_preview <- function(file) {
      req(enabled())
      lookup(NULL)
      document_batch(document_batch() + 1L)
      if (!is.null(data())) updateSelectInput(session, "workbook_timezone", selected = "UTC+00:00")
      receipt(NULL)
      assignments(list())
      measurements(list())
      sample_matches(NULL)
      data(NULL)
      review(NULL)
      withProgress(message = "Preparing benthic import", {
        parsed <- addBenthicData_read_workbook(file)
        parsed$file_hash <- unname(tools::md5sum(file$datapath))
        incProgress(0.6, detail = "Checking taxon names")
        mapped <- addBenthicData_review_taxa(session$userData$AquaCache, parsed$rows)
        review(mapped)
        data(parsed)
      })
    }
    observeEvent(input$file, {
      tryCatch(load_preview(input$file), error = notify_error)
    })
    output$review_ui <- renderUI({
      current <- req(data())
      bslib::navset_card_underline(
        id = ns("review_tab"),
        bslib::nav_panel(
          "Sample assignments", value = "samples",
          tableOutput(ns("sample_summary")),
          selectInput(ns("sample_key"), "Workbook sample",
            stats::setNames(current$samples$sample_key, paste(current$samples$label,
              ifelse(is.na(current$samples$lab_sample_no), "", paste0(" (", current$samples$lab_sample_no, ")"))))),
          uiOutput(ns("sample_editor"))
        ),
        bslib::nav_panel(
          "Taxon review", value = "taxa",
          uiOutput(ns("taxon_editor")),
          DT::DTOutput(ns("observation_preview"))
        ),
        if (nrow(current$reports)) bslib::nav_panel(
          "Reported counts", value = "reports", DT::DTOutput(ns("report_preview"))
        ),
        bslib::nav_panel(
          "Save analyses", value = "save",
          uiOutput(ns("document_picker")),
          uiOutput(ns("save_summary")),
          selectInput(ns("release_status"), "Analysis status", c("Draft" = "draft", "Released" = "released")),
          uiOutput(ns("save_action"))
        )
      )
    })

    output$workbook_clock_status <- renderUI({
      tags$div(class = "alert alert-info", role = "status",
        tags$strong(paste("New sample times use", req(input$workbook_timezone), "and are stored in UTC.")),
        tags$p("Changing this offset updates all new samples using the workbook setting, including their field readings. Check the UTC times before saving."),
        "Unknown times use midnight in the selected zone. Reported dates and existing samples stay unchanged.")
    })
    timed_assignments <- reactive({
      zone <- req(input$workbook_timezone)
      lapply(assignments(), addBenthicData_apply_clock, workbook_zone = zone)
    })
    output$sample_summary <- renderTable({
      samples <- req(data())$samples
      planned <- timed_assignments()
      data.frame(
        Sample = samples$label,
        Date = ifelse(is.na(samples$collection_date), "Not supplied", format(samples$collection_date, "%Y-%m-%d")),
        `Lab sample` = samples$lab_sample_no,
        `Lab report` = samples$lab_report_no,
        Taxonomist = samples$taxonomist,
        Fraction = samples$fraction_processed,
        `Sieve (um)` = samples$sieve_size_um,
        Destination = vapply(samples$sample_key, function(key) {
          if (is.null(planned[[key]])) return("Choose a destination")
          if (is.na(planned[[key]]$sample_id)) {
            paste("New sample", planned[[key]]$source_zone, "→",
              format(planned[[key]]$datetime, "%Y-%m-%d %H:%M UTC", tz = "UTC"))
          } else paste("Sample", planned[[key]]$sample_id)
        }, character(1L)), check.names = FALSE
      )
    }, spacing = "s")

    catalogues <- reactive({
      session$userData$AquaCache_version()
      con <- session$userData$AquaCache
      req(enabled())
      list(
        locations = DBI::dbGetQuery(con, "SELECT location_id, concat_ws(' · ', location_code, name) AS label
          FROM public.locations ORDER BY label"),
        sublocations = DBI::dbGetQuery(con, "SELECT sub_location_id, sub_location_name, location_id
          FROM public.sub_locations ORDER BY sub_location_name"),
        types = DBI::dbGetQuery(con, "SELECT sample_type_id, sample_type, requires_location, requires_sample_group
          FROM discrete.sample_types ORDER BY sample_type"),
        media = DBI::dbGetQuery(con, "SELECT media_id, media_type FROM public.media_types ORDER BY media_type"),
        methods = DBI::dbGetQuery(con, "SELECT collection_method_id, collection_method
          FROM discrete.collection_methods ORDER BY collection_method"),
        organizations = DBI::dbGetQuery(con, "SELECT organization_id, name FROM public.organizations ORDER BY name"),
        groups = DBI::dbGetQuery(con, "SELECT sample_group_id, group_name FROM discrete.sample_groups
          WHERE active ORDER BY group_name"),
        visits = DBI::dbGetQuery(con, "SELECT v.field_visit_id, v.location_id, v.sub_location_id,
            concat_ws(' · ', to_char(v.start_datetime AT TIME ZONE 'UTC','YYYY-MM-DD') || ' UTC',
                      l.name, v.purpose, 'visit ' || v.field_visit_id) AS label
          FROM field.field_visits v JOIN public.locations l USING (location_id)
          ORDER BY v.start_datetime DESC, v.field_visit_id DESC")
      )
    })

    output$sample_editor <- renderUI({
      current <- req(data())
      key <- req(input$sample_key)
      sample <- current$samples[match(key, current$samples$sample_key), ]
      catalog <- catalogues()
      target <- isolate(assignments())[[key]]
      default_value <- function(name, fallback = "") {
        field <- target[[name]]
        if (is.null(field) || is.na(field)) fallback else field
      }
      mode <- if (!is.null(target) && is.na(target$sample_id)) "new" else "existing"
      tagList(
        radioButtons(ns("sample_mode"), "Destination", c("Link an existing sample" = "existing",
          "Create a new sample" = "new"), selected = mode, inline = TRUE),
        conditionalPanel(
          "input.sample_mode === 'existing'", ns = ns,
          bslib::layout_columns(
            dateInput(ns("search_date"), "Collection date (UTC ±1 day)", value = sample$collection_date),
            selectizeInput(ns("search_location"), "Location filter", choices(catalog$locations, "location_id", "label", "Any location")),
            numericInput(ns("search_sample_id"), "Sample ID", value = NA_integer_, min = 1L)
          ),
          actionButton(ns("find_samples"), "Find samples"),
          uiOutput(ns("existing_choices"))
        ),
        conditionalPanel(
          "input.sample_mode === 'new'", ns = ns,
          bslib::layout_columns(
            dateInput(ns("sample_date"), "Collection date", value = default_value("date", sample$collection_date)),
            textInput(ns("sample_time"), "Collection time (HH:MM)", value = default_value("time")),
            selectizeInput(ns("time_zone"), "Time zone for this sample",
              c("Use workbook offset" = "workbook", input_timezone_choices(),
                stats::setNames(OlsonNames(), OlsonNames())), selected = default_value("timezone", "workbook"))
          ),
          checkboxInput(ns("date_only"), "Collection time unknown", value = isTRUE(target$date_only)),
          bslib::layout_columns(
            selectizeInput(ns("location"), "Location", choices(catalog$locations, "location_id", "label", "Choose a location"),
              selected = default_value("location_id")),
            selectizeInput(ns("field_visit"), "Field visit", choices(catalog$visits, "field_visit_id", "label", "No field visit"),
              selected = default_value("field_visit_id")),
            uiOutput(ns("sublocation_ui"))
          ),
          bslib::layout_columns(
            selectizeInput(ns("media"), "Medium", choices(catalog$media, "media_id", "media_type"), selected = default_value("media_id")),
            selectizeInput(ns("method"), "Collection method", choices(catalog$methods, "collection_method_id", "collection_method"),
              selected = default_value("collection_method_id")),
            selectizeInput(ns("sample_type"), "Sample type", choices(catalog$types, "sample_type_id", "sample_type"),
              selected = default_value("sample_type_id"))
          ),
          bslib::layout_columns(
            selectizeInput(ns("owner"), "Owner", choices(catalog$organizations, "organization_id", "name"),
              selected = default_value("owner")),
            selectizeInput(ns("sample_group"), "Sample group", choices(catalog$groups, "sample_group_id", "group_name", "No sample group"),
              selected = default_value("sample_group_id"))
          ),
          selectizeInput(ns("share_with"), "Share with", choices = addDiscData_share_choices(session$userData$AquaCache, "discrete.samples"),
            selected = if (is.null(target$share_with)) "public_reader" else target$share_with, multiple = TRUE),
          textInput(ns("sample_note"), "Sample note", value = default_value("entered_note")),
          uiOutput(ns("field_measurements_ui"))
        ),
        actionButton(ns("assign_sample"), "Set destination sample", class = "btn-primary")
      )
    })
    output$sublocation_ui <- renderUI({
      catalog <- catalogues()
      location <- choice_id(input$location)
      target <- isolate(assignments())[[req(input$sample_key)]]
      sublocations <- catalog$sublocations[which(catalog$sublocations$location_id == location), ]
      selectizeInput(ns("sublocation"), "Sub-location",
        choices(sublocations, "sub_location_id", "sub_location_name", "No sub-location"),
        selected = target$sub_location_id)
    })
    can_write_results <- reactive({
      session$userData$AquaCache_version()
      DBI::dbGetQuery(session$userData$AquaCache, "SELECT bool_and(has_table_privilege('discrete.results', privilege)) AS allowed
        FROM unnest(ARRAY['SELECT','INSERT','UPDATE']) privilege")$allowed[[1L]]
    })
    result_parameters <- reactive({
      req(can_write_results(), !is.na(choice_id(input$field_visit)), !is.na(choice_id(input$media)))
      addBenthicData_field_parameters(session$userData$AquaCache, choice_id(input$media))
    })
    output$field_measurements_ui <- renderUI({
      parameters <- result_parameters()
      if (!nrow(parameters)) return(NULL)
      tagList(
        h4("Optional field readings"),
        helpText("Readings use the new sample’s collection time and the units shown for the selected medium."),
        bslib::layout_columns(
          selectizeInput(ns("field_parameter"), "Field parameter", choices(parameters, "parameter_id", "label")),
          numericInput(ns("field_result"), "Measured value", value = NA_real_)
        ),
        actionButton(ns("stage_field_result"), "Add reading"),
        actionButton(ns("clear_field_results"), "Clear readings"),
        tableOutput(ns("field_results"))
      )
    })
    output$field_results <- renderTable({
      rows <- measurements()[[req(input$sample_key)]]
      if (is.null(rows) || !nrow(rows)) return(NULL)
      data.frame(Parameter = rows$label, Value = rows$result)
    }, spacing = "s")
    observeEvent(input$stage_field_result, {
      tryCatch({
        key <- req(input$sample_key)
        parameters <- result_parameters()
        id <- choice_id(input$field_parameter)
        index <- match(id, parameters$parameter_id)
        if (is.na(index) || length(input$field_result) != 1L || !is.finite(input$field_result)) {
          stop("Choose a field parameter and enter a finite measured value.", call. = FALSE)
        }
        values <- measurements()
        keep <- values[[key]]
        if (!is.null(keep)) keep <- keep[which(keep$parameter_id != id), , drop = FALSE]
        values[[key]] <- rbind(keep, data.frame(
          parameter_id = id, label = parameters$label[index], result = input$field_result,
          media_id = choice_id(input$media), visit_id = choice_id(input$field_visit)
        ))
        measurements(values)
        planned <- assignments()
        planned[[key]] <- NULL
        assignments(planned)
      }, error = notify_error)
    })
    observeEvent(input$clear_field_results, {
      key <- req(input$sample_key)
      values <- measurements()
      values[[key]] <- NULL
      measurements(values)
      planned <- assignments()
      planned[[key]] <- NULL
      assignments(planned)
    })
    observeEvent(input$sample_key, sample_matches(NULL))
    observeEvent(input$find_samples, {
      tryCatch({
        id <- choice_id(input$search_sample_id)
        location <- choice_id(input$search_location)
        date <- addDiscData_as_date(input$search_date)
        if (length(date) != 1L) date <- as.Date(NA)
        if (is.na(id) && is.na(location) && is.na(date)) {
          stop("Enter a sample ID, a date, or a location to find samples.", call. = FALSE)
        }
        found <- DBI::dbGetQuery(session$userData$AquaCache,
          "SELECT s.sample_id, s.xmin::text AS row_version,
             concat_ws(' · ', 'Sample ' || s.sample_id,
               to_char(s.datetime AT TIME ZONE 'UTC','YYYY-MM-DD HH24:MI') || ' UTC', l.name,
               st.sample_type) AS label
           FROM discrete.samples s
           LEFT JOIN public.locations l ON l.location_id = s.location_id
           LEFT JOIN discrete.sample_types st USING (sample_type_id)
           WHERE CASE WHEN $1::integer IS NOT NULL THEN s.sample_id = $1
                 ELSE ($2::integer IS NULL OR s.location_id = $2)
                  AND ($3::date IS NULL OR s.datetime >= (($3::date - 1)::timestamp AT TIME ZONE 'UTC')
                    AND s.datetime < (($3::date + 2)::timestamp AT TIME ZONE 'UTC')) END
           ORDER BY s.datetime DESC, s.sample_id DESC LIMIT 200",
          params = list(id, location, date)
        )
        sample_matches(found)
        if (!nrow(found)) showNotification("No visible samples matched.", type = "warning")
      }, error = notify_error)
    })
    output$existing_choices <- renderUI({
      matches <- sample_matches()
      if (is.null(matches) || !nrow(matches)) return(NULL)
      selectInput(ns("existing_sample"), "Matching sample", choices(matches, "sample_id", "label"))
    })

    observeEvent(input$assign_sample, {
      tryCatch({
        key <- req(input$sample_key)
        if (identical(input$sample_mode, "existing")) {
          matches <- sample_matches()
          index <- match(choice_id(input$existing_sample), matches$sample_id)
          if (is.na(index)) stop("Find and choose a stored sample first.", call. = FALSE)
          target <- as.list(matches[index, c("sample_id", "row_version")])
        } else {
          catalog <- catalogues()
          target <- list(
            sample_id = NA_integer_, location_id = choice_id(input$location),
            sub_location_id = choice_id(input$sublocation), field_visit_id = choice_id(input$field_visit),
            media_id = choice_id(input$media), collection_method_id = choice_id(input$method),
            sample_type_id = choice_id(input$sample_type), owner = choice_id(input$owner),
            sample_group_id = choice_id(input$sample_group), date = input$sample_date,
            time = input$sample_time, timezone = input$time_zone, date_only = isTRUE(input$date_only),
            entered_note = input$sample_note
          )
          if (anyNA(unlist(target[c("media_id", "collection_method_id", "sample_type_id", "owner")]))) {
            stop("Choose the medium, collection method, sample type, and owner.", call. = FALSE)
          }
          type <- catalog$types[match(target$sample_type_id, catalog$types$sample_type_id), ]
          if (is.na(target$location_id) && is.na(target$field_visit_id) &&
              (isTRUE(type$requires_location) || is.na(target$sample_group_id))) {
            stop("Choose a location or field visit. An unlocated sample requires a sample group when the sample type permits it.", call. = FALSE)
          }
          if (isTRUE(type$requires_sample_group) && is.na(target$sample_group_id)) {
            stop("This sample type requires a sample group.", call. = FALSE)
          }
          if (!target$date_only && (!has_value(target$time) ||
              !grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", target$time))) {
            stop("Enter the collection time in HH:MM format or indicate that it is unknown.", call. = FALSE)
          }
          target <- addBenthicData_apply_clock(target, req(input$workbook_timezone))
          target$share_with <- addDiscData_share_selection(input$share_with, addDiscData_share_choices(session$userData$AquaCache, "discrete.samples"))
          if (!length(target$share_with)) stop("Choose sample visibility.", call. = FALSE)
          target$measurements <- measurements()[[key]]
          if (!is.null(target$measurements) && nrow(target$measurements) > 0L &&
              (target$date_only || is.na(target$field_visit_id) ||
                any(target$measurements$media_id != target$media_id |
                  target$measurements$visit_id != target$field_visit_id))) {
            stop("Use a collection time and the same medium and visit used to enter the field readings, or clear those readings.", call. = FALSE)
          }
        }
        planned <- assignments()
        planned[[key]] <- target
        assignments(planned)
        showNotification("Destination sample set.", type = "message")
      }, error = notify_error)
    })

    output$taxon_editor <- renderUI({
      mapped <- req(review())
      if (!nrow(mapped$taxa)) return(p("This import has no observed taxa."))
      # Keep the original row IDs when moving outstanding choices to the top.
      pending <- is.na(mapped$choices)
      index <- order(!pending, mapped$taxa$taxon_name)
      labels <- paste0(ifelse(pending, "Review · ", ""), mapped$taxa$taxon_name,
        ifelse(is.na(mapped$taxa$taxon_rank), "", paste0(" · ", mapped$taxa$taxon_rank)))
      tagList(
        p(paste(sum(pending), "identifications still need review.")),
        helpText("Review means you need to choose a link or keep the name as reported. An ITIS Taxonomic Serial Number (TSN) is optional. Check the name, rank and parent before linking."),
        selectizeInput(ns("taxon_key"), "Reported identification",
          stats::setNames(index, labels[index]),
          selected = isolate(input$taxon_key), width = "100%"),
        uiOutput(ns("taxon_matches")),
        tags$hr(),
        actionButton(ns("keep_unmatched"), "Keep remaining identifications as reported")
      )
    })
    observeEvent(input$taxon_key, lookup(NULL), priority = 100)
    selected_taxon <- reactive({
      key <- choice_id(input$taxon_key)
      req(!is.na(key), key > 0L, key <= nrow(req(review())$taxa))
      key
    })
    output$taxon_matches <- renderUI({
      mapped <- req(review())
      key <- selected_taxon()
      taxon <- mapped$taxa[key, ]
      rows <- req(data())$rows
      affected <- rows[addBenthicData_taxon_key(rows) == addBenthicData_taxon_key(taxon), ]
      codes <- unique(stats::na.omit(affected$lab_taxon_code))
      informal <- grepl("\\b(group|complex)\\b|/", taxon$taxon_name, ignore.case = TRUE)
      selected <- mapped$choices[key]
      tagList(
        tags$p(tags$strong(taxon$taxon_name),
          if (length(codes)) paste(" · Lab code", paste(codes, collapse = ", ")),
          if (!is.na(taxon$itis_tsn)) paste(" · Submitted TSN", taxon$itis_tsn),
          paste(" · Applies to", nrow(affected), "rows across", length(unique(affected$sample_key)), "samples")),
        if (informal) tags$div(class = "alert alert-info",
          "Do not choose one species for a group, complex or alternative names. If all members belong to the suggested genus, choose Broader genus and click Set identification. Counts will roll up to that genus and its ancestors. The original lab name and code stay on the record."),
        if (identical(mapped$status[key], "name_or_rank_conflict")) tags$p(class = "text-danger",
          "The submitted TSN conflicts with the reported name or rank. Check the lab report before linking."),
        if (identical(selected, "reported")) tags$strong("Kept as reported. You can still choose a link below.")
        else actionButton(ns("keep_taxon"), "Keep this name as reported"),
        helpText("If uncertain, keep the name as reported. This preserves counts without including them in taxonomic rollups. Never infer a TSN from a lab code."),
        textInput(ns("taxon_query"), "Search AquaCache’s ITIS reference by exact scientific name or TSN",
          value = taxon$taxon_name, width = "100%"),
        actionButton(ns("search_taxon"), "Search ITIS reference"),
        uiOutput(ns("taxon_options"))
      )
    })
    observeEvent(input$search_taxon, {
      lookup(NULL)
      key <- selected_taxon()
      term <- req(input$taxon_query)
      tryCatch({
        hits <- addBenthicData_lookup(session$userData$AquaCache, term, review()$taxa[key, ], key)
        lookup(list(key = key, term = term, hits = hits))
      }, error = notify_error)
    })
    taxon_options <- reactive({
      mapped <- req(review())
      key <- selected_taxon()
      candidates <- mapped$candidates[mapped$candidates$input_row == key, , drop = FALSE]
      result <- lookup()
      if (!identical(result$key, key) || !identical(result$term, input$taxon_query)) result <- NULL
      if (NROW(result$hits)) {
        hits <- result$hits
        extra <- hits$eligible & !hits$choice %in% candidates$choice
        candidates <- rbind(candidates, hits[extra, names(candidates), drop = FALSE])
      }
      list(candidates = candidates, result = result)
    })
    output$taxon_options <- renderUI({
      mapped <- req(review())
      key <- selected_taxon()
      options <- taxon_options()
      candidates <- options$candidates
      hits <- options$result$hits
      if (is.null(options$result) && any(candidates$status == "broader_genus")) {
        hits <- candidates[candidates$status == "broader_genus", , drop = FALSE]
        hits$eligible <- TRUE
      }
      status <- if (NROW(hits)) {
        tags$ul(lapply(seq_len(nrow(hits)), function(i) {
          tags$li(tags$a(paste(hits$taxon_name[i], "· TSN", hits$itis_tsn[i]),
            href = paste0("https://www.itis.gov/servlet/SingleRpt/SingleRpt?search_topic=TSN&search_value=", hits$itis_tsn[i]),
            target = "_blank", rel = "noopener"),
            paste("·", hits$taxon_rank[i], "· parent", hits$parent_name[i]),
            if (hits$status[i] == "broader_genus") " · Broader genus"
            else if (!hits$eligible[i]) " · Reference only. The rank or grouping differs.")
        }))
      } else if (!is.null(options$result)) {
        p("No accepted invertebrate match. Check spelling or try a scientific name or numeric TSN.")
      }
      verify <- identical(mapped$status[key], "requires_live_verification")
      if (!nrow(candidates) && !verify) return(tagList(status,
        p("No matching candidate. If the identification is uncertain, choose Keep this name as reported.")))
      display <- if (nrow(candidates)) paste(
        candidates$taxon_name, candidates$taxon_rank,
        ifelse(is.na(candidates$parent_name), "", candidates$parent_name),
        ifelse(is.na(candidates$itis_tsn), paste("local", candidates$taxon_id), paste("TSN", candidates$itis_tsn)),
        sep = " · "
      ) else character()
      broader <- candidates$status == "broader_genus"
      display[broader] <- paste("Broader genus", display[broader], sep = " · ")
      supplied <- mapped$taxa$itis_tsn[key]
      choices <- c("Choose a candidate" = "", stats::setNames(candidates$choice, display))
      if (verify) {
        choices <- c(choices, stats::setNames(paste0("verify:", supplied), paste("Verify submitted TSN on save", supplied)))
      }
      current <- mapped$choices[key]
      tagList(status,
        selectInput(ns("taxon_choice"), "Verified identification to link", choices,
          selected = if (current %in% choices) current else "", width = "100%", selectize = FALSE),
        actionButton(ns("set_taxon"), "Set identification"))
    })
    observeEvent(input$keep_taxon, {
      mapped <- req(review())
      mapped$choices[selected_taxon()] <- "reported"
      lookup(NULL)
      review(mapped)
    })
    observeEvent(input$set_taxon, {
      mapped <- req(review())
      key <- selected_taxon()
      choice <- input$taxon_choice
      candidates <- taxon_options()$candidates
      verify <- identical(mapped$status[key], "requires_live_verification") &&
        identical(choice, paste0("verify:", mapped$taxa$itis_tsn[key]))
      if (!has_value(choice) || (!verify && !choice %in% candidates$choice)) {
        showNotification("Select a verified candidate first.", type = "warning")
        return()
      }
      if (!verify && !any(mapped$candidates$input_row == key & mapped$candidates$choice == choice)) {
        mapped$candidates <- rbind(mapped$candidates, candidates[candidates$choice == choice, ])
      }
      mapped$choices[key] <- choice
      lookup(NULL)
      review(mapped)
    })
    observeEvent(input$keep_unmatched, {
      mapped <- req(review())
      mapped$choices[is.na(mapped$choices)] <- "reported"
      review(mapped)
    })
    observation_rows <- reactive({
      current <- req(data())
      mapped <- req(review())
      rows <- current$rows
      key <- match(addBenthicData_taxon_key(rows), addBenthicData_taxon_key(mapped$taxa))
      selected <- mapped$choices[key]
      candidates <- mapped$candidates
      index <- match(paste(key, selected), paste(candidates$input_row, candidates$choice))
      labels <- candidates$taxon_name[index]
      broader <- which(candidates$status[index] == "broader_genus")
      labels[broader] <- paste("Broader genus", labels[broader], sep = " · ")
      labels[which(startsWith(selected, "verify:"))] <- "Verify on save"
      labels[which(selected == "reported")] <- "Kept as reported"
      labels[is.na(selected)] <- "Review required"
      data.frame(
        Sample = current$samples$label[match(rows$sample_key, current$samples$sample_key)],
        Reported = rows$taxon_name, Count = rows$count, Rank = rows$taxon_rank,
        `Submitted TSN` = rows$itis_tsn, `Lab code` = rows$lab_taxon_code,
        Identification = labels, `Linked TSN` = candidates$itis_tsn[index],
        `Life stage` = rows$life_stage, Flag = rows$lab_flag, Row = rows$source_row_number,
        check.names = FALSE
      )
    })
    output$observation_preview <- DT::renderDT({
      DT::datatable(observation_rows(), rownames = FALSE, options = list(pageLength = 10L, scrollX = TRUE))
    })
    output$report_preview <- DT::renderDT({
      rows <- req(data())$reports
      req(nrow(rows))
      DT::datatable(data.frame(
        Sample = rows$sample_key, Label = rows$taxon_name, ReportedCount = rows$count,
        Resolution = rows$reporting_resolution, Included = rows$included_in_report_total,
        Subtotal = rows$is_subtotal, Row = rows$source_row_number
      ), rownames = FALSE, options = list(scrollX = TRUE))
    })
    output$document_picker <- renderUI({
      if (!is.null(receipt())) return(NULL)
      tagList(
        fileInput(ns(paste0("supporting_", document_batch())),
          "Supporting documents (optional)", multiple = TRUE,
          accept = c(".pdf", ".xlsx", ".xls", ".docx", ".doc", ".csv", ".txt")),
        helpText("Select the original contractor workbook, methods and QC reports together. Each selection replaces the list. Only the standard workbook is parsed."),
        actionButton(ns("clear_documents"), "Clear supporting documents")
      )
    })
    observeEvent(input$clear_documents, {
      document_batch(document_batch() + 1L)
    }, ignoreInit = TRUE)
    output$save_summary <- renderUI({
      current <- req(data())
      mapped <- req(review())
      done <- length(assignments())
      todo <- sum(is.na(mapped$choices))
      tagList(
        p(sprintf("%s of %s samples assigned", done, nrow(current$samples))),
        p(sprintf("%s observed-count rows and %s reported count or total cells", nrow(current$rows), nrow(current$reports))),
        if (todo) p(sprintf("%s taxon identifications still need review.", todo)),
        tags$strong("Documents shared with every linked sample"),
        tags$ul(tags$li(paste("Standard workbook ·", req(input$file)$name)),
          lapply(supporting_files()$name, function(name) tags$li(paste("Supporting ·", name)))),
        tags$div(class = "alert alert-warning",
          "Everyone with access to any linked sample may see all files and sheets, even for draft analyses. Check document permissions before saving.")
      )
    })
    output$save_action <- renderUI({
      if (any(startsWith(req(data())$samples$sample_key, "EXAMPLE-"))) {
        return(p("Preview only. Replace all EXAMPLE- sample labels before saving."))
      }
      if (is.null(receipt())) actionButton(ns("save"), "Save analyses", class = "btn-primary")
    })
    observeEvent(input$save, {
      req(enabled(), is.null(receipt()))
      tryCatch({
        saved <- withProgress(message = "Saving benthic analyses", {
          addBenthicData_save(session$userData$AquaCache, req(input$file), req(data()),
            timed_assignments(), req(review()), input$release_status, supporting = supporting_files())
        })
        receipt(saved)
        showNotification("Benthic analyses saved.", type = "message")
      }, error = notify_error)
    })
    output$receipt <- renderUI({
      saved <- req(receipt())
      bslib::card(
        bslib::card_header("Saved benthic analyses"),
        p(paste("Import run", saved$import_run_id, "· Workbook document", saved$document_id)),
        tags$ul(lapply(seq_len(nrow(saved$supporting_documents)), function(i) {
          doc <- saved$supporting_documents[i, ]
          tags$li(paste("Supporting document", doc$document_id, "·", doc$name))
        })),
        tags$ul(lapply(seq_len(nrow(saved$samples)), function(i) {
          row <- saved$samples[i, ]
          tags$li(paste("Analysis", row$analysis_id, "linked to sample", row$sample_id))
        }))
      )
    })
  })
}
