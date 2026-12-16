# UI and server code for managing discrete samples

#' Compare existing and selected discrete-sample associations
#'
#' Normalizes integer identifiers and returns the minimal set of association
#' rows to remove and add. The sample editor uses this for group, qualifier,
#' and sampler links so unchanged rows retain their audit metadata and notes.
#'
#' @param existing_ids IDs currently linked to the sample.
#' @param selected_ids IDs selected in the editor.
#'
#' @return A list with integer vectors named `remove` and `add`.
#'
#' @keywords internal
#' @noRd
edit_samples_link_changes <- function(existing_ids, selected_ids) {
  normalize_ids <- function(ids) {
    ids <- unique(suppressWarnings(as.integer(ids)))
    ids[!is.na(ids)]
  }

  existing_ids <- normalize_ids(existing_ids)
  selected_ids <- normalize_ids(selected_ids)
  list(
    remove = setdiff(existing_ids, selected_ids),
    add = setdiff(selected_ids, existing_ids)
  )
}

#' Save document selection without replacing unchanged link metadata
#'
#' Uses the current sample-document schema and retains document roles, notes,
#' and original audit fields on links the user has kept selected.
#' @param con AquaCache connection within the caller's transaction.
#' @param sample_id Sample to update.
#' @param document_ids Selected document IDs.
#' @return Invisibly returns `NULL`.
#' @keywords internal
#' @noRd
edit_samples_sync_document_links <- function(con, sample_id, document_ids) {
  existing_ids <- DBI::dbGetQuery(
    con,
    "SELECT document_id FROM discrete.sample_documents WHERE sample_id=$1",
    params = list(as.integer(sample_id))
  )$document_id
  changes <- edit_samples_link_changes(existing_ids, document_ids)
  for (document_id in changes$remove) {
    DBI::dbExecute(
      con,
      "DELETE FROM discrete.sample_documents WHERE sample_id=$1 AND document_id=$2",
      params = list(as.integer(sample_id), document_id)
    )
  }
  for (document_id in changes$add) {
    DBI::dbExecute(
      con,
      "INSERT INTO discrete.sample_documents(sample_id,document_id,document_role)
       VALUES ($1,$2,'supporting') ON CONFLICT (sample_id,document_id) DO NOTHING",
      params = list(as.integer(sample_id), document_id)
    )
  }
  invisible(NULL)
}

editSamplesUI <- function(id) {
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
      HTML(sprintf(
        "
     /* Add colors to the accordion. Using ns() makes it specific to this module */
      #%s.accordion {
        /* body background */
        --bs-accordion-bg:          #F2F7EC;
        /* collapsed header */
        --bs-accordion-btn-bg:      #83A95C;
        /* expanded header */
        --bs-accordion-active-bg:   #83A95C;
      }
    ",
        ns("accordion3")
      ))
    ),
    page_fluid(
      uiOutput(ns("banner")),
      uiOutput(ns("ui"))
    )
  )
}

editSamples <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "editSamples"
      )
    })

    moduleData <- reactiveValues()
    selected_sample_ids <- reactiveVal(integer())
    selected_result_id <- reactiveVal(NA_integer_)
    result_edit_mode <- reactiveVal("add")
    pending_sample_update <- reactiveVal(NULL)
    provenance_result_id <- reactiveVal(NA_integer_)

    multi_editable_fields <- list(
      collection_method_id = list(
        label = "Collection method",
        column = "collection_method_id"
      ),
      sample_type_id = list(label = "Sample type", column = "sample_type_id"),
      sample_volume_ml = list(
        label = "Sample volume (mL)",
        column = "sample_volume_ml"
      ),
      purge_volume_l = list(
        label = "Purge volume (L)",
        column = "purge_volume_l"
      ),
      purge_time_min = list(
        label = "Purge time (minutes)",
        column = "purge_time_min"
      ),
      flow_rate_l_min = list(
        label = "Flow rate (L/min)",
        column = "flow_rate_l_min"
      ),
      wave_height_m = list(label = "Wave height (m)", column = "wave_height_m"),
      grade_type_id = list(label = "Sample grade", column = "grade_type_id"),
      approval_type_id = list(
        label = "Sample approval",
        column = "approval_type_id"
      ),
      sample_qualifier_ids = list(
        label = "Sample qualifiers",
        association = "qualifiers"
      ),
      sample_observer_ids = list(
        label = "Sample observers",
        association = "observers"
      ),
      owner = list(label = "Owner", column = "owner"),
      contributor = list(label = "Contributor", column = "contributor"),
      commissioning_org_id = list(
        label = "Commissioning organization",
        column = "commissioning_org_id"
      ),
      sampling_org_id = list(
        label = "Sampling organization",
        column = "sampling_org_id"
      ),
      share_with = list(
        label = "Share with",
        column = "share_with",
        cast = "::text[]"
      ),
      source_adapter_function = list(
        label = "Source adapter function",
        column = "source_adapter_function"
      ),
      no_source_update = list(
        label = "Lock sample from updates by automatic import processes",
        column = "no_source_update"
      ),
      note = list(label = "Notes", column = "note")
    )
    multi_edit_field_choices <- stats::setNames(
      names(multi_editable_fields),
      vapply(multi_editable_fields, `[[`, character(1), "label")
    )

    named_choices <- function(values, labels) {
      values <- as.character(values)
      labels <- as.character(labels)
      if (!length(values)) {
        return(character())
      }
      if (length(labels) != length(values)) {
        labels <- values
      }
      stats::setNames(values, labels)
    }

    format_datetime_input <- function(value) {
      if (is.null(value) || !length(value)) {
        return("")
      }
      if (all(is.na(value))) {
        return("")
      }
      value <- as.POSIXct(value, tz = "UTC")
      if (any(!is.na(value))) {
        value <- format(value, "%Y-%m-%d %H:%M")
      } else {
        value <- ""
      }
      if (length(value) == 1) {
        value[[1]]
      } else {
        value
      }
    }

    shift_sample_datetime_inputs <- function(tz_name) {
      shift_air_datetime_input_timezone(
        session,
        input,
        "datetime",
        tz_name
      )
      shift_air_datetime_input_timezone(
        session,
        input,
        "target_datetime",
        tz_name
      )
    }

    normalize_document_ids <- function(values) {
      if (is.null(values) || !length(values)) {
        return(integer())
      }
      if (is.list(values)) {
        values <- values[[1]]
      }
      if (is.character(values) && any(grepl("[{}]", values))) {
        values <- gsub("[{}]", "", values)
        values <- trimws(unlist(strsplit(values, ",")))
      }
      values <- as.integer(values)
      values <- values[!is.na(values)]
      unique(values)
    }

    current_sample_document_ids <- function(sample_id) {
      if (
        is.null(moduleData$sample_documents) ||
          !nrow(moduleData$sample_documents)
      ) {
        return(integer())
      }
      linked_ids <- moduleData$sample_documents$document_id[
        moduleData$sample_documents$sample_id == sample_id
      ]
      unique(as.integer(linked_ids))
    }

    normalize_share_values <- function(values) {
      if (is.null(values) || !length(values)) {
        return(character())
      }
      values <- unlist(values, use.names = FALSE)
      if (length(values) == 1L && grepl("^\\{.*\\}$", values)) {
        values <- array_to_text(values)
      }
      values <- unique(as.character(values))
      sort(values[!is.na(values) & nzchar(values)])
    }

    linked_document_ids <- function(con, sample_ids) {
      sample_ids <- unique(as.integer(sample_ids))
      sample_ids <- sample_ids[!is.na(sample_ids)]
      if (!length(sample_ids)) {
        return(integer())
      }
      placeholders <- paste0("$", seq_along(sample_ids), collapse = ", ")
      DBI::dbGetQuery(
        con,
        paste0(
          "SELECT DISTINCT document_id
           FROM discrete.sample_documents
           WHERE sample_id IN (",
          placeholders,
          ")"
        ),
        params = as.list(sample_ids)
      )$document_id
    }

    current_sample_group_ids <- function(sample_id) {
      if (
        is.null(moduleData$sample_group_members) ||
          !nrow(moduleData$sample_group_members)
      ) {
        return(integer())
      }
      group_ids <- moduleData$sample_group_members$sample_group_id[
        moduleData$sample_group_members$sample_id == sample_id
      ]
      unique(as.integer(group_ids))
    }

    sync_sample_group_links <- function(con, sample_id, sample_group_ids) {
      existing_ids <- DBI::dbGetQuery(
        con,
        "SELECT sample_group_id
         FROM discrete.sample_group_members
         WHERE sample_id = $1",
        params = list(as.integer(sample_id))
      )$sample_group_id
      changes <- edit_samples_link_changes(existing_ids, sample_group_ids)

      for (sample_group_id in changes$remove) {
        DBI::dbExecute(
          con,
          "DELETE FROM discrete.sample_group_members
           WHERE sample_group_id = $1 AND sample_id = $2",
          params = list(sample_group_id, as.integer(sample_id))
        )
      }
      for (sample_group_id in changes$add) {
        DBI::dbExecute(
          con,
          "INSERT INTO discrete.sample_group_members (
             sample_group_id, sample_id, sequence_in_group
           )
           SELECT $1, $2, COALESCE(MAX(sequence_in_group), 0) + 1
           FROM discrete.sample_group_members
           WHERE sample_group_id = $1
           ON CONFLICT (sample_group_id, sample_id) DO NOTHING",
          params = list(sample_group_id, as.integer(sample_id))
        )
      }
      invisible(NULL)
    }

    current_sample_qualifier_ids <- function(sample_id) {
      if (is.null(moduleData$sample_qualifiers)) {
        return(integer())
      }
      ids <- moduleData$sample_qualifiers$qualifier_type_id[
        moduleData$sample_qualifiers$sample_id == sample_id
      ]
      unique(as.integer(ids))
    }

    sync_sample_qualifier_links <- function(con, sample_id, qualifier_ids) {
      existing_ids <- DBI::dbGetQuery(
        con,
        "SELECT qualifier_type_id
         FROM discrete.sample_qualifiers
         WHERE sample_id = $1",
        params = list(as.integer(sample_id))
      )$qualifier_type_id
      changes <- edit_samples_link_changes(existing_ids, qualifier_ids)

      for (qualifier_id in changes$remove) {
        DBI::dbExecute(
          con,
          "DELETE FROM discrete.sample_qualifiers
           WHERE sample_id = $1 AND qualifier_type_id = $2",
          params = list(as.integer(sample_id), qualifier_id)
        )
      }
      for (qualifier_id in changes$add) {
        DBI::dbExecute(
          con,
          "INSERT INTO discrete.sample_qualifiers (
             sample_id, qualifier_type_id
           ) VALUES ($1, $2)
           ON CONFLICT (sample_id, qualifier_type_id) DO NOTHING",
          params = list(as.integer(sample_id), qualifier_id)
        )
      }
      invisible(NULL)
    }

    current_sample_observer_ids <- function(sample_id) {
      if (is.null(moduleData$sample_observers)) {
        return(integer())
      }
      ids <- moduleData$sample_observers$observer_id[
        moduleData$sample_observers$sample_id == sample_id &
          moduleData$sample_observers$observer_role == "sampler"
      ]
      unique(as.integer(ids))
    }

    sync_sample_observer_links <- function(con, sample_id, observer_ids) {
      existing_ids <- DBI::dbGetQuery(
        con,
        "SELECT observer_id
         FROM discrete.sample_observers
         WHERE sample_id = $1 AND observer_role = 'sampler'",
        params = list(as.integer(sample_id))
      )$observer_id
      changes <- edit_samples_link_changes(existing_ids, observer_ids)

      for (observer_id in changes$remove) {
        DBI::dbExecute(
          con,
          "DELETE FROM discrete.sample_observers
           WHERE sample_id = $1
             AND observer_id = $2
             AND observer_role = 'sampler'",
          params = list(as.integer(sample_id), observer_id)
        )
      }
      for (observer_id in changes$add) {
        DBI::dbExecute(
          con,
          "INSERT INTO discrete.sample_observers (
             sample_id, observer_id, observer_role
           ) VALUES ($1, $2, 'sampler')
           ON CONFLICT (sample_id, observer_id, observer_role) DO NOTHING",
          params = list(as.integer(sample_id), observer_id)
        )
      }
      invisible(NULL)
    }

    document_reference_summary <- function(con, document_id) {
      out <- data.frame(
        location = character(),
        count = integer(),
        stringsAsFactors = FALSE
      )

      fk_tables <- DBI::dbGetQuery(
        con,
        "SELECT ns.nspname AS schema_name,
                cls.relname AS table_name,
                att.attname AS column_name
         FROM pg_catalog.pg_constraint con
         JOIN pg_catalog.pg_class cls ON cls.oid = con.conrelid
         JOIN pg_catalog.pg_namespace ns ON ns.oid = cls.relnamespace
         JOIN unnest(con.conkey) WITH ORDINALITY AS cols(attnum, ord) ON TRUE
         JOIN pg_catalog.pg_attribute att
           ON att.attrelid = con.conrelid
          AND att.attnum = cols.attnum
         WHERE con.contype = 'f'
           AND con.confrelid = 'files.documents'::regclass;"
      )

      if (nrow(fk_tables)) {
        for (i in seq_len(nrow(fk_tables))) {
          q <- paste0(
            "SELECT count(*)::integer AS n FROM ",
            DBI::dbQuoteIdentifier(con, fk_tables$schema_name[i]),
            ".",
            DBI::dbQuoteIdentifier(con, fk_tables$table_name[i]),
            " WHERE ",
            DBI::dbQuoteIdentifier(con, fk_tables$column_name[i]),
            " = $1;"
          )
          n <- DBI::dbGetQuery(
            con,
            q,
            params = list(as.integer(document_id))
          )$n[[1]]
          if (n > 0L) {
            out <- rbind(
              out,
              data.frame(
                location = paste(
                  fk_tables$schema_name[i],
                  fk_tables$table_name[i],
                  sep = "."
                ),
                count = as.integer(n),
                stringsAsFactors = FALSE
              )
            )
          }
        }
      }

      if (!nrow(out)) {
        return(out)
      }
      stats::aggregate(count ~ location, out, sum)
    }

    cleanup_removed_documents <- function(con, document_ids) {
      document_ids <- normalize_document_ids(document_ids)
      messages <- character()

      for (document_id in document_ids) {
        refs <- document_reference_summary(con, document_id)
        if (!nrow(refs)) {
          DBI::dbExecute(
            con,
            "DELETE FROM files.documents WHERE document_id = $1;",
            params = list(as.integer(document_id))
          )
          messages <- c(
            messages,
            sprintf("Document %s was unlinked and deleted.", document_id)
          )
        } else {
          uses <- paste(
            sprintf("%s (%s)", refs$location, refs$count),
            collapse = ", "
          )
          messages <- c(
            messages,
            sprintf(
              "Document %s was unlinked but retained because it is still used by: %s.",
              document_id,
              uses
            )
          )
        }
      }

      messages
    }

    show_document_cleanup_messages <- function(messages) {
      for (message in messages) {
        showNotification(
          message,
          type = if (grepl("retained", message, fixed = TRUE)) {
            "warning"
          } else {
            "message"
          },
          duration = 15
        )
      }
    }

    find_existing_document <- function(con, path) {
      document <- readBin(path, "raw", file.info(path)$size)
      DBI::dbGetQuery(
        con,
        "SELECT document_id, name
         FROM files.documents
         WHERE file_hash = md5(encode($1::bytea, 'hex'))
         LIMIT 1;",
        params = list(list(document))
      )
    }

    insert_or_find_document <- function(con, file, sample_id, share_with) {
      YGwater:::with_heif_upload_as_jpeg(
        file$datapath,
        function(upload_path) {
          is_heif <- tolower(tools::file_ext(file$name)) %in% c("heic", "heif")
          document_name <- if (is_heif) {
            paste0(tools::file_path_sans_ext(file$name), ".jpg")
          } else {
            file$name
          }
          existing <- find_existing_document(con, upload_path)
          if (nrow(existing)) {
            return(as.integer(existing$document_id[[1]]))
          }

          document_type <- input$new_document_type
          if (
            !length(document_type) ||
              is.na(document_type) ||
              !nzchar(document_type)
          ) {
            stop("Select a document type before uploading documents.")
          }

          result <- AquaCache::insertACDocument(
            path = upload_path,
            name = document_name,
            type = document_type,
            description = sprintf(
              "Uploaded %s for discrete sample %s from the sample editor.",
              file$name,
              sample_id
            ),
            tags = c("discrete sample", paste0("sample_id:", sample_id)),
            share_with = share_with,
            geoms = NULL,
            con = con
          )

          as.integer(result$new_document_id)
        },
        extension = tools::file_ext(file$name)
      )
    }

    collect_sample_inputs <- function() {
      location_id <- if (length(input$location)) {
        as.integer(input$location[[1]])
      } else {
        NA_integer_
      }
      sub_location_id <- if (length(input$sub_location)) {
        as.integer(input$sub_location[[1]])
      } else {
        NA_integer_
      }
      media_id <- if (length(input$media)) {
        as.integer(input$media[[1]])
      } else {
        NA_integer_
      }
      collection_method_id <- if (length(input$collection_method_id)) {
        as.integer(input$collection_method_id[[1]])
      } else {
        NA_integer_
      }
      sample_type_id <- if (length(input$sample_type_id)) {
        as.integer(input$sample_type_id[[1]])
      } else {
        NA_integer_
      }
      owner <- if (length(input$owner)) {
        as.integer(input$owner[[1]])
      } else {
        NA_integer_
      }
      contributor <- if (length(input$contributor)) {
        as.integer(input$contributor[[1]])
      } else {
        NA_integer_
      }
      commissioning_org_id <- if (length(input$commissioning_org_id)) {
        as.integer(input$commissioning_org_id[[1]])
      } else {
        NA_integer_
      }
      sampling_org_id <- if (length(input$sampling_org_id)) {
        as.integer(input$sampling_org_id[[1]])
      } else {
        NA_integer_
      }
      grade_type_id <- if (length(input$grade_type_id)) {
        as.integer(input$grade_type_id[[1]])
      } else {
        NA_integer_
      }
      approval_type_id <- if (length(input$approval_type_id)) {
        as.integer(input$approval_type_id[[1]])
      } else {
        NA_integer_
      }
      sample_qualifier_ids <- unique(suppressWarnings(as.integer(
        input$sample_qualifier_ids
      )))
      sample_qualifier_ids <- sample_qualifier_ids[
        !is.na(sample_qualifier_ids)
      ]
      sample_observer_ids <- unique(suppressWarnings(as.integer(
        input$sample_observer_ids
      )))
      sample_observer_ids <- sample_observer_ids[
        !is.na(sample_observer_ids)
      ]

      document_ids <- normalize_document_ids(input$documents)
      sample_group_ids <- suppressWarnings(as.integer(input$sample_groups))
      sample_group_ids <- unique(sample_group_ids[!is.na(sample_group_ids)])

      list(
        location_id = location_id,
        sub_location_id = sub_location_id,
        media_id = media_id,
        depth_height_m = if (!length(input$depth_height_m) || is.na(input$depth_height_m)) {
          NA_real_
        } else {
          as.numeric(input$depth_height_m)
        },
        datetime = scalar_utc_datetime(input$datetime),
        target_datetime = scalar_utc_datetime(input$target_datetime),
        collection_method_id = collection_method_id,
        sample_type_id = sample_type_id,
        sample_volume_ml = if (
          !length(input$sample_volume_ml) || is.na(input$sample_volume_ml)
        ) {
          NA_real_
        } else {
          as.numeric(input$sample_volume_ml)
        },
        purge_volume_l = if (
          !length(input$purge_volume_l) || is.na(input$purge_volume_l)
        ) {
          NA_real_
        } else {
          as.numeric(input$purge_volume_l)
        },
        purge_time_min = if (
          !length(input$purge_time_min) || is.na(input$purge_time_min)
        ) {
          NA_real_
        } else {
          as.numeric(input$purge_time_min)
        },
        flow_rate_l_min = if (
          !length(input$flow_rate_l_min) || is.na(input$flow_rate_l_min)
        ) {
          NA_real_
        } else {
          as.numeric(input$flow_rate_l_min)
        },
        wave_height_m = if (!length(input$wave_height_m) || is.na(input$wave_height_m)) {
          NA_real_
        } else {
          as.numeric(input$wave_height_m)
        },
        grade_type_id = grade_type_id,
        approval_type_id = approval_type_id,
        sample_qualifier_ids = sample_qualifier_ids,
        sample_observer_ids = sample_observer_ids,
        owner = owner,
        contributor = contributor,
        commissioning_org_id = commissioning_org_id,
        sampling_org_id = sampling_org_id,
        document_ids = document_ids,
        sample_group_ids = sample_group_ids,
        share_with = share_with_to_array(input$share_with),
        source_adapter_function = if (isTruthy(input$source_adapter_function)) {
          input$source_adapter_function
        } else {
          NA_character_
        },
        no_source_update = isTRUE(input$no_source_update),
        note = if (isTruthy(input$note)) input$note else NA_character_,
        external_sample_id = if (isTruthy(input$external_sample_id)) {
          input$external_sample_id
        } else {
          NA_character_
        }
      )
    }

    integer_input <- function(input_id) {
      value <- input[[input_id]]
      if (!length(value) || is.na(value[[1]]) || !nzchar(value[[1]])) {
        return(NA_integer_)
      }
      as.integer(value[[1]])
    }

    numeric_input <- function(input_id) {
      value <- input[[input_id]]
      if (!length(value) || is.na(value)) {
        return(NA_real_)
      }
      as.numeric(value)
    }

    date_input <- function(input_id) {
      value <- input[[input_id]]
      if (!length(value) || is.na(value)) {
        return(NA)
      }
      value
    }

    collect_result_metadata_inputs <- function() {
      text_value <- function(input_id) {
        value <- input[[input_id]]
        if (!length(value) || is.na(value[[1]])) {
          return(NA_character_)
        }
        value <- trimws(as.character(value[[1]]))
        if (nzchar(value)) value else NA_character_
      }
      list(
        lab_report_no = text_value("result_lab_report_no"),
        lab_sample_no = text_value("result_lab_sample_no"),
        grade_type_id = integer_input("result_grade_type"),
        approval_type_id = integer_input("result_approval_type")
      )
    }

    collect_result_inputs <- function(sample_id) {
      result_entry_type <- input$result_entry_type
      if (!identical(result_entry_type, "conditional")) {
        result_entry_type <- "exact"
      }
      metadata <- collect_result_metadata_inputs()
      c(
        list(
          sample_id = sample_id,
          result_entry_type = result_entry_type,
          result_type_id = integer_input("result_type_id"),
          parameter_id = integer_input("result_parameter"),
          sample_fraction_id = integer_input("result_sample_fraction"),
          result = if (identical(result_entry_type, "exact")) {
            numeric_input("result_value")
          } else {
            NA_real_
          },
          result_condition_id = if (identical(result_entry_type, "conditional")) {
            integer_input("result_condition_id")
          } else {
            NA_integer_
          },
          result_condition_value = if (
            identical(result_entry_type, "conditional")
          ) {
            numeric_input("result_condition_value")
          } else {
            NA_real_
          },
          result_value_type_id = integer_input("result_value_type_id"),
          reporting_basis_id = integer_input("reporting_basis"),
          protocol_method_id = integer_input("result_protocol_method"),
          lab_id = integer_input("result_laboratory"),
          analysis_datetime = scalar_utc_datetime(
            input$result_analysis_datetime
          ),
          lab_report_no = metadata$lab_report_no,
          lab_sample_no = metadata$lab_sample_no,
          grade_type_id = metadata$grade_type_id,
          approval_type_id = metadata$approval_type_id,
          share_with = share_with_to_array(input$result_share_with),
          no_source_update = isTRUE(input$result_no_source_update),
          private_expiry = date_input("result_private_expiry"),
          matrix_state_id = integer_input("result_matrix_state"),
          note = if (isTruthy(input$result_note)) {
            input$result_note
          } else {
            NA_character_
          }
        ),
        chemistry_metadata_values(input, "edit_chem_")
      )
    }

    result_lookup_choices <- function(data, id_col, label_col) {
      if (is.null(data) || !nrow(data)) {
        return(character())
      }
      named_choices(data[[id_col]], data[[label_col]])
    }

    result_metadata_ui <- function(row = NULL) {
      selected_value <- function(column) {
        if (is.null(row) || is.na(row[[column]])) {
          character(0)
        } else {
          as.character(row[[column]])
        }
      }
      text_value <- function(column) {
        if (is.null(row) || is.na(row[[column]])) "" else row[[column]]
      }
      tagList(
        fluidRow(
          column(
            6,
            textInput(
              ns("result_lab_report_no"),
              "Laboratory report number",
              value = text_value("lab_report_no"),
              placeholder = "Optional"
            )
          ),
          column(
            6,
            textInput(
              ns("result_lab_sample_no"),
              "Laboratory sample number",
              value = text_value("lab_sample_no"),
              placeholder = "Optional"
            )
          )
        ),
        fluidRow(
          column(
            6,
            selectizeInput(
              ns("result_grade_type"),
              "Result grade",
              choices = result_lookup_choices(
                moduleData$grades,
                "grade_type_id",
                "grade_type_description"
              ),
              selected = selected_value("grade_type_id"),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Optional")
            )
          ),
          column(
            6,
            selectizeInput(
              ns("result_approval_type"),
              "Result approval",
              choices = result_lookup_choices(
                moduleData$approvals,
                "approval_type_id",
                "approval_type_description"
              ),
              selected = selected_value("approval_type_id"),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Optional")
            )
          )
        )
      )
    }

    result_parameter_choices <- function() {
      params <- moduleData$parameters
      if (is.null(params) || !nrow(params)) {
        return(character())
      }
      labels <- params$param_name
      has_units <- !is.na(params$unit_default) & nzchar(params$unit_default)
      labels[has_units] <- paste0(
        labels[has_units],
        " (",
        params$unit_default[has_units],
        ")"
      )
      named_choices(params$parameter_id, labels)
    }

    selected_parameter_row <- function(parameter_id) {
      parameter_id <- suppressWarnings(as.integer(parameter_id))
      if (
        !length(parameter_id) ||
          is.na(parameter_id[[1]]) ||
          is.null(moduleData$parameters) ||
          !nrow(moduleData$parameters)
      ) {
        return(NULL)
      }
      parameter_id <- parameter_id[[1]]
      row <- moduleData$parameters[
        moduleData$parameters$parameter_id == parameter_id,
        ,
        drop = FALSE
      ]
      if (nrow(row)) row[1, , drop = FALSE] else NULL
    }

    parameter_requires_sample_fraction <- function(parameter_id) {
      row <- selected_parameter_row(parameter_id)
      if (is.null(row) || !"sample_fraction" %in% names(row)) {
        return(FALSE)
      }
      isTRUE(row$sample_fraction[[1]])
    }

    parameter_requires_descriptor <- function(parameter_id) {
      row <- selected_parameter_row(parameter_id)
      if (is.null(row) || !"reporting_basis" %in% names(row)) {
        return(FALSE)
      }
      isTRUE(row$reporting_basis[[1]])
    }

    supported_matrix_state_ids <- function(parameter_id) {
      row <- selected_parameter_row(parameter_id)
      if (
        is.null(row) ||
          is.null(moduleData$matrix_states) ||
          !nrow(moduleData$matrix_states)
      ) {
        return(integer())
      }
      supported <- vapply(
        seq_len(nrow(moduleData$matrix_states)),
        function(i) {
          unit_col <- paste0(
            "units_",
            moduleData$matrix_states$matrix_state_code[[i]]
          )
          unit_col %in%
            names(row) &&
            !is.na(row[[unit_col]][[1]]) &&
            nzchar(row[[unit_col]][[1]])
        },
        logical(1)
      )
      as.integer(moduleData$matrix_states$matrix_state_id[supported])
    }

    matrix_state_choices_for_parameter <- function(parameter_id) {
      available_ids <- supported_matrix_state_ids(parameter_id)
      rows <- moduleData$matrix_states[
        moduleData$matrix_states$matrix_state_id %in% available_ids,
        ,
        drop = FALSE
      ]
      rows <- rows[order(rows$matrix_state_name), , drop = FALSE]
      named_choices(rows$matrix_state_id, rows$matrix_state_name)
    }

    update_result_parameter_dependents <- function(
      parameter_id = integer_input("result_parameter"),
      selected_matrix_state = integer_input("result_matrix_state"),
      selected_fraction = integer_input("result_sample_fraction"),
      selected_descriptor = integer_input("reporting_basis")
    ) {
      matrix_choices <- matrix_state_choices_for_parameter(parameter_id)
      if (
        is.na(selected_matrix_state) ||
          !(as.character(selected_matrix_state) %in% unname(matrix_choices))
      ) {
        selected_matrix_state <- character(0)
      } else {
        selected_matrix_state <- as.character(selected_matrix_state)
      }

      updateSelectizeInput(
        session,
        "result_matrix_state",
        choices = matrix_choices,
        selected = selected_matrix_state,
        options = list(maxItems = 1, placeholder = "Select matrix state")
      )
      updateSelectizeInput(
        session,
        "result_sample_fraction",
        choices = result_lookup_choices(
          moduleData$sample_fractions,
          "sample_fraction_id",
          "sample_fraction"
        ),
        selected = if (is.na(selected_fraction)) {
          character(0)
        } else {
          as.character(selected_fraction)
        },
        options = list(
          maxItems = 1,
          placeholder = if (parameter_requires_sample_fraction(parameter_id)) {
            "Required for selected parameter"
          } else {
            "Optional"
          }
        )
      )
      updateSelectizeInput(
        session,
        "reporting_basis",
        choices = result_lookup_choices(
          moduleData$reporting_bases,
          "reporting_basis_id",
          "reporting_basis"
        ),
        selected = if (is.na(selected_descriptor)) {
          character(0)
        } else {
          as.character(selected_descriptor)
        },
        options = list(
          maxItems = 1,
          placeholder = if (parameter_requires_descriptor(parameter_id)) {
            "Required for selected parameter"
          } else {
            "Optional"
          }
        )
      )
    }

    selected_result_row <- function() {
      result_id <- selected_result_id()
      results <- moduleData$sample_results
      if (
        is.na(result_id) ||
          is.null(results) ||
          !nrow(results) ||
          !(result_id %in% results$result_id)
      ) {
        return(NULL)
      }
      results[results$result_id == result_id, , drop = FALSE][1, ]
    }

    load_sample_results <- function(sample_id) {
      if (!length(sample_id) || is.na(sample_id)) {
        moduleData$sample_results <- data.frame()
        selected_result_id(NA_integer_)
        return(invisible(NULL))
      }

      moduleData$sample_results <- DBI::dbGetQuery(
        session$userData$AquaCache,
        "
        SELECT
          r.result_id,
        to_jsonb(r)->>'derived_from' AS source_ids,
          r.sample_id,
          r.result_type_id,
          rt.result_type AS result_type_name,
          r.parameter_id,
          p.param_name AS parameter,
          public.get_parameter_unit_name(
            r.parameter_id,
            r.matrix_state_id
          ) AS units,
          r.sample_fraction_id,
          sf.sample_fraction,
          r.result,
          r.result_condition_id,
          rc.result_condition AS result_condition_name,
          r.result_condition_value,
          r.result_value_type_id,
          rvt.result_value_type AS result_value_type_name,
          r.reporting_basis_id, r.result_speciation_id, r.result_target_id, r.endpoint_mode, r.endpoint_ph, r.analysis_conditions,
          rs.reporting_basis,
          spec.result_speciation,
          target.result_target,
          r.protocol_method_id,
          pm.protocol_name,
          r.lab_id AS laboratory,
          lab.lab_name AS laboratory_name,
          r.analysis_datetime,
          r.lab_report_no,
          r.lab_sample_no,
          r.grade_type_id,
          result_grade.grade_type_description AS result_grade,
          r.approval_type_id,
          result_approval.approval_type_description AS result_approval,
          r.share_with,
          r.no_source_update,
          r.private_expiry,
          r.matrix_state_id,
          ms.matrix_state_name,
          r.note,
          rat.aggregation_type,
          ra.calculation_version,
          ra.calculation_arguments::text AS calculation_arguments,
          ra.expected_count,
          ra.note AS aggregation_note,
          aggregation.component_count,
          aggregation.included_component_count,
          aggregation.excluded_component_count,
          aggregation.missing_component_count,
          aggregation.has_component_shortfall
        FROM discrete.results r
        JOIN public.parameters p
          ON r.parameter_id = p.parameter_id
        JOIN discrete.result_types rt
          ON r.result_type_id = rt.result_type_id
        LEFT JOIN discrete.sample_fractions sf
          ON r.sample_fraction_id = sf.sample_fraction_id
        LEFT JOIN discrete.result_conditions rc
          ON r.result_condition_id = rc.result_condition_id
        LEFT JOIN discrete.result_value_types rvt
          ON r.result_value_type_id = rvt.result_value_type_id
        LEFT JOIN discrete.reporting_bases rs
          ON r.reporting_basis_id = rs.reporting_basis_id
        LEFT JOIN discrete.result_speciations spec
          ON r.result_speciation_id = spec.result_speciation_id
        LEFT JOIN discrete.result_targets target
          ON r.result_target_id = target.result_target_id
        LEFT JOIN discrete.protocols_methods pm
          ON r.protocol_method_id = pm.protocol_method_id
        LEFT JOIN discrete.laboratories lab
          ON r.lab_id = lab.lab_id
        LEFT JOIN public.grade_types result_grade
          ON r.grade_type_id = result_grade.grade_type_id
        LEFT JOIN public.approval_types result_approval
          ON r.approval_type_id = result_approval.approval_type_id
        JOIN public.matrix_states ms
          ON r.matrix_state_id = ms.matrix_state_id
        LEFT JOIN discrete.result_aggregations ra
          ON r.result_id = ra.result_id
        LEFT JOIN discrete.result_aggregation_types rat
          ON ra.result_aggregation_type_id = rat.result_aggregation_type_id
        LEFT JOIN discrete.result_aggregation_summary aggregation
          ON r.result_id = aggregation.result_id
        WHERE r.sample_id = $1
        ORDER BY p.param_name, r.result_id;
        ",
        params = list(sample_id)
      )
      selected_result_id(NA_integer_)
      invisible(NULL)
    }

    show_composite_result_modal <- function(row) {
      components <- disc_result_components(
        session$userData$AquaCache,
        row$result_id,
        lang = "en"
      )
      display_components <- components[,
        intersect(
          c(
            "observation_number",
            "observation_datetime",
            "result",
            "result_condition_name",
            "result_condition_value",
            "included_in_aggregate",
            "weight",
            "note"
          ),
          names(components)
        ),
        drop = FALSE
      ]
      output$composite_result_components <- DT::renderDT({
        DT::datatable(
          display_components,
          rownames = FALSE,
          selection = "none",
          filter = "top",
          options = list(pageLength = 10, scrollX = TRUE)
        )
      })

      count_text <- sprintf(
        "%s total; %s included; %s excluded",
        row$component_count,
        row$included_component_count,
        row$excluded_component_count
      )
      if (isTRUE(row$has_component_shortfall)) {
        count_text <- paste0(
          count_text,
          "; ",
          row$missing_component_count,
          " expected observation(s) not recorded"
        )
      }
      showModal(modalDialog(
        title = paste("Composite result", row$result_id),
        size = "xl",
        tags$div(
          class = "alert alert-info",
          "The canonical value and analytical identity are maintained through the aggregation and its components. The result metadata below can be edited safely."
        ),
        fluidRow(
          column(4, tags$strong("Parameter"), tags$p(row$parameter)),
          column(
            4,
            tags$strong("Canonical result"),
            tags$p(paste(row$result, row$units))
          ),
          column(
            4,
            tags$strong("Aggregation"),
            tags$p(row$aggregation_type)
          )
        ),
        fluidRow(
          column(4, tags$strong("Components"), tags$p(count_text)),
          column(
            4,
            tags$strong("Expected count"),
            tags$p(
              if (is.na(row$expected_count)) {
                "Not specified"
              } else {
                row$expected_count
              }
            )
          ),
          column(
            4,
            tags$strong("Calculation version"),
            tags$p(row$calculation_version)
          )
        ),
        tags$strong("Calculation arguments"),
        tags$pre(row$calculation_arguments),
        if (!is.na(row$aggregation_note) && nzchar(row$aggregation_note)) {
          tagList(tags$strong("Aggregation note"), tags$p(row$aggregation_note))
        },
        tags$hr(),
        tags$h5("Editable result metadata"),
        result_metadata_ui(row),
        tags$h5("Components"),
        DT::DTOutput(ns("composite_result_components")),
        footer = tagList(
          modalButton("Cancel"),
          bslib::input_task_button(
            ns("save_composite_result_metadata"),
            label = "Save metadata"
          )
        )
      ))
    }

    show_result_modal <- function(mode = c("add", "edit")) {
      mode <- match.arg(mode)
      result_edit_mode(mode)
      sample_ids <- selected_sample_ids()
      if (length(sample_ids) != 1 || isTRUE(input$multi_edit)) {
        showNotification(
          "Select one sample before editing results.",
          type = "error"
        )
        return()
      }

      row <- if (identical(mode, "edit")) selected_result_row() else NULL
      if (identical(row$result_type_name, "aquacache")) {
        showNotification("AquaCache calculates this result. Edit the contributing measurements instead.", type = "warning")
        return()
      }
      if (identical(mode, "edit") && is.null(row)) {
        showNotification("Select one result to edit.", type = "error")
        return()
      }
      if (
        identical(mode, "edit") &&
          !is.na(row$aggregation_type) &&
          nzchar(row$aggregation_type)
      ) {
        show_composite_result_modal(row)
        return()
      }

      selected_value <- function(column, default = character(0)) {
        if (is.null(row) || is.na(row[[column]])) {
          default
        } else {
          as.character(row[[column]])
        }
      }
      numeric_value <- function(column) {
        if (is.null(row) || is.na(row[[column]])) NA else row[[column]]
      }
      first_lookup_id <- function(data, id_col) {
        if (is.null(data) || !nrow(data)) {
          character(0)
        } else {
          as.character(data[[id_col]][[1]])
        }
      }
      selected_parameter <- selected_value("parameter_id")
      parameter_choices <- result_parameter_choices()
      result_entry_type <- if (
        !is.null(row) &&
          (!is.na(row$result_condition_id) ||
            !is.na(row$result_condition_value))
      ) {
        "conditional"
      } else {
        "exact"
      }
      selected_matrix_state <- selected_value("matrix_state_id")
      matrix_choices <- matrix_state_choices_for_parameter(selected_parameter)
      modal_token <- YGwater:::shiny_ui_ready_token()

      showModal(modalDialog(
        title = if (identical(mode, "add")) "Add result" else "Edit result",
        YGwater:::shiny_ui_ready(ns("result_modal_ready"), modal_token),
        size = "l",
        easyClose = FALSE,
        fluidRow(
          column(
            6,
            selectizeInput(
              ns("result_parameter"),
              "Parameter",
              choices = NULL,
              selected = selected_parameter,
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Select parameter")
            )
          ),
          column(
            3,
            selectizeInput(
              ns("result_type_id"),
              "Result type",
              choices = result_lookup_choices(
                moduleData$result_types,
                "result_type_id",
                "result_type"
              ),
              selected = selected_value(
                "result_type_id",
                first_lookup_id(moduleData$result_types, "result_type_id")
              ),
              multiple = TRUE,
              options = list(maxItems = 1)
            )
          ),
          column(
            3,
            selectizeInput(
              ns("result_matrix_state"),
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
                    "Reference data -> Parameters to add units, then reload",
                    "this module."
                  )
                )
              ),
              choices = matrix_choices,
              selected = if (
                length(selected_matrix_state) &&
                  selected_matrix_state %in% unname(matrix_choices)
              ) {
                selected_matrix_state
              } else {
                character(0)
              },
              multiple = TRUE,
              options = list(maxItems = 1)
            )
          )
        ),
        radioButtons(
          ns("result_entry_type"),
          "Result entry",
          choices = c(
            "Exact result" = "exact",
            "Conditional result" = "conditional"
          ),
          selected = result_entry_type,
          inline = TRUE
        ),
        fluidRow(
          conditionalPanel(
            condition = "input.result_entry_type == 'exact'",
            ns = ns,
            column(
              4,
              numericInput(
                ns("result_value"),
                "Result",
                value = numeric_value("result"),
                width = "100%"
              )
            )
          ),
          conditionalPanel(
            condition = "input.result_entry_type == 'conditional'",
            ns = ns,
            column(
              4,
              selectizeInput(
                ns("result_condition_id"),
                "Result condition",
                choices = result_lookup_choices(
                  moduleData$result_conditions,
                  "result_condition_id",
                  "result_condition"
                ),
                selected = selected_value("result_condition_id"),
                multiple = TRUE,
                options = list(maxItems = 1, placeholder = "Select condition")
              )
            )
          ),
          conditionalPanel(
            condition = "input.result_entry_type == 'conditional'",
            ns = ns,
            column(
              4,
              numericInput(
                ns("result_condition_value"),
                "Condition value",
                value = numeric_value("result_condition_value"),
                width = "100%"
              )
            )
          )
        ),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("result_sample_fraction"),
              "Sample fraction",
              choices = result_lookup_choices(
                moduleData$sample_fractions,
                "sample_fraction_id",
                "sample_fraction"
              ),
              selected = selected_value("sample_fraction_id"),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = if (
                  parameter_requires_sample_fraction(selected_parameter)
                ) {
                  "Required for selected parameter"
                } else {
                  "Optional"
                }
              )
            )
          ),
          column(
            4,
            selectizeInput(
              ns("result_value_type_id"),
              "Value type",
              choices = result_lookup_choices(
                moduleData$result_value_types,
                "result_value_type_id",
                "result_value_type"
              ),
              selected = selected_value("result_value_type_id"),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Optional")
            )
          ),
          column(
            4,
            selectizeInput(
              ns("reporting_basis"),
              "Reporting basis",
              choices = result_lookup_choices(
                moduleData$reporting_bases,
                "reporting_basis_id",
                "reporting_basis"
              ),
              selected = selected_value("reporting_basis_id"),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = if (
                  parameter_requires_descriptor(selected_parameter)
                ) {
                  "Required for selected parameter"
                } else {
                  "Optional"
                }
              )
            )
          )
        ),
        chemistry_metadata_ui(
          ns,
          "edit_chem_",
          moduleData$chemistry_catalogues,
          if (is.null(row)) list() else row
        ),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("result_protocol_method"),
              "Protocol/method",
              choices = result_lookup_choices(
                moduleData$protocols_methods,
                "protocol_method_id",
                "protocol_name"
              ),
              selected = selected_value("protocol_method_id"),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Optional")
            )
          ),
          column(
            4,
            selectizeInput(
              ns("result_laboratory"),
              "Laboratory",
              choices = result_lookup_choices(
                moduleData$laboratories,
                "lab_id",
                "lab_name"
              ),
              selected = selected_value("lab_id"),
              multiple = TRUE,
              options = list(maxItems = 1, placeholder = "Optional")
            )
          ),
          column(
            4,
            shinyWidgets::airDatepickerInput(
              ns("result_analysis_datetime"),
              "Analysis datetime",
              value = if (
                is.null(row) ||
                  is.na(row$analysis_datetime)
              ) {
                NULL
              } else {
                coerce_utc_datetime(row$analysis_datetime)
              },
              range = FALSE,
              multiple = FALSE,
              timepicker = TRUE,
              update_on = "change",
              tz = air_datetime_widget_timezone(input$timezone),
              timepickerOpts = shinyWidgets::timepickerOptions(
                minutesStep = 15,
                timeFormat = "HH:mm"
              )
            )
          )
        ),
        result_metadata_ui(row),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("result_share_with"),
              "Share with",
              choices = moduleData$result_share_groups$role_name,
              selected = if (is.null(row)) {
                "public_reader"
              } else {
                array_to_text(row$share_with)
              },
              multiple = TRUE,
              options = list(placeholder = "Select groups to share with")
            )
          ),
          column(
            4,
            dateInput(
              ns("result_private_expiry"),
              "Private expiry",
              value = if (
                is.null(row) ||
                  is.na(row$private_expiry)
              ) {
                NULL
              } else {
                row$private_expiry
              }
            )
          ),
          column(
            4,
            checkboxInput(
              ns("result_no_source_update"),
              "Lock result from updates",
              value = if (is.null(row)) FALSE else isTRUE(row$no_source_update)
            )
          )
        ),
        textAreaInput(
          ns("result_note"),
          "Notes",
          value = if (is.null(row) || is.na(row$note)) "" else row$note,
          rows = 3,
          width = "100%"
        ),
        footer = tagList(
          modalButton("Cancel"),
          bslib::input_task_button(
            ns("save_result"),
            label = if (identical(mode, "add")) "Add result" else "Save result"
          )
        )
      ))
      observeEvent(
        input$result_modal_ready,
        {
          # An acknowledgement from a different modal must not apply this
          # record's selection if the user closed/reopened it during loading.
          req(identical(input$result_modal_ready, modal_token))
          updateSelectizeInput(
            session,
            "result_parameter",
            choices = parameter_choices,
            selected = selected_parameter,
            server = TRUE
          )
        },
        once = TRUE,
        ignoreInit = TRUE
      )
    }

    observeEvent(
      input$result_parameter,
      {
        update_result_parameter_dependents(
          parameter_id = integer_input("result_parameter"),
          selected_matrix_state = integer_input("result_matrix_state"),
          selected_fraction = integer_input("result_sample_fraction"),
          selected_descriptor = integer_input("reporting_basis")
        )
      },
      ignoreInit = TRUE
    )

    reset_form <- function() {
      updateSelectizeInput(session, "location", selected = character(0))
      updateSelectizeInput(session, "sub_location", selected = character(0))
      updateSelectizeInput(session, "media", selected = character(0))
      updateNumericInput(session, "depth_height_m", value = NA)
      shinyWidgets::updateAirDateInput(
        session,
        "datetime",
        clear = TRUE
      )
      shinyWidgets::updateAirDateInput(
        session,
        "target_datetime",
        clear = TRUE
      )
      updateSelectizeInput(
        session,
        "collection_method_id",
        selected = character(0)
      )
      updateSelectizeInput(session, "sample_type_id", selected = character(0))
      updateNumericInput(session, "sample_volume_ml", value = NA)
      updateNumericInput(session, "purge_volume_l", value = NA)
      updateNumericInput(session, "purge_time_min", value = NA)
      updateNumericInput(session, "flow_rate_l_min", value = NA)
      updateNumericInput(session, "wave_height_m", value = NA)
      updateSelectizeInput(session, "grade_type_id", selected = character(0))
      updateSelectizeInput(session, "approval_type_id", selected = character(0))
      updateSelectizeInput(
        session,
        "sample_qualifier_ids",
        selected = character(0)
      )
      updateSelectizeInput(
        session,
        "sample_observer_ids",
        selected = character(0)
      )
      updateSelectizeInput(session, "owner", selected = character(0))
      updateSelectizeInput(session, "contributor", selected = character(0))
      updateSelectizeInput(session, "commissioning_org_id", selected = character(0))
      updateSelectizeInput(session, "sampling_org_id", selected = character(0))
      updateSelectizeInput(session, "documents", selected = character(0))
      updateSelectizeInput(session, "sample_groups", selected = character(0))
      updateSelectizeInput(session, "share_with", selected = "public_reader")
      updateTextInput(session, "source_adapter_function", value = "")
      updateTextInput(session, "external_sample_id", value = "")
      updateTextAreaInput(session, "note", value = "")
      updateCheckboxInput(session, "no_source_update", value = FALSE)
      if (!is.null(input$multi_fields)) {
        updateCheckboxGroupInput(
          session,
          "multi_fields",
          selected = character(0)
        )
      }
    }

    update_form_from_sample <- function(sample_id) {
      details <- moduleData$samples[
        moduleData$samples$sample_id == sample_id,
        ,
        drop = FALSE
      ]
      if (!nrow(details)) {
        return()
      }
      details <- details[1, ]
      updateSelectizeInput(
        session,
        "location",
        selected = as.character(details$location_id)
      )
      updateSelectizeInput(
        session,
        "sub_location",
        choices = named_choices(
          moduleData$sub_locations$sub_location_id[
            moduleData$sub_locations$location_id %in% details$location_id
          ],
          moduleData$sub_locations$sub_location_name[
            moduleData$sub_locations$location_id %in% details$location_id
          ]
        ),
        selected = if (is.na(details$sub_location_id)) {
          character(0)
        } else {
          as.character(details$sub_location_id)
        }
      )
      updateSelectizeInput(
        session,
        "media",
        selected = as.character(details$media_id)
      )
      updateNumericInput(session, "depth_height_m", value = details$depth_height_m)
      shinyWidgets::updateAirDateInput(
        session,
        "datetime",
        value = coerce_utc_datetime(details$datetime),
        tz = air_datetime_widget_timezone(input$timezone)
      )
      if (is.na(details$target_datetime)) {
        shinyWidgets::updateAirDateInput(
          session,
          "target_datetime",
          clear = TRUE
        )
      } else {
        shinyWidgets::updateAirDateInput(
          session,
          "target_datetime",
          value = coerce_utc_datetime(details$target_datetime),
          tz = air_datetime_widget_timezone(input$timezone)
        )
      }
      updateSelectizeInput(
        session,
        "collection_method_id",
        selected = as.character(details$collection_method_id)
      )
      updateSelectizeInput(
        session,
        "sample_type_id",
        selected = as.character(details$sample_type_id)
      )
      updateNumericInput(
        session,
        "sample_volume_ml",
        value = details$sample_volume_ml
      )
      updateNumericInput(
        session,
        "purge_volume_l",
        value = details$purge_volume_l
      )
      updateNumericInput(
        session,
        "purge_time_min",
        value = details$purge_time_min
      )
      updateNumericInput(
        session,
        "flow_rate_l_min",
        value = details$flow_rate_l_min
      )
      updateNumericInput(session, "wave_height_m", value = details$wave_height_m)
      updateSelectizeInput(
        session,
        "grade_type_id",
        selected = if (is.na(details$grade_type_id)) {
          character(0)
        } else {
          as.character(details$grade_type_id)
        }
      )
      updateSelectizeInput(
        session,
        "approval_type_id",
        selected = if (is.na(details$approval_type_id)) {
          character(0)
        } else {
          as.character(details$approval_type_id)
        }
      )
      updateSelectizeInput(
        session,
        "sample_qualifier_ids",
        selected = as.character(current_sample_qualifier_ids(sample_id))
      )
      updateSelectizeInput(
        session,
        "sample_observer_ids",
        selected = as.character(current_sample_observer_ids(sample_id))
      )
      updateSelectizeInput(
        session,
        "owner",
        selected = as.character(details$owner)
      )
      updateSelectizeInput(
        session,
        "contributor",
        selected = if (is.na(details$contributor)) {
          character(0)
        } else {
          as.character(details$contributor)
        }
      )
      updateSelectizeInput(
        session,
        "commissioning_org_id",
        selected = if (is.na(details$commissioning_org_id)) {
          character(0)
        } else {
          as.character(details$commissioning_org_id)
        }
      )
      updateSelectizeInput(
        session,
        "sampling_org_id",
        selected = if (is.na(details$sampling_org_id)) {
          character(0)
        } else {
          as.character(details$sampling_org_id)
        }
      )
      updateSelectizeInput(
        session,
        "documents",
        selected = as.character(current_sample_document_ids(sample_id))
      )
      updateSelectizeInput(
        session,
        "sample_groups",
        selected = as.character(current_sample_group_ids(sample_id))
      )
      updateSelectizeInput(
        session,
        "share_with",
        selected = array_to_text(details$share_with)
      )
      updateTextInput(
        session,
        "source_adapter_function",
        value = if (is.na(details$source_adapter_function)) {
          ""
        } else {
          details$source_adapter_function
        }
      )
      updateTextInput(
        session,
        "external_sample_id",
        value = if (is.na(details$external_sample_id)) {
          ""
        } else {
          details$external_sample_id
        }
      )
      updateTextAreaInput(
        session,
        "note",
        value = if (is.na(details$note)) "" else details$note
      )
      updateCheckboxInput(
        session,
        "no_source_update",
        value = isTRUE(details$no_source_update)
      )
    }

    getModuleData <- function() {
      con <- session$userData$AquaCache
      moduleData$samples <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, location_id, sub_location_id, media_id, depth_height_m, datetime, target_datetime, collection_method_id, sample_type_id, sample_volume_ml, purge_volume_l, purge_time_min, flow_rate_l_min, wave_height_m, grade_type_id, approval_type_id, owner, contributor, commissioning_org_id, sampling_org_id, share_with, source_adapter_function, no_source_update, note, external_sample_id, import_source_id FROM discrete.samples ORDER BY datetime DESC"
      )
      moduleData$samples_display <- DBI::dbGetQuery(
        con,
        "SELECT s.sample_id, COALESCE(l.name, '[No location]') AS location, COALESCE(sl.sub_location_name, '') AS sub_location, m.media_type, st.sample_type, cm.collection_method, s.datetime, s.target_datetime, o.name AS owner, c.name AS contributor, s.sample_volume_ml, s.purge_volume_l, s.share_with, COALESCE((SELECT string_agg(COALESCE(sg.group_code, sg.group_name), ', ' ORDER BY sg.sample_group_id) FROM discrete.sample_group_members sgm JOIN discrete.sample_groups sg ON sg.sample_group_id = sgm.sample_group_id WHERE sgm.sample_id = s.sample_id), '') AS sample_groups, COALESCE((SELECT string_agg(qt.qualifier_type_description, '; ' ORDER BY qt.qualifier_type_id) FROM discrete.sample_qualifiers sq JOIN public.qualifier_types qt USING (qualifier_type_id) WHERE sq.sample_id = s.sample_id), '') AS sample_qualifiers, COALESCE((SELECT string_agg(concat_ws(' ', observer.observer_first, observer.observer_last), '; ' ORDER BY observer.observer_last, observer.observer_first, observer.observer_id) FROM discrete.sample_observers so JOIN instruments.observers observer USING (observer_id) WHERE so.sample_id = s.sample_id AND so.observer_role = 'sampler'), '') AS sample_observers FROM discrete.samples s LEFT JOIN public.locations l ON s.location_id = l.location_id LEFT JOIN public.sub_locations sl ON s.sub_location_id = sl.sub_location_id JOIN public.media_types m ON s.media_id = m.media_id JOIN discrete.sample_types st ON s.sample_type_id = st.sample_type_id JOIN discrete.collection_methods cm ON s.collection_method_id = cm.collection_method_id LEFT JOIN public.organizations o ON s.owner = o.organization_id LEFT JOIN public.organizations c ON s.contributor = c.organization_id ORDER BY s.datetime DESC"
      )
      moduleData$locations <- DBI::dbGetQuery(
        con,
        "SELECT location_id, name FROM public.locations ORDER BY name ASC"
      )
      moduleData$sub_locations <- DBI::dbGetQuery(
        con,
        "SELECT sub_location_id, location_id, sub_location_name FROM public.sub_locations ORDER BY sub_location_name ASC"
      )
      moduleData$media <- DBI::dbGetQuery(
        con,
        "SELECT media_id, media_type FROM public.media_types ORDER BY media_type ASC"
      )
      moduleData$collection_methods <- DBI::dbGetQuery(
        con,
        "SELECT collection_method_id, collection_method FROM discrete.collection_methods ORDER BY collection_method ASC"
      )
      moduleData$sample_types <- DBI::dbGetQuery(
        con,
        "SELECT sample_type_id, sample_type, requires_location, requires_sample_group FROM discrete.sample_types ORDER BY sample_type ASC"
      )
      moduleData$grades <- DBI::dbGetQuery(
        con,
        "SELECT grade_type_id, grade_type_description FROM public.grade_types ORDER BY grade_type_description ASC"
      )
      moduleData$approvals <- DBI::dbGetQuery(
        con,
        "SELECT approval_type_id, approval_type_description FROM public.approval_types ORDER BY approval_type_description ASC"
      )
      moduleData$qualifiers <- DBI::dbGetQuery(
        con,
        "SELECT qualifier_type_id, qualifier_type_description FROM public.qualifier_types ORDER BY qualifier_type_description ASC"
      )
      moduleData$sample_qualifiers <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, qualifier_type_id, note
         FROM discrete.sample_qualifiers
         ORDER BY sample_id, qualifier_type_id"
      )
      moduleData$observers <- DBI::dbGetQuery(
        con,
        "SELECT
           observer.observer_id,
           concat_ws(' ', observer.observer_first, observer.observer_last)
             AS observer_name,
           observer.organization
         FROM instruments.observers observer
         ORDER BY observer.observer_last, observer.observer_first,
           observer.observer_id"
      )
      moduleData$sample_observers <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, observer_id, observer_role, note
         FROM discrete.sample_observers
         ORDER BY sample_id, observer_id, observer_role"
      )
      moduleData$organizations <- DBI::dbGetQuery(
        con,
        "SELECT organization_id, name FROM public.organizations ORDER BY name ASC"
      )
      moduleData$documents <- DBI::dbGetQuery(
        con,
        "SELECT document_id, name FROM files.documents ORDER BY name ASC"
      )
      moduleData$document_types <- DBI::dbGetQuery(
        con,
        "SELECT document_type_id, document_type_en
         FROM files.document_types
         ORDER BY document_type_en ASC"
      )
      moduleData$sample_documents <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, document_id
         FROM discrete.sample_documents
         ORDER BY sample_id, document_id"
      )
      moduleData$sample_groups <- DBI::dbGetQuery(
        con,
        "SELECT sample_group_id, group_type, group_code, group_name
         FROM discrete.sample_groups
         WHERE active
         ORDER BY start_datetime DESC NULLS LAST, sample_group_id DESC"
      )
      moduleData$sample_group_members <- DBI::dbGetQuery(
        con,
        "SELECT sample_group_id, sample_id
         FROM discrete.sample_group_members
         ORDER BY sample_group_id, sample_id"
      )
      moduleData$share_groups <- DBI::dbGetQuery(
        con,
        "SELECT * FROM public.get_shareable_principals_for('discrete.samples') ORDER BY role_name ASC;"
      )
      moduleData$result_share_groups <- DBI::dbGetQuery(
        con,
        "SELECT * FROM public.get_shareable_principals_for('discrete.results') ORDER BY role_name ASC;"
      )
      moduleData$parameters <- DBI::dbGetQuery(
        con,
        "
        SELECT
          p.parameter_id,
          p.param_name,
          p.reporting_basis, p.result_speciation, p.result_target, p.endpoint, to_jsonb(p.analysis_conditions_required_keys) AS analysis_conditions_required_keys, p.analysis_conditions_required_keys_by_matrix,
          p.sample_fraction,
          ul.unit_name AS units_liquid,
          us.unit_name AS units_solid,
          ug.unit_name AS units_gas,
          una.unit_name AS units_na,
          una.unit_name AS units_not_applicable,
          public.get_parameter_unit_name(p.parameter_id, NULL) AS unit_default
        FROM public.parameters p
        LEFT JOIN public.units ul
          ON p.liquid_unit_id = ul.unit_id
        LEFT JOIN public.units us
          ON p.solid_unit_id = us.unit_id
        LEFT JOIN public.units ug
          ON p.gas_unit_id = ug.unit_id
        LEFT JOIN public.units una
          ON p.not_applicable_unit_id = una.unit_id
        ORDER BY p.param_name ASC;
        "
      )
      moduleData$parameters <- entry_parameters(con, moduleData$parameters)
      moduleData$result_types <- DBI::dbGetQuery(
        con,
        "SELECT result_type_id, result_type FROM discrete.result_types WHERE result_type <> 'aquacache' ORDER BY result_type ASC"
      )
      moduleData$sample_fractions <- DBI::dbGetQuery(
        con,
        "SELECT sample_fraction_id, sample_fraction FROM discrete.sample_fractions ORDER BY sample_fraction ASC"
      )
      moduleData$result_conditions <- DBI::dbGetQuery(
        con,
        "SELECT result_condition_id, result_condition FROM discrete.result_conditions ORDER BY result_condition ASC"
      )
      moduleData$result_value_types <- DBI::dbGetQuery(
        con,
        "SELECT result_value_type_id, result_value_type FROM discrete.result_value_types ORDER BY result_value_type ASC"
      )
      moduleData$reporting_bases <- DBI::dbGetQuery(
        con,
        "SELECT reporting_basis_id, reporting_basis FROM discrete.reporting_bases ORDER BY reporting_basis ASC"
      )
      moduleData$chemistry_catalogues <- YGwater:::chemistry_metadata_catalogues(
        con
      )
      moduleData$protocols_methods <- DBI::dbGetQuery(
        con,
        "SELECT protocol_method_id, protocol_name FROM discrete.protocols_methods ORDER BY protocol_name ASC"
      )
      moduleData$laboratories <- DBI::dbGetQuery(
        con,
        "SELECT lab_id, lab_name FROM discrete.laboratories ORDER BY lab_name ASC"
      )
      moduleData$matrix_states <- DBI::dbGetQuery(
        con,
        "SELECT matrix_state_id, matrix_state_code, matrix_state_name FROM public.matrix_states ORDER BY matrix_state_name ASC"
      )
    }

    getModuleData()

    observeEvent(input$reload_module, {
      getModuleData()
      selected_sample_ids(integer())
      selected_result_id(NA_integer_)
      moduleData$sample_results <- data.frame()
      reset_form()
      DT::dataTableProxy("sample_table") |> DT::selectRows(NULL)
    })

    observeEvent(
      input$timezone,
      {
        shift_sample_datetime_inputs(normalize_input_timezone(input$timezone))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$location,
      {
        req(moduleData$sub_locations)
        loc_id <- if (length(input$location)) {
          as.integer(input$location[[1]])
        } else {
          NA_integer_
        }
        if (is.na(loc_id)) {
          updateSelectizeInput(
            session,
            "sub_location",
            choices = named_choices(
              moduleData$sub_locations$sub_location_id,
              moduleData$sub_locations$sub_location_name
            ),
            selected = input$sub_location
          )
        } else {
          available <- moduleData$sub_locations[
            moduleData$sub_locations$location_id == loc_id,
          ]
          updateSelectizeInput(
            session,
            "sub_location",
            choices = named_choices(
              available$sub_location_id,
              available$sub_location_name
            ),
            selected = intersect(
              input$sub_location,
              as.character(available$sub_location_id)
            )
          )
        }
      },
      ignoreNULL = FALSE
    )

    observeEvent(
      input$share_with,
      {
        if (
          length(input$share_with) > 1 && "public_reader" %in% input$share_with
        ) {
          updateSelectizeInput(
            session,
            "share_with",
            selected = "public_reader"
          )
        }
      },
      ignoreNULL = TRUE
    )

    output$ui <- renderUI({
      req(
        moduleData$locations,
        moduleData$media,
        moduleData$collection_methods,
        moduleData$sample_types,
        moduleData$organizations,
        moduleData$share_groups,
        moduleData$samples,
        moduleData$documents,
        moduleData$document_types,
        moduleData$grades,
        moduleData$approvals,
        moduleData$qualifiers,
        moduleData$observers,
        moduleData$result_share_groups,
        moduleData$parameters,
        moduleData$result_types,
        moduleData$sample_fractions,
        moduleData$result_conditions,
        moduleData$result_value_types,
        moduleData$reporting_bases,
        moduleData$protocols_methods,
        moduleData$laboratories,
        moduleData$matrix_states
      )

      multi_field_ui <- function(field, ui) {
        conditionalPanel(
          condition = sprintf(
            "!input.multi_edit || (input.multi_fields || []).indexOf('%s') >= 0",
            field
          ),
          ns = ns,
          ui
        )
      }
      single_only_ui <- function(ui) {
        conditionalPanel(condition = "!input.multi_edit", ns = ns, ui)
      }

      tagList(
        actionButton(
          ns("reload_module"),
          "Reload module data",
          icon = icon("refresh")
        ),
        accordion(
          id = ns("accordion1"),
          open = "sample_table_panel",
          accordion_panel(
            title = "Select samples to modify",
            value = "sample_table_panel",
            checkboxInput(
              ns("multi_edit"),
              "Enable multi-sample edit",
              value = FALSE
            ) |>
              tooltip(
                "Allows selection of multiple samples to update fields simultaneously."
              ),
            checkboxInput(
              ns("show_sample_details"),
              "Show additional sample details",
              value = FALSE
            ) |>
              tooltip(
                "Adds contributor, sample and purge volumes, qualifiers, and sampler names to the sample list."
              ),
            DT::DTOutput(ns("sample_table"))
          )
        ),
        conditionalPanel(
          condition = "input.multi_edit",
          ns = ns,
          accordion(
            id = ns("accordion2"),
            open = "multi_edit_fields_panel",
            accordion_panel(
              title = "Multi-sample edit options",
              value = "multi_edit_fields_panel",
              tags$div(
                class = "alert alert-warning",
                "Only selected fields will be shown and updated for all chosen samples. Location, sub-location, elevation/depth, sample datetime, target datetime, and import source ID remain single-sample edits."
              ),
              checkboxGroupInput(
                ns("multi_fields"),
                "Fields to update across all selected samples",
                choices = multi_edit_field_choices,
                selected = character(0),
                inline = TRUE,
                width = "100%"
              )
            )
          )
        ),
        accordion(
          id = ns("accordion3"),
          open = "sample_metadata_panel",
          accordion_panel(
            title = "Sample metadata",
            value = "sample_metadata_panel",
            fluidRow(
              single_only_ui(
                column(
                  6,
                  selectizeInput(
                    ns("location"),
                    "Location",
                    choices = named_choices(
                      moduleData$locations$location_id,
                      moduleData$locations$name
                    ),
                    multiple = TRUE,
                    options = list(
                      maxItems = 1,
                      placeholder = "Select a location"
                    ),
                    width = "100%"
                  )
                )
              ),
              single_only_ui(
                column(
                  6,
                  selectizeInput(
                    ns("sub_location"),
                    "Sub-location",
                    choices = named_choices(
                      moduleData$sub_locations$sub_location_id,
                      moduleData$sub_locations$sub_location_name
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              single_only_ui(
                column(
                  6,
                  selectizeInput(
                    ns("media"),
                    "Media",
                    choices = named_choices(
                      moduleData$media$media_id,
                      moduleData$media$media_type
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Select media"),
                    width = "100%"
                  )
                )
              ),
              single_only_ui(
                column(
                  3,
                  numericInput(
                    ns("depth_height_m"),
                    "Sample depth/height (m)",
                    value = NA,
                    width = "100%"
                  ),
                  helpText(
                    "Positive above the ground or water surface, negative below it."
                  )
                )
              ),
              multi_field_ui(
                "no_source_update",
                column(
                  3,
                  checkboxInput(
                    ns("no_source_update"),
                    "Lock sample from updates by automatic import processes",
                    value = FALSE
                  )
                )
              )
            ),
            fluidRow(
              single_only_ui(
                column(
                  3,
                  selectizeInput(
                    ns("timezone"),
                    "Input timezone",
                    choices = input_timezone_choices(),
                    selected = default_input_timezone(),
                    multiple = FALSE,
                    width = "100%"
                  )
                )
              ),
              single_only_ui(
                column(
                  4,
                  shinyWidgets::airDatepickerInput(
                    ns("datetime"),
                    "Sample datetime",
                    value = NULL,
                    range = FALSE,
                    multiple = FALSE,
                    timepicker = TRUE,
                    update_on = "change",
                    tz = air_datetime_widget_timezone(default_input_timezone()),
                    timepickerOpts = shinyWidgets::timepickerOptions(
                      minutesStep = 15,
                      timeFormat = "HH:mm"
                    )
                  )
                )
              ),
              single_only_ui(
                column(
                  5,
                  shinyWidgets::airDatepickerInput(
                    ns("target_datetime"),
                    "Target datetime (optional)",
                    value = NULL,
                    range = FALSE,
                    multiple = FALSE,
                    timepicker = TRUE,
                    update_on = "change",
                    tz = air_datetime_widget_timezone(default_input_timezone()),
                    timepickerOpts = shinyWidgets::timepickerOptions(
                      minutesStep = 15,
                      timeFormat = "HH:mm"
                    )
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "collection_method_id",
                column(
                  6,
                  selectizeInput(
                    ns("collection_method_id"),
                    "Collection method",
                    choices = named_choices(
                      moduleData$collection_methods$collection_method_id,
                      moduleData$collection_methods$collection_method
                    ),
                    multiple = TRUE,
                    options = list(
                      maxItems = 1,
                      placeholder = "Select collection method"
                    ),
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "sample_type_id",
                column(
                  6,
                  selectizeInput(
                    ns("sample_type_id"),
                    "Sample type",
                    choices = named_choices(
                      moduleData$sample_types$sample_type_id,
                      moduleData$sample_types$sample_type
                    ),
                    multiple = TRUE,
                    options = list(
                      maxItems = 1,
                      placeholder = "Select sample type"
                    ),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              single_only_ui(
                column(
                  12,
                  selectizeInput(
                    ns("sample_groups"),
                    "Sample groups",
                    choices = named_choices(
                      moduleData$sample_groups$sample_group_id,
                      paste0(
                        moduleData$sample_groups$group_type,
                        ": ",
                        ifelse(
                          is.na(moduleData$sample_groups$group_code),
                          moduleData$sample_groups$group_name,
                          moduleData$sample_groups$group_code
                        )
                      )
                    ),
                    multiple = TRUE,
                    options = list(
                      placeholder = "Optional for regular samples"
                    ),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "documents",
                column(
                  12,
                  selectizeInput(
                    ns("documents"),
                    "Associated documents",
                    choices = named_choices(
                      moduleData$documents$document_id,
                      paste0(
                        moduleData$documents$name,
                        " (",
                        moduleData$documents$document_id,
                        ")"
                      )
                    ),
                    multiple = TRUE,
                    options = list(placeholder = "Optional"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              single_only_ui(
                column(
                  5,
                  fileInput(
                    ns("new_documents"),
                    "Upload and link documents",
                    multiple = TRUE
                  ),
                  helpText(
                    "HEIC/HEIF files are converted to JPEG when this server supports conversion."
                  )
                )
              ),
              single_only_ui(
                column(
                  4,
                  selectizeInput(
                    ns("new_document_type"),
                    "Uploaded document type",
                    choices = named_choices(
                      moduleData$document_types$document_type_en,
                      moduleData$document_types$document_type_en
                    ),
                    selected = if (!nrow(moduleData$document_types)) {
                      character(0)
                    } else if (
                      "report" %in% moduleData$document_types$document_type_en
                    ) {
                      "report"
                    } else {
                      moduleData$document_types$document_type_en[[1]]
                    },
                    multiple = FALSE,
                    width = "100%"
                  )
                )
              ),
              single_only_ui(
                column(
                  3,
                  br(),
                  actionButton(
                    ns("add_documents"),
                    "Upload/link"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "sample_volume_ml",
                column(
                  3,
                  numericInput(
                    ns("sample_volume_ml"),
                    "Sample volume (mL)",
                    value = NA,
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "purge_volume_l",
                column(
                  3,
                  numericInput(
                    ns("purge_volume_l"),
                    "Purge volume (L)",
                    value = NA,
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "purge_time_min",
                column(
                  3,
                  numericInput(
                    ns("purge_time_min"),
                    "Purge time (min)",
                    value = NA,
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "flow_rate_l_min",
                column(
                  3,
                  numericInput(
                    ns("flow_rate_l_min"),
                    "Flow rate (L/min)",
                    value = NA,
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "wave_height_m",
                column(
                  4,
                  numericInput(
                    ns("wave_height_m"),
                    "Wave height (m)",
                    value = NA,
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "grade_type_id",
                column(
                  4,
                  selectizeInput(
                    ns("grade_type_id"),
                    "Sample grade",
                    choices = named_choices(
                      moduleData$grades$grade_type_id,
                      moduleData$grades$grade_type_description
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "approval_type_id",
                column(
                  4,
                  selectizeInput(
                    ns("approval_type_id"),
                    "Sample approval",
                    choices = named_choices(
                      moduleData$approvals$approval_type_id,
                      moduleData$approvals$approval_type_description
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "sample_qualifier_ids",
                column(
                  6,
                  selectizeInput(
                    ns("sample_qualifier_ids"),
                    "Sample qualifiers",
                    choices = named_choices(
                      moduleData$qualifiers$qualifier_type_id,
                      moduleData$qualifiers$qualifier_type_description
                    ),
                    multiple = TRUE,
                    options = list(placeholder = "Optional"),
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "owner",
                column(
                  6,
                  selectizeInput(
                    ns("owner"),
                    "Owner",
                    choices = named_choices(
                      moduleData$organizations$organization_id,
                      moduleData$organizations$name
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Select owner"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "sample_observer_ids",
                column(
                  12,
                  selectizeInput(
                    ns("sample_observer_ids"),
                    "Sample observers (samplers)",
                    choices = named_choices(
                      moduleData$observers$observer_id,
                      ifelse(
                        is.na(moduleData$observers$organization) |
                          !nzchar(moduleData$observers$organization),
                        moduleData$observers$observer_name,
                        paste0(
                          moduleData$observers$observer_name,
                          " (",
                          moduleData$observers$organization,
                          ")"
                        )
                      )
                    ),
                    multiple = TRUE,
                    options = list(placeholder = "Optional"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "contributor",
                column(
                  6,
                  selectizeInput(
                    ns("contributor"),
                    "Contributor",
                    choices = named_choices(
                      moduleData$organizations$organization_id,
                      moduleData$organizations$name
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "commissioning_org_id",
                column(
                  6,
                  selectizeInput(
                    ns("commissioning_org_id"),
                    "Commissioning organization",
                    choices = named_choices(
                      moduleData$organizations$organization_id,
                      moduleData$organizations$name
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "sampling_org_id",
                column(
                  6,
                  selectizeInput(
                    ns("sampling_org_id"),
                    "Sampling organization",
                    choices = named_choices(
                      moduleData$organizations$organization_id,
                      moduleData$organizations$name
                    ),
                    multiple = TRUE,
                    options = list(maxItems = 1, placeholder = "Optional"),
                    width = "100%"
                  )
                )
              ),
              multi_field_ui(
                "share_with",
                column(
                  6,
                  selectizeInput(
                    ns("share_with"),
                    "Share with",
                    choices = moduleData$share_groups$role_name,
                    selected = "public_reader",
                    multiple = TRUE,
                    options = list(placeholder = "Select groups to share with")
                  )
                )
              )
            ),
            fluidRow(
              multi_field_ui(
                "source_adapter_function",
                column(
                  6,
                  textInput(
                    ns("source_adapter_function"),
                    "Source adapter function",
                    placeholder = "Optional"
                  )
                )
              ),
              single_only_ui(
                column(
                  6,
                  textInput(
                    ns("external_sample_id"),
                    "External sample ID",
                    placeholder = "Optional"
                  )
                )
              )
            ),
            multi_field_ui(
              "note",
              textAreaInput(
                ns("note"),
                "Notes",
                rows = 3,
                placeholder = "Optional",
                width = "100%"
              )
            ),
            bslib::input_task_button(
              ns("update_sample"),
              label = "Update sample metadata"
            )
          )
        ),
        conditionalPanel(
          condition = "!input.multi_edit",
          ns = ns,
          accordion(
            id = ns("accordion4"),
            open = FALSE,
            accordion_panel(
              title = "Sample results",
              value = "sample_results_panel",
              uiOutput(ns("results_status")),
              fluidRow(
                column(
                  6,
                  actionButton(
                    ns("add_result"),
                    "Add result",
                    icon = icon("plus")
                  )
                ),
                column(
                  6,
                  actionButton(
                    ns("edit_result"),
                    "View/edit selected result",
                    icon = icon("edit")
                  )
                )
              ),
              actionButton(
                ns("view_result_provenance"),
                "Import provenance",
                icon = icon("file-lines")
              ),
              DT::DTOutput(ns("results_table"))
            )
          )
        )
      )
    })

    output$sample_table <- DT::renderDT({
      req(moduleData$samples_display)
      display <- moduleData$samples_display
      display$datetime <- format(
        as.POSIXct(display$datetime, tz = "UTC"),
        "%Y-%m-%d %H:%M"
      )
      display$target_datetime <- format(
        as.POSIXct(display$target_datetime, tz = "UTC"),
        "%Y-%m-%d %H:%M"
      )
      display$share_with <- gsub("[{}]", "", display$share_with)
      # Make several columns 'factors' for better filtering in DT
      factor_cols <- c(
        "location",
        "sub_location",
        "media_type",
        "sample_type",
        "collection_method",
        "owner",
        "contributor"
      )
      for (col in factor_cols) {
        display[[col]] <- as.factor(display[[col]])
      }
      display$share_with <- NULL
      if (!isTRUE(input$show_sample_details)) {
        display <- display[,
          setdiff(
            names(display),
            c(
              "contributor",
              "sample_volume_ml",
              "purge_volume_l",
              "sample_qualifiers",
              "sample_observers"
            )
          ),
          drop = FALSE
        ]
      }
      sample_column_labels <- c(
        sample_id = "Sample ID",
        location = "Location",
        sub_location = "Sub-location",
        media_type = "Medium",
        sample_type = "Sample type",
        collection_method = "Collection method",
        datetime = "Sample date/time (UTC)",
        target_datetime = "Target date/time (UTC)",
        owner = "Owner",
        contributor = "Contributor",
        sample_volume_ml = "Sample volume (mL)",
        purge_volume_l = "Purge volume (L)",
        sample_groups = "Sample groups",
        sample_qualifiers = "Qualifiers",
        sample_observers = "Samplers"
      )
      names(display) <- unname(sample_column_labels[names(display)])
      DT::datatable(
        display,
        selection = if (isTRUE(input$multi_edit)) {
          list(mode = "multiple", selected = NULL, target = "row")
        } else {
          list(mode = "single", selected = NULL, target = "row")
        },
        filter = "top",
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          scrollY = "45vh",
          scrollCollapse = TRUE,
          autoWidth = FALSE,
          columnDefs = list(
            list(className = "dt-nowrap", targets = "_all")
          ),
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

    output$results_status <- renderUI({
      sample_ids <- selected_sample_ids()
      if (isTRUE(input$multi_edit)) {
        return(tags$div(
          class = "alert alert-info",
          "Result editing is available only when one sample is selected."
        ))
      }
      if (length(sample_ids) != 1) {
        return(tags$div(
          class = "alert alert-info",
          "Select one sample to view or edit results."
        ))
      }
      result_count <- if (is.null(moduleData$sample_results)) {
        0L
      } else {
        nrow(moduleData$sample_results)
      }
      tags$div(
        class = "alert alert-info",
        sprintf(
          "Sample %s has %d result%s.",
          sample_ids[[1]],
          result_count,
          if (identical(result_count, 1L)) "" else "s"
        )
      )
    })

    output$results_table <- DT::renderDT({
      results <- moduleData$sample_results
      if (is.null(results) || !nrow(results)) {
        results <- data.frame(
          `Result ID` = integer(),
          Parameter = character(),
          Units = character(),
          Result = numeric(),
          `Result type` = character(),
          `Result condition` = character(),
          `Value type` = character(),
          `Sample fraction` = character(),
          `Reporting basis` = character(),
          `Chemical form / species scope` = character(),
          `Analytical target / material` = character(),
          `Endpoint determination` = character(),
          `Endpoint pH` = numeric(),
          `Additional analysis conditions (JSON)` = character(),
          Matrix = character(),
          Laboratory = character(),
          `Lab report number` = character(),
          `Lab sample number` = character(),
          Grade = character(),
          Approval = character(),
          Aggregation = character(),
          `Component count` = integer(),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        endpoint_labels <- c(
          fixed = "Fixed pH",
          inflection = "Inflection",
          gran = "Gran",
          other = "Other"
        )
        endpoint_determination <- unname(
          endpoint_labels[results$endpoint_mode]
        )
        endpoint_determination[is.na(endpoint_determination)] <- ""
        analysis_conditions <- vapply(
          results$analysis_conditions,
          function(value) {
            if (is.null(value) || is.na(value)) {
              "{}"
            } else {
              AquaCache::normalizeAnalysisConditions(value)
            }
          },
          character(1)
        )
        results <- data.frame(
          `Result ID` = results$result_id,
          `Calculated from result IDs` = results$source_ids,
          Parameter = results$parameter,
          Units = results$units,
          Result = results$result,
          `Result type` = results$result_type_name,
          `Result condition` = results$result_condition_name,
          `Value type` = results$result_value_type_name,
          `Sample fraction` = results$sample_fraction,
          `Reporting basis` = results$reporting_basis,
          `Chemical form / species scope` = results$result_speciation,
          `Analytical target / material` = results$result_target,
          `Endpoint determination` = endpoint_determination,
          `Endpoint pH` = results$endpoint_ph,
          `Additional analysis conditions (JSON)` = analysis_conditions,
          Matrix = results$matrix_state_name,
          Laboratory = results$laboratory_name,
          `Lab report number` = results$lab_report_no,
          `Lab sample number` = results$lab_sample_no,
          Grade = results$result_grade,
          Approval = results$result_approval,
          Aggregation = results$aggregation_type,
          `Component count` = results$component_count,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }
      DT::datatable(
        results,
        selection = list(mode = "single", selected = NULL, target = "row"),
        filter = "top",
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE)
      )
    })

    observeEvent(input$results_table_rows_selected, {
      idx <- input$results_table_rows_selected
      results <- moduleData$sample_results
      if (is.null(results) || !nrow(results) || !length(idx)) {
        selected_result_id(NA_integer_)
        return()
      }
      selected_result_id(results$result_id[idx[[1]]])
    })

    observeEvent(input$add_result, {
      selected_result_id(NA_integer_)
      show_result_modal("add")
    })

    observeEvent(input$view_result_provenance, {
      id <- selected_result_id()
      if (is.na(id)) {
        showNotification("Select a result first.", type = "warning")
        return()
      }
      info <- tryCatch(
        YGwater:::discrete_result_provenance(session$userData$AquaCache, id),
        error = function(e) e
      )
      if (inherits(info, "error") || !nrow(info)) {
        showNotification(
          "The selected result or its provenance is unavailable. Refresh the sample list and try again.",
          type = "error"
        )
        return()
      }
      provenance_result_id(id)
      value <- function(x) {
        if (!length(x) || is.na(x[[1]]) || !nzchar(as.character(x[[1]]))) {
          "Not recorded"
        } else {
          as.character(x[[1]])
        }
      }
      message <- switch(
        info$provenance_state[[1]],
        unrecorded = "No import run is recorded for this result. It may have been entered manually or imported before run provenance was captured. Existing sample source fields and the audit history may provide additional context.",
        restricted = "This result is visible, but its source workbook and import details are not shared with your database role.",
        recorded = "This is the import run that originally inserted this result. Later result edits are recorded in the audit history. The archived workbook contains the original file, including any results omitted from the upload."
      )
      fields <- if (info$provenance_state[[1]] == "recorded") {
        list(
          "Import run" = info$import_run_id,
          "Source" = info$source_name,
          "Workbook format" = info$profile_name,
          "Uploaded by" = info$created_by,
          "Completed at" = info$completed_at,
          "Source file" = info$document_name,
          "Lab report number" = info$lab_report_no,
          "Lab sample number" = info$lab_sample_no
        )
      } else {
        list(
          "Sample source adapter" = info$sample_source_adapter,
          "Sample external identifier" = info$sample_external_id,
          "Lab report number" = info$lab_report_no,
          "Lab sample number" = info$lab_sample_no
        )
      }
      showModal(modalDialog(
        title = paste("Import provenance for result", id),
        size = "l",
        tags$p(message),
        tags$table(
          class = "table table-sm",
          tags$tbody(lapply(names(fields), function(label) {
            tags$tr(tags$th(label), tags$td(value(fields[[label]])))
          }))
        ),
        if (!is.na(info$document_id[[1]])) {
          downloadButton(
            ns("download_import_source"),
            "Download original workbook"
          )
        },
        if (
          info$provenance_state[[1]] == "recorded" &&
            !identical(info$configuration_snapshot[[1]], "{}")
        ) {
          downloadButton(
            ns("download_import_provenance"),
            "Download configuration and upload metadata (JSON)"
          )
        },
        if (
          info$provenance_state[[1]] == "recorded" &&
            identical(info$configuration_snapshot[[1]], "{}")
        ) {
          tags$p("Configuration was not captured for this older import run.")
        },
        footer = modalButton("Close"),
        easyClose = TRUE
      ))
    })

    output$download_import_source <- downloadHandler(
      filename = function() {
        info <- YGwater:::discrete_result_provenance(
          session$userData$AquaCache,
          provenance_result_id()
        )
        if (!nrow(info) || is.na(info$document_id[[1]])) {
          stop("The source workbook is unavailable.")
        }
        name <- basename(info$document_name[[1]])
        if (!nzchar(tools::file_ext(name))) {
          name <- paste0(name, ".", info$document_format[[1]])
        }
        name
      },
      content = function(file) {
        info <- YGwater:::discrete_result_provenance(
          session$userData$AquaCache,
          provenance_result_id()
        )
        if (!nrow(info) || is.na(info$document_id[[1]])) {
          stop("The source workbook is unavailable.")
        }
        document <- DBI::dbGetQuery(
          session$userData$AquaCache,
          "SELECT document FROM files.documents WHERE document_id=$1",
          params = list(info$document_id[[1]])
        )
        if (nrow(document) != 1L) {
          stop("The source workbook is no longer available.")
        }
        writeBin(document$document[[1]], file)
      },
      contentType = "application/octet-stream"
    )

    output$download_import_provenance <- downloadHandler(
      filename = function() {
        paste0("result-", provenance_result_id(), "-import-provenance.json")
      },
      content = function(file) {
        info <- YGwater:::discrete_result_provenance(
          session$userData$AquaCache,
          provenance_result_id()
        )
        if (!nrow(info) || info$provenance_state[[1]] != "recorded") {
          stop("Import provenance is no longer available.")
        }
        # Embed the stored JSON verbatim so empty objects/arrays and exact
        # mapping definitions keep their original JSON types.
        document <- if (is.na(info$document_id[[1]])) {
          "null"
        } else {
          jsonlite::toJSON(
            list(
              document_id = info$document_id[[1]],
              name = info$document_name[[1]],
              format = info$document_format[[1]],
              bytes = info$document_size[[1]],
              file_hash = info$file_hash[[1]]
            ),
            auto_unbox = TRUE,
            na = "null"
          )
        }
        run <- jsonlite::toJSON(
          as.list(info[
            1L,
            c(
              "source_code",
              "profile_code",
              "created_by",
              "started_at",
              "completed_at",
              "source_adapter_function",
              "adapter_version",
              "source_uri",
              "status"
            )
          ]),
          auto_unbox = TRUE,
          na = "null",
          POSIXt = "ISO8601"
        )
        json <- sprintf(
          '{"result_id":%d,"import_run_id":%d,"run":%s,"source_document":%s,"summary":%s,"configuration":%s}',
          info$result_id[[1]],
          info$import_run_id[[1]],
          run,
          document,
          info$summary[[1]],
          info$configuration_snapshot[[1]]
        )
        writeLines(jsonlite::prettify(json), file, useBytes = TRUE)
      },
      contentType = "application/json"
    )

    observeEvent(input$edit_result, {
      show_result_modal("edit")
    })

    observeEvent(input$save_composite_result_metadata, {
      row <- selected_result_row()
      if (
        is.null(row) ||
          is.na(row$aggregation_type) ||
          !nzchar(row$aggregation_type)
      ) {
        showNotification("Select a composite result.", type = "error")
        return()
      }
      metadata <- collect_result_metadata_inputs()
      tryCatch(
        {
          updated <- DBI::dbExecute(
            session$userData$AquaCache,
            "UPDATE discrete.results r
             SET lab_report_no = $1,
                 lab_sample_no = $2,
                 grade_type_id = $3,
                 approval_type_id = $4
             WHERE r.result_id = $5
               AND EXISTS (
                 SELECT 1
                 FROM discrete.result_aggregations ra
                 WHERE ra.result_id = r.result_id
               )",
            params = list(
              metadata$lab_report_no,
              metadata$lab_sample_no,
              metadata$grade_type_id,
              metadata$approval_type_id,
              row$result_id
            )
          )
          if (updated != 1L) {
            stop(
              "The composite result metadata was not updated.",
              call. = FALSE
            )
          }
          load_sample_results(row$sample_id)
          selected_result_id(row$result_id)
          removeModal()
          showNotification(
            "Result metadata updated successfully.",
            type = "message"
          )
        },
        error = function(e) {
          showNotification(
            paste("Failed to update result metadata:", e$message),
            type = "error"
          )
        }
      )
    })

    observeEvent(input$save_result, {
      sample_ids <- selected_sample_ids()
      if (length(sample_ids) != 1 || isTRUE(input$multi_edit)) {
        showNotification(
          "Select one sample before saving a result.",
          type = "error"
        )
        return()
      }

      if (identical(result_edit_mode(), "edit")) {
        selected <- selected_result_row()
        req(!identical(selected$result_type_name, "aquacache"))
        if (
          !is.null(selected) &&
            !is.na(selected$aggregation_type) &&
            nzchar(selected$aggregation_type)
        ) {
          showNotification(
            "Composite results must be changed through their aggregation and component records.",
            type = "error"
          )
          return()
        }
      }

      form <- tryCatch(
        collect_result_inputs(sample_ids[[1]]),
        error = function(e) e
      )
      if (inherits(form, "error")) {
        showNotification(conditionMessage(form), type = "error")
        return()
      }
      if (is.na(form$parameter_id)) {
        showNotification("Parameter is required.", type = "error")
        return()
      }
      if (is.na(form$result_type_id)) {
        showNotification("Result type is required.", type = "error")
        return()
      }
      if (is.na(form$matrix_state_id)) {
        showNotification("Matrix state is required.", type = "error")
        return()
      }
      if (
        !(form$matrix_state_id %in%
          supported_matrix_state_ids(form$parameter_id))
      ) {
        showNotification(
          "The selected matrix state does not have units configured for this parameter.",
          type = "error"
        )
        return()
      }
      if (
        identical(form$result_entry_type, "exact") &&
          is.na(form$result)
      ) {
        showNotification(
          "Result is required for an exact result.",
          type = "error"
        )
        return()
      }
      if (
        identical(form$result_entry_type, "conditional") &&
          is.na(form$result_condition_id)
      ) {
        showNotification(
          "Result condition is required for a conditional result.",
          type = "error"
        )
        return()
      }
      chemistry_fields <- c(
        "parameter_id",
        "matrix_state_id",
        "sample_fraction_id",
        "reporting_basis_id",
        "result_speciation_id",
        "result_target_id",
        "endpoint_mode",
        "endpoint_ph",
        "analysis_conditions",
        "protocol_method_id"
      )
      existing <- moduleData$sample_results[
        moduleData$sample_results$result_id == selected_result_id(),
        ,
        drop = FALSE
      ]
      unchanged <- identical(result_edit_mode(), "edit") &&
        nrow(existing) == 1L &&
        all(vapply(
          chemistry_fields,
          function(field) {
            if (field == "analysis_conditions") {
              return(identical(
                AquaCache::normalizeAnalysisConditions(existing[[field]][[1]]),
                form[[field]]
              ))
            }
            identical(
              as.character(existing[[field]][[1]]),
              as.character(form[[field]])
            )
          },
          logical(1)
        ))
      if (!unchanged) {
        messages <- AquaCache::validateResultChemistry(
          NULL,
          as.data.frame(form[chemistry_fields]),
          parameters = moduleData$parameters,
          error = FALSE,
          matrix_states = moduleData$matrix_states
        )
        if (any(nzchar(messages))) {
          showNotification(paste(messages, collapse = "; "), type = "error")
          return()
        }
      }

      params <- list(
        form$result_type_id,
        form$parameter_id,
        form$sample_fraction_id,
        form$result,
        form$result_condition_id,
        form$result_condition_value,
        form$result_value_type_id,
        form$reporting_basis_id,
        form$protocol_method_id,
        form$lab_id,
        form$analysis_datetime,
        form$lab_report_no,
        form$lab_sample_no,
        form$grade_type_id,
        form$approval_type_id,
        form$share_with,
        form$no_source_update,
        form$private_expiry,
        form$matrix_state_id,
        form$note
      )

      mode <- result_edit_mode()
      if (identical(mode, "add")) {
        sql <- "
          INSERT INTO discrete.results (
            sample_id,
            result_type_id,
            parameter_id,
            sample_fraction_id,
            result,
            result_condition_id,
            result_condition_value,
            result_value_type_id,
            reporting_basis_id,
            protocol_method_id,
            lab_id,
            analysis_datetime,
            lab_report_no,
            lab_sample_no,
            grade_type_id,
            approval_type_id,
            share_with,
            no_source_update,
            private_expiry,
            matrix_state_id,
            note, result_speciation_id, result_target_id, endpoint_mode, endpoint_ph, analysis_conditions
          ) VALUES (
            $21,
            $1,
            $2,
            $3,
            $4,
            $5,
            $6,
            $7,
            $8,
            $9,
            $10,
            $11,
            $12,
            $13,
            $14,
            $15,
            $16::text[],
            $17,
            $18,
            $19,
            $20, $22, $23, $24, $25, $26::jsonb
          ) RETURNING result_id;
        "
        params <- c(
          params,
          list(form$sample_id),
          form[c(
            "result_speciation_id",
            "result_target_id",
            "endpoint_mode",
            "endpoint_ph",
            "analysis_conditions"
          )]
        )
      } else {
        result_id <- selected_result_id()
        if (is.na(result_id)) {
          showNotification("Select one result to edit.", type = "error")
          return()
        }
        sql <- "
          UPDATE discrete.results
          SET
            result_type_id = $1,
            parameter_id = $2,
            sample_fraction_id = $3,
            result = $4,
            result_condition_id = $5,
            result_condition_value = $6,
            result_value_type_id = $7,
            reporting_basis_id = $8,
            protocol_method_id = $9,
            lab_id = $10,
            analysis_datetime = $11,
            lab_report_no = $12,
            lab_sample_no = $13,
            grade_type_id = $14,
            approval_type_id = $15,
            share_with = $16::text[],
            no_source_update = $17,
            private_expiry = $18,
            matrix_state_id = $19,
            note = $20, result_speciation_id = $23, result_target_id = $24,
            endpoint_mode = $25, endpoint_ph = $26, analysis_conditions = $27::jsonb
          WHERE result_id = $21
            AND sample_id = $22;
        "
        params <- c(
          params,
          list(result_id, form$sample_id),
          form[c(
            "result_speciation_id",
            "result_target_id",
            "endpoint_mode",
            "endpoint_ph",
            "analysis_conditions"
          )]
        )
      }

      tryCatch(
        {
          res <- if (identical(mode, "add")) {
            DBI::dbGetQuery(
              session$userData$AquaCache,
              sql,
              params = params
            )
          } else {
            updated <- DBI::dbExecute(
              session$userData$AquaCache,
              sql,
              params = params
            )
            if (updated != 1L) {
              stop("The selected result was not updated.", call. = FALSE)
            }
            updated
          }
          load_sample_results(form$sample_id)
          if (identical(mode, "add") && nrow(res)) {
            selected_result_id(res$result_id[[1]])
          }
          removeModal()
          showNotification(
            if (identical(mode, "add")) {
              "Result added successfully."
            } else {
              "Result updated successfully."
            },
            type = "message"
          )
        },
        error = function(e) {
          showNotification(
            paste("Failed to save result:", e$message),
            type = "error"
          )
        }
      )
    })

    observeEvent(input$sample_table_rows_selected, {
      idx <- input$sample_table_rows_selected
      multi_enabled <- isTRUE(input$multi_edit)
      if (!multi_enabled && length(idx) > 1) {
        idx <- idx[1]
        DT::dataTableProxy("sample_table") |> DT::selectRows(idx)
      }
      if (!length(idx)) {
        selected_sample_ids(integer())
        selected_result_id(NA_integer_)
        moduleData$sample_results <- data.frame()
        reset_form()
        return()
      }
      ids <- moduleData$samples_display$sample_id[idx]
      selected_sample_ids(ids)
      if (!multi_enabled && length(ids) == 1) {
        update_form_from_sample(ids)
        load_sample_results(ids)
      } else {
        selected_result_id(NA_integer_)
        moduleData$sample_results <- data.frame()
      }
    })

    observeEvent(input$multi_edit, {
      if (!isTRUE(input$multi_edit)) {
        ids <- selected_sample_ids()
        if (length(ids) > 1) {
          ids <- ids[1]
          selected_sample_ids(ids)
          row_idx <- match(ids, moduleData$samples_display$sample_id)
          DT::dataTableProxy("sample_table") |> DT::selectRows(row_idx)
          update_form_from_sample(ids)
          load_sample_results(ids)
        } else if (length(ids) == 1) {
          update_form_from_sample(ids)
          load_sample_results(ids)
        }
        if (!is.null(input$multi_fields)) {
          updateCheckboxGroupInput(
            session,
            "multi_fields",
            selected = character(0)
          )
        }
      } else {
        selected_result_id(NA_integer_)
        moduleData$sample_results <- data.frame()
      }
    })

    observeEvent(input$add_documents, {
      sample_ids <- selected_sample_ids()
      if (isTRUE(input$multi_edit) || length(sample_ids) != 1L) {
        showNotification(
          "Select one sample before uploading documents.",
          type = "error"
        )
        return()
      }
      if (is.null(input$new_documents) || !nrow(input$new_documents)) {
        showNotification(
          "Choose at least one document to upload.",
          type = "error"
        )
        return()
      }

      sample_id <- as.integer(sample_ids[[1]])
      details <- moduleData$samples[
        moduleData$samples$sample_id == sample_id,
        ,
        drop = FALSE
      ]
      share_with <- if (nrow(details)) {
        array_to_text(details$share_with)
      } else {
        character()
      }
      if (!length(share_with)) {
        share_with <- "public_reader"
      }

      con <- session$userData$AquaCache
      active <- FALSE
      tryCatch(
        {
          DBI::dbExecute(con, "BEGIN")
          active <- TRUE

          existing_ids <- normalize_document_ids(input$documents)
          uploaded_ids <- integer()
          for (ii in seq_len(nrow(input$new_documents))) {
            uploaded_ids <- c(
              uploaded_ids,
              insert_or_find_document(
                con,
                list(
                  name = input$new_documents$name[ii],
                  datapath = input$new_documents$datapath[ii]
                ),
                sample_id,
                share_with
              )
            )
          }

          selected_ids <- unique(c(existing_ids, uploaded_ids))
          YGwater:::lock_sample_documents(
            con,
            union(linked_document_ids(con, sample_id), selected_ids)
          )
          edit_samples_sync_document_links(con, sample_id, selected_ids)
          YGwater:::sync_sample_document_visibility(con, sample_ids = sample_id)

          DBI::dbExecute(con, "COMMIT")
          active <- FALSE

          getModuleData()
          updateSelectizeInput(
            session,
            "documents",
            choices = named_choices(
              moduleData$documents$document_id,
              paste0(
                moduleData$documents$name,
                " (",
                moduleData$documents$document_id,
                ")"
              )
            ),
            selected = as.character(selected_ids)
          )
          showNotification(
            sprintf(
              "Linked %d uploaded document(s) to sample %s.",
              length(unique(uploaded_ids)),
              sample_id
            ),
            type = "message"
          )
        },
        error = function(e) {
          if (isTRUE(active)) {
            try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
          }
          showNotification(
            paste("Failed to upload/link document:", e$message),
            type = "error"
          )
        }
      )
    })

    perform_sample_update <- function(
      sample_ids,
      form,
      multi_mode,
      update_documents = FALSE,
      selected_fields = NULL
    ) {
      if (!length(sample_ids)) {
        showNotification(
          "Select at least one sample from the table to modify.",
          type = "error"
        )
        return()
      }
      if (multi_mode) {
        if (is.null(selected_fields)) {
          selected_fields <- intersect(
            input$multi_fields,
            names(multi_editable_fields)
          )
        }
        if (!length(selected_fields)) {
          showNotification(
            "Choose at least one field to update in multi-sample mode.",
            type = "error"
          )
          return()
        }

        params <- list()
        set_clauses <- character()
        validation_errors <- character()
        for (field in selected_fields) {
          spec <- multi_editable_fields[[field]]
          value <- form[[field]]
          if (!is.null(spec$association)) {
            next
          }
          if (
            field %in%
              c("collection_method_id", "sample_type_id", "owner") &&
              is.na(value)
          ) {
            validation_errors <- c(
              validation_errors,
              sprintf("%s must be specified.", spec$label)
            )
          }
          params[[length(params) + 1]] <- value
          placeholder <- paste0("$", length(params))
          cast <- if (!is.null(spec$cast)) spec$cast else ""
          set_clauses <- c(
            set_clauses,
            sprintf("%s = %s%s", spec$column, placeholder, cast)
          )
        }

        if (length(validation_errors)) {
          showNotification(
            paste(validation_errors, collapse = " "),
            type = "error"
          )
          return()
        }

        association_fields <- selected_fields[
          vapply(
            multi_editable_fields[selected_fields],
            function(spec) !is.null(spec$association),
            logical(1)
          )
        ]
        if (!length(set_clauses) && !length(association_fields)) {
          showNotification("No fields selected for update.", type = "error")
          return()
        }

        update_sql <- if (length(set_clauses)) {
          set_sql <- paste(set_clauses, collapse = ",\n          ")
          sprintf(
            "UPDATE discrete.samples\n        SET\n          %s\n        WHERE sample_id = $%d;",
            set_sql,
            length(params) + 1
          )
        } else {
          NULL
        }

        con <- session$userData$AquaCache
        update_error <- tryCatch(
          {
            DBI::dbWithTransaction(con, {
              # Capture links before changing visibility; the new sharing may
              # make a sample unreadable to this database role.
              document_ids <- if (isTRUE(update_documents)) {
                linked_document_ids(con, sample_ids)
              } else {
                integer()
              }
              YGwater:::lock_sample_documents(con, document_ids)
              for (id in sample_ids) {
                tryCatch(
                  {
                    if (!is.null(update_sql)) {
                      updated <- DBI::dbExecute(
                        con,
                        update_sql,
                        params = c(params, list(id))
                      )
                      if (updated != 1L) {
                        stop(
                          "The selected sample is no longer available.",
                          call. = FALSE
                        )
                      }
                    }
                    if ("sample_qualifier_ids" %in% association_fields) {
                      sync_sample_qualifier_links(
                        con,
                        id,
                        form$sample_qualifier_ids
                      )
                    }
                    if ("sample_observer_ids" %in% association_fields) {
                      sync_sample_observer_links(
                        con,
                        id,
                        form$sample_observer_ids
                      )
                    }
                  },
                  error = function(e) {
                    stop(sprintf("Sample %s: %s", id, e$message), call. = FALSE)
                  }
                )
              }
              if (
                isTRUE(update_documents) &&
                  "share_with" %in% selected_fields
              ) {
                YGwater:::sync_sample_document_visibility(
                  con,
                  document_ids = document_ids
                )
              }
            })
            NULL
          },
          error = conditionMessage
        )

        if (!is.null(update_error)) {
          showNotification(
            paste("No samples were updated:", update_error),
            type = "error"
          )
          return()
        }

        getModuleData()
        selected_rows <- which(
          moduleData$samples_display$sample_id %in% sample_ids
        )
        proxy <- DT::dataTableProxy("sample_table")
        if (length(selected_rows)) {
          proxy |> DT::selectRows(selected_rows)
        } else {
          proxy |> DT::selectRows(NULL)
        }
        showNotification(
          sprintf("Updated %d samples successfully.", length(sample_ids)),
          type = "message"
        )
      } else {
        sample_id <- sample_ids[[1]]
        previous_documents <- current_sample_document_ids(sample_id)
        selected_type <- moduleData$sample_types[
          moduleData$sample_types$sample_type_id == form$sample_type_id,
          ,
          drop = FALSE
        ]
        if (!nrow(selected_type)) {
          showNotification("Select a valid sample type.", type = "error")
          return()
        }
        if (
          isTRUE(selected_type$requires_location[[1]]) &&
            is.na(form$location_id)
        ) {
          showNotification(
            "Location is required for the selected sample type.",
            type = "error"
          )
          return()
        }
        if (is.na(form$location_id) && !is.na(form$sub_location_id)) {
          showNotification(
            "A sub-location cannot be set without a location.",
            type = "error"
          )
          return()
        }
        requires_group <- is.na(form$location_id) ||
          isTRUE(selected_type$requires_sample_group[[1]])
        if (requires_group && !length(form$sample_group_ids)) {
          showNotification(
            "The selected sample type requires at least one sample group.",
            type = "error"
          )
          return()
        }
        if (
          any(
            !form$sample_group_ids %in% moduleData$sample_groups$sample_group_id
          )
        ) {
          showNotification("Select valid sample groups.", type = "error")
          return()
        }
        if (is.na(form$media_id)) {
          showNotification("Media is required.", type = "error")
          return()
        }
        if (is.na(form$collection_method_id)) {
          showNotification("Collection method is required.", type = "error")
          return()
        }
        if (is.na(form$sample_type_id)) {
          showNotification("Sample type is required.", type = "error")
          return()
        }
        if (is.na(form$owner)) {
          showNotification("Owner is required.", type = "error")
          return()
        }
        if (is.na(form$datetime)) {
          showNotification(
            "Sample datetime is required.",
            type = "error"
          )
          return()
        }

        update_sql <- "
        UPDATE discrete.samples
        SET
          location_id = $1,
          sub_location_id = $2,
          media_id = $3,
          depth_height_m = $4,
          datetime = $5,
          target_datetime = $6,
          collection_method_id = $7,
          sample_type_id = $8,
          sample_volume_ml = $9,
          purge_volume_l = $10,
          purge_time_min = $11,
          flow_rate_l_min = $12,
          wave_height_m = $13,
          grade_type_id = $14,
          approval_type_id = $15,
          owner = $16,
          contributor = $17,
          commissioning_org_id = $18,
          sampling_org_id = $19,
          share_with = $20::text[],
          source_adapter_function = $21,
          no_source_update = $22,
          note = $23,
          external_sample_id = $24
        WHERE sample_id = $25;
      "

        params <- list(
          form$location_id,
          form$sub_location_id,
          form$media_id,
          form$depth_height_m,
          form$datetime,
          form$target_datetime,
          form$collection_method_id,
          form$sample_type_id,
          form$sample_volume_ml,
          form$purge_volume_l,
          form$purge_time_min,
          form$flow_rate_l_min,
          form$wave_height_m,
          form$grade_type_id,
          form$approval_type_id,
          form$owner,
          form$contributor,
          form$commissioning_org_id,
          form$sampling_org_id,
          form$share_with,
          form$source_adapter_function,
          form$no_source_update,
          form$note,
          form$external_sample_id,
          sample_id
        )

        tryCatch(
          {
            con <- session$userData$AquaCache
            DBI::dbWithTransaction(con, {
              current_documents <- linked_document_ids(con, sample_id)
              changed_documents <- edit_samples_link_changes(
                current_documents,
                form$document_ids
              )
              YGwater:::lock_sample_documents(
                con,
                if (isTRUE(update_documents)) {
                  union(current_documents, form$document_ids)
                } else {
                  c(changed_documents$remove, changed_documents$add)
                }
              )
              updated <- DBI::dbExecute(con, update_sql, params = params)
              if (updated != 1L) {
                stop("The selected sample was not updated.", call. = FALSE)
              }
              edit_samples_sync_document_links(
                con,
                sample_id,
                form$document_ids
              )
              sync_sample_group_links(con, sample_id, form$sample_group_ids)
              sync_sample_qualifier_links(
                con,
                sample_id,
                form$sample_qualifier_ids
              )
              sync_sample_observer_links(
                con,
                sample_id,
                form$sample_observer_ids
              )
              if (isTRUE(update_documents)) {
                YGwater:::sync_sample_document_visibility(
                  con,
                  document_ids = form$document_ids
                )
              }
            })
            cleanup_messages <- cleanup_removed_documents(
              session$userData$AquaCache,
              setdiff(previous_documents, form$document_ids)
            )
            getModuleData()
            showNotification("Sample updated successfully.", type = "message")
            show_document_cleanup_messages(cleanup_messages)
          },
          error = function(e) {
            showNotification(
              paste("Failed to update sample:", e$message),
              type = "error"
            )
          }
        )
      }
    }

    observeEvent(input$update_sample, {
      sample_ids <- selected_sample_ids()
      form <- collect_sample_inputs()
      multi_mode <- isTRUE(input$multi_edit)
      con <- session$userData$AquaCache
      visibility_changed <- FALSE
      has_documents <- FALSE

      if (multi_mode) {
        selected_fields <- intersect(
          input$multi_fields,
          names(multi_editable_fields)
        )
        if ("share_with" %in% selected_fields && length(sample_ids)) {
          placeholders <- paste0("$", seq_along(sample_ids), collapse = ", ")
          current <- DBI::dbGetQuery(
            con,
            paste0(
              "SELECT sample_id, share_with
               FROM discrete.samples
               WHERE sample_id IN (",
              placeholders,
              ")"
            ),
            params = as.list(as.integer(sample_ids))
          )
          desired <- normalize_share_values(form$share_with)
          visibility_changed <- any(vapply(
            seq_len(nrow(current)),
            function(i) {
              !identical(
                normalize_share_values(current$share_with[[i]]),
                desired
              )
            },
            logical(1)
          ))
          has_documents <- length(linked_document_ids(con, sample_ids)) > 0L
        }
      } else if (length(sample_ids)) {
        sample_id <- as.integer(sample_ids[[1]])
        current <- DBI::dbGetQuery(
          con,
          "SELECT share_with FROM discrete.samples WHERE sample_id = $1",
          params = list(sample_id)
        )
        visibility_changed <- nrow(current) > 0L &&
          !identical(
            normalize_share_values(current$share_with[[1]]),
            normalize_share_values(form$share_with)
          )
        has_documents <- length(form$document_ids) > 0L ||
          length(current_sample_document_ids(sample_id)) > 0L
      }

      if (visibility_changed && has_documents) {
        pending_sample_update(list(
          sample_ids = sample_ids,
          form = form,
          multi_mode = multi_mode,
          selected_fields = if (multi_mode) selected_fields else NULL
        ))
        showModal(modalDialog(
          title = "Update linked document visibility?",
          p(
            "Also update the visibility of documents linked to these samples? ",
            "Yes is recommended. A document linked to multiple samples will ",
            "be restricted to group names shared by every linked sample and its location. ",
            "No keeps its current visibility."
          ),
          footer = tagList(
            actionButton(
              ns("update_document_visibility_yes"),
              "Yes, update documents",
              class = "btn-primary"
            ),
            actionButton(
              ns("update_document_visibility_no"),
              "No, keep document visibility",
              class = "btn-secondary"
            ),
            actionButton(
              ns("cancel_sample_visibility_update"),
              "Cancel",
              class = "btn-default"
            )
          ),
          easyClose = FALSE
        ))
        return()
      }

      perform_sample_update(sample_ids, form, multi_mode)
    })

    observeEvent(input$update_document_visibility_yes, {
      pending <- pending_sample_update()
      if (is.null(pending)) {
        return()
      }
      removeModal()
      pending_sample_update(NULL)
      perform_sample_update(
        pending$sample_ids,
        pending$form,
        pending$multi_mode,
        update_documents = TRUE,
        selected_fields = pending$selected_fields
      )
    })

    observeEvent(input$update_document_visibility_no, {
      pending <- pending_sample_update()
      if (is.null(pending)) {
        return()
      }
      removeModal()
      pending_sample_update(NULL)
      perform_sample_update(
        pending$sample_ids,
        pending$form,
        pending$multi_mode,
        selected_fields = pending$selected_fields
      )
    })

    observeEvent(input$cancel_sample_visibility_update, {
      pending_sample_update(NULL)
      removeModal()
    })
  })
}
