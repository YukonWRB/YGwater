YGwater_globals <- function(
  dbName,
  dbHost,
  dbPort,
  dbUser,
  dbPass,
  network_check,
  accessPaths,
  logout_timer_min,
  analytics,
  public,
  brand,
  test_exists
) {
  library(shiny)
  library(shinyjs)
  library(bslib)

  # Use a user-writable cache directory for sass
  cache_dir <- tools::R_user_dir("YGwater", "cache")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  options(sass.cache = cache_dir, bslib.sass.cache = cache_dir)

  # Initialize a shared cache environment available to all sessions
  if (!exists("app_cache", envir = .GlobalEnv)) {
    assign("app_cache", new.env(parent = emptyenv()), envir = .GlobalEnv)
  }

  # Load the cache functions (in a file so they can be used across a few modules)
  source(system.file(
    "apps/aqualink/modules/cache_functions.R",
    package = "YGwater"
  ))

  g_drive <- FALSE
  if (!isFALSE(network_check)) {
    network_check <- dir.exists(network_check)
    # YG specific code here
    if (!public) {
      # confirm G drive access for FOD reports
      g_drive <- dir.exists(
        Sys.getenv("HYDROMET_REPORTS_DIR", unset = NA_character_)
      )
    }
    if (g_drive) {
      # FOD module (only visible internally)
      source(system.file(
        "apps/aqualink/modules/client/FOD/FOD_main.R",
        package = "YGwater"
      ))
    }
  }

  # General purpose files
  source(system.file(
    "apps/aqualink/modules/modulePrivilegeRequirements.R",
    package = "YGwater"
  ))

  # 'client' side modules #####

  # Plot modules
  source(system.file(
    "apps/aqualink/modules/client/plot/discretePlot.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/plot/continuousPlotAdaptive.R",
    package = "YGwater"
  ))

  # Map modules
  source(system.file(
    "apps/aqualink/modules/client/map/paramsMap.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/map/locationsMap.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/map/snowBulletinMap.R",
    package = "YGwater"
  ))

  # Water well registry map
  source(system.file(
    "apps/aqualink/modules/client/WWR/registry_front_end.R",
    package = "YGwater"
  ))

  # Image and document modules
  source(system.file(
    "apps/aqualink/modules/client/images/image_table_view.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/images/image_map_view.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/images/image_timeseries_view.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/documents/document_table_view.R",
    package = "YGwater"
  ))

  # Data modules
  source(system.file(
    "apps/aqualink/modules/client/data/continuousData.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/data/discreteData.R",
    package = "YGwater"
  ))

  # Info modules
  source(system.file(
    "apps/aqualink/modules/client/info/home.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/info/news.R",
    package = "YGwater"
  ))
  source(system.file(
    "apps/aqualink/modules/client/info/about.R",
    package = "YGwater"
  ))

  # Non-public client-side modules
  if (!public) {
    source(system.file(
      "apps/aqualink/modules/savedInputSets.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/WQReportSavedSets.R",
      package = "YGwater"
    ))
    # Report modules
    if (network_check) {
      source(system.file(
        "apps/aqualink/modules/client/reports/snowBulletin.R",
        package = "YGwater"
      ))
    }
    source(system.file(
      "apps/aqualink/modules/client/reports/WQReport.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/snowInfo.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/waterInfo.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/waterTemp.R",
      package = "YGwater"
    ))

    # Dashboard modules
    source(system.file(
      "apps/aqualink/modules/client/reports/floodDashboard.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/communityFloodDashboard.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/client/reports/reservoirMonitoring.R",
      package = "YGwater"
    ))

    source(system.file(
      "apps/aqualink/modules/client/reports/basinDashboard.R",
      package = "YGwater"
    ))

    # Map modules
    source(system.file(
      "apps/aqualink/modules/client/map/rasterMap.R",
      package = "YGwater"
    ))
  }

  # 'Admin' side modules #####

  if (!public) {
    # Shared by the location and borehole forms.
    source(system.file(
      "apps/aqualink/modules/admin/elevation_lookup.R",
      package = "YGwater"
    ))

    # database admin modules
    source(system.file(
      "apps/aqualink/modules/admin/locations/locationMetadata.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/locations/addLocation.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/locations/addSubLocation.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/derivedParameters.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/resultCatalogue.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/metadata/manageReferenceTables.R",
      package = "YGwater"
    ))

    source(system.file(
      "apps/aqualink/modules/admin/field/instrumentDeploymentHelpers.R",
      package = "YGwater"
    ))

    # equipment sub-modules
    source(system.file(
      "apps/aqualink/modules/admin/instruments/equipmentCatalogue.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/instruments/calibrate.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/instruments/manageInstruments.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/instruments/manageSensors.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/instruments/instrumentMaintenance.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/instruments/instrumentRecords.R",
      package = "YGwater"
    ))

    # continuous data sub-modules
    source(system.file(
      "apps/aqualink/modules/admin/sourceAdapterArguments.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/addContData.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/imputeMissing.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/continuousDataReview.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/transmissionTimeseriesHelpers.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/addTimeseries.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/findTimeseries.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/addCompoundTimeseries.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/continuousData/syncCont.R",
      package = "YGwater"
    ))

    # discrete data sub-modules
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/chemistry_form.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/discrete_protocols.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/addDiscData.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/benthicWorkbook.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/benthicUpload.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/addBenthicData.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/importSetup.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/editSamples.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/addSampleSeries.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/guideline_lookup.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/addGuidelines.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/discreteData/syncDisc.R",
      package = "YGwater"
    ))

    # Borehole/well modules
    source(system.file(
      "apps/aqualink/modules/admin/boreholes_wells/simplerIndex.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/boreholes_wells/editBoreholesWells.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/boreholes_wells/manageBoreholeDocuments.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/boreholes_wells/manageDuplicateBoreholes.R",
      package = "YGwater"
    ))

    # Field visit modules
    source(system.file(
      "apps/aqualink/modules/admin/field/field_visit.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/field/deploy_recover.R",
      package = "YGwater"
    ))

    # Files/document/image sub-modules
    source(system.file(
      "apps/aqualink/modules/admin/documents/addDocs.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/documents/viewForecasterComments.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/imgupload/addImgs.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/imgupload/addImgSeries.R",
      package = "YGwater"
    ))

    # Admin modules
    source(system.file(
      "apps/aqualink/modules/admin/applicationTasks/databaseStatus.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/applicationTasks/adminLanding.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/applicationTasks/manageNewsContent.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/applicationTasks/manageNotifications.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/applicationTasks/viewFeedback.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/users/manageUsers.R",
      package = "YGwater"
    ))
    source(system.file(
      "apps/aqualink/modules/admin/users/changePassword.R",
      package = "YGwater"
    ))

    # Help modules

    # Set up a temporary directory for storing R documentation files during app runtime
    .rd_dir <<- file.path(tempdir(), "rdocs")
    dir.create(.rd_dir, showWarnings = FALSE, recursive = TRUE)
    shiny::addResourcePath("rdocs", .rd_dir)

    # define some functions for later use
    array_to_text <<- function(value) {
      if (is.null(value) || !length(value) || all(is.na(value))) {
        return(character())
      }
      if (is.list(value)) {
        value <- value[[1]]
      }
      value <- gsub("[{}\"]", "", value)
      out <- trimws(unlist(strsplit(value, ",")))
      out[nzchar(out)]
    }

    share_with_to_array <<- function(groups) {
      if (is.null(groups) || !length(groups) || all(!nzchar(groups))) {
        groups <- "public_reader"
      }
      groups <- gsub('"', '\\"', groups, fixed = TRUE)
      paste0("{", paste(sprintf('"%s"', groups), collapse = ","), "}")
    }

    selections_to_array <<- function(groups) {
      if (is.null(groups) || !length(groups) || all(!nzchar(groups))) {
        return(NULL)
      }
      groups <- gsub('"', '\\"', groups, fixed = TRUE)
      paste0("{", paste(sprintf('"%s"', groups), collapse = ","), "}")
    }

    normalize_lookup_key <<- function(value) {
      if (is.null(value)) {
        return(character(0))
      }
      out <- as.character(value)
      out[is.na(out)] <- ""
      gsub("\\s+", " ", tolower(trimws(out)))
    }

    normalize_selectize_values <<- function(value) {
      if (is.null(value)) {
        return(character(0))
      }
      out <- as.character(value)
      out[is.na(out)] <- ""
      out <- trimws(out)
      out[nzchar(out)]
    }

    match_lookup_id_by_label <<- function(value, ids, labels) {
      value_key <- normalize_lookup_key(value)
      if (!length(value_key) || !nzchar(value_key[[1]])) {
        return(character(0))
      }

      ids_chr <- as.character(ids)
      ids_chr[is.na(ids_chr)] <- ""
      ids_chr <- trimws(ids_chr)
      label_keys <- normalize_lookup_key(labels)
      valid <- nzchar(ids_chr) & nzchar(label_keys)
      if (!any(valid)) {
        return(character(0))
      }

      idx <- match(value_key[[1]], label_keys[valid])
      if (is.na(idx)) {
        return(character(0))
      }

      ids_chr[valid][idx]
    }

    resolve_selectize_lookup_values <<- function(values, ids, labels) {
      submitted <- normalize_selectize_values(values)
      ids_chr <- as.character(ids)
      ids_chr[is.na(ids_chr)] <- ""
      ids_chr <- trimws(ids_chr)

      existing_selection <- character(0)
      new_values <- character(0)
      used_label_match <- FALSE

      if (!length(submitted)) {
        return(list(
          submitted_values = character(0),
          existing_selection = character(0),
          new_values = character(0),
          last_new_value = NULL,
          used_label_match = FALSE
        ))
      }

      for (value in submitted) {
        if (value %in% ids_chr) {
          existing_selection <- c(existing_selection, value)
          next
        }

        matched_id <- match_lookup_id_by_label(value, ids, labels)
        if (length(matched_id)) {
          existing_selection <- c(existing_selection, matched_id[[1]])
          used_label_match <- TRUE
        } else {
          new_values <- c(new_values, value)
        }
      }

      list(
        submitted_values = submitted,
        existing_selection = unique(normalize_selectize_values(
          existing_selection
        )),
        new_values = unique(new_values),
        last_new_value = if (length(new_values)) {
          new_values[[length(new_values)]]
        } else {
          NULL
        },
        used_label_match = used_label_match
      )
    }

    format_utc_offset <<- function(offset_minutes) {
      sign <- if (offset_minutes >= 0) "+" else "-"
      offset_minutes <- abs(as.integer(offset_minutes))
      hours <- offset_minutes %/% 60
      minutes <- offset_minutes %% 60
      sprintf("UTC%s%02d:%02d", sign, hours, minutes)
    }

    parse_compact_utc_offset <<- function(offset_text) {
      offset_text <- as.character(offset_text[[1]])
      if (!length(offset_text) || is.na(offset_text) || !nzchar(offset_text)) {
        return(0L)
      }
      matched <- regexec("^([+-])(\\d{2})(\\d{2})$", offset_text)
      parts <- regmatches(offset_text, matched)[[1]]
      if (length(parts) != 4) {
        return(0L)
      }
      sign <- if (identical(parts[[2]], "-")) -1L else 1L
      sign * (as.integer(parts[[3]]) * 60L + as.integer(parts[[4]]))
    }

    normalize_input_timezone_token <<- function(tz_name) {
      tz_name <- as.character(tz_name[[1]])
      if (!length(tz_name) || is.na(tz_name) || !nzchar(tz_name)) {
        return(NA_character_)
      }
      tz_name <- trimws(tz_name)
      sub("^YG", "", tz_name)
    }

    is_input_timezone_offset <<- function(tz_name) {
      tz_name <- normalize_input_timezone_token(tz_name)
      !is.na(tz_name) && grepl("^UTC[+-]\\d{2}:\\d{2}$", tz_name)
    }

    parse_utc_offset_minutes <<- function(
      tz_name,
      default = default_input_timezone()
    ) {
      tz_name <- normalize_input_timezone(tz_name, default = default)
      matched <- regexec("^UTC([+-])(\\d{2}):(\\d{2})$", tz_name)
      parts <- regmatches(tz_name, matched)[[1]]
      if (length(parts) != 4) {
        return(0L)
      }
      sign <- if (identical(parts[[2]], "-")) -1L else 1L
      sign * (as.integer(parts[[3]]) * 60L + as.integer(parts[[4]]))
    }

    offset_minutes_to_widget_timezone <<- function(offset_minutes) {
      offset_minutes <- as.integer(offset_minutes[[1]])
      if (is.na(offset_minutes)) {
        return("UTC")
      }
      fixed_map <- c(
        `-570` = "Pacific/Marquesas",
        `-210` = "America/St_Johns",
        `210` = "Asia/Tehran",
        `270` = "Asia/Kabul",
        `330` = "Asia/Kolkata",
        `345` = "Asia/Kathmandu",
        `390` = "Asia/Yangon",
        `525` = "Australia/Eucla",
        `570` = "Australia/Darwin",
        `630` = "Australia/Lord_Howe",
        `765` = "Pacific/Chatham",
        `780` = "Pacific/Tongatapu",
        `840` = "Pacific/Kiritimati"
      )
      mapped_tz <- unname(fixed_map[as.character(offset_minutes)])
      if (
        length(mapped_tz) && !is.na(mapped_tz[[1]]) && nzchar(mapped_tz[[1]])
      ) {
        return(mapped_tz[[1]])
      }
      if (offset_minutes == 0L) {
        return("UTC")
      }
      if (offset_minutes %% 60L == 0L) {
        return(sprintf("Etc/GMT%+d", -offset_minutes %/% 60L))
      }
      "UTC"
    }

    air_datetime_widget_timezone <<- function(
      tz_name,
      default = default_input_timezone()
    ) {
      offset_minutes_to_widget_timezone(
        parse_utc_offset_minutes(tz_name, default = default)
      )
    }

    datetime_to_posix_tz <<- function(
      tz_name,
      default = default_input_timezone()
    ) {
      air_datetime_widget_timezone(tz_name, default = default)
    }

    default_input_timezone <<- function() {
      local_tz <- Sys.timezone()
      if (is.na(local_tz) || !nzchar(local_tz)) {
        local_tz <- "UTC"
      }
      offset <- format(Sys.time(), tz = local_tz, format = "%z")
      if (!nzchar(offset)) {
        return("UTC+00:00")
      }
      format_utc_offset(parse_compact_utc_offset(offset))
    }

    input_timezone_choices <<- function() {
      # offsets from here: https://en.wikipedia.org/wiki/List_of_UTC_time_offsets
      offsets <- c(
        -12:-10,
        -9.5,
        -9:-4,
        -3.5,
        -3:3,
        3.5,
        4,
        4.5,
        5,
        5.5,
        5.75,
        6,
        6.5,
        7,
        8,
        8.75,
        9,
        9.5,
        10,
        10.5,
        11,
        12,
        12.75,
        13,
        14
      ) *
        60L
      labels <- vapply(offsets, format_utc_offset, character(1))
      stats::setNames(labels, labels)
    }

    normalize_input_timezone <<- function(
      tz_name,
      default = default_input_timezone()
    ) {
      tz_name <- normalize_input_timezone_token(tz_name)
      if (
        !length(tz_name) ||
          is.na(tz_name) ||
          !nzchar(tz_name) ||
          !grepl("^UTC[+-]\\d{2}:\\d{2}$", tz_name)
      ) {
        return(default)
      }
      tz_name
    }

    empty_utc_datetime <<- function(n = 1) {
      structure(rep(NA_real_, n), class = c("POSIXct", "POSIXt"), tzone = "UTC")
    }

    coerce_utc_datetime <<- function(datetime_value) {
      if (is.null(datetime_value) || length(datetime_value) == 0) {
        return(empty_utc_datetime())
      }
      out <- suppressWarnings(as.POSIXct(datetime_value, tz = "UTC"))
      attr(out, "tzone") <- "UTC"
      out
    }

    scalar_utc_datetime <<- function(datetime_value) {
      out <- coerce_utc_datetime(datetime_value)
      if (!length(out) || is.na(out[1])) {
        return(empty_utc_datetime())
      }
      out[1]
    }

    shift_air_datetime_input_timezone <<- function(
      session,
      input,
      input_id,
      tz_name
    ) {
      current_value <- coerce_utc_datetime(input[[input_id]])
      if (!length(current_value) || all(is.na(current_value))) {
        return(invisible(NULL))
      }
      shinyWidgets::updateAirDateInput(
        session,
        inputId = input_id,
        value = current_value,
        tz = air_datetime_widget_timezone(tz_name)
      )
      invisible(NULL)
    }

    shiny::registerInputHandler(
      "yg.air.date",
      function(data, ...) {
        if (is.null(data) || !is.list(data) || is.null(data$date)) {
          return(NULL)
        }
        res <- try(as.Date(unlist(data$date)), silent = TRUE)
        if (inherits(res, "try-error")) {
          warning("Failed to parse dates!")
          data
        } else {
          res
        }
      },
      force = TRUE
    )

    shiny::registerInputHandler(
      "yg.air.datetime",
      function(data, ...) {
        if (is.null(data) || !is.list(data) || is.null(data$date)) {
          return(NULL)
        }
        tz_name <- normalize_input_timezone_token(data$tz[[1]])
        if (!length(tz_name) || is.na(tz_name) || !nzchar(tz_name)) {
          tz_name <- "UTC"
        }
        res <- try(
          {
            if (is_input_timezone_offset(tz_name)) {
              offset_minutes <- parse_utc_offset_minutes(
                tz_name,
                default = "UTC+00:00"
              )
              parsed <- as.POSIXct(unlist(data$date), tz = "UTC")
              parsed <- parsed - offset_minutes * 60
            } else {
              parsed <- as.POSIXct(unlist(data$date), tz = tz_name)
            }
            attr(parsed, "tzone") <- "UTC"
            parsed
          },
          silent = TRUE
        )
        if (inherits(res, "try-error")) {
          warning("Failed to parse dates!")
          data
        } else {
          res
        }
      },
      force = TRUE
    )

    # Take the JSON string coming from the DB and make it into a readable text string
    parse_source_args <<- function(value) {
      if (
        is.null(value) ||
          length(value) == 0 ||
          all(is.na(value)) ||
          !nzchar(value)
      ) {
        return("")
      }
      parsed <- tryCatch(jsonlite::fromJSON(value), error = function(e) NULL)
      if (is.null(parsed)) {
        return(value)
      }
      if (length(parsed) == 0) {
        return("")
      }
      if (is.list(parsed) && !is.data.frame(parsed)) {
        parsed <- unlist(parsed)
      }
      if (is.null(names(parsed))) {
        return(paste(parsed, collapse = ", "))
      }
      entries <- paste(names(parsed), parsed, sep = ": ")
      paste(entries, collapse = ", ")
    }

    # Format source function arguments to JSON for input to database
    format_source_args <<- function(args) {
      # split into "argument1: value1" etc.
      args <- strsplit(args, ",\\s*")[[1]]

      # split only on first colon
      keys <- sub(":.*", "", args)
      vals <- sub("^[^:]+:\\s*", "", args)

      # build named list
      args <- stats::setNames(as.list(vals), keys)

      # convert to JSON
      args <- jsonlite::toJSON(args, auto_unbox = TRUE)
    }

    # Increase the maximum upload size to 100 MB, necessary for some admin modules (NOTE that a change to NGINX parameters is also necessary)
    options(shiny.maxRequestSize = 1024 * 1024^2)
  } # End of if public = FALSE

  application_notifications_ui <<- function(
    ns,
    lang,
    con = NULL,
    module_id, # Set to 'all' to show the notification across all modules
    banner_key_prefix = "notification",
    fallback_lang = "English",
    text = NULL
  ) {
    get_active_notifications <- function(
      con,
      module_id,
      lang,
      fallback_lang = fallback_lang
    ) {
      if (is.null(con) || is.null(module_id) || !nzchar(module_id)) {
        return(list())
      }
      if (
        !DBI::dbExistsTable(
          con,
          DBI::Id(schema = "application", table = "notifications")
        )
      ) {
        return(list())
      }
      notifications <- DBI::dbGetQuery(
        con,
        "
        SELECT notification_id, target_module, message
        FROM application.notifications
        WHERE active IS TRUE
          AND ($1 = ANY(target_module) OR 'all' = ANY(target_module))
        ",
        params = list(module_id)
      )
      if (!nrow(notifications)) {
        return(list())
      }
      results <- list()

      # Helper function to parse the array column of target modules
      parse_text_array <- function(value) {
        if (is.null(value) || !length(value) || all(is.na(value))) {
          return(character())
        }
        if (is.list(value)) {
          value <- value[[1]]
        }
        if (length(value) > 1) {
          return(trimws(value))
        }
        value <- gsub("[{}\"]", "", value)
        if (!nzchar(value)) {
          return(character())
        }
        out <- trimws(unlist(strsplit(value, ",")))
        out[nzchar(out)]
      }

      # Helper function to extract and format notification message
      extract_notification_message <- function(
        message,
        lang,
        fallback_lang = fallback_lang
      ) {
        if (is.null(message) || all(is.na(message))) {
          return(NA_character_)
        }
        parsed <- message
        if (is.character(message)) {
          parsed <- tryCatch(
            jsonlite::fromJSON(message),
            error = function(e) message
          )
        }
        if (is.list(parsed)) {
          if (!is.null(lang) && lang %in% names(parsed)) {
            return(parsed[[lang]])
          }
          if (fallback_lang %in% names(parsed)) {
            return(parsed[[fallback_lang]])
          }
          if (length(parsed)) {
            return(unname(parsed[[1]]))
          }
        }
        if (is.character(parsed)) {
          return(parsed[[1]])
        }
        NA_character_
      }

      for (i in seq_len(nrow(notifications))) {
        targets <- parse_text_array(notifications$target_module[i])

        if (
          !length(targets) || !(module_id %in% targets || "all" %in% targets)
        ) {
          next
        }
        msg <- extract_notification_message(
          notifications$message[i],
          lang = lang,
          fallback_lang = fallback_lang
        )
        if (is.na(msg) || !nzchar(msg)) {
          next
        }
        results[[length(results) + 1]] <- list(
          id = notifications$notification_id[i],
          message = msg
        )
      }
      return(results)
    }

    notifications <- get_active_notifications(
      con = con,
      module_id = module_id,
      lang = lang,
      fallback_lang = fallback_lang
    )

    if (!is.null(text) && length(text) > 0) {
      text <- as.character(text)
      text <- text[!is.na(text) & nzchar(trimws(text))]
      for (i in seq_along(text)) {
        notifications[[length(notifications) + 1]] <- list(
          id = paste0("static_", i),
          message = text[[i]],
          key_prefix = paste0(
            banner_key_prefix,
            "_",
            module_id,
            "_static_",
            i
          )
        )
      }
    }

    if (!length(notifications)) {
      return(NULL)
    }
    tagList(lapply(notifications, function(notification) {
      key_prefix <- notification$key_prefix
      if (is.null(key_prefix) || !length(key_prefix) || is.na(key_prefix)) {
        key_prefix <- paste0(banner_key_prefix, "_", notification$id)
      }
      dismissible_banner_ui(
        ns = ns,
        msg_text = notification$message,
        banner_id = paste0("notification_", notification$id),
        banner_key_prefix = key_prefix
      )
    }))
  }

  sanitize_link_href <- function(value) {
    if (is.null(value) || !length(value)) {
      return(NULL)
    }

    href <- trimws(as.character(value[[1]]))
    if (!nzchar(href)) {
      return(NULL)
    }

    href_lower <- tolower(href)
    if (
      startsWith(href_lower, "http://") ||
        startsWith(href_lower, "https://") ||
        startsWith(href_lower, "mailto:") ||
        startsWith(href_lower, "tel:") ||
        startsWith(href, "/") ||
        startsWith(href, "#")
    ) {
      href
    } else {
      NULL
    }
  }

  # Convert entity-escaped tag boundaries back to markup before sanitizing.
  # This repairs content pasted as, for example, &lt;h3&gt;...&lt;/h3&gt;.
  decode_escaped_html_tags <<- function(text) {
    if (is.null(text) || length(text) == 0 || all(is.na(text))) {
      return("")
    }

    text_value <- as.character(text[[1]])
    if (is.na(text_value) || !nzchar(text_value)) {
      return(if (is.na(text_value)) "" else text_value)
    }

    matches <- gregexpr(
      "&lt;/?[[:alpha:]][^<>]*?&gt;",
      text_value,
      ignore.case = TRUE,
      perl = TRUE
    )
    if (matches[[1]][1] < 0L) {
      return(text_value)
    }

    encoded_tags <- regmatches(text_value, matches)[[1]]
    decoded_tags <- gsub("&lt;", "<", encoded_tags, ignore.case = TRUE)
    decoded_tags <- gsub("&gt;", ">", decoded_tags, ignore.case = TRUE)
    regmatches(text_value, matches) <- list(decoded_tags)
    text_value
  }

  # Render a restricted HTML fragment while stripping executable markup.
  sanitize_html_fragment <<- function(text) {
    if (is.null(text) || length(text) == 0 || all(is.na(text))) {
      return("")
    }

    text_value <- decode_escaped_html_tags(text)
    if (is.na(text_value) || !nzchar(text_value)) {
      return("")
    }

    allowed_tags <- c(
      "a",
      "b",
      "blockquote",
      "br",
      "code",
      "div",
      "em",
      "h1",
      "h2",
      "h3",
      "h4",
      "h5",
      "h6",
      "hr",
      "i",
      "li",
      "ol",
      "p",
      "pre",
      "span",
      "strong",
      "sub",
      "sup",
      "ul"
    )
    drop_tags <- c(
      "script",
      "style",
      "iframe",
      "object",
      "embed",
      "form",
      "input",
      "button",
      "select",
      "textarea",
      "svg",
      "math",
      "meta",
      "link",
      "base"
    )

    render_node <- function(node) {
      node_type <- xml2::xml_type(node)
      if (identical(node_type, "text")) {
        return(htmltools::htmlEscape(xml2::xml_text(node)))
      }
      if (!identical(node_type, "element")) {
        return("")
      }

      tag <- tolower(xml2::xml_name(node))
      if (tag %in% drop_tags) {
        return("")
      }

      child_html <- paste(
        vapply(xml2::xml_contents(node), render_node, character(1)),
        collapse = ""
      )

      if (!(tag %in% allowed_tags)) {
        return(child_html)
      }

      attr_parts <- character(0)
      if (tag == "a") {
        href <- sanitize_link_href(xml2::xml_attr(node, "href"))
        if (!is.null(href)) {
          attr_parts <- c(
            attr_parts,
            sprintf(
              "href=\"%s\"",
              htmltools::htmlEscape(href, attribute = TRUE)
            )
          )
        }

        target <- xml2::xml_attr(node, "target")
        if (!is.na(target) && target %in% c("_blank", "_self")) {
          attr_parts <- c(
            attr_parts,
            sprintf(
              "target=\"%s\"",
              htmltools::htmlEscape(target, attribute = TRUE)
            )
          )
          if (identical(target, "_blank")) {
            attr_parts <- c(attr_parts, "rel=\"noopener noreferrer\"")
          }
        }
      }

      attr_text <- if (length(attr_parts)) {
        paste0(" ", paste(attr_parts, collapse = " "))
      } else {
        ""
      }

      if (tag %in% c("br", "hr")) {
        return(sprintf("<%s%s>", tag, attr_text))
      }

      sprintf("<%s%s>%s</%s>", tag, attr_text, child_html, tag)
    }

    doc <- xml2::read_html(
      paste0("<body>", text_value, "</body>"),
      options = c("RECOVER", "NOERROR", "NOWARNING")
    )
    body <- xml2::xml_find_first(doc, ".//body")
    paste(
      vapply(xml2::xml_contents(body), render_node, character(1)),
      collapse = ""
    )
  }

  safe_html_fragment_ui <<- function(text, style = NULL, class = NULL) {
    html_text <- sanitize_html_fragment(text)
    if (!nzchar(html_text)) {
      return(NULL)
    }

    tags$div(class = class, style = style, HTML(html_text))
  }

  # Build a browser-safe data URL for the raster formats supported by the app.
  # SVG is intentionally excluded because it can contain active content.
  application_image_data_url <<- function(image_binary, image_format) {
    if (
      !is.raw(image_binary) ||
        length(image_binary) == 0L ||
        length(image_format) != 1L ||
        is.na(image_format)
    ) {
      return(NULL)
    }

    format <- tolower(sub("^\\.", "", trimws(as.character(image_format)[1])))
    if (is.na(format) || !nzchar(format)) {
      return(NULL)
    }
    if (format %in% c("jpg", "jpe")) {
      format <- "jpeg"
    } else if (format == "tif") {
      format <- "tiff"
    }

    mime_types <- c(
      jpeg = "image/jpeg",
      png = "image/png",
      gif = "image/gif",
      webp = "image/webp",
      bmp = "image/bmp",
      tiff = "image/tiff",
      avif = "image/avif"
    )
    mime_type <- unname(mime_types[format])
    if (length(mime_type) != 1L || is.na(mime_type)) {
      return(NULL)
    }

    paste0(
      "data:",
      mime_type,
      ";base64,",
      base64enc::base64encode(image_binary)
    )
  }

  # Create a dismissible banner that can be used for site-wide notifications or module-specific notices. The banner state is stored in localStorage so that it remains dismissed across sessions until the version changes.
  # The banner message can include limited HTML markup (links, basic formatting) which is sanitized on render to prevent XSS while allowing some flexibility in presentation. The banner_id should be unique to avoid conflicts with other banners, and the banner_key_prefix can be used to control when the dismissal state resets (e.g. by including a version number).
  # @param ns Shiny namespace function for the module where the banner will be used
  # @param msg_text The message to display in the banner. Can include limited HTML markup (links, basic formatting) which will be sanitized on render.
  # @param banner_id A unique identifier for the banner DOM element (default "app_banner")
  # @param banner_key_prefix A prefix for the localStorage key used to track dismissal state. Including a version number in the prefix can be a simple way to reset the banner for all users when the message is updated (default "global_notice")
  # @param banner_version Version string to differentiate between different messages.
  dismissible_banner_ui <<- function(
    ns,
    msg_text,
    banner_id = "app_banner",
    banner_key_prefix = "global_notice",
    banner_version = utils::packageVersion("YGwater")
  ) {
    banner_dom_id <- ns(banner_id)
    banner_key <- paste0(banner_key_prefix, "_", banner_version)

    dismiss_fn_name <- paste0("dismiss_", banner_dom_id) # may contain "-" so call via window[...]()

    tagList(
      tags$head(
        tags$style(HTML(sprintf(
          "#%s { margin-bottom: 1rem; }",
          banner_dom_id
        ))),
        tags$script(HTML(sprintf(
          "
          (function () {
            const bannerId = '%s';
            const bannerKey = '%s';
  
            function hideIfDismissed() {
              try {
                if (localStorage.getItem(bannerKey) === '1') {
                  const el = document.getElementById(bannerId);
                  if (el) el.style.display = 'none';
                }
              } catch (e) {}
            }
  
            window['%s'] = function () {
              try { localStorage.setItem(bannerKey, '1'); } catch (e) {}
              const el = document.getElementById(bannerId);
              if (el) el.style.display = 'none';
            };
  
            document.addEventListener('DOMContentLoaded', hideIfDismissed);
          })();
        ",
          banner_dom_id,
          banner_key,
          dismiss_fn_name
        )))
      ),

      bslib::card(
        id = banner_dom_id,
        class = "mb-3",
        bslib::card_header(
          class = "d-flex align-items-start",
          style = "gap:12px;",
          safe_html_fragment_ui(
            msg_text,
            style = "flex: 1 1 auto; min-width: 0;"
          ),
          tags$button(
            type = "button",
            class = "btn-close ms-auto",
            `aria-label` = "Dismiss",
            onclick = sprintf("window['%s']();", dismiss_fn_name)
          )
        )
      )
    )
  }

  # Establish database connection parameters
  # The actual connection to AquaCache is being done at the server level and stored in session$userData$AquaCache. This allows using a login input form to connect to the database with edit privileges or to see additional elements

  ## Access database connections ###########
  # Look for .mdb files in the AccessPaths directories
  if (network_check) {
    mdb_files <- c()
    for (accessPath in accessPaths) {
      if (!is.null(accessPath) && dir.exists(accessPath) & !public) {
        files <- list.files(
          accessPath,
          pattern = "*.mdb",
          full.names = TRUE
        )
        if (length(files) == 0) {
          files <- NULL
        }
        mdb_files <- c(mdb_files, files)
      }
    }
    if (length(mdb_files) == 0) {
      mdb_files <- NULL
    }

    if (is.null(mdb_files) & !public) {
      print("No .mdb files found in the accessPaths directories.")
    }
  } else {
    mdb_files <- NULL
  }

  # Make the configuration list available globally
  # double assignment creates a global variable that can be accessed by all UI and server functions

  # Turn 'brand' into a list now so that we can add additional elements to it.
  brand <- list(brand = brand, text = list())

  # these strings refer to elements in translations.csv (which is turned into package data for use)
  brand[["text"]][["app_title"]] <- if (brand$brand == 'public') {
    "title_public"
  } else {
    "title_yg"
  }
  brand[["text"]][["SEO_desc"]] <- if (brand$brand == 'public') {
    "SEO_desc_public"
  } else {
    "SEO_desc_yg"
  }
  brand[["text"]][["homeText"]] <- if (brand$brand == 'public') {
    "homeText_public"
  } else {
    "homeText_yg"
  }
  brand[["text"]][["homeTitle"]] <- if (brand$brand == 'public') {
    "homeTitle_public"
  } else {
    "homeTitle_yg"
  }
  brand[["text"]][["about_content4"]] <- if (brand$brand == 'public') {
    "about_content4_public"
  } else {
    "about_content4_yg"
  }

  config <<- list(
    dbName = dbName,
    dbHost = dbHost,
    dbPort = dbPort,
    dbUser = dbUser,
    dbPass = dbPass,
    public = public,
    g_drive = g_drive, # YG specific - whether the app has access to the G drive where FOD reports are stored, which allows the FOD report module to be visible and functional
    network_check = network_check,
    mdb_files = mdb_files,
    logout_timer_min = logout_timer_min,
    analytics = analytics,
    admin = FALSE,
    sidebar_bg = "#FFFCF5", # Default background color for all sidebars
    main_bg = "#D9EFF2", # Default background color for all main panels
    brand = brand,
    test_exists = test_exists
  )

  invisible(config)
}
