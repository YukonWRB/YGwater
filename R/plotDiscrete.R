#' Discrete (lab or field point data) plotting function
#'
#' Plots data directly from EQWin or from the aquacache for one or more location (station) and one or more parameter. Depending on the setting for argument 'facet_on', the function can either make a facet plot where each station is a facet (with parameters as distinct traces) or where each parameter is a facet (with locations as distinct traces). Values above or below the detection limit are shown as the detection limit but symbolized differently (open circles).
#'
#' @param start The date or datetime to fetch data from, passed as a Date, POSIXct, or character vector. If date or date-like character object, hours/minutes will be set to 00:00. Uses the actual sample datetime, not the target datetime.
#' @param end The end date or datetime to fetch data up to, passed as a Date, POSIXct, or character vector. If date or date-like character object, hours/minutes will be set to 23:59:59. Uses the actual sample datetime, not the target datetime. Default is the current date.
#' @param locations A vector of station names or codes. If dbSource == 'AC': from aquacache 'locations' table use column 'location_code', 'alias', 'name', or 'name_fr' (character vector) or 'location_id' (numeric vector). If dbSource == 'EQ' use EQWiN 'eqstns' table, column 'StnCode' or leave NULL to use `locGrp` instead.
#' @param locGrp Only used if `dbSource` is 'EQ'. A station group as listed in the EWQin 'eqgroups' table, column 'groupname.' Leave NULL to use `locations` instead.
#' @param sub_locations A vector of sub-location names or codes, only used if dbSource == 'AC'. Default is NULL; if there are sub-locations applicable, these will all be fetched and displayed as distinct traces. Must match the length of 'locations', use NA for locations without sub-locations.
#' @param parameters A vector of parameter names or codes. If dbSource == 'AC': from aquacache 'parameters' table use column 'param_name' or 'param_name_fr' (character vector) or 'parameter_id' (numeric vector). If dbSource == 'EQ' use EQWin 'eqparams' table, column 'ParamCode' or leave NULL to use `paramGrp` instead.
#' @param paramGrp Only used if `dbSource` is 'EQ'. A parameter group as listed in the EQWin 'eqgroups' table, column 'groupname.' Leave NULL to use `parameters` instead.
#' @param standard A standard or guideline name as listed in the EQWin eqstds table, column StdCode. Leave NULL to exclude standards. Only valid if `dbSource` is 'EQ'.
#' @param guidelines AquaCache guideline IDs, codes, or names to plot. Leave NULL to exclude AquaCache guidelines. Only valid if `dbSource` is 'AC'.
#' @param log Should the y-axis be log-transformed?
#' @param facet_on Should the plot be faceted by locations or by parameters? Specify one of 'locs' or 'params'. Default is 'locs'.
#' @param loc_code Should the location code be used instead of the full location name? Options are 'code', 'name', 'codeName', 'nameCode'. Default is 'name'.
#' @param shareX Should the x-axis be shared across facets? Default is TRUE (dates are shared).
#' @param shareY Should the y-axis be shared across facets? Default is FALSE (values are not shared).
#' @param rows The number of rows to use in the facet grid. Default is 'auto' to automatically determine the number of rows based on the number of facets.
#' @param target_datetime Should the plot datetime use the 'target' datetime instead of the 'actual' datetime? Default is TRUE. This is only applicable is dbSource == 'AC'.
#' @param colorblind Should the plot be colorblind-friendly? Default is FALSE.
#' @param lang The language to use for the plot. Currently only "en" and "fr" are supported. Default is "en", and this is only supported for dbSource == 'AC'.
#' @param point_scale A scale factor to apply to the size of points. Default is 1.
#' @param guideline_scale A scale factor to apply to the size of standard/guideline values Default is 1.
#' @param axis_scale A scale factor to apply to the size of axis labels. Default is 1.
#' @param legend_scale A scale factor to apply to the size of text in the legend. Default is 1.
#' @param legend_position The position of the legend, 'v' for vertical on the right side or 'h' for horizontal on the bottom. Default is 'v'. If 'h', slider will be set to FALSE due to interference.
#' @param gridx Should gridlines be drawn on the x-axis? Default is FALSE
#' @param gridy Should gridlines be drawn on the y-axis? Default is FALSE
#' @param sub_location_ids Optional AquaCache sub-location ids to include.
#' @param media Optional AquaCache media type ids or names to include.
#' @param sample_types Optional AquaCache sample type ids or names to include.
#' @param collection_methods Optional AquaCache collection method ids or names to include.
#' @param result_types Optional AquaCache result type ids or names to include.
#' @param sample_fractions Optional AquaCache sample fraction ids or names to include, for example total or dissolved.
#' @param result_value_types Optional AquaCache result value type ids or names to include, for example Actual or Calculated.
#' @param reporting_bases Optional AquaCache numeric reporting basis IDs or names.
#' @param result_speciations Optional chemical form/scope IDs or names.
#' @param result_targets Optional analytical target/material IDs or names.
#' @param endpoint_modes Optional endpoint determination modes to include.
#' @param endpoint_ph Optional finite endpoint pH values to include.
#' @param result_origin Choose "both", "prefer_aquacache", "prefer_reported", "aquacache" or "reported" within each visible sample and chemical scope.
#' @param analysis_conditions Optional JSON object or named list of exact analysis conditions.
#' @param include_blanks Should blank samples be included? Only applies to AquaCache and defaults to TRUE for backward compatibility.
#' @param duplicate_action How AquaCache duplicate/replicate samples should be
#'   handled. One of `"show"`, `"hide"`, or `"average"`. Averaging uses active
#'   `replicate_set` memberships in `discrete.sample_groups`.
#' @param sample_ids Optional AquaCache sample ids to include. This is used by Shiny browse-table selections.
#' @param season_ranges Optional AquaCache seasonal date ranges to include. Dates are accepted, but only the day-of-year is used; ranges may cross New Year.
#' @param season_highlight_ranges Optional date ranges to highlight on the plot background. Dates are accepted, but only month/day is used; ranges may cross New Year.
#' @param dbSource The database source to use, 'AC' for aquacache or 'EQ' for EQWin. Default is 'EQ'. Connections to aquacache are made using function [AquaConnect()] while EQWin connections use [AccessConnect()].
#' @param dbCon A database connection object, optional. Leave NULL to create a new connection and have it closed automatically.
#' @param dbPath The path to the EQWin database, if called for in parameter `dbSource`.
#' @param data Should the data used to create the plot be returned? Default is FALSE.
#'
#' @return An interactive HTML plot. When `data = TRUE`, a list containing the
#'   plot, plotted data, and the contributing AquaCache sample and result IDs
#'   is returned.
#'   AquaCache rows also identify the aggregation type, calculation version,
#'   calculation arguments, and expected component count when a result is
#'   maintained from component observations, plus available laboratory report,
#'   laboratory sample, result-grade, and result-approval metadata.
#' @export
#'

plotDiscrete <- function(
  start,
  end = .POSIXct(Sys.time(), tz = "UTC"),
  locations = NULL,
  locGrp = NULL,
  sub_locations = NULL,
  parameters = NULL,
  paramGrp = NULL,
  standard = NULL,
  guidelines = NULL,
  log = FALSE,
  facet_on = 'params',
  loc_code = 'name',
  shareX = TRUE,
  shareY = FALSE,
  rows = 'auto',
  target_datetime = TRUE,
  colorblind = FALSE,
  lang = "en",
  point_scale = 1,
  guideline_scale = 1,
  axis_scale = 1,
  legend_scale = 1,
  legend_position = 'v',
  gridx = FALSE,
  gridy = FALSE,
  sub_location_ids = NULL,
  media = NULL,
  sample_types = NULL,
  collection_methods = NULL,
  result_types = NULL,
  sample_fractions = NULL,
  result_value_types = NULL,
  reporting_bases = NULL,
  include_blanks = TRUE,
  duplicate_action = c("show", "hide", "average"),
  sample_ids = NULL,
  season_ranges = NULL,
  season_highlight_ranges = NULL,
  dbSource = "EQ",
  dbCon = NULL,
  dbPath = eqwin_db_path(),
  data = FALSE,
  result_speciations = NULL,
  result_targets = NULL,
  endpoint_modes = NULL,
  endpoint_ph = NULL,
  analysis_conditions = NULL,
  result_origin = "both"
) {
  # testing params
  # start = "2010-05-12"
  # end = "2026-10-31"
  # locations <- "(EG)W9"
  # locGrp <- NULL
  # parameters <- "As-T"
  # paramGrp <- NULL
  # standard <- NULL
  # guidelines <- NULL
  # log = FALSE
  # loc_code = "name"
  # shareX = TRUE
  # shareY = FALSE
  # rows = "auto"
  # target_datetime = FALSE
  # colorblind = FALSE
  # lang = "en"
  # point_scale = 1
  # guideline_scale = 1
  # axis_scale = 1
  # legend_scale = 1
  # legend_position = 'v'
  # gridx = FALSE
  # gridy = FALSE
  # sub_location_ids = NULL
  # media = NULL
  # sample_types = NULL
  # collection_methods = NULL
  # result_types = NULL
  # sample_fractions = NULL
  # result_value_types = NULL
  # reporting_bases = NULL
  # include_blanks = TRUE
  # duplicate_action = "show"
  # sample_ids = NULL
  # season_ranges = NULL
  # season_highlight_ranges = NULL
  # dbSource = "EQ"
  # dbPath = "//env-fs/env-data/corp/water/Data/Databases_virtual_machines/databases/EQWinDB/WaterResourcesEG.mdb"
  # dbCon = NULL
  # initial checks, connection, and validations #######################################################################################

  return_data <- data # data is used as an object in this function, but keeping the function argument as 'data' keeps things consistent with other functions for calling purposes.
  duplicate_action <- match.arg(duplicate_action)

  if (!dbSource %in% c("AC", "EQ")) {
    stop("dbSource must be either 'AC' or 'EQ'")
  }

  # Check on loc_code
  if (!loc_code %in% c("code", "name", "codeName", "nameCode")) {
    stop("loc_code must be either 'code', 'name', 'codeName', or 'nameCode'")
  }

  if (dbSource == 'AC') {
    if (is.null(locations) && is.null(sample_ids)) {
      stop("You must specify locations or sample IDs when 'dbSource' is 'AC'")
    }
    if (is.null(parameters) && is.null(sample_ids)) {
      stop(
        "You must specify parameters and locations OR sample IDs when 'dbSource' is 'AC'"
      )
    }

    if (!is.null(locGrp)) {
      stop("Parameter 'locGrp' is only used when 'dbSource' is 'EQ'")
    }
    if (!is.null(paramGrp)) {
      stop("Parameter 'paramGrp' is only used when 'dbSource' is 'EQ'")
    }
  } else {
    # dbSource == 'EQ'
    if (!file.exists(dbPath)) {
      stop(
        "The EQWin database path does not exist or you do not have the necessary privileges."
      )
    }

    if (is.null(locations) & is.null(locGrp)) {
      stop("You must specify either locations or locGrp")
    }
    if (!is.null(locations) & !is.null(locGrp)) {
      stop("You must specify either locations or locGrp, not both")
    }
    if (is.null(parameters) & is.null(paramGrp)) {
      stop("You must specify either parameters or paramGrp")
    }
    if (!is.null(parameters) & !is.null(paramGrp)) {
      stop("You must specify either parameters or paramGrp, not both")
    }

    if (target_datetime) {
      warning(
        "Parameter 'target_datetime' is only used when 'dbSource' is 'AC'"
      )
      target_datetime <- FALSE
    }

    if (!is.null(locGrp)) {
      if (length(locGrp) > 1) {
        stop("Parameter 'locGrp' must be a single group name/code")
      }
    }
    if (!is.null(paramGrp)) {
      if (length(paramGrp) > 1) {
        stop("Parameter 'paramGrp' must be a single group name/code")
      }
    }

    ac_args <- list(
      sub_location_ids = sub_location_ids,
      media = media,
      sample_types = sample_types,
      collection_methods = collection_methods,
      result_types = result_types,
      sample_fractions = sample_fractions,
      result_value_types = result_value_types,
      reporting_bases = reporting_bases
    )
    if (any(vapply(ac_args, Negate(is.null), logical(1)))) {
      warning(
        "AquaCache result/sample filters are ignored when 'dbSource' is 'EQ'"
      )
    }
  }

  # check for proper call of standards
  if (!is.null(standard)) {
    if (dbSource == "AC") {
      warning(
        "Parameter 'standard' is only used when 'dbSource' is 'EQ'. Use 'guidelines' for AquaCache guidelines."
      )
      standard <- NULL
    } else {
      if (length(standard) > 1) {
        stop(
          "Parameter 'standard' must be a single standard name/code. Refer to function documentation."
        )
      }
    }
  }
  if (!is.null(guidelines) && dbSource == "EQ") {
    warning("Parameter 'guidelines' is only used when 'dbSource' is 'AC'")
    guidelines <- NULL
  }

  facet_on <- tolower(facet_on)
  if (!facet_on %in% c("locs", "params")) {
    stop("facet_on must be either 'locs' or 'params'")
  }

  if (rows != "auto") {
    if (!is.numeric(rows)) stop("rows must be a numeric value or 'auto'")
  }

  # If character or date, convert to POSIXct
  if (inherits(start, "character")) {
    if (nchar(start) == 10) {
      start <- as.POSIXct(paste0(start, " 00:00"), tz = "UTC")
    } else {
      tryCatch(
        {
          start <- as.POSIXct(start, tz = "UTC")
        },
        error = function(e) {
          stop(
            "Could not convert the character string for 'start' to date or POSIXct."
          )
        }
      )
    }
  } else if (inherits(start, "Date")) {
    start <- as.POSIXct(paste0(start, " 00:00"), tz = "UTC")
  } else if (!inherits(start, "POSIXct")) {
    stop("Argument 'start' must be coercible to POSIXct.")
  }

  if (inherits(end, "character")) {
    if (nchar(end) == 10) {
      end <- as.POSIXct(paste0(end, " 23:59:59.9999"), tz = "UTC")
    } else {
      tryCatch(
        {
          end <- as.POSIXct(end, tz = "UTC")
        },
        error = function(e) {
          stop(
            "Could not convert the character string for 'end' to date or POSIXct."
          )
        }
      )
    }
  } else if (inherits(end, "Date")) {
    end <- as.POSIXct(paste0(end, " 23:59:59.9999"), tz = "UTC")
  } else if (!inherits(end, "POSIXct")) {
    stop("Argument 'end' must be coercible to POSIXct.")
  }

  # Create a data.frame to hold the plotting data. EQWin and aquacache fill this list in differently, but the end result is the same to pass on to the plotting portion.
  # 'data' should contain columns named location, location_name, parameter, datetime, result, result_condition (e.g. <DL, >DL, etc.), result_condition_value (the detection limit value), units. Optional columns (used by aquacache) are sample_type, collection_method, sample_fraction, reporting_basis.
  data <- data.frame()

  collapse_unique <- function(x) {
    x <- unique(as.character(x[!is.na(x) & nzchar(as.character(x))]))
    if (length(x) == 0) {
      return(NA_character_)
    }
    paste(x, collapse = "; ")
  }

  filter_discrete_seasons <- function(df, ranges, datetime_col = "datetime") {
    if (
      is.null(ranges) ||
        length(ranges) == 0 ||
        nrow(df) == 0 ||
        !(datetime_col %in% names(df))
    ) {
      return(df)
    }

    if (is.data.frame(ranges)) {
      ranges <- split(ranges, seq_len(nrow(ranges)))
    }
    ranges <- lapply(ranges, function(range) {
      dates <- suppressWarnings(as.Date(unlist(range)))
      dates <- dates[!is.na(dates)]
      if (length(dates) < 2) {
        return(NULL)
      }
      as.integer(lubridate::yday(dates[seq_len(2)]))
    })
    ranges <- Filter(Negate(is.null), ranges)
    if (length(ranges) == 0) {
      return(df)
    }

    sample_dates <- suppressWarnings(as.Date(df[[datetime_col]]))
    sample_doy <- as.integer(lubridate::yday(sample_dates))
    keep <- rep(FALSE, nrow(df))
    for (range in ranges) {
      start_doy <- range[[1]]
      end_doy <- range[[2]]
      if (start_doy <= end_doy) {
        keep <- keep | (sample_doy >= start_doy & sample_doy <= end_doy)
      } else {
        keep <- keep | (sample_doy >= start_doy | sample_doy <= end_doy)
      }
    }

    df[keep & !is.na(keep), , drop = FALSE]
  }

  normalize_discrete_season_ranges <- function(ranges) {
    if (is.null(ranges) || length(ranges) == 0) {
      return(list())
    }
    if (is.data.frame(ranges)) {
      ranges <- split(ranges, seq_len(nrow(ranges)))
    }

    ranges <- lapply(ranges, function(range) {
      dates <- suppressWarnings(as.Date(unlist(range)))
      dates <- dates[!is.na(dates)]
      if (length(dates) < 2) {
        return(NULL)
      }
      dates <- dates[seq_len(2)]
      start_md <- as.integer(format(dates[[1]], "%m%d"))
      end_md <- as.integer(format(dates[[2]], "%m%d"))
      list(
        start_month = lubridate::month(dates[[1]]),
        start_day = lubridate::day(dates[[1]]),
        end_month = lubridate::month(dates[[2]]),
        end_day = lubridate::day(dates[[2]]),
        crosses_year = start_md > end_md
      )
    })
    Filter(Negate(is.null), ranges)
  }

  season_highlight_spans <- function(df, ranges) {
    ranges <- normalize_discrete_season_ranges(ranges)
    if (length(ranges) == 0 || nrow(df) == 0) {
      return(list())
    }

    dates <- suppressWarnings(as.Date(df$datetime))
    dates <- dates[!is.na(dates)]
    if (length(dates) == 0) {
      return(list())
    }

    min_date <- min(dates)
    max_date <- max(dates)
    years <- seq(
      lubridate::year(min_date) - 1L,
      lubridate::year(max_date) + 1L
    )
    colors <- c(
      "rgba(102, 194, 165, 0.11)",
      "rgba(252, 141, 98, 0.10)",
      "rgba(141, 160, 203, 0.11)",
      "rgba(231, 138, 195, 0.10)"
    )

    spans <- list()
    for (i in seq_along(ranges)) {
      range <- ranges[[i]]
      for (year in years) {
        start_date <- suppressWarnings(as.Date(sprintf(
          "%04d-%02d-%02d",
          year,
          range$start_month,
          range$start_day
        )))
        end_date <- suppressWarnings(as.Date(sprintf(
          "%04d-%02d-%02d",
          year + as.integer(range$crosses_year),
          range$end_month,
          range$end_day
        )))
        if (is.na(start_date) || is.na(end_date)) {
          next
        }
        if (end_date < min_date || start_date > max_date) {
          next
        }
        spans[[length(spans) + 1L]] <- list(
          x0 = max(start_date, min_date),
          x1 = min(end_date + 1L, max_date + 1L),
          color = colors[((i - 1L) %% length(colors)) + 1L]
        )
      }
    }
    if (length(spans) == 0) {
      return(list())
    }
    spans
  }

  season_highlight_shapes <- function(df, ranges, n_panels) {
    spans <- season_highlight_spans(df, ranges)
    if (length(spans) == 0 || n_panels == 0) {
      return(list())
    }
    shapes <- vector("list", length(spans) * n_panels)
    index <- 0L
    for (panel in seq_len(n_panels)) {
      axis_suffix <- if (panel == 1L) "" else as.character(panel)
      for (span in spans) {
        index <- index + 1L
        shapes[[index]] <- list(
          type = "rect",
          xref = paste0("x", axis_suffix),
          yref = "paper",
          x0 = as.character(span$x0),
          x1 = as.character(span$x1),
          y0 = 0,
          y1 = 1,
          fillcolor = span$color,
          line = list(width = 0),
          layer = "above"
        )
      }
    }
    shapes
  }

  add_season_highlight_traces <- function(p, df, conditions, ranges, log_axis) {
    spans <- season_highlight_spans(df, ranges)
    if (length(spans) == 0) {
      return(p)
    }

    y_values <- c(df$result, conditions$result_condition_value)
    y_values <- y_values[is.finite(y_values)]
    if (isTRUE(log_axis)) {
      y_values <- y_values[y_values > 0]
    }
    if (length(y_values) == 0) {
      return(p)
    }

    y_range <- range(y_values, na.rm = TRUE)
    if (diff(y_range) == 0) {
      pad <- abs(y_range[[1]]) * 0.05
      if (!is.finite(pad) || pad == 0) {
        pad <- 1
      }
      y_range <- y_range + c(-pad, pad)
    }

    for (span in spans) {
      polygon <- data.frame(
        x = as.POSIXct(
          c(span$x0, span$x1, span$x1, span$x0, span$x0),
          tz = "UTC"
        ),
        y = c(
          y_range[[1]],
          y_range[[1]],
          y_range[[2]],
          y_range[[2]],
          y_range[[1]]
        )
      )
      p <- plotly::add_trace(
        p,
        data = polygon,
        x = ~x,
        y = ~y,
        type = "scatter",
        mode = "lines",
        fill = "toself",
        fillcolor = span$color,
        line = list(width = 0),
        hoverinfo = "skip",
        showlegend = FALSE,
        inherit = FALSE
      )
    }
    p
  }

  average_discrete_duplicates <- function(df) {
    if (nrow(df) < 2) {
      return(df)
    }

    if ("replicate_group_id" %in% names(df) && "sample_id" %in% names(df)) {
      df$duplicate_group <- ifelse(
        is.na(df$replicate_group_id),
        paste0("sample:", df$sample_id),
        paste0("group:", df$replicate_group_id)
      )
    }

    group_cols <- intersect(
      c(
        "location",
        "location_name",
        "param_name",
        "parameter_id",
        "units",
        if ("duplicate_group" %in% names(df)) {
          "duplicate_group"
        } else {
          c("datetime", "target_datetime")
        },
        "sample_fraction",
        "reporting_basis",
        chemistry_identity_columns(),
        "result_type",
        "result_value_type",
        "matrix_state",
        "guideline_id",
        "guideline_label"
      ),
      names(df)
    )

    if (length(group_cols) == 0) {
      return(df)
    }

    keys <- do.call(
      paste,
      c(
        lapply(df[group_cols], function(x) {
          x <- as.character(x)
          x[is.na(x)] <- "<NA>"
          x
        }),
        sep = "\r"
      )
    )

    averaged <- lapply(split(seq_len(nrow(df)), keys), function(idx) {
      rows <- df[idx, , drop = FALSE]
      if (nrow(rows) == 1) {
        return(rows)
      }

      out <- rows[1, , drop = FALSE]
      measured <- rows$result[!is.na(rows$result)]
      if (length(measured) > 0) {
        out$result <- mean(measured, na.rm = TRUE)
        out$result_condition <- NA_character_
        out$result_condition_value <- NA_real_
      } else {
        out$result <- NA_real_
        out$result_condition <- collapse_unique(rows$result_condition)
        out$result_condition_value <- mean(
          rows$result_condition_value,
          na.rm = TRUE
        )
        if (!is.finite(out$result_condition_value)) {
          out$result_condition_value <- NA_real_
        }
      }

      if ("sample_id" %in% names(out)) {
        out$sample_id <- NA
      }
      if (".qaqc_sample_ids" %in% names(out)) {
        ids <- suppressWarnings(as.integer(unlist(rows$.qaqc_sample_ids)))
        out$.qaqc_sample_ids <- list(sort(unique(ids[!is.na(ids)])))
      }
      if (".component_result_ids" %in% names(out)) {
        ids <- suppressWarnings(as.integer(unlist(rows$.component_result_ids)))
        out$.component_result_ids <- list(sort(unique(ids[!is.na(ids)])))
      }
      if ("result_id" %in% names(out)) {
        out$result_id <- NA
      }
      for (col in intersect(
        c(
          "aggregation_type",
          "calculation_version",
          "calculation_arguments",
          "expected_count"
        ),
        names(out)
      )) {
        out[[col]] <- rows[[col]][NA_integer_]
      }
      if ("replicate_group_id" %in% names(out)) {
        out$replicate_group_id <- rows$duplicate_group[[1]]
      }
      if ("sample_type" %in% names(out)) {
        out$sample_type <- paste0("Average of ", nrow(rows), " samples")
      }
      for (col in intersect(c("std_min", "std_max"), names(out))) {
        vals <- rows[[col]]
        if (all(is.na(vals))) {
          out[[col]] <- NA_real_
        } else {
          out[[col]] <- mean(vals, na.rm = TRUE)
        }
      }
      for (col in intersect(
        c(
          "collection_method",
          "media_type",
          "grade_type_description",
          "approval_type_description",
          "qualifier_type_description",
          "lab_report_no",
          "lab_sample_no",
          "result_grade_code",
          "result_grade_description",
          "result_approval_code",
          "result_approval_description"
        ),
        names(out)
      )) {
        out[[col]] <- collapse_unique(rows[[col]])
      }
      for (col in intersect(
        c("result_grade_id", "result_approval_id"),
        names(out)
      )) {
        ids <- unique(rows[[col]][!is.na(rows[[col]])])
        out[[col]] <- if (length(ids) == 1L) ids[[1]] else NA_integer_
      }
      out
    })

    dplyr::bind_rows(averaged)
  }

  ac_guideline_filter_sql <- function(con, selected_guidelines, table_alias) {
    if (is.null(selected_guidelines) || length(selected_guidelines) == 0) {
      return("")
    }

    selected_guidelines <- selected_guidelines[
      !is.na(selected_guidelines) & nzchar(as.character(selected_guidelines))
    ]
    if (length(selected_guidelines) == 0) {
      return("")
    }

    selected_chr <- as.character(selected_guidelines)
    selected_ids <- suppressWarnings(as.integer(selected_chr))
    if (all(!is.na(selected_ids))) {
      return(paste0(
        " AND ",
        table_alias,
        ".guideline_id IN (",
        paste(unique(selected_ids), collapse = ", "),
        ")"
      ))
    }

    quoted <- DBI::dbQuoteString(con, tolower(selected_chr))
    paste0(
      " AND (LOWER(",
      table_alias,
      ".guideline_code) IN (",
      paste(quoted, collapse = ", "),
      ") OR LOWER(",
      table_alias,
      ".guideline_name) IN (",
      paste(quoted, collapse = ", "),
      "))"
    )
  }

  add_ac_guideline_values <- function(con, df, selected_guidelines) {
    if (is.null(selected_guidelines) || nrow(df) == 0) {
      return(df)
    }
    if (!"result_id" %in% names(df)) {
      msg <- "AquaCache guidelines could not be fetched because result_id is not present."
      warning(msg)
      attr(df, "guideline_warning") <- msg
      return(df)
    }

    result_ids <- unique(suppressWarnings(as.integer(df$result_id)))
    result_ids <- result_ids[!is.na(result_ids)]
    if (length(result_ids) == 0) {
      return(df)
    }

    engine_exists <- DBI::dbGetQuery(
      con,
      "SELECT to_regprocedure('criteria.applicable_guidelines_for_result(integer,date,boolean,boolean)') IS NOT NULL AS exists"
    )$exists[[1]]
    if (!isTRUE(engine_exists)) {
      msg <- "The AquaCache guideline engine is not installed in this database."
      warning(msg)
      attr(df, "guideline_warning") <- msg
      return(df)
    }

    guideline_filter <- ac_guideline_filter_sql(con, selected_guidelines, "ag")
    guideline_sql <- paste0(
      "
WITH selected_results AS (
  SELECT unnest(ARRAY[",
      paste(result_ids, collapse = ", "),
      "]::INTEGER[]) AS result_id
)
SELECT
  ag.result_id,
  ag.guideline_id,
  ag.guideline_code,
  ag.guideline_name,
  ag.publisher_name,
  ag.series_name,
  ag.jurisdiction,
  ag.protection_goal,
  ag.exposure_duration,
  ag.averaging_period,
  ag.parameter_id AS guideline_parameter_id,
  ag.parameter_name AS guideline_param_name,
  ag.units AS guideline_units,
  ag.comparison_symbol,
  ag.lower_guideline_value AS std_min,
  ag.upper_guideline_value AS std_max,
  ag.comparison_status,
  ag.source_document_title,
  ag.source_url,
  ag.source_page,
  ag.source_table,
  ag.source_section
FROM selected_results sr
CROSS JOIN LATERAL criteria.applicable_guidelines_for_result(
  sr.result_id, CURRENT_DATE, FALSE, FALSE
) ag
WHERE TRUE",
      guideline_filter,
      "
ORDER BY ag.result_id, ag.guideline_id;"
    )

    guideline_values <- DBI::dbGetQuery(con, guideline_sql)
    if (nrow(guideline_values) == 0) {
      msg <- if (lang == "fr") {
        "Aucune valeur de ligne directrice ne correspond aux r\u00E9sultats s\u00E9lectionn\u00E9s. V\u00E9rifiez les filtres d'applicabilit\u00E9 des lignes directrices tels que la fraction d'\u00E9chantillon, la matrice, les dates, le statut de r\u00E9vision et les emplacements sp\u00E9cifiques."
      } else {
        "No guideline values matched the selected results. Check guideline applicability filters such as media, sample fraction, matrix state, valid dates, review status, and specific locations."
      }
      warning(msg)
      attr(df, "guideline_warning") <- msg
      return(df)
    }

    guideline_values$guideline_label <- data.table::fifelse(
      is.na(guideline_values$guideline_code) |
        !nzchar(guideline_values$guideline_code),
      guideline_values$guideline_name,
      paste0(
        guideline_values$guideline_code,
        " - ",
        guideline_values$guideline_name
      )
    )

    merge(df, guideline_values, by = "result_id", all.x = TRUE)
  }

  # Fetch the data ##############################################################################################################
  if (dbSource == "EQ") {
    ## Fetch data from EQWin #####################################################################################################
    # Connect to EQWin
    if (!is.null(dbCon)) {
      EQWin <- dbCon
    } else {
      EQWin <- AccessConnect(dbPath, silent = TRUE)
      on.exit(DBI::dbDisconnect(EQWin), add = TRUE)
    }

    # Validate existence of standards
    if (!is.null(standard)) {
      standards <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT StdId, StdCode, StdFlag, StdDesc FROM eqstds WHERE StdCode IN ({standard*})",
          .con = EQWin
        )
      )
      if (nrow(standards) == 0) {
        stop(
          "No standards found in the EQWin database with the name '",
          standard,
          "'"
        )
      }
    }

    # Fetch the station and/or parameter list if necessary (locGrp or paramGrp was specified)
    if (!is.null(locGrp)) {
      # Check if the group actually exists
      grp_count <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT COUNT(*) FROM eqgroups WHERE groupname = {locGrp} AND dbtablename = 'eqstns'",
          .con = EQWin
        )
      )[1, 1]
      if (grp_count == 0) {
        stop(
          "The station group '",
          locGrp,
          "' does not exist in the EQWin database"
        )
      } else if (grp_count > 1) {
        stop(
          "There are multiple station groups with the name '",
          locGrp,
          "' in the EQWin database"
        )
      } # otherwise proceed to fetch the locations

      StnIds <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT groupitems FROM eqgroups WHERE groupname = {locGrp} AND dbtablename = 'eqstns'",
          .con = EQWin
        )
      )$groupitems
      StnIds <- strsplit(StnIds, ",")[[1]]
      if (length(StnIds) == 0) {
        stop("No locations found in the station group '", locGrp, "'")
      }
    }
    if (!is.null(paramGrp)) {
      # Check if the group actually exists
      grp_count <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT COUNT(*) FROM eqgroups WHERE groupname = {paramGrp} AND dbtablename = 'eqparams'",
          .con = EQWin
        )
      )[1, 1]
      if (grp_count == 0) {
        stop(
          "The parameter group '",
          paramGrp,
          "' does not exist in the EQWin database"
        )
      } else if (grp_count > 1) {
        stop(
          "There are multiple parameter groups with the name '",
          paramGrp,
          "' in the EQWin database"
        )
      } # otherwise proceed to fetch the parameters

      paramIds <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT groupitems FROM eqgroups WHERE groupname = {paramGrp} AND dbtablename = 'eqparams'",
          .con = EQWin
        )
      )$groupitems
      paramIds <- strsplit(paramIds, ",")[[1]]
      if (length(paramIds) == 0) {
        stop("No parameters found in the parameter group '", paramGrp, "'")
      }
    }

    # Validate existence of parameters and/or locations
    if (!is.null(locations)) {
      StnIds <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT StnId, StnCode FROM eqstns WHERE StnCode IN ({locations*})",
          .con = EQWin
        )
      )
      if (nrow(StnIds) == 0) {
        stop(
          "No locations found in the EQWin database with the names '",
          paste0(locations, collapse = "', '"),
          "'"
        )
      }
      if (nrow(StnIds) < length(locations)) {
        # Find the missing locations and tell the user which ones are missing
        missing <- setdiff(locations, StnIds$StnCode)
        warning(
          "The following locations were not found in the EQWin database: ",
          paste0(missing, collapse = ", ")
        )
      }
      StnIds <- StnIds$StnId
    }

    if (!is.null(parameters)) {
      paramIds <- DBI::dbGetQuery(
        EQWin,
        glue::glue_sql(
          "SELECT ParamId, ParamCode FROM eqparams WHERE ParamCode IN ({parameters*})",
          .con = EQWin
        )
      )
      if (nrow(paramIds) == 0) {
        stop(
          "No parameters found in the EQWin database with the names '",
          paste0(parameters, collapse = "', '"),
          "'"
        )
      }
      if (nrow(paramIds) < length(parameters)) {
        # Find the missing parameters and tell the user which ones are missing
        missing <- setdiff(parameters, paramIds$ParamCode)
        warning(
          "The following parameters were not found in the EQWin database: ",
          paste0(missing, collapse = ", ")
        )
      }
      paramIds <- paramIds$ParamId
    }

    # Note that we don't use glue::glue_sql here because of the #...# for dates in Access, which glue_sql doesn't handle properly!
    sampleIds <- DBI::dbGetQuery(
      EQWin,
      paste0(
        "SELECT eqsampls.StnId, eqsampls.SampleId, eqsampls.CollectDateTime FROM eqsampls INNER JOIN eqcodes ON eqsampls.SampleClass = eqcodes.CodeValue WHERE eqcodes.CodeField = 'eqsampls.SampleClass' AND eqsampls.StnId IN (",
        paste0(StnIds, collapse = ", "),
        ") AND eqsampls.CollectDateTime > #",
        as.character(lubridate::floor_date(start)),
        "# AND eqsampls.CollectDateTime < #",
        as.character(lubridate::ceiling_date(end)),
        "# AND eqcodes.CodeValue <> 'D';"
      )
    )

    if (nrow(sampleIds) == 0) {
      stop("No samples found for the date range and locations specified.")
    }

    results <- DBI::dbGetQuery(
      EQWin,
      paste0(
        "SELECT eqdetail.SampleId, eqdetail.ParamId, eqdetail.Result, eqparams.ParamCode, eqparams.ParamName FROM eqdetail INNER JOIN eqparams ON eqdetail.ParamId = eqparams.ParamId WHERE eqdetail.SampleId IN (",
        paste0(sampleIds$SampleId, collapse = ", "),
        ") AND eqdetail.ParamId IN (",
        paste0(paramIds, collapse = ", "),
        ");"
      )
    )
    if (nrow(results) == 0) {
      stop(
        "No results found for the date range, locations, and parameters specified."
      )
    }

    params <- DBI::dbGetQuery(
      EQWin,
      paste0(
        "SELECT ParamId, ParamName, Units FROM eqparams WHERE ParamId IN (",
        paste0(results$ParamId, collapse = ", "),
        ");"
      )
    )

    samps <- sampleIds[sampleIds$SampleId %in% results$SampleId, ]
    locations <- DBI::dbGetQuery(
      EQWin,
      paste0(
        "SELECT StnId, StnName, StnDesc FROM eqstns WHERE StnId IN (",
        paste0(samps$StnId, collapse = ", "),
        ");"
      )
    )
    samps_locs <- merge(locations, samps)

    data <- merge(
      results[, c("SampleId", "ParamId", "Result")],
      samps_locs[, c("SampleId", "StnId", "CollectDateTime")]
    )
    data <- merge(data, params)
    data <- merge(data, locations)
    data <- data[, -which(names(data) %in% c("StnId"))] # Drop unnecessary column   ! Note that this leaves some columns that are not output from the aquacache data fetch; thse are only for adding standard values to the plot and aquacache will need to work differently.
    names(data) <- c(
      "ParamId",
      "SampleId",
      "result",
      "datetime",
      "param_name",
      "units",
      "location",
      "location_name"
    )

    # Now add the result_condition and result_condition_value columns
    # Sometimes the "." is a "," in the result, so we need to replace it
    data$result <- gsub(",", ".", data$result)
    # result_condition should get < DL, > DL, or NA depending on if '<' or '>' show up in columns 'result'
    suppressWarnings(
      # Warning suppression to avoid warnings about NAs introduced by coercion
      data$result_condition <- data.table::fifelse(
        grepl("<", data$result),
        "< DL",
        data.table::fifelse(grepl(">", data$result), "> DL", NA)
      )
    )
    # result_condition_value should get the numeric portion of the string in 'result' only if '<' or '>' show up in columns 'result'
    # Suppress warnings about NAs introduced by coercion, which will happen for rows where there is no '<' or '>' in the result and is ok
    data$result_condition_value <- suppressWarnings(
      data.table::fifelse(
        grepl("<", data$result),
        as.numeric(gsub("<", "", data$result)),
        data.table::fifelse(
          grepl(">", data$result),
          as.numeric(gsub(">", "", data$result)),
          NA
        )
      )
    )
    # turn column 'result' to a numeric, which will remove the '<' and '>' characters
    data$result <- suppressWarnings(as.numeric(data$result))

    # Check encoding and if necessary convert to UTF-8, otherwise plotly gets grumpy
    locale_info <- Sys.getlocale("LC_CTYPE")
    encoding <- sub(".*\\.([^@]+).*", "\\1", locale_info)
    for (i in 1:ncol(data)) {
      if (inherits(data[, i], "character")) {
        tryCatch(
          {
            grepl("[^\x01-\x7F]", data[[i]])
          },
          warning = function(w) {
            if (encoding != "utf8") {
              data[, i] <<- iconv(data[, i], from = encoding, to = "UTF-8")
            }
          }
        )
      }
    }

    # Pull in standards from EQWin if necessary. This may involve calculations and could take some time!
    if (!is.null(standard)) {
      stdVals <- DBI::dbGetQuery(
        EQWin,
        paste0(
          "SELECT StdId, ParamId, MaxVal AS std_max, MinVal AS std_min FROM eqstdval WHERE StdId = ",
          standards$StdId,
          " AND ParamId IN (",
          paste0(unique(results$ParamId), collapse = ", "),
          ");"
        )
      )
      data <- merge(data, stdVals, all.x = TRUE)

      # Now for rows where the std_max or std_min starts with "=" we need to calculate it and replace with the calculated value

      # Identify rows where std_max and std_min start with "="
      std_max_eq_idx <- which(!is.na(data$std_max) & grepl("^=", data$std_max))
      std_min_eq_idx <- which(!is.na(data$std_min) & grepl("^=", data$std_min))

      # Extract CalcCodes by removing "="
      data$CalcCode_std_max <- NA_character_
      data$CalcCode_std_min <- NA_character_

      data$CalcCode_std_max[std_max_eq_idx] <- sub(
        "^=",
        "",
        data$std_max[std_max_eq_idx]
      )
      data$CalcCode_std_min[std_min_eq_idx] <- sub(
        "^=",
        "",
        data$std_min[std_min_eq_idx]
      )

      # Combine all CalcCodes and get unique values
      all_calc_codes <- unique(c(
        data$CalcCode_std_max[std_max_eq_idx],
        data$CalcCode_std_min[std_min_eq_idx]
      ))
      all_calc_codes <- all_calc_codes[!is.na(all_calc_codes)]

      if (length(all_calc_codes) > 0) {
        # Fetch CalcId for all unique CalcCodes in one query
        query <- paste0(
          "SELECT CalcCode, CalcId FROM eqcalcs WHERE CalcCode IN (",
          paste0("'", all_calc_codes, "'", collapse = ", "),
          ");"
        )
        code_to_calcid_df <- DBI::dbGetQuery(EQWin, query)

        # Create a lookup table for CalcCode to CalcId
        code_to_calcid <- stats::setNames(
          code_to_calcid_df$CalcId,
          code_to_calcid_df$CalcCode
        )

        # Map CalcCodes to CalcIds in data
        data$CalcId_std_max <- NA_integer_
        data$CalcId_std_min <- NA_integer_

        data$CalcId_std_max[
          std_max_eq_idx
        ] <- code_to_calcid[data$CalcCode_std_max[std_max_eq_idx]]
        data$CalcId_std_min[
          std_min_eq_idx
        ] <- code_to_calcid[data$CalcCode_std_min[std_min_eq_idx]]

        # Prepare data frames for std_max and std_min calculations
        if (length(std_max_eq_idx) > 0) {
          std_max_df <- data.frame(
            idx = std_max_eq_idx,
            CalcId = data$CalcId_std_max[std_max_eq_idx],
            SampleId = data$SampleId[std_max_eq_idx],
            std_type = "std_max",
            stringsAsFactors = FALSE
          )
        } else {
          std_max_df <- data.frame()
        }

        if (length(std_min_eq_idx) > 0) {
          std_min_df <- data.frame(
            idx = std_min_eq_idx,
            CalcId = data$CalcId_std_min[std_min_eq_idx],
            SampleId = data$SampleId[std_min_eq_idx],
            std_type = "std_min",
            stringsAsFactors = FALSE
          )
        } else {
          std_min_df <- data.frame()
        }

        # Combine both data frames
        combined_df <- rbind(std_max_df, std_min_df)

        # Get unique combinations of CalcId and SampleId to minimize EQWinStd calls
        unique_combinations <- unique(combined_df[, c("CalcId", "SampleId")])

        # Initialize a data frame to store EQWinStd results
        EQWinStd_result <- data.frame()

        # Process each unique CalcId separately
        for (calc_id in unique(unique_combinations$CalcId)) {
          # Get SampleIds for this CalcId
          sample_ids <- unique_combinations$SampleId[
            unique_combinations$CalcId == calc_id
          ]

          # Call EQWinStd for this CalcId and vector of SampleIds
          result_list <- suppressWarnings(EQWinStd(
            CalcIds = calc_id,
            SampleIds = sample_ids,
            con = EQWin
          ))

          # Extract the result data frame
          result_df <- result_list[[as.character(calc_id)]]

          # Add CalcId column
          result_df$CalcId <- calc_id

          # Append to EQWinStd_result
          EQWinStd_result <- rbind(EQWinStd_result, result_df)
        }

        # Merge the results back to the combined_df
        merged_df <- merge(
          combined_df,
          EQWinStd_result,
          by = c("CalcId", "SampleId"),
          all.x = TRUE
        )

        # Assign the calculated values back to data$std_max and data$std_min
        data$std_max[merged_df$idx[
          merged_df$std_type == "std_max"
        ]] <- merged_df$Value[merged_df$std_type == "std_max"]
        data$std_min[merged_df$idx[
          merged_df$std_type == "std_min"
        ]] <- merged_df$Value[merged_df$std_type == "std_min"]
      }

      # Convert columns to numeric
      data$std_max <- as.numeric(data$std_max)
      data$std_min <- as.numeric(data$std_min)
    }
  } else {
    # dbSource == "AC"

    # Fetch data from aquacache ##################################################################################################
    # Connect to AC
    if (!is.null(dbCon)) {
      AC <- dbCon
    } else {
      AC <- AquaConnect(silent = TRUE)
      on.exit(DBI::dbDisconnect(AC), add = TRUE)
    }

    if (!is.null(sub_locations)) {
      if (length(sub_locations) != length(locations)) {
        stop(
          "The length of 'sub_locations' must match the length of 'locations'"
        )
      }
    }

    if (!is.null(sample_ids)) {
      sample_ids <- unique(suppressWarnings(as.numeric(sample_ids)))
      sample_ids <- sample_ids[!is.na(sample_ids)]
      if (length(sample_ids) == 0) {
        stop("No valid AquaCache sample_ids were supplied.")
      }
    }

    # Validate existence of parameters and/or locations
    if (!is.null(locations)) {
      if (inherits(locations, "character")) {
        query <- paste0(
          "SELECT location_id, location_code AS location, alias, name, name_fr FROM public.locations WHERE LOWER(location_code) IN (LOWER('",
          paste0(locations, collapse = "'), LOWER('"),
          "')) ",
          "OR LOWER(alias) IN (LOWER('",
          paste0(locations, collapse = "'), LOWER('"),
          "')) ",
          "OR LOWER(name) IN (LOWER('",
          paste0(locations, collapse = "'), LOWER('"),
          "'))",
          "OR LOWER(name_fr) IN (LOWER('",
          paste0(locations, collapse = "'), LOWER('"),
          "')) "
        )
      } else {
        query <- paste0(
          "SELECT location_id, location_code AS location, alias, name, name_fr FROM public.locations WHERE location_id IN (",
          paste0(locations, collapse = ", "),
          ");"
        )
      }

      locIds <- DBI::dbGetQuery(AC, query)
      if (nrow(locIds) == 0) {
        stop(
          "No locations found in the aquacache with the names or codes '",
          paste0(locations, collapse = "', '"),
          "'"
        )
      }
      if (nrow(locIds) < length(locations)) {
        # Find the missing locations and tell the user which ones are missing;
        combined_locIds <- unique(c(
          locIds$location_id,
          locIds$location,
          locIds$alias,
          locIds$name,
          locIds$name_fr
        ))
        missing <- setdiff(locations, combined_locIds)

        # Find the element's index and remove it from locations and sub_locations (if not null)

        missing_idx <- which(locations %in% missing)
        locations <- locations[-missing_idx]
        if (!is.null(sub_locations)) {
          sub_locations <- sub_locations[-missing_idx]
        }

        if (inherits(locations, "character")) {
          warning(
            "The following locations were not found in the aquacache despite searching the 'location_code', 'alias', 'name', and 'name_fr' columns of table 'locations': ",
            paste0(missing, collapse = ", "),
            ". Moving on without that location (and sub-location if applicable)."
          )
        } else {
          warning(
            "The following locations were not found in the aquacache table 'locations': ",
            paste0(missing, collapse = ", "),
            ". Moving on without that location (and sub-location if applicable)"
          )
        }
      }
    } else if (!is.null(sample_ids)) {
      locIds <- DBI::dbGetQuery(
        AC,
        paste0(
          "SELECT DISTINCT l.location_id, l.location_code AS location,",
          " l.alias, l.name, l.name_fr",
          " FROM public.locations AS l",
          " INNER JOIN discrete.samples AS s ON l.location_id = s.location_id",
          " WHERE s.sample_id IN (",
          paste0(sample_ids, collapse = ", "),
          ");"
        )
      )
      if (nrow(locIds) == 0) {
        stop("No locations were found for the supplied AquaCache sample_ids.")
      }
    }

    if (!is.null(sub_locations)) {
      query <- paste0(
        "SELECT sub_location_id, sub_location_name, sub_location_name_fr FROM public.sub_locations WHERE ",
        "LOWER(sub_location) IN (LOWER('",
        paste0(sub_locations, collapse = "'), LOWER('"),
        "')) ",
        "OR LOWER(sub_location_name) IN (LOWER('",
        paste0(sub_locations, collapse = "'), LOWER('"),
        "'))",
        "OR LOWER(sub_location_name_fr) IN (LOWER('",
        paste0(sub_locations, collapse = "'), LOWER('"),
        "')) "
      )

      subLocIds <- DBI::dbGetQuery(AC, query)
      if (nrow(subLocIds) == 0) {
        warning(
          "You specified sub_locations but none were found in the aquacache database. Ignoring sub_locations."
        )
      }
      if (nrow(subLocIds) < length(sub_locations)) {
        # Find the missing sub-locations and tell the user which ones are missing
        combined_subLocIds <- unique(c(
          subLocIds$sub_location_id,
          subLocIds$sub_location,
          subLocIds$name,
          subLocIds$name_fr
        ))
        missing <- setdiff(sub_locations, combined_subLocIds)
        if (inherits(sub_locations, "character")) {
          warning(
            "The following sub-locations were not found in the aquacache despite searching the 'sub_location', 'name', and 'name_fr' columns of table 'sub_locations': ",
            paste0(missing, collapse = ", ")
          )
        } else {
          warning(
            "The following sub-locations were not found in the aquacache table 'sub_locations': ",
            paste0(missing, collapse = ", ")
          )
        }
      }
    } else {
      subLocIds <- data.frame()
    }

    if (!is.null(parameters)) {
      if (inherits(parameters, "character")) {
        query <- paste0(
          "SELECT p.parameter_id, p.param_name, p.param_name_fr
           FROM public.parameters p WHERE ",
          "LOWER(p.param_name) IN (LOWER('",
          paste0(parameters, collapse = "'), LOWER('"),
          "')) ",
          "OR LOWER(p.param_name_fr) IN (LOWER('",
          paste0(parameters, collapse = "'), LOWER('"),
          "'))"
        )
      } else {
        query <- paste0(
          "SELECT p.parameter_id, p.param_name, p.param_name_fr
           FROM public.parameters p WHERE p.parameter_id IN (",
          paste0(parameters, collapse = ", "),
          ");"
        )
      }

      paramIds <- DBI::dbGetQuery(AC, query)
      if (nrow(paramIds) == 0) {
        stop(
          "No parameters found in the aquacache with the names '",
          paste0(parameters, collapse = "', '"),
          "'"
        )
      }
      if (nrow(paramIds) < length(parameters)) {
        # Find the missing parameters and tell the user which ones are missing
        combined_paramIds <- unique(c(
          paramIds$parameter_id,
          paramIds$param_name,
          paramIds$param_name_fr
        ))
        missing <- setdiff(parameters, combined_paramIds)
        if (inherits(parameters, "character")) {
          warning(
            "The following parameters were not found in the aquacache despite searching the 'param_name' and 'param_name_fr' columns of table 'parameters': ",
            paste0(missing, collapse = ", ")
          )
        } else {
          warning(
            "The following parameters were not found in the aquacache table 'parameters': ",
            paste0(missing, collapse = ", ")
          )
        }
      }
    } else if (!is.null(sample_ids)) {
      paramIds <- DBI::dbGetQuery(
        AC,
        paste0(
          "SELECT DISTINCT p.parameter_id, p.param_name, p.param_name_fr",
          " FROM public.parameters AS p",
          " INNER JOIN discrete.results AS r ON p.parameter_id = r.parameter_id",
          " WHERE r.sample_id IN (",
          paste0(sample_ids, collapse = ", "),
          ");"
        )
      )
      if (nrow(paramIds) == 0) {
        stop("No parameters were found for the supplied AquaCache sample_ids.")
      }
    }

    # Bind selections so broad queries do not generate literal IN lists.
    query_params <- list()
    bind_query_value <- function(value) {
      query_params[[length(query_params) + 1L]] <<- value
      paste0("$", length(query_params))
    }
    integer_set_clause <- function(column_sql, values) {
      values <- unique(suppressWarnings(as.integer(values)))
      values <- values[!is.na(values)]
      placeholder <- bind_query_value(paste0(
        "{",
        paste(values, collapse = ","),
        "}"
      ))
      paste0(column_sql, " = ANY(", placeholder, "::integer[])")
    }
    selected_value_clause <- function(values, id_sql, label_sql) {
      if (is.null(values) || length(values) == 0L) {
        return(NULL)
      }
      values <- values[!is.na(values) & nzchar(as.character(values))]
      if (length(values) == 0L) {
        return(NULL)
      }

      numeric_values <- suppressWarnings(as.numeric(as.character(values)))
      if (all(!is.na(numeric_values))) {
        return(integer_set_clause(id_sql, numeric_values))
      }

      placeholder <- bind_query_value(jsonlite::toJSON(
        as.character(values),
        auto_unbox = FALSE
      ))
      paste0(
        "LOWER(",
        label_sql,
        ") IN (SELECT LOWER(value) FROM jsonb_array_elements_text(",
        placeholder,
        "::jsonb))"
      )
    }

    sample_filters <- c(
      integer_set_clause("s.location_id", locIds$location_id),
      paste0("s.datetime > ", bind_query_value(start)),
      paste0("s.datetime < ", bind_query_value(end))
    )
    result_filters <- integer_set_clause(
      "r.parameter_id",
      paramIds$parameter_id
    )

    if (!is.null(sample_ids)) {
      sample_filters <- c(
        sample_filters,
        integer_set_clause("s.sample_id", sample_ids)
      )
    }

    if (!is.null(sub_locations) && nrow(subLocIds) > 0L) {
      location_sub_location_pairs <- data.table::data.table(
        location_id = locIds$location_id,
        sub_location_id = data.table::fifelse(
          is.na(subLocIds$sub_location_id),
          -1L,
          subLocIds$sub_location_id
        )
      )
      pair_placeholder <- bind_query_value(jsonlite::toJSON(
        location_sub_location_pairs,
        dataframe = "rows",
        auto_unbox = TRUE
      ))
      sample_filters <- c(
        sample_filters,
        paste0(
          "EXISTS (",
          "SELECT 1 FROM jsonb_to_recordset(",
          pair_placeholder,
          "::jsonb) AS selected(location_id integer, sub_location_id integer) ",
          "WHERE selected.location_id = s.location_id ",
          "AND selected.sub_location_id = COALESCE(s.sub_location_id, -1))"
        )
      )
    }

    metadata_filters <- c(
      selected_value_clause(
        sub_location_ids,
        "s.sub_location_id",
        "sl.sub_location_name"
      ),
      selected_value_clause(media, "s.media_id", "mt.media_type"),
      selected_value_clause(
        sample_types,
        "s.sample_type_id",
        "st.sample_type"
      ),
      selected_value_clause(
        collection_methods,
        "s.collection_method_id",
        "cm.collection_method"
      ),
      selected_value_clause(
        result_types,
        "r.result_type_id",
        "rt.result_type"
      ),
      selected_value_clause(
        sample_fractions,
        "r.sample_fraction_id",
        "sf.sample_fraction"
      ),
      selected_value_clause(
        result_value_types,
        "r.result_value_type_id",
        "rvt.result_value_type"
      ),
      selected_value_clause(
        reporting_bases,
        "r.reporting_basis_id",
        "rs.reporting_basis"
      ),
      selected_value_clause(
        result_speciations,
        "r.result_speciation_id",
        "spec.result_speciation"
      ),
      selected_value_clause(
        result_targets,
        "r.result_target_id",
        "target.result_target"
      )
    )
    result_filters <- c(
      result_filters,
      selected_value_clause(
        endpoint_modes,
        "r.endpoint_mode",
        "r.endpoint_mode"
      )
    )
    if (!is.null(endpoint_ph) && length(endpoint_ph)) {
      ph <- suppressWarnings(as.numeric(endpoint_ph))
      if (any(!is.finite(ph))) {
        stop("Endpoint pH filters must be finite numbers.")
      }
      placeholder <- bind_query_value(jsonlite::toJSON(ph, auto_unbox = FALSE))
      result_filters <- c(
        result_filters,
        paste0(
          "r.endpoint_ph IN (SELECT value::numeric FROM jsonb_array_elements_text(",
          placeholder,
          "::jsonb))"
        )
      )
    }
    if (!is.null(analysis_conditions)) {
      conditions <- AquaCache::normalizeAnalysisConditions(analysis_conditions)
      placeholder <- bind_query_value(conditions)
      result_filters <- c(
        result_filters,
        paste0("r.analysis_conditions = ", placeholder, "::jsonb")
      )
    }
    if (!isTRUE(include_blanks)) {
      metadata_filters <- c(
        metadata_filters,
        "(st.sample_type IS NULL OR st.sample_type !~* 'blank')"
      )
    }
    if (identical(duplicate_action, "hide")) {
      metadata_filters <- c(
        metadata_filters,
        "(st.sample_type IS NULL OR st.sample_type !~* 'duplicate|replicate')"
      )
    }

    season_filter_ranges <- season_ranges
    if (is.data.frame(season_filter_ranges)) {
      season_filter_ranges <- split(
        season_filter_ranges,
        seq_len(nrow(season_filter_ranges))
      )
    }
    if (!is.null(season_filter_ranges) && length(season_filter_ranges) > 0L) {
      season_filter_ranges <- lapply(season_filter_ranges, function(range) {
        dates <- suppressWarnings(as.Date(unlist(range)))
        dates <- dates[!is.na(dates)]
        if (length(dates) < 2L) {
          return(NULL)
        }
        as.integer(lubridate::yday(dates[seq_len(2L)]))
      })
      season_filter_ranges <- Filter(Negate(is.null), season_filter_ranges)
    }
    if (length(season_filter_ranges) > 0L) {
      datetime_sql <- if (isTRUE(target_datetime)) {
        "s.target_datetime"
      } else {
        "s.datetime"
      }
      season_clauses <- vapply(
        season_filter_ranges,
        function(range) {
          start_doy <- bind_query_value(range[[1]])
          end_doy <- bind_query_value(range[[2]])
          day_sql <- paste0("EXTRACT(DOY FROM ", datetime_sql, ")")
          if (range[[1]] <= range[[2]]) {
            paste0("(", day_sql, " BETWEEN ", start_doy, " AND ", end_doy, ")")
          } else {
            paste0(
              "(",
              day_sql,
              " >= ",
              start_doy,
              " OR ",
              day_sql,
              " <= ",
              end_doy,
              ")"
            )
          }
        },
        character(1)
      )
      sample_filters <- c(
        sample_filters,
        paste0("(", paste(season_clauses, collapse = " OR "), ")")
      )
    }

    unit_sql <- ac_parameter_unit_select_sql(
      AC,
      "pairs",
      "units",
      matrix_state_alias = "pairs"
    )
    # Restrict samples and results under the caller's RLS policies before the
    # display joins. Resolve units once per parameter and matrix state in scope.
    samp_query <- paste0(
      "WITH selected_samples AS MATERIALIZED (
         SELECT s.sample_id, s.location_id, s.sub_location_id, s.media_id,
                s.depth_height_m, s.datetime, s.target_datetime,
                s.collection_method_id, s.sample_type_id, s.grade_type_id,
                s.approval_type_id
         FROM discrete.samples AS s
         WHERE ",
      paste(sample_filters, collapse = "\n           AND "),
      "
       ), selected_results AS MATERIALIZED (
         SELECT r.result_id, r.sample_id, r.parameter_id, r.result_type_id,
                r.result, r.result_condition_id, r.result_condition_value,
                r.result_value_type_id, r.sample_fraction_id, r.reporting_basis_id,
                r.result_speciation_id, r.result_target_id, r.endpoint_mode,
                r.endpoint_ph, r.analysis_conditions, r.analysis_conditions_key,
                r.matrix_state_id, r.lab_report_no, r.lab_sample_no,
                r.grade_type_id, r.approval_type_id,
                CASE WHEN r.result_type_id = (SELECT result_type_id FROM discrete.result_types
                                             WHERE result_type='aquacache')
                     THEN to_jsonb(r)->>'derived_from' END AS derived_from
         FROM selected_samples AS s
         INNER JOIN discrete.results AS r ON r.sample_id = s.sample_id
         WHERE ",
      paste(result_filters, collapse = "\n           AND "),
      "
       ), result_units AS MATERIALIZED (
         SELECT pairs.parameter_id, pairs.matrix_state_id, ",
      unit_sql,
      "
         FROM (
           SELECT DISTINCT parameter_id, matrix_state_id FROM selected_results
           WHERE matrix_state_id IS NOT NULL
         ) AS pairs
       )
       SELECT
         r.result_id,
         r.sample_id,
         r.parameter_id,
         r.result_type_id AS result_type_id,
         r.result,
         r.result_condition_id AS result_condition,
         r.result_condition_value,
         r.result_value_type_id AS result_value_type_id,
         r.sample_fraction_id,
         r.reporting_basis_id, r.result_speciation_id, r.result_target_id,
         r.endpoint_mode, r.endpoint_ph, r.analysis_conditions, r.analysis_conditions_key,
         spec.result_speciation, target.result_target,
         r.matrix_state_id,
         rt.result_type,
         r.derived_from,
         rc.result_condition AS result_condition_label,
         rvt.result_value_type,
         sf.sample_fraction,
         rs.reporting_basis,
         ms.matrix_state_name AS matrix_state,
         s.location_id,
         sl.sub_location_name,
         sl.sub_location_name_fr,
         s.sub_location_id,
         s.media_id,
         mt.media_type,
         mt.media_type_fr,
         s.depth_height_m,
         s.datetime,
         s.target_datetime,
         replicate_group.replicate_group_id,
         replicate_group.replicate_group_count,
         s.collection_method_id AS collection_method_id,
         cm.collection_method,
         s.sample_type_id AS sample_type_id,
         st.sample_type,
         gt.grade_type_description,
         gt.grade_type_description_fr,
         at.approval_type_description,
         at.approval_type_description_fr,
         qualifiers.qualifier_type_description,
         qualifiers.qualifier_type_description_fr,
         r.lab_report_no,
         r.lab_sample_no,
         r.grade_type_id AS result_grade_id,
         result_grade.grade_type_code AS result_grade_code,
         result_grade.grade_type_description AS result_grade_description,
         result_grade.grade_type_description_fr AS result_grade_description_fr,
         r.approval_type_id AS result_approval_id,
         result_approval.approval_type_code AS result_approval_code,
         result_approval.approval_type_description AS result_approval_description,
         result_approval.approval_type_description_fr AS result_approval_description_fr,
         rat.aggregation_type,
         ra.calculation_version,
         ra.calculation_arguments::text AS calculation_arguments,
         ra.expected_count,
         l.location_code AS location,
         l.alias,
         l.name,
         l.name_fr,
         p.param_name,
         COALESCE(NULLIF(p.param_name_fr, ''), p.param_name) AS param_name_fr,
         u.units
       FROM selected_results AS r
       INNER JOIN selected_samples AS s ON r.sample_id = s.sample_id
       LEFT JOIN result_units AS u
         ON u.parameter_id = r.parameter_id AND u.matrix_state_id = r.matrix_state_id
       LEFT JOIN LATERAL (
         SELECT
           min(sgm.sample_group_id) AS replicate_group_id,
           count(*)::integer AS replicate_group_count
         FROM discrete.sample_group_members AS sgm
         INNER JOIN discrete.sample_groups AS sg
           ON sg.sample_group_id = sgm.sample_group_id
         WHERE sgm.sample_id = s.sample_id
           AND sg.group_type = 'replicate_set'
           AND sg.active
       ) AS replicate_group ON TRUE
       INNER JOIN public.locations AS l ON s.location_id = l.location_id
       INNER JOIN public.parameters AS p ON r.parameter_id = p.parameter_id
       LEFT JOIN public.media_types AS mt ON s.media_id = mt.media_id
       LEFT JOIN discrete.collection_methods AS cm
         ON s.collection_method_id = cm.collection_method_id
       LEFT JOIN discrete.sample_types AS st
         ON s.sample_type_id = st.sample_type_id
       LEFT JOIN public.grade_types AS gt ON s.grade_type_id = gt.grade_type_id
       LEFT JOIN public.approval_types AS at
         ON s.approval_type_id = at.approval_type_id
       LEFT JOIN public.grade_types AS result_grade
         ON r.grade_type_id = result_grade.grade_type_id
       LEFT JOIN public.approval_types AS result_approval
         ON r.approval_type_id = result_approval.approval_type_id
       LEFT JOIN LATERAL (
         SELECT
           STRING_AGG(
             qt.qualifier_type_description,
             '; ' ORDER BY qt.qualifier_type_id
           ) AS qualifier_type_description,
           STRING_AGG(
             COALESCE(
               qt.qualifier_type_description_fr,
               qt.qualifier_type_description
             ),
             '; ' ORDER BY qt.qualifier_type_id
           ) AS qualifier_type_description_fr
         FROM discrete.sample_qualifiers AS sq
         INNER JOIN public.qualifier_types AS qt
           ON sq.qualifier_type_id = qt.qualifier_type_id
         WHERE sq.sample_id = s.sample_id
       ) AS qualifiers ON TRUE
       LEFT JOIN public.sub_locations AS sl
         ON s.sub_location_id = sl.sub_location_id
       LEFT JOIN discrete.result_types AS rt
         ON r.result_type_id = rt.result_type_id
       LEFT JOIN discrete.result_conditions AS rc
         ON r.result_condition_id = rc.result_condition_id
       LEFT JOIN discrete.sample_fractions AS sf
         ON r.sample_fraction_id = sf.sample_fraction_id
       LEFT JOIN discrete.reporting_bases AS rs
         ON r.reporting_basis_id = rs.reporting_basis_id
       LEFT JOIN discrete.result_speciations spec ON spec.result_speciation_id = r.result_speciation_id
       LEFT JOIN discrete.result_targets target ON target.result_target_id = r.result_target_id
       LEFT JOIN discrete.result_value_types AS rvt
         ON r.result_value_type_id = rvt.result_value_type_id
       LEFT JOIN public.matrix_states AS ms
         ON r.matrix_state_id = ms.matrix_state_id
       LEFT JOIN discrete.result_aggregations AS ra
         ON r.result_id = ra.result_id
       LEFT JOIN discrete.result_aggregation_types AS rat
         ON ra.result_aggregation_type_id = rat.result_aggregation_type_id
       WHERE ",
      paste(c("TRUE", metadata_filters), collapse = "\n         AND "),
      ";"
    )

    samples <- DBI::dbGetQuery(AC, samp_query, params = query_params)
    samples <- select_result_origin(samples, result_origin)

    if (any(samples$replicate_group_count > 1L)) {
      ambiguous_sample_ids <- unique(samples$sample_id[
        samples$replicate_group_count > 1L
      ])
      stop(
        "A sample belongs to more than one active replicate set: ",
        paste(ambiguous_sample_ids, collapse = ", "),
        ". Resolve the sample-group memberships before plotting."
      )
    }
    samples$replicate_group_count <- NULL

    if (nrow(samples) == 0) {
      stop(
        "No results were found matching the requested locations, parameters, date range, and filters."
      )
    }

    # Location and parameter metadata are already present from the joined query.
    samples <- samples[, -which(names(samples) == "location_id")]

    # Merge columns for location name and sub_location name (where not null)
    if (lang == "en") {
      samples$name <- data.table::fifelse(
        is.na(samples$sub_location_name),
        samples$name,
        paste0(samples$name, " - ", samples$sub_location_name)
      )
    } else {
      samples$name <- data.table::fifelse(
        is.na(samples$sub_location_name_fr),
        samples$name_fr,
        paste0(samples$name_fr, " - ", samples$sub_location_name_fr)
      )
    }

    #Swap the datetime columns if target_datetime is TRUE
    if (target_datetime) {
      names(samples)[names(samples) == "datetime"] <- "actual_datetime"
      names(samples)[names(samples) == "target_datetime"] <- "datetime"
      names(samples)[names(samples) == "actual_datetime"] <- "target_datetime"
    }

    samples <- filter_discrete_seasons(samples, season_ranges, "datetime")
    if (nrow(samples) == 0) {
      stop(
        "No samples were found within the requested seasonal day-of-year ranges."
      )
    }

    data <- samples
    chemistry_data <- data[,
      c(
        intersect("derived_from", names(data)), chemistry_identity_columns(),
        "result_speciation",
        "result_target",
        "analysis_conditions"
      ),
      drop = FALSE
    ]

    # Now make result_condition column understandable
    #result_condition should get < DL, > DL, or NA depending on if 1 or 2 show up in column 'result_condition'
    result_condition_id <- suppressWarnings(as.integer(data$result_condition))
    data$result_condition <- data.table::fifelse(
      result_condition_id == 1,
      "< DL",
      data.table::fifelse(result_condition_id == 2, "> DL", NA)
    )

    # Retain columns depending on if 'fr' or 'en', rename cols to match EQWin output
    if (lang == "fr") {
      data <- data[, c(
        "result",
        "result_id",
        "sample_id",
        "replicate_group_id",
        "parameter_id",
        "target_datetime",
        "datetime",
        "param_name_fr",
        "units",
        "location",
        "name",
        "result_condition",
        "result_condition_value",
        "media_type_fr",
        "result_type",
        "sample_type",
        "collection_method",
        "sample_fraction",
        "reporting_basis",
        "result_value_type",
        "matrix_state",
        "grade_type_description_fr",
        "approval_type_description_fr",
        "qualifier_type_description_fr",
        "lab_report_no",
        "lab_sample_no",
        "result_grade_id",
        "result_grade_code",
        "result_grade_description_fr",
        "result_approval_id",
        "result_approval_code",
        "result_approval_description_fr",
        "aggregation_type",
        "calculation_version",
        "calculation_arguments",
        "expected_count"
      )]
      names(data) <- c(
        "result",
        "result_id",
        "sample_id",
        "replicate_group_id",
        "parameter_id",
        "target_datetime",
        "datetime",
        "param_name",
        "units",
        "location",
        "location_name",
        "result_condition",
        "result_condition_value",
        "media_type",
        "result_type",
        "sample_type",
        "collection_method",
        "sample_fraction",
        "reporting_basis",
        "result_value_type",
        "matrix_state",
        "grade_type_description",
        "approval_type_description",
        "qualifier_type_description",
        "lab_report_no",
        "lab_sample_no",
        "result_grade_id",
        "result_grade_code",
        "result_grade_description",
        "result_approval_id",
        "result_approval_code",
        "result_approval_description",
        "aggregation_type",
        "calculation_version",
        "calculation_arguments",
        "expected_count"
      )
    } else {
      data <- data[, c(
        "result",
        "result_id",
        "sample_id",
        "replicate_group_id",
        "parameter_id",
        "target_datetime",
        "datetime",
        "param_name",
        "units",
        "location",
        "name",
        "result_condition",
        "result_condition_value",
        "media_type",
        "result_type",
        "sample_type",
        "collection_method",
        "sample_fraction",
        "reporting_basis",
        "result_value_type",
        "matrix_state",
        "grade_type_description",
        "approval_type_description",
        "qualifier_type_description",
        "lab_report_no",
        "lab_sample_no",
        "result_grade_id",
        "result_grade_code",
        "result_grade_description",
        "result_approval_id",
        "result_approval_code",
        "result_approval_description",
        "aggregation_type",
        "calculation_version",
        "calculation_arguments",
        "expected_count"
      )]
      names(data) <- c(
        "result",
        "result_id",
        "sample_id",
        "replicate_group_id",
        "parameter_id",
        "target_datetime",
        "datetime",
        "param_name",
        "units",
        "location",
        "location_name",
        "result_condition",
        "result_condition_value",
        "media_type",
        "result_type",
        "sample_type",
        "collection_method",
        "sample_fraction",
        "reporting_basis",
        "result_value_type",
        "matrix_state",
        "grade_type_description",
        "approval_type_description",
        "qualifier_type_description",
        "lab_report_no",
        "lab_sample_no",
        "result_grade_id",
        "result_grade_code",
        "result_grade_description",
        "result_approval_id",
        "result_approval_code",
        "result_approval_description",
        "aggregation_type",
        "calculation_version",
        "calculation_arguments",
        "expected_count"
      )
    }

    data[names(chemistry_data)] <- chemistry_data
    # Facets/series carry analytical identity through every plot statistic.
    # No automatic conversion between as N/as NO3 or dry/wet bases is implied.
    labels <- chemistry_result_labels(data)
    data$parameter_name <- data$param_name
    data$param_name <- htmltools::htmlEscape(ifelse(
      nzchar(labels),
      paste0(data$param_name, " [", labels, "]"),
      data$param_name
    ))

    if (!is.null(guidelines)) {
      guidelines <- tolower(guidelines)
      data <- add_ac_guideline_values(AC, data, guidelines)
    }

    if (duplicate_action == "average") {
      # Keep the representative row stable when the database query plan changes.
      data <- data[order(data$datetime, data$sample_id, data$result_id), ]
      data$.qaqc_sample_ids <- lapply(data$sample_id, function(id) id)
      data$.component_result_ids <- lapply(data$result_id, function(id) id)
      data <- average_discrete_duplicates(data)
    }
  }

  # Plot the data ####################################################################################################

  if (log) {
    if (any(data[!is.na(data$result), "result"] <= 0)) {
      warning(
        "Some values are <= 0 and cannot be log-transformed. These values will be removed to keep your requested log transformation."
      )
      data <- data[data$result > 0, ]
    }
  }

  create_facet_plot <- function(data, facet_by, targ_dt, loc_code) {
    color_by <- if (facet_by == "param_name") {
      if (loc_code %in% c('code', 'codeName')) "location" else "location_name"
    } else {
      "param_name"
    }

    color_levels <- unique(as.character(data[[color_by]]))
    if (dbSource == "AC" && color_by == "param_name") {
      # Assign colors by label when location panels compare parameters.
      color_levels <- sort(color_levels, na.last = TRUE)
    }
    data[[color_by]] <- factor(data[[color_by]], levels = color_levels)

    # Split data based on the facet_by column
    df_list <- split(data, data[[facet_by]])

    # Define custom color scale
    if (colorblind) {
      palette <- c(
        "#000000",
        "#E69F00",
        "#56B4E9",
        "#009E73",
        "#F0E442",
        "#0072B2",
        "#D55E00",
        "#CC79A7",
        "#E41A1C",
        "#377EB8",
        "#4DAF4A",
        "#984EA3"
      )
    } else {
      palette <- c(
        "#FF0000",
        "#00FF00",
        "#0000FF",
        "#FFFF00",
        "#FF00FF",
        "#00FFFF",
        "#FFA500",
        "#800080",
        "#008000",
        "#000080",
        "#FFC0CB",
        "#808080"
      )
    }

    custom_colors <- grDevices::colorRampPalette(palette)(length(color_levels))

    # Create a plot for each facet
    plots <- lapply(seq_along(df_list), function(i) {
      facet_value <- names(df_list)[i]
      df <- df_list[[facet_value]]
      conditions <- df[is.na(df$result), ] # Isolate the rows that are < DL or > DL
      df <- df[!is.na(df$result), ]

      if (i == 1) {
        # Add entries for parameter/location_name which show up elsewhere in 'data' but not in facet 1
        missing <- setdiff(color_levels, unique(as.character(df[[color_by]])))
        for (m in missing) {
          m_val <- as.character(m)
          if (color_by %in% c("location", "location_name")) {
            unit_text <- if (nrow(df) == 0) {
              unique(conditions$units)
            } else {
              unique(df$units)
            }
            min_dt <- if (nrow(df) == 0) {
              min(conditions$datetime)
            } else {
              min(df$datetime)
            }
            to_bind <- data.frame(
              result = -Inf,
              datetime = min_dt,
              param_name = NA,
              units = unit_text,
              location = m_val,
              location_name = m_val,
              result_condition = NA,
              result_condition_value = NA
            )
            df <- dplyr::bind_rows(df, to_bind) # used instead of rbind because it automatically adds columns with NA values
          } else {
            unit_text <- unique(data[data$param_name == m_val, "units"])
            loc_text <- unique(data[
              data$location_name == facet_value,
              "location"
            ])
            ref_datetime <- if (nrow(df) == 0) {
              if (nrow(conditions) == 0) NA else min(conditions$datetime)
            } else {
              min(df$datetime)
            }
            to_bind <- data.frame(
              result = -Inf,
              datetime = ref_datetime,
              param_name = m_val,
              units = unit_text,
              location = loc_text,
              location_name = facet_value,
              result_condition = NA,
              result_condition_value = NA
            )
            df <- dplyr::bind_rows(df, to_bind)
          }
        }
      }

      df[[color_by]] <- factor(df[[color_by]], levels = color_levels)
      if (nrow(conditions) > 0) {
        conditions[[color_by]] <- factor(
          conditions[[color_by]],
          levels = color_levels
        )
      }

      # AquaCache parameters can have multiple units across matrix states.
      y_axis_label <- if (facet_by == "param_name" && dbSource == "AC") {
        axis_units <- sort(unique(c(df$units, conditions$units)))
        axis_units <- axis_units[nzchar(axis_units)]
        if (length(axis_units)) {
          paste0(facet_value, " (", paste(axis_units, collapse = ", "), ")")
        } else {
          facet_value
        }
      } else if (facet_by == "param_name") {
        paste(facet_value, " (", unique(df$units), ")", sep = "")
      } else {
        paste(unique(df$location_name))
      }

      # Determine what can be added to the hover labels
      type <- FALSE
      if ("sample_type" %in% names(df)) {
        if (any(!is.na(df$sample_type))) {
          type <- TRUE
          df$sample_type <- titleCase(df$sample_type, lang)
        }
      }
      collection <- FALSE
      if ("collection_method" %in% names(df)) {
        if (any(!is.na(df$collection_method))) {
          collection <- TRUE
          df$collection_method <- titleCase(df$collection_method, lang)
        }
      }
      fraction <- FALSE
      if ("sample_fraction" %in% names(df)) {
        if (any(!is.na(df$sample_fraction))) {
          fraction <- TRUE
          df$sample_fraction <- titleCase(df$sample_fraction, lang)
        }
      }
      descriptor <- FALSE
      if ("reporting_basis" %in% names(df)) {
        if (any(!is.na(df$reporting_basis))) {
          descriptor <- TRUE
          df$reporting_basis <- titleCase(df$reporting_basis, lang)
        }
      }
      has_result_type <- FALSE
      if ("result_type" %in% names(df)) {
        if (any(!is.na(df$result_type))) {
          has_result_type <- TRUE
          df$result_type <- titleCase(df$result_type, lang)
        }
      }
      has_result_value_type <- FALSE
      if ("result_value_type" %in% names(df)) {
        if (any(!is.na(df$result_value_type))) {
          has_result_value_type <- TRUE
          df$result_value_type <- titleCase(df$result_value_type, lang)
        }
      }
      has_matrix_state <- FALSE
      if ("matrix_state" %in% names(df)) {
        if (any(!is.na(df$matrix_state))) {
          has_matrix_state <- TRUE
          df$matrix_state <- titleCase(df$matrix_state, lang)
        }
      }
      has_media <- FALSE
      if ("media_type" %in% names(df)) {
        if (any(!is.na(df$media_type))) {
          has_media <- TRUE
          df$media_type <- titleCase(df$media_type, lang)
        }
      }
      grade <- FALSE
      if ("grade_type_description" %in% names(df)) {
        if (any(!is.na(df$grade_type_description))) {
          grade <- TRUE
          df$grade_type_description <- titleCase(
            df$grade_type_description,
            lang
          )
        }
      }
      approval <- FALSE
      if ("approval_type_description" %in% names(df)) {
        if (any(!is.na(df$approval_type_description))) {
          approval <- TRUE
          df$approval_type_description <- titleCase(
            df$approval_type_description,
            lang
          )
        }
      }
      result_grade <- FALSE
      if ("result_grade_description" %in% names(df)) {
        if (any(!is.na(df$result_grade_description))) {
          result_grade <- TRUE
          df$result_grade_description <- titleCase(
            df$result_grade_description,
            lang
          )
        }
      }
      result_approval <- FALSE
      if ("result_approval_description" %in% names(df)) {
        if (any(!is.na(df$result_approval_description))) {
          result_approval <- TRUE
          df$result_approval_description <- titleCase(
            df$result_approval_description,
            lang
          )
        }
      }
      lab_report <- "lab_report_no" %in%
        names(df) &&
        any(!is.na(df$lab_report_no) & nzchar(df$lab_report_no))
      lab_sample <- "lab_sample_no" %in%
        names(df) &&
        any(!is.na(df$lab_sample_no) & nzchar(df$lab_sample_no))
      qualifier <- FALSE
      if ("qualifier_type_description" %in% names(df)) {
        if (any(!is.na(df$qualifier_type_description))) {
          qualifier <- TRUE
          df$qualifier_type_description <- titleCase(
            df$qualifier_type_description,
            lang
          )
        }
      }
      if (targ_dt) {
        if (!"target_datetime" %in% names(df)) {
          targ_dt <- FALSE
        }
      }

      plot_times <- suppressWarnings(as.POSIXct(
        c(df$datetime, conditions$datetime),
        tz = "UTC"
      ))
      plot_times <- plot_times[!is.na(plot_times)]
      single_time_range <- NULL
      if (length(plot_times) && length(unique(plot_times)) == 1L) {
        day_start <- as.POSIXct(
          as.Date(plot_times[[1]], tz = "UTC"),
          tz = "UTC"
        )
        single_time_range <- c(day_start, day_start + 24 * 60 * 60)
      }

      p <- plotly::plot_ly()
      p <- add_season_highlight_traces(
        p,
        df,
        conditions,
        season_highlight_ranges,
        log
      )
      xaxis_settings <- list(
        title = NULL,
        showline = TRUE,
        showgrid = gridx,
        tickfont = list(size = axis_scale * 14)
      )
      if (!is.null(single_time_range)) {
        xaxis_settings$range <- single_time_range
      }

      p <- plotly::add_trace(
        p,
        data = df,
        x = ~datetime,
        y = ~result,
        type = 'scatter',
        mode = 'markers',
        color = ~ get(color_by),
        colors = custom_colors,
        legendgroup = ~ get(color_by),
        showlegend = (i == 1),
        marker = list(
          opacity = data.table::fifelse(all(df$result == -Inf), 0, 1),
          symbol = "circle",
          size = point_scale * 7,
          line = list(width = 0.2, color = grDevices::rgb(0, 0, 0))
        ),
        hoverinfo = "text",
        text = ~ paste(
          get(color_by),
          "<br>", # Name or parameter of trace
          datetime,
          "<br>", # Datetime
          if (targ_dt) paste("True sample datetime:", target_datetime, "<br>"), # true sample datetime if requested and dbSource = 'AC'
          as.character(result),
          units, # result and units
          if (type) paste("<br>Sample type:", sample_type), # Sample type if provided
          if (collection) paste("<br>Collection method:", collection_method), # Collection method if provided
          if (has_media) paste("<br>Media:", media_type),
          if (has_result_type) paste("<br>Result type:", result_type),
          if (fraction) paste("<br>Sample fraction:", sample_fraction), # Sample fraction if provided
          if (descriptor) paste("<br>Reporting basis:", reporting_basis), # Result descriptor if provided
          if (has_result_value_type) {
            paste("<br>Result value type:", result_value_type)
          },
          if (has_matrix_state) paste("<br>Matrix state:", matrix_state),
          if (grade) paste("<br>Sample grade:", grade_type_description),
          if (approval) {
            paste("<br>Sample approval:", approval_type_description)
          },
          if (result_grade) {
            paste("<br>Result grade:", result_grade_description)
          },
          if (result_approval) {
            paste("<br>Result approval:", result_approval_description)
          },
          if (lab_report) paste("<br>Lab report:", lab_report_no),
          if (lab_sample) paste("<br>Lab sample:", lab_sample_no),
          if (qualifier) paste("<br>Qualifier:", qualifier_type_description)
        )
      ) %>%
        plotly::layout(
          title = NULL,
          yaxis = list(
            title = y_axis_label,
            showline = TRUE,
            showgrid = gridy,
            zeroline = FALSE,
            type = if (log) "log" else "linear",
            titlefont = list(size = axis_scale * 16),
            tickfont = list(size = axis_scale * 14)
          ),
          xaxis = xaxis_settings,
          legend = list(
            font = list(size = legend_scale * 14),
            orientation = legend_position
          ),
          font = list(family = "DejaVu Sans")
        )

      if (nrow(conditions) > 0) {
        p <- plotly::add_trace(
          p,
          data = conditions,
          x = ~datetime,
          y = ~result_condition_value,
          type = 'scatter',
          mode = 'markers',
          color = ~ get(color_by),
          colors = custom_colors,
          legendgroup = ~ get(color_by),
          marker = list(
            opacity = 1,
            # symbol = "circle-open-dot",
            symbol = "star-open-dot",
            size = point_scale * 7,
            line = list(width = 1, color = NULL)
          ),
          showlegend = FALSE,
          hoverinfo = "text",
          text = ~ paste(
            get(color_by),
            "<br>", # Name or parameter of trace
            datetime,
            "<br>", # Datetime
            if (targ_dt) paste("True sample datetime", target_datetime, "<br>"), # true sample datetime if requested and dbSource = 'AC'
            result_condition,
            "of",
            as.character(result_condition_value),
            units, # Result condition and result
            if (type) paste("<br>Sample type:", sample_type), # Sample type if provided
            if (collection) paste("<br>Collection method:", collection_method), # Collection method if provided
            if (has_media) paste("<br>Media:", media_type),
            if (has_result_type) paste("<br>Result type:", result_type),
            if (fraction) paste("<br>Sample fraction:", sample_fraction), # Sample fraction if provided
            if (descriptor) paste("<br>Reporting basis:", reporting_basis), # Result descriptor if provided
            if (has_result_value_type) {
              paste("<br>Result value type:", result_value_type)
            },
            if (has_matrix_state) paste("<br>Matrix state:", matrix_state),
            if (grade) paste("<br>Sample grade:", grade_type_description),
            if (approval) {
              paste("<br>Sample approval:", approval_type_description)
            },
            if (result_grade) {
              paste("<br>Result grade:", result_grade_description)
            },
            if (result_approval) {
              paste("<br>Result approval:", result_approval_description)
            },
            if (lab_report) paste("<br>Lab report:", lab_report_no),
            if (lab_sample) paste("<br>Lab sample:", lab_sample_no),
            if (qualifier) paste("<br>Qualifier:", qualifier_type_description)
          )
        )
      }

      # Now add points (actually lines) for standard/guideline values where applicable
      if (any(c("std_max", "std_min") %in% names(df))) {
        standard_label <- if ("guideline_label" %in% names(df)) {
          data.table::fifelse(
            is.na(df$guideline_label) | !nzchar(df$guideline_label),
            "Standard",
            df$guideline_label
          )
        } else {
          rep("Standard", nrow(df))
        }
        df$standard_label <- standard_label

        standard_color_levels <- as.character(df[[color_by]])
        if (
          color_by == "param_name" &&
            "guideline_parameter_id" %in% names(df) &&
            "parameter_id" %in% names(data)
        ) {
          parameter_color_levels <- stats::setNames(
            as.character(data[[color_by]]),
            as.character(data$parameter_id)
          )
          guideline_color_levels <- unname(
            parameter_color_levels[as.character(df$guideline_parameter_id)]
          )
          use_guideline_color <- !is.na(guideline_color_levels) &
            nzchar(guideline_color_levels)
          standard_color_levels[use_guideline_color] <-
            guideline_color_levels[use_guideline_color]
        }
        df$standard_color <- custom_colors[
          match(standard_color_levels, color_levels)
        ]
        df$standard_trace_label <- standard_color_levels
        df$standard_units <- if ("guideline_units" %in% names(df)) {
          data.table::fifelse(
            is.na(df$guideline_units) | !nzchar(df$guideline_units),
            df$units,
            df$guideline_units
          )
        } else {
          df$units
        }

        add_standard_markers <- function(
          p,
          plot_data,
          value_col,
          standard_bound_label,
          guideline_bound_label
        ) {
          plot_data <- plot_data[
            !is.na(plot_data[[value_col]]) &
              !is.na(plot_data$standard_color),
            ,
            drop = FALSE
          ]
          if (nrow(plot_data) == 0L) {
            return(p)
          }

          plot_data$standard_value <- plot_data[[value_col]]
          plot_data$standard_bound_label <- data.table::fifelse(
            plot_data$standard_label == "Standard",
            standard_bound_label,
            guideline_bound_label
          )

          for (standard_color in unique(plot_data$standard_color)) {
            trace_data <- plot_data[
              plot_data$standard_color == standard_color,
              ,
              drop = FALSE
            ]
            if (nrow(trace_data) == 0) {
              next
            }

            p <- plotly::add_trace(
              p,
              data = trace_data,
              x = ~datetime,
              y = ~standard_value,
              type = 'scatter',
              mode = 'markers',
              legendgroup = as.character(trace_data$standard_trace_label[[1]]),
              marker = list(
                color = standard_color,
                opacity = 1,
                symbol = "line-ew",
                size = guideline_scale * 10, # Controls line length
                line = list(
                  width = guideline_scale * 2,
                  color = standard_color
                )
              ), # controls the actual line width and color
              showlegend = FALSE,
              hoverinfo = 'text',
              text = ~ paste(
                standard_trace_label,
                "<br>", # Name or parameter of trace,
                standard_label,
                "<br>",
                datetime,
                "<br>", # Datetime
                standard_bound_label,
                round(standard_value, 6),
                standard_units
              )
            )
          }

          p
        }

        p <- add_standard_markers(
          p,
          df,
          "std_max",
          "Standard Max:",
          "Guideline Upper:"
        )
        p <- add_standard_markers(
          p,
          df,
          "std_min",
          "Standard Min:",
          "Guideline Lower:"
        )
      }

      return(p)
    })

    # Combine plots into a single subplot
    if (rows == "auto") {
      nrows <- ceiling(sqrt(length(plots)))
      # Determine how many columns this represents, given the nrows and the number of plots
      ncols <- ceiling(length(plots) / nrows)
    } else {
      nrows <- min(rows, length(plots))
      ncols <- ceiling(length(plots) / nrows)
    }

    # Plot widths/heights are a bit buggy. The issue seems to be that the margins are added/subtracted from plot dimensions after the heights/widths are set. If margins are the same everywhere though it works out! Still not quite perfect, but at least a bit better.
    # margins <-  c(0, (0.08 * axis_scale), 0, (0.08 * axis_scale)) # left, right, top, bottom
    margins <- 0.04 * axis_scale

    # Apply the layout settings to the final plot
    final_plot <- plotly::subplot(
      plots,
      nrows = nrows,
      shareX = FALSE,
      shareY = FALSE,
      titleX = FALSE,
      titleY = TRUE,
      margin = margins
    ) %>%
      plotly::layout(showlegend = TRUE, font = list(family = "DejaVu Sans"))

    # Link axes if desired
    if (shareX || shareY) {
      layout_settings <- list()

      if (shareX) {
        for (i in seq_along(plots)) {
          layout_settings[[paste0("xaxis", if (i > 1) i else "")]] <- list(
            matches = "x"
          )
        }
      }

      if (shareY) {
        for (i in seq_along(plots)) {
          layout_settings[[paste0("yaxis", if (i > 1) i else "")]] <- list(
            matches = "y"
          )
        }
      }

      final_plot <- do.call(
        plotly::layout,
        c(list(final_plot), layout_settings)
      )
    }

    highlight_shapes <- season_highlight_shapes(
      data,
      season_highlight_ranges,
      length(plots)
    )
    if (length(highlight_shapes) > 0) {
      final_plot <- plotly::layout(final_plot, shapes = highlight_shapes)
    }

    return(final_plot)
  } # End of plot creation function

  facet_by <- if (facet_on == "params") "param_name" else "location_name" # key to the correct column name

  if (loc_code == 'code') {
    data$location_name <- data$location
  } else if (loc_code == 'name') {
    data$location_name <- titleCase(data$location_name, lang)
  } else if (loc_code == 'codeName') {
    data$location_name <- paste(
      data$location,
      " (",
      titleCase(data$location_name, lang),
      ")",
      sep = ""
    )
  } else if (loc_code == 'nameCode') {
    data$location_name <- paste(
      titleCase(data$location_name, lang),
      " (",
      data$location,
      ")",
      sep = ""
    )
  }

  data <- data[order(data$location_name), ]

  source_sample_ids <- integer()
  source_result_ids <- integer()
  if (dbSource == "AC") {
    source_sample_ids <- if (".qaqc_sample_ids" %in% names(data)) {
      unlist(data$.qaqc_sample_ids, use.names = FALSE)
    } else {
      data$sample_id
    }
    source_sample_ids <- suppressWarnings(as.integer(source_sample_ids))
    source_sample_ids <- sort(unique(
      source_sample_ids[!is.na(source_sample_ids)]
    ))
    source_result_ids <- if (".component_result_ids" %in% names(data)) {
      unlist(data$.component_result_ids, use.names = FALSE)
    } else {
      data$result_id
    }
    source_result_ids <- suppressWarnings(as.integer(source_result_ids))
    source_result_ids <- sort(unique(
      source_result_ids[!is.na(source_result_ids)]
    ))
    data$.qaqc_sample_ids <- NULL
    data$.component_result_ids <- NULL
  }

  plot <- create_facet_plot(
    data,
    facet_by,
    targ_dt = target_datetime,
    loc_code = loc_code
  )

  # Return the plot and data if requested ##########################
  if (return_data) {
    return(list(
      plot = plot,
      data = data,
      source_sample_ids = source_sample_ids,
      source_result_ids = source_result_ids
    ))
  } else {
    return(plot)
  }
} # End of plotDiscrete function
