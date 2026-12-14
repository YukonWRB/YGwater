#' Plots and tabular data for snow survey locations
#'
#' @description
#' This function is intended to facilitate the reporting of snow survey data by compiling basic statistics (years of record, missing years, mean, max, etc.), trend information (Mann-Kendall direction and p-value, Sen's slope), and creating simple plots of SWE, depth, and density for all requested stations. At its most basic (parameters to FALSE or NULL where applicable), the result is a list of two data.frames to the R environment with location metadata and field measurements.
#'
#' @param locations The list of locations requested, as either a vector of location IDs (preferable) or entries from one of columns 'name', 'location_code', or 'alias' from table 'locations'. Default "all" fetches all stations in the Yukon Snow and Meteorological Monitoring Network.
#' @param inactive Boolean specifying whether to include inactive stations. In this case, a station with no measurements for 5 or more years is considered inactive. Default is FALSE, i.e. no inactive stations.
#' @param save_path The path where the .csv(s) and plots should be saved. Set to NULL for data only as an R object. Plots are not created if there is no save path.
#' @param stats set TRUE if you want basic statistics (mean, min, max) and calculated trends.
#' @param complete_yrs Should only years with complete data be used? If TRUE, will not use the current year's data until after May.
#' @param plots Set TRUE if you want plots of SWE, depth, and density generated (but see next parameter).
#' @param plot_type Set to "separate" for 3 plots per location, or "combined" for a single compound plot per location.
#' @param quiet Suppresses most messages and warnings.
#' @param headers Choose from 'file', 'object', 'both', or 'none'. Specifies whether to include headers (metadata about the data pull) in the saved files, the returned R objects (as a separate list), or both. Default is 'file' (i.e., only in the saved file).
#' @param con A connection to the aquacache. Leave as NULL to use [AquaConnect()] to establish a connection, which will be closed when finished. If you pass your own connection remember to close it when done.
#'
#' @return A list with four data.frames: location metadata, basic statistics, trend information, and snow course measurements is returned to the R environment. In addition, an Excel workbook is saved to the save_path with the four data.frames, and a new folder created to hold SWE and depth plots for each station requested.
#'
#' @seealso [waterInfo()] for a similar function dealing with water flow/level.
#' @export
#'
#'
snowInfo <- function(
  locations = "all",
  inactive = FALSE,
  save_path = "choose",
  stats = TRUE,
  complete_yrs = TRUE,
  plots = TRUE,
  plot_type = "combined",
  quiet = FALSE,
  headers = "file",
  con = NULL
) {
  # parameters for testing (remember to comment out when done)
  # locations <- "all"
  # inactive <- FALSE
  # save_path <- "C:/Users/gtdelapl/Desktop"
  # stats <- TRUE
  # complete_yrs <- TRUE
  # plots <- TRUE
  # plot_type <- "combined"
  # quiet <- FALSE
  # headers <- "both"
  # con <- NULL

  rlang::check_installed("trend", reason = " to calculate trends.")

  if (!is.null(save_path)) {
    if (save_path == "choose") {
      if (!interactive()) {
        stop(
          "You must specify a save path when running in non-interactive mode."
        )
      }
      message("Select the path to the folder where you want this report saved.")
      save_path <- rstudioapi::selectDirectory(
        caption = "Select Save Folder",
        path = file.path(Sys.getenv("USERPROFILE"), "Desktop")
      )
    }
    dir.create(paste0(save_path, "/SnowInfo_", Sys.Date()))
    if (plots) {
      dir.create(paste0(save_path, "/SnowInfo_", Sys.Date(), "/plots"))
    }
  }

  # Check headers parameter
  if (!(headers %in% c("file", "object", "both", "none"))) {
    stop(
      "The parameter 'headers' must be set to either 'file', 'object', or 'both'."
    )
  }

  if (!(plot_type %in% c("separate", "combined"))) {
    stop(
      "The parameter 'plot_type' must be set to either 'separate' or 'combined'."
    )
  }

  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  if (locations[1] == "all") {
    locations <- DBI::dbGetQuery(
      con,
      "
    SELECT DISTINCT l.location_code AS location, l.name, l.name_fr, l.alias, l.note, l.location_id, l.latitude, l.longitude, d.conversion_m, l.created, l.modified
    FROM public.locations AS l
    JOIN public.locations_networks AS ln ON l.location_id = ln.location_id
    JOIN public.networks AS n ON ln.network_id = n.network_id
    JOIN discrete.samples AS s ON l.location_id = s.location_id
    JOIN public.datum_conversions AS d ON l.location_id = d.location_id
    WHERE n.name = 'Yukon Snow and Meteorological Monitoring Network'
    ORDER BY l.name;
  "
    )
    all_locs <- TRUE
  } else {
    locs_in <- locations
    quoted_locs <- paste(
      DBI::dbQuoteString(con, as.character(locs_in)),
      collapse = ", "
    )
    locations <- DBI::dbGetQuery(
      con,
      paste0(
        "
    SELECT DISTINCT l.location_code AS location, l.name, l.name_fr, l.alias, l.note, l.location_id, l.latitude, l.longitude, d.conversion_m, l.created, l.modified
    FROM public.locations AS l
    JOIN public.locations_networks AS ln ON l.location_id = ln.location_id
    JOIN public.networks AS n ON ln.network_id = n.network_id
    JOIN discrete.samples AS s ON l.location_id = s.location_id
    JOIN public.datum_conversions AS d ON l.location_id = d.location_id
    WHERE n.name = 'Yukon Snow and Meteorological Monitoring Network'
      AND (
        l.location_id::text IN (",
        quoted_locs,
        ")
        OR l.location_code IN (",
        quoted_locs,
        ")
        OR l.alias IN (",
        quoted_locs,
        ")
        OR l.name IN (",
        quoted_locs,
        ")
        OR l.name_fr IN (",
        quoted_locs,
        ")
      )
    ORDER BY l.name;
  "
      )
    )
    matched_locs <- unique(c(
      locations$location,
      locations$name,
      locations$name_fr,
      locations$alias,
      as.character(locations$location_id)
    ))
    missing_locs <- setdiff(as.character(locs_in), matched_locs)
    if (length(missing_locs) > 0) {
      message(
        "Could not find a record for location ",
        paste(missing_locs, collapse = ", "),
        ". All other locations will be returned."
      )
    }
    all_locs <- FALSE
  }

  if (!nrow(locations)) {
    stop("No matching snow survey locations were found.")
  }

  # Get the measurements
  snow_id <- DBI::dbGetQuery(
    con,
    "SELECT media_id FROM public.media_types WHERE media_type = 'snow'"
  )[1, 1]
  if (is.na(snow_id)) {
    stop("snowInfo: could not find media_id for 'snow' in media_types table.")
  }
  samples <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT sample_id, location_id, datetime, target_datetime 
      FROM discrete.samples 
      WHERE location_id IN (",
      paste(locations$location_id, collapse = ", "),
      ") AND media_id = ",
      snow_id,
      " AND collection_method_id = 1 ",
      "ORDER BY location_id, target_datetime;"
    )
  ) # media = 'snow', collection_method = 'observation'

  if (!nrow(samples)) {
    stop("No snow survey measurements were found for the selected locations.")
  }

  if (!inactive) {
    # Filter out any location with no measurements for 5 or more years
    cutoff <- lubridate::year(Sys.Date()) - 5
    rm.inactive <- samples |>
      dplyr::group_by(.data$location_id) |>
      dplyr::summarise(
        "last_year" = max(lubridate::year(.data$target_datetime))
      ) |>
      dplyr::filter(.data$last_year <= cutoff) |>
      dplyr::pull(.data$location_id)

    locations <- locations[!locations$location_id %in% rm.inactive, ]
    samples <- samples[!samples$location_id %in% rm.inactive, ]
  }

  results <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT r.sample_id, r.result, p.param_name, ",
      ac_parameter_unit_select_sql(
        con,
        "p",
        "unit_default",
        matrix_state_alias = "r",
        media_alias = "s"
      ),
      ", rvt.result_value_type AS flag
      FROM discrete.results AS r 
      JOIN discrete.samples AS s ON s.sample_id = r.sample_id
      JOIN public.parameters AS p ON p.parameter_id = r.parameter_id 
      JOIN discrete.result_value_types AS rvt ON rvt.result_value_type_id = r.result_value_type_id
      WHERE r.sample_id IN ('",
      paste(samples$sample_id, collapse = "', '"),
      "') AND p.parameter_id IN (21, 1220) ",
      "ORDER BY r.sample_id"
    )
  ) # 21 = SWE, 1220 = depth

  if (!nrow(results)) {
    stop("No snow survey results were found for the selected locations.")
  }

  #M anipulate/preprocess things a bit
  samples$year <- lubridate::year(samples$target_datetime)

  # Create samples$month, but be aware than May could have sampling on the 15th as well as on the 1st. The 15th should become month 5.5
  samples$month <- round(
    as.numeric(
      format(samples$target_datetime, "%m")
    ) +
      (as.numeric(format(samples$target_datetime, "%d")) - 1) / 31,
    1
  )
  # Drop numbers after decimal place if they are 0
  samples$month <- ifelse(
    samples$month %% 1 == 0,
    as.integer(samples$month),
    samples$month
  )

  results <- merge(results, samples, by = "sample_id")

  results <- merge(
    results,
    locations[, c("location_id", "location", "name")],
    by.x = "location_id",
    by.y = "location_id"
  )

  if (stats) {
    #Calculate station basic stats: min, max, mean, median, total yrs, gaps
    stats_df <- data.frame()
    for (i in 1:nrow(locations)) {
      yrs <- unique(results[
        results$location_id == locations$location_id[i],
        "year"
      ])
      if (lubridate::month(Sys.Date()) %in% c(1:5) & complete_yrs) {
        yrs <- yrs[!yrs == lubridate::year(Sys.Date())]
      }
      total_yrs <- max(yrs) - min(yrs)
      gaps <- seq(min(yrs), max(yrs))[!(seq(min(yrs), max(yrs)) %in% yrs)]
      sample_months <- sort(unique(lubridate::month(
        results[
          results$location_id == locations$location_id[i],
        ]$target_datetime,
        label = TRUE,
        abbr = TRUE
      )))
      allMaxSWE <- max(
        results[
          results$location_id == locations$location_id[i] &
            results$param_name == "snow water equivalent",
          "result"
        ],
        na.rm = TRUE
      )
      allMaxDepth <- max(
        results[
          results$location_id == locations$location_id[i] &
            results$param_name == "snow depth",
          "result"
        ],
        na.rm = TRUE
      )

      depthMaxes <- NULL
      SWEMaxes <- NULL
      for (j in unique(yrs)) {
        subset <- results[
          results$year == j & results$location_id == locations$location_id[i],
        ]
        months <- unique(subset$month)
        if (3 %in% months & 4 %in% months) {
          subsetDepth <- max(
            subset[subset$param_name == "snow depth", "result"],
            na.rm = TRUE
          )
          subsetSWE <- max(
            subset[subset$param_name == "snow water equivalent", "result"],
            na.rm = TRUE
          )
          depthMaxes <- c(depthMaxes, subsetDepth)
          SWEMaxes <- c(SWEMaxes, subsetSWE)
        } else if (4 %in% months & 5 %in% months) {
          subsetDepth <- max(
            subset[subset$param_name == "snow depth", "result"],
            na.rm = TRUE
          )
          subsetSWE <- max(
            subset[subset$param_name == "snow water equivalent", "result"],
            na.rm = TRUE
          )
          depthMaxes <- c(depthMaxes, subsetDepth)
          SWEMaxes <- c(SWEMaxes, subsetSWE)
        } else {
          depthMaxes <- c(depthMaxes, NA)
          SWEMaxes <- c(SWEMaxes, NA)
        }
      }

      medianMaxDepth <- stats::median(depthMaxes, na.rm = TRUE)
      meanMaxDepth <- mean(depthMaxes, na.rm = TRUE)
      medianMaxSWE <- stats::median(SWEMaxes, na.rm = TRUE)
      meanMaxSWE <- mean(SWEMaxes, na.rm = TRUE)

      # If all NA, next
      if (
        all(is.na(c(medianMaxDepth, meanMaxDepth, medianMaxSWE, meanMaxSWE)))
      ) {
        next
      }

      stats_df <- rbind(
        stats_df,
        data.frame(
          "location_code" = locations$location[i],
          "total_record_yrs" = total_yrs,
          "start" = min(yrs),
          "end" = max(yrs),
          "missing_yrs" = paste(gaps, collapse = ", ", sep = ", "),
          "sample_months" = paste(sample_months, collapse = ", "),
          "max_SWE_mm" = round(allMaxSWE, 0),
          "mean_max_SWE_mm" = round(meanMaxSWE, 1),
          "median_max_SWE_mm" = round(medianMaxSWE, 1),
          "max_DEPTH_cm" = round(allMaxDepth, 0),
          "mean_max_DEPTH_cm" = round(meanMaxDepth, 1),
          "median_max_DEPTH_cm" = round(medianMaxDepth, 1)
        )
      )
    }

    trends <- data.frame()
    #Calculate trends for all locations
    for (i in 1:nrow(locations)) {
      yrs <- unique(results[
        results$location_id == locations$location_id[i],
        "year"
      ])
      yrs <- yrs[order(yrs)]
      if (lubridate::month(Sys.Date()) %in% c(1:5) & complete_yrs) {
        yrs <- yrs[!yrs == lubridate::year(Sys.Date())]
      }
      AllSWEMax <- numeric(0)
      for (j in unique(yrs)) {
        AllSWEMax <- c(
          AllSWEMax,
          max(
            results[
              results$location_id == locations$location_id[i] &
                results$year == j &
                results$param_name == "snow water equivalent",
              "result"
            ],
            na.rm = TRUE
          )
        )
      }
      AllSWESensMax <- snow_annual_trend(yrs, AllSWEMax, min_years = 7L)

      AllDepthMax <- numeric(0)
      for (j in unique(yrs)) {
        AllDepthMax <- c(
          AllDepthMax,
          max(
            results[
              results$location_id == locations$location_id[i] &
                results$year == j &
                results$param_name == "snow depth",
              "result"
            ],
            na.rm = TRUE
          )
        )
      }
      AllDepthSensMax <- snow_annual_trend(yrs, AllDepthMax, min_years = 7L)

      trends <- rbind(
        trends,
        data.frame(
          "location_id" = locations$location_id[i],
          "location_code" = locations$location[i],
          "p.value_SWE_max" = round(unname(AllSWESensMax$p.value), 3),
          "sens.slope_SWE_max" = round(unname(AllSWESensMax$estimates), 3),
          "n_years_SWE" = AllSWESensMax$parameter,
          "p.value_DEPTH_max" = round(unname(AllDepthSensMax$p.value), 3),
          "sens.slope_DEPTH_max" = round(unname(AllDepthSensMax$estimates), 3),
          "n_years_DEPTH" = AllDepthSensMax$parameter
        )
      )
    }

    for (i in 1:nrow(trends)) {
      subset <- results[
        results$location_id == trends$location_id[i] & results$result > 0,
      ]
      intercept_yr <- min(subset$year)
      intercept_value_SWE <- unname(stats::lm(
        formula = subset[
          subset$param_name == "snow water equivalent",
          "result"
        ] ~
          subset[
            subset$param_name == "snow water equivalent",
            "target_datetime"
          ]
      )$coefficients[1])
      intercept_value_depth <- unname(stats::lm(
        formula = subset[subset$param_name == "snow depth", "result"] ~
          subset[subset$param_name == "snow depth", "target_datetime"]
      )$coefficients[1])
      trends$annual_prct_chg_SWE[i] <- round(
        trends[
          trends$location_code == trends$location_code[i],
          "sens.slope_SWE_max"
        ] /
          intercept_value_SWE,
        4
      )
      trends$annual_prct_chg_DEPTH[i] <- round(
        trends[
          trends$location_code == trends$location_code[i],
          "sens.slope_DEPTH_max"
        ] /
          intercept_value_depth,
        4
      )
      trends$note[i] <- paste0(
        "Prct chg based on linear model intercepts of ",
        round(intercept_value_SWE, 1),
        " and ",
        round(intercept_value_depth, 1),
        " for SWE and depth at first year on record."
      )
    }
    # Drop the location_id key column
    trends$location_id <- NULL

    if (all_locs) {
      # Below is commented out as it's a bit misleading. The mean of the % annual change is not meaningful for the territory as a whole.
      #Calculate the territory trend and add it to trends
      # terr_prct_chg_SWE <- mean(trends$annual_prct_chg_SWE, na.rm = TRUE)
      # terr_prct_chg_depth <- mean(trends$annual_prct_chg_DEPTH, na.rm = TRUE)
      # trends <- dplyr::bind_rows(trends, data.frame("location_code" = "territory",
      #                                               "annual_prct_chg_SWE" = terr_prct_chg_SWE,
      #                                               "annual_prct_chg_DEPTH" = terr_prct_chg_depth,
      #                                               "note" = "Mean of the annual percent changes."))

      yrs <- seq(1980, lubridate::year(Sys.Date())) #Start in 1980 because the network is essentially unchanged since then
      meanMaxSWE <- NULL
      meanMaxDepth <- NULL
      meanMaxYears <- integer(0)
      meanApr1SWE <- NULL
      meanApr1Depth <- NULL
      meanApr1Years <- integer(0)
      for (i in yrs) {
        yearMaxSWE <- NULL
        yearMaxDepth <- NULL
        yearApr1SWE <- NULL
        yearApr1Depth <- NULL
        for (j in 1:nrow(locations)) {
          subset <- results[
            results$year == i & results$location_id == locations$location_id[j],
          ]
          months <- unique(subset$month)
          add <- FALSE
          if (3 %in% months & 4 %in% months) {
            locationSWE <- max(
              subset[subset$param_name == "snow water equivalent", "result"],
              na.rm = TRUE
            )
            locationDepth <- max(
              subset[subset$param_name == "snow depth", "result"],
              na.rm = TRUE
            )
            add <- TRUE
          }
          if (add) {
            yearMaxSWE <- c(yearMaxSWE, locationSWE)
            yearMaxDepth <- c(yearMaxDepth, locationDepth)
          }
          if (4 %in% months) {
            locApr1SWE <- subset[
              as.Date(subset$target_datetime) == paste0(i, "-04-01") &
                subset$param_name == "snow water equivalent",
              "result"
            ]
            locApr1Depth <- subset[
              as.Date(subset$target_datetime) == paste0(i, "-04-01") &
                subset$param_name == "snow depth",
              "result"
            ]
            yearApr1SWE <- c(yearApr1SWE, locApr1SWE)
            yearApr1Depth <- c(yearApr1Depth, locApr1Depth)
          }
        }
        if (
          !is.null(yearMaxSWE) &
            !is.null(yearMaxDepth) &
            length(yearMaxSWE) > nrow(locations) / 2
        ) {
          meanMaxSWE <- c(meanMaxSWE, mean(yearMaxSWE, na.rm = TRUE))
          meanMaxDepth <- c(meanMaxDepth, mean(yearMaxDepth, na.rm = TRUE))
          meanMaxYears <- c(meanMaxYears, i)
        }
        if (length(yearApr1SWE) > 0 & length(yearApr1Depth) > 0) {
          meanApr1SWE <- c(meanApr1SWE, mean(yearApr1SWE, na.rm = TRUE))
          meanApr1Depth <- c(meanApr1Depth, mean(yearApr1Depth, na.rm = TRUE))
          meanApr1Years <- c(meanApr1Years, i)
        }
      }

      meanMaxSWESens <- snow_annual_trend(meanMaxYears, meanMaxSWE)
      meanMaxDepthSens <- snow_annual_trend(meanMaxYears, meanMaxDepth)
      meanApr1SWESens <- snow_annual_trend(meanApr1Years, meanApr1SWE)
      meanApr1DepthSens <- snow_annual_trend(meanApr1Years, meanApr1Depth)

      plot_all_SWE <- data.frame(
        "location" = "all_locs_max",
        target_datetime = as.POSIXct(paste0(
          meanMaxYears,
          "-01-01 00:00"
        )),
        param_name = "snow water equivalent",
        result = meanMaxSWE
      )
      plot_all_depth <- data.frame(
        "location" = "all_locs_max",
        target_datetime = as.POSIXct(paste0(
          meanMaxYears,
          "-01-01 00:00"
        )),
        param_name = "snow depth",
        result = meanMaxDepth
      )
      plot_apr1_SWE <- data.frame(
        "location" = "all_locs_Apr1",
        target_datetime = as.POSIXct(paste0(
          meanApr1Years,
          "-04-01 00:00"
        )),
        param_name = "snow water equivalent",
        result = meanApr1SWE
      )
      plot_apr1_depth <- data.frame(
        "location" = "all_locs_Apr1",
        target_datetime = as.POSIXct(paste0(
          meanApr1Years,
          "-04-01 00:00"
        )),
        param_name = "snow depth",
        result = meanApr1Depth
      )
      new_all <- data.frame(
        "location" = "all_locs_max",
        "name" = "Territory-averaged maximum"
      )
      new_apr1 <- data.frame(
        "location" = "all_locs_Apr1",
        "name" = "Territory-averaged April 1"
      )

      results <- dplyr::bind_rows(results, plot_all_SWE)
      results <- dplyr::bind_rows(results, plot_all_depth)
      results <- dplyr::bind_rows(results, plot_apr1_SWE)
      results <- dplyr::bind_rows(results, plot_apr1_depth)

      locations <- dplyr::bind_rows(locations, new_all)
      locations <- dplyr::bind_rows(locations, new_apr1)

      territory <- data.frame(
        "subset" = c("mean max", "mean Apr 1"),
        "inactive_locs" = inactive,
        "n_locs" = nrow(locations) - 2,
        "yr_start" = min(yrs),
        "yr_end" = max(yrs),
        "mean_SWE_mm" = c(
          round(mean(meanMaxSWE, na.rm = TRUE), 1),
          round(mean(meanApr1SWE, na.rm = TRUE), 1)
        ),
        "median_SWE_mm" = c(
          round(stats::median(meanMaxSWE, na.rm = TRUE), 1),
          round(stats::median(meanApr1SWE, na.rm = TRUE), 1)
        ),
        "mean_DEPTH_cm" = c(
          round(mean(meanMaxDepth, na.rm = TRUE), 1),
          round(mean(meanApr1Depth, na.rm = TRUE), 1)
        ),
        "median_DEPTH_cm" = c(
          round(stats::median(meanMaxDepth, na.rm = TRUE), 1),
          round(stats::median(meanApr1Depth, na.rm = TRUE), 1)
        ),
        "p.val_SWE_mean" = c(
          round(unname(meanMaxSWESens$p.value), 3),
          round(unname(meanApr1SWESens$p.value), 3)
        ),
        "sens.slope_SWE_mean" = c(
          round(unname(meanMaxSWESens$estimates), 3),
          round(unname(meanApr1SWESens$estimates), 3)
        ),
        "p.val_DEPTH_mean" = c(
          round(unname(meanMaxDepthSens$p.value), 3),
          round(unname(meanApr1DepthSens$p.value), 3)
        ),
        "sens.slope_DEPTH_mean" = c(
          round(unname(meanMaxDepthSens$estimates), 3),
          round(unname(meanApr1DepthSens$estimates), 3)
        ),
        "annual_prct_chg_SWE" = c(
          unname(meanMaxSWESens$estimates) /
            unname(stats::lm(
              plot_all_SWE$result ~ plot_all_SWE$target_datetime
            )$coefficients[1]),
          unname(meanApr1SWESens$estimates) /
            unname(stats::lm(
              plot_apr1_SWE$result ~ plot_apr1_SWE$target_datetime
            )$coefficients[1])
        ),
        "annual_prct_chg_DEPTH" = c(
          unname(meanMaxDepthSens$estimates) /
            unname(stats::lm(
              plot_all_depth$result ~ plot_all_depth$target_datetime
            )$coefficients[1]),
          unname(meanApr1DepthSens$estimates) /
            unname(stats::lm(
              plot_apr1_depth$result ~ plot_apr1_depth$target_datetime
            )$coefficients[1])
        ),
        "description" = c(
          paste0(
            "Computed on one data point per year, consisting of the mean of maximum values reported for each location. Percent annual change calculated based on linear model intercepts of ",
            round(
              unname(stats::lm(
                plot_all_SWE$result ~ plot_all_SWE$target_datetime
              )$coefficients[1]),
              0
            ),
            " mm SWE and ",
            round(
              unname(stats::lm(
                plot_all_depth$result ~ plot_all_depth$target_datetime
              )$coefficients[1]),
              0
            ),
            " cm depth at start year."
          ),
          paste0(
            "Computed on one data point per year, consisting of April 1 values reported for each location. Percent annual change calculated based on linear model intercepts of ",
            round(
              unname(stats::lm(
                plot_apr1_SWE$result ~ plot_apr1_SWE$target_datetime
              )$coefficients[1]),
              0
            ),
            " mm SWE and ",
            round(
              unname(stats::lm(
                plot_apr1_depth$result ~ plot_apr1_depth$target_datetime
              )$coefficients[1]),
              0
            ),
            " cm depth at start year."
          )
        )
      )
    }
  } #End of stats loop

  if (plots) {
    grDevices::pdf(NULL)
    plotsSWE <- list()
    plotsDepth <- list()
    plotsDensity <- list()
    plotsCombined <- list()

    for (i in 1:nrow(locations)) {
      name <- locations$location[i]
      if (name == "all_locs_max") {
        display_name <- "Territory mean maximum"
      } else if (name == "all_locs_Apr1") {
        display_name <- "Territory mean April 1"
      } else {
        display_name <- locations$name[i]
      }
      plot_results <- results[results$location == name, ]
      plot_results <- plot_results[order(plot_results$target_datetime), ]

      plot_results_dt <- data.table::as.data.table(plot_results)
      density_swe <- plot_results_dt[
        plot_results_dt$param_name == "snow water equivalent",
        .(
          sample_id,
          datetime,
          target_datetime,
          year,
          month,
          location,
          name,
          "SWE" = result
        )
      ]
      density_depth <- plot_results_dt[
        plot_results_dt$param_name == "snow depth",
        .(sample_id, target_datetime, depth = result)
      ]
      density_swe[,
        density_key := ifelse(
          !is.na(sample_id),
          paste0("sample:", sample_id),
          paste0("target:", as.character(target_datetime))
        )
      ]
      density_depth[,
        density_key := ifelse(
          !is.na(sample_id),
          paste0("sample:", sample_id),
          paste0("target:", as.character(target_datetime))
        )
      ]
      density <- merge(
        density_swe,
        density_depth[, .(density_key, depth)],
        by = "density_key",
        all = FALSE
      )
      density <- as.data.frame(density[, .(
        datetime,
        target_datetime,
        result = (SWE / 10) / depth,
        unit_default = "g/cm3",
        year,
        month,
        location,
        name,
        flag = "C",
        param_name = "density"
      )])
      density <- inf_to_na(density)

      plot_results$location_id <- NULL
      plot_results$sample_id <- NULL
      plot_results <- rbind(plot_results, density[!is.na(density$result), ])

      plotSWE <- ggplot2::ggplot(
        data = plot_results[
          plot_results$param_name == "snow water equivalent" &
            plot_results$result > 0,
        ],
        ggplot2::aes(
          x = .data$target_datetime,
          y = .data$result,
          group = .data$year
        )
      ) +
        ggplot2::scale_x_datetime() +
        ggplot2::geom_point() +
        ggplot2::geom_line(linewidth = 0.1) +
        ggplot2::theme_classic()
      if (plot_type == "separate") {
        plotSWE <- plotSWE +
          ggplot2::labs(
            x = "Sample date",
            y = "SWE (mm)",
            title = paste0(locations$location[i], ": ", display_name)
          )
      } else {
        plotSWE <- plotSWE +
          ggplot2::labs(
            y = "SWE (mm)",
            title = paste0(locations$location[i], ": ", display_name)
          ) +
          ggplot2::theme(
            axis.title.x = ggplot2::element_blank(),
            axis.text.x = ggplot2::element_blank(),
            axis.ticks.x = ggplot2::element_blank()
          )
      }

      plotDepth <- ggplot2::ggplot(
        data = plot_results[
          plot_results$param_name == "snow depth" &
            plot_results$result > 0,
        ],
        ggplot2::aes(
          x = .data$target_datetime,
          y = .data$result,
          group = .data$year
        )
      ) +
        ggplot2::scale_x_datetime() +
        ggplot2::geom_point(size = 1.75) +
        ggplot2::geom_line(linewidth = 0.1) +
        ggplot2::theme_classic()
      if (plot_type == "separate") {
        plotDepth <- plotDepth +
          ggplot2::labs(
            x = "Sample date",
            y = "Snow depth (cm)",
            title = paste0(locations$location[i], ": ", display_name)
          )
      } else {
        plotDepth <- plotDepth +
          ggplot2::labs(y = "Snow depth (cm)") +
          ggplot2::theme(
            axis.title.x = ggplot2::element_blank(),
            axis.text.x = ggplot2::element_blank(),
            axis.ticks.x = ggplot2::element_blank()
          )
      }

      plotDensity <- ggplot2::ggplot(
        data = plot_results[
          plot_results$param_name == "density" & plot_results$result > 0,
        ],
        ggplot2::aes(
          x = .data$target_datetime,
          y = .data$result,
          group = .data$year
        )
      ) +
        ggplot2::scale_x_datetime() +
        ggplot2::geom_point(size = 1.75) +
        ggplot2::geom_line(linewidth = 0.1) +
        ggplot2::theme_classic()
      if (plot_type == "separate") {
        plotDensity <- plotDensity +
          ggplot2::labs(
            x = "Sample date",
            y = bquote(
              'Density (g/' ~
                cm^{
                  "3"
                } *
                ')'
            ),
            title = paste0(locations$location[i], ": ", display_name)
          )
      } else {
        plotDensity <- plotDensity +
          ggplot2::labs(
            x = "Sample date",
            y = bquote(
              'Density (g/' ~
                cm^{
                  "3"
                } *
                ')'
            )
          )
      }

      if (plot_type == "combined") {
        plots_combined <- cowplot::plot_grid(
          plotSWE,
          plotDepth,
          plotDensity,
          ncol = 1,
          align = "v",
          rel_heights = c(1, 1, 1)
        )
        plotsCombined[[display_name]] <- plots_combined
      } else {
        plotsSWE[[display_name]] <- plotSWE
        plotsDepth[[display_name]] <- plotDepth
        plotsDensity[[display_name]] <- plotDensity
      }
      if (!is.null(save_path)) {
        if (plot_type == "combined") {
          ggplot2::ggsave(
            filename = paste0(
              save_path,
              "/SnowInfo_",
              Sys.Date(),
              "/plots/",
              name,
              "_combined.png"
            ),
            plot = plots_combined,
            height = 8,
            width = 8,
            units = "in",
            device = "png",
            dpi = 300
          )
        } else {
          ggplot2::ggsave(
            filename = paste0(
              save_path,
              "/SnowInfo_",
              Sys.Date(),
              "/plots/",
              name,
              "_SWE.png"
            ),
            plot = plotSWE,
            height = 6,
            width = 10,
            units = "in",
            device = "png",
            dpi = 300
          )
          ggplot2::ggsave(
            filename = paste0(
              save_path,
              "/SnowInfo_",
              Sys.Date(),
              "/plots/",
              name,
              "_DEPTH.png"
            ),
            plot = plotDepth,
            height = 6,
            width = 10,
            units = "in",
            device = "png",
            dpi = 300
          )
          ggplot2::ggsave(
            filename = paste0(
              save_path,
              "/SnowInfo_",
              Sys.Date(),
              "/plots/",
              name,
              "_DENSITY.png"
            ),
            plot = plotDensity,
            height = 6,
            width = 10,
            units = "in",
            device = "png",
            dpi = 300
          )
        }
      }
    } #End of for locations loop

    if (plot_type == "combined") {
      message(
        "Combined SWE, depth, density plots were returned in a list element. You can view each combined plot by calling grid::grid.draw on the desired object, or dig a bit deeper and find each individual ggplot object."
      )
    }
    grDevices::dev.off()
  } #End of plots loop

  if (all_locs) {
    locations <- locations[
      !locations$location %in% c("all_locs_max", "all_locs_Apr1"),
    ]
    results <- results[
      !results$location %in% c("all_locs_max", "all_locs_Apr1"),
    ]
  }

  # Add column to locations for 'last_survey' 'first_survey_date', 'feb1_surveys', 'march1_surveys', 'april1_surveys', 'may1_surveys' (counts of surveys on those dates, using target_datetime)
  locations$first_survey <- NA
  locations$last_survey <- NA
  locations$feb1_surveys <- NA
  locations$march1_surveys <- NA
  locations$april1_surveys <- NA
  locations$may1_surveys <- NA
  locations$may15_surveys <- NA
  for (i in 1:nrow(locations)) {
    surveys <- samples[
      samples$location_id == locations$location_id[i],
    ]
    locations$first_survey[i] <- as.character(as.Date(min(
      surveys$target_datetime
    )))
    locations$last_survey[i] <- as.character(as.Date(max(
      surveys$target_datetime
    )))
    locations$feb1_surveys[i] <- nrow(surveys[surveys$month == 2, ])
    locations$march1_surveys[i] <- nrow(surveys[surveys$month == 3, ])
    locations$april1_surveys[i] <- nrow(surveys[surveys$month == 4, ])
    locations$may1_surveys[i] <- nrow(surveys[surveys$month == 5, ])
    locations$may15_surveys[i] <- nrow(surveys[surveys$month == 5.5, ])
  }

  #Fix up the location metadata table
  locations <- locations[, -which(names(locations) == "location_id")]

  locations$sub_basin <- NA_character_

  # Placeholder for future basin lookup once vectors are added to the database
  # basin_shapes <- sf::st_read(con, query = "SELECT * FROM spatial.vectors WHERE ...")
  # locations$sub_basin <- getVector(....)

  locations <- locations[, c(
    "location",
    "name",
    "note",
    "sub_basin",
    "latitude",
    "longitude",
    "conversion_m",
    "created",
    "modified",
    "first_survey",
    "last_survey",
    "feb1_surveys",
    "march1_surveys",
    "april1_surveys",
    "may1_surveys",
    "may15_surveys"
  )]

  names(locations) <- c(
    "location_code",
    "location_name",
    "note",
    "sub_basin",
    "latitude",
    "longitude",
    "elevation_m",
    "metadata_created",
    "metadata_modified",
    "first_survey",
    "last_survey",
    "feb1_surveys",
    "march1_surveys",
    "april1_surveys",
    "may1_surveys",
    "may15_surveys"
  )

  locations$metadata_created <- as.Date(locations$metadata_created)
  locations$metadata_modified <- as.Date(locations$metadata_modified)
  metadata_dates <- locations$metadata_modified
  metadata_dates[is.na(metadata_dates)] <- locations$metadata_created[is.na(
    metadata_dates
  )]
  last_metadata_modified <- suppressWarnings(max(
    as.Date(metadata_dates),
    na.rm = TRUE
  ))
  report_generated <- Sys.time()

  locations <- locations[order(locations$location_code), ]

  # Fix up the results table
  results <- results[, c(
    "location",
    "name",
    "param_name",
    "unit_default",
    "datetime",
    "target_datetime",
    "year",
    "month",
    "result",
    "flag"
  )]
  names(results) <- c(
    "location_code",
    "location_name",
    "parameter",
    "units",
    "sample_date",
    "target_date",
    "year",
    "month",
    "result",
    "flag"
  )
  # Round the results to 1 decimal place
  results$result <- round(results$result, 1)
  # Make dates Date class
  results$sample_date <- as.Date(results$sample_date)
  results$target_date <- as.Date(results$target_date)
  # Make 'month' a character column so it prints without the trailing .0
  results$month <- as.character(results$month)

  # Replace 'flag' values of Estimated with Estimated SWE
  results$flag[results$flag == "Estimated"] <- "Estimated SWE"

  # Order by location_code and target_date
  results <- results[order(results$location_code, results$target_date), ]

  # Concatenate the various products into a list to return.
  if (stats) {
    if (all_locs) {
      out <- list(
        "locations" = locations,
        "stats" = stats_df,
        "trends" = trends,
        "territory_stats_trends" = territory,
        "measurements" = results
      )
    } else {
      out <- list(
        "locations" = locations,
        "stats" = stats_df,
        "trends" = trends,
        "measurements" = results
      )
    }
  } else {
    out <- list("locations" = locations, "measurements" = results)
  }

  if (headers != "none") {
    head_locations <- data.frame(
      c(
        "Description: Metadata about Yukon snow survey locations. Information is fetched in real-time and reflects the location metadata at query time.",
        paste0(
          "Generated at : ",
          substr(format(Sys.time(), tz = "Etc/GMT+7"), 1, 16),
          " MST"
        ),
        "Report Title: Snow survey location metadata",
        paste0(
          "Date metadata last modified: ",
          as.character(last_metadata_modified)
        ),
        "",
        "Fields information:",
        "location_code: Unique code for the snow survey location, with prefix corresponding to major drainage (08 = Alsek River, 09 = Yukon River, 10 = MacKenzie River) ",
        "note: short descriptions of significant events affecting the records, if course was discontinued, of deviations from standard 10-pt snow course, where partners outside of Yukon Government conduct surveys, where an automated snow-weather station is paired with the course, etc.",
        "sub_basin: Drainage Basins as presented in Yukon Snow Bulletins.",
        "feb1_surveys: Count of surveys conducted on February 1",
        "march1_surveys: Count of surveys conducted on March 1",
        "april1_surveys: Count of surveys conducted on April 1",
        "may1_surveys: Count of surveys conducted on May 1",
        "may15_surveys: Count of surveys conducted on May 15"
      ),
      stringsAsFactors = FALSE
    )

    head_stats <- data.frame(c(
      "Description: Summary statistics for Yukon snow survey locations. Statistics are computed in real-time and reflect the measurements at query time.",
      if (complete_yrs) {
        "Only complete years are considered for statistics (i.e., if the current year is incomplete, it is excluded)."
      } else {
        "All years with any data are considered for statistics, including the current year."
      },
      paste0(
        "Generated at : ",
        substr(format(Sys.time(), tz = "Etc/GMT+7"), 1, 16),
        " MST"
      ),
      "",
      "Fields information:",
      "total_record_yrs: Total number of years with snow survey data on record",
      "missing_yrs: Years between start and end year with no snow survey data on record",
      "sample_months: Months in which snow surveys were conducted (abbreviated month names)",
      "max_SWE_mm: Maximum SWE (mm) recorded on any survey",
      "mean_max_SWE_mm: Mean of annual maximum SWE (mm) values",
      "median_max_SWE_mm: Median of annual maximum SWE (mm) values",
      "max_DEPTH_cm: Maximum snow depth (cm) recorded on any survey",
      "mean_max_DEPTH_cm: Mean of annual maximum snow depth (cm) values",
      "median_max_DEPTH_cm: Median of annual maximum snow depth (cm) values"
    ))

    head_trends <- data.frame(c(
      "Description: Trend analysis for Yukon snow survey locations. Trends are computed in real-time and reflect the measurements at query time.",
      if (complete_yrs) {
        "Only complete years are considered for trend calculations (i.e., if the current year is incomplete, it is excluded)."
      } else {
        "All years with any data are considered for trend calculations, including the current year."
      },
      paste0(
        "Generated at : ",
        substr(format(Sys.time(), tz = "Etc/GMT+7"), 1, 16),
        " MST"
      ),
      "",
      "Fields information:",
      "p.value_SWE_max: P-value for Mann-Kendall trend test on annual maximum SWE (mm) values",
      "sens.slope_SWE_max: Sen's slope for annual maximum SWE (mm/year)",
      "n_years_SWE: Number of years of data used in trend calculation for SWE",
      "p.value_DEPTH_max: P-value for Mann-Kendall trend test on annual maximum snow depth (cm) values",
      "sens.slope_DEPTH_max: Sen's slope for annual maximum snow depth (cm/year)",
      "n_years_DEPTH: Number of years of data used in trend calculation for snow depth",
      "annual_prct_chg_SWE: Estimated annual percent change in maximum SWE (mm)",
      "annual_prct_chg_DEPTH: Estimated annual percent change in maximum snow depth (cm)",
      "note: Additional information about the trend calculations"
    ))

    head_territory <- data.frame(c(
      "Description: Territory-wide summary statistics and trend analysis for Yukon snow survey locations. Statistics and trends are computed in real-time and reflect the measurements at query time.",
      if (complete_yrs) {
        "Only complete years are considered for statistics and trends (i.e., if the current year is incomplete, it is excluded)."
      } else {
        "All years with any data are considered for statistics and trends, including the current year."
      },
      paste0(
        "Generated at : ",
        substr(format(Sys.time(), tz = "Etc/GMT+7"), 1, 16),
        " MST"
      ),
      "",
      "Fields information:",
      "subset: Indicates whether the row corresponds to mean of annual maximum values or mean of April 1 values",
      "inactive_locs: TRUE/FALSE indicating whether inactive locations were included in calculations",
      "n_locs: Number of locations included in calculations",
      "yr_start: Start year for calculations",
      "yr_end: End year for calculations",
      "mean_SWE_mm: Mean SWE (mm) across all locations and years",
      "median_SWE_mm: Median SWE (mm) across all locations and years",
      "mean_DEPTH_cm: Mean snow depth (cm) across all locations and years",
      "median_DEPTH_cm: Median snow depth (cm) across all locations and years",
      "p.val_SWE_mean: P-value for Mann-Kendall trend test on territory-averaged SWE (mm)",
      "sens.slope_SWE_mean: Sen's slope for territory-averaged SWE (mm/year)",
      "p.val_DEPTH_mean: P-value for Mann-Kendall trend test on territory-averaged snow depth (cm)",
      "sens.slope_DEPTH_mean: Sen's slope for territory-averaged snow depth (cm/year)",
      "annual_prct_chg_SWE: Estimated annual percent change in territory-averaged SWE (mm)",
      "annual_prct_chg_DEPTH: Estimated annual percent change in territory-averaged snow depth (cm)",
      "description: Additional information about the calculations"
    ))

    head_measurements <- data.frame(c(
      "Description: Snow survey measurements for Yukon snow survey locations. Measurements are fetched in real-time and reflect the data at query time.",
      paste0(
        "Generated at : ",
        substr(format(Sys.time(), tz = "Etc/GMT+7"), 1, 16),
        " MST"
      ),
      "",
      "Fields information:",
      "location_code: Unique code for the snow survey location, with prefix corresponding to major drainage (08 = Alsek River, 09 = Yukon River, 10 = MacKenzie River) ",
      "parameter: Name of the measured parameter (snow water equivalent, snow depth)",
      "units: Units of the measured parameter",
      "sample_date: True date when the snow survey measurement was taken",
      "target_date: Target date for which the snow survey measurement is intended to represent",
      "year: Year of the target date",
      "month: Month of the target date. 2 = February, 3 = March, 4 = April, 5 = May, 5.5 = May 15",
      "result: Measured value for the parameter",
      "flag: Actual = averaged value from actual snow depth and snow water equivalent readings; Estimated SWE = averaged value from actual snow depth readings and estimated snow water equivalent result based on current snow depth and average historical density."
    ))
  }

  if (!is.null(save_path)) {
    wb <- openxlsx::createWorkbook()
    for (sheet_name in names(out)) {
      openxlsx::addWorksheet(wb, sheetName = sheet_name)
      if (sheet_name == "locations") {
        if (headers %in% c("both", "file")) {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = head_locations,
            startCol = 1,
            startRow = 1,
            colNames = FALSE
          )
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = nrow(head_locations) + 2
          )
        } else {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = 1
          )
        }
      } else if (sheet_name == "stats") {
        if (headers %in% c("both", "file")) {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = head_stats,
            startCol = 1,
            startRow = 1,
            colNames = FALSE
          )
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = nrow(head_stats) + 2
          )
        } else {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = 1
          )
        }
      } else if (sheet_name == "trends") {
        if (headers %in% c("both", "file")) {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = head_trends,
            startCol = 1,
            startRow = 1,
            colNames = FALSE
          )
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = nrow(head_trends) + 2
          )
        } else {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = 1
          )
        }
      } else if (sheet_name == "territory_stats_trends") {
        if (headers %in% c("both", "file")) {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = head_territory,
            startCol = 1,
            startRow = 1,
            colNames = FALSE
          )
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = nrow(head_territory) + 2
          )
        } else {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = 1
          )
        }
      } else if (sheet_name == "measurements") {
        if (headers %in% c("both", "file")) {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = head_measurements,
            startCol = 1,
            startRow = 1,
            colNames = FALSE
          )
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = nrow(head_measurements) + 2
          )
        } else {
          openxlsx::writeData(
            wb,
            sheet = sheet_name,
            x = out[[sheet_name]],
            startCol = 1,
            startRow = 1
          )
        }
      } else {
        openxlsx::writeData(wb, sheet = sheet_name, x = out[[sheet_name]])
      }
    }

    openxlsx::saveWorkbook(
      wb,
      file = paste0(save_path, "/SnowInfo_", Sys.Date(), "/snow survey.xlsx"),
      overwrite = TRUE
    )
  }

  if (plots) {
    if (plot_type == "combined") {
      out[["plots"]] <- plotsCombined
    } else if (plot_type == "separate") {
      out[["plots"]] <- list(
        "SWE" = plotsSWE,
        "Depth" = plotsDepth,
        "Density" = plotsDensity
      )
    }
  }

  # Add headers to the output object if requested. Same as above, but consider that the returned object must go to .csv
  if (headers %in% c("both", "object")) {
    out[["headers"]] <- list(
      "locations" = head_locations,
      "stats" = head_stats,
      "trends" = head_trends,
      "territory_stats_trends" = head_territory,
      "measurements" = head_measurements
    )
  }

  return(out)
} #End of function

# Callers supply one value per year in chronological order. Keep years paired
# with values because SWE and depth can be missing in different years.
snow_annual_trend <- function(years, values, min_years = 2L) {
  keep <- is.finite(years) & is.finite(values)
  years <- years[keep]
  values <- values[keep]
  n <- length(values)
  if (n < min_years) {
    return(list(estimates = NA_real_, p.value = NA_real_, parameter = n))
  }

  # Mann-Kendall depends only on order. Sen's slope needs the elapsed
  # calendar years for each pair, which sens.slope assumes are index gaps.
  pairs <- utils::combn(n, 2L)
  i <- pairs[1L, ]
  j <- pairs[2L, ]
  slope <- stats::median((values[j] - values[i]) / (years[j] - years[i]))
  # mk.test requires three observations, but territory means can have two.
  p <- if (n == 2L) {
    trend::sens.slope(values)$p.value
  } else {
    trend::mk.test(values)$p.value
  }
  list(estimates = slope, p.value = p, parameter = n)
}
