#' Function for creating snow bulletin (Rmarkdown)- internal
#'
#' @description
#' This function generates the snow bulletin for a specified date as a Microsoft Word document on a Yukon Government template.
#'
#' This function fetches data from the local postgresql hydrometric database created/maintained by the AquaCache package; see details for more info on database connections.
#'
#' @details
#' To download data, you MUST have the database credentials loaded into your .Renviron profile. See function [AquaConnect()] for more information, and contact the database administrator/data scientist for credentials or help.
#'
#' If you also wish to synchronize timeseries on our database with new data provided by others (such as when the WSC adjusts or publishes flow values) you must also have write credentials to the database. Connection for this will be done with [AquaCache::AquaConnect()]. Please talk to the Data Scientist to get these credentials.
#'
#' @param year Year for which the snow bulletin is to be created.
#' @param month Month for which the snow bulletin is to be created. Options are 3, 4 or 5.
#' @param save_path The path to the directory (folder) where the report should be saved. Enter the path as a character string.
#' @param scale Scale of the snow bulletin plots. Default is 1. Enter a scale number above or below 1 to get larger or smaller titles and axis labels.
#' @param basins The name of the sub_basin you wish to generate. One or many of "Upper Yukon", "Teslin", "Central Yukon", "Pelly", "Stewart", "White", "Lower Yukon", "Porcupine", "Peel", "Liard", "Alsek". North Slope will be added when AquaCache is updated with the new snow database. Default is NULL, where all basins are shown in bulletin.
#' @param synchronize Should the timeseries be synchronized with source data? If TRUE, all timeseries used in the snow bulletin will be synchronized. If FALSE (default), none will be synchronized. This requires installation of the AquaCache package (installed or updated each time this function is run with synchronize = TRUE) as well as write privileges to the database. See Details for more info.
#' @param language The language of the snow bulletin. Currently only changes language of plots. Options are "english" and "french" or "francais". Default is "english".
#' @param con A connection to the AquaCache database. If left NULL connection will be attempted with function [AquaConnect()] using default arguments. Note that if synchronize = TRUE this connection must have edit privileges to the database!!!
#' @param start_year_historical The start year for the historical period used in the snow bulletin.
#' @param end_year_historical The end year for the historical period used in the snow bulletin.
#' @return A snow bulletin in Microsoft Word format.
#'
#' @export
#'

snowBulletin <- function(
  year,
  month,
  save_path = NULL,
  scale = 1,
  basins = NULL,
  synchronize = FALSE,
  language = "english",
  start_year_historical = 1991,
  end_year_historical = 2020,
  con = NULL
) {
  #Check parameters
  #Language
  if (!(language %in% c("french", "english", "francais", "fran"))) {
    stop(
      "Parameter 'language' must be one of the options: 'english' or 'french'."
    )
  }

  # Make sure officer is installed
  rlang::check_installed(
    "officer",
    reason = "necessary to create word document with special formatting using Rmarkdown."
  )
  # Make sure officedown is installed
  rlang::check_installed(
    "officedown",
    reason = "necessary to create word document with special formatting using Rmarkdown."
  )
  # Make sure knitr is installed
  rlang::check_installed(
    "knitr",
    reason = "necessary to create a report using Rmarkdown."
  )
  rlang::check_installed(
    "rmarkdown",
    reason = "necessary to render the report."
  )
  rlang::check_installed(
    "flextable",
    reason = "necessary to create report tables."
  )

  # Select save path
  if (!is.null(save_path)) {
    if (save_path %in% c("Choose", "choose")) {
      # print("Select the folder where you want this graph saved.")
      save_path <- rstudioapi::selectDirectory(
        caption = "Select Save Folder",
        path = file.path(Sys.getenv("USERPROFILE"), "Desktop")
      )
    } else {
      if (!dir.exists(save_path)) {
        stop(
          "The directory you pointed to with parameter 'save_path' does not exist"
        )
      }
    }
  }

  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }

  ## Synchronize time series of interest
  # Check for credentials with read/write authority
  if (synchronize) {
    # Make sure most recent version of AquaCache R package is downloaded
    if (!rlang::is_installed("AquaCache", version = "2.8.4")) {
      stop(
        "You must have AquaCache package version 2.8.4 or newer installed to synchronize data with source. Please install the package and try again, or run without synchronization."
      )
    }
    if (DBI::dbIsReadOnly(con)) {
      message(
        "User does not have read/write database privileges required for synchronizing data with source. Data was not synchronized."
      )
    } else {
      message(
        "Synchronizing necessary timeseries. This could take a while, please be patient."
      )
      # TODO: this now calls several locations which are part of the 'sample_series' table.
      target_sample_series <- DBI::dbGetQuery(
        con,
        "SELECT ss.sample_series_id
         FROM discrete.sample_series ss
         WHERE EXISTS (
           SELECT 1
           FROM discrete.sample_series_source_adapters ssa
           WHERE ssa.sample_series_id = ss.sample_series_id
             AND ssa.source_fx = 'downloadSnowCourseYG'
             AND ssa.active
             AND ssa.synchronize_priority IS NOT NULL
         )"
      ) # Snow survey sites
      AquaCache::synchronize_discrete(
        con = con,
        sample_series_id = target_sample_series$sample_series_id,
        start_datetime = paste0(year - 1, "-09-01")
      )
      AquaCache::synchronize_continuous(
        con = con,
        timeseries_id = c(
          20,
          145,
          51,
          75,
          122, # For plot A
          649,
          217,
          85,
          317, # For other plot A
          #663, 665, 666, 668, 664, 671, 667, # For plot c (cannot be synchronized)
          484,
          532,
          540,
          500,
          548,
          492,
          556,
          508, # For plot D
          30,
          31,
          38,
          48,
          57,
          81,
          69,
          71,
          107,
          132,
          110,
          14
        ),
        start_datetime = paste0(year - 1, "-09-01")
      )
    }
  }

  ### Generate a snow bulletin for the whole territory###
  if (is.null(basins)) {
    basins <- c(
      "Upper Yukon",
      "Teslin",
      "Central Yukon",
      "Pelly",
      "Stewart",
      "White",
      "Lower Yukon",
      "Porcupine",
      "Peel",
      "Liard",
      "Alsek"
    )
  } else {
    # Check that basin names are correct
    for (b in basins) {
      if (
        !(b %in%
          c(
            "Upper Yukon",
            "Teslin",
            "Central Yukon",
            "Pelly",
            "Stewart",
            "White",
            "Lower Yukon",
            "Porcupine",
            "Peel",
            "Liard",
            "Alsek"
          ))
      ) {
        basins <- basins[!basins %in% b]
        message(
          b,
          " is not a basin option and was not output in the snow bulletin word document. Please check spelling."
        )
      }
    }
    if (length(basins) == 0) {
      stop(
        "There are no valid basins requested. Please check the basin names and try again."
      )
    }
  }

  ### Generate a snow bulletin for specified basins ###

  rmarkdown::render(
    input = system.file("rmd", "Snow_bulletin.Rmd", package = "YGwater"),
    output_file = if (language == "french") {
      paste0(
        "Bulletin nivometrique ",
        year,
        "-0",
        month,
        " emit ",
        format(Sys.time(), "%Y-%m-%d %H%M")
      )
    } else {
      paste0(
        "Snow Bulletin ",
        year,
        "-0",
        month,
        " issued ",
        format(Sys.time(), "%Y-%m-%d %H%M")
      )
    },
    output_dir = save_path,
    intermediates_dir = save_path,
    # officedown sizes figures from fig.width/fig.height, not the page, so maps
    # overflow; word_document fits them to the text width.
    output_format = rmarkdown::word_document(
      reference_docx = if (language == "french") {
        system.file(
          "rmd",
          "style_template_snowbull_fr.docx",
          package = "YGwater"
        )
      } else {
        system.file(
          "rmd",
          "style_template_snowbull_en.docx",
          package = "YGwater"
        )
      }
    ),
    params = list(
      year = year,
      month = month,
      scale = scale,
      basins = basins,
      language = language,
      start_year_historical = start_year_historical,
      end_year_historical = end_year_historical,
      reference_docx = if (language == "french") {
        "style_template_snowbull_fr.docx"
      } else {
        "style_template_snowbull_en.docx"
      },
      title_var = if (language == "english") {
        "  \n  \n  \nYukon Snow Survey  \nBulletin & Water  \nSupply Forecast"
      } else {
        "  \n  \n  \nBulletin des relev\u00E9s  \nnivom\u00E9triques et des  \npr\u00E9visions hydrologiques  \ndu Yukon"
      },
      con = con
    )
  )
}
