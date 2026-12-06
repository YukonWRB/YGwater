test_that("location and WWR maps defer expensive marker work", {
  locations_module <- paste(
    readLines(
      system.file(
        "apps/aqualink/modules/client/map/locationsMap.R",
        package = "YGwater"
      ),
      warn = FALSE
    ),
    collapse = "\n"
  )
  registry_module <- paste(
    readLines(
      system.file(
        "apps/aqualink/modules/client/WWR/registry_front_end.R",
        package = "YGwater"
      ),
      warn = FALSE
    ),
    collapse = "\n"
  )

  expect_false(grepl("leaflet::addTiles()", locations_module, fixed = TRUE))
  expect_false(grepl("leaflet::addTiles()", registry_module, fixed = TRUE))
  expect_false(grepl("popup = ~popup_html", locations_module, fixed = TRUE))
  expect_false(grepl("popup = ~popup_html", registry_module, fixed = TRUE))
  expect_match(
    locations_module,
    "popupData <- function(location_id)",
    fixed = TRUE
  )
  expect_match(
    registry_module,
    "popupData <- function(registry_id)",
    fixed = TRUE
  )
  expect_match(locations_module, "chunkedLoading = TRUE", fixed = TRUE)
  expect_match(registry_module, "chunkedLoading = TRUE", fixed = TRUE)
  expect_match(locations_module, "type_map[,", fixed = TRUE)
  expect_match(registry_module, "symbol_map[,", fixed = TRUE)
})

leaflet_map_test_module <- function(path) {
  module <- new.env(parent = asNamespace("YGwater"))
  for (package in c("shiny", "bslib")) {
    for (name in getNamespaceExports(package)) {
      module[[name]] <- getExportedValue(package, name)
    }
  }
  sys.source(system.file(path, package = "YGwater"), module)
  module$application_notifications_ui <- function(...) NULL
  module
}

test_that("the locations map debounces search and redraws only changed layers", {
  module <- leaflet_map_test_module("apps/aqualink/modules/client/map/locationsMap.R")
  module$map_location_module_data <- function(...) {
    list(
      locations = data.table::data.table(
        location_id = 1:2, longitude = c(-135, -136), latitude = 60:61,
        name = c("Alpine River", "Bear Creek"), name_fr = c("Alpine", "Bear"),
        location = c("A1", "B2"), type = "River", type_fr = "River"
      ),
      timeseries = data.table::data.table(
        location_id = rep(1:2, 2), parameter_id = 1L, media_id = 1L,
        data_type = rep(c("continuous", "discrete"), each = 2),
        start_date = as.Date("2020-01-01"), end_date = as.Date("2025-01-01")
      ),
      parameters = data.table::data.table(
        parameter_id = 1L, group_id = 1L, param_name = "Depth", param_name_fr = "Profondeur"
      ),
      locations_projects = data.table::data.table(project_id = 1L, location_id = 1L)
    )
  }
  calls <- new.env(parent = emptyenv())
  calls$methods <- character()
  mock <- shiny::MockShinySession$new()
  mock$userData$user_logged_in <- FALSE
  mock$sendCustomMessage <- function(type, message) {
    if (identical(type, "leaflet-calls")) {
      for (call in message$calls) {
        calls$methods <- c(calls$methods, call$method)
        if (identical(call$method, "addMarkers")) {
          calls$location_ids <- call$args[[4L]]
        }
      }
    }
  }

  shiny::testServer(
    module$mapLocs,
    args = list(language = shiny::reactiveValues(language = "English", abbrev = "en")),
    session = mock,
    {
      marker_updates <- c("clearMarkers", "clearMarkerClusters", "addMarkers")
      legend_updates <- c("removeControl", "addControl")
      take_calls <- function() {
        methods <- calls$methods
        calls$methods <- character()
        methods
      }

      session$setInputs(cluster_points = TRUE)
      expect_length(take_calls(), 0L)
      session$setInputs(map_rendered = list(instance = 1L, render = 1))
      expect_identical(take_calls(), c(marker_updates, legend_updates))
      session$setInputs(data_type = "continuous")
      expect_length(take_calls(), 0L)
      session$setInputs(cluster_points = FALSE)
      expect_identical(take_calls(), marker_updates)

      language$language <- "Fran\u00e7ais"
      language$abbrev <- "fr"
      session$flushReact()
      expect_identical(take_calls(), legend_updates)

      session$setInputs(location_name_search = "B")
      session$elapse(100)
      session$setInputs(location_name_search = "Alpine")
      session$elapse(100)
      expect_length(take_calls(), 0L)
      session$elapse(100)
      expect_identical(take_calls(), marker_updates)
      expect_identical(calls$location_ids, 1L)

      session$setInputs(project = "1", location_name_search = " alpine ")
      session$elapse(200)
      expect_length(take_calls(), 0L)
      session$setInputs(location_name_case_sensitive = TRUE)
      expect_identical(take_calls(), c(marker_updates[1:2], "removeControl"))
      session$setInputs(location_name_search = "no match")
      session$elapse(200)
      expect_length(take_calls(), 0L)
      session$setInputs(location_name_search = "")
      session$elapse(200)
      expect_identical(take_calls(), c(marker_updates, legend_updates))

      moduleData$locations <- data.table::copy(moduleData$locations)[
        location_id == 1L, longitude := -134
      ]
      session$flushReact()
      expect_identical(take_calls(), marker_updates)
      moduleData$locations <- data.table::copy(moduleData$locations)[
        location_id == 1L, type_fr := "Lac"
      ]
      session$flushReact()
      expect_identical(take_calls(), c(marker_updates, legend_updates))

      session$setInputs(map_rendered = list(instance = 2L, render = 2))
      expect_length(take_calls(), 0L)
      session$setInputs(map_rendered = list(instance = 1L, render = 3))
      expect_identical(take_calls(), c(marker_updates, legend_updates))
    }
  )
})

test_that("the registry preserves well and borehole symbols without redundant redraws", {
  module <- leaflet_map_test_module("apps/aqualink/modules/client/WWR/registry_front_end.R")
  module$wwr_module_data <- function(...) list(
    wells = data.table::data.table(
      registry_id = c("well_1", "well_2", "borehole_3"),
      has_well = c(TRUE, TRUE, FALSE),
      latitude = 60:62,
      longitude = -135:-137,
      well_name = c("Quartz Well", "Creek Well", NA_character_),
      borehole_name = c("Quartz", "Creek", "Ridge Core"),
      well_purpose_id = c(1L, 1L, NA_integer_),
      borehole_purpose_id = c(1L, 1L, 2L),
      completion_year = 2020L,
      depth_m = 10,
      static_water_level_m = c(1, 2, NA_real_)
    ),
    purposes = data.table::data.table(
      borehole_well_purpose_id = 1:2,
      purpose_name = c("Domestic", "Exploration"),
      purpose_name_fr = c("Domestique", "Exploration")
    )
  )
  calls <- new.env(parent = emptyenv())
  calls$methods <- character()
  mock <- shiny::MockShinySession$new()
  mock$userData$user_logged_in <- FALSE
  mock$sendCustomMessage <- function(type, message) {
    if (identical(type, "leaflet-calls")) {
      for (call in message$calls) {
        calls$methods <- c(calls$methods, call$method)
        if (identical(call$method, "addMarkers")) {
          calls$classes <- call$args[[3L]]$className
          calls$ids <- call$args[[4L]]
          calls$cluster_icon <- call$args[[9L]]$iconCreateFunction
        }
      }
    }
  }
  shiny::testServer(
    module$wellRegistry,
    args = list(language = shiny::reactiveValues(language = "English", abbrev = "en")),
    session = mock,
    {
      marker_updates <- c("clearMarkers", "clearMarkerClusters", "addMarkers")
      legend_updates <- c("removeControl", "addControl")
      take_calls <- function() {
        methods <- calls$methods
        calls$methods <- character()
        methods
      }

      session$setInputs(cluster_points = TRUE, map_rendered = list(instance = 1L, render = 1))
      expect_identical(take_calls(), c(marker_updates, legend_updates))
      expect_identical(calls$ids, c("well_1", "well_2"))
      expect_true(all(endsWith(calls$classes, "loc-fill-filled")))
      expect_identical(as.character(calls$cluster_icon), "wellRegistryClusterIcon")
      session$setInputs(yrs = c(2000L, 2025L))
      expect_length(take_calls(), 0L)

      session$setInputs(borehole_well_scope = "all")
      expect_identical(take_calls(), c(marker_updates, legend_updates))
      expect_true(endsWith(calls$classes[calls$ids == "borehole_3"], "loc-fill-hollow"))
      session$setInputs(well_name_search = "Creek")
      session$elapse(100)
      session$setInputs(well_name_search = "Ridge")
      session$elapse(100)
      expect_length(take_calls(), 0L)
      session$elapse(100)
      expect_identical(take_calls(), c(marker_updates, legend_updates))
      expect_identical(calls$ids, "borehole_3")

      session$setInputs(borehole_well_scope = "without_wells")
      expect_identical(take_calls(), legend_updates)
      moduleData$wells <- data.table::copy(moduleData$wells)[
        registry_id == "borehole_3", borehole_name := "Ridge Core 2"
      ]
      session$flushReact()
      expect_identical(take_calls(), marker_updates)
      session$setInputs(cluster_points = FALSE)
      expect_identical(take_calls(), marker_updates)
      expect_null(calls$cluster_icon)

      session$setInputs(map_rendered = list(instance = 1L, render = 2))
      expect_identical(take_calls(), c(marker_updates, legend_updates))
      session$setInputs(well_name_search = "no match")
      session$elapse(200)
      expect_identical(take_calls(), c(marker_updates[1:2], "removeControl"))
      session$setInputs(well_name_search = "still no match")
      session$elapse(200)
      expect_length(take_calls(), 0L)
    }
  )
})

test_that("continuous cache predicates apply to each timeseries", {
  cache_module <- paste(
    readLines(
      system.file(
        "apps/aqualink/modules/cache_functions.R",
        package = "YGwater"
      ),
      warn = FALSE
    ),
    collapse = "\n"
  )

  expect_match(
    cache_module,
    '"ts.start_datetime IS NOT NULL AND ts.end_datetime IS NOT NULL"',
    fixed = TRUE
  )
  expect_false(grepl(
    "EXISTS (\n       SELECT 1\n         FROM continuous.timeseries",
    cache_module,
    fixed = TRUE
  ))
  expect_match(
    cache_module,
    "(end_datetime AT TIME ZONE 'UTC')::date::text",
    fixed = TRUE
  )
})
