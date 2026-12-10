test_that("Add Location offers automatic elevation lookup", {
  module_path <- system.file(
    "apps/aqualink/modules/admin/locations/addLocation.R",
    package = "YGwater"
  )
  module <- paste(readLines(module_path, warn = FALSE), collapse = "\n")

  expect_match(
    module,
    "Elevation conversion (meters)",
    fixed = TRUE
  )
  expect_match(
    module,
    "leave it blank to estimate it automatically when the location is added",
    fixed = TRUE
  )
  expect_match(
    module,
    'automatic_elevation <- identical(input$mode, "add")',
    fixed = TRUE
  )
  expect_match(
    module,
    "conversion_m = if (automatic_elevation) NA_real_ else input$elev",
    fixed = TRUE
  )
  expect_match(
    module,
    "added_location <- AquaCache::addACLocation",
    fixed = TRUE
  )
})

test_that("elevation lookups publish only the current coordinate snapshot", {
  helpers <- new.env(parent = baseenv())
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/elevation_lookup.R",
      package = "YGwater"
    ),
    envir = helpers
  )
  mirai::daemons(1L, .compute = "YGwater_aqualink")
  on.exit(mirai::daemons(0L, .compute = "YGwater_aqualink"), add = TRUE)

  shiny::testServer(
    function(input, output, session) {
      lookup <- helpers$aqualink_elevation_lookup(
        function() list(lat = input$lat, lon = input$lon, mode = input$mode),
        lookup = function(lat, lon, details) {
          if (lon == -136) {
            stop("Service unavailable")
          }
          list(elevation = lat * 10, source = "test")
        }
      )
      shown <- shiny::reactiveVal(list())
      shiny::observeEvent(lookup$result(), {
        shown(c(shown(), list(lookup$result())))
      })
      fetch <- function() {
        lookup$task$invoke(shiny::isolate(lookup$coordinates()))
      }
      wait <- function() {
        deadline <- Sys.time() + 15
        while (shiny::isolate(lookup$task$status()) == "running") {
          if (Sys.time() > deadline) {
            stop("Elevation task timed out")
          }
          later::run_now(0.05)
          session$flushReact()
        }
      }
    },
    {
      session$setInputs(lat = 60, lon = -135, mode = "add")
      fetch()
      session$setInputs(lat = 61)
      session$setInputs(lat = 59)
      session$setInputs(lat = 60)
      wait()
      expect_length(shiny::isolate(shown()), 0L)

      session$setInputs(lon = -136)
      fetch()
      session$setInputs(lat = 62, lon = -135)
      fetch()
      wait()
      answers <- shiny::isolate(shown())
      expect_length(answers, 1L)
      expect_equal(answers[[1L]]$details$elevation, 620)

      session$setInputs(lon = -136)
      fetch()
      wait()
      answers <- shiny::isolate(shown())
      expect_length(answers, 2L)
      expect_match(answers[[2L]]$error, "Service unavailable")
    }
  )
})
