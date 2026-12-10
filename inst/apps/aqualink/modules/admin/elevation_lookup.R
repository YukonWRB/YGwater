# Each form supplies its current coordinates and any inputs that identify the
# record being edited. A new snapshot invalidates results from earlier edits,
# even if the user changes the coordinates back before the lookup completes.
aqualink_elevation_lookup <- function(
  read_coordinates,
  lookup = AquaCache::get_elevation
) {
  revision <- 0L
  coordinates <- shiny::reactive({
    request <- read_coordinates()
    revision <<- revision + 1L
    request$revision <- revision
    request
  })

  task <- shiny::ExtendedTask$new(function(request) {
    job <- mirai::mirai(
      lookup(lat = lat, lon = lon, details = TRUE),
      lookup = lookup,
      lat = request$lat,
      lon = request$lon,
      .compute = "YGwater_aqualink"
    )
    promises::then(
      job,
      onFulfilled = function(details) {
        list(request = request, details = details)
      },
      onRejected = function(error) {
        list(request = request, error = conditionMessage(error))
      }
    )
  }) |>
    bslib::bind_task_button("fetch_elevation")

  result <- shiny::reactive({
    answer <- task$result()
    if (identical(answer$request, coordinates())) {
      answer
    }
  })
  list(coordinates = coordinates, task = task, result = result)
}
