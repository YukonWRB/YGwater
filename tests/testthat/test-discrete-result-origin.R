test_that("origin preferences match within a sample and analytical identity", {
  rows <- data.frame(
    result_id = 1:8, result_type = c("aquacache", "lab", "lab", rep("field", 5)),
    sample_id = c(rep(1L, 7), 2L), parameter_id = 15L,
    matrix_state_id = c(1,1,1,2,1,1,1,1),
    sample_fraction_id = c(NA,NA,NA,NA,2,NA,NA,NA),
    reporting_basis_id = NA_integer_, result_speciation_id = NA_integer_,
    result_target_id = NA_integer_, endpoint_mode = NA_character_,
    endpoint_ph = c(NA,NA,NA,NA,NA,7,NA,NA),
    analysis_conditions_key = c(rep(NA,6), "other", NA)
  )
  chosen <- function(origin) select_result_origin(rows, origin)$result_id
  expect_equal(chosen("prefer_aquacache"), c(1L,4:8))
  expect_equal(chosen("prefer_reported"), 2:8)
  expect_equal(chosen("both"), 1:8)
  expect_equal(chosen("aquacache"), 1L)
  expect_equal(chosen("reported"), 2:8)
})

test_that("location suggestions follow the medium and tolerate missing defaults", {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(system.file("apps/aqualink/modules/admin/resultCatalogue.R", package="YGwater"), env)
  locations <- data.frame(location_id = 1:2, default_media_id = c(3L,NA))
  media <- data.frame(media_id = 3L, default_matrix_state_id = 2L)
  expect_equal(env$medium_matrix(media, env$location_medium(locations, "1")), 2L)
  expect_true(is.na(env$medium_matrix(media, env$location_medium(locations, "2"))))
  expect_true(is.na(env$location_medium(locations, NULL)))
  expect_true(is.na(env$location_medium(locations["location_id"], "1")))
})
