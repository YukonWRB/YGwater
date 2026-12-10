existing_discrete_sample_module <- function() {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/discreteData/addDiscData.R",
      package = "YGwater"
    ),
    env
  )
  env
}

test_that("parsed workbook rows start without an existing destination sample", {
  env <- existing_discrete_sample_module()
  profile <- data.frame(timezone = "UTC")
  profile$defaults <- I(list(list(
    media_id = 1L,
    collection_method_id = 27L,
    sample_type_id = 34L,
    owner = 1L,
    result_type_id = 2L,
    matrix_state_id = 1L,
    result_value_type_id = 1L
  )))
  rows <- env$addDiscData_common_rows(
    source_code = "LAB",
    profile = profile,
    source_location_name = "Site",
    sample_date = "2026-11-09",
    sample_time = "12:00:00",
    source_sample_id = "LAB-1",
    source_parameter_code = "A",
    source_parameter_name = "Analyte",
    source_unit = "mg/L",
    result_raw = "12"
  )
  expect_identical(rows$existing_sample_id, NA_integer_)
  expect_identical(rows$existing_sample_version, NA_character_)
})

test_that("selecting an existing sample preserves workbook/result identifiers", {
  env <- existing_discrete_sample_module()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 2L), ]
  rows$sample_key <- "lab-sample"
  rows$source_sample_id <- "LAB-123"
  rows$source_row_number <- 2:3
  rows$source_code <- "Laboratory"
  rows$lab_sample_no <- "LAB-123"
  rows$result <- c(12, 34)
  rows$sample_group_id <- 99L
  original <- rows
  target <- rows[1L, ]
  target$sample_id <- 12L
  target$sample_version <- "2026-11-09 12:00:00+00"
  target$datetime <- as.POSIXct("2026-11-01 10:00:00", tz = "UTC")
  target$media_id <- 1L
  target$location_id <- 3L
  target$sample_note <- "Existing collection metadata"
  staged <- env$addDiscData_use_existing_sample(rows, "lab-sample", target)
  expect_identical(rows, original)
  expect_identical(staged$existing_sample_id, c(12L, 12L))
  expect_identical(
    staged$existing_sample_version,
    rep(target$sample_version, 2L)
  )
  expect_identical(staged$datetime, rep(target$datetime, 2L))
  expect_identical(staged$source_sample_id, original$source_sample_id)
  expect_identical(staged$lab_sample_no, original$lab_sample_no)
  expect_identical(staged$result, original$result)
  expect_true(all(is.na(staged$sample_group_id)))
  expect_identical(staged$sample_note, rep(target$sample_note, 2L))
})

test_that("refreshing mappings retains the explicit destination sample", {
  env <- existing_discrete_sample_module()
  previous <- env$addDiscData_empty_table()[NA_integer_, ]
  previous$source_sample_id <- "LAB-123"
  previous$sample_key <- "source-key"
  previous$source_row_number <- 2L
  previous$source_parameter_code <- "A"
  previous$source_unit <- "mg/L"
  current <- previous
  current$existing_sample_id <- 12L
  current$existing_sample_version <- "version"
  current$datetime <- as.POSIXct("2026-11-01", tz = "UTC")
  refreshed <- previous
  refreshed$parameter_id <- 5L
  result <- env$addDiscData_merge_preview_edits(refreshed, current, previous)
  expect_identical(result$existing_sample_id, 12L)
  expect_identical(result$existing_sample_version, "version")
  expect_identical(result$datetime, current$datetime)
  expect_identical(result$parameter_id, 5L)
})

test_that("refreshing mappings preserves only meaningful edits and added rows", {
  env <- existing_discrete_sample_module()
  previous <- env$addDiscData_empty_table()[rep(NA_integer_, 3L), ]
  previous$source_row_number <- 1:3
  previous$source_sample_id <- "LAB-123"
  previous$result <- c(10, 20, 30)
  current <- previous[c(3L, 1L, 2L, NA_integer_), ]
  current$source_row_number[[4]] <- 4L
  current$result <- c(31, 10 + 1e-10, 21, 40)
  refreshed <- previous[c(2L, 1L), ]
  refreshed$result <- c(200, 100)
  refreshed$source_parameter_code <- "Corrected code"

  merged <- env$addDiscData_merge_preview_edits(refreshed, current, previous)

  expect_identical(merged$source_row_number, c(2L, 1L, 3L, 4L))
  expect_identical(merged$result, c(21, 100, 31, 40))
  expect_identical(
    merged$source_parameter_code,
    c(
      "Corrected code",
      "Corrected code",
      NA_character_,
      NA_character_
    )
  )
})

test_that("one-to-one suggestions distinguish duplicates and leave ties for review", {
  env <- existing_discrete_sample_module()
  source <- data.frame(
    sample_key = c(
      "routine",
      "duplicate",
      "two routine candidates",
      "one more routine",
      "sub-location"
    ),
    sample_type_id = c(34L, 5L, 34L, 34L, 34L),
    sub_location_id = c(
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_
    )
  )
  candidates <- data.frame(
    sample_key = source$sample_key[c(1, 1, 2, 2, 3, 3, 4, 5)],
    sample_id = c(10L, 20L, 10L, 20L, 30L, 40L, 40L, 50L),
    sample_type_id = c(34L, 5L, 34L, 5L, 34L, 34L, 34L, 34L),
    sub_location_id = c(rep(NA_integer_, 7L), 9L)
  )
  expect_identical(
    env$addDiscData_unambiguous_matches(candidates, source),
    c(1L, 4L)
  )
})

test_that("selected and bulk reviews use the same candidate rules as preview counts", {
  env <- existing_discrete_sample_module()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 4L), ]
  rows$sample_key <- c("Routine", "Replicate", "Other", "Linked")
  rows$source_sample_id <- rows$sample_key
  rows$sample_type_id <- c(34L, 5L, 34L, 34L)
  rows$location_id <- c(1L, 1L, 2L, 3L)
  rows$datetime <- as.POSIXct("2026-06-26 16:25:00", tz = "UTC")
  rows$existing_sample_id[4L] <- 301L
  stored_matches <- data.frame(
    sample_key = rep(rows$sample_key, c(2L, 2L, 1L, 1L)),
    sample_id = c(101L, 102L, 101L, 102L, 201L, 301L),
    sample_type_id = c(34L, 5L, 34L, 5L, 1L, 34L)
  )
  search <- NULL
  env$addDiscData_find_sample_matches <- function(
    con,
    samples,
    hours,
    field_visit_id,
    include_result_types
  ) {
    search <<- list(
      keys = samples$sample_key,
      hours = hours,
      details = include_result_types
    )
    stored_matches[
      stored_matches$sample_key %in% samples$sample_key,
      ,
      drop = FALSE
    ]
  }
  flagged <- env$addDiscData_unlinked_sample_candidates(
    NULL,
    rows,
    NA_integer_,
    exclude_linked_destinations = TRUE
  )
  expect_identical(search$keys, c("Routine", "Replicate", "Other"))
  expect_identical(search$hours, 24L)
  expect_false(search$details)
  expect_identical(flagged$sample_id, c(101L, 102L, 201L))

  statements <- as.list(body(env$addDiscData)[[2]][[3]][[3]])[-1L]
  search_assignment <- Filter(
    function(x) {
      is.call(x) &&
        identical(x[[1L]], quote(`<-`)) &&
        identical(x[[2L]], quote(search_sample_matches))
    },
    statements
  )[[1L]]
  state <- new.env(parent = env)
  state$data <- list(raw_file_path = "fixture.xlsx", preview_is_stale = FALSE)
  state$session <- list(userData = list(AquaCache = NULL))
  state$input <- list()
  state$sample_location_rows <- function() rows
  state$sample_match_review <- function(review) {
    if (!missing(review)) {
      state$review <- review
    }
    state$review
  }
  eval(search_assignment, state)
  for (name in c("sample_match_windows", "show_sample_match_review")) {
    assignment <- Filter(
      function(x) {
        is.call(x) &&
          identical(x[[1L]], quote(`<-`)) &&
          identical(x[[2L]], as.name(name))
      },
      statements
    )[[1L]]
    eval(assignment, state)
  }
  state$can_link_existing_sample <- function() TRUE
  state$ns <- identity
  for (name in c(
    "helpText",
    "fluidRow",
    "column",
    "selectInput",
    "actionButton",
    "uiOutput",
    "req"
  )) {
    state[[name]] <- getExportedValue("shiny", name)
  }
  state$tags <- htmltools::tags
  state$show_sample_link_dialog <- function(title, ..., action, size) {
    state$dialog <- as.character(htmltools::tagList(...))
  }
  state$show_sample_match_review("Routine")
  expect_identical(
    state$sample_match_windows,
    c(
      "1 day" = 24L,
      "2 days" = 48L,
      "3 days" = 72L,
      "7 days" = 168L,
      "14 days" = 336L
    )
  )
  expect_match(state$dialog, '<option value="336">14 days', fixed = TRUE)
  expect_identical(
    state$review$candidates,
    flagged[flagged$sample_key == "Routine", ]
  )
  expect_identical(search, list(keys = "Routine", hours = 24L, details = TRUE))
  search_event <- Filter(
    function(x) {
      is.call(x) &&
        identical(x[[1L]], quote(observeEvent)) &&
        identical(x[[2L]], quote(input$search_sample_matches))
    },
    statements
  )[[1L]]
  state$input$sample_match_hours <- "336"
  eval(search_event[[3L]], state)
  expect_identical(search$keys, "Routine")
  expect_identical(search$hours, 336L)

  state$search_sample_matches(24L)
  expect_identical(state$review$candidates, flagged)

  # A stored destination assigned elsewhere in the preview is unavailable
  # for review, but still counts when checking whether a new upload is distinct.
  rows$existing_sample_id[4L] <- 101L
  state$search_sample_matches(24L, "Routine")
  expect_equal(nrow(state$review$candidates), 0L)
  expect_identical(
    env$addDiscData_unlinked_sample_candidates(
      NULL,
      rows,
      NA_integer_,
      sample_key = "Routine"
    )$sample_id,
    101L
  )
})

test_that("conflict choices retain one result per analytical identity", {
  env <- existing_discrete_sample_module()
  resolve <- env$addDiscData_resolve_result_conflicts
  conflicts <- data.frame(
    conflict_group = c(1L, 1L, 3L, 3L, 5L),
    upload_row = 1:5,
    stored_id = c(12L, 12L, NA_integer_, NA_integer_, 42L),
    stored_version = c("1", "1", NA_character_, NA_character_, "2"),
    can_use_incoming = c(TRUE, TRUE, TRUE, TRUE, FALSE)
  )
  resolved <- resolve(conflicts, c("1" = 2L, "3" = 4L, "5" = 0L))
  expect_identical(resolved$skip, c(1L, 3L, 5L))
  expect_identical(resolved$replace$stored_id, 12L)
  expect_identical(resolved$replace$upload_row, 2L)
  expect_identical(resolved$kept_existing, 1L)
  expect_error(resolve(conflicts, c("1" = 0L, "3" = 4L)), "each conflict")
  expect_error(resolve(conflicts, c("1" = 0L, "3" = 0L, "5" = 0L)), "available")
  expect_error(resolve(conflicts, c("1" = 0L, "3" = 4L, "5" = 5L)), "available")
})

test_that("identical results are skipped without selecting a conflict choice", {
  env <- existing_discrete_sample_module()
  conflicts <- data.frame(
    conflict_group = c(1L, 1L, 3L, 3L, 5L),
    upload_row = 1:5,
    stored_id = c(12L, 12L, NA_integer_, NA_integer_, 42L),
    stored_version = c("1", "1", NA_character_, NA_character_, "2"),
    can_use_incoming = c(FALSE, FALSE, TRUE, TRUE, TRUE),
    identical_duplicate = c(TRUE, TRUE, TRUE, TRUE, FALSE)
  )
  resolved <- env$addDiscData_resolve_result_conflicts(conflicts, c("5" = 5L))
  expect_identical(resolved$skip, c(1L, 2L, 4L))
  expect_identical(resolved$replace$stored_id, 42L)
  expect_identical(resolved$identical_skipped, 3L)
  expect_identical(unique(resolved$identical_stored$stored_id), 12L)
  resolved <- env$addDiscData_resolve_result_conflicts(conflicts[1:4, ], NULL)
  expect_identical(resolved$skip, c(1L, 2L, 4L))
  expect_equal(nrow(resolved$replace), 0L)
})

test_that("field readings with different analysis times can coexist or replace one stored result", {
  env <- existing_discrete_sample_module()
  conflicts <- data.frame(
    conflict_group = 1L,
    upload_row = 1L,
    stored_id = 21L,
    stored_version = "v1",
    can_use_incoming = TRUE,
    identical_duplicate = FALSE,
    analysis_time_variant = TRUE
  )
  resolve <- env$addDiscData_resolve_result_conflicts
  expect_identical(resolve(conflicts, c("1" = "0"))$skip, 1L)
  both <- resolve(conflicts, c("1" = "1"))
  expect_length(both$skip, 0L)
  expect_equal(nrow(both$replace), 0L)
  expect_identical(resolve(conflicts, c("1" = "1:21"))$replace$stored_id, 21L)

  protected <- conflicts
  protected$can_use_incoming <- FALSE
  expect_length(resolve(protected, c("1" = "1"))$skip, 0L)
  expect_error(resolve(protected, c("1" = "1:21")), "available")

  second <- transform(conflicts, conflict_group = 2L, upload_row = 2L)
  expect_error(
    resolve(rbind(conflicts, second), c("1" = "1:21", "2" = "2:21")),
    "one replacement for each stored result"
  )
})
