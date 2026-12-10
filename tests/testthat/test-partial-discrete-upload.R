partial_upload_environment <- function() {
  env <- new.env(parent = asNamespace("YGwater"))
  path <- Sys.getenv("YGWATER_PARTIAL_MODULE")
  if (!nzchar(path)) {
    path <- system.file(
      "apps/aqualink/modules/admin/discreteData/addDiscData.R",
      package = "YGwater"
    )
  }
  sys.source(path, env)
  env
}

test_that("partial plans include only assigned results and preserve sample edits", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 380), ]
  rows$source_code <- "review"
  rows$sample_key <- rep(paste0("sample", 1:4), each = 95)
  rows$source_sample_id <- rows$sample_key
  rows$source_parameter_code <- rep(paste0("p", 1:95), 4)
  rows$source_parameter_name <- rows$source_parameter_code
  rows$source_unit <- "mg/L"
  rows$sample_group_id <- rep(41:44, each = 95)
  rows$location_id <- rep(c(1L, 2L, 3L, NA_integer_), each = 95)
  assigned <- rep(1:95 %in% c(8, 34, 57, 81), 4)
  rows$parameter_id[assigned] <- 36L
  original <- rows
  plan <- env$addDiscData_upload_plan(rows)
  expect_identical(rows, original)
  expect_equal(
    c(plan$total_results, plan$included_results, plan$omitted_results),
    c(380, 16, 364)
  )
  expect_equal(c(plan$total_samples, plan$included_samples), c(4, 4))
  expect_equal(sum(plan$omissions$results), 364)
  expect_equal(nrow(plan$omissions), 91)
  expect_identical(plan$df$sample_group_id, rep(41:44, each = 4))
  expect_true(all(is.na(plan$df$location_id[plan$df$sample_key == "sample4"])))
  expect_equal(nrow(plan$omitted_samples), 0)
})

test_that("manual shells and result-flag skips have separate inclusion rules", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 7), ]
  rows$source_code <- c("YGwater-manual", "YGwater-manual", rep("review", 5))
  rows$sample_key <- paste0("s", 1:7)
  rows$source_sample_id <- rows$sample_key
  rows$source_parameter_code <- paste0("p", 1:7)
  rows$parameter_id <- c(
    NA_integer_,
    36L,
    36L,
    NA_integer_,
    NA_integer_,
    36L,
    0L
  )
  rows$result_flag_action[c(3, 4)] <- "skip_result"
  plan <- env$addDiscData_upload_plan(rows)
  expect_equal(plan$total_results, 6)
  expect_equal(plan$included_results, 3)
  expect_equal(plan$omitted_results, 3)
  expect_equal(plan$flag_skipped_results, 2)
  expect_equal(plan$unmapped_results, 1)
  expect_identical(plan$df$sample_key, c("s2", "s6", "s7"))
  expect_identical(plan$df$parameter_id, c(36L, 36L, 0L))
  expect_setequal(plan$omitted_samples$sample_key, c("s3", "s4", "s5"))
})

test_that("mapped analytical errors are not silently omitted", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[NA_integer_, ]
  rows$source_code <- "review"
  rows$sample_key <- "s1"
  rows$parameter_id <- 36L
  rows$endpoint_mode <- "fixed"
  rows$endpoint_ph <- NA_real_
  plan <- env$addDiscData_upload_plan(rows)
  expect_equal(plan$included_results, 1)
  expect_equal(plan$omitted_results, 0)
  expect_error(
    AquaCache::validateResultChemistry(
      NULL,
      plan$df,
      parameters = data.frame(parameter_id = 36L)
    ),
    "finite pH"
  )
})

test_that("empty and entirely unmapped previews cannot produce uploadable rows", {
  env <- partial_upload_environment()
  plan <- env$addDiscData_upload_plan(env$addDiscData_empty_table())
  expect_equal(plan$total_results, 0)
  expect_equal(nrow(plan$df), 0)
  rows <- env$addDiscData_empty_table()[NA_integer_, ]
  rows$source_code <- "review"
  rows$sample_key <- "s1"
  rows$source_sample_id <- "s1"
  plan <- env$addDiscData_upload_plan(rows)
  expect_equal(plan$omitted_results, 1)
  expect_equal(nrow(plan$df), 0)
  expect_identical(plan$omitted_samples$sample_key, "s1")
})

test_that("the upload worker requires acknowledgement before connecting", {
  env <- partial_upload_environment()
  outcome <- env$addDiscData_run_upload(list(
    upload_coverage = list(omitted_result_rows = 1L),
    partial_upload_acknowledged = FALSE
  ))
  expect_false(outcome$ok)
  expect_match(outcome$message, "Acknowledge")
})

test_that("fully mapped previews retain every result without omissions", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 3), ]
  rows$source_code <- "review"
  rows$sample_key <- c("s1", "s1", "s2")
  rows$source_sample_id <- rows$sample_key
  rows$parameter_id <- c(36L, 37L, 36L)
  rows$result <- c(0.1, 0.2, 0.3)
  plan <- env$addDiscData_upload_plan(rows)
  expect_equal(
    c(plan$total_results, plan$included_results, plan$omitted_results),
    c(3, 3, 0)
  )
  expect_identical(plan$df$parameter_id, rows$parameter_id)
  expect_identical(plan$df$result, rows$result)
  expect_equal(nrow(plan$omissions), 0)
  expect_equal(nrow(plan$omitted_samples), 0)
})

test_that("selecting one sample records other samples as explicit omissions", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 4), ]
  rows$source_code <- "review"
  rows$sample_key <- rep(c("s1", "s2"), each = 2)
  rows$source_sample_id <- rows$sample_key
  rows$parameter_id <- c(36L, NA_integer_, 36L, 37L)
  original <- rows
  plan <- env$addDiscData_upload_plan(rows, "s1")
  expect_identical(rows, original)
  expect_identical(plan$df$sample_key, "s1")
  expect_equal(
    c(plan$total_results, plan$included_results, plan$omitted_results),
    c(4, 1, 3)
  )
  expect_equal(c(plan$sample_excluded_results, plan$unmapped_results), c(2, 1))
  expect_equal(sum(plan$omissions$results), 3)
  expect_identical(plan$omitted_samples$sample_key, "s2")
  expect_equal(nrow(env$addDiscData_upload_plan(rows, character())$df), 0)
  expect_equal(nrow(env$addDiscData_upload_plan(rows, "missing")$df), 0)
})

test_that("result identity conflicts identify the matching preview row or database result", {
  env <- partial_upload_environment()
  env$addDiscData_mapping_snapshot <- function(...) list()
  worker <- YGwater:::mirai_worker_environment(
    "addDiscData_run_upload",
    source_env = env
  )
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 2L), ]
  rows$sample_key <- "file-sample"
  rows$source_sample_id <- "LAB-1"
  rows$existing_sample_id <- 19L
  rows$existing_sample_version <- "current"
  rows$media_id <- 1L
  rows$source_code <- "BV"
  rows$source_row_number <- c(171L, 172L)
  rows$source_parameter_name <- c("low molecular weight PAH", "total PAH")
  rows$source_parameter_code <- c("PAH_LIGHT", "TOTALPAH")
  rows$parameter_id <- 570L
  request <- list(
    df = rows,
    profile = data.frame(import_profile_id = 1L),
    mapping_snapshot = list(),
    sample_preview_rows = c(3L, 3L),
    result_preview_rows = c(139L, 140L),
    result_parameter_names = rep("polycyclic aromatic hydrocarbons", 2L)
  )
  local_mocked_bindings(AquaConnect = function(...) "db", .package = "YGwater")
  local_mocked_bindings(
    createImportRun = function(...) 42L,
    .package = "AquaCache"
  )
  commands <- character()
  attempts <- 0L
  existing <- FALSE
  local_mocked_bindings(
    dbListFields = function(...) character(),
    dbDisconnect = function(...) NULL,
    dbExecute = function(conn, statement, ...) {
      commands <<- c(commands, statement)
      0L
    },
    dbGetQuery = function(conn, statement, params = NULL) {
      if (grepl("WITH incoming AS", statement, fixed = TRUE)) {
        return(data.frame())
      }
      if (grepl("FROM discrete.import_sources", statement, fixed = TRUE)) {
        return(data.frame(import_source_id = 1L, source_code = "BV"))
      }
      if (
        grepl("SELECT s.sample_id, sd.document_id", statement, fixed = TRUE)
      ) {
        return(data.frame(sample_id = integer(), document_id = integer()))
      }
      if (grepl("FROM discrete.samples WHERE", statement, fixed = TRUE)) {
        target <- rows[1L, ]
        target$sample_id <- 19L
        target$sample_version <- "current"
        return(target)
      }
      if (grepl("INSERT INTO discrete.results", statement, fixed = TRUE)) {
        attempts <<- attempts + 1L
        if (attempts == 1L && !existing) {
          return(data.frame(result_id = 21L))
        }
        stop(
          'duplicate key value violates unique constraint "results_analytical_identity"'
        )
      }
      if (
        grepl("SELECT result_id FROM discrete.results", statement, fixed = TRUE)
      ) {
        expect_identical(params[1:2], list(19L, 570L))
        expect_identical(tail(commands, 1L), "ROLLBACK")
        return(data.frame(result_id = 21L))
      }
      stop("Unexpected query")
    },
    .package = "DBI"
  )

  staged <- worker$addDiscData_run_upload(request)
  expect_false(staged$ok)
  expect_match(
    staged$message,
    "sample LAB-1 (sample row 3), result row 140, source file row 172",
    fixed = TRUE
  )
  expect_match(
    staged$message,
    "source analyte 'total PAH' [TOTALPAH]",
    fixed = TRUE
  )
  expect_match(
    staged$message,
    "result row 139, source file row 171, source analyte 'low molecular weight PAH' [PAH_LIGHT] in this upload",
    fixed = TRUE
  )
  expect_match(staged$message, "polycyclic aromatic hydrocarbons", fixed = TRUE)
  expect_match(staged$message, "Nothing was uploaded", fixed = TRUE)

  existing <- TRUE
  persisted <- worker$addDiscData_run_upload(request)
  expect_false(persisted$ok)
  expect_match(
    persisted$message,
    "AquaCache result 21 on sample 19",
    fixed = TRUE
  )
  expect_identical(commands, rep(c("BEGIN", "ROLLBACK"), 2L))
})

test_that("an unreviewed sample match or result conflict stops before writing", {
  env <- partial_upload_environment()
  rows <- env$addDiscData_empty_table()[NA_integer_, ]
  rows$sample_key <- "source sample"
  rows$existing_sample_id <- 19L
  candidates <- data.frame(sample_key = "source sample", sample_id = 88L)
  conflicts <- data.frame(
    upload_row = 1L,
    conflict_group = 1L,
    stored_id = 21L,
    can_use_incoming = TRUE
  )
  worker <- YGwater:::mirai_worker_environment(
    "addDiscData_run_upload",
    source_env = env
  )
  worker$addDiscData_unlinked_sample_candidates <- function(...) candidates
  worker$addDiscData_find_result_conflicts <- function(...) conflicts
  local_mocked_bindings(AquaConnect = function(...) "db", .package = "YGwater")
  commands <- character()
  local_mocked_bindings(
    dbDisconnect = function(...) NULL,
    dbExecute = function(conn, statement, ...) {
      commands <<- c(commands, statement)
      0L
    },
    .package = "DBI"
  )
  request <- list(df = rows)
  result <- worker$addDiscData_run_upload(request)
  expect_match(result$message, "sample matches have changed")
  request$approved_sample_matches <- candidates
  result <- worker$addDiscData_run_upload(request)
  expect_match(result$message, "Conflicting results have changed")
  request$approved_result_conflicts <- conflicts
  result <- worker$addDiscData_run_upload(request)
  expect_match(result$message, "each conflict")
  expect_identical(commands, rep(c("BEGIN", "ROLLBACK"), 3L))
})

test_that("an approved replacement updates the stored result and rejects a concurrent change", {
  env <- partial_upload_environment()
  conflicts <- data.frame(
    upload_row = 1L,
    conflict_group = 1L,
    stored_id = 21L,
    stored_version = "v1",
    can_use_incoming = TRUE
  )
  worker <- YGwater:::mirai_worker_environment(
    "addDiscData_run_upload",
    source_env = env
  )
  worker$addDiscData_find_result_conflicts <- function(...) conflicts
  df <- env$addDiscData_empty_table()[rep(NA_integer_, 2L), ]
  df$sample_key <- c("source-measurement", "new-collection")
  df$source_code <- "YGwater-manual"
  df$location_id <- 34L
  df$existing_sample_id <- c(19L, NA_integer_)
  df$existing_sample_version <- c("current", NA_character_)
  df$media_id <- 1L
  df$result <- 7.2
  df$sample_note[1L] <- "Field notes from the incoming sample"
  request <- list(
    df = df,
    locations = data.frame(location_id = 34L, name = "Site"),
    sub_locations = data.frame(
      sub_location_id = integer(),
      sub_location_name = character()
    ),
    approved_result_conflicts = conflicts,
    result_conflict_choices = c("1" = 1L)
  )
  local_mocked_bindings(AquaConnect = function(...) "db", .package = "YGwater")
  commands <- character()
  replacement <- NULL
  sample_update <- NULL
  move_sample <- FALSE
  visit_id <- NA_integer_
  documents_to_lock <- NULL
  documents_to_sync <- NULL
  local_mocked_bindings(
    lock_sample_documents = function(con, document_ids) {
      documents_to_lock <<- document_ids
    },
    sync_sample_document_visibility = function(con, document_ids, sample_ids) {
      documents_to_sync <<- sample_ids
    },
    .package = "YGwater"
  )
  updated <- 1L
  fail_insert <- FALSE
  local_mocked_bindings(
    dbListFields = function(...) character(),
    dbDisconnect = function(...) NULL,
    dbGetQuery = function(conn, statement, params = NULL, ...) {
      if (startsWith(statement, "DELETE FROM discrete.results")) {
        commands <<- c(commands, "remove stored result")
        expect_identical(params, list(23L, 19L, "v1"))
        return(data.frame(version = "v1"))
      }
      if (startsWith(statement, "UPDATE discrete.results")) {
        commands <<- c(commands, "edit stored result")
        expect_identical(params[1:3], list(21L, 19L, "v1"))
        expect_match(params[[4L]], '"result_type_id":2', fixed = TRUE)
        return(data.frame(version = "v2"))
      }
      if (grepl("FROM discrete.import_sources", statement, fixed = TRUE)) {
        return(data.frame(
          import_source_id = integer(),
          source_code = character()
        ))
      }
      if (grepl("FROM discrete.samples WHERE", statement, fixed = TRUE)) {
        target <- df[1L, ]
        target$sample_id <- 19L
        target$sample_version <- "current"
        target$sample_note <- NA_character_
        target$location_id <- 34L
        target$media_id <- 1L
        target$field_visit_id <- visit_id
        return(target)
      }
      if (
        grepl("SELECT s.sample_id, sd.document_id", statement, fixed = TRUE)
      ) {
        if (move_sample) {
          return(data.frame(sample_id = 19L, document_id = 81L))
        }
        return(data.frame(sample_id = integer(), document_id = integer()))
      }
      if (grepl("FROM field.field_visits", statement, fixed = TRUE)) {
        return(data.frame(location_id = 34L, sub_location_id = NA_integer_))
      }
      if (grepl("INSERT INTO discrete.samples", statement, fixed = TRUE)) {
        return(data.frame(sample_id = 20L))
      }
      if (grepl("INSERT INTO discrete.results", statement, fixed = TRUE)) {
        if (fail_insert) {
          stop("Incoming result failed")
        }
        return(data.frame(result_id = 22L))
      }
      if (grepl("SELECT result_id AS stored_id", statement, fixed = TRUE)) {
        return(data.frame(stored_id = 21L, stored_version = "v1"))
      }
      stop("Unexpected query")
    },
    dbExecute = function(conn, statement, params = NULL, ...) {
      commands <<- c(commands, statement)
      if (startsWith(statement, "UPDATE discrete.samples")) {
        sample_update <<- params
        return(1L)
      }
      if (startsWith(statement, "UPDATE discrete.results")) {
        replacement <<- params
        return(updated)
      }
      0L
    },
    .package = "DBI"
  )
  replaced <- worker$addDiscData_run_upload(request)
  expect_true(replaced$ok, info = replaced$message)
  expect_identical(replaced$updated_samples, 1L)
  expect_identical(
    sample_update,
    list("Field notes from the incoming sample", 19L)
  )
  expect_identical(replaced$replaced_results, 1L)
  expect_identical(replaced$inserted_results, 1L)
  expect_identical(replaced$created_sample_ids, 20L)
  expect_identical(replaced$written_result_ids, c(21L, 22L))
  expect_identical(replaced$replaced_result_ids, 21L)
  expect_identical(replacement[[1L]], 7.2)
  expect_identical(replacement[11:13], list(21L, 19L, "v1"))
  expect_identical(tail(commands, 1L), "COMMIT")

  request$result_conflict_choices <- c("1" = 0L)
  replacement <- NULL
  kept <- worker$addDiscData_run_upload(request)
  expect_true(kept$ok, info = kept$message)
  expect_identical(kept$kept_existing_results, 1L)
  expect_identical(kept$written_result_ids, 22L)
  expect_identical(kept$replaced_result_ids, integer())
  expect_null(replacement)

  request$result_conflict_choices <- c("1" = 1L)
  updated <- 0L
  refused <- worker$addDiscData_run_upload(request)
  expect_false(refused$ok)
  expect_match(refused$message, "result changed")
  expect_identical(tail(commands, 1L), "ROLLBACK")

  conflicts$identical_duplicate <- TRUE
  request$approved_result_conflicts <- conflicts
  request$result_conflict_choices <- NULL
  replacement <- NULL
  duplicate <- worker$addDiscData_run_upload(request)
  expect_true(duplicate$ok, info = duplicate$message)
  expect_identical(duplicate$identical_skipped_results, 1L)
  expect_identical(duplicate$updated_samples, 1L)
  expect_identical(duplicate$written_result_ids, 22L)
  expect_null(replacement)

  conflicts$identical_duplicate <- FALSE
  conflicts$analysis_time_variant <- TRUE
  request$approved_result_conflicts <- conflicts
  request$result_conflict_choices <- c("1" = "1:21")
  updated <- 1L
  preferred_field <- worker$addDiscData_run_upload(request)
  expect_true(preferred_field$ok, info = preferred_field$message)
  expect_identical(preferred_field$replaced_result_ids, 21L)
  expect_true(replacement[[14L]])
  expect_true(is.na(replacement[[15L]]))

  move_sample <- TRUE
  request$df$location_id[1L] <- 35L
  request$df$media_id[1L] <- 2L
  request$df$sampling_org_id[1L] <- 14L
  request$locations <- rbind(
    request$locations,
    data.frame(location_id = 35L, name = "New site")
  )
  moved <- worker$addDiscData_run_upload(request)
  expect_true(moved$ok, info = moved$message)
  expect_identical(
    sample_update,
    list(35L, 2L, 14L, "Field notes from the incoming sample", 19L)
  )
  expect_identical(documents_to_lock, 81L)
  expect_identical(documents_to_sync, 19L)

  visit_id <- 12L
  sample_update <- NULL
  rejected_move <- worker$addDiscData_run_upload(request)
  expect_false(rejected_move$ok)
  expect_match(rejected_move$message, "must use its field visit's location")
  expect_null(sample_update)
  expect_identical(tail(commands, 1L), "ROLLBACK")

  visit_id <- NA_integer_
  request$stored_result_changes <- list(
    "21" = list(
      result_id = 21L,
      sample_id = 19L,
      sample_key = "source-measurement",
      stored_version = "v1",
      new_values = list(result_type_id = 2L)
    ),
    "23" = list(
      result_id = 23L,
      sample_id = 19L,
      sample_key = "source-measurement",
      stored_version = "v1",
      new_values = NULL
    )
  )
  with_changes <- worker$addDiscData_run_upload(request)
  expect_true(with_changes$ok, info = with_changes$message)
  expect_identical(with_changes$edited_stored_results, 1L)
  expect_identical(with_changes$removed_stored_results, 1L)
  expect_identical(replacement[[13L]], "v2")

  commands <- character()
  fail_insert <- TRUE
  failed <- worker$addDiscData_run_upload(request)
  expect_false(failed$ok)
  expect_match(failed$message, "Incoming result failed")
  expect_identical(
    commands[1:3],
    c("BEGIN", "remove stored result", "edit stored result")
  )
  expect_identical(tail(commands, 1L), "ROLLBACK")
})

test_that("upload review requires confirmation of distinct samples and each conflicting result", {
  env <- partial_upload_environment()
  state <- new.env(parent = env)
  state$input <- new.env()
  state$ns <- identity
  state$session <- list(userData = list(AquaCache = NULL))
  state$tags <- htmltools::tags
  for (name in c(
    "req",
    "tagList",
    "modalDialog",
    "checkboxInput",
    "actionButton",
    "radioButtons"
  )) {
    state[[name]] <- getExportedValue("shiny", name)
  }
  state$showModal <- function(html) state$modal <- as.character(html)
  state$removeModal <- function() NULL
  state$showNotification <- function(text, ...) state$notification <- text
  state$pending_upload_review <- function(pending) {
    if (!missing(pending)) {
      state$pending <- pending
    }
    state$pending
  }
  state$upload_review_number <- function(revision) {
    if (!missing(revision)) {
      state$revision <- revision
    }
    state$revision
  }
  state$revision <- 0L
  state$start_upload <- function(request) state$started <- request
  rows <- env$addDiscData_empty_table()[rep(NA_integer_, 2L), ]
  rows$source_sample_id <- c("Linked", "New")
  rows$sample_key <- rows$source_sample_id
  rows$existing_sample_id[1L] <- 19L
  rows$parameter_id <- 1L
  rows$matrix_state_id <- 1L
  rows$result <- c(7.2, 7.7)
  state$params <- function() {
    data.frame(parameter_id = 1L, unit_liquid = "pH units")
  }
  state$matrix_states <- data.frame(
    matrix_state_id = 1L,
    matrix_state_code = "liquid"
  )
  state$result_conditions <- data.frame()
  state$prepare_upload_request <- function() {
    list(
      request = list(
        df = rows,
        result_parameter_names = c("pH", "pH"),
        result_preview_rows = c(1L, 1L)
      ),
      plan = list(omitted_results = 0L)
    )
  }
  state$addDiscData_unlinked_sample_candidates <- function(...) {
    data.frame(sample_key = "New", sample_id = 91L)
  }
  state$addDiscData_find_result_conflicts <- function(...) {
    data.frame(
      upload_row = 1L,
      conflict_group = 1L,
      stored_id = 21L,
      stored_version = "v1",
      stored_value = 7.1,
      stored_condition = NA_integer_,
      stored_limit = NA_real_,
      stored_lab_sample = NA_character_,
      stored_lab_report = NA_character_,
      can_use_incoming = TRUE
    )
  }
  statements <- as.list(body(env$addDiscData)[[2]][[3]][[3]])[-1L]
  choice_builder <- Filter(
    function(x) {
      is.call(x) &&
        identical(x[[1]], quote(`<-`)) &&
        identical(x[[2]], quote(upload_result_choices))
    },
    statements
  )[[1L]]
  eval(choice_builder, state)
  event_handler <- function(event) {
    observer <- Filter(
      function(x) {
        is.call(x) &&
          identical(x[[1]], quote(observeEvent)) &&
          identical(x[[2]], event)
      },
      statements
    )[[1L]]
    eval(as.call(list(quote(`function`), pairlist(), observer[[3]])), state)
  }
  event_handler(quote(input$upload))()
  expect_match(state$modal, "Possible existing samples")
  expect_match(state$modal, "Resolve conflicting results")
  expect_match(state$modal, "Keep AquaCache result 21")
  expect_match(state$modal, "Keep incoming result Linked")
  variant <- state$pending
  variant$manual_conflicts$analysis_time_variant <- TRUE
  variant$manual_conflicts$stored_analysis_datetime <- as.POSIXct(
    "2026-09-15 07:00:00",
    tz = "UTC"
  )
  choices <- as.character(htmltools::tagList(state$upload_result_choices(
    variant
  )))
  expect_match(choices, "Keep existing reading only")
  expect_match(choices, "Keep both")
  expect_match(choices, "Replace AquaCache result 21")
  expect_match(choices, "2026-09-15 07:00:00 UTC")
  expect_match(choices, "no analysis time")
  confirm <- event_handler(quote(input$confirm_upload_review))
  confirm()
  expect_match(state$notification, "distinct samples")
  expect_null(state$started)
  state$input$acknowledge_distinct_samples_1 <- TRUE
  confirm()
  expect_match(state$notification, "each conflict")
  expect_null(state$started)
  state$input$keep_result_1_1 <- "1"
  confirm()
  expect_identical(state$started$approved_sample_matches$sample_id, 91L)
  expect_identical(state$started$result_conflict_choices, c("1" = "1"))
})
