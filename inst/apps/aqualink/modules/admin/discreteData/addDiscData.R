# UI and server code for adding discrete samples and results.
# This module is sourced into Shiny environments as well as the package.
.datatable.aware <- TRUE

addDiscData_empty_table <- function() {
  data.frame(
    sample_key = character(),
    existing_sample_id = integer(),
    existing_sample_version = character(),
    source_location_name = character(),
    location_mapping_status = character(),
    location_mapping_candidates = character(),
    location_id = integer(),
    sub_location_id = integer(),
    datetime = as.POSIXct(character(), tz = "UTC"),
    target_datetime = as.POSIXct(character(), tz = "UTC"),
    depth_height_m = numeric(),
    media_id = integer(),
    collection_method_id = integer(),
    sample_type_id = integer(),
    sample_group_id = integer(),
    sample_volume_ml = numeric(),
    purge_volume_l = numeric(),
    purge_time_min = numeric(),
    flow_rate_l_min = numeric(),
    wave_height_m = numeric(),
    sample_grade_type_id = integer(),
    sample_approval_type_id = integer(),
    sample_qualifier = integer(),
    commissioning_org_id = integer(),
    sampling_org_id = integer(),
    sample_note = character(),
    source_sample_type = character(),
    owner = integer(),
    contributor = integer(),
    sample_no_source_update = logical(),
    result_no_source_update = logical(),
    source_sample_id = character(),
    lab_report_no = character(),
    lab_sample_no = character(),
    source_parameter_code = character(),
    source_parameter_name = character(),
    source_unit = character(),
    source_matching_values = character(),
    parameter_mapping_id = integer(),
    parameter_id = integer(),
    result_type_id = integer(),
    protocol_method_id = integer(),
    matrix_state_id = integer(),
    sample_fraction_id = integer(),
    result_value_type_id = integer(),
    reporting_basis_id = integer(),
    result_speciation_id = integer(),
    result_target_id = integer(),
    endpoint_mode = character(),
    endpoint_ph = numeric(),
    analysis_conditions = character(),
    source_result_text = character(),
    source_result = numeric(),
    source_result_condition_id = integer(),
    source_result_condition_value = numeric(),
    source_result_flag = character(),
    source_result_flag_column = character(),
    source_method_detection_limit = numeric(),
    source_reporting_detection_limit = numeric(),
    result = numeric(),
    result_condition_id = integer(),
    result_condition_value = numeric(),
    result_flag_action = character(),
    conversion = numeric(),
    result_offset = numeric(),
    lab_id = integer(),
    grade_type_id = integer(),
    approval_type_id = integer(),
    analysis_datetime = as.POSIXct(character(), tz = "UTC"),
    source_note = character(),
    note = character(),
    mapping_status = character(),
    source_code = character(),
    source_row_number = integer(),
    preview_removed_result_key = character(),
    stringsAsFactors = FALSE
  )
}

addDiscData_empty_profiles <- function() {
  data.frame(
    import_profile_id = integer(),
    import_source_id = integer(),
    source_code = character(),
    source_name = character(),
    excluded_analytes = I(list()),
    profile_code = character(),
    profile_name = character(),
    profile_description = character(),
    file_type = character(),
    parser_type = character(),
    sheet_strategy = character(),
    sheet_name = character(),
    sheet_index = integer(),
    header_row = integer(),
    units_row = integer(),
    parameter_row = integer(),
    data_start_row = integer(),
    datetime_origin = character(),
    timezone = character(),
    column_map = I(list()),
    wide_config = I(list()),
    defaults = I(list()),
    sample_identity = I(list()),
    result_identity = I(list()),
    validation_rules = I(list()),
    active = logical(),
    note = character(),
    stringsAsFactors = FALSE
  )
}

# Editable collection metadata for the upload preview.
addDiscData_sample_metadata <- function() {
  c(
    location_id = "Location",
    sub_location_id = "Sub-location",
    datetime = "Sample datetime UTC",
    target_datetime = "Target datetime",
    depth_height_m = "Depth/height (m)",
    media_id = "Media",
    collection_method_id = "Collection method",
    sample_type_id = "Sample type",
    sample_volume_ml = "Sample volume (mL)",
    purge_volume_l = "Purge volume (L)",
    purge_time_min = "Purge time (min)",
    flow_rate_l_min = "Flow rate (L/min)",
    wave_height_m = "Wave height (m)",
    sample_grade_type_id = "Sample grade",
    sample_approval_type_id = "Sample approval",
    owner = "Owner",
    contributor = "Contributor",
    commissioning_org_id = "Commissioning organization",
    sampling_org_id = "Sampling organization",
    sample_note = "Sample note"
  )
}

addDiscData_linked_sample_fields <- c(
  names(addDiscData_sample_metadata()),
  "sample_no_source_update"
)

# Compare only populated incoming fields. A missing incoming value never clears
# a stored value. Explicit choices can still clear an optional field.
addDiscData_compare_sample_metadata <- function(stored, incoming) {
  # Location and media identify the destination at link time. Any correction
  # to those fields is made explicitly in the linked sample editor.
  fields <- setdiff(
    names(addDiscData_sample_metadata()),
    c("location_id", "media_id")
  )
  has_stored <- vapply(stored[fields], addDiscData_present, logical(1))
  has_incoming <- vapply(incoming[fields], addDiscData_present, logical(1))
  changed <- addDiscData_changed_sample_fields(stored, incoming)
  list(
    fill = fields[!has_stored & has_incoming],
    conflicts = intersect(fields[has_stored & has_incoming], changed)
  )
}

addDiscData_changed_sample_fields <- function(stored, draft) {
  fields <- names(addDiscData_sample_metadata())
  fields[vapply(
    fields,
    function(field) {
      before <- stored[[field]]
      after <- draft[[field]]
      !(isTRUE(before == after) || (is.na(before) && is.na(after)))
    },
    logical(1)
  )]
}

# Stage a destination without changing any incoming result or source identifiers.
addDiscData_use_existing_sample <- function(rows, sample_key, target) {
  stopifnot(nrow(target) == length(sample_key), !anyDuplicated(sample_key))
  destination <- match(rows$sample_key, sample_key)
  ix <- which(!is.na(destination))
  out <- data.table::copy(rows)
  for (field in addDiscData_linked_sample_fields) {
    out[[field]][ix] <- target[[field]][destination[ix]]
  }
  out$sample_group_id[ix] <- NA_integer_
  out$existing_sample_id[ix] <- as.integer(target$sample_id[destination[ix]])
  out$existing_sample_version[
    ix
  ] <- as.character(target$sample_version[destination[ix]])
  out$location_mapping_status[ix] <- "existing AquaCache sample"
  out
}

addDiscData_find_sample_matches <- function(
  con,
  samples,
  hours = 24L,
  field_visit_id = NA_integer_,
  include_result_types = TRUE
) {
  incoming <- samples[, c(
    "sample_key",
    "location_id",
    "sub_location_id",
    "media_id"
  )]
  incoming$datetime <- format(
    samples$datetime,
    "%Y-%m-%dT%H:%M:%OS6Z",
    tz = "UTC"
  )
  result_types_sql <- if (include_result_types) {
    "EXISTS (SELECT 1 FROM discrete.results r JOIN discrete.result_types rt
             USING (result_type_id) WHERE r.sample_id = s.sample_id
             AND rt.result_type = 'field') AS has_field_results,
     EXISTS (SELECT 1 FROM discrete.results r JOIN discrete.result_types rt
             USING (result_type_id) WHERE r.sample_id = s.sample_id
             AND rt.result_type = 'lab') AS has_lab_results"
  } else {
    "FALSE AS has_field_results, FALSE AS has_lab_results"
  }
  DBI::dbGetQuery(
    con,
    paste0(
      "SELECT i.sample_key, s.sample_id, s.datetime, s.external_sample_id, mt.media_type,
            s.sub_location_id, s.depth_height_m, s.sample_type_id, st.sample_type,
            COALESCE(s.modified, s.created)::text AS sample_version,
            extract(epoch FROM s.datetime - i.datetime)::double precision / 3600 AS hours_apart,
            ",
      result_types_sql,
      "
       FROM jsonb_to_recordset($1::jsonb) AS i(
              sample_key text, location_id integer, sub_location_id integer,
              media_id integer, datetime timestamptz)
       JOIN discrete.samples s ON s.location_id = i.location_id
          AND (i.media_id IS NULL OR s.media_id = i.media_id)
          AND s.datetime BETWEEN i.datetime - make_interval(hours => $2::integer)
                             AND i.datetime + make_interval(hours => $2::integer)
          AND (i.sub_location_id IS NULL OR s.sub_location_id IS NULL
               OR s.sub_location_id = i.sub_location_id)
          AND ($3::integer IS NULL OR s.field_visit_id = $3)
       JOIN discrete.sample_types st USING (sample_type_id)
       JOIN public.media_types mt ON mt.media_id = s.media_id
       ORDER BY i.sample_key, abs(extract(epoch FROM s.datetime - i.datetime)), s.sample_id"
    ),
    params = list(
      jsonlite::toJSON(incoming, dataframe = "rows", na = "null"),
      hours,
      field_visit_id
    )
  )
}

addDiscData_unlinked_sample_candidates <- function(
  con,
  rows,
  field_visit_id,
  sample_key = NULL,
  hours = 24L,
  include_result_types = FALSE,
  exclude_linked_destinations = FALSE
) {
  eligible <- is.na(rows$existing_sample_id) &
    !is.na(rows$location_id) &
    !is.na(rows$datetime) &
    !duplicated(rows$sample_key) &
    (is.null(sample_key) | rows$sample_key %in% sample_key)
  if (!any(eligible)) {
    return(data.frame())
  }
  samples <- rows[eligible, , drop = FALSE]
  candidates <- addDiscData_find_sample_matches(
    con,
    samples,
    hours = hours,
    field_visit_id = field_visit_id,
    include_result_types = include_result_types
  )
  # A recorded routine sample and its field replicate can share the same
  # time and location. Prefer candidates of the incoming sample's own type.
  # Leave other types available for review when there is no same-type record.
  i <- match(candidates$sample_key, samples$sample_key)
  same_type <- which(candidates$sample_type_id == samples$sample_type_id[i])
  preferred <- !candidates$sample_key %in% candidates$sample_key[same_type]
  preferred[same_type] <- TRUE
  if (exclude_linked_destinations) {
    preferred <- preferred & !candidates$sample_id %in% rows$existing_sample_id
  }
  candidates[preferred, , drop = FALSE]
}

# A suggestion requires one candidate of the same sample type and a compatible
# sub-location, with no other source row able to claim that candidate.
addDiscData_unambiguous_matches <- function(candidates, samples) {
  i <- match(candidates$sample_key, samples$sample_key)
  same_type <- which(candidates$sample_type_id == samples$sample_type_id[i])
  by_source <- candidates$sample_key[same_type]
  by_target <- candidates$sample_id[same_type]
  unambiguous <- same_type[
    !(duplicated(by_source) |
      duplicated(by_source, fromLast = TRUE) |
      duplicated(by_target) |
      duplicated(by_target, fromLast = TRUE))
  ]
  sub_location <- samples$sub_location_id[i[unambiguous]]
  candidate_sub_location <- candidates$sub_location_id[unambiguous]
  compatible_sub_location <-
    (is.na(sub_location) & is.na(candidate_sub_location)) |
    (!is.na(sub_location) &
      !is.na(candidate_sub_location) &
      sub_location == candidate_sub_location)
  unambiguous[compatible_sub_location]
}

addDiscData_sample_targets <- function(con, sample_ids) {
  DBI::dbGetQuery(
    con,
    "SELECT s.*, s.grade_type_id AS sample_grade_type_id,
            s.approval_type_id AS sample_approval_type_id,
            s.note AS sample_note, s.no_source_update AS sample_no_source_update,
            COALESCE(s.modified,s.created)::text AS sample_version,
            array_to_json(s.share_with)::text AS share_json,
            array_to_json(ARRAY(SELECT gm.sample_group_id FROM discrete.sample_group_members gm
              WHERE gm.sample_id = s.sample_id ORDER BY gm.sample_group_id))::text AS group_json,
            array_to_json(ARRAY(SELECT sq.qualifier_type_id FROM discrete.sample_qualifiers sq
              WHERE sq.sample_id = s.sample_id ORDER BY sq.qualifier_type_id))::text AS qualifier_json,
            array_to_json(ARRAY(SELECT so.observer_id FROM discrete.sample_observers so
              WHERE so.sample_id = s.sample_id AND so.observer_role = 'sampler'
              ORDER BY so.observer_id))::text AS sampler_json
       FROM discrete.samples s WHERE sample_id = ANY($1::integer[])",
    params = list(paste0(
      "{",
      paste(as.integer(sample_ids), collapse = ","),
      "}"
    ))
  )
}

addDiscData_merge_preview_edits <- function(recalculated, current, previous) {
  removed <- rep(FALSE, nrow(current))
  if (!is.null(current$preview_removed_result_key)) {
    removed <- !is.na(current$preview_removed_result_key)
  }
  if (!nrow(current) || (!nrow(previous) && !any(removed))) {
    return(recalculated)
  }

  key_fields <- intersect(
    c(
      "source_row_number",
      "source_sample_id",
      "source_parameter_code",
      "source_unit",
      "source_matching_values",
      "source_result_flag"
    ),
    names(recalculated)
  )
  if (!length(key_fields)) {
    return(recalculated)
  }
  make_keys <- function(rows, fields = key_fields) {
    values <- lapply(fields, function(name) {
      value <- as.character(rows[[name]])
      value[is.na(value)] <- ""
      value
    })
    key <- do.call(paste, c(values, sep = "\r"))
    occurrence <- data.table::rowid(key)
    paste(key, occurrence, sep = "\r")
  }

  current_keys <- make_keys(current)
  previous_keys <- make_keys(previous)
  recalculated_keys <- make_keys(recalculated)
  # Keep removed rows in the draft so duplicate source rows retain their order
  # and a removal survives even when the source row temporarily disappears.
  saved_keys <- which(addDiscData_present(current$preview_removed_result_key))
  current_keys[saved_keys] <- current$preview_removed_result_key[saved_keys]
  previous_index <- match(current_keys, previous_keys)
  recalculated_index <- match(current_keys, recalculated_keys)
  removed_matches <- which(removed & !is.na(recalculated_index))
  if (length(removed_matches)) {
    recalculated$preview_removed_result_key[recalculated_index[
      removed_matches
    ]] <-
      current_keys[removed_matches]
  }
  fallback_fields <- intersect(
    c("source_row_number", "source_sample_id"),
    key_fields
  )
  if (length(fallback_fields) && anyNA(recalculated_index)) {
    fallback_current <- make_keys(current, fallback_fields)
    fallback_previous <- make_keys(previous, fallback_fields)
    fallback_recalculated <- make_keys(recalculated, fallback_fields)
    missing_match <- which(is.na(recalculated_index) & !removed)
    fallback_old <- match(fallback_current[missing_match], fallback_previous)
    fallback_new <- match(
      fallback_current[missing_match],
      fallback_recalculated
    )
    use_fallback <- !is.na(fallback_old) & !is.na(fallback_new)
    previous_index[missing_match[use_fallback]] <- fallback_old[use_fallback]
    recalculated_index[missing_match[use_fallback]] <- fallback_new[
      use_fallback
    ]
  }
  edit_columns <- intersect(
    c(
      "existing_sample_id",
      "existing_sample_version",
      "location_id",
      "sub_location_id",
      "location_mapping_status",
      "datetime",
      "target_datetime",
      "depth_height_m",
      "media_id",
      "collection_method_id",
      "sample_type_id",
      "sample_group_id",
      "sample_volume_ml",
      "purge_volume_l",
      "purge_time_min",
      "flow_rate_l_min",
      "wave_height_m",
      "sample_grade_type_id",
      "sample_approval_type_id",
      "sample_qualifier",
      "commissioning_org_id",
      "sampling_org_id",
      "sample_note",
      "owner",
      "contributor",
      "sample_no_source_update",
      "result_no_source_update",
      "parameter_id",
      "mapping_status",
      "result_type_id",
      "protocol_method_id",
      "matrix_state_id",
      "sample_fraction_id",
      "result_value_type_id",
      "reporting_basis_id",
      "result_speciation_id",
      "result_target_id",
      "endpoint_mode",
      "endpoint_ph",
      "analysis_conditions",
      "result",
      "result_condition_id",
      "result_condition_value",
      "lab_id",
      "grade_type_id",
      "approval_type_id",
      "analysis_datetime",
      "lab_report_no",
      "lab_sample_no",
      "note"
    ),
    intersect(names(current), names(previous))
  )
  keep <- is.na(previous_index)
  matched <- which(!keep)
  for (name in edit_columns) {
    edited <- current[[name]][matched]
    original <- previous[[name]][previous_index[matched]]
    if (identical(edited, original)) {
      next
    }

    # Most cells are untouched. Compare those in bulk and keep the original
    # scalar comparison for differences, including numeric and time tolerances.
    comparable <- typeof(edited) == typeof(original) &&
      ((is.atomic(edited) && is.vector(edited) && is.vector(original)) ||
        (inherits(edited, "POSIXct") &&
          identical(attributes(edited), attributes(original))))
    candidates <- if (comparable) {
      equal <- edited == original
      which(!(equal %in% TRUE | (is.na(edited) & is.na(original))))
    } else {
      seq_along(matched)
    }
    changed <- matched[candidates[vapply(
      candidates,
      function(i) {
        !isTRUE(all.equal(
          edited[i],
          original[i],
          check.attributes = FALSE
        ))
      },
      logical(1)
    )]]
    new_index <- recalculated_index[changed]
    missing <- is.na(new_index)
    keep[changed[missing]] <- TRUE
    if (any(!missing)) {
      recalculated[[name]][new_index[!missing]] <- current[[name]][changed[
        !missing
      ]]
    }
  }

  # A linked sample is a single draft across all of its results, including any
  # new result rows introduced during a mapping refresh.
  linked <- current[
    !is.na(current$existing_sample_id) &
      !duplicated(current$sample_key),
    ,
    drop = FALSE
  ]
  destination <- match(recalculated$sample_key, linked$sample_key)
  ix <- which(!is.na(destination))
  if (length(ix)) {
    for (field in c(
      addDiscData_linked_sample_fields,
      "existing_sample_id",
      "existing_sample_version",
      "sample_group_id",
      "location_mapping_status"
    )) {
      recalculated[[field]][ix] <- linked[[field]][destination[ix]]
    }
  }

  keep[removed] <- is.na(recalculated_index[removed])
  if (any(removed & keep)) {
    current$preview_removed_result_key[removed & keep] <- current_keys[
      removed & keep
    ]
  }
  if (any(keep)) {
    preserved <- current[keep, names(recalculated), drop = FALSE]
    recalculated <- data.table::rbindlist(
      list(recalculated, preserved),
      fill = TRUE,
      use.names = TRUE
    ) |>
      as.data.frame()
  }
  rownames(recalculated) <- NULL
  recalculated
}

addDiscData_sample_group_labels <- function(sample_groups) {
  if (!nrow(sample_groups)) {
    return(character())
  }
  group_code <- as.character(sample_groups$group_code)
  group_name <- as.character(sample_groups$group_name)
  group_code[is.na(group_code)] <- ""
  group_name[is.na(group_name)] <- ""
  group_code <- trimws(group_code)
  group_name <- trimws(group_name)
  identifier <- ifelse(
    nzchar(group_code),
    ifelse(
      nzchar(group_name),
      paste(group_code, group_name, sep = " — "),
      group_code
    ),
    group_name
  )
  paste(sample_groups$group_type, identifier, sep = ": ")
}

addDiscData_observer_labels <- function(observers) {
  if (!nrow(observers)) {
    return(character())
  }
  first <- trimws(as.character(observers$observer_first))
  last <- trimws(as.character(observers$observer_last))
  organization <- trimws(as.character(observers$organization))
  first[is.na(first)] <- ""
  last[is.na(last)] <- ""
  organization[is.na(organization)] <- ""
  ifelse(
    nzchar(organization),
    paste0(first, " ", last, " (", organization, ")"),
    paste(first, last)
  )
}

addDiscData_read_profiles <- function(con) {
  profiles <- AquaCache::getImportProfiles(
    con = con,
    active = TRUE,
    parse_json = TRUE
  )
  if (!nrow(profiles)) {
    return(addDiscData_empty_profiles())
  }
  profiles
}

addDiscData_profile_value <- function(profile, name, default = NULL) {
  if (!(name %in% names(profile)) || !length(profile[[name]])) {
    return(default)
  }
  value <- profile[[name]][[1]]
  if (is.null(value) || (length(value) == 1L && is.na(value))) {
    return(default)
  }
  value
}

addDiscData_profile_key <- function(source_code, profile_code) {
  # Keep option values free of carriage returns, which HTML select controls normalize.
  paste(source_code, profile_code, sep = "::")
}

addDiscData_profile_json <- function(profile, name, default = list()) {
  value <- addDiscData_profile_value(profile, name, default)
  jsonlite::toJSON(
    value,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null",
    na = "null"
  )
}

addDiscData_profile_column_specs <- function(parser_family) {
  if (identical(parser_family, "wide")) {
    return(list(
      station_code = c("Station/location column heading", "text"),
      sample_date = c("Sample date column heading", "text"),
      sample_time = c("Sample time column heading (optional)", "text"),
      lab_sample_id = c("Sample ID column heading (optional)", "text"),
      lab_report_no = c("Lab report column heading (optional)", "text"),
      group_header_row = c("Analyte group heading row (optional)", "integer"),
      units_row = c(
        "Unit row (optional; leave blank if units are absent)",
        "integer"
      ),
      first_result_column = c("First analyte column number (A = 1)", "integer"),
      last_result_column = c(
        "Last analyte column number (optional)",
        "integer"
      ),
      data_start_row = c("First sample row", "integer"),
      data_end_row = c(
        "Last sample row (optional; exclude summaries)",
        "integer"
      )
    ))
  }
  if (identical(parser_family, "transposed")) {
    return(list(
      lab_report_row = c("Lab report row", "integer"),
      lab_sample_row = c("Lab sample row", "integer"),
      station_code_row = c("Station/location code row", "integer"),
      sample_date_row = c("Sample date row", "integer"),
      sample_time_row = c("Sample time row", "integer"),
      comments_row = c("Comments row", "integer"),
      parameter_name_column = c("Parameter name column", "integer"),
      parameter_code_column = c("Parameter code column", "integer"),
      unit_column = c("Unit column", "integer"),
      first_sample_column = c("First sample column", "integer"),
      data_start_row = c("First analyte/result row", "integer")
    ))
  }
  specs <- list(
    station_code = c("Station/location code column", "text"),
    sample_date = c("Sample date column", "text"),
    sample_time = c("Sample time column", "text"),
    lab_sample_id = c("Lab sample ID column", "text"),
    lab_report_no = c("Lab report number column", "text"),
    parameter_name = c("Parameter/analyte name column", "text"),
    unit = c("Unit column", "text"),
    result = c("Result column", "text"),
    result_flag = c("Source result flag/code column", "text"),
    method_detection_limit = c("Method detection limit column", "text"),
    reporting_detection_limit = c("Reporting detection limit column", "text"),
    result_comment = c("Result comment column", "text"),
    analysis_datetime = c("Analysis datetime column", "text")
  )
  if (identical(parser_family, "long")) {
    specs <- append(
      specs,
      list(
        parameter_code = c("Parameter code column", "text"),
        source_sample_id = c("Source sample key column (optional)", "text"),
        sample_comment = c("Sample comment column (optional)", "text")
      ),
      after = 6L
    )
  }
  specs
}

addDiscData_profile_column_map <- function(input, parser_family) {
  specs <- addDiscData_profile_column_specs(parser_family)
  values <- lapply(names(specs), function(name) {
    value <- input[[paste0("new_profile_col_", name)]]
    if (identical(specs[[name]][[2]], "integer")) {
      return(addDiscData_int(value))
    }
    trimws(addDiscData_first(value, ""))
  })
  names(values) <- names(specs)
  if (parser_family %in% c("long", "transposed", "xlr", "wide")) {
    extra <- input$new_profile_match_columns
    if (length(extra)) values$match_columns <- unique(as.character(extra))
  }
  values[
    !vapply(
      values,
      function(x) {
        length(x) == 1L && (is.na(x) || identical(x, ""))
      },
      logical(1)
    )
  ]
}

# Only adapter files distributed with AquaLink are discovered. Each file
# returns its own descriptor, so new adapters do not require a central list.
addDiscData_preprocessor_directory <- system.file(
  "apps/aqualink/modules/admin/discreteData/preprocess",
  package = "YGwater"
)

addDiscData_preprocessors <- function() {
  if (!nzchar(addDiscData_preprocessor_directory)) {
    return(list())
  }
  files <- list.files(
    addDiscData_preprocessor_directory,
    pattern = "^[a-z][a-z0-9_]*[.]R$",
    full.names = TRUE
  )
  adapters <- lapply(files, function(file) {
    base::source(
      file,
      local = new.env(parent = baseenv()),
      encoding = "UTF-8"
    )$value
  })
  ids <- vapply(adapters, `[[`, character(1), "id")
  if (any(!nzchar(ids)) || anyDuplicated(ids)) {
    stop(
      "AquaLink preprocessor IDs must be nonempty and unique.",
      call. = FALSE
    )
  }
  stats::setNames(adapters, ids)
}

addDiscData_preprocessor <- function(id) {
  id <- addDiscData_first(id, "")
  if (!nzchar(id)) {
    return(NULL)
  }
  adapter <- addDiscData_preprocessors()[[id]]
  if (is.null(adapter)) {
    stop(
      "This AquaLink installation has no preprocessor named ",
      id,
      ".",
      call. = FALSE
    )
  }
  adapter
}

addDiscData_preprocessor_instructions <- function(adapter) {
  tagList(lapply(adapter$instructions, helpText))
}

addDiscData_parser_family <- function(profile) {
  validation_rules <- addDiscData_profile_value(
    profile,
    "validation_rules",
    list()
  )
  configured <- validation_rules$parser_family
  if (nzchar(addDiscData_first(validation_rules$preprocessor_id, ""))) {
    return("long")
  }
  if (
    length(configured) == 1L &&
      configured %in% c("long", "transposed", "xlr", "wide")
  ) {
    return(configured)
  }

  column_map <- addDiscData_profile_value(profile, "column_map", list())
  parser_type <- addDiscData_profile_value(profile, "parser_type", "long")
  if (
    identical(parser_type, "wide") ||
      any(
        c("first_sample_column", "parameter_code_column") %in% names(column_map)
      )
  ) {
    return("transposed")
  }
  if (
    all(
      c("parameter_name", "lab_sample_id", "result") %in% names(column_map)
    ) &&
      !("parameter_code" %in% names(column_map))
  ) {
    return("xlr")
  }
  if ("parameter_code" %in% names(column_map)) {
    return("long")
  }
  NA_character_
}

addDiscData_clean_colnames <- function(x) {
  names(x) <- trimws(names(x))
  names(x)
}

addDiscData_col <- function(x, col, default = NA_character_) {
  if (is.null(col) || !nzchar(col) || !(col %in% names(x))) {
    norm <- function(value) {
      tolower(gsub("[^a-z0-9]", "", as.character(value)))
    }
    hit <- which(norm(names(x)) == norm(col))
    if (!length(hit)) {
      return(rep(default, nrow(x)))
    }
    col <- names(x)[[hit[[1]]]]
  }
  x[[col]]
}

addDiscData_cell <- function(x, row, col, default = NA_character_) {
  row <- suppressWarnings(as.integer(row))
  col <- suppressWarnings(as.integer(col))
  if (
    length(row) != 1L ||
      length(col) != 1L ||
      is.na(row) ||
      is.na(col) ||
      row < 1L ||
      col < 1L ||
      row > nrow(x) ||
      col > ncol(x)
  ) {
    return(default)
  }
  value <- x[row, col][[1]]
  if (length(value) == 0 || is.na(value)) {
    return(default)
  }
  as.character(value)
}

addDiscData_present <- function(x) {
  !is.na(x) & nzchar(trimws(as.character(x)))
}

addDiscData_optional_text <- function(x) {
  value <- as.character(x)
  value[!addDiscData_present(value)] <- NA_character_
  value
}

addDiscData_optional_num <- function(x) {
  suppressWarnings(as.numeric(addDiscData_optional_text(x)))
}

addDiscData_share_choices <- function(con, relation) {
  groups <- tryCatch(
    DBI::dbGetQuery(
      con,
      "SELECT shareable.role_name
         FROM public.get_shareable_principals_for($1::regclass) AS shareable
         JOIN pg_catalog.pg_roles AS role_catalog
           ON role_catalog.rolname = shareable.role_name
        WHERE shareable.role_name <> 'public_reader'
          AND NOT role_catalog.rolcanlogin
          AND role_catalog.rolname <> 'public'
          AND role_catalog.rolname !~ '^pg_'
        ORDER BY shareable.role_name",
      params = list(relation)
    )$role_name,
    error = function(e) character()
  )
  groups <- unique(as.character(groups))
  groups <- groups[!is.na(groups) & nzchar(groups)]
  stats::setNames(
    c("public_reader", groups),
    c("All users", groups)
  )
}

addDiscData_share_selection <- function(selected, choices) {
  if (is.null(selected) || !length(selected)) {
    return("public_reader")
  }
  selected <- unique(as.character(selected))
  selected <- selected[!is.na(selected) & nzchar(selected)]
  if (!length(selected)) {
    return("public_reader")
  }
  invalid <- setdiff(selected, unname(choices))
  if (length(invalid)) {
    stop("Choose only an available access group.", call. = FALSE)
  }
  if ("public_reader" %in% selected && length(selected) > 1L) {
    stop(
      "Remove All users before selecting access groups.",
      call. = FALSE
    )
  }
  if ("public_reader" %in% selected) {
    return("public_reader")
  }
  selected
}

addDiscData_int <- function(x, default = NA_integer_) {
  if (length(x) == 0 || is.null(x) || !addDiscData_present(x)) {
    return(default)
  }
  out <- suppressWarnings(as.integer(x))
  if (length(out) == 0 || is.na(out)) {
    return(default)
  }
  out[[1]]
}

addDiscData_num <- function(x, default = NA_real_) {
  if (length(x) == 0 || is.null(x) || !addDiscData_present(x)) {
    return(default)
  }
  out <- suppressWarnings(as.numeric(x))
  if (length(out) == 0 || is.na(out)) {
    return(default)
  }
  out[[1]]
}

addDiscData_first <- function(x, default = NA_character_) {
  if (length(x) == 0 || is.null(x)) {
    return(default)
  }
  x[[1]]
}

addDiscData_as_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.Date(x, tz = "UTC"))
  }
  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }
  x <- trimws(as.character(x))
  # Remove only a complete clock suffix, then validate the remaining date.
  # This also accepts ISO timestamps without accepting arbitrary trailing text.
  x <- sub(
    "[T[:space:]]+[0-9]{1,2}:[0-9]{2}(:[0-9]{2}([.][0-9]+)?)?[[:space:]]*([AaPp][Mm])?([[:space:]]*(Z|[+-][0-9]{2}:?[0-9]{2}))?$",
    "",
    x
  )
  out <- as.Date(rep(NA_character_, length(x)))
  format_groups <- list(
    list("^\\d{4}-\\d{1,2}-\\d{1,2}$", c("%Y-%m-%d")),
    list("^\\d{4}/\\d{1,2}/\\d{1,2}$", c("%Y/%m/%d")),
    list("^\\d{4}-[A-Za-z]{3,9}-\\d{1,2}$", c("%Y-%b-%d", "%Y-%B-%d")),
    list("^\\d{4}/[A-Za-z]{3,9}/\\d{1,2}$", c("%Y/%b/%d", "%Y/%B/%d")),
    list("^\\d{1,2}-[A-Za-z]{3,9}-\\d{4}$", c("%d-%b-%Y", "%d-%B-%Y")),
    list("^\\d{1,2}/\\d{1,2}/\\d{4}$", c("%m/%d/%Y", "%d/%m/%Y"))
  )
  for (group in format_groups) {
    candidates <- is.na(out) & grepl(group[[1]], x)
    for (fmt in group[[2]]) {
      missing <- candidates & is.na(out)
      if (!any(missing)) {
        next
      }
      out[missing] <- suppressWarnings(as.Date(x[missing], format = fmt))
    }
  }
  serial <- is.na(out) & grepl("^\\d+(?:\\.\\d+)?$", x)
  serial_value <- suppressWarnings(as.numeric(x[serial]))
  plausible <- !is.na(serial_value) &
    serial_value >= 20000 &
    serial_value <= 100000
  if (any(plausible)) {
    serial_rows <- which(serial)[plausible]
    out[serial_rows] <- as.Date(serial_value[plausible], origin = "1899-12-30")
  }
  out
}

# Named parser zones keep their historical and daylight-saving rules. An
# explicit upload override is a fixed offset for the whole workbook.
addDiscData_workbook_timezone <- function(profile, choice = NULL) {
  if (length(choice) && !identical(choice, "parser")) {
    if (length(choice) != 1L || is.na(choice) ||
        !grepl("^UTC[+-][0-9]{2}:[0-5][0-9]$", choice) ||
        as.numeric(sub(":", "", substring(choice, 4L))) < -1200 ||
        as.numeric(sub(":", "", substring(choice, 4L))) > 1400) {
      stop("Choose a valid workbook UTC offset.", call. = FALSE)
    }
    return(choice)
  }
  rules <- addDiscData_profile_value(profile, "validation_rules", list())
  zone <- addDiscData_first(profile$timezone)
  # The first development seed used Whitehorse. Keep v1 UTC even before
  # that seed is refreshed, but respect deliberately configured offsets.
  if (identical(rules$preprocessor_id, "aquacache_standard") &&
      identical(profile$profile_code[[1]], "standard_v1") &&
      (!addDiscData_present(zone) || identical(zone, "America/Whitehorse"))) return("UTC")
  if (!addDiscData_present(zone)) return("America/Whitehorse")
  zone
}

addDiscData_datetime <- function(date, time = NA, tz = "America/Whitehorse") {
  parsed_date <- addDiscData_as_date(date)
  parsed <- as.POSIXct(
    rep(NA_real_, length(parsed_date)),
    origin = "1970-01-01",
    tz = "UTC"
  )
  date_present <- !is.na(parsed_date)
  if (!any(date_present)) {
    return(parsed)
  }

  embedded_time <- rep("00:00:00", length(parsed_date))
  if (inherits(date, "POSIXt")) {
    embedded_time <- format(date, "%H:%M:%S", tz = "UTC")
  } else if (is.numeric(date)) {
    seconds <- round((date %% 1) * 86400) %% 86400
    embedded_time <- sprintf(
      "%02d:%02d:%02d",
      seconds %/% 3600,
      (seconds %% 3600) %/% 60,
      seconds %% 60
    )
  } else {
    date_text <- trimws(as.character(date))
    date_serial <- suppressWarnings(as.numeric(date_text))
    is_excel_serial <- !is.na(date_serial) &
      date_serial >= 20000 &
      date_serial <= 100000
    if (any(is_excel_serial)) {
      seconds <- round((date_serial[is_excel_serial] %% 1) * 86400) %% 86400
      embedded_time[is_excel_serial] <- sprintf(
        "%02d:%02d:%02d",
        seconds %/% 3600,
        (seconds %% 3600) %/% 60,
        seconds %% 60
      )
    }
    has_embedded_datetime <- grepl(
      "[T[:space:]]+[0-9]{1,2}:[0-9]{2}",
      date_text
    ) &
      !is_excel_serial
    clock <- sub("^.*[T[:space:]]+([0-9]{1,2}:[0-9]{2}.*)$", "\\1", date_text)
    clock <- sub("[[:space:]]*(Z|[+-][0-9]{2}:?[0-9]{2})$", "", clock)
    embedded_time[has_embedded_datetime] <- trimws(clock[has_embedded_datetime])
  }

  if (is.null(time) || !length(time)) {
    time <- NA
  }
  time <- rep_len(time, length(parsed_date))
  missing_time <- !addDiscData_present(time)
  if (inherits(time, "POSIXt")) {
    time <- format(time, "%H:%M:%S", tz = "UTC")
  } else if (is.numeric(time)) {
    seconds <- round((time %% 1) * 86400) %% 86400
    time <- sprintf(
      "%02d:%02d:%02d",
      seconds %/% 3600,
      (seconds %% 3600) %/% 60,
      seconds %% 60
    )
  } else {
    time <- trimws(as.character(time))
  }
  time <- sub(
    "^([0-9]{1,2}:[0-9]{2}:[0-9]{2})[.][0-9]+$",
    "\\1",
    time
  )
  time[missing_time] <- embedded_time[missing_time]
  # Keep blank dates as NA instead of forming invalid "NA 00:00:00" strings.
  value <- rep(NA_character_, length(parsed_date))
  value[date_present] <- paste(
    format(parsed_date[date_present], "%Y-%m-%d"),
    time[date_present]
  )
  tz <- trimws(as.character(tz[[1]]))
  offset_match <- regexec("^UTC([+-])(\\d{2}):(\\d{2})$", tz)
  offset_parts <- regmatches(tz, offset_match)[[1]]
  offset_minutes <- NA_integer_
  parse_tz <- tz
  if (length(offset_parts) == 4L) {
    offset_sign <- if (identical(offset_parts[[2]], "-")) -1L else 1L
    offset_minutes <- offset_sign *
      (as.integer(offset_parts[[3]]) * 60L + as.integer(offset_parts[[4]]))
    parse_tz <- "UTC"
  }
  # Parse each clock format separately: a workbook may mix 12- and 24-hour
  # values. as.POSIXct(tryFormats=...) chooses a format for the entire vector.
  for (fmt in c(
    "%Y-%m-%d %I:%M:%OS %p",
    "%Y-%m-%d %I:%M %p",
    "%Y-%m-%d %H:%M:%OS",
    "%Y-%m-%d %H:%M"
  )) {
    missing <- date_present & is.na(parsed)
    if (!any(missing)) {
      break
    }
    parsed[missing] <- suppressWarnings(as.POSIXct(
      value[missing],
      tz = parse_tz,
      format = fmt
    ))
  }
  if (!is.na(offset_minutes)) {
    parsed <- parsed - offset_minutes * 60
  }
  # A timezone explicitly supplied in a source timestamp takes precedence
  # over the workbook's default timezone when no separate time is supplied.
  if (is.character(date)) {
    date_text <- trimws(date)
    zoned <- date_present &
      missing_time &
      grepl(
        "[T[:space:]]+[0-9]{1,2}:[0-9]{2}.*(Z|[+-][0-9]{2}:?[0-9]{2})$",
        date_text
      )
    if (any(zoned)) {
      zone <- sub("^.*(Z|[+-][0-9]{2}:?[0-9]{2})$", "\\1", date_text[zoned])
      zone <- sub("Z", "+0000", zone, fixed = TRUE)
      zone <- sub(":", "", zone, fixed = TRUE)
      text <- paste0(value[zoned], zone)
      values <- rep(as.POSIXct(NA, tz = "UTC"), length(text))
      for (fmt in c(
        "%Y-%m-%d %I:%M:%OS %p%z",
        "%Y-%m-%d %I:%M %p%z",
        "%Y-%m-%d %H:%M:%OS%z",
        "%Y-%m-%d %H:%M%z"
      )) {
        missing <- is.na(values)
        if (!any(missing)) {
          break
        }
        values[missing] <- suppressWarnings(as.POSIXct(
          text[missing],
          format = fmt,
          tz = "UTC"
        ))
      }
      parsed[zoned] <- values
    }
  }
  attr(parsed, "tzone") <- "UTC"
  parsed
}

addDiscData_negative_mdl_normalize <- function(value) {
  value <- tolower(trimws(as.character(value)))
  value[is.na(value)] <- ""
  value
}

addDiscData_negative_mdl_key <- function(parameter_code, unit) {
  paste(
    addDiscData_negative_mdl_normalize(parameter_code),
    addDiscData_negative_mdl_normalize(unit),
    sep = "\r"
  )
}

addDiscData_negative_mdl_parameter_rules <- c(
  "pH" = "rule:ph",
  "Temperature (units other than Kelvin)" = "rule:temperature",
  "ORP" = "rule:orp",
  "Redox" = "rule:redox",
  "Eh" = "rule:eh",
  "pE" = "rule:p\\s*e",
  "Oxidation-reduction" = "rule:oxidation[ -]?reduction",
  "Potential" = "rule:potential",
  "Voltage" = "rule:voltage",
  "Depth" = "rule:depth",
  "Head" = "rule:head",
  "Water level" = "rule:water\\s*level",
  "Stage" = "rule:stage",
  "Gauge or gage" = "rule:gauge|gage",
  "Pressure" = "rule:pressure",
  "Velocity" = "rule:velocity",
  "Delta" = "rule:delta",
  "Isotope delta (δ or Δ)" = "rule:isotope_delta",
  "Difference" = "rule:difference",
  "Change" = "rule:change",
  "Gradient" = "rule:gradient",
  "Slope" = "rule:slope",
  "Residual" = "rule:residual",
  "Deviation" = "rule:deviation",
  "Anomaly" = "rule:anomaly",
  "Flux" = "rule:flux"
)

addDiscData_negative_mdl_unit_rules <- c(
  "Millivolts (mV or millivolt)" = "rule:millivolt"
)

addDiscData_negative_mdl_defaults <- function() {
  list(
    parameters = sort(unname(addDiscData_negative_mdl_parameter_rules)),
    units = unname(addDiscData_negative_mdl_unit_rules),
    pairs = character()
  )
}

addDiscData_negative_mdl_excluded <- function(
  parameter_code,
  parameter_name,
  unit,
  exclusions = addDiscData_negative_mdl_defaults()
) {
  code <- addDiscData_negative_mdl_normalize(parameter_code)
  name <- addDiscData_negative_mdl_normalize(parameter_name)
  unit_text <- addDiscData_negative_mdl_normalize(unit)
  label <- paste(code, name)
  label_words <- gsub("[^a-z0-9]+", " ", label, perl = TRUE)
  rules <- intersect(
    exclusions$parameters,
    addDiscData_negative_mdl_parameter_rules
  )
  word_rules <- setdiff(rules, c("rule:temperature", "rule:isotope_delta"))
  parameters <- substring(
    exclusions$parameters[startsWith(exclusions$parameters, "value:")],
    7L
  )
  units <- substring(
    exclusions$units[startsWith(exclusions$units, "value:")],
    7L
  )
  excluded <- code %in% parameters | name %in% parameters | unit_text %in% units
  if (length(word_rules)) {
    pattern <- paste0(
      "\\b(?:",
      paste(substring(word_rules, 6L), collapse = "|"),
      ")\\b"
    )
    excluded <- excluded | grepl(pattern, label_words, perl = TRUE)
  }
  if ("rule:temperature" %in% rules) {
    # The reported unit determines whether the temperature is in Kelvin.
    excluded <- excluded |
      (grepl("\\b(?:temp|temperature)\\b", label_words, perl = TRUE) &
        !grepl("\\b(?:k|kelvin)\\b", unit_text, perl = TRUE))
  }
  if ("rule:isotope_delta" %in% rules) {
    excluded <- excluded |
      grepl("(*UTF)(^|[^[:alnum:]])[\\x{03B4}\\x{0394}]", label, perl = TRUE)
  }
  if ("rule:millivolt" %in% exclusions$units) {
    excluded <- excluded |
      grepl("\\b(?:mv|millivolt)\\b", unit_text, perl = TRUE)
  }
  if (length(exclusions$pairs)) {
    excluded <- excluded |
      paste(code, unit_text, sep = "\r") %in% exclusions$pairs
  }
  excluded
}

addDiscData_negative_mdl_choices <- function(rows) {
  if (!nrow(rows)) {
    return(data.frame(
      choice_id = character(),
      key = character(),
      parameter_code = character(),
      parameter_name = character(),
      unit = character(),
      label = character(),
      stringsAsFactors = FALSE
    ))
  }
  fields <- c("source_parameter_code", "source_parameter_name", "source_unit")
  values <- lapply(fields, function(field) {
    value <- as.character(rows[[field]])
    value[is.na(value)] <- ""
    trimws(value)
  })
  out <- unique(data.frame(
    parameter_code = values[[1]],
    parameter_name = values[[2]],
    unit = values[[3]],
    stringsAsFactors = FALSE
  ))
  out$key <- addDiscData_negative_mdl_key(out$parameter_code, out$unit)
  out <- out[!duplicated(out$key), , drop = FALSE]
  out <- out[
    order(tolower(out$parameter_code), tolower(out$unit)),
    ,
    drop = FALSE
  ]
  out$choice_id <- as.character(seq_len(nrow(out)))
  source_label <- ifelse(
    nzchar(out$parameter_name) & out$parameter_name != out$parameter_code,
    paste0(out$parameter_code, " (", out$parameter_name, ")"),
    out$parameter_code
  )
  out$label <- paste0(
    source_label,
    ifelse(nzchar(out$unit), paste0(" [", out$unit, "]"), "")
  )
  out
}

addDiscData_parse_result <- function(
  x,
  negative_values_are_mdl = FALSE,
  negative_mdl_excluded = NULL
) {
  raw <- trimws(as.character(x))
  condition <- rep(NA_integer_, length(raw))
  condition_value <- rep(NA_real_, length(raw))
  result <- suppressWarnings(as.numeric(raw))

  negative_values_are_mdl <- isTRUE(negative_values_are_mdl)
  negative_mdl <- rep(negative_values_are_mdl, length(result)) &
    !is.na(result) &
    result < 0
  if (!is.null(negative_mdl_excluded)) {
    excluded <- as.logical(negative_mdl_excluded)
    if (length(excluded) != length(result)) {
      stop(
        "Negative-MDL exclusions must match the parsed result rows.",
        call. = FALSE
      )
    }
    excluded[is.na(excluded)] <- FALSE
    negative_mdl <- negative_mdl & !excluded
  }
  below <- grepl("^<", raw) | negative_mdl
  above <- grepl("^>", raw)
  qualified <- below | above
  numeric_part <- suppressWarnings(as.numeric(gsub("[^0-9eE+.-]", "", raw)))
  condition[below] <- 1L
  condition[above] <- 2L
  condition_value[qualified] <- numeric_part[qualified]
  condition_value[negative_mdl] <- abs(result[negative_mdl])
  result[qualified] <- NA_real_

  data.frame(
    result = result,
    result_condition_id = condition,
    result_condition_value = condition_value
  )
}

addDiscData_map_result_text <- function(x, profile) {
  validation_rules <- addDiscData_profile_value(
    profile,
    "validation_rules",
    list()
  )
  values <- validation_rules$result_text_values
  if (is.null(values) || !length(values)) {
    return(as.character(x))
  }

  labels <- names(values)
  numeric_values <- suppressWarnings(as.numeric(unlist(
    values,
    use.names = FALSE
  )))
  if (
    is.null(labels) ||
      length(labels) != length(numeric_values) ||
      anyNA(labels) ||
      any(!nzchar(trimws(labels))) ||
      anyDuplicated(tolower(trimws(labels))) ||
      any(!is.finite(numeric_values))
  ) {
    stop(
      "Text result values must have unique labels and finite numeric values.",
      call. = FALSE
    )
  }

  raw <- as.character(x)
  key <- tolower(trimws(raw))
  hit <- match(key, tolower(trimws(labels)))
  mapped <- !is.na(hit)
  raw[mapped] <- as.character(numeric_values[hit[mapped]])
  raw
}

addDiscData_defaults <- function(profile) {
  defaults <- profile$defaults[[1]]
  if (is.null(defaults) || !length(defaults)) {
    defaults <- list()
  }
  # Missing profile metadata stays unset until supplied by the workbook or
  # explicitly completed during preview review. Never assume catalogue IDs.
  list(
    media_id = addDiscData_int(defaults$media_id),
    collection_method_id = addDiscData_int(defaults$collection_method_id),
    sample_type_id = addDiscData_int(defaults$sample_type_id),
    owner = addDiscData_int(defaults$owner),
    contributor = addDiscData_int(defaults$contributor),
    result_type_id = addDiscData_int(defaults$result_type_id),
    protocol_method_id = addDiscData_int(defaults$protocol_method_id),
    matrix_state_id = addDiscData_int(defaults$matrix_state_id),
    result_value_type_id = addDiscData_int(defaults$result_value_type_id),
    reporting_basis_id = addDiscData_int(defaults$reporting_basis_id),
    result_speciation_id = addDiscData_int(defaults$result_speciation_id),
    result_target_id = addDiscData_int(defaults$result_target_id),
    endpoint_mode = addDiscData_first(defaults$endpoint_mode, NA_character_),
    endpoint_ph = addDiscData_num(defaults$endpoint_ph),
    analysis_conditions = AquaCache::normalizeAnalysisConditions(
      defaults$analysis_conditions
    ),
    lab_id = addDiscData_int(defaults$lab_id),
    grade_type_id = addDiscData_int(defaults$grade_type_id),
    approval_type_id = addDiscData_int(defaults$approval_type_id),
    sample_no_source_update = isTRUE(defaults$sample_no_source_update),
    result_no_source_update = isTRUE(defaults$result_no_source_update)
  )
}

addDiscData_common_rows <- function(
  source_code,
  profile,
  source_location_name,
  sample_date,
  sample_time,
  source_sample_id,
  source_parameter_code,
  source_parameter_name,
  source_unit,
  result_raw,
  result_flag = NA_character_,
  result_flag_column = NA_character_,
  method_detection_limit = NA_real_,
  reporting_detection_limit = NA_real_,
  lab_report_no = NA_character_,
  note = NA_character_,
  analysis_datetime = NA,
  source_row_number = NA_integer_,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults()
) {
  source_location_name <- addDiscData_optional_text(source_location_name)
  source_sample_id <- addDiscData_optional_text(source_sample_id)
  source_parameter_code <- addDiscData_optional_text(source_parameter_code)
  source_parameter_name <- addDiscData_optional_text(source_parameter_name)
  source_unit <- addDiscData_optional_text(source_unit)
  result_flag <- addDiscData_optional_text(result_flag)
  result_flag_column <- addDiscData_optional_text(result_flag_column)
  method_detection_limit <- addDiscData_optional_num(method_detection_limit)
  reporting_detection_limit <- addDiscData_optional_num(
    reporting_detection_limit
  )
  lab_report_no <- addDiscData_optional_text(lab_report_no)
  note <- addDiscData_optional_text(note)

  defaults <- addDiscData_defaults(profile)
  tz <- profile$timezone[[1]]
  if (!addDiscData_present(tz)) {
    tz <- "America/Whitehorse"
  }
  source_result_text <- as.character(result_raw)
  # Uploads convert retained values once, after the source exclusion step.
  # Direct layout-parser calls retain their existing conversion behavior.
  parsed_result <- if (isTRUE(attr(profile, "defer_result_text"))) {
    data.frame(
      result = rep(NA_real_, length(result_raw)),
      result_condition_id = rep(NA_integer_, length(result_raw)),
      result_condition_value = rep(NA_real_, length(result_raw))
    )
  } else {
    mdl_excluded <- if (isTRUE(negative_values_are_mdl)) {
      addDiscData_negative_mdl_excluded(
        source_parameter_code,
        source_parameter_name,
        source_unit,
        negative_mdl_exclusions
      )
    }
    addDiscData_parse_result(
      addDiscData_map_result_text(result_raw, profile),
      negative_values_are_mdl = negative_values_are_mdl,
      negative_mdl_excluded = mdl_excluded
    )
  }
  datetime <- addDiscData_datetime(sample_date, sample_time, tz = tz)
  analysis_datetime <- addDiscData_datetime(analysis_datetime, NA, tz = tz)
  sample_key <- ifelse(
    addDiscData_present(source_sample_id),
    as.character(source_sample_id),
    paste(source_location_name, format(datetime, "%Y-%m-%d %H:%M:%S"))
  )

  out <- data.frame(
    sample_key = sample_key,
    source_location_name = as.character(source_location_name),
    location_mapping_status = "unmapped",
    location_mapping_candidates = "",
    location_id = NA_integer_,
    sub_location_id = NA_integer_,
    datetime = datetime,
    media_id = defaults$media_id,
    collection_method_id = defaults$collection_method_id,
    sample_type_id = defaults$sample_type_id,
    sample_group_id = NA_integer_,
    target_datetime = as.POSIXct(NA),
    depth_height_m = NA_real_,
    sample_volume_ml = NA_real_,
    purge_volume_l = NA_real_,
    purge_time_min = NA_real_,
    flow_rate_l_min = NA_real_,
    wave_height_m = NA_real_,
    sample_grade_type_id = NA_integer_,
    sample_approval_type_id = NA_integer_,
    sample_qualifier = NA_integer_,
    commissioning_org_id = NA_integer_,
    sampling_org_id = NA_integer_,
    sample_note = NA_character_,
    owner = defaults$owner,
    contributor = defaults$contributor,
    sample_no_source_update = defaults$sample_no_source_update,
    result_no_source_update = defaults$result_no_source_update,
    source_sample_id = sample_key,
    lab_report_no = as.character(lab_report_no),
    lab_sample_no = as.character(source_sample_id),
    source_parameter_code = as.character(source_parameter_code),
    source_parameter_name = as.character(source_parameter_name),
    source_unit = as.character(source_unit),
    parameter_id = NA_integer_,
    result_type_id = defaults$result_type_id,
    protocol_method_id = defaults$protocol_method_id,
    matrix_state_id = defaults$matrix_state_id,
    sample_fraction_id = NA_integer_,
    result_value_type_id = defaults$result_value_type_id,
    reporting_basis_id = defaults$reporting_basis_id,
    result_speciation_id = defaults$result_speciation_id,
    result_target_id = defaults$result_target_id,
    endpoint_mode = defaults$endpoint_mode,
    endpoint_ph = defaults$endpoint_ph,
    analysis_conditions = defaults$analysis_conditions,
    source_result_text = source_result_text,
    source_result = parsed_result$result,
    source_result_condition_id = parsed_result$result_condition_id,
    source_result_condition_value = parsed_result$result_condition_value,
    source_result_flag = as.character(result_flag),
    source_result_flag_column = as.character(result_flag_column),
    source_method_detection_limit = method_detection_limit,
    source_reporting_detection_limit = reporting_detection_limit,
    result = parsed_result$result,
    result_condition_id = parsed_result$result_condition_id,
    result_condition_value = parsed_result$result_condition_value,
    result_flag_action = NA_character_,
    conversion = 1,
    result_offset = 0,
    lab_id = defaults$lab_id,
    grade_type_id = defaults$grade_type_id,
    approval_type_id = defaults$approval_type_id,
    analysis_datetime = analysis_datetime,
    source_note = as.character(note),
    note = as.character(note),
    mapping_status = "unmapped",
    stringsAsFactors = FALSE
  )
  out$source_code <- source_code
  out$source_sample_type <- rep(NA_character_, nrow(out))
  out$existing_sample_id <- rep(NA_integer_, nrow(out))
  out$existing_sample_version <- rep(NA_character_, nrow(out))
  out$source_row_number <- source_row_number
  out$preview_removed_result_key <- rep(NA_character_, nrow(out))
  out$source_matching_values <- rep("{}", nrow(out))
  out$parameter_mapping_id <- rep(NA_integer_, nrow(out))
  out
}

# Preserve only source columns explicitly chosen as discriminators. Serialize
# distinct tuples once; repeated sample/results rows share the same string.
# The source. namespace prevents collisions with destination chemistry fields.
addDiscData_source_matching_values <- function(source, columns) {
  columns <- as.character(unlist(columns, use.names = FALSE))
  if (!length(columns)) {
    return(rep("{}", nrow(source)))
  }
  missing <- setdiff(columns, names(source))
  if (length(missing)) {
    stop(
      "Matching columns are missing from the worksheet: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  if (anyDuplicated(names(source)[names(source) %in% columns])) {
    stop(
      "Matching column headings must be unique in the worksheet.",
      call. = FALSE
    )
  }
  values <- data.table::as.data.table(lapply(source[columns], function(x) {
    value <- as.character(x)
    value[is.na(value)] <- ""
    value
  }))
  unique_values <- unique(values)
  fields <- stats::setNames(as.list(unique_values), paste0("source.", columns))
  unique_values$matching_json <- vapply(
    seq_len(nrow(unique_values)),
    function(i) {
      tuple <- lapply(fields, `[[`, i)
      as.character(jsonlite::toJSON(tuple, auto_unbox = TRUE))
    },
    character(1)
  )
  values[unique_values, on = columns, matching_json := i.matching_json]
  values$matching_json
}

addDiscData_source_conditions_label <- function(value) {
  if (!length(value) || !addDiscData_present(value)) {
    return("")
  }
  fields <- jsonlite::fromJSON(value, simplifyVector = FALSE)
  if (!length(fields)) {
    return("")
  }
  labels <- vapply(
    fields,
    function(field) {
      if (addDiscData_present(field)) as.character(field) else "(blank)"
    },
    character(1)
  )
  paste(
    paste0(sub("^source\\.", "", names(fields)), " = ", labels),
    collapse = ", "
  )
}

addDiscData_excel_sheet <- function(path, profile) {
  sheets <- readxl::excel_sheets(path)
  strategy <- addDiscData_profile_value(
    profile,
    "sheet_strategy",
    "name_or_first"
  )
  sheet_name <- addDiscData_profile_value(profile, "sheet_name", "")
  sheet_index <- addDiscData_profile_value(profile, "sheet_index")

  if (
    strategy %in%
      c("name", "name_or_first") &&
      addDiscData_present(sheet_name) &&
      sheet_name %in% sheets
  ) {
    return(sheet_name)
  }
  if (identical(strategy, "name")) {
    stop(
      "Import profile worksheet '",
      sheet_name,
      "' was not found in the workbook. Available worksheets: ",
      paste(sheets, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (identical(strategy, "index")) {
    sheet_index <- addDiscData_int(sheet_index)
    if (
      is.na(sheet_index) || sheet_index < 1L || sheet_index > length(sheets)
    ) {
      stop(
        "Import profile worksheet index is outside the workbook.",
        call. = FALSE
      )
    }
    return(sheet_index)
  }
  if (strategy %in% c("first", "name_or_first")) {
    return(1L)
  }
  stop(
    "The add discrete data module does not support sheet_strategy '",
    strategy,
    "'.",
    call. = FALSE
  )
}

addDiscData_parse_als_eqwin <- function(
  path,
  profile,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults()
) {
  sheet <- addDiscData_excel_sheet(path, profile)
  header_row <- addDiscData_int(
    addDiscData_profile_value(profile, "header_row", 1L),
    1L
  )
  if (is.na(header_row) || header_row < 1L) {
    stop("The column header row must be 1 or greater.", call. = FALSE)
  }
  x <- readxl::read_excel(
    path,
    sheet = sheet,
    col_names = TRUE,
    skip = header_row - 1L,
    .name_repair = "minimal"
  ) |>
    as.data.frame(check.names = FALSE)
  addDiscData_clean_colnames(x)
  addDiscData_parse_long_rows(
    x,
    profile,
    seq_len(nrow(x)) + header_row,
    negative_values_are_mdl,
    negative_mdl_exclusions
  )
}

addDiscData_parse_long_rows <- function(
  x,
  profile,
  source_row_number,
  negative_values_are_mdl,
  negative_mdl_exclusions
) {
  if (!nrow(x)) {
    return(addDiscData_empty_table())
  }
  x <- as.data.frame(x, check.names = FALSE)
  cmap <- profile$column_map[[1]]
  result_raw <- addDiscData_col(x, cmap$result)
  out <- addDiscData_common_rows(
    source_code = profile$source_code[[1]],
    profile = profile,
    source_location_name = addDiscData_col(x, cmap$station_code),
    sample_date = addDiscData_col(x, cmap$sample_date),
    sample_time = addDiscData_col(x, cmap$sample_time),
    source_sample_id = addDiscData_col(
      x,
      addDiscData_first(cmap$source_sample_id, cmap$lab_sample_id)
    ),
    lab_report_no = addDiscData_col(x, cmap$lab_report_no),
    source_parameter_code = addDiscData_col(x, cmap$parameter_code),
    source_parameter_name = addDiscData_col(x, cmap$parameter_name),
    source_unit = addDiscData_col(x, cmap$unit),
    result_raw = result_raw,
    result_flag = addDiscData_col(x, cmap$result_flag),
    result_flag_column = addDiscData_first(
      cmap$result_flag,
      NA_character_
    ),
    method_detection_limit = addDiscData_col(
      x,
      addDiscData_first(cmap$method_detection_limit, cmap$lab_mdl)
    ),
    reporting_detection_limit = addDiscData_col(
      x,
      addDiscData_first(cmap$reporting_detection_limit, cmap$lab_rdl)
    ),
    note = addDiscData_col(x, cmap$result_comment),
    analysis_datetime = addDiscData_col(x, cmap$analysis_datetime),
    source_row_number = source_row_number,
    negative_values_are_mdl = negative_values_are_mdl,
    negative_mdl_exclusions = negative_mdl_exclusions
  )
  out$lab_sample_no <- addDiscData_optional_text(addDiscData_col(
    x,
    cmap$lab_sample_id
  ))
  out$sample_note <- addDiscData_optional_text(addDiscData_col(
    x,
    cmap$sample_comment
  ))
  out$source_matching_values <- addDiscData_source_matching_values(
    x,
    cmap$match_columns
  )
  out[
    addDiscData_present(out$source_parameter_code) &
      addDiscData_present(result_raw),
    ,
    drop = FALSE
  ]
}

addDiscData_parse_als_samples <- function(
  path,
  profile,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults()
) {
  cmap <- profile$column_map[[1]]
  sheet <- addDiscData_excel_sheet(path, profile)
  x <- readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    .name_repair = "minimal"
  ) |>
    as.data.frame(check.names = FALSE)

  find_row <- function(label, fallback) {
    label <- tolower(label)
    search_cols <- seq_len(min(5L, ncol(x)))
    hit <- which(vapply(
      seq_len(nrow(x)),
      function(i) {
        any(tolower(trimws(as.character(unlist(x[i, search_cols])))) == label)
      },
      logical(1)
    ))
    if (length(hit)) {
      return(hit[[1]])
    }
    addDiscData_int(fallback)
  }
  find_col <- function(row, label, fallback) {
    label <- tolower(label)
    values <- tolower(trimws(as.character(unlist(x[row, ]))))
    hit <- which(values == label)
    if (length(hit)) {
      return(hit[[1]])
    }
    addDiscData_int(fallback)
  }

  header_row <- find_row(
    "Parameter Code",
    addDiscData_int(cmap$data_start_row, 16L) - 1L
  )
  first_sample_col <- addDiscData_int(cmap$first_sample_column, 4L)
  data_start_row <- header_row + 1L
  parameter_name_col <- find_col(
    header_row,
    "Parameter Name",
    cmap$parameter_name_column
  )
  parameter_code_col <- find_col(
    header_row,
    "Parameter Code",
    cmap$parameter_code_column
  )
  unit_col <- find_col(header_row, "Units", cmap$unit_column)
  lab_sample_row <- find_row("Lab Sample #", cmap$lab_sample_row)
  lab_report_row <- find_row("Lab Report #", cmap$lab_report_row)
  station_code_row <- find_row("Station Code", cmap$station_code_row)
  sample_date_row <- find_row("Sample Date", cmap$sample_date_row)
  sample_time_row <- find_row("Sample Time", cmap$sample_time_row)
  comments_row <- find_row("Comments", cmap$comments_row)
  match_columns <- unique(as.character(unlist(
    cmap$match_columns,
    use.names = FALSE
  )))
  match_header <- trimws(as.character(unlist(
    x[header_row, ],
    use.names = FALSE
  )))
  match_column_indexes <- match(match_columns, match_header)
  if (anyNA(match_column_indexes)) {
    stop(
      "The configured transposed matching fields are missing from the analyte header row.",
      call. = FALSE
    )
  }

  rows <- list()
  matching_rows <- list()
  sample_cols <- first_sample_col:ncol(x)
  for (col in sample_cols) {
    source_sample_id <- addDiscData_cell(x, lab_sample_row, col)
    if (!addDiscData_present(source_sample_id)) {
      next
    }
    station <- addDiscData_cell(x, station_code_row, col)
    sample_date <- addDiscData_cell(x, sample_date_row, col)
    sample_time <- addDiscData_cell(x, sample_time_row, col)
    sample_note <- addDiscData_cell(x, comments_row, col)
    lab_report_no <- addDiscData_cell(x, lab_report_row, col)

    for (row in data_start_row:nrow(x)) {
      result_raw <- addDiscData_cell(x, row, col)
      parameter_code <- addDiscData_cell(x, row, parameter_code_col)
      if (
        !addDiscData_present(result_raw) || !addDiscData_present(parameter_code)
      ) {
        next
      }
      rows[[length(rows) + 1L]] <- addDiscData_common_rows(
        source_code = profile$source_code[[1]],
        profile = profile,
        source_location_name = station,
        sample_date = sample_date,
        sample_time = sample_time,
        source_sample_id = source_sample_id,
        lab_report_no = lab_report_no,
        source_parameter_code = parameter_code,
        source_parameter_name = addDiscData_cell(x, row, parameter_name_col),
        source_unit = addDiscData_cell(x, row, unit_col),
        result_raw = result_raw,
        note = sample_note,
        analysis_datetime = NA,
        source_row_number = row,
        negative_values_are_mdl = negative_values_are_mdl,
        negative_mdl_exclusions = negative_mdl_exclusions
      )
      if (length(match_column_indexes)) {
        matching_row <- lapply(match_column_indexes, function(match_col) {
          addDiscData_cell(x, row, match_col)
        })
        names(matching_row) <- match_columns
        matching_rows[[length(matching_rows) + 1L]] <- matching_row
      }
    }
  }

  if (!length(rows)) {
    return(addDiscData_empty_table())
  }
  out <- data.table::rbindlist(rows, fill = TRUE) |>
    as.data.frame()
  if (length(match_column_indexes)) {
    matching <- data.table::rbindlist(matching_rows, fill = TRUE) |>
      as.data.frame(check.names = FALSE)
    out$source_matching_values <- addDiscData_source_matching_values(
      matching,
      match_columns
    )
  }
  out
}

addDiscData_parse_als_xlr <- function(
  path,
  profile,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults()
) {
  cmap <- profile$column_map[[1]]
  sheet <- addDiscData_excel_sheet(path, profile)
  raw <- readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    .name_repair = "minimal"
  ) |>
    as.data.frame(check.names = FALSE)
  header_row <- which(
    trimws(as.character(raw[[1]])) == "Analyte" &
      trimws(as.character(raw[[2]])) == "ALS Sample ID"
  )[1]
  if (is.na(header_row)) {
    stop("Could not find the Detailed Report header row.", call. = FALSE)
  }
  x <- raw[(header_row + 1L):nrow(raw), , drop = FALSE]
  names(x) <- as.character(unlist(raw[header_row, ], use.names = FALSE))
  addDiscData_clean_colnames(x)
  x$.source_row_number <- seq.int(header_row + 1L, nrow(raw))
  x <- x[
    addDiscData_present(addDiscData_col(x, cmap$lab_sample_id)),
    ,
    drop = FALSE
  ]
  x <- x[addDiscData_present(addDiscData_col(x, cmap$result)), , drop = FALSE]
  analyte <- addDiscData_col(x, cmap$parameter_name)
  x <- x[
    !grepl("\\(Matrix:", analyte),
    ,
    drop = FALSE
  ]

  out <- addDiscData_common_rows(
    source_code = profile$source_code[[1]],
    profile = profile,
    source_location_name = addDiscData_col(x, cmap$station_code),
    sample_date = addDiscData_col(x, cmap$sample_date),
    sample_time = addDiscData_col(x, cmap$sample_time),
    source_sample_id = addDiscData_col(x, cmap$lab_sample_id),
    source_parameter_code = addDiscData_col(x, cmap$parameter_name),
    source_parameter_name = addDiscData_col(x, cmap$parameter_name),
    source_unit = addDiscData_col(x, cmap$unit),
    result_raw = addDiscData_col(x, cmap$result),
    result_flag = addDiscData_col(x, cmap$result_flag),
    result_flag_column = addDiscData_first(
      cmap$result_flag,
      NA_character_
    ),
    method_detection_limit = addDiscData_col(
      x,
      addDiscData_first(cmap$method_detection_limit, cmap$lab_mdl)
    ),
    reporting_detection_limit = addDiscData_col(
      x,
      addDiscData_first(cmap$reporting_detection_limit, cmap$lab_rdl)
    ),
    note = addDiscData_col(x, cmap$result_comment),
    analysis_datetime = addDiscData_col(x, cmap$analysis_datetime),
    source_row_number = x$.source_row_number,
    negative_values_are_mdl = negative_values_are_mdl,
    negative_mdl_exclusions = negative_mdl_exclusions
  )
  out$source_matching_values <- addDiscData_source_matching_values(
    x,
    cmap$match_columns
  )
  out[addDiscData_present(out$source_parameter_code), , drop = FALSE]
}

# Recover the laboratory and method text from the four source tabs in the
# University of Saskatchewan workbook. The combined result sheet is still the
# input for values; this keeps its source-sheet method, instrument and note
# details with each result in AquaCache's free-text result note.
addDiscData_usask_metadata_notes <- function(
  path,
  parameter_code,
  selected_sheet
) {
  if (!identical(selected_sheet, "together")) {
    return(rep(NA_character_, length(parameter_code)))
  }
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) {
    character()
  })
  required <- c(
    "Lab Measurements",
    "ICP-MS (total)",
    "ICP-MS (dissolved)"
  )
  ic_sheet <- intersect(c("IC (dissolved)", "IC (dissovled)"), sheets)
  if (!all(required %in% sheets) || !length(ic_sheet)) {
    return(rep(NA_character_, length(parameter_code)))
  }
  ic_sheet <- ic_sheet[[1]]
  required <- c(required, ic_sheet)
  read_metadata <- function(sheet) {
    as.data.frame(
      readxl::read_excel(
        path,
        sheet = sheet,
        range = readxl::cell_limits(c(1, 1), c(20, 40)),
        col_names = FALSE,
        col_types = "text",
        .name_repair = "minimal"
      ),
      check.names = FALSE
    )
  }
  raw <- lapply(required, read_metadata)
  names(raw) <- required
  section <- function(sheet, label, stop_labels) {
    x <- raw[[sheet]]
    first <- tolower(trimws(as.character(x[[1]])))
    first[is.na(first)] <- ""
    start <- which(first == tolower(label))
    if (!length(start)) {
      return(character())
    }
    values <- character()
    for (row in seq.int(start[[1]], nrow(x))) {
      if (row > start[[1]] && first[[row]] %in% tolower(stop_labels)) {
        break
      }
      cells <- trimws(as.character(unlist(x[row, ], use.names = FALSE)))
      cells[is.na(cells)] <- ""
      if (any(tolower(cells) %in% c("sample", "instrument setup"))) {
        break
      }
      cells <- cells[nzchar(cells)]
      cells <- cells[tolower(cells) != tolower(label)]
      values <- c(values, cells)
    }
    unique(values)
  }
  setup_mode <- function(sheet, element) {
    x <- raw[[sheet]]
    grid <- lapply(x, function(column) trimws(as.character(column)))
    isotope_row <- which(vapply(
      seq_len(nrow(x)),
      function(row) {
        any(vapply(
          grid,
          function(column) {
            length(column) >= row &&
              identical(tolower(column[[row]]), "isotope")
          },
          logical(1)
        ))
      },
      logical(1)
    ))
    if (!length(isotope_row) || isotope_row[[1]] >= nrow(x)) {
      return("")
    }
    row <- isotope_row[[1]]
    isotope <- trimws(as.character(unlist(x[row, ], use.names = FALSE)))
    mode <- trimws(as.character(unlist(x[row + 1L, ], use.names = FALSE)))
    isotope[is.na(isotope)] <- ""
    mode[is.na(mode)] <- ""
    isotope_index <- which(grepl(
      paste0("[0-9]*", element, "$"),
      isotope,
      ignore.case = TRUE
    ))
    mode_index <- which(tolower(mode) == "mode")
    if (!length(isotope_index) || !length(mode_index)) {
      return("")
    }
    index <- isotope_index[[1]]
    if (index > length(mode) || index <= mode_index[[1]]) {
      return("")
    }
    mode[[index]]
  }
  common_note <- function(sheet) {
    laboratory <- section(
      sheet,
      "Laboratory:",
      c("Instrument:", "Methods:", "Submission:", "Notes:")
    )
    submission <- section(
      sheet,
      "Submission:",
      c("Notes:", "Instrument:", "Methods:")
    )
    notes <- section(sheet, "Notes:", character())
    collapse_values <- function(values) {
      values <- trimws(sub("[;[:space:]]+$", "", values))
      paste(values, collapse = "; ")
    }
    c(
      if (length(laboratory)) {
        paste("Laboratory:", collapse_values(laboratory))
      },
      if (length(submission)) {
        paste("Submission:", collapse_values(submission))
      },
      if (length(notes)) {
        paste("Laboratory notes:", collapse_values(notes))
      }
    )
  }
  metadata <- lapply(required, function(sheet) {
    list(
      instrument = section(
        sheet,
        "Instrument:",
        c("Methods:", "Submission:", "Notes:")
      ),
      methods = section(sheet, "Methods:", c("Submission:", "Notes:")),
      common = common_note(sheet)
    )
  })
  names(metadata) <- required
  method_for <- function(sheet, code) {
    methods <- metadata[[sheet]]$methods
    if (!length(methods)) {
      return(character())
    }
    if (identical(sheet, "Lab Measurements")) {
      method_code <- sub("\\s+-\\s+.*$", "", methods)
      hit <- which(tolower(method_code) == tolower(code))
      return(if (length(hit)) methods[hit[[1]]] else character())
    }
    if (sheet %in% c("ICP-MS (total)", "ICP-MS (dissolved)")) {
      mode <- setup_mode(sheet, sub("-[TD].*$", "", code))
      if (nzchar(mode)) {
        method_codes <- trimws(sub(":.*$", "", methods))
        hit <- methods[tolower(method_codes) == tolower(mode)]
        return(hit)
      }
    }
    methods
  }
  codes <- trimws(as.character(parameter_code))
  unique_codes <- unique(codes)
  unique_notes <- vapply(
    unique_codes,
    function(code) {
      code <- trimws(as.character(code))
      if (is.na(code) || !nzchar(code)) {
        return(NA_character_)
      }
      metadata_code <- sub(
        "(*UTF)\\s+\\(?\\s*(?:ppb|ppm|ppt|mg\\s*L|(?:\\x{00B5}|\\x{03BC}|u)S\\s*cm).*$",
        "",
        code,
        ignore.case = TRUE,
        perl = TRUE
      )
      is_ic_anion <- grepl(
        "(*UTF)^(?:F|Cl|NO2|SO42|Br|NO3|PO43)(?:\\x{2212}|-)-D(?:\\b|\\s|$)",
        metadata_code,
        ignore.case = TRUE,
        perl = TRUE
      )
      if (is_ic_anion) {
        sheet <- ic_sheet
        specific <- method_for(sheet, metadata_code)
      } else if (grepl("^pH$|^SpC$|^Alk$", metadata_code, ignore.case = TRUE)) {
        sheet <- "Lab Measurements"
        specific <- method_for(sheet, metadata_code)
      } else if (grepl("-[Tt](?:\\b|\\s)", paste0(metadata_code, " "))) {
        sheet <- "ICP-MS (total)"
        specific <- method_for(sheet, metadata_code)
      } else if (grepl("-[Dd](?:\\b|\\s)", paste0(metadata_code, " "))) {
        sheet <- "ICP-MS (dissolved)"
        specific <- method_for(sheet, metadata_code)
      } else {
        sheet <- ic_sheet
        specific <- method_for(sheet, code)
      }
      pieces <- c(
        metadata[[sheet]]$common,
        if (length(metadata[[sheet]]$instrument)) {
          paste(
            "Instrument:",
            paste(
              sub("[;[:space:]]+$", "", metadata[[sheet]]$instrument),
              collapse = "; "
            )
          )
        },
        if (length(specific)) {
          paste(
            "Method:",
            paste(sub("[;[:space:]]+$", "", specific), collapse = "; ")
          )
        }
      )
      if (!length(pieces)) NA_character_ else paste(pieces, collapse = "\n")
    },
    character(1)
  )
  unique_notes[match(codes, unique_codes)]
}

addDiscData_split_wide_header_units <- function(headers) {
  parameter <- trimws(as.character(headers))
  unit <- rep(NA_character_, length(parameter))
  recognized_units <- paste0(
    "(?:ppb|ppm|ppt|",
    "mg\\s*L\\s*(?:\\x{2212}|-)1(?:\\s+as\\s+[^)]+)?|",
    "(?:\\x{00B5}|\\x{03BC}|u)S\\s*cm\\s*(?:\\x{2212}|-)1)"
  )
  pattern <- paste0(
    "(*UTF)^(.*?)\\s+\\(?\\s*(",
    recognized_units,
    ")\\s*\\)?$"
  )
  for (i in seq_along(parameter)) {
    match <- regexec(pattern, parameter[[i]], ignore.case = TRUE, perl = TRUE)
    parts <- regmatches(parameter[[i]], match)[[1]]
    if (length(parts) == 3L) {
      parameter[[i]] <- trimws(parts[[2]])
      unit[[i]] <- trimws(parts[[3]])
    }
  }
  data.frame(parameter = parameter, unit = unit, stringsAsFactors = FALSE)
}

# Read one-sample-per-row workbooks without treating repeated analyte headings
# as the same measurement. An optional group row qualifies each source key
# (for example, "Dissolved Metals / Aluminum" versus "Total Metals / Aluminum").
# A configured unit row takes precedence; common trailing units are also split
# from analyte headings when there is no unit row. Unrecognized units remain
# unspecified and need review against the source documentation. Blank
# metadata/footer rows are excluded, and explicit row bounds let users omit
# summaries within a sheet.
addDiscData_parse_wide <- function(
  path,
  profile,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults()
) {
  cmap <- profile$column_map[[1]]
  sheet <- addDiscData_excel_sheet(path, profile)
  raw <- as.data.frame(
    readxl::read_excel(
      path,
      sheet = sheet,
      col_names = FALSE,
      col_types = "text",
      range = readxl::cell_limits(
        c(1L, 1L),
        c(NA_integer_, NA_integer_)
      ),
      .name_repair = "minimal"
    ),
    check.names = FALSE
  )
  header <- addDiscData_int(
    addDiscData_profile_value(profile, "header_row"),
    1L
  )
  first_col <- addDiscData_int(cmap$first_result_column)
  last_col <- addDiscData_int(cmap$last_result_column, ncol(raw))
  first_row <- addDiscData_int(cmap$data_start_row, header + 1L)
  last_row <- addDiscData_int(cmap$data_end_row, nrow(raw))
  if (
    is.na(first_col) ||
      header < 1L ||
      header >= nrow(raw) ||
      first_col < 1L ||
      last_col > ncol(raw) ||
      first_col > last_col ||
      first_row <= header ||
      last_row > nrow(raw) ||
      first_row > last_row
  ) {
    stop(
      "Check the heading row, analyte columns, and first/last sample rows against the example worksheet.",
      call. = FALSE
    )
  }
  headers <- trimws(as.character(unlist(raw[header, ], use.names = FALSE)))
  metadata <- raw[first_row:last_row, , drop = FALSE]
  names(metadata) <- headers
  for (field in c("station_code", "sample_date")) {
    configured <- addDiscData_first(cmap[[field]], "")
    if (!addDiscData_present(configured) || !configured %in% headers) {
      stop(
        "The worksheet does not contain the configured ",
        if (field == "station_code") "station/location" else "sample date",
        " column heading. Check the heading row and column selection.",
        call. = FALSE
      )
    }
  }
  station <- addDiscData_col(metadata, cmap$station_code)
  sample_id <- addDiscData_col(metadata, cmap$lab_sample_id)
  sample_rows <- which(
    addDiscData_present(station) | addDiscData_present(sample_id)
  )
  if (!length(sample_rows)) {
    return(addDiscData_empty_table())
  }
  sample_date_values <- addDiscData_col(metadata, cmap$sample_date)
  sample_time_values <- addDiscData_col(metadata, cmap$sample_time)
  sample_datetimes <- addDiscData_datetime(
    sample_date_values,
    sample_time_values,
    tz = addDiscData_first(
      profile$timezone[[1]],
      "America/Whitehorse"
    )
  )
  if (
    any(!addDiscData_present(sample_date_values[sample_rows])) ||
      anyNA(sample_datetimes[sample_rows])
  ) {
    stop(
      "Every sample row needs a valid sample date/time in the configured column. Add or correct the date/time values in the workbook, then preview it again.",
      call. = FALSE
    )
  }
  result_cols <- first_col:last_col
  parameter <- headers[result_cols]
  units <- rep(NA_character_, length(result_cols))
  unit_row <- addDiscData_int(cmap$units_row)
  if (!is.na(unit_row)) {
    if (unit_row < 1L || unit_row >= first_row) {
      stop("The unit row must be above the sample data.", call. = FALSE)
    }
    units <- as.character(unlist(raw[unit_row, result_cols], use.names = FALSE))
  } else {
    parsed_headers <- addDiscData_split_wide_header_units(parameter)
    parameter <- parsed_headers$parameter
    units <- parsed_headers$unit
  }
  groups <- rep("", length(result_cols))
  group_row <- addDiscData_int(cmap$group_header_row)
  if (!is.na(group_row)) {
    if (group_row < 1L || group_row >= first_row) {
      stop(
        "The analyte group row must be above the sample data.",
        call. = FALSE
      )
    }
    groups <- trimws(as.character(unlist(
      raw[group_row, result_cols],
      use.names = FALSE
    )))
    last_group <- ""
    for (j in seq_along(groups)) {
      if (addDiscData_present(groups[[j]])) {
        last_group <- groups[[j]]
      }
      groups[[j]] <- last_group
    }
  }
  keys <- ifelse(
    nzchar(groups),
    paste(groups, parameter, sep = " / "),
    parameter
  )
  populated <- addDiscData_present(parameter)
  if (anyDuplicated(keys[populated])) {
    stop(
      "Some analyte columns have the same name. Select the group heading row to distinguish them before saving this format.",
      call. = FALSE
    )
  }
  values <- data.table::as.data.table(raw[
    first_row:last_row,
    result_cols,
    drop = FALSE
  ])
  data.table::setnames(values, paste0("V", result_cols))
  values[, source_index := seq_len(.N)]
  long <- data.table::melt(
    values[source_index %in% sample_rows],
    id.vars = "source_index",
    variable.name = "source_column",
    value.name = "source_value",
    variable.factor = FALSE
  )
  long <- long[addDiscData_present(source_value)]
  column_index <- match(long$source_column, paste0("V", result_cols))
  long <- long[populated[column_index]]
  if (!nrow(long)) {
    return(addDiscData_empty_table())
  }
  column_index <- match(long$source_column, paste0("V", result_cols))
  i <- long$source_index
  out <- addDiscData_common_rows(
    source_code = profile$source_code[[1]],
    profile = profile,
    source_location_name = station[i],
    sample_date = sample_date_values[i],
    sample_time = sample_time_values[i],
    source_sample_id = sample_id[i],
    lab_report_no = addDiscData_col(metadata, cmap$lab_report_no)[i],
    source_parameter_code = keys[column_index],
    source_parameter_name = keys[column_index],
    source_unit = units[column_index],
    result_raw = long$source_value,
    source_row_number = first_row - 1L + i,
    negative_values_are_mdl = negative_values_are_mdl,
    negative_mdl_exclusions = negative_mdl_exclusions
  )
  out$source_matching_values <- addDiscData_source_matching_values(
    metadata,
    cmap$match_columns
  )[i]
  source_metadata <- addDiscData_usask_metadata_notes(
    path,
    out$source_parameter_code,
    selected_sheet = sheet
  )
  has_metadata <- addDiscData_present(source_metadata)
  if (any(has_metadata)) {
    join_note <- function(existing, added) {
      existing <- trimws(as.character(existing))
      added <- trimws(as.character(added))
      if (is.na(existing)) {
        existing <- ""
      }
      if (is.na(added)) {
        added <- ""
      }
      paste(
        c(existing[nzchar(existing)], added[nzchar(added)]),
        collapse = "\n"
      )
    }
    out$source_note <- mapply(join_note, out$source_note, source_metadata)
    out$note <- mapply(join_note, out$note, source_metadata)
  }
  out
}

addDiscData_parse_upload <- function(
  path,
  profile,
  negative_values_are_mdl = FALSE,
  negative_mdl_exclusions = addDiscData_negative_mdl_defaults(),
  preprocessed = NULL,
  keep_processed_rows = FALSE
) {
  # Keep all source rows until layout detection is complete. Filter by the
  # original name before converting text results or mapping database parameters.
  attr(profile, "defer_result_text") <- TRUE
  adapter <- addDiscData_preprocessor(
    addDiscData_profile_value(
      profile,
      "validation_rules",
      list()
    )$preprocessor_id
  )
  preprocessing <- NULL
  if (is.null(adapter)) {
    parser_family <- addDiscData_parser_family(profile)
    parser <- switch(
      parser_family,
      long = addDiscData_parse_als_eqwin,
      transposed = addDiscData_parse_als_samples,
      xlr = addDiscData_parse_als_xlr,
      wide = addDiscData_parse_wide,
      stop("Unsupported workbook layout: ", parser_family, call. = FALSE)
    )
    out <- parser(
      path,
      profile,
      negative_values_are_mdl,
      negative_mdl_exclusions
    )
  } else {
    prepared <- if (is.null(preprocessed)) adapter$read(path) else preprocessed
    if (identical(adapter$id, "aquacache_standard")) {
      # This contract is versioned as a unit. A changed mapping could silently
      # drop condition-only results or substitute a different sample identity.
      if (!identical(profile$column_map[[1]][names(adapter$column_map)], adapter$column_map) ||
          length(setdiff(names(profile$column_map[[1]]), names(adapter$column_map))) ||
          length(addDiscData_profile_value(profile, "excluded_analytes", character()))) {
        stop("Restore the original standard v1 profile and remove any analyte exclusions.", call. = FALSE)
      }
      negative_values_are_mdl <- FALSE
      keep_processed_rows <- TRUE
    }
    required <- unlist(profile$column_map[[1]], use.names = FALSE)
    missing <- setdiff(
      required[addDiscData_present(required)],
      names(prepared$rows)
    )
    if (length(missing)) {
      stop(
        "Configured fields are missing from the processed file: ",
        paste(missing, collapse = ", "),
        call. = FALSE
      )
    }
    out <- addDiscData_parse_long_rows(
      prepared$rows,
      profile,
      prepared$source_row_number,
      negative_values_are_mdl,
      negative_mdl_exclusions
    )
    if (!is.null(adapter$sample_type_column) && nrow(out)) {
      out$source_sample_type <- prepared$rows[[adapter$sample_type_column]][
        match(out$source_row_number, prepared$source_row_number)
      ]
    }
    if (isTRUE(adapter$require_sample_time) && nrow(out)) {
      source_time <- addDiscData_col(
        prepared$rows,
        profile$column_map[[1]]$sample_time
      )
      missing_time <- !addDiscData_present(source_time)
      out$datetime[
        out$source_row_number %in% prepared$source_row_number[missing_time]
      ] <- NA
    }
    preprocessing <- list(
      id = adapter$id,
      version = adapter$version,
      omitted = prepared$omitted,
      omitted_samples = prepared$omitted_samples,
      worksheet = prepared$worksheet,
      media_by_location_suffix = adapter$media_by_location_suffix
    )
    # Keep the adapter output for preview downloads before applying import rules.
    if (keep_processed_rows) {
      preprocessing$rows <- prepared$rows
    }
  }
  exclusions <- addDiscData_profile_value(
    profile,
    "excluded_analytes",
    character()
  )
  key <- tolower(trimws(as.character(out$source_parameter_name)))
  excluded <- !is.na(key) & key %in% tolower(trimws(as.character(exclusions)))
  excluded_names <- out$source_parameter_name[excluded]
  analytes <- unique(excluded_names)
  details <- data.frame(
    analyte = analytes,
    rows = tabulate(match(excluded_names, analytes), nbins = length(analytes))
  )
  found <- nrow(out)
  out <- out[!excluded, , drop = FALSE]
  if (nrow(out)) {
    mdl_excluded <- if (isTRUE(negative_values_are_mdl)) {
      addDiscData_negative_mdl_excluded(
        out$source_parameter_code,
        out$source_parameter_name,
        out$source_unit,
        negative_mdl_exclusions
      )
    }
    values <- addDiscData_parse_result(
      addDiscData_map_result_text(out$source_result_text, profile),
      negative_values_are_mdl,
      mdl_excluded
    )
    for (field in names(values)) {
      out[[field]] <- values[[field]]
      out[[paste0("source_", field)]] <- values[[field]]
    }
  }
  attr(out, "analyte_exclusions") <- list(
    found = found,
    excluded = sum(excluded),
    retained = nrow(out),
    details = details,
    preprocessing = preprocessing
  )
  out
}

addDiscData_write_processed_workbook <- function(rows, file) {
  openxlsx::write.xlsx(
    rows,
    file = file,
    sheetName = "Preprocessed",
    firstRow = TRUE,
    withFilter = nrow(rows) > 0L
  )
}

addDiscData_preprocessor_omissions <- function(report) {
  omitted <- report$preprocessing$omitted
  omitted_samples <- report$preprocessing$omitted_samples
  omitted_samples <- omitted_samples[omitted_samples > 0L]
  tagList(
    if (length(report$preprocessing$worksheet)) {
      tags$p(paste("Worksheet read:", report$preprocessing$worksheet))
    },
    if (length(omitted)) {
      tags$p(sprintf(
        "%s result rows are outside this preprocessor's import scope and remain in the original file (%s).",
        sum(omitted),
        paste(sprintf("%s (%s)", names(omitted), omitted), collapse = ", ")
      ))
    },
    if (length(omitted_samples)) {
      tags$p(sprintf(
        "Workbook sample rows skipped: %s.",
        paste(
          sprintf("%s %s", omitted_samples, names(omitted_samples)),
          collapse = ", "
        )
      ))
    }
  )
}

addDiscData_clean_location_text <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

addDiscData_location_labels <- function(locations) {
  name <- addDiscData_clean_location_text(locations$name)
  code <- if ("location_code" %in% names(locations)) {
    addDiscData_clean_location_text(locations$location_code)
  } else {
    rep("", nrow(locations))
  }
  alias <- if ("alias" %in% names(locations)) {
    addDiscData_clean_location_text(locations$alias)
  } else {
    rep("", nrow(locations))
  }
  vapply(
    seq_len(nrow(locations)),
    function(i) {
      details <- c(
        if (nzchar(code[[i]])) paste0("Code: ", code[[i]]),
        if (nzchar(alias[[i]])) paste0("Alias: ", alias[[i]])
      )
      label <- if (nzchar(name[[i]])) {
        name[[i]]
      } else {
        paste0("Location ", locations$location_id[[i]])
      }
      if (length(details)) {
        paste(label, paste(details, collapse = " | "), sep = " | ")
      } else {
        label
      }
    },
    character(1)
  )
}

addDiscData_location_choices <- function(locations, include_blank = FALSE) {
  choices <- stats::setNames(
    as.character(locations$location_id),
    addDiscData_location_labels(locations)
  )
  if (isTRUE(include_blank)) c("Select a location" = "", choices) else choices
}

addDiscData_blank_sample_kind <- function(source_location_name) {
  normalized <- tolower(gsub(
    "[^[:alnum:]]+",
    " ",
    trimws(as.character(source_location_name)),
    perl = TRUE
  ))
  kind <- rep(NA_character_, length(normalized))
  kind[grepl("\\bfield\\s+blank\\b", normalized, perl = TRUE)] <- "field"
  kind[grepl("\\btrip\\s+blank\\b", normalized, perl = TRUE)] <- "trip"
  kind
}

addDiscData_apply_blank_sample_types <- function(
  rows,
  sample_types,
  apply_source_types = FALSE
) {
  if (!nrow(rows)) {
    return(rows)
  }
  if (!"sample_type_id" %in% names(rows)) {
    rows$sample_type_id <- NA_integer_
  }
  if (apply_source_types && "source_sample_type" %in% names(rows)) {
    typed <- which(addDiscData_present(rows$source_sample_type))
    type_index <- match(
      tolower(rows$source_sample_type[typed]),
      tolower(trimws(sample_types$sample_type))
    )
    if (anyNA(type_index)) {
      stop(
        "AquaCache is missing these workbook sample types: ",
        paste(
          unique(rows$source_sample_type[typed][is.na(type_index)]),
          collapse = ", "
        ),
        ".",
        call. = FALSE
      )
    }
    rows$sample_type_id[typed] <- as.integer(sample_types$sample_type_id[
      type_index
    ])
  }
  kind <- addDiscData_blank_sample_kind(rows$source_location_name)
  current_type <- tolower(sample_types$sample_type[
    match(rows$sample_type_id, sample_types$sample_type_id)
  ])
  kind[current_type %in% "qc-sample-field blank"] <- "field"
  kind[current_type %in% "qc-sample-trip blank"] <- "trip"
  for (blank_kind in c("field", "trip")) {
    selected <- which(!is.na(kind) & kind == blank_kind)
    if (!length(selected)) {
      next
    }
    sample_type_name <- paste0("qc-sample-", blank_kind, " blank")
    sample_type_index <- match(
      sample_type_name,
      tolower(trimws(sample_types$sample_type))
    )
    if (is.na(sample_type_index)) {
      stop(
        "AquaCache is missing sample type '",
        sample_type_name,
        "'. Refresh the sample type reference data before previewing this file.",
        call. = FALSE
      )
    }
    rows$sample_type_id[selected] <- as.integer(
      sample_types$sample_type_id[[sample_type_index]]
    )
    rows$location_id[selected] <- NA_integer_
    rows$sub_location_id[selected] <- NA_integer_
    rows$location_mapping_status[selected] <-
      "blank sample; location not required"
  }
  rows
}

addDiscData_apply_workbook_sample_metadata <- function(
  rows,
  sample_types,
  locations,
  media,
  preprocessing
) {
  rows <- addDiscData_apply_blank_sample_types(
    rows,
    sample_types,
    apply_source_types = TRUE
  )
  by_suffix <- preprocessing$media_by_location_suffix
  if (
    length(by_suffix) &&
      length(media$media_id) &&
      "type_suffix" %in% names(locations)
  ) {
    missing <- which(is.na(rows$media_id) & !is.na(rows$location_id))
    suffix <- locations$type_suffix[match(
      rows$location_id[missing],
      locations$location_id
    )]
    media_index <- match(unname(by_suffix[suffix]), media$media_type)
    rows$media_id[missing] <- media$media_id[media_index]
  }
  if (length(locations$default_media_id)) {
    missing <- which(is.na(rows$media_id) & !is.na(rows$location_id))
    rows$media_id[missing] <- locations$default_media_id[match(
      rows$location_id[missing], locations$location_id
    )]
  }
  rows
}

addDiscData_location_match <- function(
  rows,
  locations,
  mappings = data.frame(),
  selected_location = NULL,
  project_id = NULL
) {
  if (!nrow(rows)) {
    return(rows)
  }
  match_columns <- intersect(
    c("name", "location_code", "alias"),
    names(locations)
  )
  location_rows <- seq_len(nrow(locations))
  if (!is.null(project_id)) {
    location_rows <- if ("project_ids" %in% names(locations)) {
      which(vapply(
        locations$project_ids,
        function(ids) project_id %in% ids,
        logical(1)
      ))
    } else {
      integer()
    }
  }
  location_values <- unlist(
    lapply(
      locations[location_rows, match_columns, drop = FALSE],
      function(x) tolower(addDiscData_clean_location_text(x))
    ),
    use.names = FALSE
  )
  # Index names, codes and aliases once for the eligible location catalogue.
  location_index <- split(
    rep(location_rows, length(match_columns)),
    location_values
  )
  source_names <- tolower(addDiscData_clean_location_text(
    rows$source_location_name
  ))
  # Resolve once per source name, then reuse the decision for all its results.
  first_source <- match(source_names, source_names)
  unique_sources <- unique(first_source)
  location_matches <- match(source_names[unique_sources], names(location_index))
  blank_samples <- !is.na(addDiscData_blank_sample_kind(
    rows$source_location_name
  ))

  rows$location_id <- NA_integer_
  rows$sub_location_id <- NA_integer_
  rows$location_mapping_status <- "unmapped"
  rows$location_mapping_candidates <- ""
  if (nrow(mappings)) {
    for (i in unique_sources) {
      if (blank_samples[[i]]) {
        next
      }
      hit <- AquaCache::resolveImportLocationMapping(
        con = NULL,
        source_code = NULL,
        source_location_code = source_names[[i]],
        project_id = project_id,
        mappings = mappings
      )
      candidates <- attr(hit, "candidates")
      if (!is.null(candidates) && nrow(candidates)) {
        target <- locations$name[match(
          candidates$location_id,
          locations$location_id
        )]
        target[is.na(target)] <- as.character(candidates$location_id[is.na(
          target
        )])
        project <- if ("project_name" %in% names(candidates)) {
          candidates$project_name
        } else {
          as.character(candidates$project_id)
        }
        project[is.na(project)] <- "All projects"
        rows$location_mapping_status[[i]] <- "ambiguous project mappings"
        rows$location_mapping_candidates[[i]] <- paste(
          unique(paste0(project, ": ", target)),
          collapse = "; "
        )
      } else if (nrow(hit)) {
        rows$location_id[[i]] <- hit$location_id[[1]]
        rows$sub_location_id[[i]] <- hit$sub_location_id[[1]]
        rows$location_mapping_status[[i]] <- if (!is.na(hit$project_id[[1]])) {
          "project mapping"
        } else if (isTRUE(hit$profile_specific[[1]])) {
          "profile mapping"
        } else {
          "source mapping"
        }
      }
    }
  }
  for (j in seq_along(unique_sources)) {
    i <- unique_sources[[j]]
    if (
      blank_samples[[i]] ||
        !nzchar(source_names[[i]]) ||
        !is.na(rows$location_id[[i]]) ||
        rows$location_mapping_status[[i]] == "ambiguous project mappings"
    ) {
      next
    }
    hit <- unique(location_index[[location_matches[[j]]]])
    if (length(hit) == 1L) {
      rows$location_id[[i]] <- locations$location_id[[hit[[1]]]]
      rows$location_mapping_status[[i]] <- "name/code/alias match"
    }
  }
  for (field in c(
    "location_id",
    "sub_location_id",
    "location_mapping_status",
    "location_mapping_candidates"
  )) {
    rows[[field]] <- rows[[field]][first_source]
  }
  if (!is.null(selected_location) && length(selected_location)) {
    fallback <- addDiscData_int(selected_location[[1]])
    default_rows <- is.na(rows$location_id) &
      !blank_samples &
      rows$location_mapping_status != "ambiguous project mappings"
    rows$location_id[default_rows] <- fallback
    rows$location_mapping_status[
      rows$location_id == fallback & rows$location_mapping_status == "unmapped"
    ] <- "manual default"
  }
  rows$location_mapping_status[blank_samples] <-
    "blank sample; location not required"
  rows
}

addDiscData_assign_sample_locations <- function(
  rows,
  sample_keys,
  location_id = NA_integer_,
  sub_location_id = NA_integer_
) {
  selected <- rows$sample_key %in% sample_keys
  rows$location_id[selected] <- addDiscData_int(location_id)
  rows$sub_location_id[selected] <- addDiscData_int(sub_location_id)
  rows
}

addDiscData_fetch_mappings <- function(con, source_code, profile_code = NULL) {
  available <- DBI::dbGetQuery(
    con,
    "SELECT to_regclass('discrete.import_parameter_mappings') IS NOT NULL AS available;"
  )$available[[1]]
  if (!isTRUE(available) || !addDiscData_present(source_code)) {
    return(data.frame())
  }

  AquaCache::getImportParameterMappings(
    con = con,
    source_code = source_code,
    profile_code = if (addDiscData_present(profile_code)) {
      profile_code
    } else {
      NULL
    },
    active = TRUE
  )
}

addDiscData_fetch_result_flag_mappings <- function(
  con,
  source_code,
  profile_code = NULL
) {
  available <- DBI::dbGetQuery(
    con,
    "SELECT to_regclass('discrete.import_result_flag_mappings') IS NOT NULL AS available;"
  )$available[[1]]
  if (!isTRUE(available) || !addDiscData_present(source_code)) {
    return(data.frame())
  }

  AquaCache::getImportResultFlagMappings(
    con = con,
    source_code = source_code,
    profile_code = if (addDiscData_present(profile_code)) {
      profile_code
    } else {
      NULL
    },
    active = TRUE
  )
}

addDiscData_apply_result_flag_mapping <- function(rows, row, mapping) {
  action <- as.character(mapping$result_action[[1]])
  rows$result_flag_action[row] <- action
  if (action != "note_only") {
    old_condition <- rows$result_condition_id[row]
    condition <- addDiscData_int(mapping$result_condition_id[[1]])
    condition <- if (is.na(condition)) {
      old_condition
    } else {
      rep(condition, length(row))
    }
    threshold <- switch(
      as.character(mapping$result_condition_value_source[[1]]),
      result = {
        value <- rows$result[row]
        missing <- is.na(value)
        value[missing] <- rows$result_condition_value[row[missing]]
        value
      },
      method_detection_limit = rows$source_method_detection_limit[row] *
        rows$conversion[row] +
        rows$result_offset[row],
      reporting_detection_limit = rows$source_reporting_detection_limit[row] *
        rows$conversion[row] +
        rows$result_offset[row],
      literal = addDiscData_num(mapping$result_condition_value_literal[[1]]),
      none = {
        unchanged <- typeof(condition) == typeof(old_condition) &
          ((condition == old_condition) %in%
            TRUE |
            (is.na(condition) & is.na(old_condition)))
        value <- rows$result_condition_value[row]
        value[!unchanged] <- NA_real_
        value
      },
      NA_real_
    )
    threshold[!is.finite(threshold)] <- NA_real_
    rows$result_condition_id[row] <- condition
    rows$result_condition_value[row] <- threshold
    if (action %in% c("set_result_null", "skip_result")) {
      rows$result[row] <- NA_real_
    }
  }
  note_template <- trimws(as.character(mapping$note_template[[1]]))
  if (addDiscData_present(note_template)) {
    notes <- trimws(as.character(rows$note[row]))
    has_note <- addDiscData_present(notes)
    notes[has_note] <- paste(notes[has_note], note_template, sep = "; ")
    notes[!has_note] <- note_template
    rows$note[row] <- notes
  }
  rows
}

addDiscData_mapping_keys <- function(source_match) {
  x <- jsonlite::fromJSON(source_match, simplifyVector = FALSE)
  code <- x$parameter_code
  if (is.null(code)) {
    code <- x$input_param
  }
  if (is.null(code)) {
    code <- x$ParamCode
  }
  unit <- x$unit
  if (is.null(unit)) {
    unit <- x$input_unit
  }
  code <- trimws(as.character(addDiscData_first(code, "")))
  unit <- trimws(as.character(addDiscData_first(unit, "")))
  key <- paste(tolower(code), tolower(unit), sep = "\r")
  if (!addDiscData_present(unit)) {
    key <- c(key, paste(tolower(code), "", sep = "\r"))
  }
  unique(key)
}

# Match every criterion, using keyed joins for each distinct set of fields.
# Source columns remain separate from assigned AquaCache metadata. Legacy
# code/unit aliases retain their case-insensitive workbook matching behavior.
addDiscData_mapping_indices <- function(rows, mappings) {
  result <- rep(NA_integer_, nrow(rows))
  if (!nrow(rows) || !nrow(mappings)) {
    return(result)
  }
  normalize <- function(x) {
    x <- tolower(trimws(as.character(x)))
    x[is.na(x)] <- ""
    x
  }
  source <- data.table::data.table(
    row_index = seq_len(nrow(rows)),
    parameter_code = normalize(rows$source_parameter_code),
    unit = normalize(rows$source_unit)
  )
  if ("source_matching_values" %in% names(rows)) {
    encoded <- rows$source_matching_values
    encoded[is.na(encoded) | !nzchar(encoded)] <- "{}"
    distinct <- unique(encoded)
    fields <- data.table::rbindlist(
      lapply(seq_along(distinct), function(i) {
        x <- distinct[[i]]
        parsed <- jsonlite::fromJSON(x, simplifyVector = FALSE)
        if (!is.list(parsed) || any(!startsWith(names(parsed), "source."))) {
          stop("Invalid preserved source matching fields.", call. = FALSE)
        }
        c(list(matching_tuple = i), parsed)
      }),
      fill = TRUE
    )
    fields[, matching_tuple := NULL]
    if (ncol(fields)) {
      fields <- fields[match(encoded, distinct)]
      for (field in names(fields)) {
        source[, (field) := fields[[field]]]
      }
    }
  }
  criteria <- lapply(mappings$source_match, function(x) {
    values <- jsonlite::fromJSON(x, simplifyVector = FALSE)
    aliases <- c(
      ParamCode = "parameter_code",
      input_param = "parameter_code",
      input_unit = "unit"
    )
    replace <- names(values) %in% names(aliases)
    names(values)[replace] <- unname(aliases[names(values)[replace]])
    for (field in intersect(names(values), c("parameter_code", "unit"))) {
      values[[field]] <- normalize(values[[field]])
    }
    values[sort(names(values))]
  })
  signatures <- vapply(
    criteria,
    function(x) as.character(jsonlite::toJSON(names(x))),
    character(1)
  )
  candidates <- lapply(unique(signatures), function(signature) {
    indices <- which(signatures == signature)
    columns <- names(criteria[[indices[[1]]]])
    if (!length(columns) || !all(columns %in% names(source))) {
      return(NULL)
    }
    lookup <- data.table::rbindlist(criteria[indices], fill = TRUE)
    lookup[, mapping_index := indices]
    source[
      lookup,
      on = columns,
      nomatch = 0L,
      allow.cartesian = TRUE,
      .(row_index, mapping_index)
    ]
  })
  candidates <- data.table::rbindlist(candidates)
  if (!nrow(candidates)) {
    return(result)
  }
  candidates[,
    profile := if ("profile_specific" %in% names(mappings)) {
      mappings$profile_specific[mapping_index]
    } else {
      FALSE
    }
  ]
  candidates[,
    priority := if ("priority" %in% names(mappings)) {
      mappings$priority[mapping_index]
    } else {
      50L
    }
  ]
  candidates[, specificity := lengths(criteria)[mapping_index]]
  data.table::setorderv(
    candidates,
    c("row_index", "profile", "priority", "specificity"),
    c(1L, -1L, 1L, -1L)
  )
  tied <- candidates[,
    .N,
    by = c("row_index", "profile", "priority", "specificity")
  ]
  best <- unique(candidates, by = "row_index")
  if (
    any(
      tied[best, on = c("row_index", "profile", "priority", "specificity")]$N >
        1L
    )
  ) {
    best_ties <- tied[
      best,
      on = c("row_index", "profile", "priority", "specificity")
    ][N > 1L]
    semantic_fields <- c(
      "parameter_id",
      "protocol_method_id",
      "result_type_id",
      "sample_fraction_id",
      "result_value_type_id",
      "reporting_basis_id",
      "result_speciation_id",
      "result_target_id",
      "endpoint_mode",
      "endpoint_ph",
      "matrix_state_id",
      "analysis_conditions",
      "conversion",
      "result_offset",
      "active"
    )
    if (!all(semantic_fields %in% names(mappings))) {
      stop(
        "Multiple parameter mappings match with equal scope, priority and specificity. Review the matching fields or priority before uploading.",
        call. = FALSE
      )
    }
    mapping_targets <- data.table::as.data.table(mappings)
    conflicting_ties <- vapply(
      seq_len(nrow(best_ties)),
      function(i) {
        candidates_for_tie <- candidates[
          row_index == best_ties$row_index[[i]] &
            profile == best_ties$profile[[i]] &
            priority == best_ties$priority[[i]] &
            specificity == best_ties$specificity[[i]]
        ]
        targets <- unique(mapping_targets[
          candidates_for_tie$mapping_index,
          ..semantic_fields
        ])
        nrow(targets) > 1L
      },
      logical(1)
    )
    if (any(conflicting_ties)) {
      stop(
        "Multiple parameter mappings match with equal scope, priority and specificity but assign different targets. Review the matching fields or priority before uploading.",
        call. = FALSE
      )
    }
  }
  result[best$row_index] <- best$mapping_index
  result
}

addDiscData_apply_mappings <- function(rows, con, profile_code = NULL, preprocessing = NULL) {
  if (!nrow(rows) || !("source_code" %in% names(rows))) {
    return(rows)
  }
  if (identical(preprocessing$id, "aquacache_standard")) {
    # AnalyteKey is local to this file. Never apply reusable source mappings,
    # conversions or flag rules to its explicit analytical definitions.
    adapter <- addDiscData_preprocessor(preprocessing$id)
    return(adapter$resolve(rows, preprocessing$rows, adapter$catalogue(con)))
  }
  file_rows <- addDiscData_present(rows$source_code) &
    addDiscData_present(rows$source_parameter_code)
  rows$mapping_status <- "manual"
  rows$parameter_mapping_id <- rep(NA_integer_, nrow(rows))
  rows$mapping_status[file_rows] <- "unmapped"
  if ("source_result" %in% names(rows)) {
    rows$result[file_rows] <- rows$source_result[file_rows]
  }
  if ("source_result_condition_value" %in% names(rows)) {
    rows$result_condition_value[file_rows] <-
      rows$source_result_condition_value[file_rows]
  }
  if ("source_result_condition_id" %in% names(rows)) {
    rows$result_condition_id[file_rows] <- rows$source_result_condition_id[
      file_rows
    ]
  }
  if ("source_note" %in% names(rows)) {
    rows$note[file_rows] <- rows$source_note[file_rows]
  }
  rows$conversion[file_rows] <- 1
  rows$result_offset[file_rows] <- 0
  rows$result_flag_action[file_rows] <- NA_character_

  for (source_code in unique(rows$source_code[file_rows])) {
    mappings <- addDiscData_fetch_mappings(con, source_code, profile_code)
    if (!nrow(mappings)) {
      next
    }
    hit_rows <- which(rows$source_code == source_code)
    mapping_indices <- addDiscData_mapping_indices(
      rows[hit_rows, , drop = FALSE],
      mappings
    )
    mapped <- !is.na(mapping_indices)
    if (any(mapped)) {
      mapped_rows <- hit_rows[mapped]
      indices <- mapping_indices[mapped]
      # Assign the resolved mappings by column. Some mapped fields may clear
      # a workbook value, while others override its default only when set.
      assigned_ids <- c(
        parameter_mapping_id = "import_mapping_id",
        parameter_id = "parameter_id",
        sample_fraction_id = "sample_fraction_id"
      )
      for (field in names(assigned_ids)) {
        values <- suppressWarnings(as.integer(mappings[[assigned_ids[[
          field
        ]]]]))
        rows[[field]][mapped_rows] <- values[indices]
      }
      for (field in intersect(
        c(
          "protocol_method_id",
          "result_type_id",
          "result_value_type_id",
          "reporting_basis_id",
          "matrix_state_id"
        ),
        names(mappings)
      )) {
        values <- suppressWarnings(as.integer(mappings[[field]]))[indices]
        set <- !is.na(values)
        rows[[field]][mapped_rows[set]] <- values[set]
      }
      for (field in intersect(
        c(
          "result_speciation_id",
          "result_target_id",
          "endpoint_mode",
          "endpoint_ph"
        ),
        names(mappings)
      )) {
        values <- mappings[[field]][indices]
        set <- !is.na(values)
        rows[[field]][mapped_rows[set]] <- values[set]
      }
      if ("analysis_conditions" %in% names(mappings)) {
        values <- mappings$analysis_conditions[indices]
        distinct <- unique(values)
        nonempty <- vapply(
          distinct,
          function(value) {
            !identical(AquaCache::normalizeAnalysisConditions(value), "{}")
          },
          logical(1)
        )
        set <- nonempty[match(values, distinct)]
        rows$analysis_conditions[mapped_rows[set]] <- values[set]
      }
      conversion <- suppressWarnings(as.numeric(mappings$conversion))[indices]
      result_offset <- suppressWarnings(as.numeric(mappings$result_offset))[
        indices
      ]
      conversion[is.na(conversion)] <- 1
      result_offset[is.na(result_offset)] <- 0
      rows$conversion[mapped_rows] <- conversion
      rows$result_offset[mapped_rows] <- result_offset
      for (field in c("result", "result_condition_value")) {
        values <- rows[[field]][mapped_rows]
        set <- !is.na(values)
        rows[[field]][mapped_rows[set]] <-
          values[set] * conversion[set] + result_offset[set]
      }
      rows$mapping_status[mapped_rows] <- "mapped"
    }

    result_flag_mappings <- addDiscData_fetch_result_flag_mappings(
      con,
      source_code,
      profile_code
    )
    if (!nrow(result_flag_mappings)) {
      next
    }
    result_flag_rows <- hit_rows[
      addDiscData_present(rows$source_result_flag[hit_rows])
    ]
    # Select the winning rule once per flag and column, then apply it to all
    # matching results. Detection limits still come from each individual row.
    flags <- data.table::data.table(
      index = result_flag_rows,
      flag = tolower(trimws(rows$source_result_flag[result_flag_rows])),
      column = tolower(trimws(rows$source_result_flag_column[result_flag_rows]))
    )[, .(indices = list(index)), by = c("flag", "column")]
    mapped_value <- tolower(trimws(result_flag_mappings$source_flag_value))
    mapped_column <- tolower(trimws(result_flag_mappings$source_flag_column))
    for (i in seq_len(nrow(flags))) {
      column_key <- flags$column[[i]]
      hit <- which(
        mapped_value == flags$flag[[i]] &
          (is.na(result_flag_mappings$source_flag_column) |
            !nzchar(mapped_column) |
            mapped_column == column_key)
      )
      if (!length(hit)) {
        next
      }
      candidates <- result_flag_mappings[hit, , drop = FALSE]
      exact_column <- !is.na(candidates$source_flag_column) &
        nzchar(trimws(candidates$source_flag_column)) &
        tolower(trimws(candidates$source_flag_column)) == column_key
      candidates <- candidates[
        order(
          -as.integer(candidates$profile_specific),
          -as.integer(exact_column),
          candidates$priority,
          candidates$import_result_flag_mapping_id
        ),
        ,
        drop = FALSE
      ]
      rows <- addDiscData_apply_result_flag_mapping(
        rows,
        flags$indices[[i]],
        candidates[1, ]
      )
    }
  }
  rows
}

addDiscData_upsert_mapping <- function(
  con,
  source_code,
  source_name,
  parameter_code,
  unit,
  parameter_id,
  result_type_id,
  sample_fraction_id,
  result_value_type_id,
  reporting_basis_id,
  matrix_state_id,
  conversion,
  result_offset,
  note,
  profile_code = NULL,
  chemistry = list(),
  source_matching_values = "{}",
  protocol_method_id = NA_integer_,
  applied_mapping = NULL
) {
  extra <- jsonlite::fromJSON(
    addDiscData_first(source_matching_values, "{}"),
    simplifyVector = FALSE
  )
  if (length(extra) && any(!startsWith(names(extra), "source."))) {
    stop("Invalid source matching fields.", call. = FALSE)
  }
  criteria <- c(list(parameter_code = parameter_code, unit = unit), extra)
  priority <- 50L
  if (
    !is.null(applied_mapping) &&
      identical(
        isTRUE(applied_mapping$profile_specific),
        !is.null(profile_code)
      )
  ) {
    priority <- addDiscData_int(applied_mapping$priority, 50L)
    saved_key <- jsonlite::fromJSON(
      applied_mapping$source_match,
      simplifyVector = FALSE
    )
    aliases <- c(
      ParamCode = "parameter_code",
      input_param = "parameter_code",
      input_unit = "unit"
    )
    fields <- names(saved_key)
    aliased <- fields %in% names(aliases)
    fields[aliased] <- aliases[fields[aliased]]
    if (
      length(fields) == length(criteria) && setequal(fields, names(criteria))
    ) {
      # The saved JSON is the upsert key, including its original aliases and case.
      criteria <- saved_key
      note <- addDiscData_first(applied_mapping$note, NA_character_)
    }
    # When the winner is broader, inherit its priority so that the new, more
    # specific rule takes precedence for this source tuple at the same scope.
  }
  mappings <- data.frame(
    as.data.frame(criteria, stringsAsFactors = FALSE, check.names = FALSE),
    parameter_id = as.integer(parameter_id),
    protocol_method_id = as.integer(protocol_method_id),
    result_type_id = as.integer(result_type_id),
    sample_fraction_id = as.integer(sample_fraction_id),
    result_value_type_id = as.integer(result_value_type_id),
    reporting_basis_id = as.integer(reporting_basis_id),
    matrix_state_id = as.integer(matrix_state_id),
    conversion = as.numeric(conversion),
    result_offset = as.numeric(result_offset),
    priority = priority,
    active = TRUE,
    note = as.character(note),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  defaults <- list(
    result_speciation_id = NA_integer_,
    result_target_id = NA_integer_,
    endpoint_mode = NA_character_,
    endpoint_ph = NA_real_,
    analysis_conditions = "{}"
  )
  if (is.null(chemistry)) {
    chemistry <- list()
  }
  mappings <- cbind(
    mappings,
    as.data.frame(
      utils::modifyList(defaults, chemistry),
      stringsAsFactors = FALSE
    )
  )
  AquaCache::upsertImportParameterMappings(
    con = con,
    source_code = source_code,
    source_name = source_name,
    source_description = "Created from YGwater add discrete data.",
    profile_code = profile_code,
    mappings = mappings,
    match_columns = names(criteria)
  )
}

addDiscData_run_mapping_save <- function(request) {
  config <- request$config
  con <- YGwater::AquaConnect(
    name = config$dbName,
    host = config$dbHost,
    port = config$dbPort,
    username = config$dbUser,
    password = config$dbPass,
    silent = TRUE
  )
  if (is.null(con)) {
    stop("Could not connect to the dev AquaCache database.")
  }
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  saved <- FALSE
  tryCatch(
    {
      DBI::dbWithTransaction(con, {
        if (identical(request$kind, "parameter")) {
          addDiscData_upsert_mapping(
            con = con,
            source_code = request$row$source_code[[1]],
            source_name = request$row$source_code[[1]],
            parameter_code = request$row$source_parameter_code[[1]],
            unit = request$row$source_unit[[1]],
            parameter_id = request$parameter_id,
            result_type_id = request$result_type_id,
            sample_fraction_id = request$sample_fraction_id,
            result_value_type_id = request$result_value_type_id,
            reporting_basis_id = request$reporting_basis_id,
            matrix_state_id = request$matrix_state_id,
            conversion = request$conversion,
            result_offset = request$result_offset,
            protocol_method_id = request$protocol_method_id,
            applied_mapping = request$applied_mapping,
            note = "Saved from YGwater add discrete data mapping editor.",
            profile_code = if (identical(request$mapping_scope, "source")) {
              NULL
            } else {
              request$profile$profile_code[[1]]
            },
            chemistry = request$chemistry,
            source_matching_values = request$row$source_matching_values
          )
        } else {
          AquaCache::upsertImportLocationMappings(
            con = con,
            source_code = request$profile$source_code[[1]],
            source_name = request$profile$source_code[[1]],
            profile_code = request$profile$profile_code[[1]],
            mappings = data.frame(
              project_id = if (is.null(request$location_project_id)) {
                NA_integer_
              } else {
                request$location_project_id
              },
              source_location_code = request$row$source_location_name[[1]],
              source_location_name = request$row$source_location_name[[1]],
              location_id = request$location_id,
              sub_location_id = request$sub_location_id,
              priority = 50L,
              active = TRUE,
              note = "Saved from YGwater add discrete data location mapping editor."
            )
          )
        }
      })
      saved <- TRUE
      parsed <- NULL
      mapping_snapshot <- NULL
      if (isTRUE(request$refresh_preview)) {
        upload_options <- list(
          negative_values_are_mdl = isTRUE(request$negative_values_are_mdl),
          negative_mdl_exclusions = request$negative_mdl_exclusions,
          workbook_timezone = request$workbook_timezone,
          location_project_id = request$location_project_id
        )
        configuration <- addDiscData_preview_configuration(
          con,
          request$profile,
          options = upload_options
        )
        profile <- configuration$profile
        mapping_snapshot <- configuration$snapshot
        parsed <- addDiscData_parse_upload(
          request$path,
          profile,
          negative_values_are_mdl = request$negative_values_are_mdl,
          negative_mdl_exclusions = request$negative_mdl_exclusions,
          keep_processed_rows = TRUE
        )
        exclusion_report <- attr(parsed, "analyte_exclusions")
        location_mappings <- AquaCache::getImportLocationMappings(
          con = con,
          source_code = profile$source_code[[1]],
          profile_code = profile$profile_code[[1]],
          active = TRUE
        )
        parsed <- addDiscData_location_match(
          parsed,
          request$locations,
          location_mappings,
          project_id = request$location_project_id
        )
        parsed <- addDiscData_apply_workbook_sample_metadata(
          parsed,
          request$sample_types,
          request$locations,
          request$media,
          exclusion_report$preprocessing
        )
        parsed <- addDiscData_apply_mappings(
          parsed,
          con,
          profile_code = profile$profile_code[[1]],
          preprocessing = exclusion_report$preprocessing
        )
        parsed <- parsed[names(addDiscData_empty_table())]
        attr(parsed, "analyte_exclusions") <- exclusion_report
        if (
          !identical(
            mapping_snapshot,
            addDiscData_mapping_snapshot(con, profile, options = upload_options)
          )
        ) {
          stop(
            "The parser settings or mappings changed while preparing the preview. Parse the workbook again."
          )
        }
      }
      list(
        ok = TRUE,
        saved = TRUE,
        request = request,
        parsed = parsed,
        mapping_snapshot = mapping_snapshot
      )
    },
    error = function(e) {
      list(
        ok = FALSE,
        saved = saved,
        request = request,
        message = conditionMessage(e)
      )
    }
  )
}

addDiscData_run_location_create <- function(request) {
  config <- request$config
  con <- YGwater::AquaConnect(
    name = config$dbName,
    host = config$dbHost,
    port = config$dbPort,
    username = config$dbUser,
    password = config$dbPass,
    silent = TRUE
  )
  if (is.null(con)) {
    stop("Could not connect to the dev AquaCache database.")
  }
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  location_rows <- request$location_rows
  latitude <- location_rows$latitude
  longitude <- location_rows$longitude
  elevation_details <- lapply(seq_len(nrow(location_rows)), function(i) {
    tryCatch(
      AquaCache::get_elevation(
        lat = latitude[[i]],
        lon = longitude[[i]],
        details = TRUE
      ),
      error = function(e) NULL
    )
  })
  elevation_available <- vapply(
    elevation_details,
    function(details) {
      if (!is.list(details)) {
        return(FALSE)
      }
      elevation <- suppressWarnings(as.numeric(details$elevation))
      vertical_datum <- details$vertical_datum
      length(elevation) == 1L &&
        is.finite(elevation) &&
        length(vertical_datum) == 1L &&
        !is.na(vertical_datum) &&
        nzchar(trimws(as.character(vertical_datum)))
    },
    logical(1)
  )
  elevation_fallback <- !elevation_available
  location_rows$conversion_m <- ifelse(elevation_fallback, 0, NA_real_)
  location_rows$from_datum_id <- NA_integer_
  location_rows$to_datum_id <- NA_integer_
  location_rows$elevation_details <- I(elevation_details)

  active <- FALSE
  tryCatch(
    {
      active <- AquaCache::dbTransBegin(con)
      tryCatch(
        {
          # Save supplied codes first so automatic generation sees them.
          # Restore the request order for the source mappings and memberships.
          needs_code <- !addDiscData_present(location_rows$location_code)
          code_batches <- split(seq_len(nrow(location_rows)), needs_code)
          added <- do.call(
            rbind,
            lapply(code_batches, function(rows) {
              batch <- location_rows[rows, , drop = FALSE]
              if (needs_code[rows[[1L]]]) {
                batch$location_code <- tryCatch(
                  AquaCache::generateACLocationCode(
                    latitude = batch$latitude,
                    longitude = batch$longitude,
                    location_type = batch$location_type,
                    con = con,
                    ask = FALSE
                  ),
                  error = function(e) {
                    stop(
                      "Could not auto-generate location codes. ",
                      conditionMessage(e),
                      " Enter a Location code for each affected row, or clear Create location to skip it, then try again.",
                      call. = FALSE
                    )
                  }
                )
              }
              AquaCache::addACLocation(con = con, df = batch)
            })
          )
          added <- added[
            order(unlist(code_batches, use.names = FALSE)),
            ,
            drop = FALSE
          ]
          for (i in seq_along(request$sources)) {
            if (length(request$networks[[i]]) > 1L) {
              for (network_id in request$networks[[i]][-1L]) {
                DBI::dbExecute(
                  con,
                  "INSERT INTO public.locations_networks (location_id, network_id) VALUES ($1, $2)",
                  params = list(added$location_id[[i]], network_id)
                )
              }
            }
            if (length(request$projects[[i]]) > 1L) {
              for (project_id in request$projects[[i]][-1L]) {
                DBI::dbExecute(
                  con,
                  "INSERT INTO public.locations_projects (location_id, project_id) VALUES ($1, $2)",
                  params = list(added$location_id[[i]], project_id)
                )
              }
            }
          }
          create_mapping <- request$create_mapping
          if (is.null(create_mapping)) {
            create_mapping <- rep(TRUE, length(request$sources))
          }
          mapping_rows <- data.frame(
            project_id = if (is.null(request$location_project_id)) {
              NA_integer_
            } else {
              request$location_project_id
            },
            source_location_code = request$sources,
            source_location_name = request$sources,
            location_id = as.integer(added$location_id),
            stringsAsFactors = FALSE
          )
          if (any(create_mapping)) {
            AquaCache::upsertImportLocationMappings(
              con = con,
              source_code = request$profile$source_code[[1]],
              profile_code = request$profile$profile_code[[1]],
              mappings = mapping_rows[create_mapping, , drop = FALSE]
            )
          }
          if (active) {
            DBI::dbExecute(con, "COMMIT")
          }
          active <- FALSE
          list(
            ok = TRUE,
            added = added,
            profile = request$profile,
            names = request$names,
            sources = request$sources,
            path = request$path,
            location_project_id = request$location_project_id,
            create_mapping = create_mapping,
            elevation_fallback = elevation_fallback
          )
        },
        error = function(e) {
          if (active) {
            try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
            active <- FALSE
          }
          stop(e)
        }
      )
    },
    error = function(e) {
      list(ok = FALSE, message = conditionMessage(e))
    }
  )
}

addDiscData_preview_result_indices <- function(rows, removed_samples = NULL) {
  which(
    !(rows$source_code %in% "YGwater-manual" & is.na(rows$parameter_id)) &
      !rows$sample_key %in% removed_samples &
      is.na(rows$preview_removed_result_key)
  )
}

addDiscData_preview_row_label <- function(rows) {
  rows <- sort(unique(rows))
  paste(
    if (length(rows) == 1L) "row" else "rows",
    paste(rows, collapse = ", ")
  )
}

# Account for explicit removals, unmapped workbook results and skipped flags.
# Included results still have to pass scientific and sample validation.
addDiscData_upload_plan <- function(
  rows,
  sample_key = NULL,
  removed_samples = NULL,
  field_result_type_ids = NULL
) {
  rows <- data.table::as.data.table(data.table::copy(rows))
  file_rows <- addDiscData_present(rows$source_code) &
    rows$source_code != "YGwater-manual"
  missing_parameter <- is.na(rows$parameter_id) |
    !addDiscData_present(rows$parameter_id)
  shells <- rows$source_code %in% "YGwater-manual" & missing_parameter
  removed_sample <- !shells & rows$sample_key %in% removed_samples
  removed_result <- !shells &
    !removed_sample &
    !is.na(rows$preview_removed_result_key)
  removed <- removed_sample | removed_result
  excluded_sample <- !shells &
    !removed &
    !is.null(sample_key) &
    !rows$sample_key %in% sample_key
  skipped <- !shells &
    !removed &
    !excluded_sample &
    rows$result_flag_action %in% "skip_result"
  unmapped <- !shells &
    !removed &
    !excluded_sample &
    !skipped &
    file_rows &
    missing_parameter
  omitted <- removed | excluded_sample | skipped | unmapped
  keep <- !shells & !omitted
  reason <- rep(NA_character_, nrow(rows))
  reason[unmapped] <- "No AquaCache parameter mapping"
  reason[skipped] <- "Skipped by result-flag mapping"
  reason[excluded_sample] <- "Sample excluded from this upload"
  reason[removed_sample] <- "Sample removed from the preview"
  reason[removed_result] <- "Result removed from the preview"
  omissions <- data.table::data.table(
    source = rows$source_code[omitted],
    parameter_code = rows$source_parameter_code[omitted],
    parameter_name = rows$source_parameter_name[omitted],
    unit = rows$source_unit[omitted],
    reason = reason[omitted]
  )[,
    .(results = .N),
    by = c("source", "parameter_code", "parameter_name", "unit", "reason")
  ]
  data.table::setorderv(
    omissions,
    c("reason", "source", "parameter_code", "unit")
  )
  sample_keys <- unique(as.character(rows$sample_key[!shells]))
  included_keys <- unique(as.character(rows$sample_key[keep]))
  omitted_keys <- setdiff(sample_keys, included_keys)
  omitted_samples <- unique(rows[
    sample_key %in% omitted_keys,
    .(sample_key, source_code, source_sample_id)
  ])
  # Field results can inherit lab metadata from workbook columns or defaults.
  # Clear it before checking conflicts because lab_id is part of the result key.
  rows[
    keep & result_type_id %in% field_result_type_ids,
    `:=`(
      lab_id = NA_integer_,
      lab_report_no = NA_character_,
      lab_sample_no = NA_character_
    )
  ]
  list(
    df = as.data.frame(rows[keep]),
    preview_indices = which(keep),
    omissions = as.data.frame(omissions),
    total_results = sum(!shells),
    included_results = sum(keep),
    omitted_results = sum(omitted),
    preview_removed_results = sum(removed),
    unmapped_results = sum(unmapped),
    sample_excluded_results = sum(excluded_sample),
    flag_skipped_results = sum(skipped),
    total_samples = length(sample_keys),
    included_samples = length(included_keys),
    omitted_samples = as.data.frame(omitted_samples)
  )
}

# Capture current parser settings, both mapping scopes and upload options so
# a preview cannot be uploaded after its configuration has changed.
addDiscData_mapping_snapshot <- function(
  con,
  profile,
  lock = FALSE,
  options = list()
) {
  if (isTRUE(lock)) {
    source_id <- profile$import_source_id[[1]]
    for (scope in c("source", as.character(profile$import_profile_id[[1]]))) {
      DBI::dbGetQuery(
        con,
        "SELECT pg_advisory_xact_lock(hashtextextended($1,0))",
        params = list(paste(source_id, scope, sep = ":"))
      )
    }
  }
  snapshot <- AquaCache::getImportConfigurationSnapshot(
    con,
    source_code = profile$source_code[[1]],
    profile_code = profile$profile_code[[1]],
    options = options
  )
  adapter <- addDiscData_preprocessor(
    snapshot$profile$validation_rules$preprocessor_id
  )
  if (!is.null(adapter)) {
    snapshot$preprocessor <- list(id = adapter$id, version = adapter$version)
  }
  snapshot
}

# Read the parser and its configuration snapshot together. The UI's profile
# list may predate another session's edits, so reconstruct the parser row from
# the snapshot itself. Keep JSON fields as list columns, matching getImportProfiles().
# Workers carry this snapshot back with their parsed rows; it must still match
# the database before those rows can become an uploadable preview.
addDiscData_preview_configuration <- function(con, profile, options = list()) {
  snapshot <- addDiscData_mapping_snapshot(con, profile, options = options)
  if (!length(snapshot$profile)) {
    stop(
      "The selected workbook format is no longer available. Reload the workbook formats."
    )
  }
  current_profile <- addDiscData_empty_profiles()[NA_integer_, , drop = FALSE]
  for (name in intersect(names(current_profile), names(snapshot$profile))) {
    value <- snapshot$profile[[name]]
    if (is.list(current_profile[[name]])) {
      current_profile[[name]] <- I(list(value))
    } else if (!is.null(value)) {
      current_profile[[name]] <- value
    }
  }
  # Keep the saved profile intact in the snapshot. Only the worker's copy
  # uses the selected offset, including during mapping-driven reparses.
  current_profile$timezone <- addDiscData_workbook_timezone(current_profile, options$workbook_timezone)
  list(profile = current_profile, snapshot = snapshot)
}

addDiscData_result_params <- function(df, j, sample_id, import_run_id) {
  list(
    sample_id = sample_id,
    result_type_id = as.integer(df$result_type_id[[j]]),
    parameter_id = as.integer(df$parameter_id[[j]]),
    protocol_method_id = addDiscData_int(df$protocol_method_id[[j]]),
    sample_fraction_id = addDiscData_int(df$sample_fraction_id[[j]]),
    result = addDiscData_num(df$result[[j]]),
    result_condition_id = addDiscData_int(df$result_condition_id[[j]]),
    result_condition_value = addDiscData_num(df$result_condition_value[[j]]),
    result_value_type_id = addDiscData_int(df$result_value_type_id[[j]]),
    reporting_basis_id = addDiscData_int(df$reporting_basis_id[[j]]),
    lab_id = addDiscData_int(df$lab_id[[j]]),
    analysis_datetime = if (is.na(df$analysis_datetime[[j]])) {
      as.POSIXct(NA)
    } else {
      as.POSIXct(df$analysis_datetime[[j]], tz = "UTC")
    },
    lab_report_no = addDiscData_optional_text(df$lab_report_no[[j]]),
    lab_sample_no = addDiscData_optional_text(df$lab_sample_no[[j]]),
    grade_type_id = addDiscData_int(df$grade_type_id[[j]]),
    approval_type_id = addDiscData_int(df$approval_type_id[[j]]),
    matrix_state_id = as.integer(df$matrix_state_id[[j]]),
    no_source_update = isTRUE(df$result_no_source_update[[j]]),
    note = df$note[[j]],
    result_speciation_id = addDiscData_int(df$result_speciation_id[[j]]),
    result_target_id = addDiscData_int(df$result_target_id[[j]]),
    endpoint_mode = addDiscData_optional_text(df$endpoint_mode[[j]]),
    endpoint_ph = addDiscData_num(df$endpoint_ph[[j]]),
    analysis_conditions = AquaCache::normalizeAnalysisConditions(
      df$analysis_conditions[[j]]
    ),
    import_run_id = addDiscData_int(import_run_id)
  )
}

# This must use the same nullable analytical identity as the database unique
# index. Field and lab results for the same parameter have different identities.
addDiscData_result_identity <- function() {
  c(
    "sample_id",
    "parameter_id",
    "result_type_id",
    "matrix_state_id",
    "sample_fraction_id",
    "result_value_type_id",
    "reporting_basis_id",
    "result_speciation_id",
    "result_target_id",
    "endpoint_mode",
    "endpoint_ph",
    "analysis_conditions",
    "protocol_method_id",
    "lab_id",
    "analysis_datetime"
  )
}

# The preview already has the lookup tables needed to label these columns.
addDiscData_stored_result_fields <- function() {
  c(
    setdiff(addDiscData_result_identity(), "sample_id"),
    "result",
    "result_condition_id",
    "result_condition_value",
    "lab_report_no",
    "lab_sample_no",
    "grade_type_id",
    "approval_type_id",
    "note"
  )
}

addDiscData_read_stored_results <- function(
  con,
  sample_id,
  check_dependencies
) {
  protected <- if (check_dependencies) {
    "r.no_source_update
      OR EXISTS (SELECT 1 FROM discrete.result_aggregations a WHERE a.result_id = r.result_id)
      OR EXISTS (SELECT 1 FROM discrete.result_components c WHERE c.result_id = r.result_id)"
  } else {
    "TRUE"
  }
  rows <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT r.result_id, r.sample_id, r.xmin::text AS stored_version,
              (",
      protected,
      ") AS protected, ",
      paste(paste0("r.", addDiscData_stored_result_fields()), collapse = ", "),
      " FROM discrete.results r
        WHERE r.sample_id = $1 ORDER BY r.result_id"
    ),
    params = list(sample_id)
  )
  # RPostgres tags jsonb columns with pq_jsonb. The workbook preview and
  # result editor use JSON text for the same field.
  rows$analysis_conditions <- as.character(rows$analysis_conditions)
  rows
}

addDiscData_apply_stored_result_changes <- function(con, changes, df) {
  versions <- character()
  removals <- vapply(
    changes,
    function(change) is.null(change$new_values),
    logical(1)
  )
  for (change in c(changes[removals], changes[!removals])) {
    if (
      !any(
        df$sample_key %in%
          change$sample_key &
          df$existing_sample_id %in% change$sample_id
      )
    ) {
      stop(
        "A stored result no longer belongs to an included sample.",
        call. = FALSE
      )
    }
    params <- list(change$result_id, change$sample_id, change$stored_version)
    predicate <- " WHERE r.result_id = $1 AND r.sample_id = $2
      AND r.xmin::text = $3 AND NOT r.no_source_update
      AND NOT EXISTS (SELECT 1 FROM discrete.result_aggregations a WHERE a.result_id = r.result_id)
      AND NOT EXISTS (SELECT 1 FROM discrete.result_components c WHERE c.result_id = r.result_id)"
    if (is.null(change$new_values)) {
      sql <- paste0("DELETE FROM discrete.results r", predicate)
    } else {
      fields <- intersect(
        addDiscData_stored_result_fields(),
        names(change$new_values)
      )
      cols <- paste(fields, collapse = ", ")
      sql <- paste0(
        "UPDATE discrete.results r SET (",
        cols,
        ") =
          (SELECT ",
        cols,
        " FROM jsonb_populate_record(
             r, CASE WHEN $4::jsonb ? 'analysis_conditions'
                     THEN jsonb_set($4::jsonb, '{analysis_conditions}',
                                    ($4::jsonb->>'analysis_conditions')::jsonb)
                     ELSE $4::jsonb END))",
        predicate
      )
      params[[4L]] <- jsonlite::toJSON(
        change$new_values,
        auto_unbox = TRUE,
        na = "null",
        digits = NA,
        POSIXt = "ISO8601"
      )
    }
    changed <- DBI::dbGetQuery(
      con,
      paste0(sql, " RETURNING r.xmin::text AS version"),
      params = params
    )
    if (nrow(changed) != 1L) {
      stop(
        sprintf(
          "AquaCache result %s changed or can no longer be edited or removed. Reload its sample and review the result.",
          change$result_id
        ),
        call. = FALSE
      )
    }
    if (!is.null(change$new_values)) {
      versions[as.character(change$result_id)] <- changed$version[[1L]]
    }
  }
  versions
}

addDiscData_find_result_conflicts <- function(con, df, stored_changes = NULL) {
  linked <- which(!is.na(df$existing_sample_id))
  if (!length(linked)) {
    return(data.frame())
  }
  identity <- addDiscData_result_identity()
  reference_fields <- c("lab_sample_no", "lab_report_no", "note")
  value_fields <- c(
    "result",
    "result_condition_id",
    "result_condition_value",
    "grade_type_id",
    "approval_type_id"
  )
  incoming <- df[
    linked,
    c(setdiff(identity, "sample_id"), value_fields, reference_fields)
  ]
  incoming$sample_id <- df$existing_sample_id[linked]
  incoming$endpoint_mode <- addDiscData_optional_text(incoming$endpoint_mode)
  incoming$analysis_datetime <- format(
    incoming$analysis_datetime,
    "%Y-%m-%dT%H:%M:%OS6Z",
    tz = "UTC"
  )
  incoming$analysis_conditions <- vapply(
    incoming$analysis_conditions,
    AquaCache::normalizeAnalysisConditions,
    character(1)
  )
  key <- sub("^analysis_conditions$", "analysis_conditions_key", identity)
  compare <- setdiff(key, c("sample_id", "parameter_id", "analysis_datetime"))
  # Compare the stored scientific values and metadata after PostgreSQL has cast
  # the upload to the table's types. Blank notes and lab references are absent.
  payload <- paste0(
    "jsonb_build_array(",
    paste(
      c(
        paste0("r.", value_fields),
        sprintf(
          "CASE WHEN btrim(r.%1$s) <> '' THEN r.%1$s END",
          reference_fields
        )
      ),
      collapse = ", "
    ),
    ")"
  )
  stored_cte <- ""
  stored_table <- "discrete.results"
  stored_version <- "r.xmin::text"
  query_params <- list(jsonlite::toJSON(
    incoming,
    dataframe = "rows",
    na = "null",
    digits = NA
  ))
  if (length(stored_changes)) {
    staged <- lapply(unname(stored_changes), function(change) {
      list(result_id = change$result_id, new_values = change$new_values)
    })
    query_params[[2L]] <- jsonlite::toJSON(
      staged,
      auto_unbox = TRUE,
      null = "null",
      na = "null",
      digits = NA,
      POSIXt = "ISO8601"
    )
    stored_cte <- ", staged AS (
         SELECT * FROM jsonb_to_recordset($2::jsonb)
           AS s(result_id integer, new_values jsonb)
       ), stored AS (
         SELECT r.*, r.xmin::text AS stored_version,
                r.analysis_conditions_key AS comparison_conditions_key
           FROM discrete.results r
          WHERE r.sample_id IN (SELECT sample_id FROM grouped)
            AND NOT EXISTS (SELECT 1 FROM staged s WHERE s.result_id = r.result_id)
         UNION ALL
         SELECT r.*, original.xmin::text AS stored_version,
                discrete.analysis_conditions_key(r.analysis_conditions) AS comparison_conditions_key
           FROM staged s
           JOIN discrete.results original USING (result_id)
           CROSS JOIN LATERAL jsonb_populate_record(
             original, CASE WHEN s.new_values ? 'analysis_conditions'
                            THEN jsonb_set(s.new_values, '{analysis_conditions}',
                                           (s.new_values->>'analysis_conditions')::jsonb)
                            ELSE s.new_values END
           ) r
          WHERE s.new_values IS NOT NULL
       )"
    stored_table <- "stored"
    stored_version <- "r.stored_version"
  }
  compare_stored <- compare
  if (length(stored_changes)) {
    compare_stored[compare_stored == "analysis_conditions_key"] <-
      "comparison_conditions_key"
  }
  conflicts <- DBI::dbGetQuery(
    con,
    paste0(
      "WITH incoming AS (
         SELECT j.position, ",
      paste0("r.", setdiff(key, "analysis_conditions_key"), collapse = ", "),
      ", ",
      payload,
      " AS payload",
      ", discrete.analysis_conditions_key((j.payload->>'analysis_conditions')::jsonb)
           AS analysis_conditions_key
           FROM jsonb_array_elements($1::jsonb) WITH ORDINALITY AS j(payload, position)
           CROSS JOIN LATERAL jsonb_populate_record(NULL::discrete.results, j.payload) r
       ), grouped AS (
         SELECT *, min(position) OVER analytical_key AS conflict_group,
                first_value(payload) OVER (analytical_key ORDER BY position) AS first_payload,
                count(*) OVER analytical_key AS incoming_count
           FROM incoming WINDOW analytical_key AS (PARTITION BY ",
      paste(key, collapse = ", "),
      ")
       )",
      stored_cte,
      ", matches AS (
       SELECT i.position::integer AS upload_row, i.conflict_group::integer AS conflict_group,
              r.result_id AS stored_id, ",
      stored_version,
      " AS stored_version,
              r.result AS stored_value, r.result_condition_id AS stored_condition,
              r.result_condition_value AS stored_limit, r.lab_sample_no AS stored_lab_sample,
              r.lab_report_no AS stored_lab_report, r.note AS stored_note,
              r.grade_type_id AS stored_grade, r.approval_type_id AS stored_approval,
              r.analysis_datetime AS stored_analysis_datetime,
              (r.result_id IS NOT NULL AND r.analysis_datetime IS DISTINCT FROM i.analysis_datetime)
                AS analysis_time_variant,
              i.payload = CASE WHEN r.result_id IS NULL THEN i.first_payload ELSE ",
      payload,
      " END AS same_payload,
              (r.result_id IS NULL OR (has_table_privilege('discrete.results', 'UPDATE')
                AND r.no_source_update IS FALSE
                AND has_table_privilege('discrete.result_aggregations', 'SELECT')
                AND has_table_privilege('discrete.result_components', 'SELECT')
              )) AS can_use_incoming
         FROM grouped i
         JOIN discrete.result_types t ON t.result_type_id = i.result_type_id
         LEFT JOIN ",
      stored_table,
      " r ON r.sample_id = i.sample_id
          AND r.parameter_id = i.parameter_id
          AND ROW(",
      paste0("r.", compare_stored, collapse = ", "),
      ")
              IS NOT DISTINCT FROM ROW(",
      paste0("i.", compare, collapse = ", "),
      ")
          AND (r.analysis_datetime IS NOT DISTINCT FROM i.analysis_datetime
               OR lower(btrim(t.result_type)) = 'field')
        WHERE i.incoming_count > 1 OR r.result_id IS NOT NULL
       ), preferred AS (
         SELECT *, bool_or(stored_id IS NOT NULL AND NOT analysis_time_variant)
                     OVER (PARTITION BY conflict_group) AS has_exact_match
           FROM matches
       )
       SELECT upload_row, conflict_group, stored_id, stored_version, stored_value, stored_condition,
              stored_limit, stored_lab_sample, stored_lab_report, stored_note, stored_grade,
              stored_approval, stored_analysis_datetime, analysis_time_variant, can_use_incoming,
              bool_and(same_payload AND NOT analysis_time_variant)
                OVER (PARTITION BY conflict_group) AS identical_duplicate
         FROM preferred
        WHERE NOT (has_exact_match AND analysis_time_variant)
        ORDER BY upload_row, stored_id"
    ),
    params = query_params
  )
  if (!nrow(conflicts)) {
    return(conflicts)
  }
  conflicts$upload_row <- linked[conflicts$upload_row]
  # A timestamp variant may be added, but replacing a result that also has an
  # exact incoming match would invalidate the decision made for that match.
  exact_ids <- conflicts$stored_id[!conflicts$analysis_time_variant]
  conflicts$can_use_incoming[
    conflicts$analysis_time_variant & conflicts$stored_id %in% exact_ids
  ] <- FALSE
  replaceable <- unique(conflicts$stored_id[
    !is.na(conflicts$stored_id) &
      conflicts$can_use_incoming &
      !conflicts$identical_duplicate
  ])
  if (length(replaceable)) {
    aggregates <- DBI::dbGetQuery(
      con,
      "SELECT result_id FROM discrete.result_aggregations WHERE result_id = ANY($1::integer[])
       UNION
       SELECT result_id FROM discrete.result_components WHERE result_id = ANY($1::integer[])",
      params = list(paste0("{", paste(replaceable, collapse = ","), "}"))
    )
    conflicts$can_use_incoming[
      conflicts$stored_id %in% aggregates$result_id
    ] <- FALSE
  }
  conflicts
}

# Share the available choices between the dialog and worker. Incoming rows in
# a group share a database key. Stored timestamp variants have separate keys.
addDiscData_result_conflict_options <- function(group) {
  allowed <- unique(group[
    which(group$can_use_incoming),
    c("upload_row", "stored_id"),
    drop = FALSE
  ])
  variant <- isTRUE(group$analysis_time_variant[1L])
  unchanged <- c(
    if (any(!is.na(group$stored_id))) 0L,
    if (variant) unique(group$upload_row)
  )
  changed <- if (variant && nrow(allowed)) {
    paste(allowed$upload_row, allowed$stored_id, sep = ":")
  } else {
    as.character(allowed$upload_row)
  }
  list(
    choice = c(as.character(unchanged), changed),
    upload_row = c(unchanged, allowed$upload_row),
    stored_id = c(rep(NA_integer_, length(unchanged)), allowed$stored_id)
  )
}

addDiscData_resolve_result_conflicts <- function(conflicts, choices) {
  if (!nrow(conflicts)) {
    return(list(
      skip = integer(),
      replace = conflicts,
      kept_existing = 0L,
      identical_skipped = 0L,
      identical_stored = conflicts
    ))
  }
  groups <- split(conflicts, conflicts$conflict_group)
  automatic <- vapply(
    groups,
    function(g) isTRUE(g$identical_duplicate[1L]),
    logical(1)
  )
  manual_groups <- groups[!automatic]
  selected <- as.character(choices[names(manual_groups)])
  if (length(selected) != length(manual_groups) || anyNA(selected)) {
    stop("Choose which result to keep for each conflict.", call. = FALSE)
  }
  automatic_keep <- vapply(
    groups[automatic],
    function(g) {
      if (any(!is.na(g$stored_id))) 0L else g$upload_row[[1L]]
    },
    integer(1)
  )
  manual_keep <- integer(length(manual_groups))
  replacements <- integer(length(manual_groups))
  for (i in seq_along(manual_groups)) {
    group <- manual_groups[[i]]
    options <- addDiscData_result_conflict_options(group)
    option <- match(selected[[i]], options$choice)
    if (is.na(option)) {
      stop("Choose an available result for each conflict.", call. = FALSE)
    }
    incoming <- options$upload_row[[option]]
    stored <- options$stored_id[[option]]
    manual_keep[[i]] <- incoming
    if (!is.na(stored)) {
      replacements[[i]] <- which(
        conflicts$upload_row == incoming & conflicts$stored_id == stored
      )
    }
  }
  replace <- conflicts[replacements, , drop = FALSE]
  if (anyDuplicated(replace$stored_id)) {
    stop(
      "Choose at most one replacement for each stored result. You can add other readings separately.",
      call. = FALSE
    )
  }
  kept_stored <- unique(unlist(lapply(manual_groups, `[[`, "stored_id")))
  list(
    skip = setdiff(conflicts$upload_row, c(automatic_keep, manual_keep)),
    replace = replace,
    kept_existing = length(setdiff(
      kept_stored[!is.na(kept_stored)],
      replace$stored_id
    )),
    identical_skipped = sum(vapply(groups[automatic], nrow, integer(1))) -
      sum(automatic_keep != 0L),
    identical_stored = conflicts[
      which(conflicts$identical_duplicate & !is.na(conflicts$stored_id)),
      ,
      drop = FALSE
    ]
  )
}

addDiscData_result_conflict_message <- function(
  request,
  row,
  sample_lookup,
  result_params,
  con
) {
  df <- request$df
  identity_columns <- addDiscData_result_identity()
  identity <- result_params[identity_columns]
  previous <- seq_len(row - 1L)
  matching_keys <- names(sample_lookup)[
    unlist(sample_lookup) == identity$sample_id
  ]
  candidates <- previous[
    df$sample_key[previous] %in%
      matching_keys &
      df$parameter_id[previous] %in% identity$parameter_id
  ]
  # Recheck earlier preview rows after rollback. Their result IDs never committed.
  matching_rows <- candidates[vapply(
    candidates,
    function(index) {
      candidate <- addDiscData_result_params(
        df,
        index,
        identity$sample_id,
        NULL
      )
      identical(candidate[identity_columns], identity)
    },
    logical(1)
  )]
  matching_row <- addDiscData_first(matching_rows, NA_integer_)
  matching_result_id <- NA_integer_
  if (is.na(matching_row) && !is.na(df$existing_sample_id[[row]])) {
    # The caller may be unable to read the other result under database privileges.
    counterpart <- tryCatch(
      DBI::dbGetQuery(
        con,
        "SELECT result_id FROM discrete.results
         WHERE sample_id = $1 AND parameter_id = $2
           AND ROW(result_type_id, matrix_state_id, sample_fraction_id,
                   result_value_type_id, reporting_basis_id, result_speciation_id,
                   result_target_id, endpoint_mode, endpoint_ph, analysis_conditions_key,
                   protocol_method_id, lab_id, analysis_datetime)
               IS NOT DISTINCT FROM
               ROW($3::integer, $4::integer, $5::integer, $6::integer, $7::integer,
                   $8::integer, $9::integer, $10::text, $11::numeric,
                   discrete.analysis_conditions_key($12::jsonb), $13::integer,
                   $14::integer, $15::timestamptz)",
        params = unname(identity)
      )$result_id,
      error = function(e) NA_integer_
    )
    matching_result_id <- addDiscData_first(counterpart, NA_integer_)
  }
  describe <- function(index) {
    sample_row <- request$sample_preview_rows[index]
    result_row <- request$result_preview_rows[index]
    sample <- df$source_sample_id[[index]]
    source_row <- df$source_row_number[[index]]
    analyte <- df$source_parameter_name[[index]]
    code <- df$source_parameter_code[[index]]
    paste0(
      if (addDiscData_present(sample)) {
        sprintf("sample %s", sample)
      } else {
        "sample"
      },
      if (length(sample_row) && !is.na(sample_row)) {
        sprintf(" (sample row %s)", sample_row)
      },
      if (length(result_row) && !is.na(result_row)) {
        sprintf(", result row %s", result_row)
      },
      if (!is.na(source_row)) sprintf(", source file row %s", source_row),
      if (addDiscData_present(analyte)) {
        sprintf(", source analyte '%s'", analyte)
      },
      if (addDiscData_present(code) && !identical(code, analyte)) {
        sprintf(
          if (addDiscData_present(analyte)) " [%s]" else ", source analyte %s",
          code
        )
      }
    )
  }
  parameter <- addDiscData_first(request$result_parameter_names[row])
  if (!addDiscData_present(parameter)) {
    parameter <- sprintf("ID %s", df$parameter_id[[row]])
  }
  conflict <- if (!is.na(matching_row)) {
    paste0(describe(matching_row), " in this upload")
  } else if (!is.na(matching_result_id)) {
    sprintf(
      "AquaCache result %s on sample %s",
      matching_result_id,
      df$existing_sample_id[[row]]
    )
  } else if (!is.na(df$existing_sample_id[[row]])) {
    sprintf(
      "another result on AquaCache sample %s",
      df$existing_sample_id[[row]]
    )
  } else {
    "another result for this sample in the upload"
  }
  paste0(
    "The result for ",
    describe(row),
    " conflicts with ",
    conflict,
    ". Both use the same AquaCache parameter (",
    parameter,
    ") and analytical details. Nothing was uploaded. ",
    if (is.na(df$existing_sample_id[[row]])) {
      "Review the parameter and analysis details in the preview."
    } else {
      "Review the upload again to choose which result to keep."
    }
  )
}

addDiscData_run_upload <- function(request) {
  if (
    !is.null(request$upload_coverage) &&
      request$upload_coverage$omitted_result_rows > 0L &&
      !isTRUE(request$partial_upload_acknowledged)
  ) {
    return(list(
      ok = FALSE,
      message = "Acknowledge the omitted workbook results before uploading."
    ))
  }
  config <- request$config
  con <- YGwater::AquaConnect(
    name = config$dbName,
    host = config$dbHost,
    port = config$dbPort,
    username = config$dbUser,
    password = config$dbPass,
    silent = TRUE
  )
  if (is.null(con)) {
    stop("Could not connect to the dev AquaCache database.")
  }
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  active <- FALSE
  inserting_result <- FALSE
  tryCatch(
    {
      DBI::dbExecute(con, "BEGIN")
      active <- TRUE

      df <- request$df
      candidates <- addDiscData_unlinked_sample_candidates(
        con,
        df,
        addDiscData_int(request$field_visit_id)
      )
      if (
        (nrow(candidates) || !is.null(request$approved_sample_matches)) &&
          !identical(candidates, request$approved_sample_matches)
      ) {
        stop(
          "Possible sample matches have changed. Review the upload again before creating new samples.",
          call. = FALSE
        )
      }
      changes <- request$stored_result_changes
      conflicts <- addDiscData_find_result_conflicts(con, df, changes)
      if (
        (nrow(conflicts) || !is.null(request$approved_result_conflicts)) &&
          !identical(conflicts, request$approved_result_conflicts)
      ) {
        stop(
          "Conflicting results have changed. Review the upload again before saving results.",
          call. = FALSE
        )
      }
      resolutions <- addDiscData_resolve_result_conflicts(
        conflicts,
        request$result_conflict_choices
      )
      versions <- addDiscData_apply_stored_result_changes(con, changes, df)
      # The conflict review used the projected values and original row versions.
      # Subsequent operations in this transaction use the versions we just wrote.
      for (name in c("replace", "identical_stored")) {
        rows <- resolutions[[name]]
        indices <- match(as.character(rows$stored_id), names(versions))
        changed <- !is.na(indices)
        if (any(changed)) {
          rows$stored_version[changed] <- unname(versions[indices[changed]])
          resolutions[[name]] <- rows
        }
      }

      default_document_type <- function() {
        type <- DBI::dbGetQuery(
          con,
          "SELECT document_type_en
           FROM files.document_types
           ORDER BY
             CASE WHEN document_type_id = 1 THEN 0 ELSE 1 END,
             document_type_en
           LIMIT 1;"
        )
        if (!nrow(type)) {
          stop("No document types are available for uploaded documents.")
        }
        type$document_type_en[[1]]
      }

      insert_document <- function(file) {
        YGwater:::with_heif_upload_as_jpeg(
          file$datapath,
          function(upload_path) {
            is_heif <- tolower(tools::file_ext(file$name)) %in%
              c("heic", "heif")
            document_name <- if (is_heif) {
              paste0(tools::file_path_sans_ext(file$name), ".jpg")
            } else {
              file$name
            }
            document <- readBin(
              upload_path,
              "raw",
              as.integer(file.info(upload_path)$size)
            )
            existing <- DBI::dbGetQuery(
              con,
              "SELECT document_id, name
               FROM files.documents
               WHERE file_hash = md5(encode($1::bytea, 'hex'))
               LIMIT 1;",
              params = list(list(document))
            )
            if (nrow(existing)) {
              return(as.integer(existing$document_id[[1]]))
            }
            result <- AquaCache::insertACDocument(
              path = upload_path,
              name = document_name,
              type = default_document_type(),
              description = sprintf(
                "Uploaded %s from the discrete data upload workflow.",
                file$name
              ),
              tags = c("discrete sample", "discrete upload"),
              # The row is uncommitted until its linked samples determine the
              # final visibility below.
              share_with = "public_reader",
              geoms = NULL,
              con = con
            )
            as.integer(result$new_document_id)
          },
          extension = tools::file_ext(file$name)
        )
      }

      sample_document_fields <- DBI::dbListFields(
        con,
        DBI::Id(schema = "discrete", table = "sample_documents")
      )
      sample_document_has_link_source <-
        "link_source" %in% sample_document_fields

      link_sample_documents <- function(sample_id, document_ids) {
        document_ids <- unique(as.integer(document_ids))
        document_ids <- document_ids[!is.na(document_ids)]
        for (document_id in document_ids) {
          if (sample_document_has_link_source) {
            DBI::dbExecute(
              con,
              "INSERT INTO discrete.sample_documents (
                 sample_id,
                 document_id,
                 document_role,
                 link_source
               ) VALUES ($1, $2, 'supporting', 'addDiscData')
               ON CONFLICT (sample_id, document_id) DO NOTHING;",
              params = list(as.integer(sample_id), document_id)
            )
          } else {
            DBI::dbExecute(
              con,
              "INSERT INTO discrete.sample_documents (
                 sample_id,
                 document_id,
                 document_role
               ) VALUES ($1, $2, 'supporting')
               ON CONFLICT (sample_id, document_id) DO NOTHING;",
              params = list(as.integer(sample_id), document_id)
            )
          }
        }
        invisible(NULL)
      }

      doc_ids <- integer()
      if (!is.null(request$file)) {
        doc_ids <- c(doc_ids, insert_document(request$file))
      }
      if (length(request$attachments)) {
        for (file in request$attachments) {
          doc_ids <- c(doc_ids, insert_document(file))
        }
      }
      inserted_samples <- 0L
      reused_samples <- 0L
      updated_samples <- 0L
      inserted_results <- 0L
      replaced_results <- 0L
      sample_lookup <- list()
      samples <- unique(df[, c(
        "sample_key",
        "existing_sample_id",
        "existing_sample_version",
        names(addDiscData_sample_metadata()),
        "sample_group_id",
        "sample_no_source_update",
        "source_sample_id",
        "source_code"
      )])
      field_visit_id <- addDiscData_int(request$field_visit_id)
      samples$field_visit_id <- rep(NA_integer_, nrow(samples))
      if (!is.na(field_visit_id)) {
        visit <- DBI::dbGetQuery(
          con,
          "SELECT location_id, sub_location_id
           FROM field.field_visits
           WHERE field_visit_id = $1",
          params = list(field_visit_id)
        )
        if (!nrow(visit)) {
          stop(
            "The selected field visit is no longer available. Refresh the visit list and choose it again.",
            call. = FALSE
          )
        }
        invalid_location <- is.na(samples$location_id) |
          samples$location_id != visit$location_id[[1]]
        if (any(invalid_location)) {
          stop(
            "Every sample linked to a field visit must use the visit's location.",
            call. = FALSE
          )
        }
        if (!is.na(visit$sub_location_id[[1]])) {
          invalid_sub_location <- is.na(samples$sub_location_id) |
            samples$sub_location_id != visit$sub_location_id[[1]]
          if (any(invalid_sub_location)) {
            stop(
              "Every sample linked to this field visit must use the visit's sub-location.",
              call. = FALSE
            )
          }
        }
        samples$field_visit_id[] <- field_visit_id
      }
      df$field_visit_id <- samples$field_visit_id[
        match(df$sample_key, samples$sample_key)
      ]
      linked <- samples[
        !is.na(samples$existing_sample_id),
        c("existing_sample_id", "location_id")
      ]
      # A location change can change access to documents already linked to the
      # sample. Lock them with any incoming documents before locking samples.
      moved <- if (nrow(linked)) {
        DBI::dbGetQuery(
          con,
          "SELECT s.sample_id, sd.document_id
             FROM jsonb_to_recordset($1::jsonb) d(existing_sample_id integer, location_id integer)
             JOIN discrete.samples s ON s.sample_id = d.existing_sample_id
             LEFT JOIN discrete.sample_documents sd ON sd.sample_id = s.sample_id
            WHERE s.location_id IS DISTINCT FROM d.location_id",
          params = list(jsonlite::toJSON(
            linked,
            dataframe = "rows",
            na = "null"
          ))
        )
      }
      YGwater:::lock_sample_documents(con, c(doc_ids, moved$document_id))
      sample_insert_sql <- "INSERT INTO discrete.samples (
        location_id, sub_location_id, media_id, depth_height_m, datetime,
        target_datetime, collection_method_id, sample_type_id, sample_volume_ml,
        purge_volume_l, purge_time_min, flow_rate_l_min, wave_height_m, grade_type_id,
        approval_type_id, owner, contributor, commissioning_org_id, sampling_org_id,
        source_adapter_function, external_sample_id, import_source_id,
        no_source_update, note, share_with, field_visit_id
      ) VALUES (
        $1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13,
        $14, $15, $16, $17, $18, $19, $20, $21, $22, $23, $24, $25::text[], $26
      ) RETURNING sample_id"
      import_sources <- DBI::dbGetQuery(
        con,
        "SELECT import_source_id, source_code
         FROM discrete.import_sources"
      )
      samples$import_source_id <- import_sources$import_source_id[
        match(samples$source_code, import_sources$source_code)
      ]
      file_sample <- samples$source_code != "YGwater-manual"
      if (any(file_sample & is.na(samples$import_source_id))) {
        stop(
          "Every uploaded sample must resolve to a database import source.",
          call. = FALSE
        )
      }
      import_run_id <- NULL
      profile <- request$profile
      if (any(file_sample)) {
        if (is.null(profile) || !nrow(profile)) {
          stop("Choose a workbook format before uploading file samples.")
        }
        run_source_ids <- unique(samples$import_source_id[file_sample])
        if (length(run_source_ids) != 1L) {
          stop(
            "A file upload must resolve to exactly one import source.",
            call. = FALSE
          )
        }
        run_source_code <- import_sources$source_code[
          match(run_source_ids[[1]], import_sources$import_source_id)
        ]
        snapshot <- addDiscData_mapping_snapshot(
          con,
          profile,
          lock = TRUE,
          options = request$mapping_snapshot$upload_options
        )
        if (
          is.null(request$mapping_snapshot) ||
            !identical(snapshot, request$mapping_snapshot)
        ) {
          stop(
            "The parser settings or mappings changed after this preview. Parse the workbook again before uploading."
          )
        }
      }

      for (i in seq_len(nrow(samples))) {
        existing_sample_id <- addDiscData_int(samples$existing_sample_id[[i]])
        if (!is.na(existing_sample_id)) {
          moving <- existing_sample_id %in% moved$sample_id
          target <- DBI::dbGetQuery(
            con,
            paste0(
              "SELECT *, grade_type_id AS sample_grade_type_id,
                    approval_type_id AS sample_approval_type_id, note AS sample_note,
                    COALESCE(modified, created)::text AS sample_version
             FROM discrete.samples WHERE sample_id=$1 FOR ",
              if (moving) "UPDATE" else "NO KEY UPDATE"
            ),
            params = list(existing_sample_id)
          )
          if (
            nrow(target) != 1L ||
              !identical(
                target$sample_version[[1]],
                samples$existing_sample_version[[i]]
              )
          ) {
            stop(
              "An existing sample changed or is no longer available. Select it again before uploading.",
              call. = FALSE
            )
          }
          if (
            !is.na(field_visit_id) &&
              !identical(
                as.integer(target$field_visit_id[[1]]),
                as.integer(field_visit_id)
              )
          ) {
            stop(
              "An existing sample is not linked to the selected field visit. Link it in the field-visit editor first, or clear the visit selection.",
              call. = FALSE
            )
          }
          draft <- samples[i, , drop = FALSE]
          changed <- addDiscData_changed_sample_fields(target, draft)
          if (length(changed)) {
            if (
              any(c("location_id", "sub_location_id") %in% changed) &&
                !is.na(target$field_visit_id[[1L]])
            ) {
              visit <- DBI::dbGetQuery(
                con,
                "SELECT location_id, sub_location_id FROM field.field_visits WHERE field_visit_id=$1",
                params = list(target$field_visit_id[[1L]])
              )
              if (
                !nrow(visit) ||
                  !identical(
                    draft$location_id[[1L]],
                    visit$location_id[[1L]]
                  ) ||
                  (!is.na(visit$sub_location_id[[1L]]) &&
                    !identical(
                      draft$sub_location_id[[1L]],
                      visit$sub_location_id[[1L]]
                    ))
              ) {
                stop(
                  "The linked sample must use its field visit's location and any specified sub-location.",
                  call. = FALSE
                )
              }
            }
            columns <- sub(
              "^sample_(grade_type_id|approval_type_id|note)$",
              "\\1",
              changed
            )
            updated <- DBI::dbExecute(
              con,
              paste0(
                "UPDATE discrete.samples SET ",
                paste0(columns, " = $", seq_along(changed), collapse = ", "),
                " WHERE sample_id = $",
                length(changed) + 1L
              ),
              params = c(
                unname(as.list(draft[changed])),
                list(existing_sample_id)
              )
            )
            if (updated != 1L) {
              stop(
                "The linked sample could no longer be updated. Review the upload again.",
                call. = FALSE
              )
            }
            updated_samples <- updated_samples + 1L
          }
          sample_lookup[[samples$sample_key[[i]]]] <- existing_sample_id
          link_sample_documents(existing_sample_id, doc_ids)
          next
        }
        share_with <- request$sample_share_with[[
          as.character(samples$sample_key[[i]])
        ]]
        if (is.null(share_with) || !length(share_with)) {
          share_with <- "public_reader"
        }
        sid <- DBI::dbGetQuery(
          con,
          sample_insert_sql,
          params = list(
            as.integer(samples$location_id[[i]]),
            addDiscData_int(samples$sub_location_id[[i]]),
            as.integer(samples$media_id[[i]]),
            addDiscData_num(samples$depth_height_m[[i]]),
            as.POSIXct(samples$datetime[[i]], tz = "UTC"),
            as.POSIXct(samples$target_datetime[[i]], tz = "UTC"),
            as.integer(samples$collection_method_id[[i]]),
            as.integer(samples$sample_type_id[[i]]),
            addDiscData_num(samples$sample_volume_ml[[i]]),
            addDiscData_num(samples$purge_volume_l[[i]]),
            addDiscData_num(samples$purge_time_min[[i]]),
            addDiscData_num(samples$flow_rate_l_min[[i]]),
            addDiscData_num(samples$wave_height_m[[i]]),
            addDiscData_int(samples$sample_grade_type_id[[i]]),
            addDiscData_int(samples$sample_approval_type_id[[i]]),
            as.integer(samples$owner[[i]]),
            addDiscData_int(samples$contributor[[i]]),
            addDiscData_int(samples$commissioning_org_id[[i]]),
            addDiscData_int(samples$sampling_org_id[[i]]),
            if (file_sample[[i]]) "addDiscData" else NA_character_,
            if (file_sample[[i]]) {
              samples$source_sample_id[[i]]
            } else {
              NA_character_
            },
            addDiscData_int(samples$import_source_id[[i]]),
            isTRUE(samples$sample_no_source_update[[i]]),
            if (addDiscData_present(samples$sample_note[[i]])) {
              samples$sample_note[[i]]
            } else if (file_sample[[i]]) {
              paste("Imported source sample:", samples$source_sample_id[[i]])
            } else {
              NA_character_
            },
            share_with_to_array(share_with),
            addDiscData_int(samples$field_visit_id[[i]])
          )
        )$sample_id[[1]]
        link_sample_documents(sid, doc_ids)
        if (!is.na(samples$sample_group_id[[i]])) {
          DBI::dbExecute(
            con,
            "INSERT INTO discrete.sample_group_members (
               sample_group_id, sample_id, sequence_in_group
             ) VALUES ($1, $2, $3)",
            params = list(
              as.integer(samples$sample_group_id[[i]]),
              as.integer(sid),
              as.integer(i)
            )
          )
        }
        qualifier_ids <- request$sample_qualifiers[[samples$sample_key[[i]]]]
        qualifier_ids <- unique(as.integer(qualifier_ids))
        qualifier_ids <- qualifier_ids[!is.na(qualifier_ids)]
        for (qualifier_id in qualifier_ids) {
          DBI::dbExecute(
            con,
            "INSERT INTO discrete.sample_qualifiers (sample_id, qualifier_type_id)
             VALUES ($1, $2)
             ON CONFLICT (sample_id, qualifier_type_id) DO NOTHING",
            params = list(as.integer(sid), qualifier_id)
          )
        }
        observer_ids <- unique(as.integer(
          request$sample_observers[[samples$sample_key[[i]]]]
        ))
        observer_ids <- observer_ids[!is.na(observer_ids)]
        for (observer_id in observer_ids) {
          DBI::dbExecute(
            con,
            "INSERT INTO discrete.sample_observers (
               sample_id, observer_id, observer_role
             ) VALUES ($1, $2, 'sampler')
             ON CONFLICT (sample_id, observer_id, observer_role) DO NOTHING",
            params = list(as.integer(sid), observer_id)
          )
        }
        sample_lookup[[samples$sample_key[[i]]]] <- sid
        inserted_samples <- inserted_samples + 1L
      }
      reused_samples <- length(unique(samples$existing_sample_id[
        !is.na(samples$existing_sample_id)
      ]))

      # Calculate from persisted links, including earlier uploads of the same
      # workbook. Only database samples and locations restrict document access.
      shared_documents <- YGwater:::sync_sample_document_visibility(
        con,
        document_ids = doc_ids,
        sample_ids = moved$sample_id
      )
      if (any(file_sample)) {
        snapshot$execution <- list(
          archived_document_visibility = if (length(doc_ids)) {
            attr(shared_documents, "visibility")[[as.character(doc_ids[[1]])]]
          } else {
            character()
          }
        )
        import_run_id <- AquaCache::createImportRun(
          con = con,
          import_source_id = run_source_ids[[1]],
          import_profile_id = profile$import_profile_id[[1]],
          source_adapter_function = "addDiscData",
          adapter_version = as.character(utils::packageVersion("YGwater")),
          configuration_snapshot = snapshot,
          source_document_id = if (length(doc_ids)) {
            as.integer(doc_ids[[1]])
          } else {
            NULL
          },
          summary = c(
            list(
              source_rows = length(unique(df$source_row_number)),
              result_rows = nrow(df)
            ),
            request$upload_coverage,
            list(
              partial_upload_acknowledged = isTRUE(
                request$partial_upload_acknowledged
              )
            )
          ),
          note = "Created by the YGwater discrete-data import workflow."
        )
      }

      replace <- resolutions$replace
      if (nrow(resolutions$identical_stored)) {
        identical_stored <- unique(resolutions$identical_stored[c(
          "stored_id",
          "stored_version"
        )])
        current <- DBI::dbGetQuery(
          con,
          "SELECT result_id AS stored_id, xmin::text AS stored_version
             FROM discrete.results WHERE result_id = ANY($1::integer[])",
          params = list(sprintf(
            "{%s}",
            paste(identical_stored$stored_id, collapse = ",")
          ))
        )
        if (
          !identical(
            current$stored_version[match(
              identical_stored$stored_id,
              current$stored_id
            )],
            identical_stored$stored_version
          )
        ) {
          stop(
            "An identical stored result changed. Review the upload again.",
            call. = FALSE
          )
        }
      }
      replace_index <- match(seq_len(nrow(df)), replace$upload_row)
      upload_rows <- setdiff(seq_len(nrow(df)), resolutions$skip)
      updated_sample_keys <- unique(df$sample_key[upload_rows])
      written_result_ids <- integer(nrow(df))
      for (j in upload_rows) {
        result_params <- addDiscData_result_params(
          df,
          j,
          sample_lookup[[df$sample_key[[j]]]],
          import_run_id
        )
        replacement <- replace_index[[j]]
        if (!is.na(replacement)) {
          updated <- DBI::dbExecute(
            con,
            "UPDATE discrete.results r
                SET result = $1, result_condition_id = $2, result_condition_value = $3,
                    lab_report_no = $4, lab_sample_no = $5, grade_type_id = $6,
                    approval_type_id = $7, no_source_update = $8, note = $9,
                    import_run_id = COALESCE($10::integer, r.import_run_id),
                    analysis_datetime = CASE WHEN $14::boolean THEN $15::timestamptz
                                             ELSE r.analysis_datetime END
              WHERE r.result_id = $11 AND r.sample_id = $12 AND r.xmin::text = $13
                AND NOT r.no_source_update
                AND NOT EXISTS (SELECT 1 FROM discrete.result_aggregations a WHERE a.result_id = r.result_id)
                AND NOT EXISTS (SELECT 1 FROM discrete.result_components c WHERE c.result_id = r.result_id)",
            params = unname(c(
              result_params[c(
                "result",
                "result_condition_id",
                "result_condition_value",
                "lab_report_no",
                "lab_sample_no",
                "grade_type_id",
                "approval_type_id",
                "no_source_update",
                "note",
                "import_run_id"
              )],
              list(
                replace$stored_id[[replacement]],
                result_params$sample_id,
                replace$stored_version[[replacement]],
                isTRUE(replace$analysis_time_variant[replacement]),
                result_params$analysis_datetime
              )
            ))
          )
          if (updated != 1L) {
            stop(
              "A result changed or could no longer be replaced. Review the upload again.",
              call. = FALSE
            )
          }
          written_result_ids[[j]] <- replace$stored_id[[replacement]]
          replaced_results <- replaced_results + 1L
          next
        }
        inserting_result <- TRUE
        written_result_ids[[j]] <- DBI::dbGetQuery(
          con,
          "INSERT INTO discrete.results (
             sample_id,
             result_type_id,
             parameter_id,
             protocol_method_id,
             sample_fraction_id,
             result,
             result_condition_id,
             result_condition_value,
             result_value_type_id,
             reporting_basis_id,
             lab_id,
             analysis_datetime,
             lab_report_no,
             lab_sample_no,
             grade_type_id,
             approval_type_id,
             matrix_state_id,
             no_source_update,
             note, result_speciation_id, result_target_id, endpoint_mode, endpoint_ph,
             analysis_conditions, import_run_id
           ) VALUES (
             $1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13,
             $14, $15, $16, $17, $18, $19, $20, $21, $22, $23, $24::jsonb, $25
           ) RETURNING result_id",
          params = unname(result_params)
        )$result_id[[1]]
        inserting_result <- FALSE
        inserted_results <- inserted_results + 1L
      }

      if (!is.null(import_run_id)) {
        AquaCache::completeImportRun(
          con = con,
          import_run_id = import_run_id,
          status = "committed",
          summary = c(
            list(
              samples = inserted_samples,
              existing_samples = reused_samples,
              updated_samples = updated_samples,
              source_rows = length(unique(df$source_row_number[
                !is.na(df$source_row_number)
              ])),
              sample_links = lapply(seq_len(nrow(samples)), function(i) {
                list(
                  sample_id = as.integer(sample_lookup[[samples$sample_key[[
                    i
                  ]]]]),
                  source_sample_id = as.character(samples$source_sample_id[[
                    i
                  ]]),
                  action = if (is.na(samples$existing_sample_id[[i]])) {
                    "created"
                  } else if (samples$sample_key[[i]] %in% updated_sample_keys) {
                    if (
                      samples$sample_key[[i]] %in%
                        df$sample_key[replace$upload_row]
                    ) {
                      "results_updated"
                    } else {
                      "results_added"
                    }
                  } else {
                    "existing_results_kept"
                  }
                )
              }),
              results = inserted_results,
              replaced_result_ids = as.integer(replace$stored_id),
              edited_stored_result_ids = as.integer(names(versions)),
              removed_stored_result_ids = as.integer(setdiff(
                names(changes),
                names(versions)
              )),
              kept_existing_results = resolutions$kept_existing,
              conflict_skipped_result_rows = length(resolutions$skip) -
                resolutions$identical_skipped,
              identical_skipped_result_rows = resolutions$identical_skipped,
              confirmed_distinct_sample_keys = unique(candidates$sample_key)
            ),
            request$upload_coverage,
            list(
              partial_upload_acknowledged = isTRUE(
                request$partial_upload_acknowledged
              )
            )
          ),
          validation_summary = list(
            committed = inserted_results + replaced_results,
            errors = 0L
          )
        )
      }

      location_labels <- addDiscData_location_labels(request$locations)
      location_index <- match(
        samples$location_id,
        request$locations$location_id
      )
      destination <- location_labels[location_index]
      destination[is.na(samples$location_id)] <-
        "No location (locationless sample)"
      sub_location_index <- match(
        samples$sub_location_id,
        request$sub_locations$sub_location_id
      )
      sub_location <- request$sub_locations$sub_location_name[
        sub_location_index
      ]
      sample_ids <- as.integer(vapply(
        samples$sample_key,
        function(key) sample_lookup[[key]],
        numeric(1)
      ))
      summary <- data.frame(
        sample_id = sample_ids,
        source_code = as.character(samples$source_code),
        source_sample_id = as.character(samples$source_sample_id),
        sample_datetime = format(
          as.POSIXct(samples$datetime, tz = "UTC"),
          "%Y-%m-%d %H:%M:%S UTC",
          tz = "UTC"
        ),
        AquaCache_location = as.character(destination),
        AquaCache_sub_location = as.character(sub_location),
        sample_action = ifelse(
          is.na(samples$existing_sample_id),
          "Created",
          ifelse(
            !samples$sample_key %in% updated_sample_keys,
            "Existing results kept",
            ifelse(
              samples$sample_key %in% df$sample_key[replace$upload_row],
              "Results updated",
              "Results added"
            )
          )
        ),
        stringsAsFactors = FALSE
      )
      summary$AquaCache_sub_location[is.na(
        summary$AquaCache_sub_location
      )] <- ""
      DBI::dbExecute(con, "COMMIT")
      active <- FALSE
      list(
        ok = TRUE,
        inserted_samples = inserted_samples,
        reused_samples = reused_samples,
        updated_samples = updated_samples,
        identical_skipped_results = resolutions$identical_skipped,
        inserted_results = inserted_results,
        replaced_results = replaced_results,
        kept_existing_results = resolutions$kept_existing,
        edited_stored_results = length(versions),
        removed_stored_results = length(changes) - length(versions),
        summary = summary,
        created_sample_ids = sample_ids[is.na(samples$existing_sample_id)],
        written_result_ids = written_result_ids[upload_rows],
        replaced_result_ids = as.integer(replace$stored_id)
      )
    },
    error = function(e) {
      if (isTRUE(active)) {
        try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
      }
      message <- conditionMessage(e)
      if (
        inserting_result &&
          grepl('"results_analytical_identity"', message, fixed = TRUE)
      ) {
        message <- addDiscData_result_conflict_message(
          request,
          j,
          sample_lookup,
          result_params,
          con
        )
      }
      list(ok = FALSE, message = message)
    }
  )
}

# Query by the IDs returned by this upload, since a reused sample can have
# unrelated stored results and manual uploads do not have an import run ID.
addDiscData_write_upload_workbook <- function(con, report, file) {
  samples <- DBI::dbGetQuery(
    con,
    "SELECT s.sample_id, s.location_code, s.location_name, s.sub_location_name,
            s.datetime AS sample_datetime_utc, s.target_datetime AS target_datetime_utc,
            s.media_type, s.collection_method, s.sample_type, s.depth_height_m,
            s.sample_volume_ml, s.purge_volume_l, s.purge_time_min, s.flow_rate_l_min,
            s.wave_hgt_m AS wave_height_m, s.sample_grade_code, s.sample_grade_description,
            s.sample_approval_code, s.sample_approval_description,
            array_to_string(s.sample_qualifier_codes, ' | ') AS sample_qualifier_codes,
            array_to_string(s.sample_qualifier_descriptions, ' | ') AS sample_qualifiers,
            array_to_string(s.sample_qualifier_notes, ' | ', '') AS sample_qualifier_notes,
            s.owner_name, s.contributor_name, s.commissioning_org_name, s.sampling_org_name,
            (SELECT string_agg(concat_ws(' ', o.observer_first, o.observer_last),
                               ' | ' ORDER BY o.observer_last, o.observer_first)
             FROM discrete.sample_observers so
             JOIN instruments.observers o USING (observer_id)
             WHERE so.sample_id = s.sample_id AND so.observer_role = 'sampler') AS samplers,
            (SELECT string_agg(COALESCE(g.group_name, g.group_code),
                               ' | ' ORDER BY g.group_name, g.group_code)
             FROM discrete.sample_group_members gm
             JOIN discrete.sample_groups g USING (sample_group_id)
             WHERE gm.sample_id = s.sample_id) AS sample_groups,
            visit.start_datetime AS field_visit_start_utc, visit.purpose AS field_visit_purpose,
            agreement.name AS data_sharing_agreement,
            (SELECT string_agg(d.name, ' | ' ORDER BY d.name)
             FROM discrete.sample_documents sd JOIN files.documents d USING (document_id)
             WHERE sd.sample_id = s.sample_id) AS linked_documents,
            src.source_code AS import_source_code, src.source_name AS import_source,
            s.external_sample_id, s.source_adapter_function, s.note, s.no_source_update,
            array_to_string(s.share_with, ' | ') AS share_with, s.private_expiry,
            s.created AS created_utc, s.created_by, s.modified AS modified_utc, s.modified_by
     FROM discrete.samples_metadata_en s
     JOIN discrete.samples stored USING (sample_id)
     LEFT JOIN discrete.import_sources src ON src.import_source_id = stored.import_source_id
     LEFT JOIN field.field_visits visit ON visit.field_visit_id = s.field_visit_id
     LEFT JOIN files.documents agreement ON agreement.document_id = s.data_sharing_agreement_id
     WHERE s.sample_id = ANY($1::integer[])
     ORDER BY s.sample_id",
    params = list(sprintf(
      "{%s}",
      paste(report$created_sample_ids, collapse = ",")
    ))
  )
  results <- DBI::dbGetQuery(
    con,
    "SELECT r.result_id, r.sample_id,
            CASE WHEN r.result_id = ANY($2::integer[]) THEN 'Replaced' ELSE 'Created' END AS result_action,
            r.location_code, r.location_name, r.sub_location_name, r.datetime AS sample_datetime_utc,
            r.parameter_name, r.cas_number, r.result, r.units, r.result_condition,
            r.result_condition_value, r.result_type, r.result_value_type, r.matrix_state_name,
            r.sample_fraction, r.result_speciation, r.result_target, r.reporting_basis,
            r.protocol_method, r.protocol_description, r.protocol_url, r.endpoint_mode, r.endpoint_ph,
            r.analysis_conditions::text, r.lab_name, r.lab_report_no, r.lab_sample_no,
            r.analysis_datetime AS analysis_datetime_utc, r.result_grade_code, r.result_grade_description,
            r.result_approval_code, r.result_approval_description, stored.note,
            r.result_no_source_update AS no_source_update,
            array_to_string(r.result_share_with, ' | ') AS share_with, r.result_private_expiry AS private_expiry,
            src.source_name AS import_source, profile.profile_name AS import_profile,
            run.committed_at AS import_committed_utc,
            r.created AS created_utc, r.created_by, r.modified AS modified_utc, r.modified_by
     FROM discrete.results_metadata_en r
     JOIN discrete.results stored USING (result_id)
     LEFT JOIN discrete.import_runs run ON run.import_run_id = stored.import_run_id
     LEFT JOIN discrete.import_sources src ON src.import_source_id = run.import_source_id
     LEFT JOIN discrete.import_profiles profile ON profile.import_profile_id = run.import_profile_id
     WHERE r.result_id = ANY($1::integer[])
     ORDER BY r.sample_id, r.result_id",
    params = list(
      sprintf("{%s}", paste(report$written_result_ids, collapse = ",")),
      sprintf("{%s}", paste(report$replaced_result_ids, collapse = ","))
    )
  )

  workbook <- openxlsx::createWorkbook()
  sheets <- list(Summary = report$summary, Samples = samples, Results = results)
  for (sheet in names(sheets)) {
    rows <- sheets[[sheet]]
    openxlsx::addWorksheet(workbook, sheet)
    if (nrow(rows)) {
      openxlsx::writeDataTable(workbook, sheet, rows)
    } else {
      openxlsx::writeData(workbook, sheet, rows)
    }
    openxlsx::setColWidths(
      workbook,
      sheet,
      cols = seq_along(rows),
      widths = pmax(20, nchar(names(rows)) + 4)
    )
    openxlsx::freezePane(workbook, sheet, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(workbook, file, overwrite = TRUE)
}

addDiscData_target_unit <- function(
  parameters,
  parameter_id,
  matrix_state_id,
  matrix_states
) {
  parameter_id <- suppressWarnings(as.integer(parameter_id))
  matrix_state_id <- suppressWarnings(as.integer(matrix_state_id))
  out <- rep(NA_character_, max(length(parameter_id), length(matrix_state_id)))
  parameter_id <- rep_len(parameter_id, length(out))
  matrix_state_id <- rep_len(matrix_state_id, length(out))
  for (i in seq_along(out)) {
    row <- match(parameter_id[[i]], parameters$parameter_id)
    state_row <- match(matrix_state_id[[i]], matrix_states$matrix_state_id)
    unit_column <- if (!is.na(state_row)) {
      state_code <- matrix_states$matrix_state_code[[state_row]]
      paste0("unit_", if (state_code == "not_applicable") "na" else state_code)
    } else {
      NA_character_
    }
    if (
      !is.na(row) && length(unit_column) && unit_column %in% names(parameters)
    ) {
      out[[i]] <- as.character(parameters[[unit_column]][[row]])
    }
  }
  out[!addDiscData_present(out)] <- NA_character_
  out
}

addDiscData_parameter_choices <- function(parameters) {
  parameter_names <- as.character(parameters$param_name)
  if ("cas_number" %in% names(parameters)) {
    cas <- trimws(parameters$cas_number)
    has_cas <- addDiscData_present(cas)
    parameter_names[has_cas] <- paste0(
      parameter_names[has_cas],
      " (CAS ",
      cas[has_cas],
      ")"
    )
  }
  labels <- vapply(
    seq_len(nrow(parameters)),
    function(i) {
      unit_labels <- character()
      for (spec in list(
        c("Liquid", "unit_liquid"),
        c("Solid", "unit_solid"),
        c("Gas", "unit_gas"),
        c("Not applicable", "unit_na")
      )) {
        if (spec[[2]] %in% names(parameters)) {
          unit <- parameters[[spec[[2]]]][[i]]
          if (addDiscData_present(unit)) {
            unit_labels <- c(unit_labels, paste0(spec[[1]], ": ", unit))
          }
        }
      }
      if (!length(unit_labels)) {
        return(parameter_names[[i]])
      }
      paste0(
        parameter_names[[i]],
        " [",
        paste(unit_labels, collapse = "; "),
        "]"
      )
    },
    character(1)
  )

  c(
    "Select AquaCache parameter" = "",
    stats::setNames(as.character(parameters$parameter_id), labels)
  )
}

addDiscData_lookup_label <- function(ids, lookup, id_column, label_column) {
  if (!nrow(lookup)) {
    return(rep(NA_character_, length(ids)))
  }
  as.character(lookup[[label_column]][match(ids, lookup[[id_column]])])
}

addDiscData_result_display <- function(
  rows,
  parameters,
  result_types,
  result_conditions,
  sample_fractions,
  result_value_types,
  reporting_bases,
  chemistry_catalogues,
  matrix_states,
  laboratories,
  protocols_methods,
  grade_types,
  approval_types
) {
  source_result <- if ("source_result_text" %in% names(rows)) {
    addDiscData_clean_location_text(rows$source_result_text)
  } else {
    rep("", nrow(rows))
  }
  missing_source_result <- !addDiscData_present(source_result)
  source_result[
    missing_source_result & !is.na(rows$source_result)
  ] <- as.character(
    rows$source_result[missing_source_result & !is.na(rows$source_result)]
  )
  condition_prefix <- c("1" = "<", "2" = ">")
  rebuild <- missing_source_result & !is.na(rows$source_result_condition_value)
  if (any(rebuild)) {
    prefix <- unname(condition_prefix[as.character(rows$source_result_condition_id[
      rebuild
    ])])
    prefix[is.na(prefix)] <- ""
    source_result[rebuild] <- paste0(
      prefix,
      rows$source_result_condition_value[rebuild]
    )
  }

  endpoint_labels <- c(
    fixed = "Fixed pH",
    inflection = "Inflection",
    gran = "Gran",
    other = "Other"
  )
  endpoint_determination <- unname(endpoint_labels[rows$endpoint_mode])
  endpoint_determination[is.na(endpoint_determination)] <- ""
  analysis_conditions <- vapply(
    rows$analysis_conditions,
    function(value) {
      if (is.null(value) || is.na(value)) {
        "{}"
      } else {
        AquaCache::normalizeAnalysisConditions(value)
      }
    },
    character(1)
  )

  parameter_name <- addDiscData_lookup_label(
    rows$parameter_id,
    parameters,
    "parameter_id",
    "param_name"
  )
  # Keep one parameter column. Source text identifies unresolved rows without
  # pretending that a catalogue parameter has already been assigned.
  unresolved <- !addDiscData_present(parameter_name)
  source_parameter <- rows$source_parameter_name
  missing_name <- !addDiscData_present(source_parameter)
  source_parameter[missing_name] <- rows$source_parameter_code[missing_name]
  source_parameter[!addDiscData_present(source_parameter)] <- "parameter"
  parameter_name[unresolved] <- paste0(
    "Unmapped: ",
    source_parameter[unresolved]
  )
  file_rows <- !rows$source_code %in% "YGwater-manual"
  source_result[!file_rows] <- ""
  out <- data.frame(
    Row = seq_len(nrow(rows)),
    `Source unit` = ifelse(file_rows, rows$source_unit, ""),
    `Source result` = source_result,
    `Source result flag` = ifelse(file_rows, rows$source_result_flag, ""),
    Parameter = parameter_name,
    `Result value` = rows$result,
    `Result condition` = addDiscData_lookup_label(
      rows$result_condition_id,
      result_conditions,
      "result_condition_id",
      "result_condition"
    ),
    `Condition value` = rows$result_condition_value,
    `Target unit` = addDiscData_target_unit(
      parameters,
      rows$parameter_id,
      rows$matrix_state_id,
      matrix_states
    ),
    `Sample fraction` = addDiscData_lookup_label(
      rows$sample_fraction_id,
      sample_fractions,
      "sample_fraction_id",
      "sample_fraction"
    ),
    `Result type` = addDiscData_lookup_label(
      rows$result_type_id,
      result_types,
      "result_type_id",
      "result_type"
    ),
    `Value type` = addDiscData_lookup_label(
      rows$result_value_type_id,
      result_value_types,
      "result_value_type_id",
      "result_value_type"
    ),
    `Reporting basis` = addDiscData_lookup_label(
      rows$reporting_basis_id,
      reporting_bases,
      "reporting_basis_id",
      "reporting_basis"
    ),
    `Chemical form / species scope` = addDiscData_lookup_label(
      rows$result_speciation_id,
      chemistry_catalogues$result_speciations,
      "result_speciation_id",
      "result_speciation"
    ),
    `Analytical target / material` = addDiscData_lookup_label(
      rows$result_target_id,
      chemistry_catalogues$result_targets,
      "result_target_id",
      "result_target"
    ),
    `Endpoint determination` = endpoint_determination,
    `Endpoint pH` = rows$endpoint_ph,
    `Additional analysis conditions (JSON)` = analysis_conditions,
    Matrix = addDiscData_lookup_label(
      rows$matrix_state_id,
      matrix_states,
      "matrix_state_id",
      "matrix_state_name"
    ),
    Laboratory = addDiscData_lookup_label(
      rows$lab_id,
      laboratories,
      "lab_id",
      "lab_name"
    ),
    Protocol = addDiscData_lookup_label(
      rows$protocol_method_id,
      protocols_methods,
      "protocol_method_id",
      "protocol_name"
    ),
    Grade = addDiscData_lookup_label(
      rows$grade_type_id,
      grade_types,
      "grade_type_id",
      "grade_type_description"
    ),
    Approval = addDiscData_lookup_label(
      rows$approval_type_id,
      approval_types,
      "approval_type_id",
      "approval_type_description"
    ),
    Note = rows$note,
    `Import action` = rows$result_flag_action,
    `Mapping status` = rows$mapping_status,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out[is.na(out)] <- ""
  # Keep the values being reviewed beside their source result and unit.
  leading <- c(
    "Row",
    "Parameter",
    "Result value",
    "Result condition",
    "Condition value",
    "Target unit",
    "Result type",
    "Mapping status",
    "Source result",
    "Source unit",
    "Source result flag"
  )
  out[c(leading, setdiff(names(out), leading))]
}

addDiscData_result_edit_columns <- function() {
  c(
    "Result value" = "result",
    "Result condition" = "result_condition_id",
    "Condition value" = "result_condition_value",
    "Result type" = "result_type_id",
    "Sample fraction" = "sample_fraction_id",
    "Value type" = "result_value_type_id",
    "Reporting basis" = "reporting_basis_id",
    "Chemical form / species scope" = "result_speciation_id",
    "Analytical target / material" = "result_target_id",
    "Endpoint determination" = "endpoint_mode",
    "Endpoint pH" = "endpoint_ph",
    "Additional analysis conditions (JSON)" = "analysis_conditions",
    "Matrix" = "matrix_state_id",
    "Protocol" = "protocol_method_id",
    "Laboratory" = "lab_id",
    "Grade" = "grade_type_id",
    "Approval" = "approval_type_id",
    "Note" = "note"
  )
}

addDiscData_style_origin_columns <- function(
  table,
  source_columns,
  target_columns
) {
  column_defs <- table$x$options$columnDefs
  if (is.null(column_defs)) {
    column_defs <- list()
  }
  table_columns <- names(table$x$data)
  source_targets <- match(source_columns, table_columns) - 1L
  source_targets <- source_targets[!is.na(source_targets)]
  target_targets <- match(target_columns, table_columns) - 1L
  target_targets <- target_targets[!is.na(target_targets)]
  neutral_targets <- setdiff(
    seq_along(table_columns) - 1L,
    c(source_targets, target_targets)
  )

  if (length(source_targets)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      className = "addDiscData-source-column",
      targets = as.integer(source_targets)
    )
  }
  if (length(target_targets)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      className = "addDiscData-target-column",
      targets = as.integer(target_targets)
    )
  }
  if (length(neutral_targets)) {
    column_defs[[length(column_defs) + 1L]] <- list(
      className = "addDiscData-neutral-column",
      targets = as.integer(neutral_targets)
    )
  }
  table$x$options$columnDefs <- column_defs
  table
}

addDiscData_scroll_preview_table <- function(new_results_only = FALSE) {
  # Scroll the table itself so its headings and cells share a column layout.
  htmlwidgets::JS(
    '$(table.table().node()).wrap(\'<div class="addDiscData-preview-scroll" tabindex="0"></div>\');',
    # Both previews use client-side DT. Clear only on an ordinary click before
    # DT reads the selected classes, preserving Ctrl/Cmd toggles and Shift ranges.
    "table.table().node().addEventListener('mousedown', function(e) {
       const row = e.target.closest('tbody tr');
       if (!row || e.button !== 0 || e.ctrlKey || e.metaKey || e.shiftKey) return;
       const selected = table.$('tr.selected');
       if (selected.length > 1 || !row.classList.contains('selected')) {
         selected.removeClass('selected');
       }
     }, true);",
    if (new_results_only) {
      "table.table().node().addEventListener('dblclick', function(event) {
         const cell = event.target.closest('tbody td');
         if (cell && table.row(cell.parentElement).data()?.[1] === 'Existing') {
           event.stopImmediatePropagation();
         }
       }, true);"
    }
  )
}

addDiscDataUI <- function(id) {
  ns <- NS(id)
  tagList(
    YGwater:::shiny_ui_ready(ns("ui_ready")),
    page_fluid(
      tags$head(tags$script(src = "js/discrete_location_rows.js")),
      tags$head(tags$style(HTML(
        ".btn.addDiscData-new {
          --bs-btn-color: #fff;
          --bs-btn-bg: #2265a9;
          --bs-btn-border-color: #2265a9;
          --bs-btn-hover-color: #fff;
          --bs-btn-hover-bg: #194f87;
          --bs-btn-hover-border-color: #194f87;
          --bs-btn-focus-shadow-rgb: 34, 101, 169;
          --bs-btn-active-color: #fff;
          --bs-btn-active-bg: #143f6d;
          --bs-btn-active-border-color: #143f6d;
        }
        .new-location-table tr.new-location-row-skipped > :not(:first-child) {
          opacity: 0.55;
        }
        .new-location-table td.new-location-conflict {
          --bs-table-bg-state: #f8d7da;
          background-color: #f8d7da;
        }
        .new-location-table .new-location-conflict .form-control {
          border-color: #b02a37;
        }
        .addDiscData-preview-scroll {
          overflow-x: auto;
        }
        .addDiscData-preview-scroll thead {
          font-size: 90%;
        }
        .addDiscData-preview-scroll tbody {
          font-size: 80%;
        }
        .addDiscData-sample-editor {
          --addDiscData-editor-heading: #245e57;
          --addDiscData-editor-background: #edf7f3;
        }
        .addDiscData-apply-field > .shiny-input-container {
          flex: 1 1 0;
          min-width: 0;
          margin-bottom: 0;
        }
        .addDiscData-result-editor {
          --addDiscData-editor-heading: #275587;
          --addDiscData-editor-background: #edf4fb;
        }
        .accordion.addDiscData-editor {
          --bs-accordion-bg: var(--addDiscData-editor-background);
          --bs-accordion-btn-bg: var(--addDiscData-editor-heading);
          --bs-accordion-active-bg: var(--addDiscData-editor-heading);
          --bs-accordion-btn-color: #fff;
          --bs-accordion-active-color: #fff;
        }
        .addDiscData-editor > .accordion-item > .accordion-header > .accordion-button::after {
          filter: brightness(0) invert(1);
        }
        html body table.dataTable.dataTable.dataTable tbody tr:not(.selected) > td.addDiscData-source-column,
        table.dataTable thead tr > th.addDiscData-source-column {
          --bs-table-bg: #e8f1fb !important;
          --bs-table-bg-type: #e8f1fb !important;
          --bs-table-bg-state: #e8f1fb !important;
          --bs-table-accent-bg: #e8f1fb !important;
          background-color: #e8f1fb !important;
          box-shadow: inset 0 0 0 9999px #e8f1fb !important;
          color: #212529 !important;
        }
        html body table.dataTable.dataTable.dataTable tbody tr:not(.selected) > td.addDiscData-target-column,
        table.dataTable thead tr > th.addDiscData-target-column {
          --bs-table-bg: #e9f5ec !important;
          --bs-table-bg-type: #e9f5ec !important;
          --bs-table-bg-state: #e9f5ec !important;
          --bs-table-accent-bg: #e9f5ec !important;
          background-color: #e9f5ec !important;
          box-shadow: inset 0 0 0 9999px #e9f5ec !important;
          color: #212529 !important;
        }
        html body table.dataTable.dataTable tbody tr.selected > td.addDiscData-source-column {
          --bs-table-bg: #c6dbee !important;
          --bs-table-bg-type: #c6dbee !important;
          --bs-table-bg-state: #c6dbee !important;
          --bs-table-accent-bg: #c6dbee !important;
          background-color: #c6dbee !important;
          box-shadow: inset 0 0 0 9999px #c6dbee !important;
          color: #212529 !important;
        }
        html body table.dataTable.dataTable tbody tr.selected > td.addDiscData-target-column {
          --bs-table-bg: #cce3d1 !important;
          --bs-table-bg-type: #cce3d1 !important;
          --bs-table-bg-state: #cce3d1 !important;
          --bs-table-accent-bg: #cce3d1 !important;
          background-color: #cce3d1 !important;
          box-shadow: inset 0 0 0 9999px #cce3d1 !important;
          color: #212529 !important;
        }
        html body table.dataTable.dataTable tbody tr.selected > td.addDiscData-neutral-column {
          --bs-table-bg: #e2e5e8 !important;
          --bs-table-bg-type: #e2e5e8 !important;
          --bs-table-bg-state: #e2e5e8 !important;
          --bs-table-accent-bg: #e2e5e8 !important;
          background-color: #e2e5e8 !important;
          box-shadow: inset 0 0 0 9999px #e2e5e8 !important;
          color: #212529 !important;
        }"
      ))),
      uiOutput(ns("banner")),
      tabsetPanel(
        id = ns("workflow_tabs"),
        tabPanel(
          "Add samples/results",
          value = "upload_samples",
          bslib::accordion(
            id = ns("accordion1"),
            open = "data_panel",
            bslib::accordion_panel(
              id = ns("data_panel"),
              value = "data_panel",
              title = "Choose input and parse file",
              radioButtons(
                ns("entry_mode"),
                "Input method",
                choices = c(File = "file", Manual = "manual"),
                inline = TRUE
              ),
              conditionalPanel(
                condition = "input.entry_mode == 'file'",
                ns = ns,
                fluidRow(
                  column(
                    4,
                    fileInput(
                      ns("file"),
                      "Upload file with samples/results",
                      accept = c(
                        ".csv",
                        ".xls",
                        ".xlsx",
                        unique(unlist(lapply(
                          addDiscData_preprocessors(),
                          `[[`,
                          "extensions"
                        )))
                      ),
                      width = "100%",
                      placeholder = "Choose a file"
                    )
                  ),
                  column(
                    8,
                    div(
                      style = "padding-top: 25px;",
                      p(
                        "This file will be associated to every sample in this upload. If the exact file is already in AquaCache it is reused. Additional documents can be added below."
                      )
                    )
                  )
                ),
                fluidRow(
                  column(
                    4,
                    selectizeInput(
                      ns("import_profile"),
                      "Workbook format",
                      choices = NULL,
                      width = "100%",
                      multiple = TRUE,
                      options = list(
                        placeholder = "Select a workbook format",
                        maxItems = 1 # permits no selection from the start
                      )
                    )
                  ),
                  column(
                    3,
                    tags$div(
                      style = "padding-top: 25px;",
                      actionButton(
                        ns("open_import_setup"),
                        "Open Import setup manager"
                      )
                    )
                  )
                ),
                uiOutput(ns("import_profile_status")),
                uiOutput(ns("workbook_clock")),
                uiOutput(ns("workbook_clock_status")),
                tags$p(
                  downloadButton(ns("standard_template"), "Download standard workbook"),
                  " ", tags$a(href = "discrete/guide.html", target = "_blank",
                    rel = "noopener", "Standard workbook guide and examples")
                ),
                uiOutput(ns("import_preprocessor_instructions")),
                fluidRow(
                  column(
                    6,
                    tags$div(
                      class = "d-flex align-items-baseline gap-2",
                      checkboxInput(
                        ns("negative_values_are_mdl"),
                        "Treat negative numeric results as MDLs for this parse",
                        value = FALSE,
                        width = "auto"
                      ),
                      bslib::tooltip(
                        trigger = tags$button(
                          type = "button",
                          class = "btn btn-link p-0",
                          "aria-label" = "How negative results are treated",
                          bsicons::bs_icon("info-circle-fill")
                        ),
                        "Enable this for workbooks that use negative numbers for results below the method detection limit (MDL). The positive magnitude becomes the MDL. Use the exclusions to keep selected results signed."
                      )
                    )
                  ),
                  column(
                    6,
                    conditionalPanel(
                      condition = "input.negative_values_are_mdl === true",
                      ns = ns,
                      actionButton(
                        ns("configure_negative_mdl_exclusions"),
                        "See excluded parameters and units"
                      )
                    )
                  )
                ),
                uiOutput(ns("negative_mdl_exclusion_status")),
                tags$div(
                  class = "d-flex flex-wrap align-items-center gap-2",
                  bslib::input_task_button(
                    ns("preview_file"),
                    "Parse file"
                  ),
                  uiOutput(ns("processed_workbook_download"))
                )
              )
            )
          ),
          conditionalPanel(
            condition = "input.entry_mode == 'file' && output.mapping_available == 'true'",
            ns = ns,
            bslib::accordion(
              id = ns("mapping_accordion"),
              open = FALSE,
              bslib::accordion_panel(
                title = "Map parameters, locations and result flags",
                value = "mappings",
                bslib::accordion(
                  id = ns("mapping_sections"),
                  open = FALSE,
                  bslib::accordion_panel(
                    title = "Parameters",
                    value = "parameters",
                    checkboxInput(
                      ns("show_all_mappings"),
                      "Show already mapped parameters",
                      value = FALSE
                    ),
                    actionButton(
                      ns("refresh_parameters"),
                      "Refresh AquaCache parameters"
                    ),
                    DT::DTOutput(ns("mapping_summary")),
                    uiOutput(ns("mapping_editor")),
                    bslib::input_task_button(
                      ns("save_parameter_mappings"),
                      "Save selected parameter mapping",
                      label_busy = "Saving parameter mapping..."
                    )
                  ),
                  bslib::accordion_panel(
                    title = "Locations",
                    value = "locations",
                    checkboxInput(
                      ns("show_all_location_mappings"),
                      "Show already mapped locations",
                      value = FALSE
                    ),
                    helpText(
                      "Choose a source row, select its AquaCache location, then save the mapping. Field and trip blanks are assigned their QC sample type automatically and are kept locationless; assign them to a trip or QC group in Sample details before uploading."
                    ),
                    uiOutput(ns("location_mapping_project_ui")),
                    helpText(
                      # "Choose a project to narrow saved mappings. Project-specific mappings take precedence over project-free fallbacks. With no project selected, conflicting targets remain unresolved; mappings that agree on a target can resolve automatically."
                    ),
                    DT::DTOutput(ns("location_mapping_summary")),
                    uiOutput(ns("location_mapping_editor")),
                    bslib::input_task_button(
                      ns("save_location_mapping"),
                      "Save selected location mapping",
                      label_busy = "Saving location mapping..."
                    ),
                    actionButton(
                      ns("open_create_locations"),
                      "Create missing locations"
                    )
                  ),
                  bslib::accordion_panel(
                    title = "Result flags",
                    value = "flags",
                    checkboxInput(
                      ns("show_all_flag_mappings"),
                      "Show already mapped result flags",
                      value = FALSE
                    ),
                    helpText(
                      "Choose a source flag and tell AquaCache how to interpret it. Leave the condition and threshold empty when the flag is only descriptive."
                    ),
                    DT::DTOutput(ns("result_flag_mapping_summary")),
                    uiOutput(ns("result_flag_mapping_editor")),
                    actionButton(
                      ns("save_result_flag_mapping"),
                      "Save selected result-flag mapping"
                    )
                  )
                )
              )
            )
          ),
          uiOutput(ns("analyte_exclusions")),
          tags$h4("Samples"),
          helpText(
            "Click one sample to edit it. Ctrl-click (Cmd-click on Mac) or Shift-click to select multiple samples. Removing samples excludes their results from this upload."
          ),
          tags$p(
            class = "small text-muted",
            "Blue cells show source values; green cells show values to save in AquaCache."
          ),
          DT::DTOutput(ns("sample_location_summary")),
          uiOutput(ns("possible_sample_matches")),
          tags$div(
            class = "mb-3",
            actionButton(
              ns("new_sample"),
              "New sample",
              class = "addDiscData-new"
            ),
            actionButton(
              ns("remove_sample"),
              "Remove selected samples",
              class = "btn-danger"
            ),
            actionButton(
              ns("review_sample_matches"),
              "Review matches for selected sample"
            ),
            actionButton(
              ns("review_all_sample_matches"),
              "Review all existing sample matches"
            )
          ),
          bslib::accordion(
            id = ns("sample_detail_accordion"),
            class = "addDiscData-editor addDiscData-sample-editor",
            open = FALSE,
            bslib::accordion_panel(
              id = ns("sample_detail_panel"),
              value = "sample_details",
              title = "Edit sample details",
              uiOutput(ns("sample_editor_state")),
              fluidRow(
                column(
                  9,
                  selectizeInput(
                    ns("field_visit_id"),
                    "Field visit for new samples (optional)",
                    choices = c("No field visit" = ""),
                    options = list(
                      placeholder = "Leave blank for samples without a visit",
                      maxItems = 1
                    )
                  )
                ),
                column(
                  3,
                  tags$div(
                    style = "padding-top: 25px;",
                    actionButton(ns("refresh_field_visits"), "Refresh visits")
                  )
                )
              ),
              helpText(
                "New samples will be linked to this visit. Any existing samples selected for additional results must already belong to this visit. To use more than one visit, upload each visit's samples separately."
              ),
              helpText(
                "Select a sample in the table above to edit it. Use New sample to add a sample alongside file samples or start another manual sample. Field and trip blanks are assigned a matching QC sample type and must be assigned to a trip or QC group, but they will not be assigned a location."
              ),
              uiOutput(ns("sample_editor"))
            )
          ) |> conditionalPanel(
            condition = "(input.sample_location_summary_rows_selected || []).length <= 1",
            ns = ns
          ),
          tags$hr(),
          uiOutput(ns("selected_sample_results_heading")),
          uiOutput(ns("stored_results_toggle")),
          helpText(
            "Click one result to edit it. Ctrl-click (Cmd-click on Mac) or Shift-click to select multiple results. Changes to existing results are saved when their sample is included in the upload."
          ),
          tags$div(
            class = "addDiscData-results-preview",
            DT::DTOutput(ns("data_table")),
            tags$span(
              class = "addDiscData-results-loading text-muted",
              role = "status",
              "Loading results…"
            ),
            tags$style(HTML(
              ".addDiscData-results-loading { display: none; }
               .addDiscData-results-preview:has(.recalculating) .addDiscData-results-loading { display: block; }"
            ))
          ),
          tags$div(
            class = "mb-3",
            actionButton(
              ns("new_result"),
              "New result",
              class = "addDiscData-new"
            ),
            actionButton(
              ns("remove_result"),
              "Remove selected results",
              class = "btn-danger"
            ),
            uiOutput(ns("undo_stored_result"), inline = TRUE)
          ),
          bslib::accordion(
            id = ns("manual_result_accordion"),
            class = "addDiscData-editor addDiscData-result-editor",
            open = FALSE,
            bslib::accordion_panel(
              id = ns("manual_result_panel"),
              value = "result_details",
              title = "Edit result details",
              uiOutput(ns("result_editor"))
            )
          ) |> conditionalPanel(
            condition = "(input.sample_location_summary_rows_selected || []).length <= 1 && (input.data_table_rows_selected || []).length <= 1",
            ns = ns
          ),
          checkboxInput(
            ns("upload_selected_sample_only"),
            label = tooltip(
              trigger = list(
                "Upload only the selected sample",
                bsicons::bs_icon("info-circle-fill")
              ),
              "When checked, only the sample selected in the table above will be uploaded. If no sample is selected, all samples with results are uploaded."
            ),
            value = FALSE
          ),
          fileInput(
            ns("attach_docs"),
            label = tooltip(
              trigger = list(
                "Additional documents to attach (optional)",
                bsicons::bs_icon("info-circle-fill")
              ),
              "Documents added here will be associated to every sample in this upload. Workbooks uploaded above are automatically attached."
            ),
            multiple = TRUE
          ),
          uiOutput(ns("upload_coverage")),
          bslib::input_task_button(
            ns("upload"),
            "Upload to AquaCache",
            label_busy = "Uploading to AquaCache..."
          )
        ),
        tabPanel(
          "Create missing locations",
          value = "create_locations",
          helpText(
            "Clear Create location for any source name you want to skip. Selected rows require an English name, location type, latitude, and longitude. Leave Location code empty to generate it from National Hydro Network basins, or enter a code of your own. Alias and note are optional. Select any number of networks and projects; leave either field empty for none. Elevations are fetched from web services. If no service returns a usable elevation, it is saved as 0 m using the assumed datum and called out in the summary. New locations are visible to all users by default; remove All users before selecting access groups to restrict visibility. Use Create mapping to save a source mapping for this workbook format and the selected mapping project."
          ),
          helpText(
            "A red name or code cell means the value is already in use in AquaCache."
          ),
          fluidRow(
            column(
              8,
              selectizeInput(
                ns("new_location_map_target"),
                "Location row to update from the map",
                choices = NULL,
                options = list(
                  placeholder = "Choose an unmapped source location"
                )
              )
            ),
            column(
              4,
              tags$div(
                style = "padding-top: 25px;",
                actionButton(
                  ns("open_new_location_map"),
                  "Choose coordinates on map"
                )
              )
            )
          ),
          uiOutput(ns("new_location_rows"), class = "new-location-rows"),
          bslib::input_task_button(
            ns("create_new_locations"),
            "Create locations",
            label_busy = "Creating new locations...",
            class = "new-location-submit"
          )
        )
      )
    )
  )
}

addDiscData <- function(id, language) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- renderUI({
      req(language$language)
      application_notifications_ui(
        ns = ns,
        lang = language$language,
        con = session$userData$AquaCache,
        module_id = "addDiscData"
      )
    })

    outputs <- reactiveValues()
    data <- reactiveValues(
      df = addDiscData_empty_table(),
      preview_base = addDiscData_empty_table(),
      removed_sample_keys = character(),
      analyte_exclusions = NULL,
      raw_file_path = NULL,
      selected_file_path = NULL,
      preview_profile_key = NULL,
      preview_is_stale = FALSE,
      negative_mdl_choices = data.frame(),
      negative_mdl_exclusions = addDiscData_negative_mdl_defaults(),
      negative_mdl_profile_key = NULL,
      negative_mdl_modal = NULL
    )
    sample_qualifier_map <- reactiveVal(list())
    sample_observer_map <- reactiveVal(list())
    sample_share_map <- reactiveVal(list())
    existing_sample_candidates <- reactiveVal(data.frame())
    pending_existing_sample <- reactiveVal(NULL)
    sample_match_review <- reactiveVal(NULL)
    sample_link_originals <- reactiveVal(list())
    sample_link_step <- reactiveVal(NULL)
    pending_sample_merge <- reactiveVal(NULL)
    sample_merge_number <- reactiveVal(0L)
    current_manual_sample <- reactiveVal(0L)
    manual_upload_id <- paste0(
      format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC"),
      "-",
      Sys.getpid()
    )
    import_profiles <- reactiveVal(addDiscData_empty_profiles())
    profile_load_error <- reactiveVal(NULL)
    mapping_revision <- reactiveVal(0L)

    con <- session$userData$AquaCache
    read_observers <- function() {
      tryCatch(
        DBI::dbGetQuery(
          con,
          "SELECT observer_id, observer_first, observer_last, organization
             FROM instruments.observers
            ORDER BY observer_first, observer_last, organization"
        ),
        error = function(e) {
          data.frame(
            observer_id = integer(),
            observer_first = character(),
            observer_last = character(),
            organization = character()
          )
        }
      )
    }
    observers <- reactiveVal(read_observers())
    observer_choices <- function(rows = observers()) {
      stats::setNames(
        as.character(rows$observer_id),
        addDiscData_observer_labels(rows)
      )
    }
    read_field_visits <- function() {
      tryCatch(
        DBI::dbGetQuery(
          con,
          "SELECT v.field_visit_id,
                  v.location_id,
                  v.sub_location_id,
                  v.start_datetime,
                  l.name AS location_name,
                  sl.sub_location_name,
                  v.purpose
             FROM field.field_visits AS v
             JOIN public.locations AS l USING (location_id)
             LEFT JOIN public.sub_locations AS sl USING (sub_location_id)
            ORDER BY v.start_datetime DESC, v.field_visit_id DESC"
        ),
        error = function(e) {
          data.frame(
            field_visit_id = integer(),
            location_id = integer(),
            sub_location_id = integer(),
            start_datetime = as.POSIXct(character(), tz = "UTC"),
            location_name = character(),
            sub_location_name = character(),
            purpose = character()
          )
        }
      )
    }
    field_visits <- reactiveVal(read_field_visits())
    update_field_visit_choices <- function() {
      visits <- field_visits()
      labels <- if (nrow(visits)) {
        visit_time <- format(
          as.POSIXct(visits$start_datetime, tz = "UTC"),
          "%Y-%m-%d %H:%M UTC",
          tz = "UTC"
        )
        paste(
          visit_time,
          visits$location_name,
          ifelse(
            addDiscData_present(visits$sub_location_name),
            visits$sub_location_name,
            ""
          ),
          ifelse(addDiscData_present(visits$purpose), visits$purpose, ""),
          sep = " · "
        )
      } else {
        character()
      }
      updateSelectizeInput(
        session,
        "field_visit_id",
        choices = c(
          "No field visit" = "",
          stats::setNames(as.character(visits$field_visit_id), labels)
        )
      )
    }
    isolate(update_field_visit_choices())
    observeEvent(
      input$refresh_field_visits,
      {
        field_visits(read_field_visits())
        update_field_visit_choices()
        showNotification("Field visit choices refreshed.", type = "message")
      },
      ignoreInit = TRUE
    )
    mapping_permissions <- tryCatch(
      DBI::dbGetQuery(
        con,
        "SELECT
           has_table_privilege(current_user, 'discrete.import_sources', 'INSERT')
             AND has_table_privilege(current_user, 'discrete.import_sources', 'UPDATE')
             AND has_table_privilege(current_user, 'discrete.import_parameter_mappings', 'INSERT')
             AND has_table_privilege(current_user, 'discrete.import_parameter_mappings', 'UPDATE')
             AND has_table_privilege(current_user, 'discrete.import_location_mappings', 'INSERT')
             AND has_table_privilege(current_user, 'discrete.import_location_mappings', 'UPDATE')
             AND has_table_privilege(current_user, 'discrete.import_result_flag_mappings', 'INSERT')
             AND has_table_privilege(current_user, 'discrete.import_result_flag_mappings', 'UPDATE')
             AND has_sequence_privilege(
               current_user,
               pg_get_serial_sequence('discrete.import_parameter_mappings', 'import_mapping_id'),
               'USAGE'
             )
             AND has_sequence_privilege(
               current_user,
               pg_get_serial_sequence('discrete.import_location_mappings', 'import_location_mapping_id'),
               'USAGE'
             )
             AND has_sequence_privilege(
               current_user,
               pg_get_serial_sequence('discrete.import_result_flag_mappings', 'import_result_flag_mapping_id'),
               'USAGE'
             )
             AND has_sequence_privilege(
               current_user,
               pg_get_serial_sequence('discrete.import_sources', 'import_source_id'),
               'USAGE'
             ) AS can_write_mappings;"
      ),
      error = function(e) data.frame(can_write_mappings = FALSE)
    )
    can_manage_mappings <- isTRUE(mapping_permissions$can_write_mappings[[1]])
    check_results <- DBI::dbGetQuery(
      con,
      "SELECT has_table_privilege('discrete.results', 'INSERT') AS can_insert,
              has_table_privilege('discrete.results', 'UPDATE') AS can_update,
              has_table_privilege('discrete.results', 'DELETE') AS can_delete,
              has_table_privilege('discrete.result_aggregations', 'SELECT')
                AND has_table_privilege('discrete.result_components', 'SELECT') AS can_check_dependencies"
    )
    check_samples <- DBI::dbGetQuery(
      con,
      "SELECT has_table_privilege(current_user, 'discrete.samples', 'INSERT') AS can_insert"
    )
    check_groups <- DBI::dbGetQuery(
      con,
      "SELECT
         has_table_privilege(
           current_user,
           'discrete.sample_groups',
           'INSERT'
         ) AS can_create_group,
         has_table_privilege(
           current_user,
           'discrete.sample_group_members',
           'INSERT'
         ) AS can_assign_group"
    )
    lookup_permissions <- tryCatch(
      DBI::dbGetQuery(
        con,
        "SELECT
           has_table_privilege(
             current_user,
             'public.organizations',
             'INSERT'
           ) AS can_create_organization,
           has_table_privilege(
             current_user,
             'instruments.observers',
             'INSERT'
           ) AS can_create_observer,
           has_table_privilege(
             current_user,
             'discrete.sample_observers',
             'INSERT'
           ) AS can_assign_observers"
      ),
      error = function(e) {
        data.frame(
          can_create_organization = FALSE,
          can_create_observer = FALSE,
          can_assign_observers = FALSE
        )
      }
    )
    can_create_organization <- isTRUE(lookup_permissions$can_create_organization[[
      1
    ]])
    can_create_observer <- isTRUE(lookup_permissions$can_create_observer[[1]])
    if (!check_results$can_insert || !check_samples$can_insert) {
      showModal(modalDialog(
        title = "Insufficient Privileges",
        "You do not have write privileges to add samples or results to the database. Please contact your database administrator.",
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      shinyjs::disable("upload")
    }

    read_parameters <- function() {
      dbGetQueryDT(
        con,
        "SELECT p.parameter_id,
                p.param_name,
                p.cas_number,
                p.sample_fraction,
                p.reporting_basis, p.result_speciation, p.result_target, p.endpoint, to_jsonb(p.analysis_conditions_required_keys) AS analysis_conditions_required_keys, p.analysis_conditions_required_keys_by_matrix,
                ul.unit_name AS unit_liquid,
                us.unit_name AS unit_solid,
                ug.unit_name AS unit_gas,
                una.unit_name AS unit_na
           FROM public.parameters p
           LEFT JOIN public.units ul ON ul.unit_id = p.liquid_unit_id
           LEFT JOIN public.units us ON us.unit_id = p.solid_unit_id
           LEFT JOIN public.units ug ON ug.unit_id = p.gas_unit_id
           LEFT JOIN public.units una ON una.unit_id = p.not_applicable_unit_id
          ORDER BY p.param_name"
      )
    }
    refreshed_parameters <- reactiveVal(NULL)
    display_parameters <- reactive({
      catalogue <- refreshed_parameters()
      if (is.null(catalogue)) read_parameters() else catalogue
    })
    params <- reactive(entry_parameters(con, display_parameters()))
    display_result_types <- DBI::dbGetQuery(
      con, "SELECT result_type_id, result_type FROM discrete.result_types ORDER BY result_type"
    )
    result_types <- display_result_types[display_result_types$result_type != "aquacache", , drop = FALSE]
    field_result_type_ids <- result_types$result_type_id[
      tolower(trimws(result_types$result_type)) == "field"
    ]
    field_result_type_id <- if (length(field_result_type_ids) == 1L) {
      as.integer(field_result_type_ids[[1]])
    } else {
      NA_integer_
    }
    is_field_result_type <- function(result_type_id) {
      result_type_id <- addDiscData_int(result_type_id)
      !is.na(field_result_type_id) &&
        !is.na(result_type_id) &&
        result_type_id == field_result_type_id
    }
    result_conditions <- DBI::dbGetQuery(
      con,
      "SELECT result_condition_id, result_condition
         FROM discrete.result_conditions
        ORDER BY result_condition"
    )
    matrix_states <- DBI::dbGetQuery(
      con,
      "SELECT matrix_state_id, matrix_state_code, matrix_state_name
         FROM public.matrix_states
        ORDER BY matrix_state_id"
    )
    sample_fractions <- DBI::dbGetQuery(
      con,
      "SELECT sample_fraction_id, sample_fraction
         FROM discrete.sample_fractions
        ORDER BY sample_fraction"
    )
    result_value_types <- DBI::dbGetQuery(
      con,
      "SELECT result_value_type_id, result_value_type
         FROM discrete.result_value_types
        ORDER BY result_value_type"
    )
    reporting_bases <- DBI::dbGetQuery(
      con,
      "SELECT reporting_basis_id, reporting_basis
         FROM discrete.reporting_bases
        ORDER BY reporting_basis"
    )
    chemistry_catalogues <- YGwater:::chemistry_metadata_catalogues(con)
    sample_qualifiers <- DBI::dbGetQuery(
      con,
      "SELECT qualifier_type_id, qualifier_type_description
         FROM public.qualifier_types
        ORDER BY qualifier_type_description"
    )
    protocols_methods <- discrete_protocol_server(
      input,
      session,
      con,
      contexts = list(
        mapping_protocol = function() {
          row <- selected_mapping_row()
          if (is.null(row)) {
            return(NULL)
          }
          list(
            data$raw_file_path,
            row[c(
              "source_code",
              "source_parameter_code",
              "source_unit",
              "source_matching_values",
              "parameter_mapping_id"
            )]
          )
        },
        manual_protocol = function() {
          if (is.null(selected_sample_row())) {
            return(NULL)
          }
          list(
            selected_sample_key(),
            selected_result_index(),
            result_form_revision()
          )
        }
      )
    )
    grade_types <- DBI::dbGetQuery(
      con,
      "SELECT grade_type_id, grade_type_description
         FROM public.grade_types
        ORDER BY grade_type_description"
    )
    approval_types <- DBI::dbGetQuery(
      con,
      "SELECT approval_type_id, approval_type_description
         FROM public.approval_types
        ORDER BY approval_type_description"
    )
    laboratories <- DBI::dbGetQuery(
      con,
      "SELECT lab_id, lab_name
         FROM discrete.laboratories
        ORDER BY lab_name"
    )
    read_locations <- function() {
      out <- DBI::dbGetQuery(
        con,
        "SELECT l.location_id, l.location_code, l.name, l.alias, l.latitude, l.longitude,
                lt.type_suffix, (to_jsonb(lt)->>'default_media_id')::integer AS default_media_id,
                array_to_json(ARRAY(SELECT lp.project_id FROM public.locations_projects lp
                  WHERE lp.location_id=l.location_id))::text AS project_ids
           FROM public.locations l
           LEFT JOIN public.location_types lt ON lt.type_id = l.location_type
          ORDER BY l.name, l.location_code"
      )
      out$project_ids <- I(lapply(out$project_ids, jsonlite::fromJSON))
      out
    }
    locations <- reactiveVal(read_locations())
    location_networks <- DBI::dbGetQuery(
      con,
      "SELECT network_id, name FROM public.networks ORDER BY name"
    )
    location_projects <- DBI::dbGetQuery(
      con,
      "SELECT project_id, name FROM public.projects ORDER BY name"
    )
    location_project_id <- reactive({
      value <- addDiscData_int(input$location_mapping_project)
      if (is.na(value)) NULL else value
    })
    output$location_mapping_project_ui <- renderUI({
      selectizeInput(
        ns("location_mapping_project"),
        "Project for location mappings",
        choices = c(
          "All projects (resolve unambiguous matches)" = "",
          stats::setNames(
            as.character(location_projects$project_id),
            location_projects$name
          )
        ),
        selected = isolate(input$location_mapping_project),
        # options = list(placeholder = "Choose a project"),
        options = list(placeholder = "Choose a project to narrow mappings"),
        width = "100%"
      )
    })
    observeEvent(
      location_project_id(),
      {
        if (!is.null(data$raw_file_path)) {
          data$preview_is_stale <- TRUE
          tryCatch(
            refresh_current_preview(selected_profile(), preserve_edits = TRUE),
            error = function(e) {
              showNotification(conditionMessage(e), type = "error")
            }
          )
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    sub_locations <- DBI::dbGetQuery(
      con,
      "SELECT sub_location_id, sub_location_name, location_id
         FROM public.sub_locations
        ORDER BY sub_location_name"
    )
    media <- DBI::dbGetQuery(
      con,
      "SELECT media_id, media_type, default_matrix_state_id FROM public.media_types ORDER BY media_type"
    )
    collection_methods <- DBI::dbGetQuery(
      con,
      "SELECT collection_method_id, collection_method FROM discrete.collection_methods ORDER BY collection_method"
    )
    sample_types <- DBI::dbGetQuery(
      con,
      "SELECT sample_type_id, sample_type, requires_location, requires_sample_group
       FROM discrete.sample_types
       ORDER BY sample_type"
    )
    organizations <- reactiveVal(DBI::dbGetQuery(
      con,
      "SELECT organization_id, name
         FROM public.organizations
        ORDER BY name"
    ))
    sample_organization_inputs <- c(
      edit_sample_owner = "Choose a value",
      edit_sample_contributor = "None",
      edit_sample_commissioning_org = "None",
      edit_sample_sampling_org = "None"
    )
    organization_choices <- function(blank_label = NULL, selected = NULL) {
      rows <- organizations()
      choices <- stats::setNames(as.character(rows$organization_id), rows$name)
      missing <- setdiff(as.character(selected), c("", NA_character_, choices))
      if (length(missing)) {
        choices <- c(
          choices,
          stats::setNames(missing, paste("Organization ID", missing))
        )
      }
      if (is.null(blank_label)) {
        return(choices)
      }
      c(stats::setNames("", blank_label), choices)
    }
    sample_organization_input <- function(field, label, selected) {
      selected <- if (is.na(selected)) "" else as.character(selected)
      # Refresh choices in place so new organizations do not reset the editor.
      selectizeInput(
        ns(field),
        label,
        choices = isolate(organization_choices(
          sample_organization_inputs[[field]],
          selected
        )),
        selected = selected,
        options = list(create = can_create_organization)
      )
    }
    update_sample_organization <- function(field, selected) {
      updateSelectizeInput(
        session,
        field,
        choices = organization_choices(
          sample_organization_inputs[[field]],
          selected
        ),
        selected = as.character(selected)
      )
    }
    location_types <- DBI::dbGetQuery(
      con,
      "SELECT type_id, type
         FROM public.location_types
        ORDER BY type"
    )
    location_share_choices <- addDiscData_share_choices(
      con,
      "public.locations"
    )
    sample_group_share_choices <- addDiscData_share_choices(
      con,
      "discrete.sample_groups"
    )
    sample_share_choices <- addDiscData_share_choices(
      con,
      "discrete.samples"
    )
    observe_share_selection <- function(input_id) {
      observeEvent(
        input[[input_id]],
        {
          selected <- as.character(input[[input_id]])
          if (length(selected) > 1L && "public_reader" %in% selected) {
            updateSelectizeInput(
              session,
              input_id,
              selected = "public_reader"
            )
          }
        },
        ignoreInit = TRUE
      )
    }
    observe_share_selection("new_sample_group_share_with")
    observe_share_selection("edit_sample_share_with")
    quick_elevation_datum <- DBI::dbGetQuery(
      con,
      "SELECT datum_id
         FROM public.datum_list
        WHERE datum_name_en = 'CGVD2013:2010'
        ORDER BY datum_id
        LIMIT 1"
    )$datum_id
    read_sample_groups <- function() {
      DBI::dbGetQuery(
        con,
        "SELECT sample_group_id, group_type, group_code, group_name
         FROM discrete.sample_groups
         WHERE active
         ORDER BY start_datetime DESC NULLS LAST, sample_group_id DESC"
      )
    }
    initial_sample_groups <- read_sample_groups()
    sample_groups <- reactiveVal(initial_sample_groups)
    sample_group_types <- DBI::dbGetQuery(
      con,
      "SELECT group_type, group_type_name
       FROM discrete.sample_group_types
       WHERE active
       ORDER BY sort_order"
    )
    pending_sample_group <- reactiveVal(NULL)

    pending_location_selection <- reactiveVal(character(0))
    pending_location_new <- reactiveVal(NULL)
    pending_sublocation_selection <- reactiveVal(character(0))
    pending_sublocation_new <- reactiveVal(NULL)

    update_location_selectize <- function(selected) {
      updateSelectizeInput(
        session,
        "edit_sample_location",
        choices = addDiscData_location_choices(
          locations(),
          include_blank = TRUE
        ),
        selected = normalize_selectize_values(selected)
      )
    }

    update_sublocation_selectize <- function(selected = NULL) {
      args <- list(
        session = session,
        inputId = "edit_sample_sublocation",
        choices = stats::setNames(
          sub_locations$sub_location_id,
          sub_locations$sub_location_name
        )
      )
      if (!is.null(selected)) {
        args$selected <- normalize_selectize_values(selected)
      }
      do.call(updateSelectizeInput, args)
    }

    group_rows <- initial_sample_groups
    observeEvent(
      input$ui_ready,
      {
        update_sublocation_selectize()
        updateSelectizeInput(
          session,
          "edit_sample_group",
          choices = stats::setNames(
            as.character(group_rows$sample_group_id),
            addDiscData_sample_group_labels(group_rows)
          )
        )
      },
      once = TRUE,
      ignoreInit = TRUE
    )
    parameter_requirement <- function(parameter_id, requirement) {
      parameter_id <- addDiscData_int(parameter_id)
      parameter_rows <- params()
      parameter_index <- match(parameter_id, parameter_rows$parameter_id)
      if (
        is.na(parameter_id) ||
          is.na(parameter_index) ||
          !requirement %in% names(parameter_rows)
      ) {
        return(FALSE)
      }
      isTRUE(as.logical(parameter_rows[[requirement]][[parameter_index]]))
    }
    output$manual_chemistry_requirements <- renderUI({
      parameter_id <- addDiscData_int(input$manual_parameter)
      parameter_rows <- params()
      parameter_index <- match(parameter_id, parameter_rows$parameter_id)
      if (is.na(parameter_id) || is.na(parameter_index)) {
        return(helpText(
          "Select a parameter to see its required analytical fields."
        ))
      }

      parameter_row <- parameter_rows[parameter_index, ]
      required_fields <- c(
        sample_fraction = "Sample fraction",
        reporting_basis = "Reporting basis",
        result_speciation = "Chemical form / species scope",
        result_target = "Analytical target / material",
        endpoint = "Endpoint determination"
      )
      required_fields <- unname(required_fields[vapply(
        names(required_fields),
        function(field) isTRUE(as.logical(parameter_row[[field]][[1]])),
        logical(1)
      )])

      condition_fields <- c(
        "analysis_conditions_required_keys",
        "analysis_conditions_required_keys_by_matrix"
      )
      has_condition_requirements <- any(vapply(
        condition_fields,
        function(field) {
          if (!field %in% names(parameter_row)) {
            return(FALSE)
          }
          value <- parameter_row[[field]][[1]]
          if (is.null(value) || !length(value) || all(is.na(value))) {
            return(FALSE)
          }
          if (is.list(value)) {
            return(length(unlist(value, recursive = TRUE)) > 0L)
          }
          text <- as.character(value[[1]])
          if (!nzchar(text)) {
            return(FALSE)
          }
          parsed <- tryCatch(
            jsonlite::fromJSON(text, simplifyVector = FALSE),
            error = function(e) text
          )
          length(unlist(parsed, recursive = TRUE)) > 0L
        },
        logical(1)
      ))
      if (has_condition_requirements) {
        required_fields <- c(
          required_fields,
          "Additional analysis conditions (may depend on matrix)"
        )
      }

      if (length(required_fields)) {
        tags$div(
          class = "alert alert-info",
          tags$strong(paste0(
            "Required fields for ",
            parameter_row$param_name[[1]],
            ": "
          )),
          paste0(paste(required_fields, collapse = "; "), ".")
        )
      } else {
        helpText(paste0(
          "No required sample fraction, reporting basis, chemical form, target, or endpoint for ",
          parameter_row$param_name[[1]],
          ". Any analysis-condition rules are checked when you add the result."
        ))
      }
    })
    validate_parameter_mapping_descriptors <- function(
      parameter_id,
      sample_fraction_id,
      reporting_basis_id,
      chemistry = list(),
      matrix_state_id = 1L
    ) {
      row <- as.data.frame(
        c(
          list(
            parameter_id = parameter_id,
            sample_fraction_id = sample_fraction_id,
            reporting_basis_id = reporting_basis_id,
            matrix_state_id = matrix_state_id
          ),
          chemistry
        ),
        stringsAsFactors = FALSE
      )
      AquaCache::validateResultChemistry(
        NULL,
        row,
        parameters = params(),
        matrix_states = matrix_states
      )
      invisible(TRUE)
    }
    observeEvent(
      input$manual_parameter,
      {
        parameter_id <- addDiscData_int(input$manual_parameter)
        if (is.na(parameter_id)) {
          fraction_placeholder <- "Select a parameter first"
          descriptor_placeholder <- "Select a parameter first"
        } else {
          fraction_placeholder <- if (
            parameter_requirement(
              parameter_id,
              "sample_fraction"
            )
          ) {
            "Required for selected parameter"
          } else {
            "Optional"
          }
          descriptor_placeholder <- if (
            parameter_requirement(
              parameter_id,
              "reporting_basis"
            )
          ) {
            "Required for selected parameter"
          } else {
            "Optional"
          }
        }
        updateSelectizeInput(
          session,
          "manual_sample_fraction",
          options = list(placeholder = fraction_placeholder)
        )
        updateSelectizeInput(
          session,
          "manual_descriptor",
          options = list(placeholder = descriptor_placeholder)
        )
      },
      ignoreInit = FALSE
    )
    sample_matrix_defaults <- reactiveVal(list())
    suggested_medium <- reactiveVal(NA_integer_)
    observeEvent(input$edit_sample_media, {
      if (isTRUE(input$edit_sample_media == "")) return()
      state <- medium_matrix(media, input$edit_sample_media)
      if (!is.na(state) && !identical(input$edit_sample_media, initial_medium())) {
        updateSelectizeInput(session, "sample_matrix_default", selected = as.character(state))
      }
      initial_medium(NULL)
    }, ignoreNULL = TRUE)
    initial_medium <- reactiveVal(NULL)
    observeEvent(
      input$edit_sample_location,
      {
        resolved <- resolve_selectize_lookup_values(
          input$edit_sample_location,
          locations()$location_id,
          locations()$name
        )
        pending_location_selection(resolved$existing_selection)
        suggestion <- location_medium(locations(), resolved$existing_selection)
        current <- addDiscData_int(input$edit_sample_media)
        if (is.na(current) || (!is.na(suggested_medium()) && identical(current, suggested_medium()))) {
          updateSelectizeInput(session, "edit_sample_media",
            selected = if (is.na(suggestion)) "" else as.character(suggestion))
          suggested_medium(suggestion)
        }
        if (!length(resolved$new_values)) {
          pending_location_new(NULL)
          if (resolved$used_label_match) {
            update_location_selectize(resolved$existing_selection)
          }
          return()
        }
        pending_location_new(resolved$last_new_value)
        showModal(modalDialog(
          sprintf("Add location '%s'?", pending_location_new()),
          footer = tagList(
            actionButton(ns("cancel_add_location_prompt"), "No"),
            actionButton(ns("goto_add_loc"), "Yes")
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(input$cancel_add_location_prompt, {
      update_location_selectize(pending_location_selection())
      pending_location_new(NULL)
      removeModal()
    })

    observeEvent(input$goto_add_loc, {
      new_location <- pending_location_new()
      update_location_selectize(pending_location_selection())
      pending_location_new(NULL)
      removeModal()
      outputs$change_tab <- "addLocation"
      outputs$location <- new_location
    })

    observeEvent(
      input$edit_sample_sublocation,
      {
        resolved <- resolve_selectize_lookup_values(
          input$edit_sample_sublocation,
          sub_locations$sub_location_id,
          sub_locations$sub_location_name
        )
        pending_sublocation_selection(resolved$existing_selection)
        if (!length(resolved$new_values)) {
          pending_sublocation_new(NULL)
          if (resolved$used_label_match) {
            update_sublocation_selectize(resolved$existing_selection)
          }
          return()
        }
        pending_sublocation_new(resolved$last_new_value)
        showModal(modalDialog(
          sprintf("Add sub-location '%s'?", pending_sublocation_new()),
          footer = tagList(
            actionButton(ns("cancel_add_sublocation_prompt"), "No"),
            actionButton(ns("goto_add_subloc"), "Yes")
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(input$cancel_add_sublocation_prompt, {
      update_sublocation_selectize(pending_sublocation_selection())
      pending_sublocation_new(NULL)
      removeModal()
    })

    observeEvent(input$goto_add_subloc, {
      new_sublocation <- pending_sublocation_new()
      update_sublocation_selectize(pending_sublocation_selection())
      pending_sublocation_new(NULL)
      removeModal()
      outputs$change_tab <- "addSubLocation"
      outputs$sub_location <- new_sublocation
    })

    reload_profiles <- function(selected = NULL) {
      profile_load_error(NULL)
      profiles <- tryCatch(
        addDiscData_read_profiles(con),
        error = function(e) {
          profile_load_error(e$message)
          addDiscData_empty_profiles()
        }
      )
      profiles$profile_key <- addDiscData_profile_key(
        profiles$source_code,
        profiles$profile_code
      )
      import_profiles(profiles)
      if (is.null(selected)) {
        current <- addDiscData_first(input$import_profile, "")
        selected <- if (current %in% profiles$profile_key) {
          current
        } else if (nrow(profiles)) {
          profiles$profile_key[[1]]
        } else {
          character()
        }
      }
      choices <- stats::setNames(
        profiles$profile_key,
        paste(profiles$source_code, profiles$profile_name, sep = " - ")
      )
      updateSelectizeInput(
        session,
        "import_profile",
        choices = choices,
        selected = selected
      )
    }
    observeEvent(
      input$ui_ready,
      reload_profiles(),
      once = TRUE,
      ignoreInit = TRUE
    )
    if (is.null(session$userData$import_setup_revision)) {
      session$userData$import_setup_revision <- reactiveVal(0L)
    }
    observeEvent(
      session$userData$import_setup_revision(),
      {
        reload_profiles(selected = isolate(input$import_profile))
        mapping_revision(mapping_revision() + 1L)
        if (!is.null(data$preview_profile_key)) data$preview_is_stale <- TRUE
      },
      ignoreInit = TRUE
    )

    output$import_profile_status <- renderUI({
      error <- profile_load_error()
      if (!is.null(error)) {
        return(tags$div(class = "alert alert-danger", error))
      }
      if (!nrow(import_profiles())) {
        return(tags$div(
          class = "alert alert-warning",
          "No workbook formats are saved yet. Use Discrete data → Manage import setups to create one."
        ))
      }
      NULL
    })

    output$negative_mdl_exclusion_status <- renderUI({
      if (isTRUE(data$preview_is_stale)) {
        tags$small(
          class = "text-warning",
          "The file, format, time zone or MDL settings changed. Parse the workbook again before uploading."
        )
      }
    })

    observeEvent(input$open_import_setup, {
      outputs$change_tab <- "importSetup"
    })
    selected_profile <- reactive({
      profiles <- import_profiles()
      req(nrow(profiles), input$import_profile)
      hit <- profiles[
        profiles$profile_key == input$import_profile,
        ,
        drop = FALSE
      ]
      validate(need(nrow(hit) == 1L, "Select an import profile."))
      hit
    })

    output$workbook_clock <- renderUI({
      zone <- addDiscData_workbook_timezone(selected_profile())
      selectInput(ns("workbook_timezone"), "Workbook time zone (UTC offset)",
        choices = c(stats::setNames("parser", paste("Parser default —", zone)), input_timezone_choices()),
        selected = "parser", selectize = FALSE)
    })
    output$workbook_clock_status <- renderUI({
      profile <- selected_profile()
      zone <- addDiscData_workbook_timezone(profile, input$workbook_timezone)
      example <- addDiscData_datetime("2026-09-11", "20:00", tz = zone)
      tags$div(class = "alert alert-info", role = "status",
        tags$strong(paste("Reading collection and analysis times in", zone)),
        tags$p(paste("For example, 2026-09-11 20:00 becomes",
          format(example, "%Y-%m-%d %H:%M UTC", tz = "UTC"), "in the preview and database.")),
        "Choose UTC+00:00 for data already in UTC. Fixed offsets apply to every date. Explicit offsets in supported timestamps take precedence.",
        tags$p("Changing the time zone requires a new parse and clears preview edits."))
    })

    observeEvent(selected_profile(), {
      rules <- addDiscData_profile_value(selected_profile(), "validation_rules", list())
      standard <- identical(rules$preprocessor_id, "aquacache_standard")
      if (standard) updateCheckboxInput(session, "negative_values_are_mdl", value = FALSE)
      shinyjs::toggleState("negative_values_are_mdl", condition = !standard)
    })
    output$standard_template <- downloadHandler(
      filename = function() paste0("AquaCache-standard-v1-", Sys.Date(), ".xlsx"),
      content = function(file) {
        adapter <- addDiscData_preprocessor("aquacache_standard")
        adapter$write(session$userData$AquaCache, file,
          file.path(addDiscData_preprocessor_directory, "standard-v1.xlsx"))
      },
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    )

    output$import_preprocessor_instructions <- renderUI({
      profile <- selected_profile()
      adapter <- addDiscData_preprocessor(
        addDiscData_profile_value(
          profile,
          "validation_rules",
          list()
        )$preprocessor_id
      )
      addDiscData_preprocessor_instructions(adapter)
    })

    processed_workbook_rows <- reactive({
      rows <- data$analyte_exclusions$preprocessing$rows
      req(
        input$file,
        !is.null(rows),
        identical(input$entry_mode, "file"),
        isFALSE(data$preview_is_stale),
        identical(input$file$datapath, data$raw_file_path),
        identical(input$import_profile, data$preview_profile_key)
      )
      rows
    })
    output$processed_workbook_download <- renderUI({
      processed_workbook_rows()
      downloadButton(ns("download_processed_workbook"), "See processed file")
    })
    output$download_processed_workbook <- downloadHandler(
      filename = function() {
        name <- req(input$file$name[[1L]])
        paste0(tools::file_path_sans_ext(basename(name)), "-preprocessed.xlsx")
      },
      content = function(file) {
        addDiscData_write_processed_workbook(processed_workbook_rows(), file)
      },
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    )

    import_worker <- YGwater:::mirai_worker_environment(c(
      "addDiscData_parse_upload",
      "addDiscData_run_mapping_save",
      "addDiscData_run_location_create",
      "addDiscData_run_upload"
    ))
    import_worker$addDiscData_negative_mdl_parameter_rules <-
      addDiscData_negative_mdl_parameter_rules
    import_worker$addDiscData_negative_mdl_unit_rules <-
      addDiscData_negative_mdl_unit_rules
    import_worker$addDiscData_preprocessor_directory <-
      addDiscData_preprocessor_directory

    preview_parse_task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          tryCatch(
            list(
              ok = TRUE,
              request = request,
              parsed = addDiscData_parse_upload(
                request$path,
                request$profile,
                negative_values_are_mdl = request$negative_values_are_mdl,
                negative_mdl_exclusions = request$negative_mdl_exclusions,
                keep_processed_rows = TRUE
              )
            ),
            error = function(e) {
              list(ok = FALSE, message = conditionMessage(e))
            }
          )
        },
        request = request,
        addDiscData_parse_upload = import_worker$addDiscData_parse_upload,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("preview_file")

    save_mapping <- function(request) {
      mirai::mirai(
        {
          tryCatch(
            addDiscData_run_mapping_save(request),
            error = function(e) {
              list(
                ok = FALSE,
                saved = FALSE,
                request = request,
                message = conditionMessage(e)
              )
            }
          )
        },
        request = request,
        addDiscData_run_mapping_save = import_worker$addDiscData_run_mapping_save,
        .compute = "YGwater_aqualink"
      )
    }
    parameter_mapping_save_task <- ExtendedTask$new(save_mapping) |>
      bslib::bind_task_button("save_parameter_mappings")

    location_mapping_save_task <- ExtendedTask$new(save_mapping) |>
      bslib::bind_task_button("save_location_mapping")

    location_create_task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          tryCatch(
            addDiscData_run_location_create(request),
            error = function(e) {
              list(ok = FALSE, message = conditionMessage(e))
            }
          )
        },
        request = request,
        addDiscData_run_location_create = import_worker$addDiscData_run_location_create,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("create_new_locations")

    upload_task <- ExtendedTask$new(function(request) {
      mirai::mirai(
        {
          tryCatch(
            addDiscData_run_upload(request),
            error = function(e) {
              list(ok = FALSE, message = conditionMessage(e))
            }
          )
        },
        request = request,
        addDiscData_run_upload = import_worker$addDiscData_run_upload,
        .compute = "YGwater_aqualink"
      )
    }) |>
      bslib::bind_task_button("upload")
    upload_report <- reactiveVal()
    upload_summary <- reactive(req(upload_report())$summary)

    refresh_current_preview <- function(
      profile,
      preserve_edits = TRUE,
      parsed = NULL,
      snapshot = NULL
    ) {
      con <- session$userData$AquaCache
      path <- data$raw_file_path
      if (
        is.null(path) ||
          !length(path) ||
          is.na(path) ||
          !nzchar(path) ||
          !file.exists(path)
      ) {
        if (!is.null(data$preview_profile_key)) {
          data$preview_is_stale <- TRUE
        }
        return(invisible(FALSE))
      }
      data$preview_is_stale <- TRUE
      upload_options <- list(
        negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
        negative_mdl_exclusions = data$negative_mdl_exclusions,
        workbook_timezone = input$workbook_timezone,
        location_project_id = location_project_id()
      )
      if (is.null(parsed)) {
        configuration <- addDiscData_preview_configuration(
          con,
          profile,
          options = upload_options
        )
        profile <- configuration$profile
        snapshot <- configuration$snapshot
        parsed <- addDiscData_parse_upload(
          path,
          profile,
          negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
          negative_mdl_exclusions = data$negative_mdl_exclusions,
          keep_processed_rows = TRUE
        )
      }
      if (
        is.null(snapshot) ||
          !identical(
            snapshot,
            addDiscData_mapping_snapshot(con, profile, options = upload_options)
          )
      ) {
        stop(
          "The parser settings or mappings changed while parsing the workbook. Parse the workbook again."
        )
      }
      exclusion_report <- attr(parsed, "analyte_exclusions")
      if (
        !identical(
          snapshot$preprocessor,
          exclusion_report$preprocessing[c("id", "version")]
        )
      ) {
        stop(
          "The preprocessor version changed during the preview. Parse the file again."
        )
      }
      location_mappings <- AquaCache::getImportLocationMappings(
        con = con,
        source_code = profile$source_code[[1]],
        profile_code = profile$profile_code[[1]],
        active = TRUE
      )
      mapped_location_ids <- if (
        nrow(location_mappings) && "location_id" %in% names(location_mappings)
      ) {
        suppressWarnings(as.integer(location_mappings$location_id))
      } else {
        integer()
      }
      # Import setup may reference a location created after this module loaded.
      if (
        any(
          !is.na(mapped_location_ids) &
            !mapped_location_ids %in% locations()$location_id
        )
      ) {
        # Both editors rebuild their choices from this catalogue. The sample
        # editor takes its selection from the refreshed preview row.
        locations(read_locations())
      }
      parsed <- addDiscData_location_match(
        parsed,
        locations(),
        location_mappings,
        project_id = location_project_id()
      )
      parsed <- addDiscData_apply_workbook_sample_metadata(
        parsed,
        sample_types,
        locations(),
        media,
        exclusion_report$preprocessing
      )
      parsed <- addDiscData_apply_mappings(
        parsed,
        session$userData$AquaCache,
        profile_code = profile$profile_code[[1]],
        preprocessing = exclusion_report$preprocessing
      )
      parsed <- parsed[names(addDiscData_empty_table())]
      if (
        !identical(
          snapshot,
          addDiscData_mapping_snapshot(con, profile, options = upload_options)
        )
      ) {
        stop(
          "The parser settings or mappings changed while preparing the preview. Parse the workbook again."
        )
      }
      data$preview_mapping_snapshot <- snapshot
      data$df <- if (preserve_edits) {
        addDiscData_merge_preview_edits(
          parsed,
          data$df,
          data$preview_base
        )
      } else {
        sample_link_originals(list())
        stored_result_changes(list())
        rm(list = ls(stored_result_cache), envir = stored_result_cache)
        parsed
      }
      data$df <- addDiscData_apply_blank_sample_types(data$df, sample_types)
      data$analyte_exclusions <- exclusion_report
      data$preview_base <- parsed
      data$preview_profile_key <- addDiscData_profile_key(
        profile$source_code[[1]],
        profile$profile_code[[1]]
      )
      data$negative_mdl_choices <- addDiscData_negative_mdl_choices(parsed)
      data$negative_mdl_profile_key <- data$preview_profile_key
      data$preview_is_stale <- !is.null(input$file) &&
        !identical(input$file$datapath, path)
      invisible(TRUE)
    }

    apply_mapping_save_result <- function(result) {
      request <- result$request
      label <- if (identical(request$kind, "parameter")) {
        "parameter mapping"
      } else {
        "location mapping"
      }
      if (isTRUE(result$saved)) {
        mapping_revision(mapping_revision() + 1L)
      }
      if (!isTRUE(result$ok)) {
        if (isTRUE(result$saved) && isTRUE(request$refresh_preview)) {
          data$preview_is_stale <- TRUE
        }
        showNotification(
          if (isTRUE(result$saved)) {
            paste("Saved", label, "but preview refresh failed:", result$message)
          } else {
            paste("Saving", label, "failed:", result$message)
          },
          type = if (isTRUE(result$saved)) "warning" else "error"
        )
        return(invisible(NULL))
      }

      refreshed <- FALSE
      if (!is.null(result$parsed)) {
        current_path <- if (is.null(input$file)) {
          NULL
        } else {
          input$file$datapath
        }
        still_current <- identical(current_path, request$path) &&
          identical(data$raw_file_path, request$path) &&
          identical(data$preview_profile_key, request$profile_key)
        current_snapshot <- if (still_current) {
          tryCatch(
            addDiscData_mapping_snapshot(
              con,
              request$profile,
              options = list(
                negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
                negative_mdl_exclusions = data$negative_mdl_exclusions,
                workbook_timezone = input$workbook_timezone,
                location_project_id = location_project_id()
              )
            ),
            error = function(e) e
          )
        } else {
          NULL
        }
        if (
          still_current &&
            !is.null(result$mapping_snapshot) &&
            identical(result$mapping_snapshot, current_snapshot)
        ) {
          data$df <- addDiscData_merge_preview_edits(
            result$parsed,
            data$df,
            data$preview_base
          )
          data$analyte_exclusions <- attr(result$parsed, "analyte_exclusions")
          data$preview_base <- result$parsed
          data$preview_profile_key <- request$profile_key
          data$preview_mapping_snapshot <- result$mapping_snapshot
          data$negative_mdl_choices <- addDiscData_negative_mdl_choices(
            result$parsed
          )
          data$negative_mdl_profile_key <- request$profile_key
          data$preview_is_stale <- FALSE
          refreshed <- TRUE
        } else if (!is.null(data$preview_profile_key)) {
          data$preview_is_stale <- TRUE
        }
      }

      message <- if (!isTRUE(request$refresh_preview)) {
        paste("Saved", label, ". Preview a workbook to apply it.")
      } else if (refreshed) {
        paste(
          "Saved",
          label,
          "and refreshed the preview while retaining your sample edits."
        )
      } else {
        paste(
          "Saved",
          label,
          "but the preview could not be confirmed against the current workbook and configuration. Parse the workbook again."
        )
      }
      message <- paste(
        message,
        "Saved mappings apply immediately to new previews and imports."
      )
      showNotification(
        message,
        type = if (refreshed || !request$refresh_preview) {
          "message"
        } else {
          "warning"
        }
      )
      invisible(NULL)
    }

    observeEvent(parameter_mapping_save_task$result(), {
      apply_mapping_save_result(parameter_mapping_save_task$result())
    })

    observeEvent(location_mapping_save_task$result(), {
      apply_mapping_save_result(location_mapping_save_task$result())
    })

    # result() is unavailable at startup. Observe its first completed value.
    observeEvent(
      location_create_task$result(),
      {
        result <- location_create_task$result()
        if (!isTRUE(result$ok)) {
          showNotification(
            paste("Creating locations failed:", result$message),
            type = "error",
            duration = 12
          )
          return()
        }

        same_context <- identical(result$path, data$raw_file_path) &&
          identical(result$location_project_id, location_project_id()) &&
          identical(
            addDiscData_profile_key(
              result$profile$source_code,
              result$profile$profile_code
            ),
            tryCatch(
              {
                current <- selected_profile()
                addDiscData_profile_key(
                  current$source_code,
                  current$profile_code
                )
              },
              error = function(e) NULL
            )
          )
        if (same_context) {
          created_location_sources(unique(c(
            created_location_sources(),
            result$sources
          )))
          new_location_map_row(NULL)
          new_location_map_selection(NULL)
          new_location_map_center(list(lat = 64, lon = -135, zoom = 4))
          new_location_map_zoom(NA_real_)
        }
        mapping_revision(mapping_revision() + 1L)
        locations(read_locations())
        refresh_error <- tryCatch(
          {
            if (!same_context) {
              data$preview_is_stale <- TRUE
              stop(
                "The workbook, format or mapping project changed during creation. Preview the current workbook again."
              )
            }
            if (
              isTRUE(refresh_current_preview(
                result$profile,
                preserve_edits = TRUE
              ))
            ) {
              NULL
            } else {
              "The locations and mappings were saved. Preview the file again to apply them."
            }
          },
          error = function(e) e$message
        )
        summary_rows <- lapply(seq_len(nrow(result$added)), function(i) {
          tags$tr(
            tags$td(result$added$name[[i]]),
            tags$td(result$added$location_code[[i]])
          )
        })
        showModal(modalDialog(
          title = "New locations created",
          tags$p(
            "Elevations are fetched from web services when a usable value is available."
          ),
          tags$table(
            class = "table table-sm",
            tags$thead(tags$tr(
              tags$th("Location name"),
              tags$th("Location code")
            )),
            tags$tbody(summary_rows)
          ),
          if (any(result$elevation_fallback)) {
            tags$p(
              class = "text-warning",
              paste0(
                "Elevation services could not provide an elevation for ",
                paste(result$names[result$elevation_fallback], collapse = ", "),
                ". Elevation was set to 0 m using the assumed datum. Review these locations under Locations -> Add/modify locations."
              )
            )
          },
          if (is.null(refresh_error)) {
            tags$p(
              "The location list and source mapping table have been refreshed."
            )
          } else {
            tags$p(
              class = "text-warning",
              paste("The locations were created, but:", refresh_error)
            )
          },
          tags$p(
            "For further changes, go to Locations -> Add/modify locations."
          ),
          easyClose = TRUE,
          footer = modalButton("Close")
        ))
      }
    )

    observeEvent(
      input$file,
      {
        selected_path <- if (is.null(input$file)) {
          NULL
        } else {
          input$file$datapath
        }
        if (!identical(selected_path, data$selected_file_path)) {
          if (!is.null(data$selected_file_path)) {
            updateSelectInput(session, "workbook_timezone", selected = "parser")
          }
          data$negative_mdl_exclusions <- addDiscData_negative_mdl_defaults()
          data$negative_mdl_choices <- data.frame()
          data$negative_mdl_profile_key <- NULL
          updateCheckboxInput(session, "negative_values_are_mdl", value = FALSE)
        }
        data$selected_file_path <- selected_path
        if (
          !is.null(data$preview_profile_key) &&
            !identical(selected_path, data$raw_file_path)
        ) {
          data$preview_is_stale <- TRUE
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(
      list(input$negative_values_are_mdl, input$workbook_timezone),
      {
        if (!is.null(data$preview_profile_key)) {
          data$preview_is_stale <- TRUE
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$configure_negative_mdl_exclusions,
      {
        req(isTRUE(input$negative_values_are_mdl))
        exclusions <- data$negative_mdl_exclusions
        pairs <- data$negative_mdl_choices
        data$negative_mdl_modal <- list(
          path = data$selected_file_path,
          profile = input$import_profile,
          pairs = pairs
        )

        source_choices <- function(rules, values, selected) {
          normalized <- addDiscData_negative_mdl_normalize(values)
          keep <- nzchar(normalized) & !duplicated(normalized)
          keys <- paste0("value:", normalized[keep], recycle0 = TRUE)
          custom <- setdiff(selected[startsWith(selected, "value:")], keys)
          c(
            stats::setNames(unname(rules), paste(names(rules), "(default)")),
            stats::setNames(keys, values[keep]),
            stats::setNames(custom, substring(custom, 7L))
          )
        }
        selectize_options <- list(
          plugins = list("remove_button"),
          create = I(
            "function(input) {
            const label = input.trim();
            if (!label) return false;
            return { value: 'value:' + label.toLowerCase(), text: label };
          }"
          )
        )
        showModal(modalDialog(
          title = "Excluded parameters and units",
          tags$p(
            "Negative results stay signed when they match any selected exclusion. Add or remove entries for this upload, including the defaults. You can type a source parameter name, code, or unit."
          ),
          selectizeInput(
            ns("negative_mdl_parameter_exclusions"),
            "Parameters",
            choices = source_choices(
              addDiscData_negative_mdl_parameter_rules,
              c(pairs$parameter_code, pairs$parameter_name),
              exclusions$parameters
            ),
            selected = exclusions$parameters,
            multiple = TRUE,
            options = selectize_options
          ),
          selectizeInput(
            ns("negative_mdl_unit_exclusions"),
            "Units",
            choices = source_choices(
              addDiscData_negative_mdl_unit_rules,
              pairs$unit,
              exclusions$units
            ),
            selected = exclusions$units,
            multiple = TRUE,
            options = selectize_options
          ),
          if (nrow(pairs)) {
            selectizeInput(
              ns("negative_mdl_exclusion_ids"),
              "Specific parameter and unit combinations",
              choices = stats::setNames(pairs$choice_id, pairs$label),
              selected = pairs$choice_id[pairs$key %in% exclusions$pairs],
              multiple = TRUE,
              options = list(plugins = list("remove_button"))
            )
          },
          easyClose = TRUE,
          size = "l",
          footer = tagList(
            modalButton("Cancel"),
            actionButton(
              ns("apply_negative_mdl_exclusions"),
              "Apply selection"
            )
          )
        ))
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$apply_negative_mdl_exclusions,
      {
        context <- data$negative_mdl_modal
        data$negative_mdl_modal <- NULL
        removeModal()
        req(
          !is.null(context),
          isTRUE(input$negative_values_are_mdl),
          identical(context$path, data$selected_file_path),
          identical(context$profile, input$import_profile)
        )
        pairs <- context$pairs
        exclusions <- list(
          parameters = sort(unique(as.character(
            input$negative_mdl_parameter_exclusions
          ))),
          units = sort(unique(as.character(
            input$negative_mdl_unit_exclusions
          ))),
          pairs = sort(unique(as.character(
            pairs$key[pairs$choice_id %in% input$negative_mdl_exclusion_ids]
          )))
        )
        if (!identical(exclusions, data$negative_mdl_exclusions)) {
          data$negative_mdl_exclusions <- exclusions
          data$negative_mdl_profile_key <- input$import_profile
          if (!is.null(data$preview_profile_key)) {
            data$preview_is_stale <- TRUE
          }
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(
      input$import_profile,
      {
        if (
          !is.null(data$negative_mdl_profile_key) &&
            !identical(input$import_profile, data$negative_mdl_profile_key)
        ) {
          data$negative_mdl_exclusions <- addDiscData_negative_mdl_defaults()
          data$negative_mdl_choices <- data.frame()
          data$negative_mdl_profile_key <- NULL
          updateCheckboxInput(session, "negative_values_are_mdl", value = FALSE)
        }
        if (
          identical(input$entry_mode, "file") &&
            !is.null(data$raw_file_path) &&
            !identical(input$import_profile, data$preview_profile_key)
        ) {
          profile <- tryCatch(selected_profile(), error = function(e) NULL)
          # The replacement selector has not reached the browser yet.
          # Do not carry an explicit offset across a format change.
          if (!is.null(input$workbook_timezone) && input$workbook_timezone != "parser") {
            data$preview_is_stale <- TRUE
            return()
          }
          if (!is.null(profile) && nrow(profile)) {
            tryCatch(
              {
                refreshed <- refresh_current_preview(
                  profile,
                  preserve_edits = TRUE
                )
                if (!isTRUE(refreshed)) {
                  showNotification(
                    "The earlier upload is no longer available. Select the file again and preview it.",
                    type = "warning"
                  )
                }
              },
              error = function(e) {
                showNotification(
                  paste("Refreshing the preview failed:", e$message),
                  type = "error"
                )
              }
            )
          }
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(input$preview_file, {
      req(input$file)
      configuration <- tryCatch(
        addDiscData_preview_configuration(
          con,
          selected_profile(),
          options = list(
            negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
            negative_mdl_exclusions = data$negative_mdl_exclusions,
            workbook_timezone = input$workbook_timezone,
            location_project_id = location_project_id()
          )
        ),
        error = function(e) e
      )
      if (inherits(configuration, "error")) {
        data$preview_is_stale <- TRUE
        showNotification(
          paste("Preview failed:", configuration$message),
          type = "error"
        )
        return()
      }
      profile <- configuration$profile
      path <- input$file$datapath
      profile_key <- addDiscData_profile_key(
        profile$source_code[[1]],
        profile$profile_code[[1]]
      )
      same_file <- identical(data$raw_file_path, path) &&
        identical(data$preview_mapping_snapshot$upload_options$workbook_timezone, input$workbook_timezone) &&
        identical(data$preview_profile_key, profile_key)
      data$raw_file_path <- path
      data$preview_is_stale <- TRUE
      if (!same_file) {
        data$df <- addDiscData_empty_table()
        data$preview_base <- addDiscData_empty_table()
        data$removed_sample_keys <- character()
        data$analyte_exclusions <- NULL
        sample_qualifier_map(list())
        sample_observer_map(list())
        sample_share_map(list())
        sample_link_originals(list())
        stored_result_changes(list())
        rm(list = ls(stored_result_cache), envir = stored_result_cache)
        selected_sample_keys(NULL)
        selected_result_indices(NULL)
        pending_sample_group(NULL)
      }
      preview_parse_task$invoke(list(
        path = path,
        profile = profile,
        mapping_snapshot = configuration$snapshot,
        profile_key = profile_key,
        same_file = same_file,
        negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
        negative_mdl_exclusions = data$negative_mdl_exclusions,
        workbook_timezone = input$workbook_timezone,
        location_project_id = location_project_id()
      ))
    })

    observeEvent(preview_parse_task$result(), {
      result <- preview_parse_task$result()
      if (!isTRUE(result$ok)) {
        showNotification(
          paste("Preview failed:", result$message),
          type = "error"
        )
        return()
      }

      request <- result$request
      current_path <- if (is.null(input$file)) {
        NULL
      } else {
        input$file$datapath
      }
      current_profile <- tryCatch(selected_profile(), error = function(e) NULL)
      current_profile_key <- if (
        !is.null(current_profile) && nrow(current_profile)
      ) {
        addDiscData_profile_key(
          current_profile$source_code[[1]],
          current_profile$profile_code[[1]]
        )
      } else {
        NULL
      }
      if (
        !identical(current_path, request$path) ||
          !identical(current_profile_key, request$profile_key) ||
          !identical(input$workbook_timezone, request$workbook_timezone) ||
          !identical(
            isTRUE(input$negative_values_are_mdl),
            isTRUE(request$negative_values_are_mdl)
          ) ||
          !identical(
            data$negative_mdl_exclusions,
            request$negative_mdl_exclusions
          )
      ) {
        showNotification(
          paste(
            "The file, format, time zone or MDL options changed while the file was being parsed. ",
            "Click 'Parse file' to parse the current selection again."
          ),
          type = "warning"
        )
        return()
      }

      tryCatch(
        {
          refresh_current_preview(
            request$profile,
            preserve_edits = request$same_file,
            parsed = result$parsed,
            snapshot = request$mapping_snapshot
          )
          showNotification(
            sprintf(
              "Parsed %s result rows from %s sample(s).",
              nrow(data$df),
              length(unique(data$df$sample_key))
            )
          )
        },
        error = function(e) {
          showNotification(
            paste("Preview failed:", e$message),
            type = "error"
          )
        }
      )
    })

    output$mapping_available <- renderText({
      rows <- data$df
      file_rows <- addDiscData_present(rows$source_code) &
        !rows$source_code %in% "YGwater-manual" &
        !rows$sample_key %in% data$removed_sample_keys
      result_mapping <- is.na(rows$preview_removed_result_key) &
        (addDiscData_present(rows$source_parameter_code) |
          addDiscData_present(rows$source_result_flag))
      location_mapping <- addDiscData_present(rows$source_location_name) &
        is.na(addDiscData_blank_sample_kind(rows$source_location_name))
      available <- !is.null(data$preview_profile_key) &&
        any(file_rows & (result_mapping | location_mapping))
      if (available) "true" else "false"
    })
    outputOptions(output, "mapping_available", suspendWhenHidden = FALSE)

    observeEvent(
      list(data$preview_base, data$preview_is_stale),
      {
        req(isFALSE(data$preview_is_stale), !is.null(data$preview_profile_key))
        # Re-evaluate after a successful parse or mapping refresh. Reading the
        # staged rows here (inside observeEvent's isolate) lets users subsequently
        # open or close the panel without ordinary preview edits overriding them.
        rows <- data$df
        rows <- rows[
          addDiscData_present(rows$source_code) &
            !rows$source_code %in% "YGwater-manual" &
            !rows$sample_key %in% data$removed_sample_keys,
          ,
          drop = FALSE
        ]
        active_results <- is.na(rows$preview_removed_result_key)
        needs_mapping <- c(
          parameters = any(active_results & is.na(rows$parameter_id)),
          locations = any(
            addDiscData_present(rows$source_location_name) &
              is.na(addDiscData_blank_sample_kind(rows$source_location_name)) &
              is.na(rows$location_id)
          ),
          flags = any(
            active_results &
              addDiscData_present(rows$source_result_flag) &
              !addDiscData_present(rows$result_flag_action)
          )
        )
        if (any(needs_mapping)) {
          bslib::accordion_panel_set(
            "mapping_sections",
            values = names(needs_mapping)[needs_mapping],
            session = session
          )
          bslib::accordion_panel_set(
            "mapping_accordion",
            values = "mappings",
            session = session
          )
        } else {
          bslib::accordion_panel_close(
            "mapping_sections",
            TRUE,
            session = session
          )
          bslib::accordion_panel_close(
            "mapping_accordion",
            TRUE,
            session = session
          )
        }
      },
      ignoreInit = TRUE
    )

    output$analyte_exclusions <- renderUI({
      report <- data$analyte_exclusions
      req(!is.null(report))
      tagList(
        addDiscData_preprocessor_omissions(report),
        tags$details(
          tags$summary(sprintf(
            "%s analyte rows found; %s excluded; %s retained",
            report$found,
            report$excluded,
            report$retained
          )),
          tags$p("Exclusions match the source's configured analyte names."),
          tags$ul(lapply(seq_len(nrow(report$details)), function(i) {
            tags$li(sprintf(
              "%s (%s rows): source exclusion list",
              report$details$analyte[[i]],
              report$details$rows[[i]]
            ))
          }))
        )
      )
    })

    # Keep stable draft indices (negative for stored results) and sample keys
    # across paging and sorting. Editors only ever receive one identity.
    selected_result_indices <- reactiveVal(NULL)
    selected_result_index <- reactive({
      indices <- selected_result_indices()
      if (length(indices) == 1L) indices[[1L]]
    })
    stored_result_changes <- reactiveVal(list())
    stored_result_cache <- new.env(parent = emptyenv())
    stored_results_revision <- reactiveVal(0L)
    sample_form_revision <- reactiveVal(0L)
    result_form_revision <- reactiveVal(0L)
    selected_sample_keys <- reactiveVal(NULL)
    selected_sample_key <- reactive({
      keys <- selected_sample_keys()
      if (length(keys) == 1L) keys[[1L]]
    })
    observeEvent(
      input$sample_location_summary_rows_selected,
      {
        rows <- sample_location_rows()
        index <- input$sample_location_summary_rows_selected
        keys <- if (length(index) && all(index %in% seq_len(nrow(rows)))) {
          rows$sample_key[sort(unique(index))]
        }
        if (!identical(keys, selected_sample_keys())) selected_result_indices(NULL)
        selected_sample_keys(keys)
      },
      ignoreNULL = FALSE,
      ignoreInit = FALSE
    )

    selected_sample_row <- reactive({
      rows <- sample_location_rows()
      if (!nrow(rows)) {
        return(NULL)
      }
      key <- selected_sample_key()
      if (is.null(key)) {
        return(NULL)
      }
      index <- which(rows$sample_key == key)
      if (!length(index)) {
        return(NULL)
      }
      rows[index[[1]], , drop = FALSE]
    })

    observeEvent(
      input$new_sample,
      {
        selected_sample_keys(NULL)
        selected_result_indices(NULL)
        sample_form_revision(sample_form_revision() + 1L)
        result_form_revision(result_form_revision() + 1L)
        pending_sample_group(NULL)
        DT::selectRows(
          DT::dataTableProxy("data_table", session = session),
          NULL
        )
        bslib::accordion_panel_open(
          "sample_detail_accordion",
          "sample_details",
          session = session
        )
        DT::selectRows(
          DT::dataTableProxy("sample_location_summary", session = session),
          NULL
        )
      },
      ignoreInit = TRUE
    )

    pending_organization <- reactiveVal(NULL)
    lapply(names(sample_organization_inputs), function(field) {
      observeEvent(
        input[[field]],
        {
          column <- sample_bulk_columns[[sub("^edit_sample_", "", field)]]
          staged <- selected_sample_row()[[column]]
          if (identical(as.character(input[[field]]), as.character(staged))) {
            return()
          }
          rows <- organizations()
          resolved <- resolve_selectize_lookup_values(
            input[[field]],
            rows$organization_id,
            rows$name
          )
          if (!length(resolved$new_values) || !can_create_organization) {
            if (resolved$used_label_match || length(resolved$new_values)) {
              update_sample_organization(field, resolved$existing_selection)
            }
            return()
          }
          pending_organization(list(
            field = field,
            selected = resolved$existing_selection
          ))
          showModal(modalDialog(
            title = "Add new organization",
            textInput(
              ns("new_org_name"),
              "Organization name",
              resolved$last_new_value
            ),
            textInput(
              ns("new_org_name_fr"),
              "Organization name (French, optional)"
            ),
            textInput(ns("new_org_contact"), "Contact name (optional)"),
            textInput(ns("new_org_phone"), "Contact phone (optional)"),
            textInput(ns("new_org_email"), "Contact email (optional)"),
            textAreaInput(ns("new_org_note"), "Contact note (optional)"),
            footer = tagList(
              actionButton(ns("cancel_new_organization"), "Cancel"),
              actionButton(ns("save_new_organization"), "Add organization")
            ),
            easyClose = FALSE
          ))
        },
        ignoreInit = TRUE
      )
    })

    observeEvent(input$cancel_new_organization, {
      pending <- req(pending_organization())
      update_sample_organization(pending$field, pending$selected)
      pending_organization(NULL)
      removeModal()
    })

    observeEvent(input$save_new_organization, {
      pending <- req(pending_organization())
      req(can_create_organization)
      org_name <- trimws(addDiscData_first(input$new_org_name, ""))
      if (!nzchar(org_name)) {
        showNotification("Enter an organization name.", type = "error")
        return()
      }
      rows <- organizations()
      organization_id <- match_lookup_id_by_label(
        org_name,
        rows$organization_id,
        rows$name
      )
      message <- "Existing organization selected."
      if (!length(organization_id)) {
        org <- tryCatch(
          {
            optional_fields <- c(
              "new_org_name_fr",
              "new_org_contact",
              "new_org_phone",
              "new_org_email",
              "new_org_note"
            )
            params <- lapply(optional_fields, function(field) {
              value <- trimws(addDiscData_first(input[[field]], ""))
              if (nzchar(value)) value else NA_character_
            })
            inserted <- DBI::dbGetQuery(
              con,
              "INSERT INTO public.organizations (name, name_fr, contact_name, phone, email, note)
             VALUES ($1, $2, $3, $4, $5, $6)
             ON CONFLICT (name) DO NOTHING
             RETURNING organization_id, name",
              params = c(list(org_name), params)
            )
            if (nrow(inserted)) {
              message <- "Organization created."
              inserted
            } else {
              DBI::dbGetQuery(
                con,
                "SELECT organization_id, name FROM public.organizations WHERE name = $1",
                params = list(org_name)
              )
            }
          },
          error = function(e) e
        )
        if (inherits(org, "error")) {
          showNotification(
            paste("Creating organization failed:", conditionMessage(org)),
            type = "error"
          )
          return()
        }
        if (!nrow(org)) {
          showNotification("The organization is unavailable.", type = "error")
          return()
        }
        rows <- rbind(rows, org)
        organizations(rows[order(rows$name), , drop = FALSE])
        organization_id <- org$organization_id
      }
      for (field in names(sample_organization_inputs)) {
        selected <- if (identical(field, pending$field)) {
          organization_id
        } else {
          input[[field]]
        }
        update_sample_organization(field, selected)
      }
      pending_organization(NULL)
      removeModal()
      showNotification(message, type = "message")
    })

    pending_observer_selection <- reactiveVal(NULL)
    observeEvent(
      input$edit_sample_observers,
      {
        rows <- observers()
        resolved <- resolve_selectize_lookup_values(
          input$edit_sample_observers,
          rows$observer_id,
          addDiscData_observer_labels(rows)
        )
        if (!length(resolved$new_values) || !can_create_observer) {
          if (resolved$used_label_match || length(resolved$new_values)) {
            updateSelectizeInput(
              session,
              "edit_sample_observers",
              choices = observer_choices(),
              selected = resolved$existing_selection
            )
          }
          return()
        }
        pending_observer_selection(resolved$existing_selection)
        name <- strsplit(resolved$last_new_value, "[[:space:]]+")[[1L]]
        showModal(modalDialog(
          title = "Add new observer",
          textInput(ns("new_observer_first"), "First name", name[[1L]]),
          textInput(
            ns("new_observer_last"),
            "Last name",
            paste(name[-1L], collapse = " ")
          ),
          textInput(ns("new_observer_org"), "Organization"),
          footer = tagList(
            actionButton(ns("cancel_new_observer"), "Cancel"),
            actionButton(ns("save_new_observer"), "Add observer")
          ),
          easyClose = FALSE
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(input$cancel_new_observer, {
      selected <- pending_observer_selection()
      req(!is.null(selected))
      updateSelectizeInput(
        session,
        "edit_sample_observers",
        choices = observer_choices(),
        selected = selected
      )
      pending_observer_selection(NULL)
      removeModal()
    })

    observeEvent(
      input$save_new_observer,
      {
        selected <- pending_observer_selection()
        req(!is.null(selected), can_create_observer)
        first <- trimws(addDiscData_first(input$new_observer_first, ""))
        last <- trimws(addDiscData_first(input$new_observer_last, ""))
        organization <- trimws(addDiscData_first(input$new_observer_org, ""))
        if (!nzchar(first) || !nzchar(last) || !nzchar(organization)) {
          showNotification(
            "Observer first name, last name, and organization are required.",
            type = "error"
          )
          return()
        }
        current_observers <- observers()
        label <- paste0(first, " ", last, " (", organization, ")")
        existing <- which(
          addDiscData_observer_labels(current_observers) == label
        )
        message <- "Existing observer selected."
        if (length(existing)) {
          observer_id <- current_observers$observer_id[[existing[[1]]]]
        } else {
          observer_id <- tryCatch(
            {
              inserted <- DBI::dbGetQuery(
                con,
                "INSERT INTO instruments.observers (
                 observer_first, observer_last, organization
               ) VALUES ($1, $2, $3)
               ON CONFLICT (observer_first, observer_last, organization) DO NOTHING
               RETURNING observer_id",
                params = list(first, last, organization)
              )$observer_id
              if (length(inserted)) {
                message <- "Observer created."
                inserted
              } else {
                DBI::dbGetQuery(
                  con,
                  "SELECT observer_id FROM instruments.observers
                  WHERE observer_first = $1 AND observer_last = $2 AND organization = $3",
                  params = list(first, last, organization)
                )$observer_id
              }
            },
            error = function(e) e
          )
          if (inherits(observer_id, "error")) {
            showNotification(
              paste("Creating observer failed:", conditionMessage(observer_id)),
              type = "error"
            )
            return()
          }
          if (!length(observer_id)) {
            showNotification("The observer is unavailable.", type = "error")
            return()
          }
          current_observers <- rbind(
            current_observers,
            data.frame(
              observer_id = as.integer(observer_id),
              observer_first = first,
              observer_last = last,
              organization = organization,
              stringsAsFactors = FALSE
            )
          )
          observers(current_observers)
        }
        selected_ids <- unique(c(
          selected,
          as.character(observer_id)
        ))
        updateSelectizeInput(
          session,
          "edit_sample_observers",
          choices = observer_choices(current_observers),
          selected = selected_ids
        )
        pending_observer_selection(NULL)
        removeModal()
        showNotification(message, type = "message")
      },
      ignoreInit = TRUE
    )

    output$result_editor <- renderUI({
      result_form_revision()
      sample <- selected_sample_row()
      if (is.null(sample)) {
        return(helpText(
          "Create or select a sample above before entering results."
        ))
      }
      row <- selected_result_row()
      editing <- !is.null(row)
      stored <- !is.null(row$result_id)
      if (stored && identical(row$mapping_status, "Removal pending")) {
        return(helpText("Undo the pending removal before editing this result."))
      }
      if (
        stored && (isTRUE(row$protected) || !isTRUE(check_results$can_update))
      ) {
        return(helpText(
          "This existing result is protected or your role cannot edit it."
        ))
      }
      value <- function(field, default = character()) {
        if (!editing) {
          return(default)
        }
        x <- row[[field]]
        if (!length(x) || is.na(x[[1]])) {
          return(NULL)
        }
        x[[1]]
      }
      tagList(
        YGwater:::shiny_ui_ready(ns("result_editor_ready")),
        tags$div(
          class = "alert alert-info",
          paste(
            if (stored) {
              sprintf("Editing AquaCache result %s for sample", row$result_id)
            } else if (editing) {
              "Editing a result for sample"
            } else {
              "Creating a new result for sample"
            },
            sample$source_sample_id[[1]]
          )
        ),
        uiOutput(ns("manual_chemistry_requirements")),
        fluidRow(
          column(
            3,
            selectizeInput(
              ns("manual_parameter"),
              "Parameter",
              choices = NULL,
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Select a parameter"
              ),
              width = "100%"
            )
          ),
          column(
            3,
            selectizeInput(
              ns("manual_sample_fraction"),
              "Sample fraction",
              choices = stats::setNames(
                sample_fractions$sample_fraction_id,
                sample_fractions$sample_fraction
              ),
              selected = value("sample_fraction_id", character()),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Select a parameter first"
              ),
              width = "100%"
            )
          ),
          column(
            2,
            selectizeInput(
              ns("manual_descriptor"),
              "Reporting basis",
              choices = stats::setNames(
                reporting_bases$reporting_basis_id,
                reporting_bases$reporting_basis
              ),
              selected = value("reporting_basis_id", character()),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Select a parameter first"
              ),
              width = "100%"
            )
          ),
          column(
            2,
            selectizeInput(
              ns("manual_matrix_state"),
              "Matrix state",
              choices = stats::setNames(
                matrix_states$matrix_state_id,
                matrix_states$matrix_state_name
              ),
              selected = value("matrix_state_id", {
                state <- sample_matrix_defaults()[[sample$sample_key[[1L]]]]
                if (!length(state) || is.na(state)) state <- medium_matrix(media, sample$media_id)
                if (is.na(state)) character() else as.character(state)
              }),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Mandatory"
              ),
              width = "100%"
            )
          ),
          column(
            2,
            selectizeInput(
              ns("manual_result_type"),
              "Result type",
              choices = stats::setNames(
                result_types$result_type_id,
                result_types$result_type
              ),
              selected = value("result_type_id", character()),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Mandatory"
              ),
              width = "100%"
            )
          )
        ),
        uiOutput(ns("manual_target_unit")),
        tags$hr(),
        fluidRow(
          column(
            3,
            numericInput(
              ns("manual_result"),
              "Result value - leave blank if result condition applies",
              value = value("result", NA_real_),
              width = "100%"
            )
          ),
          column(
            3,
            selectizeInput(
              ns("manual_result_value_type"),
              "Result value type",
              choices = stats::setNames(
                result_value_types$result_value_type_id,
                result_value_types$result_value_type
              ),
              selected = value("result_value_type_id", character()),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Mandatory"
              ),
              width = "100%"
            )
          ),
          column(
            3,
            selectizeInput(
              ns("manual_result_condition"),
              "Result condition",
              choices = stats::setNames(
                result_conditions$result_condition_id,
                result_conditions$result_condition
              ),
              selected = value("result_condition_id", character()),
              multiple = TRUE,
              options = list(
                maxItems = 1,
                placeholder = "Only use if result value is blank"
              ),
              width = "100%"
            )
          ),
          column(
            3,
            numericInput(
              ns("manual_condition_value"),
              "Result condition value",
              value = value("result_condition_value", NA_real_),
              width = "100%"
            )
          )
        ),
        tags$details(
          tags$summary("Chemical form, target and analysis conditions"),
          chemistry_metadata_ui(
            ns,
            "manual_chem_",
            chemistry_catalogues,
            if (editing) row else list()
          )
        ),
        tags$hr(),
        fluidRow(
          column(
            3,
            discrete_protocol_input(
              ns("manual_protocol"),
              isolate(protocols_methods()),
              selected = value("protocol_method_id", character())
            )
          ),
          column(9, uiOutput(ns("manual_lab_metadata")))
        ),
        shinyWidgets::airDatepickerInput(
          ns("manual_analysis_datetime"),
          "Analysis datetime (optional)",
          value = value("analysis_datetime", NULL),
          timepicker = TRUE,
          update_on = "change",
          tz = "UTC",
          timepickerOpts = shinyWidgets::timepickerOptions(
            minutesStep = 15,
            timeFormat = "HH:mm"
          )
        ),
        tags$hr(),
        fluidRow(
          column(
            2,
            selectizeInput(
              ns("manual_grade"),
              "Grade",
              choices = c(
                "Unspecified" = "",
                stats::setNames(
                  grade_types$grade_type_id,
                  grade_types$grade_type_description
                )
              ),
              selected = value("grade_type_id", ""),
              width = "100%"
            )
          ),
          column(
            2,
            selectizeInput(
              ns("manual_approval"),
              "Approval",
              choices = c(
                "Unspecified" = "",
                stats::setNames(
                  approval_types$approval_type_id,
                  approval_types$approval_type_description
                )
              ),
              selected = value("approval_type_id", ""),
              width = "100%"
            )
          ),
          column(
            8,
            textAreaInput(
              ns("manual_note"),
              "Result note",
              value = value("note", ""),
              placeholder = "Optional result-specific note",
              width = "100%"
            )
          )
        ),
        actionButton(
          ns("add_manual_result"),
          if (editing) {
            "Save result changes"
          } else {
            "Create new result"
          }
        )
      )
    })

    result_parameter_choices <- reactive(addDiscData_parameter_choices(params()))
    observeEvent(
      input$result_editor_ready,
      {
        # The editor is recreated on selection. Populate its large catalogue only
        # after those controls have bound, and reuse the cached choice labels.
        row <- selected_result_row()
        updateSelectizeInput(
          session,
          "manual_parameter",
          choices = result_parameter_choices(),
          selected = if (is.null(row) || is.na(row$parameter_id[[1]])) {
            character()
          } else {
            as.character(row$parameter_id[[1]])
          },
          server = TRUE
        )
      },
      ignoreInit = TRUE
    )

    output$manual_target_unit <- renderUI({
      unit <- addDiscData_target_unit(
        params(),
        addDiscData_int(input$manual_parameter),
        addDiscData_int(input$manual_matrix_state),
        matrix_states
      )
      helpText(paste(
        "Result and condition values use the target unit:",
        if (length(unit) && addDiscData_present(unit)) {
          unit
        } else {
          "Select a parameter and matrix"
        }
      ))
    })

    output$manual_lab_metadata <- renderUI({
      result_form_revision()
      if (is_field_result_type(input$manual_result_type)) {
        return(NULL)
      }
      row <- selected_result_row()
      fluidRow(
        column(
          4,
          selectizeInput(
            ns("manual_laboratory"),
            "Laboratory",
            choices = stats::setNames(
              laboratories$lab_id,
              laboratories$lab_name
            ),
            selected = if (is.null(row) || is.na(row$lab_id[[1]])) {
              character()
            } else {
              row$lab_id[[1]]
            },
            multiple = TRUE,
            options = list(
              maxItems = 1,
              placeholder = "Enter if applicable"
            ),
            width = "100%"
          )
        ),
        column(
          4,
          textInput(
            ns("manual_lab_report"),
            "Lab report number",
            value = if (is.null(row) || is.na(row$lab_report_no[[1]])) {
              ""
            } else {
              row$lab_report_no[[1]]
            },
            placeholder = "Optional",
            width = "100%"
          )
        ),
        column(
          4,
          textInput(
            ns("manual_lab_sample"),
            "Lab sample number",
            value = if (is.null(row) || is.na(row$lab_sample_no[[1]])) {
              ""
            } else {
              row$lab_sample_no[[1]]
            },
            placeholder = "Optional",
            width = "100%"
          )
        )
      )
    })

    observeEvent(
      input$create_sample_group,
      {
        if (!isTRUE(check_groups$can_create_group[[1]])) {
          showNotification(
            "Your database role cannot create sample groups.",
            type = "error"
          )
          return()
        }
        if (!nrow(sample_group_types)) {
          showNotification(
            "No active sample-group types are available.",
            type = "error"
          )
          return()
        }
        existing <- selected_sample_row()
        owner_id <- if (is.null(existing)) {
          addDiscData_int(input$edit_sample_owner)
        } else {
          addDiscData_int(existing$owner[[1]])
        }
        group_owner_choices <- organization_choices()
        if (is.na(owner_id) && length(group_owner_choices)) {
          owner_id <- group_owner_choices[[1]]
        }
        default_type <- if ("trip" %in% sample_group_types$group_type) {
          "trip"
        } else {
          sample_group_types$group_type[[1]]
        }
        showModal(modalDialog(
          title = "Create sample group",
          helpText(
            "Use a group for samples connected by a trip, field event, cooler, shipment, lab batch, or quality-control set. Create it once, then assign each sample to the right group in Sample details."
          ),
          selectizeInput(
            ns("new_sample_group_type"),
            "Group type",
            choices = stats::setNames(
              sample_group_types$group_type,
              sample_group_types$group_type_name
            ),
            selected = default_type,
            options = list(placeholder = "Choose a group type", maxItems = 1),
            width = "100%"
          ),
          textInput(
            ns("new_sample_group_name"),
            "Group name",
            placeholder = "For example: Tatchun Creek trip, 2026-07-23",
            width = "100%"
          ),
          textInput(
            ns("new_sample_group_code"),
            "Group code (optional)",
            placeholder = "Use the trip, cooler, shipment, or batch code if available",
            width = "100%"
          ),
          selectizeInput(
            ns("new_sample_group_owner"),
            "Owner",
            choices = group_owner_choices,
            selected = as.character(owner_id),
            options = list(placeholder = "Choose an owner", maxItems = 1),
            width = "100%"
          ),
          textAreaInput(
            ns("new_sample_group_note"),
            "Note (optional)",
            rows = 2,
            placeholder = "Add context that will help identify this group later",
            width = "100%"
          ),
          selectizeInput(
            ns("new_sample_group_share_with"),
            "Visible to",
            choices = sample_group_share_choices,
            selected = "public_reader",
            multiple = TRUE,
            options = list(
              placeholder = "All users",
              plugins = list("remove_button"),
              dropdownParent = "body"
            )
          ),
          helpText(
            "New sample groups are visible to all users by default. To restrict visibility, remove All users and then select one or more access groups."
          ),
          footer = tagList(
            actionButton(ns("cancel_new_sample_group"), "Cancel"),
            actionButton(
              ns("save_new_sample_group"),
              "Create group and select it",
              class = "btn-primary"
            )
          ),
          easyClose = FALSE,
          size = "l",
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$cancel_new_sample_group,
      removeModal(),
      ignoreInit = TRUE
    )

    observeEvent(
      input$save_new_sample_group,
      {
        group_type <- trimws(addDiscData_first(
          input$new_sample_group_type,
          ""
        ))
        group_name <- trimws(addDiscData_first(
          input$new_sample_group_name,
          ""
        ))
        group_code <- trimws(addDiscData_first(
          input$new_sample_group_code,
          ""
        ))
        group_owner <- addDiscData_int(input$new_sample_group_owner)
        group_note <- trimws(addDiscData_first(
          input$new_sample_group_note,
          ""
        ))
        group_share_with <- tryCatch(
          addDiscData_share_selection(
            input$new_sample_group_share_with,
            sample_group_share_choices
          ),
          error = function(e) e
        )
        if (inherits(group_share_with, "error")) {
          showNotification(
            paste(
              "Invalid sample-group sharing selection:",
              group_share_with$message
            ),
            type = "error"
          )
          return()
        }
        if (!group_type %in% sample_group_types$group_type) {
          showNotification("Choose a group type.", type = "error")
          return()
        }
        if (!nzchar(group_name) && !nzchar(group_code)) {
          showNotification(
            "Enter a group name or group code.",
            type = "error"
          )
          return()
        }
        if (is.na(group_owner)) {
          showNotification("Choose an owner for this group.", type = "error")
          return()
        }
        tryCatch(
          {
            inserted <- DBI::dbGetQuery(
              con,
              "INSERT INTO discrete.sample_groups (
             group_type, group_code, group_name, owner, note, share_with
           ) VALUES (
             $1, NULLIF($2::TEXT, ''), NULLIF($3::TEXT, ''), $4,
             NULLIF($5::TEXT, ''),
             $6::TEXT[]
           )
           RETURNING sample_group_id",
              params = list(
                group_type,
                group_code,
                group_name,
                group_owner,
                group_note,
                share_with_to_array(group_share_with)
              )
            )
            group_id <- as.integer(inserted$sample_group_id[[1]])
            existing <- selected_sample_row()
            pending_sample_group(list(
              sample_key = if (is.null(existing)) {
                NA_character_
              } else {
                as.character(existing$sample_key[[1]])
              },
              sample_group_id = group_id
            ))
            group_rows <- read_sample_groups()
            sample_groups(group_rows)
            updateSelectizeInput(
              session,
              "edit_sample_group",
              choices = c(
                "None" = "",
                stats::setNames(
                  as.character(group_rows$sample_group_id),
                  addDiscData_sample_group_labels(group_rows)
                )
              ),
              selected = as.character(group_id)
            )
            removeModal()
            showNotification(
              "Group created and selected. Save the sample details to keep the assignment.",
              type = "message",
              duration = 8
            )
          },
          error = function(e) {
            message_text <- if (
              grepl(
                "duplicate|unique",
                conditionMessage(e),
                ignore.case = TRUE
              )
            ) {
              "A group with that owner, type, and code already exists. Select it in Sample group or use a different code."
            } else {
              paste("Creating the sample group failed:", conditionMessage(e))
            }
            showNotification(message_text, type = "error", duration = 10)
          }
        )
      },
      ignoreInit = TRUE
    )

    can_link_existing_sample <- function() {
      allowed <- DBI::dbGetQuery(
        con,
        "SELECT has_table_privilege(current_user,'discrete.samples','UPDATE') AS allowed"
      )$allowed[[1]]
      if (!isTRUE(allowed)) {
        showNotification(
          "Appending to an existing sample requires sample update permission.",
          type = "error"
        )
      }
      isTRUE(allowed)
    }

    linked_sample_choices <- function(location_id) {
      at_location <- which(sub_locations$location_id == location_id)
      orgs <- organization_choices()
      list(
        sub_location_id = stats::setNames(
          sub_locations$sub_location_id[at_location],
          sub_locations$sub_location_name[at_location]
        ),
        collection_method_id = stats::setNames(
          collection_methods$collection_method_id,
          collection_methods$collection_method
        ),
        sample_type_id = stats::setNames(
          sample_types$sample_type_id,
          sample_types$sample_type
        ),
        sample_grade_type_id = stats::setNames(
          grade_types$grade_type_id,
          grade_types$grade_type_description
        ),
        sample_approval_type_id = stats::setNames(
          approval_types$approval_type_id,
          approval_types$approval_type_description
        ),
        owner = orgs,
        contributor = orgs,
        commissioning_org_id = orgs,
        sampling_org_id = orgs
      )
    }

    linked_sample_input <- function(id, field, value, choices, label) {
      if (field %in% names(choices)) {
        values <- choices[[field]]
        if (addDiscData_present(value) && !value %in% values) {
          values <- c(values, stats::setNames(value, paste("ID", value)))
        }
        return(selectInput(
          ns(id),
          label,
          choices = c("Unspecified" = "", values),
          selected = if (is.na(value)) "" else value
        ))
      }
      if (inherits(value, "POSIXct")) {
        return(textInput(
          ns(id),
          label,
          value = if (is.na(value)) {
            ""
          } else {
            format(
              value,
              "%Y-%m-%d %H:%M:%OS6",
              tz = "UTC"
            )
          },
          placeholder = "YYYY-MM-DD HH:MM:SS"
        ))
      }
      if (field == "sample_note") {
        return(textAreaInput(
          ns(id),
          label,
          if (is.na(value)) "" else value,
          width = "100%"
        ))
      }
      numericInput(ns(id), label, value)
    }

    read_linked_sample_input <- function(id, field, template, choices) {
      value <- input[[id]]
      if (is.null(value)) {
        return(template)
      }
      if (field %in% names(choices)) {
        return(addDiscData_int(value))
      }
      if (inherits(template, "POSIXct")) {
        value <- addDiscData_optional_text(value)
        if (
          identical(
            value,
            format(
              template,
              "%Y-%m-%d %H:%M:%OS6",
              tz = "UTC"
            )
          )
        ) {
          return(template)
        }
        stamp <- as.POSIXct(strptime(value, "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
        if (
          !is.na(value) &&
            (is.na(stamp) ||
              !grepl(
                "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}(\\.\\d+)?$",
                value
              ))
        ) {
          stop("Enter a valid UTC datetime as YYYY-MM-DD HH:MM:SS.")
        }
        return(stamp)
      }
      if (field == "sample_note") {
        # Preserve the text of an existing note when editing other fields.
        if (identical(value, template)) {
          return(template)
        }
        return(addDiscData_optional_text(value))
      }
      addDiscData_num(value)
    }

    stage_existing_samples <- function(keys, targets, merged) {
      rows <- data$df
      original <- sample_link_originals()
      share <- sample_share_map()
      fields <- c(
        addDiscData_linked_sample_fields,
        "sample_group_id",
        "location_mapping_status"
      )
      for (i in seq_along(keys)) {
        key <- keys[[i]]
        if (is.null(original[[key]])) {
          original[[key]] <- list(
            metadata = rows[match(key, rows$sample_key), fields, drop = FALSE],
            share = share[[key]]
          )
        }
        original[[key]]$stored <- targets[i, , drop = FALSE]
        share[[key]] <- jsonlite::fromJSON(targets$share_json[[i]])
      }
      data$df <- addDiscData_use_existing_sample(rows, keys, merged)
      sample_link_originals(original)
      sample_share_map(share)
    }

    output$sample_link_title <- renderText(sample_link_step()$title)
    output$sample_link_body <- renderUI(sample_link_step()$body)
    output$sample_link_action <- renderUI(sample_link_step()$action)

    show_sample_link_dialog <- function(title, ..., action, size) {
      pending_sample_merge(NULL)
      sample_link_step(list(
        title = title,
        body = tagList(...),
        action = action
      ))
      showModal(modalDialog(
        title = textOutput(ns("sample_link_title"), inline = TRUE),
        uiOutput(ns("sample_link_body")),
        footer = tagList(
          modalButton("Cancel"),
          uiOutput(ns("sample_link_action"), inline = TRUE)
        ),
        size = size,
        easyClose = TRUE
      ))
    }

    review_sample_merge <- function(keys, targets) {
      pending_sample_merge(NULL)
      rows <- data$df[match(keys, data$df$sample_key), , drop = FALSE]
      originals <- sample_link_originals()
      merged <- targets
      labels <- addDiscData_sample_metadata()
      fields <- names(labels)
      review_id <- sample_merge_number() + 1L
      sample_merge_number(review_id)
      conflicts <- vector("list", length(keys))
      for (i in seq_along(keys)) {
        stored <- targets[i, , drop = FALSE]
        incoming <- originals[[keys[[i]]]]$metadata
        if (is.null(incoming)) {
          incoming <- rows[i, , drop = FALSE]
        }
        compared <- addDiscData_compare_sample_metadata(stored, incoming)
        for (field in compared$fill) {
          merged[[field]][i] <- incoming[[field]]
        }
        conflicts[[i]] <- list(
          incoming = incoming[fields],
          fields = compared$conflicts
        )
      }
      if (!any(lengths(lapply(conflicts, `[[`, "fields")))) {
        stage_existing_samples(keys, targets, merged)
        removeModal()
        return(invisible(NULL))
      }
      pending_sample_merge(list(
        keys = keys,
        targets = targets,
        merged = merged,
        conflicts = conflicts,
        rows = rows,
        file_path = data$raw_file_path,
        review_id = review_id
      ))
      conflict_body <- tagList(
        helpText(
          "Missing sample fields are filled from the incoming sample. Choose the values to use for the fields below. Changes are staged until upload."
        ),
        lapply(seq_along(keys), function(i) {
          conflict <- conflicts[[i]]
          if (!length(conflict$fields)) {
            return(NULL)
          }
          stored <- targets[i, , drop = FALSE]
          choices <- linked_sample_choices(stored$location_id)
          display <- function(value, field) {
            if (field %in% names(choices)) {
              index <- match(value, choices[[field]])
              if (!is.na(index)) return(names(choices[[field]])[[index]])
            }
            if (inherits(value, "POSIXct")) {
              return(format(value, "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
            }
            as.character(value)
          }
          tags$details(
            open = if (length(keys) == 1L) NA,
            class = "mb-3",
            tags$summary(sprintf(
              "%s to AquaCache sample %s (%s fields)",
              rows$source_sample_id[[i]],
              stored$sample_id,
              length(conflict$fields)
            )),
            lapply(conflict$fields, function(field) {
              id <- paste("merge_sample", review_id, i, field, sep = "_")
              tagList(
                radioButtons(
                  ns(id),
                  labels[[field]],
                  choiceNames = list(
                    tags$span(
                      style = "white-space: pre-wrap",
                      paste0(
                        "AquaCache · ",
                        display(stored[[field]], field)
                      )
                    ),
                    tags$span(
                      style = "white-space: pre-wrap",
                      paste0(
                        "Incoming · ",
                        display(conflict$incoming[[field]], field)
                      )
                    ),
                    "Enter a different value"
                  ),
                  choiceValues = c("stored", "incoming", "custom"),
                  selected = "stored",
                  width = "100%"
                ),
                conditionalPanel(
                  sprintf("input['%s'] === 'custom'", ns(id)),
                  linked_sample_input(
                    paste0(id, "_custom"),
                    field,
                    stored[[field]],
                    choices,
                    "Custom value"
                  )
                )
              )
            })
          )
        })
      )
      # Keep the Bootstrap modal open while swapping steps. Replacing the open
      # dialog would leave the page's original scroll lock in place on close.
      sample_link_step(list(
        title = "Review linked sample metadata",
        body = conflict_body,
        action = actionButton(
          ns("confirm_sample_merge"),
          "Link samples",
          class = "btn-primary"
        )
      ))
    }

    observeEvent(input$confirm_sample_merge, {
      pending <- pending_sample_merge()
      req(!is.null(pending))
      tryCatch(
        {
          index <- match(pending$keys, data$df$sample_key)
          if (
            isTRUE(data$preview_is_stale) ||
              anyNA(index) ||
              !identical(data$raw_file_path, pending$file_path) ||
              any(pending$keys %in% data$removed_sample_keys) ||
              !identical(data$df[index, , drop = FALSE], pending$rows) ||
              any(
                pending$targets$sample_id %in%
                  data$df$existing_sample_id[
                    !data$df$sample_key %in% pending$keys
                  ]
              )
          ) {
            stop("The preview changed. Review the sample matches again.")
          }
          merged <- pending$merged
          for (i in seq_along(pending$keys)) {
            conflict <- pending$conflicts[[i]]
            if (!length(conflict$fields)) {
              next
            }
            choices <- linked_sample_choices(merged$location_id[[i]])
            for (field in conflict$fields) {
              id <- paste(
                "merge_sample",
                pending$review_id,
                i,
                field,
                sep = "_"
              )
              choice <- input[[id]]
              req(choice %in% c("stored", "incoming", "custom"))
              merged[[field]][i] <- switch(
                choice,
                stored = merged[[field]][i],
                incoming = conflict$incoming[[field]],
                custom = read_linked_sample_input(
                  paste0(id, "_custom"),
                  field,
                  merged[[field]][i],
                  choices
                )
              )
            }
          }
          stage_existing_samples(pending$keys, pending$targets, merged)
          pending_sample_merge(NULL)
          removeModal()
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 8)
        }
      )
    })

    sample_match_windows <- c(
      "1 day" = 24L,
      "2 days" = 48L,
      "3 days" = 72L,
      "7 days" = 168L,
      "14 days" = 336L
    )

    search_sample_matches <- function(hours, sample_key = NULL) {
      if (isTRUE(data$preview_is_stale)) {
        stop("Refresh the workbook preview before finding sample matches.")
      }
      rows <- sample_location_rows()
      columns <- c(
        "sample_key",
        "source_sample_id",
        "source_location_name",
        "source_row_number",
        "location_id",
        "sub_location_id",
        "media_id",
        "sample_type_id",
        "datetime"
      )
      pending <- is.na(rows$existing_sample_id) &
        (is.null(sample_key) | rows$sample_key %in% sample_key)
      eligible <- pending & !is.na(rows$location_id) & !is.na(rows$datetime)
      samples <- rows[eligible, columns, drop = FALSE]
      visit_id <- addDiscData_int(input$field_visit_id)
      candidates <- addDiscData_unlinked_sample_candidates(
        session$userData$AquaCache,
        rows,
        visit_id,
        sample_key,
        hours,
        include_result_types = TRUE,
        exclude_linked_destinations = TRUE
      )
      sample_match_review(list(
        samples = samples,
        candidates = candidates,
        sample_key = sample_key,
        source_sample_id = rows$source_sample_id[match(
          sample_key,
          rows$sample_key
        )],
        hours = hours,
        visit_id = visit_id,
        incomplete = sum(pending & !eligible),
        file_path = data$raw_file_path
      ))
    }

    show_sample_match_review <- function(sample_key = NULL) {
      if (!nrow(sample_location_rows())) {
        showNotification(
          "Preview a file or enter sample results first.",
          type = "message"
        )
        return()
      }
      if (!can_link_existing_sample()) {
        return()
      }
      tryCatch(
        search_sample_matches(sample_match_windows[[1L]], sample_key),
        error = function(e) {
          sample_match_review(NULL)
          showNotification(conditionMessage(e), type = "error")
        }
      )
      if (is.null(sample_match_review())) {
        return()
      }
      show_sample_link_dialog(
        title = if (is.null(sample_key)) {
          "Review all existing sample matches"
        } else {
          paste("Review matches for", sample_match_review()$source_sample_id)
        },
        helpText(
          "Destinations are samples already saved in AquaCache. Candidates of the same sample type take precedence when available."
        ),
        fluidRow(
          column(
            4,
            selectInput(
              ns("sample_match_hours"),
              "Search window either side",
              choices = sample_match_windows,
              selected = sample_match_windows[[1L]]
            )
          ),
          column(
            8,
            tags$div(
              class = "mt-4",
              actionButton(ns("search_sample_matches"), "Search again"),
              actionButton(
                ns("select_unambiguous_matches"),
                "Select unambiguous matches"
              )
            )
          )
        ),
        uiOutput(ns("sample_match_summary")),
        DT::DTOutput(ns("sample_matches")),
        action = actionButton(
          ns("stage_sample_matches"),
          "Use selected matches",
          class = "btn-primary"
        ),
        size = "xl"
      )
    }

    observeEvent(input$review_sample_matches, {
      row <- selected_sample_row()
      if (is.null(row) || !is.na(row$existing_sample_id[[1L]])) {
        showNotification(
          "Select an unlinked sample in the Samples table.",
          type = "message"
        )
        return()
      }
      show_sample_match_review(row$sample_key[[1L]])
    })

    observeEvent(input$review_all_sample_matches, {
      show_sample_match_review()
    })

    observeEvent(input$search_sample_matches, {
      hours <- addDiscData_int(input$sample_match_hours)
      review <- req(sample_match_review())
      req(hours %in% sample_match_windows)
      tryCatch(
        search_sample_matches(hours, review$sample_key),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
        }
      )
    })

    output$sample_match_summary <- renderUI({
      review <- req(sample_match_review())
      window <- names(sample_match_windows)[match(
        review$hours,
        sample_match_windows
      )]
      if (!is.null(review$sample_key)) {
        return(tags$p(
          if (review$incomplete) {
            "This sample needs a mapped location and collection time."
          } else {
            sprintf(
              "Possible destinations for this sample within %s either side (%s).",
              window,
              nrow(review$candidates)
            )
          }
        ))
      }
      tags$p(sprintf(
        "Found %s possible links for %s of %s eligible samples within %s either side. %s need a mapped location or collection time.",
        nrow(review$candidates),
        length(unique(review$candidates$sample_key)),
        nrow(review$samples),
        window,
        review$incomplete
      ))
    })

    output$sample_matches <- DT::renderDT(
      {
        review <- req(sample_match_review())
        matches <- review$candidates
        if (!nrow(matches)) {
          return(DT::datatable(
            data.frame(Message = "No existing samples match this search."),
            rownames = FALSE,
            selection = "none",
            options = list(dom = "t")
          ))
        }
        source <- review$samples[
          match(matches$sample_key, review$samples$sample_key),
        ]
        type_index <- match(source$sample_type_id, sample_types$sample_type_id)
        target_sub_location <- match(
          matches$sub_location_id,
          sub_locations$sub_location_id
        )
        dt <- data.frame(
          "Source sample" = source$source_sample_id,
          "Source location" = source$source_location_name,
          "Excel row" = source$source_row_number,
          "Source type" = sample_types$sample_type[type_index],
          "Source time (UTC)" = format(
            source$datetime,
            "%Y-%m-%d %H:%M",
            tz = "UTC"
          ),
          "AquaCache sample" = matches$sample_id,
          "Destination type" = matches$sample_type,
          "Media" = matches$media_type,
          "Hours later" = round(matches$hours_apart, 2),
          "Destination time (UTC)" = format(
            matches$datetime,
            "%Y-%m-%d %H:%M",
            tz = "UTC"
          ),
          "Destination source ID" = matches$external_sample_id,
          "Sub-location" = sub_locations$sub_location_name[target_sub_location],
          "Depth (m)" = matches$depth_height_m,
          "Existing results" = ifelse(
            matches$has_field_results,
            ifelse(matches$has_lab_results, "Field and lab", "Field"),
            ifelse(matches$has_lab_results, "Lab", "")
          ),
          check.names = FALSE
        )
        DT::datatable(
          dt,
          rownames = FALSE,
          selection = "multiple",
          options = list(pageLength = 10, scrollX = TRUE, order = list())
        )
      },
      server = FALSE
    )

    observeEvent(input$select_unambiguous_matches, {
      review <- req(sample_match_review())
      selected <- addDiscData_unambiguous_matches(
        review$candidates,
        review$samples
      )
      DT::selectRows(DT::dataTableProxy("sample_matches"), selected)
      if (!length(selected)) {
        showNotification(
          "No unambiguous matches. Compare the available candidates.",
          type = "message"
        )
      }
    })

    observeEvent(input$stage_sample_matches, {
      review <- req(sample_match_review())
      selected <- input$sample_matches_rows_selected
      if (!length(selected)) {
        showNotification(
          "Select at least one destination sample.",
          type = "message"
        )
        return()
      }
      tryCatch(
        {
          req(all(selected %in% seq_len(nrow(review$candidates))))
          matches <- review$candidates[selected, , drop = FALSE]
          if (
            anyDuplicated(matches$sample_key) ||
              anyDuplicated(matches$sample_id)
          ) {
            stop(
              "Select at most one destination per source sample, and use each destination only once."
            )
          }
          current <- sample_location_rows()
          original <- review$samples[
            match(matches$sample_key, review$samples$sample_key),
          ]
          current_index <- match(matches$sample_key, current$sample_key)
          if (
            isTRUE(data$preview_is_stale) ||
              anyNA(current_index) ||
              !identical(data$raw_file_path, review$file_path) ||
              !identical(
                addDiscData_int(input$field_visit_id),
                review$visit_id
              ) ||
              any(!is.na(current$existing_sample_id[current_index])) ||
              any(matches$sample_id %in% current$existing_sample_id) ||
              !identical(current[current_index, names(original)], original)
          ) {
            stop(
              "The preview changed. Close this window and review matches again."
            )
          }
          targets <- addDiscData_sample_targets(con, matches$sample_id)
          targets <- targets[
            match(matches$sample_id, targets$sample_id),
            ,
            drop = FALSE
          ]
          if (
            anyNA(targets$sample_id) ||
              !identical(matches$sample_version, targets$sample_version)
          ) {
            stop(
              "A destination sample changed. Search again and review the updated matches."
            )
          }
          review_sample_merge(matches$sample_key, targets)
          sample_match_review(NULL)
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 8)
        }
      )
    })

    observeEvent(input$open_existing_sample, {
      row <- selected_sample_row()
      req(!is.null(row))
      if (!can_link_existing_sample()) {
        return()
      }
      reference_time <- as.POSIXct(row$datetime[[1]], tz = "UTC")
      if (is.na(reference_time)) {
        reference_time <- Sys.time()
      }
      candidates <- DBI::dbGetQuery(
        con,
        "SELECT s.sample_id, s.datetime, s.external_sample_id,
                s.depth_height_m, st.sample_type
         FROM discrete.samples s JOIN discrete.sample_types st ON st.sample_type_id=s.sample_type_id
         WHERE s.location_id IS NOT DISTINCT FROM $1::integer AND s.media_id=$2
         ORDER BY abs(extract(epoch FROM s.datetime-$3::timestamptz)), s.sample_id DESC LIMIT 200",
        params = list(
          addDiscData_int(row$location_id),
          addDiscData_int(row$media_id),
          reference_time
        )
      )
      existing_sample_candidates(candidates)
      pending_existing_sample(as.character(row$sample_key[[1]]))
      show_sample_link_dialog(
        title = paste(
          "Choose the existing sample for",
          row$source_sample_id[[1]]
        ),
        helpText(
          "Select a sample at the same location with the same media. The closest 200 collection dates are shown. You can also enter a known AquaCache sample ID. You'll review any conflicting sample fields before linking."
        ),
        numericInput(
          ns("existing_sample_choice"),
          "AquaCache sample ID",
          value = NA,
          min = 1,
          step = 1
        ),
        DT::DTOutput(ns("existing_sample_table")),
        action = actionButton(
          ns("use_existing_sample"),
          "Add results to this sample",
          class = "btn-primary"
        ),
        size = "l"
      )
    })

    output$existing_sample_table <- DT::renderDT(
      {
        candidates <- existing_sample_candidates()
        if (nrow(candidates)) {
          candidates$datetime <- format(
            candidates$datetime,
            "%Y-%m-%d %H:%M:%S UTC",
            tz = "UTC"
          )
          names(candidates) <- c(
            "Sample ID",
            "Collection datetime",
            "Source identifier",
            "Depth (m)",
            "Sample type"
          )
        }
        DT::datatable(
          candidates,
          rownames = FALSE,
          selection = "single",
          options = list(pageLength = 5, scrollX = TRUE)
        )
      },
      server = FALSE
    )

    observeEvent(input$existing_sample_table_rows_selected, {
      selected <- input$existing_sample_table_rows_selected
      if (length(selected) == 1L) {
        updateNumericInput(
          session,
          "existing_sample_choice",
          value = existing_sample_candidates()$sample_id[[selected]]
        )
      }
    })

    observeEvent(input$use_existing_sample, {
      key <- pending_existing_sample()
      req(!is.null(key), key %in% data$df$sample_key)
      req(!isTRUE(data$preview_is_stale), !key %in% data$removed_sample_keys)
      sample_id <- addDiscData_int(input$existing_sample_choice)
      if (
        is.na(sample_id) ||
          length(input$existing_sample_choice) != 1L ||
          as.numeric(sample_id) != as.numeric(input$existing_sample_choice)
      ) {
        showNotification(
          "Select or enter a whole-number AquaCache sample ID.",
          type = "error"
        )
        return()
      }
      target <- addDiscData_sample_targets(con, sample_id)
      if (nrow(target) != 1L) {
        showNotification("That sample is unavailable.", type = "error")
        return()
      }
      row <- data$df[match(key, data$df$sample_key), , drop = FALSE]
      if (
        sample_id %in% data$df$existing_sample_id[data$df$sample_key != key]
      ) {
        showNotification(
          "That sample is already linked elsewhere in this preview.",
          type = "error"
        )
        return()
      }
      if (
        !identical(
          addDiscData_int(target$location_id),
          addDiscData_int(row$location_id)
        ) ||
          !identical(
            addDiscData_int(target$media_id),
            addDiscData_int(row$media_id)
          )
      ) {
        showNotification(
          "Choose a sample at the same location with the same media. Correct the workbook sample's location or media first if needed.",
          type = "error"
        )
        return()
      }
      review_sample_merge(key, target)
      pending_existing_sample(NULL)
    })

    observeEvent(input$unlink_existing_sample, {
      row <- selected_sample_row()
      req(!is.null(row))
      key <- row$sample_key[[1]]
      df <- data$df
      ix <- which(df$sample_key == key)
      originals <- sample_link_originals()
      original <- originals[[key]]
      if (!is.null(original)) {
        for (field in names(original$metadata)) {
          df[[field]][ix] <- original$metadata[[field]][1L]
        }
        share <- sample_share_map()
        share[[key]] <- original$share
        sample_share_map(share)
        originals[[key]] <- NULL
        sample_link_originals(originals)
      }
      df$existing_sample_id[ix] <- NA_integer_
      df$existing_sample_version[ix] <- NA_character_
      data$df <- df
      changes <- stored_result_changes()
      stored_result_changes(Filter(
        function(change) change$sample_key != key,
        changes
      ))
      showNotification(
        "This upload will create a new sample. Review its collection metadata before uploading.",
        type = "message"
      )
    })

    observeEvent(input$save_sample, {
      req(length(selected_sample_keys()) <= 1L)
      existing <- selected_sample_row()
      linked <- !is.null(existing) && !is.na(existing$existing_sample_id[[1L]])
      location_id <- addDiscData_int(input$edit_sample_location)
      sub_location_id <- addDiscData_int(input$edit_sample_sublocation)
      sample_type_id <- addDiscData_int(input$edit_sample_type)
      sample_type_index <- match(sample_type_id, sample_types$sample_type_id)
      sample_type_name <- if (is.na(sample_type_index)) {
        ""
      } else {
        tolower(trimws(sample_types$sample_type[[sample_type_index]]))
      }
      is_blank_sample <- sample_type_name %in%
        c(
          "qc-sample-field blank",
          "qc-sample-trip blank"
        )
      if (is_blank_sample) {
        location_id <- NA_integer_
        sub_location_id <- NA_integer_
      }
      if (
        !is.na(sub_location_id) &&
          !any(
            sub_locations$sub_location_id == sub_location_id &
              sub_locations$location_id == location_id,
            na.rm = TRUE
          )
      ) {
        showNotification(
          "The sub-location does not belong to the selected location.",
          type = "error"
        )
        return()
      }
      sample_datetime <- as.POSIXct(
        addDiscData_first(input$edit_sample_datetime, NA_character_),
        tz = "UTC"
      )
      if (is.na(sample_datetime)) {
        showNotification("Enter a sample datetime.", type = "error")
        return()
      }
      sample_values <- list(
        location_id = location_id,
        sub_location_id = sub_location_id,
        datetime = sample_datetime,
        media_id = addDiscData_int(input$edit_sample_media),
        collection_method_id = addDiscData_int(input$edit_sample_method),
        sample_type_id = sample_type_id,
        sample_group_id = addDiscData_int(input$edit_sample_group),
        owner = addDiscData_int(input$edit_sample_owner),
        contributor = addDiscData_int(input$edit_sample_contributor),
        commissioning_org_id = addDiscData_int(
          input$edit_sample_commissioning_org
        ),
        sampling_org_id = addDiscData_int(input$edit_sample_sampling_org),
        target_datetime = as.POSIXct(
          addDiscData_first(
            input$edit_sample_target_datetime,
            NA_character_
          ),
          tz = "UTC"
        ),
        depth_height_m = addDiscData_num(input$edit_sample_z),
        sample_volume_ml = addDiscData_num(input$edit_sample_volume),
        purge_volume_l = addDiscData_num(input$edit_sample_purge_volume),
        purge_time_min = addDiscData_num(input$edit_sample_purge_time),
        flow_rate_l_min = addDiscData_num(input$edit_sample_flow_rate),
        wave_height_m = addDiscData_num(input$edit_sample_wave_height),
        sample_grade_type_id = addDiscData_int(input$edit_sample_grade),
        sample_approval_type_id = addDiscData_int(input$edit_sample_approval),
        sample_note = addDiscData_optional_text(
          addDiscData_first(input$edit_sample_note, "")
        )
      )
      if (linked) {
        fields <- names(addDiscData_sample_metadata())
        edited <- existing
        edited[fields] <- sample_values[fields]
        # The date picker reports whole seconds. Saving a different field
        # should retain any finer precision already stored for this sample.
        for (field in c("datetime", "target_datetime")) {
          if (
            isTRUE(
              floor(as.numeric(edited[[field]])) ==
                floor(as.numeric(existing[[field]]))
            )
          ) {
            edited[[field]] <- existing[[field]]
          }
        }
        validation <- tryCatch(
          validate_upload_samples(
            edited,
            match(existing$sample_key, sample_location_rows()$sample_key)
          ),
          error = function(e) e
        )
        if (inherits(validation, "error")) {
          showNotification(
            conditionMessage(validation),
            type = "error",
            duration = 8
          )
          return()
        }
        rows <- data$df
        ix <- which(rows$sample_key == existing$sample_key)
        for (field in fields) {
          rows[[field]][ix] <- edited[[field]]
        }
        data$df <- rows
        showNotification(
          "Sample changes saved to the preview.",
          type = "message"
        )
        return()
      }
      share_values <- tryCatch(
        addDiscData_share_selection(
          input$edit_sample_share_with,
          sample_share_choices
        ),
        error = function(e) e
      )
      if (inherits(share_values, "error")) {
        showNotification(
          paste("Invalid sample sharing selection:", share_values$message),
          type = "error"
        )
        return()
      }
      qualifier_values <- suppressWarnings(as.integer(
        input$edit_sample_qualifiers
      ))
      qualifier_values <- unique(qualifier_values[!is.na(qualifier_values)])
      observer_values <- suppressWarnings(as.integer(
        input$edit_sample_observers
      ))
      observer_values <- unique(observer_values[!is.na(observer_values)])
      if (is.null(existing)) {
        current_manual_sample(current_manual_sample() + 1L)
        row <- addDiscData_empty_table()
        row[1, ] <- NA
        row$sample_key <- paste0(manual_upload_id, "-", current_manual_sample())
        row$source_location_name <- ""
        row$location_mapping_status <- if (is_blank_sample) {
          "blank sample; location not required"
        } else {
          "manual"
        }
        row$source_sample_id <- row$sample_key
        row$sample_no_source_update <- FALSE
        row$result_no_source_update <- FALSE
        row$source_code <- "YGwater-manual"
        row$mapping_status <- "manual"
        row$result_type_id <- addDiscData_int(input$manual_result_type, 2L)
        row$result_value_type_id <- addDiscData_int(
          input$manual_result_value_type,
          1L
        )
        row$matrix_state_id <- addDiscData_int(input$sample_matrix_default)
        row$conversion <- 1
        row$result_offset <- 0
        row$note <- ""
        for (nm in names(sample_values)) {
          row[[nm]] <- sample_values[[nm]]
        }
        data$df <- rbind(data$df, row)
        selected_sample_keys(row$sample_key[[1]])
        key <- row$sample_key[[1]]
        showNotification(
          sprintf("Created sample %s.", current_manual_sample()),
          type = "message"
        )
      } else {
        key <- existing$sample_key[[1]]
        ix <- which(data$df$sample_key == key)
        for (nm in names(sample_values)) {
          data$df[[nm]][ix] <- sample_values[[nm]]
        }
        location_changed <- !identical(
          location_id,
          addDiscData_int(existing$location_id[[1]])
        ) ||
          !identical(
            sub_location_id,
            addDiscData_int(existing$sub_location_id[[1]])
          )
        data$df$location_mapping_status[ix] <- if (is_blank_sample) {
          "blank sample; location not required"
        } else if (location_changed) {
          "sample location override"
        } else {
          as.character(existing$location_mapping_status[[1]])
        }
        showNotification("Sample metadata updated.", type = "message")
      }
      defaults <- sample_matrix_defaults()
      defaults[[key]] <- addDiscData_int(input$sample_matrix_default)
      sample_matrix_defaults(defaults)
      qualifier_state <- sample_qualifier_map()
      qualifier_state[[key]] <- qualifier_values
      sample_qualifier_map(qualifier_state)
      observer_state <- sample_observer_map()
      observer_state[[key]] <- observer_values
      sample_observer_map(observer_state)
      share_state <- sample_share_map()
      share_state[[key]] <- share_values
      sample_share_map(share_state)
      pending_sample_group(NULL)
    })

    observeEvent(input$add_manual_result, {
      req(length(selected_result_indices()) <= 1L, length(selected_sample_keys()) <= 1L)
      if (is.na(addDiscData_int(input$manual_parameter))) {
        showNotification(
          "Select a parameter before saving a result.",
          type = "warning"
        )
        return()
      }
      selected <- selected_sample_row()
      if (is.null(selected) || !nrow(selected)) {
        showNotification(
          "Create and select a sample before adding a result.",
          type = "warning"
        )
        return()
      }
      if (is.na(addDiscData_int(input$manual_matrix_state))) {
        showNotification("Select a matrix state for this result.", type = "warning")
        return()
      }
      result_value <- addDiscData_num(input$manual_result)
      condition_id <- addDiscData_int(input$manual_result_condition)
      condition_value <- addDiscData_num(input$manual_condition_value)
      if (
        !is.na(result_value) &&
          (!is.na(condition_id) || !is.na(condition_value))
      ) {
        showNotification(
          "A numeric result value cannot be combined with a result condition or condition value.",
          type = "error"
        )
        return()
      }
      if (is.na(result_value) && is.na(condition_id)) {
        showNotification(
          "Enter a numeric result value or choose a result condition.",
          type = "error"
        )
        return()
      }
      if (
        parameter_requirement(input$manual_parameter, "sample_fraction") &&
          is.na(addDiscData_int(input$manual_sample_fraction))
      ) {
        showNotification(
          "Sample fraction is required for the selected parameter.",
          type = "error"
        )
        return()
      }
      if (
        parameter_requirement(input$manual_parameter, "reporting_basis") &&
          is.na(addDiscData_int(input$manual_descriptor))
      ) {
        showNotification(
          "Reporting basis is required for the selected parameter.",
          type = "error"
        )
        return()
      }
      row <- selected_result_row()
      editing <- !is.null(row)
      stored <- !is.null(row$result_id)
      if (
        stored &&
          (isTRUE(row$protected) ||
            !isTRUE(check_results$can_update) ||
            identical(row$mapping_status, "Removal pending"))
      ) {
        return()
      }
      if (!editing) {
        row <- addDiscData_empty_table()
        row[1, ] <- NA
        sample_fields <- c(
          "sample_key",
          "existing_sample_id",
          "existing_sample_version",
          "source_location_name",
          "location_mapping_status",
          "location_mapping_candidates",
          "location_id",
          "sub_location_id",
          "datetime",
          "target_datetime",
          "depth_height_m",
          "media_id",
          "collection_method_id",
          "sample_type_id",
          "sample_group_id",
          "sample_volume_ml",
          "purge_volume_l",
          "purge_time_min",
          "flow_rate_l_min",
          "wave_height_m",
          "sample_grade_type_id",
          "sample_approval_type_id",
          "sample_qualifier",
          "commissioning_org_id",
          "sampling_org_id",
          "sample_note",
          "owner",
          "contributor",
          "sample_no_source_update",
          "source_sample_id",
          "source_code"
        )
        row[1, sample_fields] <- selected[1, sample_fields]
        row$source_parameter_code <- ""
        row$source_parameter_name <- ""
        row$source_unit <- ""
      }
      row$parameter_id <- addDiscData_int(input$manual_parameter)
      row$result_type_id <- addDiscData_int(input$manual_result_type, 2L)
      row$matrix_state_id <- addDiscData_int(input$manual_matrix_state)
      row$sample_fraction_id <- addDiscData_int(input$manual_sample_fraction)
      row$result_value_type_id <- addDiscData_int(
        input$manual_result_value_type,
        1L
      )
      row$reporting_basis_id <- addDiscData_int(input$manual_descriptor)
      chemistry <- tryCatch(
        chemistry_metadata_values(input, "manual_chem_"),
        error = function(e) e
      )
      if (inherits(chemistry, "error")) {
        showNotification(conditionMessage(chemistry), type = "error")
        return()
      }
      row[names(chemistry)] <- chemistry
      messages <- AquaCache::validateResultChemistry(
        NULL,
        row,
        parameters = params(),
        error = FALSE,
        matrix_states = matrix_states
      )
      if (any(nzchar(messages))) {
        showNotification(paste(messages, collapse = "; "), type = "error")
        return()
      }
      row$protocol_method_id <- addDiscData_int(input$manual_protocol)
      row$lab_id <- if (is_field_result_type(row$result_type_id)) {
        NA_integer_
      } else {
        addDiscData_int(input$manual_laboratory)
      }
      row$grade_type_id <- addDiscData_int(input$manual_grade)
      row$approval_type_id <- addDiscData_int(input$manual_approval)
      row$result <- result_value
      row$result_condition_id <- condition_id
      row$result_condition_value <- condition_value
      if (is_field_result_type(row$result_type_id)) {
        row$lab_report_no <- NA_character_
        row$lab_sample_no <- NA_character_
      } else {
        row$lab_report_no <- trimws(addDiscData_first(
          input$manual_lab_report,
          ""
        ))
        row$lab_sample_no <- trimws(addDiscData_first(
          input$manual_lab_sample,
          ""
        ))
      }
      analysis_datetime <- as.POSIXct(
        addDiscData_first(input$manual_analysis_datetime, NA_character_),
        tz = "UTC"
      )
      # The picker shows minutes. Preserve an existing timestamp's seconds
      # when the user keeps the same date and time in the editor.
      if (
        !stored ||
          !isTRUE(
            floor(as.numeric(analysis_datetime) / 60) ==
              floor(as.numeric(row$analysis_datetime) / 60)
          )
      ) {
        row$analysis_datetime <- analysis_datetime
      }
      row$note <- addDiscData_first(input$manual_note, "")
      if (stored) {
        fields <- addDiscData_stored_result_fields()
        stage_stored_result_change(row, as.list(row[1L, fields, drop = FALSE]))
        showNotification(
          "Existing result changes saved in the preview.",
          type = "message"
        )
      } else if (editing) {
        # Keep the original file values and matching keys for reconciliation.
        if (!row$source_code[[1]] %in% "YGwater-manual") {
          row$mapping_status <- "preview edit"
        }
        data$df[selected_result_index(), ] <- row
        showNotification(
          "Result changes saved in the preview.",
          type = "message"
        )
      } else {
        row$source_result_text <- if (is.na(result_value)) {
          ""
        } else {
          as.character(result_value)
        }
        row$source_result <- result_value
        row$source_result_condition_id <- condition_id
        row$source_result_condition_value <- condition_value
        row$source_code <- "YGwater-manual"
        row$mapping_status <- "manual"
        row$source_row_number <- NA_integer_
        row$conversion <- 1
        row$result_offset <- 0
        row$result_no_source_update <- FALSE
        data$df <- as.data.frame(data.table::rbindlist(
          list(data$df, row),
          use.names = TRUE
        ))
        selected_result_indices(nrow(data$df))
        showNotification(
          "Result added to the preview. Choose New result to add another.",
          type = "message"
        )
      }
    })

    sample_location_rows <- reactive({
      df <- data$df
      if (!nrow(df)) {
        return(df)
      }
      df <- df[
        !duplicated(df$sample_key) &
          !df$sample_key %in% data$removed_sample_keys,
        ,
        drop = FALSE
      ]
      df[order(df$datetime, df$source_sample_id), , drop = FALSE]
    })

    sample_match_cache <- reactiveVal(NULL)
    preview_sample_matches <- reactive({
      columns <- c(
        "sample_key",
        "existing_sample_id",
        "location_id",
        "sub_location_id",
        "media_id",
        "sample_type_id",
        "datetime"
      )
      rows <- sample_location_rows()[, columns]
      visit <- addDiscData_int(input$field_visit_id)
      if (isTRUE(data$preview_is_stale)) {
        return(data.frame())
      }
      key <- list(rows, visit, data$preview_base)
      previous <- isolate(sample_match_cache())
      if (identical(key, previous$key)) {
        return(previous$result)
      }
      result <- tryCatch(
        addDiscData_unlinked_sample_candidates(
          session$userData$AquaCache,
          rows,
          visit,
          exclude_linked_destinations = TRUE
        ),
        error = function(e) e
      )
      sample_match_cache(list(key = key, result = result))
      result
    })

    output$possible_sample_matches <- renderUI({
      matches <- preview_sample_matches()
      if (inherits(matches, "error")) {
        return(tags$p(
          class = "text-warning",
          "Could not check for nearby existing samples."
        ))
      }
      count <- length(unique(matches$sample_key))
      if (count) {
        tags$p(
          class = "alert alert-warning",
          sprintf(
            "%s %s could match existing AquaCache samples. Review the selected sample or all unlinked samples.",
            count,
            if (count == 1L) "sample" else "samples"
          )
        )
      }
    })

    output$selected_sample_results_heading <- renderUI({
      tags$h4(
        if (show_stored_results()) {
          "New and existing results for the selected sample"
        } else if (!is.na(stored_results_sample())) {
          "New results for the selected sample"
        } else {
          "Results for selected sample"
        }
      )
    })

    output$sample_location_summary <- DT::renderDT(
      {
        df <- sample_location_rows()
        candidates <- preview_sample_matches()
        counts <- if (inherits(candidates, "error")) {
          integer()
        } else {
          table(candidates$sample_key)
        }
        match_count <- as.integer(counts[match(df$sample_key, names(counts))])
        current_locations <- locations()
        group_rows <- sample_groups()
        location_index <- match(df$location_id, current_locations$location_id)
        group_index <- match(
          df$sample_group_id,
          group_rows$sample_group_id
        )
        sub_location_index <- match(
          df$sub_location_id,
          sub_locations$sub_location_id
        )
        observer_state <- sample_observer_map()
        observer_rows <- observers()
        observer_labels <- addDiscData_observer_labels(observer_rows)
        observer_summary <- vapply(
          df$sample_key,
          function(key) {
            if (is.na(key) || !nzchar(as.character(key))) {
              return("")
            }
            ids <- observer_state[[as.character(key)]]
            if (!length(ids)) {
              return("")
            }
            index <- match(as.integer(ids), observer_rows$observer_id)
            paste(observer_labels[index[!is.na(index)]], collapse = ", ")
          },
          character(1)
        )
        summary <- data.frame(
          Row = seq_len(nrow(df)),
          `Source sample` = df$source_sample_id,
          `Source location` = df$source_location_name,
          `Destination sample` = ifelse(
            is.na(df$existing_sample_id),
            ifelse(
              is.na(match_count),
              "New sample",
              sprintf(
                "%s possible %s",
                match_count,
                ifelse(match_count == 1L, "match", "matches")
              )
            ),
            paste("AquaCache", df$existing_sample_id)
          ),
          `Sample datetime (UTC)` = format(
            df$datetime,
            "%Y-%m-%d %H:%M:%S",
            tz = "UTC"
          ),
          `AquaCache location` = addDiscData_location_labels(current_locations)[
            location_index
          ],
          Media = addDiscData_lookup_label(
            df$media_id,
            media,
            "media_id",
            "media_type"
          ),
          `Sample group` = addDiscData_sample_group_labels(group_rows)[
            group_index
          ],
          `Sampler(s)` = observer_summary,
          `Collection method` = addDiscData_lookup_label(
            df$collection_method_id,
            collection_methods,
            "collection_method_id",
            "collection_method"
          ),
          `Sample type` = addDiscData_lookup_label(
            df$sample_type_id,
            sample_types,
            "sample_type_id",
            "sample_type"
          ),
          `Sub-location` = sub_locations$sub_location_name[sub_location_index],
          `Location match` = df$location_mapping_status,
          check.names = FALSE
        )
        summary[is.na(summary)] <- ""
        addDiscData_style_origin_columns(
          DT::datatable(
            summary,
            class = "display nowrap",
            callback = addDiscData_scroll_preview_table(),
            rownames = FALSE,
            selection = list(
              mode = "multiple",
              selected = isolate(which(df$sample_key %in% selected_sample_keys()))
            ),
            options = list(
              language = list(
                emptyTable = "No samples yet. Parse a file above or create a sample below."
              ),
              pageLength = 10
            )
          ),
          source_columns = c("Source sample", "Source location"),
          target_columns = c(
            "Destination sample",
            "Sample datetime (UTC)",
            "AquaCache location",
            "Media",
            "Sample group",
            "Sampler(s)",
            "Collection method",
            "Sample type",
            "Sub-location"
          )
        )
      },
      server = FALSE
    )

    output$sample_editor_state <- renderUI({
      row <- selected_sample_row()
      tags$div(
        class = "alert alert-info",
        if (is.null(row)) {
          "Creating a new sample."
        } else if (!is.na(addDiscData_int(row$existing_sample_id))) {
          paste(
            "Adding results to AquaCache sample",
            row$existing_sample_id[[1]]
          )
        } else {
          paste("Editing sample", row$source_sample_id[[1]])
        }
      )
    })

    sample_editor_values <- reactive({
      row <- selected_sample_row()
      key <- as.character(row$sample_key)
      has_key <- length(key) == 1L && !is.na(key) && nzchar(key)
      list(
        row = row,
        revision = sample_form_revision(),
        stored = if (has_key) sample_link_originals()[[key]]$stored,
        pending_group = pending_sample_group(),
        qualifiers = if (has_key) sample_qualifier_map()[[key]],
        observers = if (has_key) sample_observer_map()[[key]],
        share = if (has_key) sample_share_map()[[key]]
      )
    })
    sample_editor_refresh <- reactiveVal(0L)
    last_sample_editor_values <- NULL
    observeEvent(sample_editor_values(), {
      values <- sample_editor_values()
      if (!identical(values, last_sample_editor_values)) {
        last_sample_editor_values <<- values
        sample_editor_refresh(sample_editor_refresh() + 1L)
      }
    })

    sample_bulk_columns <- c(
      media = "media_id",
      method = "collection_method_id",
      type = "sample_type_id",
      group = "sample_group_id",
      owner = "owner",
      contributor = "contributor",
      commissioning_org = "commissioning_org_id",
      sampling_org = "sampling_org_id"
    )
    sample_bulk_associations <- c("group", "observers", "share_with")
    lapply(
      c(names(sample_bulk_columns), "observers", "share_with"),
      function(field) {
        observeEvent(
          input[[paste0("apply_sample_", field)]],
          {
            before <- sample_editor_values()
            association <- field %in% sample_bulk_associations
            req(
              !is.null(before$row),
              !association || is.na(before$row$existing_sample_id[[1L]])
            )
            samples <- sample_location_rows()
            keys <- as.character(samples$sample_key[
              !association | is.na(samples$existing_sample_id)
            ])
            keys <- keys[!is.na(keys) & nzchar(keys)]
            req(length(keys))

            selection <- input[[paste0("edit_sample_", field)]]
            if (field == "share_with") {
              values <- tryCatch(
                addDiscData_share_selection(selection, sample_share_choices),
                error = function(e) e
              )
              if (inherits(values, "error")) {
                showNotification(conditionMessage(values), type = "error")
                return()
              }
              share <- sample_share_map()
              share[keys] <- list(values)
              sample_share_map(share)
              if (!identical(values, selection)) {
                updateSelectizeInput(
                  session,
                  "edit_sample_share_with",
                  selected = values
                )
              }
            } else {
              selection <- selection[!is.na(selection) & nzchar(selection)]
              ids <- unique(suppressWarnings(as.integer(selection)))
              if (anyNA(ids) || any(!grepl("^[0-9]+$", selection))) {
                showNotification(
                  "Choose an available value before applying it.",
                  type = "warning"
                )
                return()
              }
              if (
                !length(ids) && field %in% c("media", "method", "type", "owner")
              ) {
                showNotification(
                  "Choose a value before applying it.",
                  type = "warning"
                )
                return()
              }
              if (field == "observers") {
                samplers <- sample_observer_map()
                samplers[keys] <- list(ids)
                sample_observer_map(samplers)
              } else {
                df <- data$df
                df[[sample_bulk_columns[[field]]]][df$sample_key %in% keys] <-
                  addDiscData_int(ids)
                data$df <- df
                if (field == "group") {
                  pending_sample_group(NULL)
                }
              }
            }

            # The form already displays the applied value. Keep the other unsaved
            # inputs in place while the tables refresh from the staged values.
            if (identical(before, last_sample_editor_values)) {
              last_sample_editor_values <<- sample_editor_values()
            }
            showNotification(
              sprintf(
                ngettext(
                  length(keys),
                  "Updated %d sample in this upload.",
                  "Updated %d samples in this upload."
                ),
                length(keys)
              ),
              type = "message"
            )
          },
          ignoreInit = TRUE
        )
      }
    )

    output$sample_editor <- renderUI({
      sample_editor_refresh()
      form <- isolate(sample_editor_values())
      row <- form$row
      selected <- !is.null(row)
      linked <- selected && !is.na(row$existing_sample_id[[1L]])
      stored <- form$stored
      labels <- addDiscData_sample_metadata()
      changed <- if (linked && !is.null(stored)) {
        addDiscData_changed_sample_fields(stored, row)
      }
      if (!selected) {
        row <- addDiscData_empty_table()
        row[1, ] <- NA
      }
      initial_medium(as.character(row$media_id[[1]]))
      suggested_medium(NA_integer_)
      matrix_default <- if (selected) isolate(sample_matrix_defaults())[[row$sample_key[[1]]]]
      if (!length(matrix_default) || is.na(matrix_default)) {
        matrix_default <- medium_matrix(media, row$media_id)
      }
      selected_share <- if (linked || length(form$share)) {
        form$share
      } else {
        "public_reader"
      }
      other_share <- setdiff(selected_share, sample_share_choices)
      share_choices <- c(
        sample_share_choices,
        stats::setNames(other_share, other_share)
      )
      association_options <- if (linked) {
        list(onInitialize = I("function() { this.disable(); }"))
      } else {
        list()
      }
      with_apply_to_all <- function(field, label, control) {
        association <- field %in% sample_bulk_associations
        if (!selected || (linked && association)) {
          return(control)
        }
        description <- paste(
          "Apply",
          label,
          if (association) {
            "to all new samples in this preview"
          } else {
            "to all samples in this preview"
          }
        )
        tags$div(
          class = "addDiscData-apply-field d-flex align-items-end gap-2 mb-3",
          control,
          actionButton(
            ns(paste0("apply_sample_", field)),
            "Apply to all",
            class = "btn-sm btn-outline-secondary text-nowrap",
            title = description,
            `aria-label` = description
          )
        )
      }
      location_choices <- addDiscData_location_choices(
        locations(),
        include_blank = TRUE
      )
      group_rows <- sample_groups()
      group_choices <- stats::setNames(
        as.character(group_rows$sample_group_id),
        addDiscData_sample_group_labels(group_rows)
      )
      pending_group <- form$pending_group
      selected_group <- if (is.na(row$sample_group_id[[1]])) {
        ""
      } else {
        as.character(row$sample_group_id[[1]])
      }
      pending_matches <- !is.null(pending_group) &&
        if (is.na(pending_group$sample_key)) {
          !selected
        } else {
          selected &&
            identical(
              as.character(row$sample_key[[1]]),
              as.character(pending_group$sample_key)
            )
        }
      if (linked) {
        selected_group <- as.character(jsonlite::fromJSON(addDiscData_first(
          stored$group_json,
          "[]"
        )))
        inactive_groups <- setdiff(selected_group, group_choices)
        if (length(inactive_groups)) {
          group_choices <- c(
            group_choices,
            stats::setNames(inactive_groups, paste("Group ID", inactive_groups))
          )
        }
        form$qualifiers <- jsonlite::fromJSON(addDiscData_first(
          stored$qualifier_json,
          "[]"
        ))
        form$observers <- jsonlite::fromJSON(addDiscData_first(
          stored$sampler_json,
          "[]"
        ))
      } else if (pending_matches) {
        selected_group <- as.character(pending_group$sample_group_id)
      }
      tagList(
        if (linked) {
          tagList(
            actionButton(
              ns("open_existing_sample"),
              "Choose a different existing sample"
            ),
            actionButton(
              ns("unlink_existing_sample"),
              "Create a new sample instead"
            ),
            helpText("Sample changes are staged until upload."),
            if (length(changed)) {
              helpText(paste0(
                "Pending updates include ",
                paste(labels[changed], collapse = ", "),
                "."
              ))
            }
          )
        } else if (selected) {
          tagList(
            actionButton(
              ns("open_existing_sample"),
              "Add results to an existing sample"
            ),
            helpText(
              "Use this when field readings or another laboratory's results already exist for this physical sample."
            )
          )
        },
        fluidRow(
          column(
            3,
            selectizeInput(
              ns("edit_sample_location"),
              "Location",
              choices = location_choices,
              selected = ifelse(
                is.na(row$location_id[[1]]),
                "",
                as.character(row$location_id[[1]])
              ),
              options = list(
                create = TRUE,
                placeholder = "Select a location",
                maxItems = 1
              )
            )
          ),
          column(
            1,
            tags$div(
              style = "padding-top: 25px;",
              actionButton(
                ns("find_sample_location_map"),
                label = NULL,
                icon = icon("map-location-dot"),
                title = "Find this sample location on a map"
              )
            )
          ),
          column(
            4,
            selectizeInput(
              ns("edit_sample_sublocation"),
              "Sub-location",
              choices = c(
                "None" = "",
                stats::setNames(
                  as.character(sub_locations$sub_location_id),
                  sub_locations$sub_location_name
                )
              ),
              selected = ifelse(
                is.na(row$sub_location_id[[1]]),
                "",
                as.character(row$sub_location_id[[1]])
              ),
              options = list(
                create = TRUE,
                placeholder = "Optional",
                maxItems = 1
              )
            )
          ),
          column(
            4,
            shinyWidgets::airDatepickerInput(
              ns("edit_sample_datetime"),
              "Sample datetime UTC",
              value = row$datetime[[1]],
              timepicker = TRUE,
              update_on = "change",
              tz = "UTC",
              timepickerOpts = shinyWidgets::timepickerOptions(
                minutesStep = 15,
                timeFormat = "HH:mm"
              )
            )
          )
        ),
        helpText(
          "Changing this location updates this sample only. To reuse a source label mapping, save it deliberately in the Location mappings editor."
        ),
        if (selected) {
          helpText(
            "Apply to all stages the selected collection field on every sample in this preview, including linked samples. Group, sampler and visibility changes apply to new samples."
          )
        },
        fluidRow(
          column(
            6,
            class = "col-xl-3",
            selectizeInput(
              ns("sample_matrix_default"), "Default matrix for new results",
              choices = c("Choose a matrix" = "", stats::setNames(
                matrix_states$matrix_state_id, matrix_states$matrix_state_name
              )),
              selected = if (is.na(matrix_default)) "" else as.character(matrix_default)
            ),
            with_apply_to_all(
              "media",
              "Media",
              selectizeInput(
                ns("edit_sample_media"),
                "Media",
                choices = c(
                  "Choose a value" = "",
                  stats::setNames(media$media_id, media$media_type)
                ),
                selected = if (is.na(row$media_id[[1]])) {
                  ""
                } else {
                  row$media_id[[1]]
                }
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "method",
              "Collection method",
              selectizeInput(
                ns("edit_sample_method"),
                "Collection method",
                choices = c(
                  "Choose a value" = "",
                  stats::setNames(
                    collection_methods$collection_method_id,
                    collection_methods$collection_method
                  )
                ),
                selected = if (is.na(row$collection_method_id[[1]])) {
                  ""
                } else {
                  row$collection_method_id[[1]]
                }
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "type",
              "Sample type",
              selectizeInput(
                ns("edit_sample_type"),
                "Sample type",
                choices = c(
                  "Choose a value" = "",
                  stats::setNames(
                    sample_types$sample_type_id,
                    sample_types$sample_type
                  )
                ),
                selected = if (is.na(row$sample_type_id[[1]])) {
                  ""
                } else {
                  row$sample_type_id[[1]]
                }
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "group",
              "Sample group",
              selectizeInput(
                ns("edit_sample_group"),
                "Sample group",
                choices = if (linked) {
                  group_choices
                } else {
                  c("None" = "", group_choices)
                },
                selected = selected_group,
                multiple = linked,
                options = association_options
              )
            ),
            if (!linked) {
              actionButton(
                ns("create_sample_group"),
                "Create group",
                icon = icon("plus"),
                title = "Create a trip, field event, cooler, shipment, batch, or quality-control group"
              )
            },
            if (!linked) {
              helpText(
                "Create groups here, then assign each sample to the group it belongs to."
              )
            }
          )
        ),
        fluidRow(
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "owner",
              "Owner",
              sample_organization_input(
                "edit_sample_owner",
                "Owner",
                row$owner[[1]]
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "contributor",
              "Contributor",
              sample_organization_input(
                "edit_sample_contributor",
                "Contributor",
                row$contributor[[1]]
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "commissioning_org",
              "Commissioning organization",
              sample_organization_input(
                "edit_sample_commissioning_org",
                "Commissioning organization",
                row$commissioning_org_id[[1]]
              )
            )
          ),
          column(
            6,
            class = "col-xl-3",
            with_apply_to_all(
              "sampling_org",
              "Sampling organization",
              sample_organization_input(
                "edit_sample_sampling_org",
                "Sampling organization",
                row$sampling_org_id[[1]]
              )
            )
          )
        ),
        fluidRow(
          column(
            3,
            shinyWidgets::airDatepickerInput(
              ns("edit_sample_target_datetime"),
              "Target datetime",
              value = row$target_datetime[[1]],
              timepicker = TRUE,
              update_on = "change",
              tz = "UTC"
            )
          ),
          column(
            2,
            numericInput(
              ns("edit_sample_z"),
              "Depth/height (m)",
              value = row$depth_height_m[[1]]
            ),
            helpText(
              "Positive above the ground or water surface, negative below it."
            )
          ),
          column(
            2,
            numericInput(
              ns("edit_sample_volume"),
              "Sample volume (mL)",
              value = row$sample_volume_ml[[1]]
            )
          ),
          column(
            2,
            numericInput(
              ns("edit_sample_purge_volume"),
              "Purge volume (L)",
              value = row$purge_volume_l[[1]]
            )
          ),
          column(
            3,
            numericInput(
              ns("edit_sample_purge_time"),
              "Purge time (min)",
              value = row$purge_time_min[[1]]
            )
          )
        ),
        fluidRow(
          column(
            3,
            numericInput(
              ns("edit_sample_flow_rate"),
              "Flow rate (L/min)",
              value = row$flow_rate_l_min[[1]]
            )
          ),
          column(
            3,
            numericInput(
              ns("edit_sample_wave_height"),
              "Wave height (m)",
              value = row$wave_height_m[[1]]
            )
          )
        ),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("edit_sample_grade"),
              "Sample grade",
              choices = c(
                "Unspecified" = "",
                stats::setNames(
                  as.character(grade_types$grade_type_id),
                  grade_types$grade_type_description
                )
              ),
              selected = if (is.na(row$sample_grade_type_id[[1]])) {
                ""
              } else {
                row$sample_grade_type_id[[1]]
              }
            )
          ),
          column(
            4,
            selectizeInput(
              ns("edit_sample_approval"),
              "Sample approval",
              choices = c(
                "Unspecified" = "",
                stats::setNames(
                  as.character(approval_types$approval_type_id),
                  approval_types$approval_type_description
                )
              ),
              selected = if (is.na(row$sample_approval_type_id[[1]])) {
                ""
              } else {
                row$sample_approval_type_id[[1]]
              }
            )
          ),
          column(
            4,
            selectizeInput(
              ns("edit_sample_qualifiers"),
              "Sample qualifiers",
              multiple = TRUE,
              choices = stats::setNames(
                sample_qualifiers$qualifier_type_id,
                sample_qualifiers$qualifier_type_description
              ),
              selected = as.character(form$qualifiers),
              options = association_options
            )
          )
        ),
        textAreaInput(
          ns("edit_sample_note"),
          "Sample note",
          value = if (addDiscData_present(row$sample_note)) {
            row$sample_note[[1]]
          } else {
            ""
          },
          placeholder = "Optional sample note",
          width = "100%"
        ),
        fluidRow(
          column(
            6,
            with_apply_to_all(
              "observers",
              "Sampler(s)",
              selectizeInput(
                ns("edit_sample_observers"),
                "Sampler(s)",
                multiple = TRUE,
                choices = observer_choices(shiny::isolate(observers())),
                selected = as.character(form$observers),
                options = c(
                  list(
                    create = !linked && can_create_observer,
                    placeholder = "Select one or more samplers",
                    plugins = list("remove_button"),
                    dropdownParent = "body"
                  ),
                  association_options
                )
              )
            )
          ),
          column(
            6,
            with_apply_to_all(
              "share_with",
              "visibility",
              selectizeInput(
                ns("edit_sample_share_with"),
                label = bslib::tooltip(
                  trigger = tagList(
                    "Visible to",
                    bsicons::bs_icon("info-circle-fill")
                  ),
                  "To restrict visibility, remove 'All users' and select one or more access groups."
                ),
                choices = share_choices,
                selected = selected_share,
                multiple = TRUE,
                options = c(
                  list(
                    placeholder = if (linked) "" else "All users",
                    plugins = list("remove_button"),
                    dropdownParent = "body"
                  ),
                  association_options
                )
              )
            )
          )
        ),
        actionButton(
          ns("save_sample"),
          if (selected) "Save sample changes" else "Create new sample"
        )
      )
    })

    map_location_target <- reactiveVal("default")
    map_location_selected <- reactiveVal(NA_integer_)

    show_location_map <- function(target) {
      map_location_target(target)
      selected <- addDiscData_int(input$edit_sample_location)
      map_location_selected(selected)
      showModal(modalDialog(
        title = "Find a location",
        selectizeInput(
          ns("map_location_search"),
          "Search by location name, code, or alias",
          choices = addDiscData_location_choices(
            locations(),
            include_blank = TRUE
          ),
          selected = if (is.na(selected)) "" else as.character(selected)
        ),
        leaflet::leafletOutput(ns("location_search_map"), height = "520px"),
        textOutput(ns("map_location_selected_label")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("use_map_location"), "Use selected location")
        ),
        size = "l",
        easyClose = TRUE
      ))
    }

    observeEvent(input$find_sample_location_map, show_location_map("sample"))

    output$location_search_map <- leaflet::renderLeaflet({
      current_locations <- locations()
      mapped <- current_locations[
        is.finite(current_locations$latitude) &
          is.finite(current_locations$longitude),
        ,
        drop = FALSE
      ]
      map <- leaflet::leaflet(mapped) |>
        leaflet::addTiles()
      if (!nrow(mapped)) {
        return(map)
      }
      map <- map |>
        leaflet::addCircleMarkers(
          lng = ~longitude,
          lat = ~latitude,
          layerId = ~location_id,
          label = addDiscData_location_labels(mapped),
          radius = 6,
          stroke = TRUE,
          weight = 1,
          fillOpacity = 0.8,
          clusterOptions = leaflet::markerClusterOptions()
        )
      if (nrow(mapped) == 1L) {
        map |>
          leaflet::setView(
            mapped$longitude[[1]],
            mapped$latitude[[1]],
            zoom = 11
          )
      } else {
        map |>
          leaflet::fitBounds(
            min(mapped$longitude),
            min(mapped$latitude),
            max(mapped$longitude),
            max(mapped$latitude)
          )
      }
    })

    observeEvent(
      input$map_location_search,
      {
        location_id <- addDiscData_int(input$map_location_search)
        map_location_selected(location_id)
        current_locations <- locations()
        row <- match(location_id, current_locations$location_id)
        if (
          !is.na(row) &&
            is.finite(current_locations$latitude[[row]]) &&
            is.finite(current_locations$longitude[[row]])
        ) {
          leaflet::leafletProxy("location_search_map", session = session) |>
            leaflet::setView(
              lng = current_locations$longitude[[row]],
              lat = current_locations$latitude[[row]],
              zoom = 12
            )
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(input$location_search_map_marker_click, {
      location_id <- addDiscData_int(input$location_search_map_marker_click$id)
      map_location_selected(location_id)
      updateSelectizeInput(
        session,
        "map_location_search",
        selected = as.character(location_id)
      )
    })

    output$map_location_selected_label <- renderText({
      current_locations <- locations()
      row <- match(map_location_selected(), current_locations$location_id)
      if (is.na(row)) {
        "No location selected."
      } else {
        addDiscData_location_labels(current_locations)[[row]]
      }
    })

    observeEvent(input$use_map_location, {
      location_id <- map_location_selected()
      if (is.na(location_id)) {
        showNotification(
          "Select a location on the map first.",
          type = "warning"
        )
        return()
      }
      if (identical(map_location_target(), "sample")) {
        updateSelectizeInput(
          session,
          "edit_sample_location",
          selected = as.character(location_id)
        )
      } else {
        updateSelectizeInput(
          session,
          "edit_sample_location",
          selected = as.character(location_id)
        )
      }
      removeModal()
    })

    mapping_rows <- reactive({
      if (identical(data$analyte_exclusions$preprocessing$id, "aquacache_standard")) {
        return(data.frame())
      }
      df <- data$df
      if (!nrow(df) || !("source_parameter_code" %in% names(df))) {
        return(data.frame())
      }
      df <- df[
        addDiscData_present(df$source_parameter_code) &
          !df$sample_key %in% data$removed_sample_keys &
          is.na(df$preview_removed_result_key),
        ,
        drop = FALSE
      ]
      if (!isTRUE(input$show_all_mappings)) {
        df <- df[is.na(df$parameter_id), , drop = FALSE]
      }
      if (!nrow(df)) {
        return(data.frame())
      }
      key <- paste(
        df$source_code,
        df$source_parameter_code,
        df$source_unit,
        df$source_matching_values,
        sep = "\r"
      )
      out <- df[!duplicated(key), , drop = FALSE]
      out[order(out$source_parameter_code, out$source_unit), , drop = FALSE]
    })

    output$mapping_summary <- DT::renderDT(
      {
        df <- mapping_rows()
        if (!nrow(df)) {
          return(DT::datatable(
            data.frame(Message = "No parameter mappings need review."),
            rownames = FALSE,
            selection = "none",
            options = list(dom = "t")
          ))
        }
        # Refreshing choices must not redraw the table and clear its selection.
        parameter_rows <- isolate(params())
        parameter_index <- match(df$parameter_id, parameter_rows$parameter_id)
        fraction_index <- match(
          df$sample_fraction_id,
          sample_fractions$sample_fraction_id
        )
        result_type_index <- match(
          df$result_type_id,
          result_types$result_type_id
        )
        value_type_index <- match(
          df$result_value_type_id,
          result_value_types$result_value_type_id
        )
        descriptor_index <- match(
          df$reporting_basis_id,
          reporting_bases$reporting_basis_id
        )
        matrix_index <- match(df$matrix_state_id, matrix_states$matrix_state_id)
        summary <- data.frame(
          `Source analyte name` = df$source_parameter_name,
          `Source parameter code` = df$source_parameter_code,
          `Source unit` = df$source_unit,
          `Additional match fields` = vapply(
            df$source_matching_values,
            addDiscData_source_conditions_label,
            character(1)
          ),
          `AquaCache parameter` = parameter_rows$param_name[parameter_index],
          `Target unit` = addDiscData_target_unit(
            parameter_rows,
            df$parameter_id,
            df$matrix_state_id,
            matrix_states
          ),
          `Sample fraction` = sample_fractions$sample_fraction[fraction_index],
          Conversion = df$conversion,
          Offset = df$result_offset,
          `Result type` = result_types$result_type[result_type_index],
          `Value type` = result_value_types$result_value_type[value_type_index],
          `Reporting basis` = reporting_bases$reporting_basis[descriptor_index],
          `Chemical form` = chemistry_catalogues$result_speciations$result_speciation[match(
            df$result_speciation_id,
            chemistry_catalogues$result_speciations$result_speciation_id
          )],
          `Analytical target` = chemistry_catalogues$result_targets$result_target[match(
            df$result_target_id,
            chemistry_catalogues$result_targets$result_target_id
          )],
          `Endpoint mode` = df$endpoint_mode,
          `Endpoint pH` = df$endpoint_ph,
          `Analysis conditions` = df$analysis_conditions,
          `Protocol/method` = addDiscData_lookup_label(
            df$protocol_method_id,
            isolate(protocols_methods()),
            "protocol_method_id",
            "protocol_name"
          ),
          Matrix = matrix_states$matrix_state_name[matrix_index],
          Status = df$mapping_status,
          check.names = FALSE
        )
        summary[is.na(summary)] <- ""
        addDiscData_style_origin_columns(
          DT::datatable(
            summary,
            rownames = FALSE,
            selection = "single",
            options = list(
              scrollX = TRUE,
              pageLength = 10,
              initComplete = htmlwidgets::JS(
                "function(settings, json) {",
                "$(this.api().table().header()).css({'font-size': '90%'});",
                "$(this.api().table().body()).css({'font-size': '80%'});",
                "}"
              )
            )
          ),
          source_columns = c(
            "Source analyte name",
            "Source parameter code",
            "Source unit",
            "Additional match fields"
          ),
          target_columns = c(
            "AquaCache parameter",
            "Target unit",
            "Sample fraction",
            "Conversion",
            "Offset",
            "Result type",
            "Value type",
            "Reporting basis",
            "Chemical form",
            "Analytical target",
            "Endpoint mode",
            "Endpoint pH",
            "Analysis conditions",
            "Protocol/method",
            "Matrix"
          )
        )
      },
      server = FALSE
    )

    selected_mapping_row <- reactive({
      rows <- mapping_rows()
      selected <- input$mapping_summary_rows_selected
      if (
        !nrow(rows) ||
          length(selected) != 1L ||
          selected < 1L ||
          selected > nrow(rows)
      ) {
        return(NULL)
      }
      rows[selected, , drop = FALSE]
    })

    selected_parameter_mapping <- reactive({
      id <- selected_mapping_row()$parameter_mapping_id
      if (!length(id) || !addDiscData_present(id)) {
        return(NULL)
      }
      mappings <- data$preview_mapping_snapshot$mappings$parameters
      index <- match(
        id,
        vapply(
          mappings,
          function(x) {
            as.integer(x$import_mapping_id)
          },
          integer(1)
        )
      )
      if (!is.na(index)) mappings[[index]] else NULL
    })

    mapping_unit_conversions <- YGwater:::ac_mapping_unit_conversions(con)

    mapping_editor_state <- reactive({
      row <- selected_mapping_row()
      if (is.null(row)) {
        return(NULL)
      }
      mapping <- selected_parameter_mapping()
      # Result edits in the preview can differ from the saved import mapping.
      values <- as.list(row)
      values[names(mapping)] <- mapping
      list(
        row = row,
        mapping = mapping,
        values = values,
        token = YGwater:::shiny_ui_ready_token()
      )
    })

    output$mapping_editor <- renderUI({
      editor <- mapping_editor_state()
      if (is.null(editor)) {
        return(tags$div(
          class = "text-muted",
          "Select a mapping-summary row to edit."
        ))
      }
      row <- editor$row
      applied_mapping <- editor$mapping
      values <- editor$values
      selected_value <- function(value, default = "") {
        value <- addDiscData_first(value, default)
        if (!addDiscData_present(value)) default else as.character(value)
      }
      optional_choices <- function(values, labels) {
        c("None" = "", stats::setNames(as.character(values), labels))
      }
      source_code <- as.character(row$source_parameter_code[[1]])
      source_name <- selected_value(row$source_parameter_name, source_code)
      match_fields <- c(
        paste0("parameter_code = ", source_code),
        paste0("unit = ", selected_value(row$source_unit, "(blank)")),
        addDiscData_source_conditions_label(row$source_matching_values)
      )
      saved_criteria <- addDiscData_source_conditions_label(
        applied_mapping$source_match
      )

      wellPanel(
        tags$h5(source_name),
        tags$p(
          tags$strong("Workbook match fields"),
          tags$br(),
          paste(match_fields[nzchar(match_fields)], collapse = ", ")
        ),
        if (nzchar(saved_criteria)) {
          tags$details(
            tags$summary("Saved match criteria"),
            tags$p(saved_criteria)
          )
        },
        YGwater:::shiny_ui_ready(ns("mapping_editor_ready"), editor$token),
        selectInput(
          ns("mapping_scope"),
          "Applies to",
          choices = c(
            "Source-wide / package downloads" = "source",
            "This workbook format" = "profile"
          ),
          selected = if (isTRUE(applied_mapping$profile_specific)) {
            "profile"
          } else {
            "source"
          }
        ),
        helpText(
          "Format-specific mappings take precedence over source-wide mappings. When the current mapping covers more source values, saving creates a more specific mapping for the selected row."
        ),
        fluidRow(
          column(
            6,
            selectizeInput(
              ns("mapping_parameter"),
              "AquaCache parameter and target units",
              choices = addDiscData_parameter_choices(isolate(params())),
              selected = selected_value(values$parameter_id),
              options = list(placeholder = "Select AquaCache parameter")
            )
          ),
          column(
            3,
            selectizeInput(
              ns("mapping_matrix_state"),
              "Matrix state",
              choices = stats::setNames(
                matrix_states$matrix_state_id,
                matrix_states$matrix_state_name
              ),
              selected = selected_value(values$matrix_state_id, "1")
            )
          ),
          column(
            3,
            selectizeInput(
              ns("mapping_sample_fraction"),
              "Sample fraction",
              choices = optional_choices(
                sample_fractions$sample_fraction_id,
                sample_fractions$sample_fraction
              ),
              selected = selected_value(values$sample_fraction_id)
            )
          )
        ),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("mapping_result_type"),
              "Result type",
              choices = stats::setNames(
                result_types$result_type_id,
                result_types$result_type
              ),
              selected = selected_value(values$result_type_id, "2")
            )
          ),
          column(
            4,
            selectizeInput(
              ns("mapping_result_value_type"),
              "Result value type",
              choices = stats::setNames(
                result_value_types$result_value_type_id,
                result_value_types$result_value_type
              ),
              selected = selected_value(values$result_value_type_id, "1")
            )
          ),
          column(
            4,
            selectizeInput(
              ns("mapping_reporting_basis"),
              "Reporting basis",
              choices = optional_choices(
                reporting_bases$reporting_basis_id,
                reporting_bases$reporting_basis
              ),
              selected = selected_value(values$reporting_basis_id)
            )
          )
        ),
        chemistry_metadata_ui(
          ns,
          "mapping_chem_",
          chemistry_catalogues,
          values
        ),
        discrete_protocol_input(
          ns("mapping_protocol"),
          isolate(protocols_methods()),
          selected = applied_mapping$protocol_method_id
        ),
        helpText(
          "Known unit conversions fill the multiplier and offset when the target changes. Both remain editable; review them when no catalogue conversion exists."
        ),
        fluidRow(
          column(
            4,
            numericInput(
              ns("mapping_conversion"),
              paste0(
                "Multiply source value [",
                selected_value(row$source_unit[[1]], "unitless"),
                "] by"
              ),
              value = addDiscData_num(values$conversion, 1)
            )
          ),
          column(
            4,
            numericInput(
              ns("mapping_result_offset"),
              "Then add",
              value = addDiscData_num(values$result_offset, 0)
            )
          ),
          column(
            4,
            tags$strong(textOutput(ns("mapping_target_unit"), inline = TRUE))
          )
        )
      )
    })

    observeEvent(input$refresh_parameters, {
      catalogue <- tryCatch(read_parameters(), error = identity)
      if (inherits(catalogue, "error")) {
        showNotification(
          paste(
            "Could not refresh AquaCache parameters.",
            conditionMessage(catalogue)
          ),
          type = "error"
        )
        return()
      }
      refreshed_parameters(catalogue)
      if (!is.null(selected_mapping_row())) {
        choices <- addDiscData_parameter_choices(params())
        selected <- intersect(
          as.character(input$mapping_parameter),
          unname(choices)
        )
        updateSelectizeInput(
          session,
          "mapping_parameter",
          choices = choices,
          selected = selected
        )
      }
      showNotification(
        "AquaCache parameter choices refreshed.",
        type = "message"
      )
    })

    mapping_suggestions <- reactive(mapping_chemistry_suggestions(con))
    initialized_mapping_editor <- reactiveVal(NULL)
    observeEvent(
      list(
        input$mapping_editor_ready,
        input$mapping_parameter,
        input$mapping_matrix_state
      ),
      {
        editor <- mapping_editor_state()
        req(
          !is.null(editor),
          identical(input$mapping_editor_ready, editor$token)
        )
        values <- editor$values
        initializing <- !identical(initialized_mapping_editor(), editor$token)
        parameter_id <- if (initializing) {
          addDiscData_int(values$parameter_id)
        } else {
          addDiscData_int(input$mapping_parameter)
        }
        matrix_state_id <- if (initializing) {
          addDiscData_int(values$matrix_state_id, 1L)
        } else {
          addDiscData_int(input$mapping_matrix_state, 1L)
        }
        parameter_rows <- params()
        parameter_index <- match(parameter_id, parameter_rows$parameter_id)
        matrix_index <- match(matrix_state_id, matrix_states$matrix_state_id)
        update_mapping_chemistry(
          session,
          "mapping_",
          parameter_rows[parameter_index, , drop = FALSE],
          matrix_states$matrix_state_code[matrix_index],
          chemistry_catalogues,
          reporting_bases,
          mapping_suggestions(),
          initial_values = if (initializing) values else NULL
        )
        if (initializing) {
          # The new controls already carry the saved multiplier and offset.
          initialized_mapping_editor(editor$token)
          return()
        }
        req(!is.na(parameter_id))
        if (
          identical(parameter_id, addDiscData_int(values$parameter_id)) &&
            identical(
              matrix_state_id,
              addDiscData_int(values$matrix_state_id, 1L)
            )
        ) {
          # Returning to the saved target restores its multiplier and offset.
          updateNumericInput(
            session,
            "mapping_conversion",
            value = addDiscData_num(values$conversion, 1)
          )
          updateNumericInput(
            session,
            "mapping_result_offset",
            value = addDiscData_num(values$result_offset, 0)
          )
          return()
        }
        target <- addDiscData_target_unit(
          parameter_rows,
          parameter_id,
          matrix_state_id,
          matrix_states
        )
        suggestion <- YGwater:::ac_mapping_conversion(
          editor$row$source_unit,
          target,
          mapping_unit_conversions
        )
        if (!is.null(suggestion)) {
          updateNumericInput(
            session,
            "mapping_conversion",
            value = suggestion$scale_a
          )
          updateNumericInput(
            session,
            "mapping_result_offset",
            value = suggestion$scale_b
          )
        }
      }
    )

    output$mapping_target_unit <- renderText({
      unit <- addDiscData_target_unit(
        params(),
        addDiscData_int(input$mapping_parameter),
        addDiscData_int(input$mapping_matrix_state, 1L),
        matrix_states
      )
      if (!length(unit) || !addDiscData_present(unit[[1]])) {
        return("AquaCache target unit: not configured")
      }
      paste(
        "AquaCache target unit:",
        unit[[1]],
        ". Review the multiplier and offset before saving."
      )
    })

    observeEvent(input$save_parameter_mappings, {
      row <- selected_mapping_row()
      if (is.null(row)) {
        showNotification(
          "Select a mapping-summary row first.",
          type = "warning"
        )
        return()
      }
      request <- tryCatch(
        {
          parameter_id <- addDiscData_int(input$mapping_parameter)
          if (is.na(parameter_id)) {
            stop("Select an AquaCache parameter before saving.")
          }
          sample_fraction_id <- addDiscData_int(
            input$mapping_sample_fraction
          )
          reporting_basis_id <- addDiscData_int(
            input$mapping_reporting_basis
          )
          chemistry <- chemistry_metadata_values(
            input,
            "mapping_chem_"
          )
          validate_parameter_mapping_descriptors(
            parameter_id,
            sample_fraction_id,
            reporting_basis_id,
            chemistry,
            addDiscData_int(input$mapping_matrix_state, 1L)
          )
          conversion <- addDiscData_num(input$mapping_conversion)
          result_offset <- addDiscData_num(input$mapping_result_offset)
          if (is.na(conversion) || !is.finite(conversion)) {
            stop("Enter a finite conversion multiplier.")
          }
          if (is.na(result_offset) || !is.finite(result_offset)) {
            stop("Enter a finite result offset.")
          }
          list(
            kind = "parameter",
            mapping_scope = addDiscData_first(input$mapping_scope, "source"),
            row = row,
            profile = selected_profile(),
            config = session$userData$config,
            parameter_id = parameter_id,
            result_type_id = addDiscData_int(input$mapping_result_type, 2L),
            sample_fraction_id = sample_fraction_id,
            result_value_type_id = addDiscData_int(
              input$mapping_result_value_type,
              1L
            ),
            reporting_basis_id = reporting_basis_id,
            protocol_method_id = addDiscData_int(input$mapping_protocol),
            applied_mapping = selected_parameter_mapping(),
            chemistry = chemistry,
            matrix_state_id = addDiscData_int(input$mapping_matrix_state, 1L),
            conversion = conversion,
            result_offset = result_offset
          )
        },
        error = function(e) e
      )
      if (inherits(request, "error")) {
        showNotification(
          paste("Saving mapping failed:", conditionMessage(request)),
          type = "error"
        )
        return()
      }

      profile_key <- addDiscData_profile_key(
        request$profile$source_code[[1]],
        request$profile$profile_code[[1]]
      )
      path <- data$raw_file_path
      has_current_preview <- length(path) == 1L &&
        !is.na(path) &&
        nzchar(path) &&
        file.exists(path) &&
        !is.null(input$file) &&
        identical(input$file$datapath, path) &&
        identical(data$preview_profile_key, profile_key)
      request$profile_key <- profile_key
      request$refresh_preview <- has_current_preview
      request$path <- if (has_current_preview) path else NULL
      request$negative_values_are_mdl <- isTRUE(input$negative_values_are_mdl)
      request$negative_mdl_exclusions <- data$negative_mdl_exclusions
      request$workbook_timezone <- input$workbook_timezone
      request$location_project_id <- location_project_id()
      request$locations <- locations()
      request$sample_types <- sample_types
      request$media <- media
      data$preview_is_stale <- has_current_preview
      invoke_error <- tryCatch(
        {
          parameter_mapping_save_task$invoke(request)
          NULL
        },
        error = function(e) e
      )
      if (inherits(invoke_error, "error")) {
        data$preview_is_stale <- FALSE
        showNotification(
          paste("Could not start saving the mapping:", invoke_error$message),
          type = "error"
        )
      }
    })

    location_mapping_rows <- reactive({
      rows <- data$df
      profile <- tryCatch(selected_profile(), error = function(e) NULL)
      if (!nrow(rows) || is.null(profile) || !nrow(profile)) {
        return(data.frame())
      }
      rows <- rows[
        !rows$sample_key %in% data$removed_sample_keys &
          addDiscData_present(rows$source_location_name) &
          is.na(addDiscData_blank_sample_kind(rows$source_location_name)),
        ,
        drop = FALSE
      ]
      if (!nrow(rows)) {
        return(data.frame())
      }
      if (!isTRUE(input$show_all_location_mappings)) {
        rows <- rows[is.na(rows$location_id), , drop = FALSE]
      }
      rows <- rows[order(!is.na(rows$location_id)), , drop = FALSE]
      key <- tolower(trimws(rows$source_location_name))
      rows <- rows[!duplicated(key), , drop = FALSE]
      rows[order(tolower(rows$source_location_name)), , drop = FALSE]
    })

    output$location_mapping_summary <- DT::renderDT(
      {
        rows <- location_mapping_rows()
        if (!nrow(rows)) {
          return(DT::datatable(
            data.frame(
              Message = if (isTRUE(input$show_all_location_mappings)) {
                "No source locations are available to map."
              } else {
                "No unmapped locations. Select Show already mapped locations to review existing matches."
              }
            ),
            rownames = FALSE,
            selection = "none",
            options = list(dom = "t")
          ))
        }
        current_locations <- locations()
        loc_ix <- match(rows$location_id, current_locations$location_id)
        summary <- data.frame(
          `Source location name` = rows$source_location_name,
          `Current AquaCache location` = addDiscData_location_labels(
            current_locations
          )[loc_ix],
          Status = rows$location_mapping_status,
          Candidates = rows$location_mapping_candidates,
          check.names = FALSE
        )
        summary[is.na(summary)] <- ""
        addDiscData_style_origin_columns(
          DT::datatable(
            summary,
            rownames = FALSE,
            selection = "single",
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              initComplete = htmlwidgets::JS(
                "function(settings, json) {",
                "$(this.api().table().header()).css({'font-size': '90%'});",
                "$(this.api().table().body()).css({'font-size': '80%'});",
                "}"
              )
            )
          ),
          source_columns = c("Source location name"),
          target_columns = c("Current AquaCache location")
        )
      },
      server = FALSE
    )

    selected_location_mapping <- reactive({
      rows <- location_mapping_rows()
      selected <- input$location_mapping_summary_rows_selected
      if (!nrow(rows) || length(selected) != 1L || selected > nrow(rows)) {
        return(NULL)
      }
      rows[selected, , drop = FALSE]
    })

    observeEvent(
      input$location_mapping_summary_rows_selected,
      {
        row <- selected_location_mapping()
        if (is.null(row)) {
          return()
        }
        current_location <- if (
          identical(as.character(row$location_mapping_status[[1]]), "unmapped")
        ) {
          NA_integer_
        } else {
          addDiscData_int(row$location_id[[1]])
        }
        current_sub <- if ("sub_location_id" %in% names(row)) {
          addDiscData_int(row$sub_location_id[[1]])
        } else {
          NA_integer_
        }
        current_locations <- locations()
        updateSelectizeInput(
          session,
          "location_mapping_target",
          choices = addDiscData_location_choices(
            current_locations,
            include_blank = TRUE
          ),
          selected = if (is.na(current_location)) {
            ""
          } else {
            as.character(current_location)
          }
        )
        updateSelectizeInput(
          session,
          "location_mapping_sublocation",
          selected = if (is.na(current_sub)) "" else as.character(current_sub)
        )
      },
      ignoreInit = TRUE
    )

    output$location_mapping_editor <- renderUI({
      row <- selected_location_mapping()
      if (is.null(row)) {
        return(tags$div(
          class = "text-muted",
          "Select a source location above."
        ))
      }
      current_locations <- locations()
      current_location <- if (
        identical(as.character(row$location_mapping_status[[1]]), "unmapped")
      ) {
        NA_integer_
      } else {
        addDiscData_int(row$location_id[[1]])
      }
      current_sub <- if ("sub_location_id" %in% names(row)) {
        addDiscData_int(row$sub_location_id[[1]])
      } else {
        NA_integer_
      }
      target_location <- addDiscData_int(
        input$location_mapping_target,
        current_location
      )
      available_sub <- if (is.na(target_location)) {
        sub_locations[FALSE, , drop = FALSE]
      } else {
        sub_locations[
          sub_locations$location_id == target_location,
          ,
          drop = FALSE
        ]
      }
      selected_sub <- addDiscData_int(
        input$location_mapping_sublocation,
        current_sub
      )
      if (!selected_sub %in% available_sub$sub_location_id) {
        selected_sub <- NA_integer_
      }
      wellPanel(
        tags$strong(row$source_location_name[[1]]),
        fluidRow(
          column(
            6,
            selectizeInput(
              ns("location_mapping_target"),
              "AquaCache location",
              choices = addDiscData_location_choices(
                current_locations,
                include_blank = TRUE
              ),
              selected = if (is.na(target_location)) {
                ""
              } else {
                as.character(target_location)
              },
              options = list(placeholder = "Choose a location", maxItems = 1)
            )
          ),
          column(
            6,
            selectizeInput(
              ns("location_mapping_sublocation"),
              "Sub-location (optional)",
              choices = c(
                "None" = "",
                stats::setNames(
                  as.character(available_sub$sub_location_id),
                  available_sub$sub_location_name
                )
              ),
              selected = if (is.na(selected_sub)) {
                ""
              } else {
                as.character(selected_sub)
              },
              options = list(placeholder = "None", maxItems = 1)
            )
          )
        )
      )
    })

    observeEvent(input$save_location_mapping, {
      row <- selected_location_mapping()
      if (is.null(row)) {
        showNotification("Select a source location first.", type = "warning")
        return()
      }
      request <- tryCatch(
        {
          location_id <- addDiscData_int(input$location_mapping_target)
          if (is.na(location_id)) {
            stop("Choose an AquaCache location.")
          }
          profile <- selected_profile()
          profile_key <- addDiscData_profile_key(
            profile$source_code[[1]],
            profile$profile_code[[1]]
          )
          path <- data$raw_file_path
          has_current_preview <- length(path) == 1L &&
            !is.na(path) &&
            nzchar(path) &&
            file.exists(path) &&
            !is.null(input$file) &&
            identical(input$file$datapath, path) &&
            identical(data$preview_profile_key, profile_key)
          list(
            kind = "location",
            location_project_id = location_project_id(),
            row = row,
            profile = profile,
            config = session$userData$config,
            location_id = location_id,
            sub_location_id = addDiscData_int(
              input$location_mapping_sublocation
            ),
            profile_key = profile_key,
            refresh_preview = has_current_preview,
            path = if (has_current_preview) path else NULL,
            negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
            negative_mdl_exclusions = data$negative_mdl_exclusions,
            workbook_timezone = input$workbook_timezone,
            locations = locations(),
            sample_types = sample_types,
            media = media
          )
        },
        error = function(e) e
      )
      if (inherits(request, "error")) {
        showNotification(
          paste("Saving location mapping failed:", conditionMessage(request)),
          type = "error"
        )
        return()
      }
      data$preview_is_stale <- request$refresh_preview
      invoke_error <- tryCatch(
        {
          location_mapping_save_task$invoke(request)
          NULL
        },
        error = function(e) e
      )
      if (inherits(invoke_error, "error")) {
        data$preview_is_stale <- FALSE
        showNotification(
          paste(
            "Could not start saving the location mapping:",
            conditionMessage(invoke_error)
          ),
          type = "error"
        )
      }
    })

    result_flag_mapping_rows <- reactive({
      rows <- data$df
      profile <- tryCatch(selected_profile(), error = function(e) NULL)
      if (!nrow(rows) || is.null(profile) || !nrow(profile)) {
        return(data.frame())
      }
      rows <- rows[
        addDiscData_present(rows$source_result_flag) &
          !rows$sample_key %in% data$removed_sample_keys &
          is.na(rows$preview_removed_result_key),
        ,
        drop = FALSE
      ]
      if (!nrow(rows)) {
        return(data.frame())
      }
      if (!isTRUE(input$show_all_flag_mappings)) {
        rows <- rows[
          !addDiscData_present(rows$result_flag_action),
          ,
          drop = FALSE
        ]
      }
      rows <- rows[
        order(addDiscData_present(rows$result_flag_action)),
        ,
        drop = FALSE
      ]
      keys <- paste(
        tolower(ifelse(
          is.na(rows$source_result_flag_column),
          "",
          rows$source_result_flag_column
        )),
        tolower(rows$source_result_flag),
        sep = "\r"
      )
      rows[!duplicated(keys), , drop = FALSE]
    })

    output$result_flag_mapping_summary <- DT::renderDT(
      {
        rows <- result_flag_mapping_rows()
        if (!nrow(rows)) {
          return(DT::datatable(
            data.frame(
              Message = if (isTRUE(input$show_all_flag_mappings)) {
                "No source result flags are available to map."
              } else {
                "No unmapped result flags. Select Show already mapped result flags to review saved mappings."
              }
            ),
            rownames = FALSE,
            selection = "none",
            options = list(dom = "t")
          ))
        }
        summary <- data.frame(
          `Source flag column` = ifelse(
            addDiscData_present(rows$source_result_flag_column),
            rows$source_result_flag_column,
            "Any column"
          ),
          `Source flag value` = rows$source_result_flag,
          Status = ifelse(
            addDiscData_present(rows$result_flag_action),
            "Mapped",
            "Needs mapping"
          ),
          `Current handling` = unname(c(
            keep_result = "Keep result",
            set_result_null = "Clear numeric result",
            skip_result = "Skip result",
            reject_row = "Reject row",
            note_only = "Add note only"
          )[rows$result_flag_action]),
          check.names = FALSE
        )
        summary[is.na(summary)] <- ""
        addDiscData_style_origin_columns(
          DT::datatable(
            summary,
            rownames = FALSE,
            selection = "single",
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              initComplete = htmlwidgets::JS(
                "function(settings, json) {",
                "$(this.api().table().header()).css({'font-size': '90%'});",
                "$(this.api().table().body()).css({'font-size': '80%'});",
                "}"
              )
            ),
          ),
          source_columns = c("Source flag column", "Source flag value"),
          target_columns = c("Current handling")
        )
      },
      server = FALSE
    )

    selected_result_flag_mapping <- reactive({
      rows <- result_flag_mapping_rows()
      selected <- input$result_flag_mapping_summary_rows_selected
      if (!nrow(rows) || length(selected) != 1L || selected > nrow(rows)) {
        return(NULL)
      }
      row <- rows[selected, , drop = FALSE]
      row$mapped_action <- NA_character_
      row$mapped_condition <- NA_integer_
      row$mapped_threshold_source <- NA_character_
      row$mapped_threshold <- NA_real_
      row$mapped_note <- NA_character_
      # Use the exact configuration that produced this preview. Selecting a
      # flag does not need a database round trip or a captured connection handle.
      mappings <- as.data.frame(data.table::rbindlist(
        data$preview_mapping_snapshot$mappings$result_flags,
        fill = TRUE
      ))
      if (nrow(mappings)) {
        mappings <- mappings[mappings$active %in% TRUE, , drop = FALSE]
      }
      if (nrow(mappings)) {
        value_match <- tolower(trimws(mappings$source_flag_value)) ==
          tolower(trimws(row$source_result_flag[[1]]))
        mapped_column <- tolower(trimws(mappings$source_flag_column))
        source_column <- tolower(trimws(row$source_result_flag_column[[1]]))
        column_match <- is.na(mapped_column) |
          !nzchar(mapped_column) |
          mapped_column == source_column
        hit <- which(value_match & column_match)
        if (length(hit)) {
          exact <- !is.na(mapped_column[hit]) &
            nzchar(mapped_column[hit]) &
            mapped_column[hit] == source_column
          profile_specific <- if ("profile_specific" %in% names(mappings)) {
            mappings$profile_specific[hit]
          } else {
            rep(FALSE, length(hit))
          }
          chosen <- hit[order(
            -as.integer(profile_specific),
            -as.integer(exact),
            mappings$priority[hit],
            mappings$import_result_flag_mapping_id[hit]
          )[[1]]]
          row$mapped_action <- mappings$result_action[[chosen]]
          row$mapped_condition <- mappings$result_condition_id[[chosen]]
          row$mapped_threshold_source <- mappings$result_condition_value_source[[
            chosen
          ]]
          row$mapped_threshold <- mappings$result_condition_value_literal[[
            chosen
          ]]
          row$mapped_note <- mappings$note_template[[chosen]]
        }
      }
      row
    })

    output$result_flag_mapping_editor <- renderUI({
      row <- selected_result_flag_mapping()
      if (is.null(row)) {
        return(tags$div(class = "text-muted", "Select a source flag above."))
      }
      wellPanel(
        tags$strong(paste0(
          if (addDiscData_present(row$source_result_flag_column[[1]])) {
            paste0(row$source_result_flag_column[[1]], ": ")
          },
          row$source_result_flag[[1]]
        )),
        fluidRow(
          column(
            4,
            selectizeInput(
              ns("flag_mapping_action"),
              "When this flag appears",
              choices = c(
                "Keep the result" = "keep_result",
                "Keep flag and clear numeric result" = "set_result_null",
                "Skip this result during import" = "skip_result",
                "Reject the result row" = "reject_row",
                "Add a note only" = "note_only"
              ),
              selected = if (addDiscData_present(row$mapped_action[[1]])) {
                row$mapped_action[[1]]
              } else {
                "keep_result"
              }
            )
          ),
          column(
            4,
            selectizeInput(
              ns("flag_mapping_condition"),
              "Result condition (optional)",
              choices = c(
                "None" = "",
                stats::setNames(
                  as.character(result_conditions$result_condition_id),
                  result_conditions$result_condition
                )
              ),
              selected = if (is.na(row$mapped_condition[[1]])) {
                ""
              } else {
                as.character(row$mapped_condition[[1]])
              }
            )
          ),
          column(
            4,
            selectizeInput(
              ns("flag_mapping_threshold_source"),
              "Condition value from",
              choices = c(
                "None" = "none",
                "Result" = "result",
                "Method detection limit" = "method_detection_limit",
                "Reporting detection limit" = "reporting_detection_limit",
                "Enter a value" = "literal"
              ),
              selected = if (
                addDiscData_present(row$mapped_threshold_source[[1]])
              ) {
                row$mapped_threshold_source[[1]]
              } else {
                "none"
              }
            )
          )
        ),
        conditionalPanel(
          condition = "input.flag_mapping_threshold_source == 'literal'",
          ns = ns,
          numericInput(
            ns("flag_mapping_threshold"),
            "Condition value",
            value = row$mapped_threshold[[1]]
          )
        ),
        textInput(
          ns("flag_mapping_note"),
          "Optional note to add",
          value = addDiscData_first(row$mapped_note[[1]], "")
        )
      )
    })

    observeEvent(
      input$open_create_locations,
      {
        updateTabsetPanel(
          session,
          "workflow_tabs",
          selected = "create_locations"
        )
      },
      ignoreInit = TRUE
    )

    created_location_sources <- reactiveVal(character())
    observeEvent(
      list(data$raw_file_path, location_project_id()),
      {
        created_location_sources(character())
      },
      ignoreNULL = FALSE
    )
    unmapped_location_sources <- reactive({
      rows <- data$df
      if (length(data$removed_sample_keys)) {
        rows <- rows[
          !rows$sample_key %in% data$removed_sample_keys,
          ,
          drop = FALSE
        ]
      }
      if (
        !nrow(rows) ||
          !all(c("source_location_name", "location_id") %in% names(rows))
      ) {
        return(character())
      }
      source <- trimws(as.character(rows$source_location_name))
      pending <- is.na(rows$location_id)
      if ("location_mapping_status" %in% names(rows)) {
        pending <- pending |
          (!is.na(rows$location_mapping_status) &
            rows$location_mapping_status == "unmapped")
      }
      source <- source[
        pending &
          !is.na(source) &
          nzchar(source) &
          is.na(addDiscData_blank_sample_kind(source))
      ]
      source <- source[
        !duplicated(tolower(source)) &
          !tolower(source) %in% tolower(created_location_sources())
      ]
      source[order(tolower(source))]
    })

    new_location_row_keys <- reactive({
      sources <- unmapped_location_sources()
      context <- list(
        data$raw_file_path,
        data$preview_profile_key,
        location_project_id()
      )
      # Keep inputs tied to their source when completed rows leave the table.
      keys <- vapply(
        tolower(sources),
        function(source) {
          rlang::hash(list(context, source))
        },
        character(1)
      )
      stats::setNames(keys, sources)
    })
    new_location_input_id <- function(field, row) {
      paste0("new_location_", field, "_", row)
    }
    new_location_row_selected <- function(row) {
      isTRUE(input[[new_location_input_id("create", row)]])
    }

    # Refresh when entering the tab, including locations created in other sessions.
    observeEvent(
      input$workflow_tabs,
      {
        if (identical(input$workflow_tabs, "create_locations")) {
          locations(read_locations())
        }
      },
      ignoreInit = TRUE
    )

    location_identity <- reactive({
      current <- locations()
      list(name = tolower(current$name), code = tolower(current$location_code))
    })
    new_location_conflict_ids <- reactive({
      row_keys <- new_location_row_keys()
      ids <- character()
      if (!length(row_keys)) {
        return(ids)
      }
      known <- location_identity()
      for (field in c("name", "code")) {
        field_ids <- new_location_input_id(field, unname(row_keys))
        defaults <- if (field == "name") {
          names(row_keys)
        } else {
          rep("", length(row_keys))
        }
        values <- vapply(
          seq_along(field_ids),
          function(i) {
            trimws(addDiscData_first(input[[field_ids[[i]]]], defaults[[i]]))
          },
          character(1)
        )
        used <- !is.na(values) &
          nzchar(values) &
          tolower(values) %in% known[[field]]
        if (any(used)) {
          ids <- c(ids, ns(field_ids[used]))
        }
      }
      ids
    })
    observeEvent(new_location_conflict_ids(), {
      session$sendCustomMessage(
        "addDiscData.locationConflicts",
        list(
          container = ns("new_location_rows"),
          ids = as.list(new_location_conflict_ids())
        )
      )
    })

    observe({
      sources <- unmapped_location_sources()
      updateSelectizeInput(
        session,
        "new_location_map_target",
        choices = stats::setNames(sources, sources),
        selected = if (length(sources)) sources[[1]] else character()
      )
    })

    output$new_location_rows <- renderUI({
      row_keys <- new_location_row_keys()
      if (!length(row_keys)) {
        return(tags$p(
          class = "text-muted",
          if (is.null(data$raw_file_path)) {
            "Select a file and preview it to list unmapped source locations."
          } else {
            "There are no unmapped source locations in this preview."
          }
        ))
      }

      input_id <- function(field, row) {
        ns(new_location_input_id(field, row))
      }
      type_choices <- c(
        "Choose a type" = "",
        stats::setNames(
          as.character(location_types$type_id),
          location_types$type
        )
      )
      network_choices <- stats::setNames(
        as.character(location_networks$network_id),
        location_networks$name
      )
      project_choices <- stats::setNames(
        as.character(location_projects$project_id),
        location_projects$name
      )

      tags$div(
        class = "table-responsive new-location-table",
        tags$table(
          class = "table table-sm table-striped align-middle",
          tags$thead(tags$tr(
            tags$th("Create location"),
            tags$th("Unmapped source location"),
            tags$th("Create mapping"),
            tags$th("Location code"),
            tags$th("English name *"),
            tags$th(
              "Alias",
              title = "An alternate location name. Import matching can use this value when a source location name differs from the English name.",
              tabindex = "0"
            ),
            tags$th("Location type *"),
            tags$th("Latitude *"),
            tags$th("Longitude *"),
            tags$th("Network(s)"),
            tags$th("Project(s)"),
            tags$th("Visible to"),
            tags$th(
              "Note",
              title = "Optional location-level context, such as access or site details. Use a sample or result note for observations about collected data.",
              tabindex = "0"
            )
          )),
          tags$tbody(lapply(seq_along(row_keys), function(i) {
            source <- names(row_keys)[[i]]
            row <- row_keys[[i]]
            create_id <- new_location_input_id("create", row)
            mapping_id <- new_location_input_id("create_mapping", row)
            code_id <- new_location_input_id("code", row)
            name_id <- new_location_input_id("name", row)
            create <- !identical(isolate(input[[create_id]]), FALSE)
            tags$tr(
              class = if (!create) "new-location-row-skipped",
              tags$td(
                class = "new-location-create",
                checkboxInput(
                  ns(create_id),
                  tags$span(
                    class = "visually-hidden",
                    paste("Create location for", source)
                  ),
                  value = create
                )
              ),
              tags$th(scope = "row", source),
              tags$td(
                class = "new-location-mapping",
                checkboxInput(
                  ns(mapping_id),
                  tags$span(
                    class = "visually-hidden",
                    paste("Create mapping for", source)
                  ),
                  value = create &&
                    !identical(isolate(input[[mapping_id]]), FALSE)
                )
              ),
              tags$td(
                class = "new-location-code",
                textInput(
                  ns(code_id),
                  tags$span(
                    class = "visually-hidden",
                    paste("Location code for", source)
                  ),
                  value = addDiscData_first(isolate(input[[code_id]]), ""),
                  placeholder = "Leave empty to auto generate (recommended)",
                  width = "310px"
                )
              ),
              tags$td(
                class = "new-location-name",
                textInput(
                  ns(name_id),
                  tags$span(
                    class = "visually-hidden",
                    paste("English name for", source)
                  ),
                  value = addDiscData_first(isolate(input[[name_id]]), source),
                  width = "190px"
                )
              ),
              tags$td(textInput(
                input_id("alias", row),
                NULL,
                value = "",
                width = "140px"
              )),
              tags$td(selectizeInput(
                input_id("type", row),
                NULL,
                choices = type_choices,
                selected = "",
                options = list(dropdownParent = "body"),
                width = "175px"
              )),
              tags$td(numericInput(
                input_id("latitude", row),
                NULL,
                value = NA,
                min = -90,
                max = 90,
                step = 0.000001,
                width = "125px"
              )),
              tags$td(numericInput(
                input_id("longitude", row),
                NULL,
                value = NA,
                min = -180,
                max = 180,
                step = 0.000001,
                width = "125px"
              )),
              tags$td(selectizeInput(
                input_id("network", row),
                NULL,
                choices = network_choices,
                selected = NULL,
                multiple = TRUE,
                options = list(
                  dropdownParent = "body",
                  placeholder = "Optional; select any"
                ),
                width = "180px"
              )),
              tags$td(selectizeInput(
                input_id("project", row),
                NULL,
                choices = project_choices,
                selected = isolate(as.character(location_project_id())),
                multiple = TRUE,
                options = list(
                  dropdownParent = "body",
                  placeholder = "Optional; select any"
                ),
                width = "180px"
              )),
              tags$td(selectizeInput(
                input_id("share_with", row),
                NULL,
                choices = location_share_choices,
                selected = "public_reader",
                multiple = TRUE,
                options = list(
                  dropdownParent = "body",
                  placeholder = "All users",
                  plugins = list("remove_button")
                ),
                width = "180px"
              )),
              tags$td(textAreaInput(
                input_id("note", row),
                NULL,
                value = "",
                rows = 2,
                width = "190px"
              ))
            )
          }))
        )
      )
    })

    new_location_map_row <- reactiveVal(NULL)
    new_location_map_center <- reactiveVal(
      list(lat = 64, lon = -135, zoom = 4)
    )
    new_location_map_selection <- reactiveVal(NULL)
    new_location_map_zoom <- reactiveVal(NA_real_)

    existing_location_map_data <- function() {
      locs <- locations()
      if (is.null(locs) || nrow(locs) == 0) {
        return(data.frame())
      }
      locs$latitude <- suppressWarnings(as.numeric(locs$latitude))
      locs$longitude <- suppressWarnings(as.numeric(locs$longitude))
      locs <- locs[
        is.finite(locs$latitude) &
          is.finite(locs$longitude) &
          locs$latitude >= -90 &
          locs$latitude <= 90 &
          locs$longitude >= -180 &
          locs$longitude <= 180,
        ,
        drop = FALSE
      ]
      if (!nrow(locs)) {
        return(locs)
      }

      clean_text <- function(x) {
        x <- as.character(x)
        x[is.na(x)] <- ""
        x
      }
      name <- clean_text(locs$name)
      code <- clean_text(locs$location_code)
      alias <- clean_text(locs$alias)
      locs$map_label <- sprintf("%s (%s)", name, code)
      locs$map_popup <- sprintf(
        "<strong>%s</strong><br/>Code: %s<br/>Alias: %s",
        htmltools::htmlEscape(name),
        htmltools::htmlEscape(code),
        htmltools::htmlEscape(alias)
      )
      locs
    }

    output$new_location_picker_map <- leaflet::renderLeaflet({
      center <- new_location_map_center()
      selection <- isolate(new_location_map_selection())
      existing_locs <- existing_location_map_data()
      map <- leaflet::leaflet(
        options = leaflet::leafletOptions(maxZoom = 19)
      ) %>%
        leaflet::addProviderTiles(leaflet::providers$Esri.WorldTopoMap) %>%
        leaflet::addProviderTiles(
          leaflet::providers$Esri.WorldImagery,
          group = "Satellite"
        ) %>%
        leaflet::addLayersControl(
          baseGroups = c("Esri.WorldTopoMap", "Satellite"),
          overlayGroups = "Existing locations",
          options = leaflet::layersControlOptions(collapsed = FALSE)
        ) %>%
        leaflet::addScaleBar(
          options = leaflet::scaleBarOptions(imperial = FALSE)
        ) %>%
        leaflet::setView(
          lng = center$lon,
          lat = center$lat,
          zoom = center$zoom
        )

      if (nrow(existing_locs)) {
        map <- map %>%
          leaflet::addCircleMarkers(
            data = existing_locs,
            lng = ~longitude,
            lat = ~latitude,
            radius = 5,
            color = "#DC4405",
            weight = 2,
            opacity = 0.9,
            fillColor = "#F2A900",
            fillOpacity = 0.65,
            group = "Existing locations",
            label = ~map_label,
            popup = ~map_popup,
            layerId = ~ paste0("existing_location_", location_id),
            labelOptions = leaflet::labelOptions(direction = "auto")
          )
      }
      if (!is.null(selection)) {
        map <- map %>%
          leaflet::addCircleMarkers(
            lng = selection$lon,
            lat = selection$lat,
            radius = 6,
            color = "#007B8A",
            fillOpacity = 0.9,
            group = "selected_point"
          )
      }
      map %>%
        leaflet::addLegend(
          position = "bottomright",
          colors = c("#DC4405", "#007B8A"),
          labels = c("Existing locations", "Selected location"),
          opacity = 1
        )
    }) %>%
      bindEvent(input$open_new_location_map)

    draw_new_location_selected_point <- function() {
      selection <- isolate(new_location_map_selection())
      if (is.null(selection)) {
        return(invisible(NULL))
      }
      leaflet::leafletProxy(
        ns("new_location_picker_map"),
        session = session
      ) %>%
        leaflet::clearGroup("selected_point") %>%
        leaflet::addCircleMarkers(
          lng = selection$lon,
          lat = selection$lat,
          radius = 6,
          color = "#007B8A",
          fillOpacity = 0.9,
          group = "selected_point"
        )
    }

    output$new_location_map_zoom_note <- renderUI({
      zoom <- new_location_map_zoom()
      if (is.null(zoom) || !is.finite(zoom) || zoom < 14) {
        return(div(
          style = "color: #b42318; font-size: 14px; margin-top: 8px;",
          "Zoom in to level 14 or higher before using the selected coordinates."
        ))
      }
      div(
        style = "color: #027a48; font-size: 14px; margin-top: 8px;",
        "Zoom level is sufficient. Select a point, then choose Use selected location."
      )
    })

    output$new_location_map_selection_note <- renderUI({
      selection <- new_location_map_selection()
      if (is.null(selection)) {
        return(tags$p("Click the map to place the selected-location marker."))
      }
      tags$p(sprintf(
        "Selected coordinates: %.8f, %.8f",
        selection$lat,
        selection$lon
      ))
    })

    observeEvent(
      input$open_new_location_map,
      {
        row_keys <- new_location_row_keys()
        source <- addDiscData_first(input$new_location_map_target, "")
        row <- unname(row_keys[source])
        if (is.na(row) || !new_location_row_selected(row)) {
          showNotification(
            "Choose a row with Create location checked before opening the map.",
            type = "warning"
          )
          return()
        }

        latitude <- addDiscData_num(
          input[[new_location_input_id("latitude", row)]]
        )
        longitude <- addDiscData_num(
          input[[new_location_input_id("longitude", row)]]
        )
        has_coordinates <- is.finite(latitude) && is.finite(longitude)
        center <- if (has_coordinates) {
          list(lat = latitude, lon = longitude, zoom = 12)
        } else {
          list(lat = 64, lon = -135, zoom = 4)
        }
        new_location_map_row(row)
        new_location_map_center(center)
        new_location_map_zoom(center$zoom)
        new_location_map_selection(
          if (has_coordinates) {
            list(lat = latitude, lon = longitude)
          } else {
            NULL
          }
        )
        showModal(modalDialog(
          title = paste("Choose coordinates for", source),
          tags$p(
            "Click to place or move the selected-location marker. Existing AquaCache locations appear in orange."
          ),
          leaflet::leafletOutput(
            ns("new_location_picker_map"),
            height = "60vh"
          ),
          uiOutput(ns("new_location_map_zoom_note")),
          uiOutput(ns("new_location_map_selection_note")),
          easyClose = TRUE,
          footer = tagList(
            modalButton("Cancel"),
            actionButton(
              ns("new_location_use_selected"),
              "Use selected location"
            )
          ),
          size = "l"
        ))
        shinyjs::disable("new_location_use_selected")
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$new_location_picker_map_click,
      {
        click <- input$new_location_picker_map_click
        if (
          is.null(click$lat) ||
            is.null(click$lng) ||
            !is.finite(click$lat) ||
            !is.finite(click$lng)
        ) {
          return()
        }
        new_location_map_selection(list(lat = click$lat, lon = click$lng))
        draw_new_location_selected_point()
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$new_location_picker_map_zoom,
      {
        zoom <- suppressWarnings(as.numeric(input$new_location_picker_map_zoom))
        if (!length(zoom) || !is.finite(zoom[[1]])) {
          return()
        }
        new_location_map_zoom(zoom[[1]])
        if (zoom[[1]] < 14) {
          shinyjs::disable("new_location_use_selected")
        } else {
          shinyjs::enable("new_location_use_selected")
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$new_location_use_selected,
      {
        zoom <- new_location_map_zoom()
        if (is.null(zoom) || !is.finite(zoom) || zoom < 14) {
          showNotification(
            "Zoom in to level 14 or higher before using the selected coordinates.",
            type = "warning"
          )
          return()
        }
        selection <- new_location_map_selection()
        if (is.null(selection)) {
          showNotification("Click a point on the map to select coordinates.")
          return()
        }
        row <- new_location_map_row()
        if (
          is.null(row) ||
            !row %in% new_location_row_keys() ||
            !new_location_row_selected(row)
        ) {
          showNotification(
            "Choose a row with Create location checked to set its coordinates.",
            type = "warning"
          )
          return()
        }
        updateNumericInput(
          session,
          new_location_input_id("latitude", row),
          value = selection$lat
        )
        updateNumericInput(
          session,
          new_location_input_id("longitude", row),
          value = selection$lon
        )
        removeModal()
        showNotification(
          sprintf(
            "Coordinates set to %.8f, %.8f.",
            selection$lat,
            selection$lon
          ),
          type = "message"
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$create_new_locations,
      {
        row_keys <- new_location_row_keys()
        if (!length(row_keys)) {
          showNotification(
            "There are no unmapped source locations to create.",
            type = "warning"
          )
          return()
        }
        if (is.null(data$raw_file_path) || isTRUE(data$preview_is_stale)) {
          showNotification(
            "Preview the current file again before creating locations.",
            type = "warning"
          )
          return()
        }
        create <- vapply(row_keys, new_location_row_selected, logical(1))
        if (!any(create)) {
          showNotification(
            "Select at least one location to create.",
            type = "warning"
          )
          return()
        }
        sources <- names(row_keys)[create]
        rows <- unname(row_keys[create])
        read_text <- function(field, row, default = "") {
          value <- input[[new_location_input_id(field, row)]]
          if (is.null(value) || !length(value) || is.na(value[[1]])) {
            return(default)
          }
          trimws(as.character(value[[1]]))
        }
        read_ids <- function(field, row) {
          value <- input[[new_location_input_id(field, row)]]
          if (is.null(value) || !length(value)) {
            return(integer())
          }
          value <- trimws(as.character(value))
          value <- value[!is.na(value) & nzchar(value)]
          ids <- suppressWarnings(as.integer(value))
          if (anyNA(ids)) {
            stop("A selected network or project has an invalid ID.")
          }
          unique(ids)
        }
        read_share <- function(row) {
          addDiscData_share_selection(
            input[[new_location_input_id("share_with", row)]],
            location_share_choices
          )
        }
        names <- vapply(
          rows,
          function(row) read_text("name", row),
          character(1),
          USE.NAMES = FALSE
        )
        location_codes <- addDiscData_optional_text(vapply(
          rows,
          function(row) read_text("code", row),
          character(1),
          USE.NAMES = FALSE
        ))
        aliases <- vapply(
          rows,
          function(row) {
            value <- read_text("alias", row)
            if (nzchar(value)) value else NA_character_
          },
          character(1),
          USE.NAMES = FALSE
        )
        types <- vapply(
          rows,
          function(row) addDiscData_int(read_text("type", row)),
          integer(1),
          USE.NAMES = FALSE
        )
        latitude <- vapply(
          rows,
          function(row) {
            addDiscData_num(input[[new_location_input_id("latitude", row)]])
          },
          numeric(1),
          USE.NAMES = FALSE
        )
        longitude <- vapply(
          rows,
          function(row) {
            addDiscData_num(input[[new_location_input_id("longitude", row)]])
          },
          numeric(1),
          USE.NAMES = FALSE
        )
        networks <- lapply(
          rows,
          function(row) read_ids("network", row)
        )
        projects <- lapply(
          rows,
          function(row) read_ids("project", row)
        )
        shares <- tryCatch(
          lapply(rows, read_share),
          error = function(e) e
        )
        if (inherits(shares, "error")) {
          showNotification(
            paste("Invalid location sharing selection:", shares$message),
            type = "error"
          )
          return()
        }
        primary_networks <- vapply(
          networks,
          function(ids) if (length(ids)) ids[[1]] else NA_integer_,
          integer(1)
        )
        primary_projects <- vapply(
          projects,
          function(ids) if (length(ids)) ids[[1]] else NA_integer_,
          integer(1)
        )
        notes <- vapply(
          rows,
          function(row) {
            value <- read_text("note", row)
            if (nzchar(value)) value else NA_character_
          },
          character(1),
          USE.NAMES = FALSE
        )

        if (any(!nzchar(names))) {
          showNotification(
            "Enter an English name for every new location.",
            type = "error"
          )
          return()
        }
        if (anyNA(types)) {
          showNotification(
            "Choose a location type for every new location.",
            type = "error"
          )
          return()
        }
        if (
          any(!is.finite(latitude)) ||
            any(!is.finite(longitude)) ||
            any(latitude < -90 | latitude > 90) ||
            any(longitude < -180 | longitude > 180)
        ) {
          showNotification(
            "Set a valid latitude and longitude for every new location. Use the map picker if helpful.",
            type = "error"
          )
          return()
        }
        if (anyDuplicated(tolower(names))) {
          showNotification(
            "Each new location must have a unique English name.",
            type = "error"
          )
          return()
        }
        if (anyDuplicated(tolower(location_codes[!is.na(location_codes)]))) {
          showNotification(
            "Each supplied location code must be unique.",
            type = "error"
          )
          return()
        }
        coordinates <- paste(
          format(latitude, digits = 12),
          format(longitude, digits = 12)
        )
        if (anyDuplicated(coordinates)) {
          showNotification(
            "Each new location must have unique coordinates.",
            type = "error"
          )
          return()
        }

        profile <- selected_profile()
        if (is.null(profile) || !nrow(profile)) {
          showNotification(
            "Choose a workbook format before creating locations.",
            type = "error"
          )
          return()
        }
        location_rows <- data.frame(
          name = names,
          alias = aliases,
          location_code = location_codes,
          latitude = latitude,
          longitude = longitude,
          share_with = vapply(
            shares,
            function(groups) paste(groups, collapse = ","),
            character(1)
          ),
          location_type = types,
          note = notes,
          contact = rep(NA_character_, length(sources)),
          network = primary_networks,
          project = primary_projects,
          stringsAsFactors = FALSE
        )

        request <- list(
          config = session$userData$config,
          location_rows = location_rows,
          path = data$raw_file_path,
          location_project_id = location_project_id(),
          create_mapping = vapply(
            rows,
            function(row) {
              isTRUE(input[[new_location_input_id("create_mapping", row)]])
            },
            logical(1),
            USE.NAMES = FALSE
          ),
          sources = sources,
          names = names,
          networks = networks,
          projects = projects,
          profile = profile
        )
        invoke_error <- tryCatch(
          {
            location_create_task$invoke(request)
            NULL
          },
          error = function(e) e
        )
        if (inherits(invoke_error, "error")) {
          showNotification(
            paste("Could not start creating locations:", invoke_error$message),
            type = "error"
          )
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(input$save_result_flag_mapping, {
      row <- selected_result_flag_mapping()
      if (is.null(row)) {
        showNotification("Select a source result flag first.", type = "warning")
        return()
      }
      tryCatch(
        {
          threshold_source <- input$flag_mapping_threshold_source
          threshold <- if (identical(threshold_source, "literal")) {
            addDiscData_num(input$flag_mapping_threshold)
          } else {
            NA_real_
          }
          if (
            identical(threshold_source, "literal") &&
              (is.na(threshold) || !is.finite(threshold))
          ) {
            stop("Enter a finite condition value.")
          }
          profile <- selected_profile()
          AquaCache::upsertImportResultFlagMappings(
            con = session$userData$AquaCache,
            source_code = profile$source_code[[1]],
            source_name = profile$source_code[[1]],
            profile_code = profile$profile_code[[1]],
            mappings = data.frame(
              source_flag_column = if (
                addDiscData_present(row$source_result_flag_column[[1]])
              ) {
                row$source_result_flag_column[[1]]
              } else {
                NA_character_
              },
              source_flag_value = row$source_result_flag[[1]],
              result_condition_id = addDiscData_int(
                input$flag_mapping_condition
              ),
              result_condition_value_source = threshold_source,
              result_condition_value_literal = threshold,
              result_action = input$flag_mapping_action,
              note_template = if (
                addDiscData_present(input$flag_mapping_note)
              ) {
                input$flag_mapping_note
              } else {
                NA_character_
              },
              priority = 50L,
              active = TRUE,
              note = "Saved from YGwater add discrete data result-flag mapping editor."
            )
          )
          mapping_revision(mapping_revision() + 1L)
          preview_error <- tryCatch(
            {
              refreshed <- refresh_current_preview(
                profile,
                preserve_edits = TRUE
              )
              if (isTRUE(refreshed)) {
                NULL
              } else {
                "The earlier upload is no longer available. Select it again and preview it."
              }
            },
            error = function(e) e$message
          )
          showNotification(
            if (is.null(preview_error)) {
              "Saved result-flag mapping and refreshed the preview while retaining your result edits."
            } else {
              paste(
                "Result-flag mapping saved, but the current preview could not be refreshed:",
                preview_error
              )
            },
            type = if (is.null(preview_error)) "message" else "warning"
          )
        },
        error = function(e) {
          showNotification(
            paste("Saving result-flag mapping failed:", e$message),
            type = "error"
          )
        }
      )
    })

    # Use the same row indices for display, selection, and cell edits.
    # Manual sample shells carry collection metadata, not result data.
    selected_result_rows <- reactive({
      rows <- data$df
      indices <- addDiscData_preview_result_indices(
        rows,
        data$removed_sample_keys
      )
      indices[rows$sample_key[indices] %in% selected_sample_key()]
    })
    stored_results_sample <- reactive({
      row <- selected_sample_row()
      if (is.null(row)) NA_integer_ else row$existing_sample_id[[1L]]
    })
    show_stored_results <- reactive({
      !is.na(stored_results_sample()) && isTRUE(input$show_stored_results)
    })
    output$stored_results_toggle <- renderUI({
      if (!is.na(stored_results_sample())) {
        checkboxInput(
          ns("show_stored_results"),
          "Show existing AquaCache results",
          value = isTRUE(isolate(input$show_stored_results))
        )
      }
    })
    stored_results <- reactive({
      if (!show_stored_results()) {
        return(data.frame())
      }
      stored_results_revision()
      key <- as.character(stored_results_sample())
      if (!exists(key, envir = stored_result_cache, inherits = FALSE)) {
        stored <- tryCatch(
          addDiscData_read_stored_results(
            con,
            stored_results_sample(),
            isTRUE(check_results$can_check_dependencies)
          ),
          error = function(e) {
            showNotification(
              paste(
                "Could not load existing AquaCache results.",
                conditionMessage(e)
              ),
              type = "error"
            )
            NULL
          }
        )
        if (is.null(stored)) {
          return(data.frame())
        }
        stored_result_cache[[key]] <- stored
      }
      stored_result_cache[[key]]
    })
    displayed_stored_results <- reactive({
      rows <- stored_results()
      if (!nrow(rows)) {
        return(rows)
      }
      rows$source_code <- "YGwater-manual"
      rows$mapping_status <- ""
      changes <- stored_result_changes()
      for (i in which(as.character(rows$result_id) %in% names(changes))) {
        change <- changes[[as.character(rows$result_id[[i]])]]
        if (!identical(rows$stored_version[[i]], change$stored_version)) {
          rows$mapping_status[[i]] <- "Changed in AquaCache"
        } else if (is.null(change$new_values)) {
          rows$mapping_status[[i]] <- "Removal pending"
        } else {
          rows[i, names(change$new_values)] <- change$new_values
          rows$mapping_status[[i]] <- "Edit pending"
        }
      }
      rows
    })
    result_table_indices <- reactive({
      c(
        selected_result_rows(),
        -as.integer(displayed_stored_results()$result_id)
      )
    })
    selected_result_row <- reactive({
      index <- selected_result_index()
      if (is.null(index) || !index %in% result_table_indices()) {
        return(NULL)
      }
      if (index < 0L) {
        rows <- displayed_stored_results()
        return(rows[match(-index, rows$result_id), , drop = FALSE])
      }
      data$df[index, , drop = FALSE]
    })
    selected_stored_change <- reactive({
      row <- selected_result_row()
      if (!is.null(row$result_id)) {
        stored_result_changes()[[as.character(row$result_id[[1L]])]]
      }
    })
    stage_stored_result_change <- function(row, new_values) {
      id <- row$result_id[[1L]]
      changes <- stored_result_changes()
      original <- stored_results()
      original <- original[match(id, original$result_id), , drop = FALSE]
      if (!is.null(new_values)) {
        changed <- vapply(
          names(new_values),
          function(field) {
            previous <- original[[field]][[1L]]
            next_value <- new_values[[field]]
            !(isTRUE(previous == next_value) ||
              (is.na(previous) && is.na(next_value)))
          },
          logical(1)
        )
        new_values <- new_values[changed]
      }
      key <- as.character(id)
      changes[[key]] <- if (is.null(new_values) || length(new_values)) {
        list(
          result_id = id,
          sample_id = row$sample_id[[1L]],
          sample_key = selected_sample_key(),
          stored_version = original$stored_version[[1L]],
          new_values = new_values
        )
      }
      stored_result_changes(changes)
    }
    output$undo_stored_result <- renderUI({
      if (!is.null(selected_stored_change())) {
        actionButton(ns("undo_stored_result_change"), "Undo pending change")
      }
    })
    observeEvent(input$undo_stored_result_change, {
      row <- req(selected_result_row())
      changes <- stored_result_changes()
      changes[[as.character(req(row$result_id))]] <- NULL
      stored_result_changes(changes)
    })
    observeEvent(input$data_table_rows_selected, {
      index <- input$data_table_rows_selected
      rows <- result_table_indices()
      selected_result_indices(if (length(index) && all(index %in% seq_along(rows))) {
        rows[sort(unique(index))]
      })
    }, ignoreNULL = FALSE)
    observeEvent(
      data$preview_base,
      {
        selected_result_indices(NULL)
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    observeEvent(
      selected_sample_key(),
      {
        selected_result_indices(NULL)
      },
      ignoreNULL = FALSE
    )
    observeEvent(input$new_result, {
      selected_result_indices(NULL)
      result_form_revision(result_form_revision() + 1L)
      DT::selectRows(DT::dataTableProxy("data_table", session = session), NULL)
      bslib::accordion_panel_open(
        "manual_result_accordion",
        "result_details",
        session = session
      )
    })

    # A selection may span pages or filtered-out rows. Review an immutable
    # snapshot and recheck the entire batch before staging even one change.
    pending_removal <- reactiveVal(NULL)
    remove_preview_rows <- function(kind, confirmed = NULL) {
      samples <- kind == "sample"
      ids <- if (samples) selected_sample_keys() else selected_result_indices()
      n <- length(ids)
      if (!n) {
        showNotification(paste("Select a", kind, "to remove."), type = "warning")
        return()
      }
      if (samples) {
        all_rows <- sample_location_rows()
        index <- match(ids, all_rows$sample_key)
        rows <- all_rows[index, , drop = FALSE]
        visible <- addDiscData_preview_result_indices(data$df, data$removed_sample_keys)
        affected <- data$df[visible[data$df$sample_key[visible] %in% ids], , drop = FALSE]
      } else {
        index <- match(ids, result_table_indices())
        rows <- selected_results()[index, , drop = FALSE]
        affected <- NULL
      }
      snapshot <- list(kind = kind, ids = ids, rows = rows, affected = affected,
                       sample_keys = selected_sample_keys())
      if (anyNA(index) || (!is.null(confirmed) && !identical(snapshot, confirmed))) {
        showNotification("The preview changed. Review your selection again.", type = "warning")
        return()
      }
      stored <- if (samples) integer() else which(ids < 0L)
      if (length(stored) && (!isTRUE(check_results$can_delete) ||
          is.null(rows$protected) || !all(rows$protected[stored] %in% FALSE) ||
          any(rows$mapping_status[stored] %in% c("Changed in AquaCache", "Removal pending")))) {
        showNotification(
          "An existing result cannot be removed or is already pending removal. Nothing was changed.",
          type = "warning"
        )
        return()
      }
      if (n > 1L && is.null(confirmed)) {
        if (samples) {
          display <- data.frame(
            Row = index,
            Sample = rows$source_sample_id,
            Station = rows$source_location_name,
            Location = locations()$name[match(rows$location_id, locations()$location_id)],
            `Collected (UTC)` = format(rows$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
            `AquaCache ID` = rows$existing_sample_id,
            Results = tabulate(match(affected$sample_key, ids), nbins = n),
            check.names = FALSE
          )
          detail <- "These samples and their results will be excluded from this upload. Stored samples will remain in AquaCache."
        } else {
          display <- result_display()[index, c(
            "Row", "Origin", "Parameter", "Sample fraction", "Result value",
            "Result condition", "Condition value", "Target unit", "Note"
          ), drop = FALSE]
          if (length(stored)) display[["AquaCache ID"]] <- rows$result_id
          detail <- paste("Selected sample", selected_sample_row()$source_sample_id,
                          "will have the listed changes staged for upload.")
        }
        # Send the complete review with its button. Escape workbook text and
        # retain small detection limits without fixed-decimal rounding.
        cells <- lapply(display, function(column) {
          value <- as.character(column)
          value[is.na(value)] <- ""
          paste0("<td>", htmltools::htmlEscape(value), "</td>")
        })
        review <- tags$table(
          class = "table table-sm table-striped",
          tags$thead(class = "sticky-top table-light", tags$tr(lapply(names(display), tags$th))),
          tags$tbody(HTML(paste0("<tr>", do.call(paste0, cells), "</tr>", collapse = "")))
        )
        pending_removal(snapshot)
        label <- sprintf("Remove %d %ss", n, kind)
        showModal(modalDialog(
          title = paste0(label, "?"),
          tags$p("This list includes selections on other pages and rows hidden by filters."),
          tags$p(detail),
          if (length(stored)) tags$p(class = "alert alert-danger", sprintf(
            "Uploading this sample will delete %d existing result(s) from AquaCache.", length(stored)
          )),
          tags$div(style = "max-height: 50vh; overflow: auto;", review),
          size = "xl",
          footer = tagList(
            actionButton(ns("cancel_removal"), "Cancel"),
            actionButton(ns("confirm_removal"), label, class = "btn-danger")
          )
        ))
        return()
      }
      if (samples) {
        data$removed_sample_keys <- c(data$removed_sample_keys, ids)
        selected_sample_keys(NULL)
        pending_sample_group(NULL)
      } else {
        for (i in stored) stage_stored_result_change(rows[i, , drop = FALSE], NULL)
        # Preserve source occurrences so a refresh can reapply the omissions.
        if (any(ids > 0L)) data$df$preview_removed_result_key[ids[ids > 0L]] <- ""
      }
      # Keep a single stored result selected so Undo remains available.
      if (n > 1L || !length(stored)) selected_result_indices(NULL)
      showNotification(
        sprintf("Staged removal of %d %s%s.", n, kind, if (n == 1L) "" else "s"),
        type = "message"
      )
    }
    observeEvent(input$remove_sample, remove_preview_rows("sample"))
    observeEvent(input$remove_result, remove_preview_rows("result"))
    observeEvent(input$cancel_removal, {
      pending_removal(NULL)
      removeModal()
    })
    observeEvent(input$confirm_removal, {
      snapshot <- req(pending_removal())
      pending_removal(NULL)
      removeModal()
      remove_preview_rows(snapshot$kind, snapshot)
    })

    selected_results <- reactive({
      as.data.frame(data.table::rbindlist(
        list(
          data$df[selected_result_rows(), , drop = FALSE],
          displayed_stored_results()
        ),
        use.names = TRUE,
        fill = TRUE
      ))
    })
    result_display <- reactive({
      rows <- selected_results()
      display <- addDiscData_result_display(
        rows = rows,
        parameters = isolate(display_parameters()),
        result_types = display_result_types,
        result_conditions = result_conditions,
        sample_fractions = sample_fractions,
        result_value_types = result_value_types,
        reporting_bases = reporting_bases,
        chemistry_catalogues = chemistry_catalogues,
        matrix_states = matrix_states,
        laboratories = laboratories,
        protocols_methods = protocols_methods(),
        grade_types = grade_types,
        approval_types = approval_types
      )
      display$Origin <- ifelse(result_table_indices() < 0L, "Existing", "New")
      display$Origin[display[["Result type"]] %in% "aquacache"] <- "Calculated by AquaCache"
      display[["Analysis datetime (UTC)"]] <- format(
        rows$analysis_datetime,
        "%Y-%m-%d %H:%M:%OS",
        tz = "UTC",
        usetz = FALSE
      )
      display[["Lab report"]] <- rows$lab_report_no
      display[["Lab sample"]] <- rows$lab_sample_no
      display[c("Row", "Origin", setdiff(names(display), c("Row", "Origin")))]
    })

    output$data_table <- DT::renderDT(
      {
        display <- result_display()
        editable_columns <- match(
          names(addDiscData_result_edit_columns()),
          names(display)
        ) -
          1L
        disabled_columns <- setdiff(
          seq_len(ncol(display)) - 1L,
          editable_columns
        )
        source_parameter_rows <- which(
          !addDiscData_present(
            addDiscData_lookup_label(
              selected_results()$parameter_id,
              isolate(params()),
              "parameter_id",
              "param_name"
            )
          )
        ) -
          1L
        addDiscData_style_origin_columns(
          DT::datatable(
            display,
            class = "display nowrap",
            callback = addDiscData_scroll_preview_table(
              new_results_only = TRUE
            ),
            editable = list(
              target = "cell",
              disable = list(columns = disabled_columns)
            ),
            selection = list(
              mode = "multiple",
              selected = isolate(which(result_table_indices() %in% selected_result_indices()))
            ),
            rownames = FALSE,
            options = list(
              language = list(
                emptyTable = if (is.null(selected_sample_row())) {
                  "Select a sample above to review or enter results."
                } else {
                  "No results for this sample. Create a result below."
                }
              ),
              pageLength = 10,
              columnDefs = list(list(
                targets = match("Parameter", names(display)) - 1L,
                # The parameter header describes its destination. Unresolved
                # cells instead show their labelled source text in blue.
                createdCell = htmlwidgets::JS(sprintf(
                  "(function() {
                    const sourceRows = new Set(%s);
                    return function(cell, value, row, index) {
                      if (sourceRows.has(index)) {
                        cell.classList.remove('addDiscData-target-column');
                        cell.classList.add('addDiscData-source-column');
                      }
                    };
                  })()",
                  jsonlite::toJSON(as.integer(source_parameter_rows))
                ))
              ))
            )
          ),
          source_columns = c(
            "Source unit",
            "Source result",
            "Source result flag"
          ),
          target_columns = c(
            "Parameter",
            "Result value",
            "Result condition",
            "Condition value",
            "Target unit",
            "Sample fraction",
            "Result type",
            "Value type",
            "Reporting basis",
            "Chemical form / species scope",
            "Analytical target / material",
            "Endpoint determination",
            "Endpoint pH",
            "Additional analysis conditions (JSON)",
            "Matrix",
            "Laboratory",
            "Protocol",
            "Grade",
            "Approval",
            "Note"
          )
        ) |>
          DT::formatStyle(
            c("Note", "Additional analysis conditions (JSON)"),
            maxWidth = "24rem",
            overflow = "hidden",
            textOverflow = "ellipsis"
          )
      },
      server = FALSE
    )

    observeEvent(input$data_table_cell_edit, {
      req(length(selected_result_indices()) <= 1L)
      info <- input$data_table_cell_edit
      display <- result_display()
      display_column <- as.integer(info$col) + 1L
      if (display_column < 1L || display_column > ncol(display)) {
        return()
      }
      source_column <- unname(
        addDiscData_result_edit_columns()[names(display)[[display_column]]]
      )
      if (
        !length(source_column) ||
          is.na(source_column) ||
          !info$row %in% seq_along(result_table_indices())
      ) {
        return()
      }
      selected_row <- selected_sample_row()
      if (is.null(selected_row)) {
        return()
      }
      target_row <- result_table_indices()[[info$row]]
      if (target_row < 0L) {
        return()
      }
      value <- trimws(as.character(info$value))
      if (identical(source_column, "result_condition_id")) {
        if (!nzchar(value)) {
          new_value <- NA_integer_
        } else {
          hit <- which(
            tolower(result_conditions$result_condition) == tolower(value)
          )
          if (length(hit) != 1L) {
            showNotification(
              "Enter a result-condition name exactly as shown in the lookup table.",
              type = "error"
            )
            data$df <- data$df
            return()
          }
          new_value <- result_conditions$result_condition_id[[hit[[1]]]]
        }
      } else if (
        source_column %in% c("result", "result_condition_value", "endpoint_ph")
      ) {
        new_value <- if (nzchar(value)) {
          suppressWarnings(as.numeric(value))
        } else {
          NA_real_
        }
        if (nzchar(value) && (is.na(new_value) || !is.finite(new_value))) {
          showNotification(
            "Enter a numeric value or leave the cell blank.",
            type = "error"
          )
          data$df <- data$df
          return()
        }
      } else if (identical(source_column, "endpoint_mode")) {
        endpoint_choices <- c(
          "Fixed pH" = "fixed",
          "Inflection" = "inflection",
          "Gran" = "gran",
          "Other" = "other"
        )
        if (!nzchar(value)) {
          new_value <- NA_character_
        } else if (value %in% names(endpoint_choices)) {
          new_value <- unname(endpoint_choices[[value]])
        } else {
          showNotification(
            "Enter Fixed pH, Inflection, Gran, Other, or leave the endpoint determination blank.",
            type = "error"
          )
          return()
        }
      } else if (identical(source_column, "analysis_conditions")) {
        if (!nzchar(value)) {
          value <- "{}"
        }
        new_value <- tryCatch(
          AquaCache::normalizeAnalysisConditions(value),
          error = function(e) NULL
        )
        if (is.null(new_value)) {
          showNotification(
            "Enter additional analysis conditions as a JSON object, or {} when unspecified.",
            type = "error"
          )
          return()
        }
      } else if (
        source_column %in%
          c(
            "result_type_id",
            "sample_fraction_id",
            "result_value_type_id",
            "reporting_basis_id",
            "result_speciation_id",
            "result_target_id",
            "matrix_state_id",
            "protocol_method_id",
            "lab_id",
            "grade_type_id",
            "approval_type_id"
          )
      ) {
        lookup <- switch(
          source_column,
          result_type_id = result_types,
          sample_fraction_id = sample_fractions,
          result_value_type_id = result_value_types,
          reporting_basis_id = reporting_bases,
          result_speciation_id = chemistry_catalogues$result_speciations,
          result_target_id = chemistry_catalogues$result_targets,
          matrix_state_id = matrix_states,
          protocol_method_id = protocols_methods(),
          lab_id = laboratories,
          grade_type_id = grade_types,
          approval_type_id = approval_types
        )
        id_col <- switch(
          source_column,
          result_type_id = "result_type_id",
          sample_fraction_id = "sample_fraction_id",
          result_value_type_id = "result_value_type_id",
          reporting_basis_id = "reporting_basis_id",
          result_speciation_id = "result_speciation_id",
          result_target_id = "result_target_id",
          matrix_state_id = "matrix_state_id",
          protocol_method_id = "protocol_method_id",
          lab_id = "lab_id",
          grade_type_id = "grade_type_id",
          approval_type_id = "approval_type_id"
        )
        label_col <- switch(
          source_column,
          result_type_id = "result_type_id",
          sample_fraction_id = "sample_fraction",
          result_value_type_id = "result_value_type_id",
          reporting_basis_id = "reporting_basis",
          result_speciation_id = "result_speciation",
          result_target_id = "result_target",
          matrix_state_id = "matrix_state_name",
          protocol_method_id = "protocol_name",
          lab_id = "lab_name",
          grade_type_id = "grade_type_description",
          approval_type_id = "approval_type_description"
        )
        if (!nzchar(value)) {
          new_value <- NA_integer_
        } else {
          hit <- which(
            tolower(as.character(lookup[[label_col]])) == tolower(value)
          )
          if (length(hit) != 1L) {
            showNotification(
              "Enter a value exactly as shown in the database lookup.",
              type = "error"
            )
            return()
          }
          new_value <- as.integer(lookup[[id_col]][[hit[[1]]]])
        }
      } else {
        new_value <- value
      }
      if (
        identical(source_column, "sample_fraction_id") &&
          is.na(new_value) &&
          parameter_requirement(
            data$df$parameter_id[[target_row]],
            "sample_fraction"
          )
      ) {
        showNotification(
          "Sample fraction is required for this parameter.",
          type = "error"
        )
        return()
      }
      if (
        identical(source_column, "reporting_basis_id") &&
          is.na(new_value) &&
          parameter_requirement(
            data$df$parameter_id[[target_row]],
            "reporting_basis"
          )
      ) {
        showNotification(
          "Reporting basis is required for this parameter.",
          type = "error"
        )
        return()
      }
      data$df[[source_column]][[target_row]] <- new_value
    })

    validate_upload_samples <- function(df, sample_rows) {
      sample_at <- function(invalid) {
        paste("sample", addDiscData_preview_row_label(sample_rows[invalid]))
      }
      required <- c(
        datetime = "sample datetime",
        media_id = "media",
        collection_method_id = "collection method",
        sample_type_id = "sample type",
        owner = "owner"
      )
      for (nm in names(required)) {
        value <- df[[nm]]
        missing <- if (is.null(value)) {
          rep(TRUE, nrow(df))
        } else {
          !addDiscData_present(value)
        }
        if (any(missing)) {
          stop(
            "Missing ",
            required[[nm]],
            " in ",
            sample_at(missing),
            ".",
            call. = FALSE
          )
        }
      }
      type_index <- match(df$sample_type_id, sample_types$sample_type_id)
      if (anyNA(type_index)) {
        stop(
          "Unknown sample type in ",
          sample_at(is.na(type_index)),
          ".",
          call. = FALSE
        )
      }
      missing_location <- is.na(df$location_id)
      requires_location <- sample_types$requires_location[type_index]
      needs_location <- missing_location & requires_location
      if (any(needs_location)) {
        stop(
          "A location is required for ",
          sample_at(needs_location),
          ".",
          call. = FALSE
        )
      }
      is_blank_sample <- tolower(trimws(sample_types$sample_type[
        type_index
      ])) %in%
        c("qc-sample-field blank", "qc-sample-trip blank")
      located_blank <- is_blank_sample & !missing_location
      if (any(located_blank)) {
        stop(
          "Remove the location from ",
          sample_at(located_blank),
          " and assign a trip or QC group for the field or trip blank.",
          call. = FALSE
        )
      }
      has_sub_location <- missing_location & !is.na(df$sub_location_id)
      if (any(has_sub_location)) {
        stop(
          "A location is required for the sub-location in ",
          sample_at(has_sub_location),
          ".",
          call. = FALSE
        )
      }
      requires_group <- (missing_location |
        sample_types$requires_sample_group[type_index]) &
        is.na(df$existing_sample_id)
      needs_group <- requires_group & is.na(df$sample_group_id)
      if (any(needs_group)) {
        stop(
          "A sample group is required for ",
          sample_at(needs_group),
          ". For field or trip blanks, select or create a trip or QC group in Sample details.",
          call. = FALSE
        )
      }
      invalid_group <- !is.na(df$sample_group_id) &
        !(df$sample_group_id %in% sample_groups()$sample_group_id)
      if (any(invalid_group)) {
        stop(
          "Unknown sample group in ",
          sample_at(invalid_group),
          ".",
          call. = FALSE
        )
      }
      needs_source <- missing_location &
        (!addDiscData_present(df$source_code) |
          !addDiscData_present(df$source_sample_id))
      if (any(needs_source)) {
        stop(
          "An import source and source sample ID are required for ",
          sample_at(needs_source),
          ".",
          call. = FALSE
        )
      }
      invisible(TRUE)
    }

    validate_upload_results <- function(df, sample_rows, result_rows) {
      result_at <- function(invalid) {
        by_sample <- split(result_rows[invalid], sample_rows[invalid])
        labels <- vapply(
          names(by_sample),
          function(sample_row) {
            paste0(
              "sample row ",
              sample_row,
              " (result ",
              addDiscData_preview_row_label(by_sample[[sample_row]]),
              ")"
            )
          },
          character(1)
        )
        paste(labels, collapse = " and ")
      }
      rejected <- df$result_flag_action %in% "reject_row"
      if (any(rejected)) {
        stop(
          "A result flag blocks upload for ",
          result_at(rejected),
          ". Correct the source data or its result-flag mapping before upload.",
          call. = FALSE
        )
      }
      required <- c(
        parameter_id = "parameter",
        result_type_id = "result type",
        matrix_state_id = "matrix state"
      )
      for (nm in names(required)) {
        value <- df[[nm]]
        missing <- if (is.null(value)) {
          rep(TRUE, nrow(df))
        } else {
          !addDiscData_present(value)
        }
        if (any(missing)) {
          stop(
            "Missing ",
            required[[nm]],
            " in ",
            result_at(missing),
            ".",
            call. = FALSE
          )
        }
      }
      no_result <- is.na(df$result) & is.na(df$result_condition_id)
      if (any(no_result)) {
        stop(
          "Missing result value or result condition in ",
          result_at(no_result),
          ".",
          call. = FALSE
        )
      }
      messages <- AquaCache::validateResultChemistry(
        NULL,
        df,
        parameters = params(),
        error = FALSE,
        matrix_states = matrix_states
      )
      problems <- unique(messages[nzchar(messages)])
      if (length(problems)) {
        details <- vapply(
          problems,
          function(problem) {
            paste0("Check ", result_at(messages == problem), ". ", problem)
          },
          character(1)
        )
        stop(paste(details, collapse = "\n"), call. = FALSE)
      }
      invisible(TRUE)
    }

    upload_plan <- reactive(addDiscData_upload_plan(
      data$df,
      sample_key = if (isTRUE(input$upload_selected_sample_only)) {
        as.character(selected_sample_key())
      } else {
        NULL
      },
      removed_samples = data$removed_sample_keys,
      field_result_type_ids = field_result_type_ids
    ))
    pending_upload_review <- reactiveVal(NULL)
    upload_review_number <- reactiveVal(0L)

    output$upload_coverage <- renderUI({
      plan <- upload_plan()
      if (!plan$omitted_results) {
        return(NULL)
      }
      tags$div(
        class = "alert alert-warning",
        tags$strong(sprintf(
          "%s of %s results are ready for validation; %s will be omitted.",
          plan$included_results,
          plan$total_results,
          plan$omitted_results
        )),
        tags$p(sprintf(
          "%s have no parameter mapping; %s are excluded by result-flag mappings; %s belong to other samples.",
          plan$unmapped_results,
          plan$flag_skipped_results,
          plan$sample_excluded_results
        )),
        if (plan$preview_removed_results) {
          tags$p(sprintf(
            "Results removed from the preview (%s).",
            plan$preview_removed_results
          ))
        },
        tags$p(
          "Upload requires acknowledgement of these omissions. Included results must still pass validation."
        )
      )
    })

    output$upload_omissions <- DT::renderDT(
      {
        pending <- pending_upload_review()
        req(!is.null(pending))
        display <- pending$plan$omissions
        names(display) <- c(
          "Source",
          "Source parameter code",
          "Source parameter",
          "Source unit",
          "Reason",
          "Results omitted"
        )
        addDiscData_style_origin_columns(
          DT::datatable(
            display,
            rownames = FALSE,
            selection = "none",
            options = list(
              pageLength = 5,
              lengthChange = FALSE,
              scrollX = TRUE
            )
          ),
          source_columns = c(
            "Source",
            "Source parameter code",
            "Source parameter",
            "Source unit"
          ),
          target_columns = character()
        )
      },
      server = FALSE
    )

    prepare_upload_request <- function() {
      if (isTRUE(input$upload_selected_sample_only) && length(selected_sample_keys()) > 1L) {
        stop("Select just one sample or uncheck 'Upload only the selected sample'.", call. = FALSE)
      }
      plan <- upload_plan()
      df <- plan$df
      if (!nrow(df)) {
        stop(
          "No results are ready to upload. Check the selected sample, preview removals and mappings, or add a result.",
          call. = FALSE
        )
      }
      if (
        identical(input$entry_mode, "file") &&
          isTRUE(data$preview_is_stale)
      ) {
        stop(
          "The selected file or workbook format changed after this preview. Preview the file again before uploading.",
          call. = FALSE
        )
      }
      if (any(df$source_code != "YGwater-manual", na.rm = TRUE)) {
        snapshot <- addDiscData_mapping_snapshot(
          con,
          selected_profile(),
          options = list(
            negative_values_are_mdl = isTRUE(input$negative_values_are_mdl),
            negative_mdl_exclusions = data$negative_mdl_exclusions,
            workbook_timezone = input$workbook_timezone,
            location_project_id = location_project_id()
          )
        )
        if (!identical(snapshot, data$preview_mapping_snapshot)) {
          stop(
            "The parser settings or mappings changed after this preview. Parse the workbook again before uploading.",
            call. = FALSE
          )
        }
      }
      sample_rows <- match(df$sample_key, sample_location_rows()$sample_key)
      validate_upload_samples(df, sample_rows)
      has_groups <- any(!is.na(df$sample_group_id))
      if (has_groups && !isTRUE(check_groups$can_assign_group[[1]])) {
        stop(
          "You do not have permission to assign samples to groups.",
          call. = FALSE
        )
      }
      observer_state <- sample_observer_map()
      sample_keys <- unique(as.character(df$sample_key))
      has_observers <- any(vapply(
        sample_keys,
        function(key) length(observer_state[[key]]) > 0L,
        logical(1)
      ))
      if (
        has_observers &&
          !isTRUE(lookup_permissions$can_assign_observers[[1]])
      ) {
        stop(
          "Your database role cannot assign sample observers.",
          call. = FALSE
        )
      }
      # Preserve the row numbers shown in Results for selected sample, even if
      # the upload omits intervening results or includes just one sample.
      preview <- data$df
      visible <- addDiscData_preview_result_indices(
        preview,
        data$removed_sample_keys
      )
      numbers <- data.table::rowid(preview$sample_key[visible])
      result_rows <- numbers[match(plan$preview_indices, visible)]
      validate_upload_results(df, sample_rows, result_rows)
      sample_share_state <- sample_share_map()
      sample_keys <- unique(as.character(df$sample_key))
      sample_keys <- sample_keys[!is.na(sample_keys) & nzchar(sample_keys)]
      sample_share_with <- lapply(sample_keys, function(key) {
        addDiscData_share_selection(
          sample_share_state[[key]],
          sample_share_choices
        )
      })
      names(sample_share_with) <- sample_keys
      source_samples <- data$df[
        which(
          !is.na(data$df$source_code) & data$df$source_code != "YGwater-manual"
        ),
        ,
        drop = FALSE
      ]
      source_samples <- source_samples[
        !duplicated(source_samples$sample_key),
        ,
        drop = FALSE
      ]
      file <- if (is.null(input$file)) {
        NULL
      } else {
        list(
          name = input$file$name[[1]],
          datapath = input$file$datapath[[1]],
          size = input$file$size[[1]]
        )
      }
      attachments <- if (is.null(input$attach_docs)) {
        list()
      } else {
        lapply(seq_len(nrow(input$attach_docs)), function(i) {
          list(
            name = input$attach_docs$name[[i]],
            datapath = input$attach_docs$datapath[[i]]
          )
        })
      }
      profile <- if (any(df$source_code != "YGwater-manual", na.rm = TRUE)) {
        selected_profile()
      } else {
        NULL
      }
      request <- list(
        df = data.table::copy(df),
        stored_result_changes = Filter(
          function(change) {
            any(
              df$sample_key %in%
                change$sample_key &
                df$existing_sample_id %in% change$sample_id
            )
          },
          stored_result_changes()
        ),
        sample_preview_rows = sample_rows,
        result_preview_rows = result_rows,
        result_parameter_names = addDiscData_lookup_label(
          df$parameter_id,
          params(),
          "parameter_id",
          "param_name"
        ),
        config = session$userData$config,
        file = file,
        attachments = attachments,
        profile = profile,
        field_visit_id = addDiscData_int(input$field_visit_id),
        sample_qualifiers = sample_qualifier_map(),
        sample_observers = sample_observer_map(),
        sample_share_with = sample_share_with,
        locations = locations(),
        sub_locations = sub_locations,
        upload_coverage = list(
          source_result_rows = plan$total_results,
          omitted_result_rows = plan$omitted_results,
          unmapped_result_rows = plan$unmapped_results,
          flag_skipped_result_rows = plan$flag_skipped_results,
          sample_excluded_result_rows = plan$sample_excluded_results,
          preview_removed_result_rows = plan$preview_removed_results,
          selected_sample_key = if (isTRUE(input$upload_selected_sample_only)) {
            selected_sample_key()
          } else {
            NULL
          },
          source_samples = plan$total_samples,
          omitted_samples = length(setdiff(
            source_samples$sample_key,
            df$sample_key
          )),
          uploaded_samples = plan$included_samples,
          omitted_parameters = plan$omissions,
          omitted_sample_details = plan$omitted_samples
        ),
        partial_upload_acknowledged = FALSE,
        mapping_snapshot = if (is.null(profile)) {
          NULL
        } else {
          data$preview_mapping_snapshot
        }
      )
      list(request = request, plan = plan)
    }

    start_upload <- function(request) {
      tryCatch(upload_task$invoke(request), error = function(e) {
        showNotification(
          paste("Upload could not start:", conditionMessage(e)),
          type = "error"
        )
      })
    }

    output$upload_sample_candidates <- DT::renderDT(
      {
        pending <- req(pending_upload_review())
        candidates <- pending$candidates
        rows <- pending$request$df
        i <- match(candidates$sample_key, rows$sample_key)
        locations <- addDiscData_location_labels(pending$request$locations)
        DT::datatable(
          data.frame(
            Sample = rows$source_sample_id[i],
            Location = locations[match(
              rows$location_id[i],
              pending$request$locations$location_id
            )],
            "Incoming time (UTC)" = format(
              rows$datetime[i],
              "%Y-%m-%d %H:%M:%S",
              tz = "UTC"
            ),
            "AquaCache sample" = candidates$sample_id,
            "Stored time (UTC)" = format(
              candidates$datetime,
              "%Y-%m-%d %H:%M:%S",
              tz = "UTC"
            ),
            "Hours later" = round(candidates$hours_apart, 2),
            "Stored sample type" = candidates$sample_type,
            check.names = FALSE
          ),
          rownames = FALSE,
          selection = "none",
          options = list(pageLength = 5, scrollX = TRUE, order = list())
        )
      },
      server = FALSE
    )

    upload_result_choices <- function(pending) {
      groups <- split(
        pending$manual_conflicts,
        pending$manual_conflicts$conflict_group
      )
      df <- pending$request$df
      target_units <- addDiscData_target_unit(
        params(),
        df$parameter_id,
        df$matrix_state_id,
        matrix_states
      )
      describe <- function(
        value,
        condition,
        limit,
        unit,
        lab_sample,
        lab_report,
        grade,
        approval,
        note,
        analysis_datetime
      ) {
        reading <- if (!is.na(value)) paste(format(value, digits = 16), unit)
        qualifier <- if (!is.na(condition)) {
          label <- result_conditions$result_condition[
            match(condition, result_conditions$result_condition_id)
          ]
          if (is.na(limit)) {
            label
          } else {
            paste(label, format(limit, digits = 16), unit)
          }
        }
        paste(
          c(
            reading,
            qualifier,
            if (isTRUE(addDiscData_present(analysis_datetime))) {
              paste(
                "analysed",
                format(analysis_datetime, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
              )
            } else {
              "no analysis time"
            },
            if (addDiscData_present(lab_sample)) {
              paste("lab sample", lab_sample)
            },
            if (addDiscData_present(lab_report)) paste("report", lab_report),
            if (isTRUE(addDiscData_present(grade))) {
              grade_types$grade_type_description[
                match(grade, grade_types$grade_type_id)
              ]
            },
            if (isTRUE(addDiscData_present(approval))) {
              approval_types$approval_type_description[
                match(approval, approval_types$approval_type_id)
              ]
            },
            if (isTRUE(addDiscData_present(note))) paste("note", note)
          ),
          collapse = " / "
        )
      }
      lapply(groups, function(group) {
        i <- unique(group$upload_row)
        first <- i[[1L]]
        variant <- isTRUE(group$analysis_time_variant[1L])
        unit <- target_units[[first]]
        if (is.na(unit)) {
          unit <- ""
        }
        stored <- group[
          !is.na(group$stored_id) & !duplicated(group$stored_id),
          ,
          drop = FALSE
        ]
        stored_labels <- vapply(
          seq_len(nrow(stored)),
          function(k) {
            row <- stored[k, , drop = FALSE]
            paste(
              "AquaCache result",
              row$stored_id,
              "|",
              describe(
                row$stored_value,
                row$stored_condition,
                row$stored_limit,
                unit,
                row$stored_lab_sample,
                row$stored_lab_report,
                row$stored_grade,
                row$stored_approval,
                row$stored_note,
                row$stored_analysis_datetime
              )
            )
          },
          character(1)
        )
        incoming_labels <- stats::setNames(
          vapply(
            i,
            function(j) {
              paste(
                if (addDiscData_present(df$source_sample_id[[j]])) {
                  df$source_sample_id[[j]]
                },
                if (!is.na(df$source_row_number[[j]])) {
                  paste("workbook row", df$source_row_number[[j]])
                } else {
                  paste("preview row", pending$request$result_preview_rows[[j]])
                },
                "|",
                describe(
                  df$result[[j]],
                  df$result_condition_id[[j]],
                  df$result_condition_value[[j]],
                  unit,
                  df$lab_sample_no[[j]],
                  df$lab_report_no[[j]],
                  df$grade_type_id[[j]],
                  df$approval_type_id[[j]],
                  df$note[[j]],
                  df$analysis_datetime[[j]]
                )
              )
            },
            character(1)
          ),
          i
        )
        options <- addDiscData_result_conflict_options(group)
        labels <- vapply(
          seq_along(options$choice),
          function(k) {
            j <- options$upload_row[[k]]
            if (j == 0L) {
              if (variant) {
                return(
                  if (nrow(stored) == 1L) {
                    "Keep existing reading only"
                  } else {
                    "Keep existing readings only"
                  }
                )
              }
              return(paste("Keep", stored_labels[[1L]]))
            }
            incoming_label <- incoming_labels[[as.character(j)]]
            if (!variant) {
              return(paste("Keep incoming result", incoming_label))
            }
            replace_id <- options$stored_id[[k]]
            if (is.na(replace_id)) {
              prefix <- if (nrow(stored) == 1L) {
                "Keep both | Add incoming result"
              } else {
                "Keep stored readings | Add incoming result"
              }
              return(paste(prefix, incoming_label))
            }
            paste(
              "Replace AquaCache result",
              replace_id,
              "with",
              incoming_label
            )
          },
          character(1)
        )
        tagList(
          if (variant) tags$ul(lapply(stored_labels, tags$li)),
          radioButtons(
            ns(paste(
              "keep_result",
              pending$review_id,
              group$conflict_group[[1L]],
              sep = "_"
            )),
            sprintf(
              "%s on AquaCache sample %s",
              pending$request$result_parameter_names[[first]],
              df$existing_sample_id[[first]]
            ),
            choices = stats::setNames(options$choice, labels),
            selected = character(0)
          )
        )
      })
    }

    observeEvent(input$upload, {
      pending <- tryCatch(
        {
          review <- prepare_upload_request()
          upload_con <- session$userData$AquaCache
          review$candidates <- addDiscData_unlinked_sample_candidates(
            upload_con,
            review$request$df,
            review$request$field_visit_id
          )
          review$conflicts <- addDiscData_find_result_conflicts(
            upload_con,
            review$request$df,
            review$request$stored_result_changes
          )
          automatic <- which(review$conflicts$identical_duplicate %in% TRUE)
          review$manual_conflicts <- review$conflicts[
            setdiff(seq_len(nrow(review$conflicts)), automatic),
            ,
            drop = FALSE
          ]
          review
        },
        error = function(e) e
      )
      if (inherits(pending, "error")) {
        showNotification(
          paste("Upload could not start:", conditionMessage(pending)),
          type = "error"
        )
        return()
      }
      has_candidates <- nrow(pending$candidates) > 0L
      has_conflicts <- nrow(pending$manual_conflicts) > 0L
      changes <- pending$request$stored_result_changes
      if (
        !pending$plan$omitted_results &&
          !has_candidates &&
          !has_conflicts &&
          !length(changes)
      ) {
        if (nrow(pending$conflicts)) {
          pending$request$approved_result_conflicts <- pending$conflicts
        }
        start_upload(pending$request)
        return()
      }
      pending$review_id <- upload_review_number() + 1L
      upload_review_number(pending$review_id)
      pending_upload_review(pending)
      plan <- pending$plan
      showModal(modalDialog(
        title = "Review upload",
        size = "xl",
        easyClose = FALSE,
        if (has_candidates) {
          tagList(
            tags$h5("Possible existing samples"),
            tags$p(
              "These incoming samples have nearby AquaCache samples at the same mapped location within one day. Return to the preview to link any that represent the same collection."
            ),
            DT::DTOutput(ns("upload_sample_candidates")),
            checkboxInput(
              ns(paste0("acknowledge_distinct_samples_", pending$review_id)),
              "I reviewed these matches and confirm the incoming samples should be created separately.",
              FALSE
            )
          )
        },
        if (has_conflicts) {
          tagList(
            tags$h5("Resolve conflicting results"),
            tags$p(
              "Choose a result for each group. Field readings with different analysis times can be kept together. Choose Replace to use the incoming reading in place of an editable stored reading."
            ),
            upload_result_choices(pending)
          )
        },
        if (length(changes)) {
          tags$div(
            tags$h5("Changes to existing AquaCache results"),
            tags$ul(lapply(changes, function(change) {
              tags$li(sprintf(
                "%s result %s on sample %s",
                if (is.null(change$new_values)) "Remove" else "Edit",
                change$result_id,
                change$sample_id
              ))
            }))
          )
        },
        if (plan$omitted_results) {
          tagList(
            tags$h5("Results omitted by the preview"),
            tags$p(sprintf(
              "%s of %s results are included across %s of %s samples before any conflict choices.",
              plan$included_results,
              plan$total_results,
              plan$included_samples,
              plan$total_samples
            )),
            if (nrow(plan$omitted_samples)) {
              tags$details(
                tags$summary(sprintf(
                  "%s samples have no included results. Show sample names.",
                  nrow(plan$omitted_samples)
                )),
                tags$ul(lapply(
                  ifelse(
                    addDiscData_present(plan$omitted_samples$source_sample_id),
                    plan$omitted_samples$source_sample_id,
                    plan$omitted_samples$sample_key
                  ),
                  tags$li
                ))
              )
            },
            DT::DTOutput(ns("upload_omissions")),
            if (!is.null(pending$request$file)) {
              tags$p(
                "AquaCache will archive the original workbook, including omitted samples and results."
              )
            },
            checkboxInput(
              ns(paste0("acknowledge_partial_upload_", pending$review_id)),
              sprintf(
                "I confirm the upload will omit %s of %s results.",
                plan$omitted_results,
                plan$total_results
              ),
              FALSE
            )
          )
        },
        footer = tagList(
          actionButton(ns("cancel_upload_review"), "Back to preview"),
          actionButton(
            ns("confirm_upload_review"),
            "Confirm and upload",
            class = "btn-primary"
          )
        )
      ))
    })

    observeEvent(input$cancel_upload_review, {
      pending_upload_review(NULL)
      removeModal()
    })

    observeEvent(input$confirm_upload_review, {
      pending <- req(pending_upload_review())
      if (
        nrow(pending$candidates) &&
          !isTRUE(input[[paste0(
            "acknowledge_distinct_samples_",
            pending$review_id
          )]])
      ) {
        showNotification(
          "Confirm that the possible matches are distinct samples.",
          type = "error"
        )
        return()
      }
      if (
        pending$plan$omitted_results &&
          !isTRUE(input[[paste0(
            "acknowledge_partial_upload_",
            pending$review_id
          )]])
      ) {
        showNotification(
          "Acknowledge the omitted results before uploading.",
          type = "error"
        )
        return()
      }
      # Recheck the exact approved snapshot, including group/observer/sharing
      # assignments. A change while this dialog is open requires fresh consent.
      current <- tryCatch(prepare_upload_request(), error = function(e) e)
      if (
        inherits(current, "error") ||
          !identical(current, pending[c("request", "plan")])
      ) {
        pending_upload_review(NULL)
        removeModal()
        showNotification(
          if (inherits(current, "error")) {
            conditionMessage(current)
          } else {
            "The preview or upload settings changed. Review the upload again before confirming."
          },
          type = "error"
        )
        return()
      }
      request <- pending$request
      groups <- unique(pending$manual_conflicts$conflict_group)
      choices <- stats::setNames(
        vapply(
          groups,
          function(group) {
            addDiscData_first(
              input[[paste(
                "keep_result",
                pending$review_id,
                group,
                sep = "_"
              )]],
              NA_character_
            )
          },
          character(1)
        ),
        groups
      )
      valid <- tryCatch(
        addDiscData_resolve_result_conflicts(pending$conflicts, choices),
        error = function(e) e
      )
      if (inherits(valid, "error")) {
        showNotification(conditionMessage(valid), type = "error")
        return()
      }
      request$partial_upload_acknowledged <- pending$plan$omitted_results > 0L
      request$approved_sample_matches <- pending$candidates
      request$approved_result_conflicts <- pending$conflicts
      request$result_conflict_choices <- choices
      pending_upload_review(NULL)
      removeModal()
      start_upload(request)
    })

    observeEvent(upload_task$result(), {
      result <- upload_task$result()
      if (!isTRUE(result$ok)) {
        if (length(stored_result_changes())) {
          rm(list = ls(stored_result_cache), envir = stored_result_cache)
          stored_results_revision(stored_results_revision() + 1L)
        }
        showNotification(
          paste("Upload failed:", result$message),
          type = "error",
          duration = NULL
        )
        return()
      }

      names(result$summary) <- c(
        "Sample ID",
        "Source",
        "Source sample ID",
        "Sample date/time (UTC)",
        "AquaCache location",
        "AquaCache sub-location",
        "Sample action"
      )
      upload_report(result)
      data$df <- addDiscData_empty_table()
      data$preview_base <- addDiscData_empty_table()
      data$removed_sample_keys <- character()
      data$analyte_exclusions <- NULL
      data$raw_file_path <- NULL
      data$preview_profile_key <- NULL
      data$preview_is_stale <- FALSE
      sample_qualifier_map(list())
      sample_observer_map(list())
      sample_share_map(list())
      sample_link_originals(list())
      stored_result_changes(list())
      rm(list = ls(stored_result_cache), envir = stored_result_cache)
      selected_sample_keys(NULL)
      showModal(
        modalDialog(
          title = "Upload complete",
          size = "l",
          easyClose = TRUE,
          tags$p(
            sprintf(
              "Created %s new samples, used %s existing samples, and added %s results.",
              result$inserted_samples,
              result$reused_samples,
              result$inserted_results
            )
          ),
          if (result$replaced_results || result$kept_existing_results) {
            tags$p(sprintf(
              "Replaced %s stored results and kept %s stored results after conflict review.",
              result$replaced_results,
              result$kept_existing_results
            ))
          },
          if (
            isTRUE(result$edited_stored_results > 0L) ||
              isTRUE(result$removed_stored_results > 0L)
          ) {
            tags$p(sprintf(
              "Saved edits to %s existing results and removed %s existing results.",
              result$edited_stored_results,
              result$removed_stored_results
            ))
          },
          if (result$updated_samples > 0L) {
            tags$p(sprintf(
              "Updated metadata on %s existing samples.",
              result$updated_samples
            ))
          },
          if (result$identical_skipped_results > 0L) {
            tags$p(sprintf(
              "Skipped %s identical incoming results.",
              result$identical_skipped_results
            ))
          },
          fluidRow(
            column(
              6,
              downloadButton(ns("download_upload_summary_txt"), "Download .txt")
            ),
            column(
              6,
              downloadButton(
                ns("download_upload_summary_xlsx"),
                "Download .xlsx"
              )
            )
          ),
          DT::DTOutput(ns("upload_summary_table")),
          footer = modalButton("Close")
        )
      )
    })

    output$upload_summary_table <- DT::renderDT({
      addDiscData_style_origin_columns(
        DT::datatable(
          upload_summary(),
          rownames = FALSE,
          options = list(
            pageLength = 10,
            scrollX = TRUE,
            initComplete = htmlwidgets::JS(
              "function(settings, json) {",
              "$(this.api().table().header()).css({'font-size': '90%'});",
              "$(this.api().table().body()).css({'font-size': '80%'});",
              "}"
            )
          )
        ),
        source_columns = c("Source", "Source sample ID"),
        target_columns = c(
          "Sample ID",
          "Sample date/time (UTC)",
          "AquaCache location",
          "AquaCache sub-location"
        )
      )
    })

    output$download_upload_summary_txt <- downloadHandler(
      filename = function() {
        paste0("discrete-upload-summary-", Sys.Date(), ".txt")
      },
      content = function(file) {
        write.table(
          upload_summary(),
          file = file,
          sep = "\t",
          row.names = FALSE,
          quote = TRUE,
          na = ""
        )
      }
    )

    output$download_upload_summary_xlsx <- downloadHandler(
      filename = function() {
        paste0("discrete-upload-summary-", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        addDiscData_write_upload_workbook(
          session$userData$AquaCache,
          req(upload_report()),
          file
        )
      }
    )

    return(outputs)
  })
}
