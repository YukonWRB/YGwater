# These cache functions fetch and store data in a global cache environment, allowing for efficient data retrieval across user sessions in a Shiny app or other R environments. The cache is automatically refreshed based on the specified TTL (time-to-live) value, ensuring that users always have access to up-to-date information without unnecessary database queries.

# Both modules filter visible results only after explicit chemistry filters.
result_origin_choices <- function(lang) {
  stats::setNames(
    c("prefer_aquacache", "prefer_reported", "both", "aquacache", "reported"),
    vapply(c("disc_origin_auto","disc_origin_reported","disc_origin_all",
             "disc_origin_only_auto","disc_origin_only_reported"), tr, character(1), lang)
  )
}

continuous_timeseries_has_measurements_sql <-
  # The timeseries trigger maintains these bounds. Referencing the query's ts
  # alias keeps empty series out without excluding composite/derived series.
  "ts.start_datetime IS NOT NULL AND ts.end_datetime IS NOT NULL"

# Normalize selectize inputs that expose an "all" sentinel. Selectize briefly
# reports both the sentinel and a concrete value while the user changes the
# selection, so downstream observers must not interpret "all" as a database ID.
data_filter_normalize_selection <- function(values, all_value = "all") {
  values <- as.character(values)
  if (!length(values)) {
    return(all_value)
  }
  if (!(all_value %in% values) || length(values) == 1L) {
    return(values)
  }
  if (identical(values[[length(values)]], all_value)) {
    all_value
  } else {
    setdiff(values, all_value)
  }
}

# Select every row unless the table is already fully selected. Deriving the
# action from DT's real selection avoids a private toggle drifting after a user
# manually changes the selected rows or after the table is re-rendered.
data_table_toggle_all_rows <- function(selected_rows, row_count) {
  row_count <- as.integer(row_count)
  if (is.na(row_count) || row_count <= 0L) {
    return(NULL)
  }
  selected_rows <- unique(suppressWarnings(as.integer(selected_rows)))
  selected_rows <- selected_rows[!is.na(selected_rows)]
  if (
    length(selected_rows) == row_count &&
      setequal(selected_rows, seq_len(row_count))
  ) {
    NULL
  } else {
    seq_len(row_count)
  }
}

# continuous plot and data modules ######
cont_data_cache_signature <- function(con) {
  # Cache identity follows each timeseries' latest UTC calendar date. It
  # intentionally ignores within-day changes. A per-timeseries hash is used
  # instead of MAX(end_datetime::date), which would miss a series advancing to
  # a new day below the database-wide maximum.
  DBI::dbGetQuery(
    con,
    "SELECT MD5(
       COALESCE(
         STRING_AGG(
           FORMAT(
             '%s:%s',
             timeseries_id,
             COALESCE((end_datetime AT TIME ZONE 'UTC')::date::text, '')
           ),
           ',' ORDER BY timeseries_id
         ),
         ''
       )
     ) AS cache_signature
     FROM continuous.timeseries
     WHERE start_datetime IS NOT NULL
       AND end_datetime IS NOT NULL;"
  )$cache_signature[[1]]
}

cont_data.plot_module_data <- function(con, env = .GlobalEnv) {
  info <- DBI::dbGetInfo(con)
  key <- paste(
    "cont_data.plot_module_data",
    info$host,
    info$port,
    info$dbname,
    info$user,
    sep = ":"
  )
  ttl <- 60 * 60 * 2
  get_cached(
    key = key,
    env = env,
    fetch_fun = function() {
      # Capture first so a data-day change during the fetch invalidates this
      # entry on the next cache check instead of being recorded as current.
      cache_signature <- cont_data_cache_signature(con)
      locs <- dbGetQueryDT(
        con,
        paste(
          "SELECT DISTINCT loc.location_id, loc.name, loc.name_fr",
          "FROM public.locations AS loc",
          "INNER JOIN continuous.timeseries ts ON loc.location_id = ts.location_id",
          "WHERE",
          continuous_timeseries_has_measurements_sql,
          "ORDER BY loc.name ASC"
        )
      )
      sub_locs <- dbGetQueryDT(
        con,
        paste(
          "SELECT sub_location_id, sub_location_name, sub_location_name_fr",
          "FROM public.sub_locations",
          "WHERE location_id IN (",
          "SELECT DISTINCT ts.location_id FROM continuous.timeseries ts",
          "WHERE",
          continuous_timeseries_has_measurements_sql,
          ") ORDER BY sub_location_name ASC;"
        )
      )
      params <- dbGetQueryDT(
        con,
        paste(
          "SELECT p.parameter_id, p.param_name, COALESCE(p.param_name_fr, p.param_name) AS param_name_fr,",
          ac_parameter_unit_select_sql(con, "p", "unit"),
          "FROM public.parameters p",
          "WHERE p.parameter_id IN (",
          "SELECT DISTINCT ts.parameter_id FROM continuous.timeseries ts",
          "WHERE",
          continuous_timeseries_has_measurements_sql,
          ")",
          "ORDER BY p.param_name ASC;"
        )
      )
      media <- dbGetQueryDT(
        con,
        paste(
          "SELECT m.media_id, m.media_type, m.media_type_fr",
          "FROM public.media_types m",
          "WHERE EXISTS (",
          "SELECT 1 FROM continuous.timeseries ts",
          "WHERE m.media_id = ts.media_id AND",
          continuous_timeseries_has_measurements_sql,
          ");"
        )
      )
      aggregation_types <- dbGetQueryDT(
        con,
        paste(
          "SELECT aggregation_type_id, aggregation_type, aggregation_type_fr",
          "FROM continuous.aggregation_types",
          "WHERE aggregation_type_id IN (",
          "SELECT DISTINCT ts.aggregation_type_id FROM continuous.timeseries ts",
          "WHERE",
          continuous_timeseries_has_measurements_sql,
          ");"
        )
      )
      parameter_relationships <- dbGetQueryDT(
        con,
        paste(
          "SELECT p.relationship_id, p.parameter_id, p.group_id, p.sub_group_id",
          "FROM public.parameter_relationships p",
          "WHERE EXISTS (",
          "SELECT 1 FROM continuous.timeseries ts",
          "WHERE p.parameter_id = ts.parameter_id AND",
          continuous_timeseries_has_measurements_sql,
          ");"
        )
      )
      range <- dbGetQueryDT(
        con,
        paste(
          "SELECT MIN(ts.start_datetime) AS min_datetime,",
          "MAX(ts.end_datetime) AS max_datetime",
          "FROM continuous.timeseries ts",
          "WHERE",
          continuous_timeseries_has_measurements_sql,
          ";"
        )
      )
      timeseries <- dbGetQueryDT(
        con,
        paste(
          "SELECT
             ts.timeseries_id,
             ts.location_id,
             ts.sub_location_id,
             loc.location_code AS loc_code,
             ts.media_id,
             ts.parameter_id,
             ts.sensor_priority,
             ts.aggregation_type_id,
             EXTRACT(EPOCH FROM ts.record_rate) AS record_rate,
             lz.z_meters AS z,
             ts.start_datetime,
             ts.end_datetime,
             ts.timeseries_type AS timeseries_type_code,
             tt.timeseries_type_name AS timeseries_type_name,
             tt.timeseries_type_name_fr AS timeseries_type_name_fr
           FROM continuous.timeseries ts
           LEFT JOIN public.locations_z lz ON ts.z_id = lz.z_id
           LEFT JOIN public.locations loc ON ts.location_id = loc.location_id
           LEFT JOIN continuous.timeseries_types tt
             ON ts.timeseries_type = tt.timeseries_type
           WHERE",
          continuous_timeseries_has_measurements_sql,
          ";"
        )
      )

      rates <- data.frame(
        seconds = unique(timeseries$record_rate)[order(unique(
          timeseries$record_rate
        ))]
      )
      rates$period <- as.character(lubridate::seconds_to_period(rates$seconds))
      z <- unique(timeseries$z[!is.na(timeseries$z)])

      locations_projects <- dbGetQueryDT(
        con,
        paste0(
          "SELECT project_id, location_id FROM public.locations_projects WHERE location_id IN (",
          paste(locs$location_id, collapse = ", "),
          ");"
        )
      )
      if (nrow(locations_projects) > 0) {
        projects <- dbGetQueryDT(
          con,
          paste0(
            "SELECT project_id, name, name_fr FROM public.projects WHERE project_id IN (",
            paste(locations_projects$project_id, collapse = ", "),
            ");"
          )
        )
      } else {
        locations_projects <- data.frame(
          location_id = numeric(),
          project_id = numeric()
        )
        projects <- data.frame(
          project_id = numeric(),
          name = character(),
          name_fr = character()
        )
      }

      locations_networks <- dbGetQueryDT(
        con,
        paste0(
          "SELECT network_id, location_id FROM public.locations_networks WHERE location_id IN (",
          paste(locs$location_id, collapse = ", "),
          ");"
        )
      )
      if (nrow(locations_networks) > 0) {
        networks <- dbGetQueryDT(
          con,
          paste0(
            "SELECT network_id, name, name_fr FROM public.networks WHERE network_id IN (",
            paste(locations_networks$network_id, collapse = ", "),
            ");"
          )
        )
      } else {
        networks <- data.frame()
      }

      if (any(!is.na(parameter_relationships$group_id))) {
        groups <- parameter_relationships$group_id[
          !is.na(parameter_relationships$group_id)
        ]
        param_groups <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT group_id, group_name, group_name_fr FROM public.parameter_groups WHERE group_id IN (",
            paste(groups, collapse = ", "),
            ");"
          )
        )
      } else {
        param_groups <- data.frame(
          group_id = numeric(),
          group_name = character(),
          group_name_fr = character(),
          description = character(),
          description_fr = character()
        )
      }
      if (any(!is.na(parameter_relationships$sub_group_id))) {
        sub_groups <- parameter_relationships$sub_group_id[
          !is.na(parameter_relationships$sub_group_id)
        ]
        param_sub_groups <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT sub_group_id, sub_group_name, sub_group_name_fr FROM public.parameter_sub_groups WHERE sub_group_id IN (",
            paste(sub_groups, collapse = ", "),
            ");"
          )
        )
      } else {
        param_sub_groups <- data.frame(
          sub_group_id = numeric(),
          sub_group_name = character(),
          sub_group_name_fr = character(),
          description = character(),
          description_fr = character()
        )
      }

      list(
        cache_signature = cache_signature,
        locs = locs,
        sub_locs = sub_locs,
        params = params,
        media = media,
        aggregation_types = aggregation_types,
        parameter_relationships = parameter_relationships,
        range = range,
        timeseries = timeseries,
        rates = rates,
        z = z,
        locations_projects = locations_projects,
        projects = projects,
        locations_networks = locations_networks,
        networks = networks,
        param_groups = param_groups,
        param_sub_groups = param_sub_groups
      )
    },
    check_fun = function() {
      if (!exists("app_cache", envir = env)) {
        return(FALSE)
      }
      cache_env <- get("app_cache", envir = env)
      if (!exists(key, envir = cache_env, inherits = FALSE)) {
        return(FALSE)
      }
      entry <- get(key, envir = cache_env, inherits = FALSE)
      if (
        as.numeric(
          difftime(Sys.time(), entry$timestamp, units = "secs")
        ) >
          ttl
      ) {
        return(FALSE)
      }
      identical(entry$value$cache_signature, cont_data_cache_signature(con))
    },
    ttl = ttl
  ) # Cache the data for 2 hours
} # End cont_data.plot_module_data


# discrete plot module ######
disc_plot_table_signature <- function(con, table, id_col) {
  max_id <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT MAX(",
      DBI::dbQuoteIdentifier(con, id_col),
      ")::text AS max_id",
      "FROM",
      DBI::dbQuoteIdentifier(con, table)
    )
  )

  stats <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT n_tup_ins::text, n_tup_upd::text, n_tup_del::text",
      "FROM pg_catalog.pg_stat_all_tables",
      "WHERE relid = to_regclass(",
      DBI::dbQuoteLiteral(con, table),
      ")"
    )
  )
  if (nrow(stats) == 0) {
    stats <- data.frame(
      n_tup_ins = "0",
      n_tup_upd = "0",
      n_tup_del = "0"
    )
  }

  data.frame(
    table_name = table,
    max_id = max_id$max_id[1],
    n_tup_ins = stats$n_tup_ins[1],
    n_tup_upd = stats$n_tup_upd[1],
    n_tup_del = stats$n_tup_del[1],
    stringsAsFactors = FALSE
  )
}


disc_plot_cache_signature <- function(con) {
  sig <- rbind(
    disc_plot_table_signature(con, "samples", "sample_id"),
    disc_plot_table_signature(con, "results", "result_id")
  )
  metadata <- DBI::dbGetQuery(
    con,
    "SELECT string_agg(name || ':' || rows || ':' || stamp, ';' ORDER BY name) AS signature FROM (
       SELECT 'parameters' AS name, count(*)::text AS rows,
         COALESCE(max(COALESCE(modified, created))::text, '') AS stamp FROM public.parameters
       UNION ALL SELECT 'reporting_bases', count(*)::text, COALESCE(max(COALESCE(modified, created))::text, '') FROM discrete.reporting_bases
       UNION ALL SELECT 'result_speciations', count(*)::text, COALESCE(max(COALESCE(modified, created))::text, '') FROM discrete.result_speciations
       UNION ALL SELECT 'result_targets', count(*)::text, COALESCE(max(COALESCE(modified, created))::text, '') FROM discrete.result_targets
     ) reference"
  )$signature[[1]]
  paste(
    c(apply(sig, 1, function(row) paste(row, collapse = "=")), metadata),
    collapse = ";"
  )
}


disc_plot_module_data <- function(con, env = .GlobalEnv) {
  info <- DBI::dbGetInfo(con)
  key <- paste(
    "disc_plot_module_data_chemistry",
    info$host,
    info$port,
    info$dbname,
    info$user,
    sep = ":"
  )
  get_cached(
    key = key,
    env = env,
    fetch_fun = function() {
      chemistry <- YGwater:::chemistry_metadata_catalogues(con)
      list(
        cache_signature = disc_plot_cache_signature(con),
        locs = DBI::dbGetQuery(
          con,
          "SELECT loc.location_id, loc.name, loc.name_fr
           FROM public.locations AS loc
           WHERE EXISTS (
             SELECT 1 FROM discrete.samples AS s WHERE s.location_id = loc.location_id
           )
           ORDER BY loc.name ASC"
        ),
        params = DBI::dbGetQuery(
          con,
          paste(
            "SELECT p.parameter_id, p.param_name,",
            ac_parameter_unit_select_sql(con, "p", "unit"),
            "FROM public.parameters p",
            "ORDER BY p.param_name ASC"
          )
        ),
        sub_locs = DBI::dbGetQuery(
          con,
          "SELECT sub_location_id, sub_location_name, sub_location_name_fr
           FROM public.sub_locations
           ORDER BY sub_location_name ASC;"
        ),
        media = DBI::dbGetQuery(
          con,
          "SELECT media_id, media_type, media_type_fr
           FROM public.media_types
           ORDER BY media_type ASC;"
        ),
        sample_types = DBI::dbGetQuery(
          con,
          "SELECT sample_type_id, sample_type,
                  COALESCE(sample_type_fr, sample_type) AS sample_type_fr
           FROM discrete.sample_types
           ORDER BY sample_type ASC;"
        ),
        collection_methods = DBI::dbGetQuery(
          con,
          "SELECT collection_method_id, collection_method
           FROM discrete.collection_methods
           ORDER BY collection_method ASC;"
        ),
        result_types = DBI::dbGetQuery(
          con,
          "SELECT result_type_id, result_type
           FROM discrete.result_types
           ORDER BY result_type ASC;"
        ),
        sample_fractions = DBI::dbGetQuery(
          con,
          "SELECT sample_fraction_id, sample_fraction
           FROM discrete.sample_fractions
           ORDER BY sample_fraction ASC;"
        ),
        result_value_types = DBI::dbGetQuery(
          con,
          "SELECT result_value_type_id, result_value_type
           FROM discrete.result_value_types
           ORDER BY result_value_type ASC;"
        ),
        reporting_bases = DBI::dbGetQuery(
          con,
          "SELECT *
           FROM discrete.reporting_bases
           ORDER BY reporting_basis ASC;"
        ),
        result_speciations = chemistry$result_speciations,
        result_targets = chemistry$result_targets
      )
    },
    check_fun = function() {
      if (!exists("app_cache", envir = env)) {
        return(FALSE)
      }
      cache_env <- get("app_cache", envir = env)
      if (!exists(key, envir = cache_env, inherits = FALSE)) {
        return(FALSE)
      }
      entry <- get(key, envir = cache_env, inherits = FALSE)
      identical(entry$value$cache_signature, disc_plot_cache_signature(con))
    },
    ttl = 60 * 60 * 2
  )
}


# discrete data module #####
disc_data_module_data <- function(con, env = .GlobalEnv) {
  info <- DBI::dbGetInfo(con)
  get_cached(
    key = paste(
      "disc_data_module_data",
      info$host,
      info$port,
      info$dbname,
      info$user,
      sep = ":"
    ),
    env = env,
    fetch_fun = function() {
      locs <- DBI::dbGetQuery(
        con,
        "SELECT DISTINCT loc.location_id, loc.name, loc.name_fr FROM public.locations AS loc INNER JOIN discrete.samples ON loc.location_id = samples.location_id ORDER BY loc.name ASC"
      )
      sub_locs <- DBI::dbGetQuery(
        con,
        "SELECT location_id, sub_location_id, sub_location_name, sub_location_name_fr FROM public.sub_locations WHERE location_id IN (SELECT DISTINCT location_id FROM discrete.samples) ORDER BY sub_location_name ASC;"
      )
      params <- DBI::dbGetQuery(
        con,
        paste(
          "SELECT p.parameter_id, p.param_name, COALESCE(p.param_name_fr, p.param_name) AS param_name_fr,",
          ac_parameter_unit_select_sql(con, "p", "unit"),
          "FROM public.parameters p",
          "WHERE p.parameter_id IN (SELECT DISTINCT parameter_id FROM discrete.results)",
          "ORDER BY p.param_name ASC;"
        )
      )
      media <- DBI::dbGetQuery(
        con,
        "SELECT m.media_id, m.media_type, m.media_type_fr FROM public.media_types as m WHERE EXISTS (SELECT 1 FROM discrete.samples AS s WHERE m.media_id = s.media_id);"
      )
      parameter_relationships <- DBI::dbGetQuery(
        con,
        "SELECT p.relationship_id, p.parameter_id, p.group_id, p.sub_group_id FROM public.parameter_relationships AS p WHERE EXISTS (SELECT 1 FROM discrete.results AS r WHERE p.parameter_id = r.parameter_id) ;"
      )
      range <- DBI::dbGetQuery(
        con,
        "SELECT MIN(datetime) AS min_date, MAX(datetime) AS max_date FROM discrete.samples;"
      )
      sample_types <- DBI::dbGetQuery(
        con,
        "SELECT st.sample_type_id, st.sample_type, COALESCE(st.sample_type_fr, st.sample_type) AS sample_type_fr FROM discrete.sample_types AS st WHERE EXISTS (SELECT 1 FROM discrete.samples AS s WHERE st.sample_type_id = s.sample_type_id);"
      )
      samples <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, location_id, sub_location_id, media_id, datetime, sample_type_id AS sample_type FROM discrete.samples;"
      )

      locations_projects <- DBI::dbGetQuery(
        con,
        "SELECT project_id, location_id FROM public.locations_projects lp
         WHERE EXISTS (SELECT 1 FROM discrete.samples s
                       WHERE s.location_id = lp.location_id);"
      )
      if (nrow(locations_projects) > 0) {
        projects <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT project_id, name, name_fr FROM public.projects WHERE project_id IN (",
            paste(locations_projects$project_id, collapse = ", "),
            ");"
          )
        )
      } else {
        locations_projects <- data.frame(
          location_id = numeric(),
          project_id = numeric()
        )
        projects <- data.frame(
          project_id = numeric(),
          name = character(),
          name_fr = character()
        )
      }

      locations_networks <- DBI::dbGetQuery(
        con,
        "SELECT network_id, location_id FROM public.locations_networks ln
         WHERE EXISTS (SELECT 1 FROM discrete.samples s
                       WHERE s.location_id = ln.location_id);"
      )
      if (nrow(locations_networks) > 0) {
        networks <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT network_id, name, name_fr FROM public.networks WHERE network_id IN (",
            paste(locations_networks$network_id, collapse = ", "),
            ");"
          )
        )
      } else {
        networks <- data.frame(
          network_id = integer(),
          name = character(),
          name_fr = character()
        )
      }

      if (any(!is.na(parameter_relationships$group_id))) {
        groups <- parameter_relationships$group_id[
          !is.na(parameter_relationships$group_id)
        ]
        param_groups <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT group_id, group_name, group_name_fr FROM public.parameter_groups WHERE group_id IN (",
            paste(groups, collapse = ", "),
            ");"
          )
        )
      } else {
        param_groups <- data.frame(
          group_id = numeric(),
          group_name = character(),
          group_name_fr = character(),
          description = character(),
          description_fr = character()
        )
      }
      if (any(!is.na(parameter_relationships$sub_group_id))) {
        sub_groups <- parameter_relationships$sub_group_id[
          !is.na(parameter_relationships$sub_group_id)
        ]
        param_sub_groups <- DBI::dbGetQuery(
          con,
          paste0(
            "SELECT sub_group_id, sub_group_name, sub_group_name_fr FROM public.parameter_sub_groups WHERE sub_group_id IN (",
            paste(sub_groups, collapse = ", "),
            ");"
          )
        )
      } else {
        param_sub_groups <- data.frame(
          sub_group_id = numeric(),
          sub_group_name = character(),
          sub_group_name_fr = character(),
          description = character(),
          description_fr = character()
        )
      }

      list(
        locs = locs,
        sub_locs = sub_locs,
        params = params,
        media = media,
        parameter_relationships = parameter_relationships,
        range = range,
        sample_types = sample_types,
        samples = samples,
        locations_projects = locations_projects,
        projects = projects,
        locations_networks = locations_networks,
        networks = networks,
        param_groups = param_groups,
        param_sub_groups = param_sub_groups
      )
    },
    ttl = 60 * 60 * 2
  ) # Cache the data for 2 hours
}


# parameter map module #########
map_params_module_data <- function(con, env = .GlobalEnv) {
  # Public caches can be shared by apps aimed at different databases/users.
  # Never reuse one instance's location/parameter IDs in another instance.
  info <- DBI::dbGetInfo(con)
  get_cached(
    key = paste(
      "map_params_module_data",
      info$host,
      info$port,
      info$dbname,
      info$user,
      sep = ":"
    ),
    env = env,
    fetch_fun = function() {
      list(
        locations = dbGetQueryDT(
          con,
          "SELECT location_code AS location, name, name_fr, latitude, longitude, location_id FROM public.locations"
        ),
        timeseries = dbGetQueryDT(
          con,
          paste(
            "SELECT ts.timeseries_id,",
            "ts.location_id,",
            "p.param_name,",
            "p.param_name_fr,",
            ac_parameter_unit_select_sql(
              con,
              "p",
              "units",
              matrix_state_alias = "ts",
              media_alias = "ts"
            ),
            ", ms.matrix_state_name AS matrix_state,",
            "m.media_type,",
            "ts.media_id,",
            "ts.parameter_id,",
            "ts.aggregation_type_id,",
            "ts.start_datetime,",
            "ts.end_datetime,",
            "lz.z_meters AS z",
            "FROM continuous.timeseries AS ts",
            "LEFT JOIN public.parameters AS p ON ts.parameter_id = p.parameter_id",
            "LEFT JOIN public.matrix_states AS ms",
            "ON ts.matrix_state_id = ms.matrix_state_id",
            "LEFT JOIN public.media_types AS m ON ts.media_id = m.media_id",
            "LEFT JOIN public.locations_z lz ON ts.z_id = lz.z_id",
            "WHERE",
            continuous_timeseries_has_measurements_sql
          )
        ),
        parameters = dbGetQueryDT(
          con,
          paste(
            "SELECT DISTINCT p.parameter_id, p.param_name, COALESCE(p.param_name_fr, p.param_name) AS param_name_fr,",
            ac_parameter_unit_select_sql(con, "p", "unit_default"),
            "FROM public.parameters AS p",
            "RIGHT JOIN continuous.timeseries AS ts ON p.parameter_id = ts.parameter_id",
            "WHERE",
            continuous_timeseries_has_measurements_sql,
            ";"
          )
        )
      )
    },
    ttl = 60 * 60 * 2
  ) # Cache for 2 hours
}


# locations map module #########
map_location_cache_signature <- function(con) {
  # Check the rows visible to this connection, including deletions and changes
  # in sharing. The map uses UTC dates, so times within a day are immaterial.
  # Hash only result keys and classifications. Measurement values aren't used.
  DBI::dbGetQuery(
    con,
    paste(
      "SELECT (
         SELECT md5(COALESCE(string_agg(entry, chr(10) ORDER BY entry COLLATE \"C\"), ''))
         FROM (
           SELECT jsonb_build_array('locations', location_id, location_code, name,
                    name_fr, latitude, longitude, location_type)::text AS entry
           FROM public.locations
           UNION ALL SELECT jsonb_build_array('location_types', type_id, type, type_fr)::text
           FROM public.location_types
           UNION ALL SELECT jsonb_build_array('timeseries', timeseries_id, location_id,
                    parameter_id, media_id, (start_datetime AT TIME ZONE 'UTC')::date,
                    (end_datetime AT TIME ZONE 'UTC')::date)::text
           FROM continuous.timeseries AS ts
           WHERE",
      continuous_timeseries_has_measurements_sql,
      "    UNION ALL SELECT jsonb_build_array('samples', sample_id, location_id, media_id,
                     (datetime AT TIME ZONE 'UTC')::date)::text
           FROM discrete.samples
           UNION ALL SELECT jsonb_build_array('projects', project_id, name, name_fr)::text
           FROM public.projects
           UNION ALL SELECT jsonb_build_array('networks', network_id, name, name_fr)::text
           FROM public.networks
           UNION ALL SELECT jsonb_build_array('locations_projects', location_id, project_id)::text
           FROM public.locations_projects
           UNION ALL SELECT jsonb_build_array('locations_networks', location_id, network_id)::text
           FROM public.locations_networks
           UNION ALL SELECT jsonb_build_array('media_types', media_id, media_type, media_type_fr)::text
           FROM public.media_types
           UNION ALL SELECT jsonb_build_array('parameters', parameter_id, param_name, param_name_fr)::text
           FROM public.parameters
           UNION ALL SELECT jsonb_build_array('parameter_relationships', parameter_id, group_id, sub_group_id)::text
           FROM public.parameter_relationships
           UNION ALL SELECT jsonb_build_array('parameter_groups', group_id, group_name, group_name_fr)::text
           FROM public.parameter_groups
         ) AS map_rows
       ) AS metadata,
       count(*)::text AS result_count,
       bit_xor(hash_record_extended(ROW(result_id, sample_id, parameter_id, matrix_state_id), 0))::text AS results,
       bit_xor(hash_record_extended(ROW(result_id, sample_id, parameter_id, matrix_state_id), 1))::text AS results_second_hash
       FROM discrete.results"
    )
  )
}

map_location_module_data <- function(con, env = .GlobalEnv) {
  info <- DBI::dbGetInfo(con)
  key <- paste(
    "map_location_module_data",
    info$host,
    info$port,
    info$dbname,
    info$user,
    sep = ":"
  )
  ttl <- 7 * 24 * 60 * 60
  get_cached(
    key = key,
    env = env,
    fetch_fun = function() DBI::dbWithTransaction(con, {
      # Store the signature and its data from the same committed snapshot.
      DBI::dbExecute(con, "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
      list(
        cache_signature = map_location_cache_signature(con),
        popup_cache = new.env(parent = emptyenv()),
        locations = dbGetQueryDT(
          con,
          "SELECT
             l.location_code AS location,
             l.name,
             l.name_fr,
             l.latitude,
             l.longitude,
             l.location_id,
             lt.type,
             lt.type_fr
           FROM public.locations l
           JOIN public.location_types lt ON l.location_type = lt.type_id
           WHERE EXISTS (
             SELECT 1
             FROM continuous.timeseries ts
             WHERE ts.location_id = l.location_id
               AND ts.start_datetime IS NOT NULL
               AND ts.end_datetime IS NOT NULL
           ) OR EXISTS (
             SELECT 1
             FROM discrete.samples s
             WHERE s.location_id = l.location_id
           );"
        ),
        timeseries = dbGetQueryDT(
          con,
          # Keep separate date ranges per matrix state for the year filter and
          # popup. Join parameter names after grouping the discrete results.
          paste(
            "SELECT ts.location_id, ts.parameter_id, ts.media_id,
                    'continuous' AS data_type,
                    (ts.start_datetime AT TIME ZONE 'UTC')::date AS start_date,
                    (ts.end_datetime AT TIME ZONE 'UTC')::date AS end_date,
                    p.param_name, p.param_name_fr
             FROM continuous.timeseries AS ts
             LEFT JOIN public.parameters AS p ON p.parameter_id = ts.parameter_id
             WHERE",
            continuous_timeseries_has_measurements_sql,
            "UNION ALL
             SELECT coverage.location_id, coverage.parameter_id, coverage.media_id,
                    'discrete' AS data_type, coverage.start_date, coverage.end_date,
                    p.param_name, p.param_name_fr
             FROM (
               SELECT s.location_id, r.parameter_id, s.media_id,
                      (MIN(s.datetime) AT TIME ZONE 'UTC')::date AS start_date,
                      (MAX(s.datetime) AT TIME ZONE 'UTC')::date AS end_date
               FROM discrete.results AS r
               JOIN discrete.samples AS s ON s.sample_id = r.sample_id
               GROUP BY s.location_id, r.parameter_id, s.media_id, r.matrix_state_id
             ) AS coverage
             LEFT JOIN public.parameters AS p ON p.parameter_id = coverage.parameter_id"
          )
        ),
        projects = dbGetQueryDT(
          con,
          "SELECT p.project_id, p.name, p.name_fr FROM public.projects AS p WHERE EXISTS (SELECT 1 FROM public.locations_projects lp WHERE lp.project_id = p.project_id);"
        ),
        networks = dbGetQueryDT(
          con,
          "SELECT n.network_id, n.name, n.name_fr FROM public.networks AS n WHERE EXISTS (SELECT 1 FROM public.locations_networks ln WHERE ln.network_id = n.network_id);"
        ),
        locations_projects = dbGetQueryDT(
          con,
          "SELECT project_id, location_id FROM public.locations_projects;"
        ),
        locations_networks = dbGetQueryDT(
          con,
          "SELECT network_id, location_id FROM public.locations_networks;"
        ),
        media_types = dbGetQueryDT(
          con,
          paste(
            "SELECT mt.media_id, mt.media_type, mt.media_type_fr",
            "FROM public.media_types mt WHERE mt.media_id IN (",
            "SELECT DISTINCT ts.media_id FROM continuous.timeseries ts",
            "WHERE",
            continuous_timeseries_has_measurements_sql,
            "UNION",
            "SELECT DISTINCT media_id FROM discrete.samples)"
          )
        ),
        parameters = dbGetQueryDT(
          con,
          paste(
            "SELECT DISTINCT p.parameter_id, p.param_name, p.param_name_fr,
                    pr.group_id, pr.sub_group_id",
            "FROM public.parameters AS p",
            "LEFT JOIN public.parameter_relationships AS pr ON p.parameter_id = pr.parameter_id",
            "WHERE p.parameter_id IN (",
            "SELECT DISTINCT ts.parameter_id FROM continuous.timeseries ts",
            "WHERE",
            continuous_timeseries_has_measurements_sql,
            "UNION",
            "SELECT DISTINCT parameter_id FROM discrete.results)"
          )
        ),
        parameter_groups = dbGetQueryDT(
          con,
          paste(
            "SELECT DISTINCT pg.group_id, pg.group_name, pg.group_name_fr",
            "FROM public.parameter_groups AS pg",
            "LEFT JOIN public.parameter_relationships AS pr ON pg.group_id = pr.group_id",
            "WHERE pr.parameter_id IN (",
            "SELECT DISTINCT ts.parameter_id FROM continuous.timeseries ts",
            "WHERE",
            continuous_timeseries_has_measurements_sql,
            "UNION",
            "SELECT DISTINCT parameter_id FROM discrete.results)"
          )
        )
      )
    }),
    check_fun = function() {
      cache_env <- get("app_cache", envir = env)
      entry <- get(key, envir = cache_env, inherits = FALSE)
      !is.null(entry$value$cache_signature) &&
        difftime(Sys.time(), entry$timestamp, units = "secs") <= ttl &&
        identical(entry$value$cache_signature, map_location_cache_signature(con))
    },
    ttl = ttl
  )
}


# water well registry module #########
wwr_map_queries <- c(
  purposes = "SELECT p.borehole_well_purpose_id, p.purpose_name, p.purpose_name_fr
    FROM boreholes.borehole_well_purposes AS p
    WHERE p.borehole_well_purpose_id IN (
      SELECT well_purpose_id FROM boreholes.wells WHERE well_purpose_id IS NOT NULL
      UNION
      SELECT borehole_purpose_id FROM boreholes.boreholes WHERE borehole_purpose_id IS NOT NULL
    )",
  boreholes_docs = "SELECT borehole_id, document_id FROM boreholes.boreholes_documents",
  documents = "SELECT d.document_id, d.name, d.format
    FROM files.documents AS d
    WHERE EXISTS (
      SELECT 1 FROM boreholes.boreholes_documents AS bd WHERE bd.document_id = d.document_id
    )",
  # Keep every visible borehole with one row per associated visible well.
  wells = "SELECT
      w.well_id, w.well_name, w.casing_diameter_mm, w.stick_up_height_m,
      w.seal_diameter_mm, w.seal_depth_from_m, w.seal_depth_to_m,
      seal_material.material_name AS seal_material,
      w.screen_top_depth_m, w.screen_bottom_depth_m,
      screen_material.material_name AS screen_material, screen_type.type_name AS screen_type,
      w.static_water_level_m, w.estimated_yield_lps, w.well_purpose_id,
      b.latitude, b.longitude, b.completion_date, b.borehole_name, b.depth_m,
      b.bedrock_reached, b.depth_to_bedrock_m, b.borehole_purpose_id, b.borehole_id
    FROM boreholes.boreholes AS b
    LEFT JOIN boreholes.wells AS w ON b.borehole_id = w.borehole_id
    LEFT JOIN boreholes.seal_materials AS seal_material
      ON w.seal_material_id = seal_material.seal_material_id
    LEFT JOIN boreholes.screen_materials AS screen_material
      ON w.screen_material_id = screen_material.screen_material_id
    LEFT JOIN boreholes.screen_types AS screen_type
      ON w.screen_type_id = screen_type.screen_type_id"
)

wwr_cache_signature <- function(con) {
  # Hash the map's actual projections under the viewer's database permissions.
  # Reusing the queries keeps edits, deletions, and changed visibility in scope.
  signature_columns <- sprintf(
    "(SELECT md5(COALESCE(string_agg(payload, chr(10) ORDER BY payload COLLATE \"C\"), ''))
      FROM (SELECT row_to_json(item)::text AS payload FROM (%s) AS item) AS rows) AS %s",
    wwr_map_queries,
    names(wwr_map_queries)
  )
  DBI::dbGetQuery(con, paste("SELECT", paste(signature_columns, collapse = ",\n")))
}

wwr_module_data <- function(con, env = .GlobalEnv) {
  info <- DBI::dbGetInfo(con)
  key <- paste("wwr_module_data", info$host, info$port, info$dbname, info$user, sep = ":")
  ttl <- 7 * 24 * 60 * 60
  get_cached(
    key = key,
    env = env,
    fetch_fun = function() DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
      res <- lapply(wwr_map_queries, function(query) dbGetQueryDT(con, query))
      res$cache_signature <- wwr_cache_signature(con)
      res$wells[, completion_year := lubridate::year(completion_date)]
      res$wells[,
        `:=`(
          has_well = !is.na(well_id),
          registry_id = data.table::fifelse(
            is.na(well_id),
            paste0("borehole_", borehole_id),
            paste0("well_", well_id)
          )
        )
      ]
      res
    }),
    check_fun = function() {
      cache_env <- get("app_cache", envir = env)
      entry <- get(key, envir = cache_env, inherits = FALSE)
      !is.null(entry$value$cache_signature) &&
        difftime(Sys.time(), entry$timestamp, units = "secs") <= ttl &&
        identical(entry$value$cache_signature, wwr_cache_signature(con))
    },
    ttl = ttl
  )
}
