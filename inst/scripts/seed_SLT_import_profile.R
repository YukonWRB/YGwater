# Source this script, then call seed_slt_import_profile(con) to review the
# plan on your chosen AquaCache connection. Pass apply = TRUE to install it.
# If the catalogue lacks a well-depth parameter, create it in Reference data
# or pass create_well_depth = TRUE to add "depth, well" in metres below casing.
seed_slt_import_profile <- function(
  con,
  apply = FALSE,
  source_code = "SLT",
  source_name = "Sample loading table",
  owner_organization = NULL,
  timezone = "America/Whitehorse",
  well_depth_parameter = "depth, well",
  create_well_depth = FALSE
) {
  profile_code <- "slt"
  adapter_file <- file.path(
    "inst",
    "apps",
    "aqualink",
    "modules",
    "admin",
    "discreteData",
    "preprocess",
    "slt.R"
  )
  if (!file.exists(adapter_file)) {
    adapter_file <- system.file(
      sub("^inst/", "", adapter_file),
      package = "YGwater"
    )
  }
  adapter <- source(
    adapter_file,
    local = new.env(parent = baseenv()),
    encoding = "UTF-8"
  )$value

  mappings <- data.frame(
    parameter_code = c(
      "Cond-F",
      "Cond-F-calculated",
      "Condy-F",
      "O-DO-F",
      "O-DO-F-sat",
      "O-DO-F-sat-calculated",
      "ORP-F",
      "pH-F",
      "Temp-F",
      "PurgeVol",
      "DTW_btoc",
      "Water_Column_Depth",
      "TOC_Height",
      "Well_Depth",
      "TDS",
      "Salinity"
    ),
    unit = c(
      "uS/cm",
      "uS/cm",
      "uS/cm",
      "mg/L",
      "%",
      "%",
      "mV",
      "pH units",
      "C",
      "L",
      "m",
      "m",
      "m",
      "m",
      "mg/L",
      "psu"
    ),
    parameter = c(
      "specific conductance",
      "specific conductance",
      "conductivity",
      "oxygen, dissolved",
      "dissolved oxygen saturation",
      "dissolved oxygen saturation",
      "oxidation reduction potential (ORP)",
      "pH",
      "temperature, water",
      "volume of water purged from well prior to sampling",
      "water level below top of casing",
      "depth, water column",
      "top of casing height above ground",
      well_depth_parameter,
      "total dissolved solids",
      "salinity"
    ),
    stringsAsFactors = FALSE
  )
  # AquaCache distinguishes metadata about the well from liquid measurements.
  mappings$matrix_state <- ifelse(
    mappings$parameter_code %in% c("DTW_btoc", "TOC_Height", "Well_Depth"),
    "not_applicable",
    "liquid"
  )
  mappings$result_type_id <- "field"
  mappings$result_value_type_id <- ifelse(
    endsWith(mappings$parameter_code, "-calculated"),
    "Calculated",
    "Actual"
  )
  catalogue <- DBI::dbGetQuery(
    con,
    "SELECT p.parameter_id, p.param_name, ul.unit_name AS liquid, un.unit_name AS not_applicable
       FROM public.parameters p
       LEFT JOIN public.units ul ON ul.unit_id = p.liquid_unit_id
       LEFT JOIN public.units un ON un.unit_id = p.not_applicable_unit_id"
  )
  normalize_unit <- function(unit) {
    # These are spelling variants or equivalent scales for the verified fields.
    unit <- tolower(gsub("[\u00B5\u03BC]", "u", trimws(unit)))
    unit[unit %in% c("\u00B0c", "deg c")] <- "c"
    unit[unit %in% c("ph units", "unitless")] <- "dimensionless"
    unit
  }
  targets <- match(tolower(mappings$parameter), tolower(catalogue$param_name))
  catalogue_unit <- ifelse(
    mappings$matrix_state == "liquid",
    catalogue$liquid[targets],
    catalogue$not_applicable[targets]
  )
  compatible <- !is.na(catalogue_unit) &
    normalize_unit(catalogue_unit) == normalize_unit(mappings$unit)
  well_depth <- mappings$parameter_code == "Well_Depth"
  needs_depth <- all(is.na(targets[well_depth]))
  if (
    create_well_depth &&
      needs_depth &&
      !identical(well_depth_parameter, "depth, well")
  ) {
    stop("Create a custom well-depth parameter in Reference data first.")
  }
  add_depth <- needs_depth && create_well_depth
  mappings$destination_unit <- catalogue_unit
  mappings$action <- ifelse(compatible, "map", "review catalogue")
  mappings$action[well_depth & add_depth] <- "create parameter and map"
  if (!isTRUE(apply)) {
    return(mappings)
  }
  if (
    any(!compatible & !well_depth) || (!needs_depth && !compatible[well_depth])
  ) {
    stop(
      "Review the missing parameters or incompatible units listed in the dry run before applying."
    )
  }

  DBI::dbWithTransaction(con, {
    # Assign the transaction ID before calling the AquaCache transactional writers.
    DBI::dbGetQuery(con, "SELECT pg_current_xact_id()")
    DBI::dbGetQuery(
      con,
      "SELECT pg_advisory_xact_lock(hashtextextended('seed_slt_import_profile', 0))"
    )
    if (add_depth) {
      DBI::dbExecute(
        con,
        "INSERT INTO public.parameters (param_name, description, sample_fraction,
           plot_default_y_orientation, not_applicable_unit_id)
         SELECT 'depth, well', 'Total depth of the well below top of casing.',
                FALSE, 'inverted', u.unit_id
           FROM public.units u WHERE unit_name = 'm'
           AND NOT EXISTS (
             SELECT 1 FROM public.parameters WHERE lower(param_name) = 'depth, well'
           )"
      )
    }
    defaults <- DBI::dbGetQuery(
      con,
      "SELECT
         (SELECT collection_method_id FROM discrete.collection_methods
           WHERE lower(collection_method) = 'unknown') AS collection_method_id,
         (SELECT sample_type_id FROM discrete.sample_types
           WHERE sample_type = 'sample-routine') AS sample_type_id,
         (SELECT result_type_id FROM discrete.result_types
           WHERE result_type = 'field') AS result_type_id,
         (SELECT matrix_state_id FROM public.matrix_states
           WHERE matrix_state_code = 'liquid') AS matrix_state_id,
         (SELECT result_value_type_id FROM discrete.result_value_types
           WHERE result_value_type = 'Actual') AS result_value_type_id"
    )
    if (anyNA(defaults)) {
      stop(
        "The destination is missing an SLT profile default. Review the reference catalogue first."
      )
    }
    if (!is.null(owner_organization)) {
      owner <- DBI::dbGetQuery(con,
        "SELECT organization_id FROM public.organizations WHERE lower(name) = lower($1)",
        params = list(owner_organization))
      if (nrow(owner) != 1L) {
        stop("The owner organization must match one AquaCache organization.")
      }
      defaults$owner <- owner$organization_id
    }
    current <- DBI::dbGetQuery(
      con,
      "SELECT p.validation_rules ->> 'preprocessor_id' AS adapter
         FROM discrete.import_profiles p JOIN discrete.import_sources s USING (import_source_id)
        WHERE s.source_code = $1 AND p.profile_code = $2",
      params = list(source_code, profile_code)
    )
    if (!nrow(current)) {
      AquaCache::upsertImportProfile(
        con,
        source_code,
        profile_code,
        adapter$label,
        source_name = source_name,
        file_type = "csv",
        timezone = timezone,
        column_map = adapter$column_map,
        defaults = as.list(defaults),
        validation_rules = list(
          parser_family = "long",
          preprocessor_id = adapter$id
        )
      )
    } else if (!identical(current$adapter[[1L]], adapter$id)) {
      stop("The existing SLT format for this source uses a different parser.")
    }
    # Keep both active and retired explicitly configured mappings.
    existing <- AquaCache::getImportParameterMappings(
      con,
      source_code,
      profile_code,
      active = NULL
    )
    keep <- compatible | (well_depth & add_depth)
    for (match_json in existing$source_match) {
      previous <- jsonlite::fromJSON(match_json)
      if (identical(sort(names(previous)), c("parameter_code", "unit"))) {
        keep <- keep &
          !(tolower(mappings$parameter_code) ==
            tolower(previous$parameter_code) &
            tolower(mappings$unit) == tolower(previous$unit))
      }
    }
    if (any(keep)) {
      AquaCache::upsertImportParameterMappings(
        con,
        source_code,
        mappings[keep, , drop = FALSE],
        match_columns = c("parameter_code", "unit"),
        source_name = source_name,
        profile_code = profile_code
      )
    }
  })
  if (needs_depth && !add_depth) {
    message(
      "Well_Depth needs a catalogue parameter and mapping in metres below top of casing."
    )
  }
  invisible(mappings)
}
