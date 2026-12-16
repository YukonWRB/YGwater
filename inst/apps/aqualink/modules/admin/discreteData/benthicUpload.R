addBenthicData_taxon_key <- function(rows) {
  paste(rows$taxon_name, rows$taxon_rank, rows$itis_tsn, sep = "\r")
}

# Only suggest a genus explicitly named by a group or complex. A lab code
# (even one starting with digits) is never evidence for a TSN.
addBenthicData_group_genus <- function(name) {
  genus <- sub("[[:space:]].*$", "", trimws(name))
  group <- grepl("\\b(group|complex)\\b", name, ignore.case = TRUE)
  genus[!group | grepl("/", name, fixed = TRUE) | !grepl("^[A-Z][a-z]+$", genus)] <- NA_character_
  genus
}

addBenthicData_review_taxa <- function(con, rows) {
  taxa <- unique(rows[c("taxon_name", "taxon_rank", "itis_tsn")])
  if (!nrow(taxa)) {
    return(list(taxa = taxa, candidates = data.frame(), choices = character()))
  }
  # Include genus lookups in the same reference query. Map the extra
  # results back to their source rows only after resolving exact matches.
  genus <- addBenthicData_group_genus(taxa$taxon_name)
  groups <- which(!is.na(genus))
  query <- taxa
  if (length(groups)) {
    query <- rbind(taxa, data.frame(taxon_name = genus[groups],
      taxon_rank = "genus", itis_tsn = NA_integer_))
  }
  candidates <- AquaCache::previewACBenthicTaxa(con, query)
  status <- candidates$status[match(seq_len(nrow(taxa)), candidates$input_row)]
  candidates <- candidates[!is.na(candidates$itis_tsn), ]
  candidates$choice <- ifelse(
    is.na(candidates$taxon_id), paste0("tsn:", candidates$itis_tsn),
    paste0("local:", candidates$taxon_id)
  )
  choices <- rep(NA_character_, nrow(taxa))
  broader <- candidates$input_row > nrow(taxa)
  suggestions <- candidates[broader, , drop = FALSE]
  candidates <- candidates[!broader, , drop = FALSE]
  # Honor name-only local identifications, including controlled informal ranks.
  local <- DBI::dbGetQuery(
    con,
    "SELECT t.taxon_id, t.taxon_name, r.taxon_rank, parent.taxon_name AS parent_name
     FROM discrete.benthic_taxa t
     JOIN discrete.benthic_taxon_ranks r USING (taxon_rank_id)
     LEFT JOIN discrete.benthic_taxa parent ON parent.taxon_id = t.parent_taxon_id
     WHERE t.itis_tsn IS NULL AND lower(t.taxon_name) IN
       (SELECT jsonb_array_elements_text($1::jsonb))",
    params = list(jsonlite::toJSON(tolower(taxa$taxon_name[is.na(taxa$itis_tsn)])))
  )
  if (nrow(local)) {
    by_name <- split(seq_len(nrow(local)), tolower(local$taxon_name))
    for (i in which(is.na(taxa$itis_tsn))) {
      hits <- by_name[[tolower(taxa$taxon_name[i])]]
      if (!is.na(taxa$taxon_rank[i])) {
        hits <- hits[local$taxon_rank[hits] == taxa$taxon_rank[i]]
      }
      if (!length(hits)) next
      matches <- local[hits, ]
      candidates <- rbind(candidates, data.frame(
        input_row = i, submitted_itis_tsn = NA_integer_, itis_tsn = NA_integer_,
        taxon_name = matches$taxon_name, taxon_rank = matches$taxon_rank,
        parent_name = matches$parent_name, status = "local", taxon_id = matches$taxon_id,
        choice = paste0("local:", matches$taxon_id)
      ))
    }
  }
  counts <- table(candidates$input_row)
  single <- candidates[candidates$input_row %in% as.integer(names(counts)[counts == 1L]), ]
  choices[single$input_row] <- single$choice
  if (nrow(suggestions)) {
    suggestions$input_row <- groups[suggestions$input_row - nrow(taxa)]
    suggestions$status <- "broader_genus"
    valid <- suggestions$taxon_rank == "genus" &
      tolower(suggestions$taxon_name) == tolower(genus[suggestions$input_row])
    candidates <- rbind(candidates, suggestions[which(valid), , drop = FALSE])
  }
  list(taxa = taxa, candidates = candidates, choices = choices, status = status)
}

# Resolve exact names and TSNs through the same indexed ITIS reference used
# for preview. A lookup is evidence only until a reviewer selects a match.
addBenthicData_lookup <- function(con, term, taxon, key) {
  term <- trimws(term)
  if (!nzchar(term)) stop("Enter a scientific name or numeric TSN.", call. = FALSE)
  if (grepl("^[0-9]", term)) {
    tsn <- suppressWarnings(as.integer(term))
    if (!grepl("^[0-9]+$", term) || is.na(tsn) || tsn < 1L) {
      stop("Use a positive numeric TSN. Keep suffixes on laboratory codes.", call. = FALSE)
    }
    query <- data.frame(itis_tsn = tsn)
  } else {
    query <- data.frame(taxon_name = term)
  }
  hits <- AquaCache::previewACBenthicTaxa(con, query)
  hits <- hits[!is.na(hits$itis_tsn), , drop = FALSE]
  if (!nrow(hits)) return(hits)
  hits$input_row <- key
  hits$choice <- ifelse(is.na(hits$taxon_id), paste0("tsn:", hits$itis_tsn),
    paste0("local:", hits$taxon_id))
  # A species found by dropping "group" is not a species determination.
  hits$eligible <- is.na(taxon$taxon_rank) | hits$taxon_rank == taxon$taxon_rank
  if (grepl("\\b(group|complex)\\b|/", taxon$taxon_name, ignore.case = TRUE)) {
    genus <- addBenthicData_group_genus(taxon$taxon_name)
    broader <- !is.na(genus) & hits$taxon_rank == "genus" &
      tolower(hits$taxon_name) == tolower(genus)
    hits$status[broader] <- "broader_genus"
    hits$eligible <- broader | (hits$eligible & tolower(hits$taxon_name) == tolower(taxon$taxon_name))
  }
  hits
}

# The first document is the only parser input. Keep the rest as evidence
# for the same set of samples, never as additional observations.
addBenthicData_documents <- function(file, supporting = NULL) {
  docs <- data.frame(name = file$name, datapath = file$datapath, stringsAsFactors = FALSE)
  if (nrow(docs) != 1L) stop("Choose one standard workbook.", call. = FALSE)
  if (NROW(supporting)) {
    docs <- rbind(docs, supporting[c("name", "datapath")])
  }
  if (anyNA(docs) || any(!nzchar(trimws(docs$name))) ||
      any(!tolower(tools::file_ext(docs$name)) %in% c("xlsx", "pdf", "docx", "csv", "txt", "xls", "doc"))) {
    stop("Choose PDF, Word, Excel, CSV or text documents.", call. = FALSE)
  }
  size <- file.size(docs$datapath)
  if (anyNA(size) || any(size == 0)) stop("Remove empty files or reselect missing documents.", call. = FALSE)
  docs$md5 <- unname(tools::md5sum(docs$datapath))
  if (anyNA(docs$md5)) stop("Cannot read all selected documents.", call. = FALSE)
  if (anyDuplicated(docs$md5) || anyDuplicated(tolower(docs$name))) {
    stop("Select each file once and use distinct filenames, including the standard workbook.", call. = FALSE)
  }
  docs
}

addBenthicData_workbook_document <- function(con, file, primary = TRUE) {
  bytes <- readBin(file$datapath, "raw", file.info(file$datapath)$size)
  existing <- DBI::dbGetQuery(
    con,
    "SELECT document_id FROM files.documents
     WHERE file_hash = md5(encode($1::bytea, 'hex')) LIMIT 1",
    params = list(list(bytes))
  )
  if (nrow(existing)) return(existing$document_id[[1L]])
  path <- file$datapath
  if (tolower(tools::file_ext(path)) != tolower(tools::file_ext(file$name))) {
    path <- tempfile(fileext = paste0(".", tolower(tools::file_ext(file$name))))
    on.exit(unlink(path), add = TRUE)
    if (!file.copy(file$datapath, path)) stop("Could not stage ", file$name, call. = FALSE)
  }
  document <- AquaCache::insertACDocument(
    path = path, name = file$name, type = "report",
    description = if (primary) "Standardized benthic import workbook." else "Supporting benthic laboratory document.",
    tags = c("discrete sample", "benthic laboratory upload"),
    share_with = "public_reader", geoms = NULL, con = con
  )
  id <- as.integer(document$new_document_id)
  if (length(id) != 1L || is.na(id)) stop("Could not attach ", file$name, call. = FALSE)
  id
}

addBenthicData_field_parameters <- function(con, media_id) {
  if (is.na(media_id)) return(data.frame(parameter_id = integer(), label = character()))
  DBI::dbGetQuery(
    con,
    "SELECT p.parameter_id, p.param_name || ' (' || u.unit_name || ')' AS label
     FROM public.parameters p
     JOIN public.matrix_states ms ON ms.matrix_state_id = public.resolve_matrix_state_id($1, p.parameter_id)
     JOIN public.units u ON u.unit_id = CASE lower(ms.matrix_state_code)
       WHEN 'liquid' THEN p.liquid_unit_id WHEN 'solid' THEN p.solid_unit_id
       WHEN 'gas' THEN p.gas_unit_id ELSE p.not_applicable_unit_id END
     WHERE EXISTS (
       SELECT 1 FROM public.parameter_relationships pr
       JOIN public.parameter_groups pg USING (group_id)
       WHERE pr.parameter_id = p.parameter_id AND lower(btrim(pg.group_name)) = 'field'
     )
       AND (p.sample_fraction OR p.reporting_basis OR p.result_speciation OR p.result_target OR p.endpoint) IS NOT TRUE
       AND coalesce(cardinality(p.analysis_conditions_required_keys), 0) = 0
       AND coalesce(p.analysis_conditions_required_keys_by_matrix, '{}'::jsonb) = '{}'::jsonb
     ORDER BY label, p.parameter_id",
    params = list(media_id)
  )
}

addBenthicData_write_field_values <- function(con, sample_id, target) {
  values <- target$measurements
  if (is.null(values) || !nrow(values)) return(invisible(NULL))
  if (is.na(target$field_visit_id) || isTRUE(target$date_only) ||
      any(!values$parameter_id %in% addBenthicData_field_parameters(con, target$media_id)$parameter_id) ||
      any(!is.finite(values$result))) {
    stop("Field readings need a visit, a collection time, and a field parameter with units.", call. = FALSE)
  }
  types <- DBI::dbGetQuery(con,
    "SELECT (SELECT result_type_id FROM discrete.result_types WHERE lower(btrim(result_type)) = 'field') AS field,
      (SELECT result_value_type_id FROM discrete.result_value_types WHERE lower(btrim(result_value_type)) = 'actual') AS actual"
  )
  if (is.na(types$field) || is.na(types$actual)) {
    stop("Field or Actual result types are missing from the database.", call. = FALSE)
  }
  results <- data.frame(
    parameter_id = values$parameter_id, result = values$result, result_type_id = types$field,
    result_value_type_id = types$actual, protocol_method_id = NA_integer_, sample_fraction_id = NA_integer_,
    result_condition_id = NA_integer_, result_condition_value = NA_real_, reporting_basis_id = NA_integer_,
    lab_id = NA_integer_, analysis_datetime = target$datetime, lab_report_no = NA_character_,
    lab_sample_no = NA_character_, grade_type_id = NA_integer_, approval_type_id = NA_integer_,
    no_source_update = FALSE, note = NA_character_, share_with = share_with_to_array(target$share_with),
    result_speciation_id = NA_integer_, result_target_id = NA_integer_, endpoint_mode = NA_character_,
    endpoint_ph = NA_real_, analysis_conditions = "{}"
  )
  results <- AquaCache:::normalize_discrete_result_matrix_states(con, target$media_id, results)
  AquaCache::validateResultChemistry(con, results)
  field_visit_write_results(con, sample_id, results, data.frame())
}

addBenthicData_save <- function(con, file, data, assignments, review, release_status = "draft",
                                supporting = NULL) {
  if (any(startsWith(data$samples$sample_key, "EXAMPLE-"))) {
    stop("Replace all EXAMPLE- samples before saving.", call. = FALSE)
  }
  if (any(!data$samples$sample_key %in% names(assignments))) {
    stop("Choose a destination sample for each workbook sample.", call. = FALSE)
  }
  if (length(review$choices) != nrow(review$taxa) || anyNA(review$choices)) {
    stop("Review all unresolved or ambiguous identifications.", call. = FALSE)
  }
  if (!release_status %in% c("draft", "released")) stop("Choose a valid release status.", call. = FALSE)

  docs <- addBenthicData_documents(file, supporting)
  hash <- docs$md5[[1L]]
  if (!identical(hash, data$file_hash)) stop("The import file changed. Reload the preview.", call. = FALSE)
  write <- function() {
    # All uploads lock shared files in the same order before locking samples.
    for (key in sort(docs$md5, method = "radix")) {
      DBI::dbExecute(con, "SELECT pg_advisory_xact_lock(hashtext('benthic_workbook'), hashtext($1))", params = list(key))
    }
    docs$document_id <- vapply(seq_len(nrow(docs)), function(i) {
      addBenthicData_workbook_document(con, docs[i, ], primary = i == 1L)
    }, integer(1L))
    document_id <- docs$document_id[[1L]]
    YGwater:::lock_sample_documents(con, docs$document_id)
    support <- docs[-1L, c("name", "md5", "document_id"), drop = FALSE]
    source <- DBI::dbGetQuery(
      con, "SELECT import_source_id FROM discrete.import_sources WHERE source_code = 'benthic_workbook' AND active"
    )
    if (nrow(source) != 1L) stop("The benthic workbook import source is unavailable.", call. = FALSE)
    duplicate <- DBI::dbGetQuery(
      con,
      "SELECT 1 FROM discrete.benthic_analyses a
       JOIN discrete.import_runs r USING (import_run_id)
       WHERE r.import_source_id = $1 AND r.source_document_id = $2
         AND a.source_sample_key IN (SELECT jsonb_array_elements_text($3::jsonb)) LIMIT 1",
      params = list(source$import_source_id[[1L]], document_id, jsonlite::toJSON(
        paste(data$sheet, data$samples$sample_key, sep = ":")
      ))
    )
    if (nrow(duplicate)) stop("This file already has a benthic analysis for a selected workbook sample.", call. = FALSE)

    selected_tsn <- startsWith(review$choices, "tsn:")
    verify_submitted <- startsWith(review$choices, "verify:")
    selected_local <- startsWith(review$choices, "local:")
    taxon_id <- rep(NA_integer_, length(review$choices))
    taxon_id[selected_local] <- as.integer(sub("local:", "", review$choices[selected_local], fixed = TRUE))
    if (any(selected_tsn)) {
      tsns <- as.integer(sub("tsn:", "", review$choices[selected_tsn], fixed = TRUE))
      verified <- AquaCache::addACBenthicTaxa(con, data.frame(itis_tsn = unique(tsns)))
      taxon_id[selected_tsn] <- verified$taxon_id[match(tsns, verified$submitted_itis_tsn)]
    }
    if (any(verify_submitted)) {
      # When preview could not confirm a submitted TSN, check the lab's
      # name and rank along with the TSN before using its accepted target.
      verified <- AquaCache::addACBenthicTaxa(con, review$taxa[verify_submitted, , drop = FALSE])
      taxon_id[verify_submitted] <- verified$taxon_id
    }

    existing <- vapply(assignments, function(x) x$sample_id, integer(1L))
    expected <- sort(unique(existing[!is.na(existing)]))
    if (length(expected)) {
      locked <- DBI::dbGetQuery(
        con,
        "SELECT sample_id, xmin::text AS row_version FROM discrete.samples
         WHERE sample_id IN (SELECT jsonb_array_elements_text($1::jsonb)::integer)
         ORDER BY sample_id FOR SHARE",
        params = list(jsonlite::toJSON(expected))
      )
      if (!setequal(locked$sample_id, expected) || any(vapply(
        assignments[!is.na(existing)], function(x) {
          !identical(x$row_version, locked$row_version[match(x$sample_id, locked$sample_id)])
        }, logical(1L)
      ))) {
        stop("A linked sample changed or is no longer visible. Review its assignment again.", call. = FALSE)
      }
    }
    run_id <- AquaCache::createImportRun(
      con, source$import_source_id[[1L]], source_adapter_function = "addBenthicData",
      adapter_version = as.character(utils::packageVersion("YGwater")),
      source_document_id = document_id,
      configuration_snapshot = list(observed_sheet = data$sheet,
        reported_sheets = unique(data$reports$source_sheet), original_filename = file$name,
        workbook_md5 = hash, workbook_format = "AquaLink benthic v1", version = 1L,
        supporting_documents = support)
    )
    saved <- vector("list", nrow(data$samples))
    for (i in seq_len(nrow(data$samples))) {
      sample <- data$samples[i, ]
      target <- assignments[[sample$sample_key]]
      sample_id <- target$sample_id
      if (is.na(sample_id)) {
        location <- target$location_id
        sub_location <- target$sub_location_id
        if (!is.na(target$field_visit_id)) {
          visit <- DBI::dbGetQuery(
            con, "SELECT location_id, sub_location_id FROM field.field_visits WHERE field_visit_id = $1 FOR SHARE",
            params = list(target$field_visit_id)
          )
          if (nrow(visit) != 1L || (!is.na(location) && location != visit$location_id[[1L]]) ||
              (!is.na(sub_location) && !is.na(visit$sub_location_id[[1L]]) && sub_location != visit$sub_location_id[[1L]])) {
            stop("The selected sample location does not match its field visit.", call. = FALSE)
          }
          location <- visit$location_id[[1L]]
          if (is.na(sub_location)) sub_location <- visit$sub_location_id[[1L]]
        }
        sample_id <- DBI::dbGetQuery(
          con,
          "INSERT INTO discrete.samples (location_id, sub_location_id, datetime, media_id,
             collection_method_id, sample_type_id, owner, field_visit_id, note, share_with)
           VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9,ARRAY(SELECT jsonb_array_elements_text($10::jsonb))) RETURNING sample_id",
          params = list(location, sub_location, target$datetime, target$media_id,
            target$collection_method_id, target$sample_type_id, target$owner,
            target$field_visit_id, target$note, jsonlite::toJSON(target$share_with))
        )$sample_id[[1L]]
        if (!is.na(target$sample_group_id)) {
          DBI::dbExecute(
            con, "INSERT INTO discrete.sample_group_members (sample_group_id, sample_id) VALUES ($1,$2)",
            params = list(target$sample_group_id, sample_id)
          )
        }
        addBenthicData_write_field_values(con, sample_id, target)
      }
      DBI::dbExecute(
        con, "INSERT INTO discrete.sample_documents (sample_id, document_id, document_role)
        SELECT $1, value::integer, 'supporting' FROM jsonb_array_elements_text($2::jsonb)
        ON CONFLICT (sample_id, document_id) DO NOTHING",
        params = list(sample_id, jsonlite::toJSON(docs$document_id, auto_unbox = FALSE))
      )
      analysis_id <- DBI::dbGetQuery(
        con, "INSERT INTO discrete.benthic_analyses (sample_id, lab_sample_no, taxonomist,
          reported_sample_label, reported_collection_date, import_run_id, source_sample_key, release_status, lab_report_no)
          VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9) RETURNING analysis_id",
        params = list(sample_id, sample$lab_sample_no, sample$taxonomist, sample$label,
          sample$collection_date, run_id, paste(data$sheet, sample$sample_key, sep = ":"), release_status, sample$lab_report_no)
      )$analysis_id[[1L]]
      if (!is.na(sample$fraction_processed) || !is.na(sample$sieve_size_um)) {
        kind <- if (isTRUE(sample$fraction_processed < 1)) "subsample" else
          if (!is.na(sample$sieve_size_um)) "sieve_fraction" else "whole_sample"
        DBI::dbExecute(
          con, "UPDATE discrete.benthic_count_portions SET portion_kind=$2, fraction_processed=$3, sieve_size_um=$4
          WHERE analysis_id=$1 AND portion_no=1",
          params = list(analysis_id, kind, sample$fraction_processed, sample$sieve_size_um)
        )
      }
      saved[[i]] <- data.frame(sample_key = sample$sample_key, sample_id = sample_id,
        analysis_id = analysis_id, created_sample = is.na(target$sample_id),
        field_measurements = if (is.null(target$measurements)) 0L else nrow(target$measurements))
    }
    saved <- do.call(rbind, saved)
    rows <- data$rows
    rows$analysis_id <- saved$analysis_id[match(rows$sample_key, saved$sample_key)]
    rows$taxon_id <- taxon_id[match(addBenthicData_taxon_key(rows), addBenthicData_taxon_key(review$taxa))]
    DBI::dbExecute(
      con,
      "INSERT INTO discrete.benthic_taxon_counts (analysis_id, taxon_id, reported_taxon_name,
        reported_taxon_code, observed_count, life_stage, lab_flag, source_sheet, source_row_number, source_column_number)
       SELECT analysis_id, taxon_id, taxon_name, coalesce(lab_taxon_code, itis_tsn::text), count, life_stage, lab_flag,
        source_sheet, source_row_number, source_column_number
       FROM jsonb_to_recordset($1::jsonb) AS r(analysis_id integer, taxon_id integer, taxon_name text,
        itis_tsn integer, lab_taxon_code text, count integer, life_stage text, lab_flag text,
        source_sheet text, source_row_number integer, source_column_number integer)",
      params = list(jsonlite::toJSON(rows, na = "null"))
    )
    reports <- data$reports
    if (nrow(reports)) {
      reports$analysis_id <- saved$analysis_id[match(reports$sample_key, saved$sample_key)]
      reports$taxon_id <- rows$taxon_id[reports$identity_row]
      reports$taxon_id[reports$is_subtotal] <- NA_integer_
      inserted <- DBI::dbExecute(
        con,
        "INSERT INTO discrete.benthic_reported_counts (analysis_id, taxon_id, reported_label, reported_count,
          reporting_resolution_id, included_in_report_total, is_subtotal, source_sheet, source_row_number, source_column_number)
         SELECT analysis_id, taxon_id, taxon_name, count, reporting_resolution_id,
           included_in_report_total, is_subtotal, source_sheet, source_row_number, source_column_number
         FROM jsonb_to_recordset($1::jsonb) AS r(analysis_id integer, taxon_id integer, taxon_name text, count numeric,
          reporting_resolution text, included_in_report_total boolean, is_subtotal boolean,
          source_sheet text, source_row_number integer, source_column_number integer)
         JOIN discrete.benthic_reporting_resolutions USING (reporting_resolution)",
        params = list(jsonlite::toJSON(reports, na = "null", digits = NA))
      )
      if (inserted != nrow(reports)) {
        stop("A reporting resolution is missing from AquaCache. Check the patch 76 lookup.", call. = FALSE)
      }
    }
    YGwater:::sync_sample_document_visibility(con, document_ids = docs$document_id)
    AquaCache::completeImportRun(con, run_id, summary = list(
      analyses = nrow(saved), new_samples = sum(saved$created_sample), observed_rows = nrow(rows),
      reported_cells = nrow(reports), unmapped_observations = sum(is.na(rows$taxon_id)),
      field_measurements = sum(saved$field_measurements)
    ))
    list(samples = saved, import_run_id = run_id, document_id = document_id, supporting_documents = support)
  }
  if (AquaCache::dbTransCheck(con)) write() else DBI::dbWithTransaction(con, write())
}
