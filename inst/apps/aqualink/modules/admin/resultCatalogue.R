# Entry and mapping selectors share these restrictions. Leave browse, report
# and guideline catalogues complete. Older databases have no reserved outputs.
entry_parameters <- function(con, rows) {
  if (DBI::dbGetQuery(con, "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL AS ok")$ok) {
    reserved <- DBI::dbGetQuery(
      con, "SELECT parameter_id FROM discrete.derived_parameters WHERE NOT allow_reported"
    )$parameter_id
    rows <- rows[!rows$parameter_id %in% reserved, , drop = FALSE]
  }
  rows
}

# Defaults are suggestions. A saved medium or a deliberate override wins.
location_medium <- function(locations, location_id) {
  index <- match(as.integer(location_id), locations$location_id)
  if (!length(index) || is.na(index) || !length(locations$default_media_id)) {
    return(NA_integer_)
  }
  locations$default_media_id[[index]]
}

medium_matrix <- function(media, media_id) {
  index <- match(as.integer(media_id), media$media_id)
  if (!length(index) || is.na(index) || !length(media$default_matrix_state_id)) {
    return(NA_integer_)
  }
  media$default_matrix_state_id[[index]]
}
