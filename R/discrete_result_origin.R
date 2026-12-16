# Apply after RLS and the caller's explicit type/chemistry filters. Preserve
# every replicate of the chosen origin, and never collapse distinct matrices.
select_result_origin <- function(rows, origin) {
  origin <- match.arg(origin, c("both","prefer_aquacache","prefer_reported","aquacache","reported"))
  if (origin == "both" || !nrow(rows)) return(rows)
  automatic <- rows$result_type %in% "aquacache"
  if (origin == "aquacache") return(rows[automatic, , drop=FALSE])
  if (origin == "reported") return(rows[!automatic, , drop=FALSE])
  if (!any(automatic) || all(automatic)) return(rows)
  keys <- c("sample_id","parameter_id","matrix_state_id","sample_fraction_id",
            "reporting_basis_id","result_speciation_id","result_target_id",
            "endpoint_mode","endpoint_ph","analysis_conditions_key")
  # Only mixed parameters need the join. Match NA chemistry keys as equal.
  scope <- data.table::as.data.table(rows[keys])
  preferred <- if (origin == "prefer_aquacache") automatic else !automatic
  other <- which(!preferred & rows$parameter_id %in% rows$parameter_id[preferred])
  if (!length(other)) return(rows)
  matches <- scope[preferred][scope[other], on=keys, which=TRUE, mult="first"]
  keep <- rep(TRUE, nrow(rows))
  keep[other] <- is.na(matches)
  rows[keep, , drop=FALSE]
}
