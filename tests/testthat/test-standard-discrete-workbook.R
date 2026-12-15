standard_env <- new.env(parent = asNamespace("YGwater"))
sys.source(
  system.file(
    "apps/aqualink/modules/admin/discreteData/addDiscData.R",
    package = "YGwater",
    mustWork = TRUE
  ),
  standard_env
)
standard_adapter <- standard_env$addDiscData_preprocessor("aquacache_standard")
standard_book <- file.path(
  standard_env$addDiscData_preprocessor_directory,
  "standard-v1.xlsx"
)

# Round trip the examples shipped in the template, including padded text IDs.
standard_examples <- function() {
  ranges <- c(Samples = "B6:J7", Analytes = "B11:O14", Results = "B18:K21")
  tabs <- lapply(ranges, function(range) {
    x <- as.data.frame(readxl::read_xlsx(
      standard_book,
      range = paste0("Examples!", range),
      col_types = "text"
    ))
    if ("SampleKey" %in% names(x)) {
      x$SampleKey <- "S001"
    }
    x
  })
  tabs
}

standard_parse <- function(
  tabs,
  negative_values_are_mdl = TRUE,
  timezone = "UTC"
) {
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  openxlsx::write.xlsx(tabs, path)
  profile <- data.frame(
    source_code = "aquacache_standard",
    timezone = timezone
  )
  profile$validation_rules <- list(list(preprocessor_id = standard_adapter$id))
  profile$defaults <- list(list())
  profile$column_map <- list(standard_adapter$column_map)
  standard_env$addDiscData_parse_upload(
    path,
    profile,
    negative_values_are_mdl = negative_values_are_mdl
  )
}

test_that("standard files allow empty analysis times and preserve signed ORP", {
  tabs <- standard_examples()
  tabs$Results$AnalyzedAt <- NA_character_
  tabs$Analytes$Parameter[1] <- "oxidation reduction potential (ORP)"
  tabs$Analytes$Unit[1] <- "mV"
  tabs$Results$Value[1] <- "-125"
  for (mdl in c(FALSE, TRUE)) {
    rows <- standard_parse(tabs, negative_values_are_mdl = mdl)
    expect_true(all(is.na(rows$analysis_datetime)))
    expect_equal(rows$result[1], -125)
    expect_true(is.na(rows$result_condition_value[1]))
  }
})

test_that("standard UTC and fixed offsets cover collection and analysis across midnight", {
  tabs <- standard_examples()
  tabs$Samples$CollectedAt <- "2026-12-31 21:30"
  tabs$Results$AnalyzedAt[2] <- "2027-01-01 23:50"
  rows <- standard_parse(tabs, timezone = "UTC-09:00")
  expect_equal(format(rows$datetime[1], tz = "UTC"), "2027-01-01 06:30:00")
  expect_equal(
    format(rows$analysis_datetime[2], tz = "UTC"),
    "2027-01-02 08:50:00"
  )
})

standard_reference <- function() {
  # Deliberately use IDs unrelated to their positions in the catalogue.
  codes <- data.frame(
    field = c(
      "Medium",
      "SampleType",
      "CollectionMethod",
      "Matrix",
      "ResultType",
      "ResultType",
      "ValueType",
      "Fraction",
      "Fraction",
      "Basis",
      "Basis",
      "Speciation",
      "Condition",
      "Laboratory",
      "Target",
      "Condition"
    ),
    id = c(21:32, 1L, 51L, 52L, 4L),
    value = c(
      "freshwater (surface)",
      "sample-routine",
      "Bucket",
      "liquid",
      "lab",
      "field",
      "Actual",
      "total",
      "dissolved",
      "as_as",
      "as_n",
      "arsenic_all_species",
      "Below Detection/Quantification Limit",
      "ALS Environmental",
      "nitrate",
      "Not Detected"
    )
  )
  parameters <- data.frame(
    parameter_id = c(300L, 100L, 200L),
    param_name = c("nitrate", "pH", "arsenic"),
    liquid = c("mg/l", "dimensionless", "mg/l"),
    solid = NA_character_,
    gas = NA_character_,
    not_applicable = NA_character_,
    sample_fraction = c(TRUE, FALSE, TRUE),
    reporting_basis = c(TRUE, FALSE, TRUE),
    result_speciation = c(FALSE, FALSE, TRUE),
    result_target = FALSE,
    endpoint = FALSE,
    analysis_conditions_required_keys = "[]",
    analysis_conditions_required_keys_by_matrix = "{}"
  )
  list(codes = codes, parameters = parameters)
}

test_that("the shipped template resolves explicit chemistry without contractor mappings", {
  tabs <- standard_examples()
  for (sheet in names(tabs)) {
    expect_identical(
      names(tabs[[sheet]]),
      names(readxl::read_xlsx(standard_book, sheet = sheet, n_max = 0))
    )
  }
  tabs$Results$Value[1] <- "-0.35"
  tabs$Codes <- data.frame(Field = "Speciation", Value = "bogus")
  rows <- standard_parse(tabs)
  expect_identical(rows$source_row_number, 2:4)
  expect_equal(format(rows$datetime[1], tz = "UTC"), "2026-09-11 09:30:00")
  prep <- attr(rows, "analyte_exclusions")$preprocessing
  test_adapter <- standard_adapter
  test_adapter$catalogue <- function(con) standard_reference()
  apply_mappings <- standard_env$addDiscData_apply_mappings
  environment(apply_mappings) <- list2env(
    list(addDiscData_preprocessor = function(id) test_adapter),
    parent = standard_env
  )
  mapped <- apply_mappings(rows, NULL, preprocessing = prep)
  expect_identical(mapped$parameter_id, c(100L, 200L, 300L))
  expect_identical(mapped$result_type_id, c(26L, 25L, 25L))
  expect_equal(mapped$result, c(-0.35, NA, 0.12))
  expect_equal(mapped$result_condition_value, c(NA, 0.001, NA))
  expect_identical(mapped$result_condition_id, c(NA_integer_, 1L, NA_integer_))
  expect_equal(mapped$result_speciation_id[2], 32)
  expect_equal(mapped$reporting_basis_id[3], 31)
  expect_equal(mapped$sample_fraction_id[2], 29)
  expect_equal(mapped$lab_sample_no[2], "0012")
  expect_true(is.na(mapped$lab_id[1]))
  expect_true(all(is.na(mapped$parameter_mapping_id)))
  expect_equal(standard_env$addDiscData_upload_plan(mapped)$included_results, 3)
})

test_that("standard files fail on ambiguous keys and invalid cells before mapping", {
  x <- standard_examples()
  x$Samples <- rbind(x$Samples, x$Samples)
  expect_error(standard_parse(x), "Samples row 3.*unique")
  x <- standard_examples()
  x$Results$SampleKey[2] <- "S002"
  expect_error(standard_parse(x), "Results row 3.*SampleKey")
  x <- standard_examples()
  x$Results$AnalyteKey[3] <- "missing"
  expect_error(standard_parse(x), "Results row 4.*AnalyteKey")
  x <- standard_examples()
  x$Samples$CollectedAt <- "2026-02-29 10:00"
  expect_error(standard_parse(x), "CollectedAt")
  x <- standard_examples()
  x$Results$Value[2] <- "0"
  expect_error(standard_parse(x), "Value or Condition")
  x$Results$Value[2] <- "<0.01"
  expect_error(standard_parse(x), "finite number")
  x <- standard_examples()
  x$Results$LabSampleNo[1] <- "lab"
  expect_error(standard_parse(x), "laboratory fields")
  x$Analytes$Target <- NULL
  expect_error(standard_parse(x), "Missing Target")
})

test_that("current codes, units, endpoint, conditions and limits are authoritative", {
  rows <- standard_parse(standard_examples())
  source <- attr(rows, "analyte_exclusions")$preprocessing$rows
  refs <- standard_reference()
  resolve <- function() standard_adapter$resolve(rows, source, refs)
  source$Speciation[2] <- "retired"
  expect_error(resolve(), "Analytes row 3.*Speciation")
  source$Speciation[2] <- NA_character_
  expect_error(resolve(), "Chemical speciation")
  source$Speciation[2] <- "arsenic_all_species"
  source$Unit[2] <- "ug/l"
  expect_error(resolve(), "Unit must be mg/l")
  source$Unit[2] <- "mg/l"
  source$Limit[2] <- NA_real_
  expect_error(resolve(), "Results row 3.*Limit")
  source$Condition[2] <- "Not Detected"
  expect_equal(resolve()$result_condition_id[2], 4)
  source$EndpointMode[3] <- "fixed"
  expect_error(resolve(), "endpoint")
  source$EndpointPH[3] <- 4.5
  refs$parameters$analysis_conditions_required_keys_by_matrix[
    1
  ] <- '{"liquid":["mass_basis"]}'
  expect_error(resolve(), "mass_basis")
  source$AnalysisConditions[3] <- '{"mass_basis":"wet"}'
  source$Target[3] <- "nitrate"
  expect_equal(resolve()$result_target_id[3], 52)
})
