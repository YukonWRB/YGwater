#* AquaCache API version 2
#*
#* API for read-only programmatic access to the AquaCache database.
#*
#* @version 2.1.0
"_API"

api_request_budget <- YGwater:::api_request_budget
api_set_query_timeout <- YGwater:::api_set_query_timeout

# Helper function to create a simple serializer that converts R objects to character strings, handling NULL values gracefully
v2_identity_serializer <- function(...) {
  function(value) {
    if (is.null(value)) {
      return("")
    }

    paste(as.character(value), collapse = "\n")
  }
}

v2_geojson_paths <- c("/locations", "/boreholes")

# An explicit format takes precedence over Accept. CSV is the default.
v2_format <- function(request = NULL, query = NULL) {
  geojson_available <- !is.null(request) &&
    sub("/+$", "", request$path) %in% v2_geojson_paths
  formats <- c("csv", "json", if (geojson_available) "geojson")
  format <- v2_query_value(query, "format")

  if (!is.null(format) && nzchar(format)) {
    format <- tolower(format)
    if (!format %in% formats) {
      message <- if (geojson_available) {
        "Invalid format parameter. Use 'csv', 'json' or 'geojson'."
      } else {
        "Invalid format parameter. Use 'csv' or 'json'."
      }
      stop(message, call. = FALSE)
    }
    return(format)
  }

  if (!is.null(request)) {
    accept <- tolower(request$get_header("Accept") %||% "")
    if (geojson_available) {
      # Accept may arrive as one header string or as individual media ranges.
      accept_ranges <- unlist(
        strsplit(accept, ",", fixed = TRUE),
        use.names = FALSE
      )
      media_types <- trimws(sub(";.*$", "", accept_ranges))
      geojson_accepted <- media_types == "application/geo+json" &
        !grepl(
          ";\\s*q\\s*=\\s*0(?:\\.0*)?\\s*(?:;|$)",
          accept_ranges,
          perl = TRUE
        )
      if (
        any(geojson_accepted) &&
          identical(
            request$accepts(c(
              "text/csv",
              "application/json",
              "application/geo+json"
            )),
            "application/geo+json"
          )
      ) {
        return("geojson")
      }
    }

    if (any(grepl("application/json", accept, fixed = TRUE))) {
      return("json")
    }
  }

  "csv"
}

v2_csv_serializer <- function(...) {
  function(value) {
    if (is.null(value)) {
      return("")
    }
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)

    data.table::fwrite(
      value,
      file = tmp,
      na = "",
      quote = "auto",
      dateTimeAs = "ISO"
    )

    paste(readLines(tmp, warn = FALSE), collapse = "\n")
  }
}

v2_text_serializer <- function(...) {
  function(value) {
    if (is.null(value)) {
      return("")
    }

    paste(value, collapse = "\n")
  }
}

v2_binary_serializer <- function(...) {
  function(value) {
    if (is.null(value)) {
      return(raw(0))
    }

    if (is.raw(value)) {
      return(value)
    }

    if (is.list(value) && length(value) == 1L && is.raw(value[[1L]])) {
      return(value[[1L]])
    }

    charToRaw(paste(value, collapse = "\n"))
  }
}

# Clean up classes 'pq_text' and 'pq_jsonb' from RPostgres to ensure they serialize properly to JSON, converting arrays to lists and parsing JSON strings as needed
v2_clean_for_json <- function(x) {
  if (!is.data.frame(x)) {
    return(x)
  }

  x[] <- lapply(x, function(col) {
    cls <- class(col)

    # PostgreSQL array columns from RPostgres, e.g. pq__text
    if (any(grepl("^pq__", cls))) {
      return(lapply(col, function(v) {
        if (is.null(v) || length(v) == 0L || all(is.na(v))) {
          return(character(0))
        }

        as.character(v)
      }))
    }

    # PostgreSQL json/jsonb columns from RPostgres
    if (inherits(col, "pq_jsonb") || inherits(col, "pq_json")) {
      return(lapply(col, function(v) {
        if (is.null(v) || length(v) == 0L || all(is.na(v))) {
          return(NULL)
        }

        if (!is.character(v)) {
          return(v)
        }

        tryCatch(
          jsonlite::fromJSON(v, simplifyVector = FALSE),
          error = function(e) as.character(v)
        )
      }))
    }

    col
  })

  x
}

# Helper function to serialize tabular data to JSON or CSV based on request parameters and set appropriate Content-Type header
v2_serialize_tabular <- function(
  x,
  request = NULL,
  response = NULL,
  query = NULL
) {
  format <- tryCatch(v2_format(request, query), error = identity)

  if (inherits(format, "error")) {
    if (!is.null(response)) {
      response$status <- 400L
      response$set_header("Content-Type", "application/json")
    }
    return(jsonlite::toJSON(
      v2_error_df(conditionMessage(format)),
      dataframe = "rows",
      auto_unbox = TRUE
    ))
  }

  # Spatial routes use this serializer for diagnostics, which carry no geometry.
  if (format %in% c("json", "geojson")) {
    if (!is.null(response)) {
      response$set_header("Content-Type", "application/json")
    }

    x <- v2_clean_for_json(x)

    return(jsonlite::toJSON(
      x,
      dataframe = "rows",
      na = "null",
      null = "null",
      POSIXt = "ISO8601",
      pretty = FALSE,
      auto_unbox = TRUE
    ))
  }

  if (!is.null(response)) {
    response$set_header("Content-Type", "text/csv; charset=UTF-8")
  }

  v2_csv_serializer()(x)
}

# Serialize one feature per row, retaining records that lack usable coordinates.
v2_geojson_response <- function(x) {
  longitude <- x$longitude
  latitude <- x$latitude
  valid <- which(abs(longitude) <= 180 & abs(latitude) <= 90)
  geometry <- vector("list", nrow(x))
  geometry[valid] <- lapply(valid, function(i) {
    list(type = "Point", coordinates = c(longitude[[i]], latitude[[i]]))
  })

  features <- data.frame(type = rep("Feature", nrow(x)), geometry = I(geometry))
  features$properties <- v2_clean_for_json(
    x[setdiff(names(x), c("longitude", "latitude"))]
  )

  v2_response(
    body = jsonlite::toJSON(
      list(type = "FeatureCollection", features = features),
      dataframe = "rows",
      na = "null",
      null = "null",
      POSIXt = "ISO8601",
      digits = NA,
      auto_unbox = TRUE
    ),
    headers = list("Content-Type" = "application/geo+json"),
    serialized = TRUE
  )
}


v2_csv_with_header <- function(df, header_lines = NULL) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)

  data.table::fwrite(
    df,
    file = tmp,
    na = "",
    quote = "auto",
    dateTimeAs = "ISO"
  )

  csv_lines <- readLines(tmp, warn = FALSE)

  if (is.null(header_lines) || length(header_lines) == 0L) {
    return(paste(csv_lines, collapse = "\n"))
  }

  header_lines <- paste0("# ", header_lines)
  header_lines <- c(header_lines, "")
  header_lines <- paste0('"', header_lines, '"')

  paste(c(header_lines, csv_lines), collapse = "\n")
}

v2_query_missing <- function(value) {
  is.null(value) ||
    length(value) == 0L ||
    identical(value[[1]], "") ||
    is.na(value[[1]])
}

v2_query_value <- function(query, name, default = NULL) {
  value <- query[[name]]

  if (v2_query_missing(value)) {
    return(default)
  }

  value[[1]]
}

# Helper function to create a standardized error response for the API, returning a data frame with status and message, and allowing for an optional status code to indicate the type of error (e.g., "error", "info")
v2_error_df <- function(message, status = "error") {
  data.frame(
    status = status,
    message = message,
    stringsAsFactors = FALSE
  )
}

v2_response <- function(
  body,
  status = 200L,
  headers = NULL,
  serialized = FALSE
) {
  structure(
    list(
      body = body,
      status = as.integer(status),
      headers = headers,
      serialized = serialized
    ),
    class = "v2_api_response"
  )
}

# For synchronous tabular helpers
v2_apply_response <- function(payload, response, request = NULL, query = NULL) {
  if (!inherits(payload, "v2_api_response")) {
    return(payload)
  }

  response$status <- payload$status

  headers <- payload$headers
  if (!is.null(headers) && length(headers) > 0L) {
    for (header in names(headers)) {
      response$set_header(header, headers[[header]])
    }
  }

  if (isTRUE(payload$serialized)) {
    return(payload$body)
  }

  v2_serialize_tabular(
    payload$body,
    request = request,
    response = response,
    query = query
  )
}

# For HTML/text async responses
v2_finalize_response <- function(result, response, client_id, ...) {
  on.exit(
    {
      v2_clear_credentials(client_id)
      v2_clear_request_format(client_id)
    },
    add = TRUE
  )

  payload <- response$body
  if (!inherits(payload, "v2_api_response")) {
    return(result)
  }

  response$status <- payload$status

  headers <- payload$headers
  if (!is.null(headers) && length(headers) > 0L) {
    for (header in names(headers)) {
      response$set_header(header, headers[[header]])
    }
  }

  response$body <- payload$body

  result
}

# Helper function to finalize API responses for tabular data, applying appropriate serialization and headers based on the response payload, and ensuring credentials are cleared after the response is finalized
# For CSV/JSON async responses
v2_finalize_tabular_response <- function(
  result,
  response,
  client_id,
  query = NULL,
  ...
) {
  on.exit(
    {
      v2_clear_credentials(client_id)
      v2_clear_request_format(client_id)
    },
    add = TRUE
  )

  payload <- response$body

  if (inherits(payload, "v2_api_response")) {
    response$status <- payload$status

    headers <- payload$headers
    if (!is.null(headers) && length(headers) > 0L) {
      for (header in names(headers)) {
        response$set_header(header, headers[[header]])
      }
    }

    if (isTRUE(payload$serialized)) {
      response$body <- payload$body
      return(result)
    }

    if (identical(v2_client_request_format(client_id), "geojson")) {
      query$format <- "json"
    }

    response$body <- v2_serialize_tabular(
      payload$body,
      request = NULL,
      response = response,
      query = query
    )

    return(result)
  }

  response$body <- v2_serialize_tabular(
    payload,
    request = NULL,
    response = response,
    query = query
  )

  result
}

# Helper function to create a standardized API response for tabular data, determining the appropriate format and headers based on query parameters and client preferences, and ensuring credentials are cleared after the response is finalized
v2_make_serialized_tabular_response <- function(
  x,
  client_id,
  query = NULL,
  status = 200L,
  headers = NULL
) {
  stored_format <- v2_client_request_format(client_id)

  if (!is.null(stored_format) && is.null(v2_query_value(query, "format"))) {
    query$format <- stored_format
  }

  format <- v2_format(query = query)

  content_type <- if (identical(format, "json")) {
    "application/json"
  } else {
    "text/csv; charset=UTF-8"
  }

  headers <- c(headers %||% list(), list("Content-Type" = content_type))

  v2_response(
    body = v2_serialize_tabular(
      x,
      request = NULL,
      response = NULL,
      query = query
    ),
    status = status,
    headers = headers,
    serialized = TRUE
  )
}

v2_request_format_file <- function(client_id) {
  file.path(
    v2_credentials_dir(),
    paste0(v2_cache_key("format", client_id), ".rds")
  )
}

v2_store_request_format <- function(client_id, format) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(invisible(FALSE))
  }

  saveRDS(format, v2_request_format_file(client_id))
  invisible(TRUE)
}

v2_clear_request_format <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(invisible(FALSE))
  }

  unlink(v2_request_format_file(client_id), force = TRUE)
  invisible(TRUE)
}

v2_client_request_format <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(NULL)
  }

  path <- v2_request_format_file(client_id)
  if (!file.exists(path)) {
    return(NULL)
  }

  format <- try(readRDS(path), silent = TRUE)
  if (inherits(format, "try-error")) {
    unlink(path, force = TRUE)
    return(NULL)
  }

  format
}

v2_public_credentials <- function() {
  list(
    user = Sys.getenv("APIaquacachePublicUser", "public_reader"),
    password = Sys.getenv("APIaquacachePublicPass"),
    authenticated = FALSE
  )
}

v2_resolve_credentials_header <- function(hdr) {
  if (is.null(hdr) || length(hdr) == 0L || !nzchar(hdr)) {
    return(v2_public_credentials())
  }

  if (!grepl("^Basic\\s+", hdr)) {
    return(list(error = "Invalid authentication header"))
  }

  encoded <- sub("^Basic\\s+", "", hdr)
  decoded <- try(rawToChar(jsonlite::base64_dec(encoded)), silent = TRUE)

  if (inherits(decoded, "try-error")) {
    return(list(error = "Invalid authentication header"))
  }

  separator <- regexpr(":", decoded, fixed = TRUE)
  if (separator < 1) {
    return(list(error = "Invalid authentication header"))
  }

  list(
    user = substr(decoded, 1L, separator - 1L),
    password = substr(decoded, separator + 1L, nchar(decoded)),
    authenticated = TRUE
  )
}

v2_credentials_dir <- function() {
  path <- file.path(v2_cache_dir(), "credentials")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

v2_credentials_file <- function(client_id) {
  file.path(
    v2_credentials_dir(),
    paste0(v2_cache_key("client", client_id), ".rds")
  )
}

v2_store_credentials <- function(client_id, credentials) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(invisible(FALSE))
  }

  saveRDS(credentials, v2_credentials_file(client_id))
  invisible(TRUE)
}

v2_clear_credentials <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(invisible(FALSE))
  }

  unlink(v2_credentials_file(client_id), force = TRUE)
  invisible(TRUE)
}

v2_client_credentials <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) {
    return(v2_public_credentials())
  }

  path <- v2_credentials_file(client_id)
  if (!file.exists(path)) {
    return(v2_public_credentials())
  }

  credentials <- try(readRDS(path), silent = TRUE)
  if (inherits(credentials, "try-error")) {
    unlink(path, force = TRUE)
    return(v2_public_credentials())
  }

  credentials
}

v2_open_connection <- function(credentials) {
  if (!isTRUE(nzchar(credentials$password, keepNA = TRUE))) {
    return(structure("Database credentials are not configured", class = "try-error"))
  }
  try(
    YGwater::AquaConnect(
      username = credentials$user,
      password = credentials$password,
      name = Sys.getenv("APIaquacacheName"),
      host = Sys.getenv("APIaquacacheHost"),
      port = Sys.getenv("APIaquacachePort"),
      silent = TRUE
    ),
    silent = TRUE
  )
}

v2_context_credentials <- function(credentials) {
  con <- v2_open_connection(credentials)
  if (inherits(con, "try-error")) {
    return(list(
      error = v2_response(
        v2_error_df("Database connection failed, check your credentials."),
        status = 503L,
        headers = list("X-Status" = "error")
      )
    ))
  }

  list(con = con, credentials = credentials)
}

v2_context <- function(client_id) {
  v2_context_credentials(v2_client_credentials(client_id))
}

v2_context_request <- function(request) {
  credentials <- v2_resolve_credentials_header(
    request$get_header("Authorization")
  )

  if (!is.null(credentials$error)) {
    return(list(
      error = v2_response(
        v2_error_df(credentials$error),
        status = 401L,
        headers = list(
          "WWW-Authenticate" = 'Basic realm="AquaCache"',
          "X-Status" = "error"
        )
      )
    ))
  }

  v2_context_credentials(credentials)
}

v2_request_cache_allowed <- function(credentials) {
  !isTRUE(credentials$authenticated)
}

v2_validate_lang <- function(lang) {
  if (is.null(lang) || length(lang) == 0L || is.na(lang[[1L]])) {
    return(NULL)
  }

  lang <- tolower(trimws(as.character(lang[[1L]])))

  if (lang %in% c("english", "anglais")) {
    lang <- "en"
  } else if (lang %in% c("french", "fran\u00e7ais", "francais", "fran")) {
    lang <- "fr"
  }

  if (!lang %in% c("en", "fr")) {
    return(NULL)
  }

  lang
}

v2_parse_datetime <- function(value) {
  out <- try(as.POSIXct(value, tz = "UTC"), silent = TRUE)

  if (inherits(out, "try-error") || is.na(out)) {
    return(NULL)
  }

  out
}

v2_split_query_csv <- function(value) {
  values <- as.character(unlist(value, use.names = FALSE))
  values <- utils::URLdecode(values)
  trimws(unlist(strsplit(values, ",", fixed = TRUE), use.names = FALSE))
}

v2_parse_integer_csv <- function(value) {
  if (v2_query_missing(value)) {
    return(integer())
  }

  values <- v2_split_query_csv(value)
  out <- suppressWarnings(as.integer(values))
  out[!is.na(out)]
}

v2_parse_id_csv <- function(value, parameter) {
  if (v2_query_missing(value)) {
    return(list(ids = integer(), error = NULL))
  }

  values <- v2_split_query_csv(value)
  ids <- suppressWarnings(as.integer(values))
  if (length(ids) == 0L || anyNA(ids) || any(ids <= 0L)) {
    return(list(
      ids = integer(),
      error = sprintf(
        "Invalid '%s' parameter. Provide positive integer IDs separated by commas.",
        parameter
      )
    ))
  }

  list(ids = unique(ids), error = NULL)
}

v2_parse_optional_logical <- function(value, parameter) {
  if (v2_query_missing(value)) {
    return(list(value = NULL, error = NULL))
  }

  value <- tolower(trimws(as.character(value[[1L]])))
  if (value %in% c("true", "t", "1", "yes", "y")) {
    return(list(value = TRUE, error = NULL))
  }
  if (value %in% c("false", "f", "0", "no", "n")) {
    return(list(value = FALSE, error = NULL))
  }

  list(
    value = NULL,
    error = sprintf("Invalid '%s' parameter. Provide true or false.", parameter)
  )
}

v2_parse_bbox <- function(value) {
  if (length(value) == 0L) {
    return(list(bounds = NULL, error = NULL))
  }

  # Plumber can pass a string or a vector. Appending a field preserves any
  # trailing empty coordinate that strsplit() would otherwise discard.
  coordinates <- strsplit(
    paste0(paste(value, collapse = ","), ",_"),
    ",",
    fixed = TRUE
  )[[1L]]
  coordinates <- trimws(head(coordinates, -1L))
  bounds <- suppressWarnings(as.numeric(coordinates))
  if (length(bounds) != 4L || anyNA(bounds) || any(!is.finite(bounds))) {
    return(list(
      bounds = NULL,
      error = paste(
        "Invalid 'bbox' parameter. Provide four decimal-degree values",
        "in west,south,east,north order."
      )
    ))
  }

  if (
    bounds[[1L]] < -180 ||
      bounds[[1L]] > 180 ||
      bounds[[3L]] < -180 ||
      bounds[[3L]] > 180 ||
      bounds[[2L]] < -90 ||
      bounds[[2L]] > 90 ||
      bounds[[4L]] < -90 ||
      bounds[[4L]] > 90 ||
      bounds[[2L]] > bounds[[4L]]
  ) {
    return(list(
      bounds = NULL,
      error = paste(
        "Invalid 'bbox' parameter. Longitudes must be within [-180, 180],",
        "latitudes within [-90, 90], and south must not exceed north."
      )
    ))
  }

  list(bounds = bounds, error = NULL)
}

v2_bbox_sql_filter <- function(bounds, longitude_column, latitude_column) {
  west_param <- 1L
  south_param <- 2L
  east_param <- 3L
  north_param <- 4L

  longitude_filter <- if (bounds[[west_param]] <= bounds[[east_param]]) {
    sprintf(
      "%s >= $%d AND %s <= $%d",
      longitude_column,
      west_param,
      longitude_column,
      east_param
    )
  } else {
    sprintf(
      "(%s >= $%d OR %s <= $%d)",
      longitude_column,
      west_param,
      longitude_column,
      east_param
    )
  }

  list(
    sql = sprintf(
      "(%s) AND %s >= $%d AND %s <= $%d",
      longitude_filter,
      latitude_column,
      south_param,
      latitude_column,
      north_param
    ),
    params = as.list(bounds)
  )
}

v2_parse_logical <- function(value, default = FALSE) {
  if (v2_query_missing(value)) {
    return(default)
  }

  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "t", "1", "yes", "y")) {
    return(TRUE)
  }
  if (value %in% c("false", "f", "0", "no", "n")) {
    return(FALSE)
  }

  default
}

v2_lookup_query <- function(client_id, sql, empty_message) {
  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  out <- DBI::dbGetQuery(ctx$con, sql)

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(empty_message, status = "info"),
      headers = list("X-Status" = "info")
    ))
  }

  out
}

v2_lookup_query_request <- function(
  request,
  response,
  query,
  sql,
  empty_message
) {
  ctx <- v2_context_request(request)
  if (!is.null(ctx$error)) {
    return(v2_apply_response(
      ctx$error,
      response,
      request = request,
      query = query
    ))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  out <- DBI::dbGetQuery(ctx$con, sql)

  if (nrow(out) == 0L) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(empty_message, status = "info"),
        headers = list("X-Status" = "info")
      ),
      response,
      request = request,
      query = query
    ))
  }

  v2_serialize_tabular(
    out,
    request = request,
    response = response,
    query = query
  )
}

v2_cache_missing <- new.env(parent = emptyenv())

v2_cache_dir <- function() {
  path <- Sys.getenv("YGWATER_API_V2_CACHE_DIR", unset = NA_character_)
  if (is.na(path) || !nzchar(path)) {
    path <- file.path(tools::R_user_dir("YGwater", "cache"), "api-v2")
  }

  normalizePath(path, winslash = "/", mustWork = FALSE)
}

v2_cache_key <- function(prefix, ...) {
  values <- list(...)
  values <- vapply(
    values,
    function(value) {
      if (is.null(value) || length(value) == 0L) {
        return("NULL")
      }
      paste(as.character(value), collapse = ",")
    },
    character(1L)
  )

  key <- paste(c(prefix, values), collapse = "|")
  key <- gsub("[^A-Za-z0-9_.=-]+", "_", key)
  key <- gsub("^_+|_+$", "", key)

  if (nchar(key, type = "bytes") <= 180L) {
    return(key)
  }

  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  writeLines(key, tmp, useBytes = TRUE)
  paste0(prefix, "_", unname(tools::md5sum(tmp)))
}

v2_cache_paths <- function(key) {
  cache_dir <- v2_cache_dir()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  safe_key <- v2_cache_key("cache", key)
  cache_file <- file.path(cache_dir, paste0(safe_key, ".rds"))
  list(
    cache_file = cache_file,
    lock_dir = paste0(cache_file, ".lock")
  )
}

v2_cache_read <- function(cache_file) {
  if (!file.exists(cache_file)) {
    return(v2_cache_missing)
  }

  out <- try(readRDS(cache_file), silent = TRUE)
  if (inherits(out, "try-error")) {
    unlink(cache_file, force = TRUE)
    return(v2_cache_missing)
  }

  out
}

v2_cache_numeric_env <- function(name, default) {
  out <- suppressWarnings(as.numeric(Sys.getenv(name, as.character(default))))
  if (length(out) == 0L || is.na(out) || out <= 0) {
    return(default)
  }
  out[[1L]]
}

v2_cache_get_or_compute <- function(key, compute) {
  paths <- v2_cache_paths(key)
  wait_seconds <- v2_cache_numeric_env("YGWATER_API_V2_CACHE_WAIT", 900)
  stale_seconds <- v2_cache_numeric_env("YGWATER_API_V2_CACHE_STALE", 1800)
  started <- Sys.time()

  repeat {
    cached <- v2_cache_read(paths$cache_file)
    if (!identical(cached, v2_cache_missing)) {
      return(cached)
    }

    if (dir.create(paths$lock_dir, showWarnings = FALSE)) {
      on.exit(
        unlink(paths$lock_dir, recursive = TRUE, force = TRUE),
        add = TRUE
      )

      cached <- v2_cache_read(paths$cache_file)
      if (!identical(cached, v2_cache_missing)) {
        return(cached)
      }

      out <- compute()
      tmp <- tempfile(tmpdir = dirname(paths$cache_file), fileext = ".rds")
      on.exit(unlink(tmp, force = TRUE), add = TRUE)
      saveRDS(out, tmp)
      if (!file.rename(tmp, paths$cache_file)) {
        file.copy(tmp, paths$cache_file, overwrite = TRUE)
        unlink(tmp, force = TRUE)
      }
      return(out)
    }

    lock_info <- file.info(paths$lock_dir)
    if (
      !is.na(lock_info$mtime) &&
        difftime(Sys.time(), lock_info$mtime, units = "secs") > stale_seconds
    ) {
      unlink(paths$lock_dir, recursive = TRUE, force = TRUE)
      next
    }

    if (difftime(Sys.time(), started, units = "secs") > wait_seconds) {
      stop(
        "Timed out waiting for an in-flight cached API result to finish.",
        call. = FALSE
      )
    }

    Sys.sleep(0.25)
  }
}

v2_snowbull_leaflet_cached <- function(
  stamp,
  year = NULL,
  month = NULL,
  statistic = "relative_to_med",
  language = "English",
  param_name = "snow water equivalent",
  con = NULL
) {
  key <- v2_cache_key(
    "snowbull_leaflet",
    stamp,
    year,
    month,
    statistic,
    language,
    param_name
  )

  v2_cache_get_or_compute(
    key,
    function() {
      YGwater:::create_snowbull_leaflet_html(
        year = year,
        month = month,
        param_name = param_name,
        statistic = statistic,
        language = language,
        con = con
      )
    }
  )
}

v2_snow_info_cached <- function(
  stamp,
  con = NULL,
  complete_yrs = FALSE,
  stats = FALSE
) {
  key <- v2_cache_key("snow_info", stamp, complete_yrs, stats)

  v2_cache_get_or_compute(
    key,
    function() {
      YGwater::snowInfo(
        con = con,
        complete_yrs = complete_yrs,
        inactive = TRUE,
        plots = FALSE,
        quiet = TRUE,
        stats = stats,
        save_path = NULL,
        headers = "object"
      )
    }
  )
}

v2_snowbull_stamp <- function(
  con,
  year = NULL,
  month = NULL,
  continuous = FALSE,
  discrete = TRUE
) {
  param_id <- DBI::dbGetQuery(
    con,
    "SELECT parameter_id FROM public.parameters WHERE param_name = 'snow water equivalent'"
  )[1L, 1L]

  if (is.na(param_id) || is.null(year) || is.null(month)) {
    return("none")
  }

  if (continuous) {
    continuous_stamp <- DBI::dbGetQuery(
      con,
      sprintf(
        "
      SELECT MAX(COALESCE(m.created, m.modified)::date) AS stamp
      FROM continuous.measurements_calculated_daily_corrected m
      JOIN continuous.timeseries t ON m.timeseries_id = t.timeseries_id
      WHERE t.parameter_id = %s
        AND DATE(m.date) <= CAST('%s' AS date)
        AND DATE(m.date) >= CAST('1990-10-01' AS date)
      ",
        as.integer(param_id),
        as.character(as.Date(sprintf("%04d-%02d-%02d", year, month, 1L)))
      )
    )[1L, 1L]
  } else {
    continuous_stamp <- NA
  }

  if (discrete) {
    discrete_stamp <- DBI::dbGetQuery(
      con,
      sprintf(
        "
      SELECT MAX(COALESCE(s.created, s.modified)::date) AS stamp
      FROM discrete.samples s
      JOIN discrete.results r ON s.sample_id = r.sample_id
      WHERE r.parameter_id = %s
        AND r.result IS NOT NULL
        AND DATE(s.target_datetime) <= DATE('%s')
        AND DATE(s.target_datetime) >= DATE('1990-10-01')
      ",
        as.integer(param_id),
        as.character(as.Date(sprintf("%04d-%02d-%02d", year, month, 1L)))
      )
    )[1L, 1L]
  } else {
    discrete_stamp <- NA
  }

  paste(
    c(
      if (!is.na(continuous_stamp)) as.character(continuous_stamp) else "none",
      if (!is.na(discrete_stamp)) as.character(discrete_stamp) else "none"
    ),
    collapse = "|"
  )
}

v2_snow_stamp <- function(con) {
  rows <- DBI::dbGetQuery(
    con,
    "SELECT count(*) FROM discrete.samples WHERE source_adapter_function = 'downloadSnowCourseYG'"
  )[1L, 1L]

  stamp <- DBI::dbGetQuery(
    con,
    "
  SELECT GREATEST(
    (SELECT MAX(COALESCE(s.modified, s.created))
       FROM discrete.samples s
      WHERE s.source_adapter_function = 'downloadSnowCourseYG'),

    (SELECT MAX(COALESCE(r.modified, r.created))
       FROM discrete.results r
       JOIN discrete.samples s ON s.sample_id = r.sample_id
      WHERE s.source_adapter_function = 'downloadSnowCourseYG'
        AND r.parameter_id IN (
          SELECT p.parameter_id
          FROM public.parameters p
          WHERE LOWER(BTRIM(p.param_name)) IN (
            'snow water equivalent',
            'snow depth'
          )
        ))
  ) AS stamp
"
  )[1L, 1L]

  if (is.na(stamp) || is.na(rows)) {
    "none"
  } else {
    as.character(paste0(stamp, " ", rows))
  }
}

v2_snow_info_endpoint <- function(
  client_id,
  output,
  complete_yrs = FALSE,
  stats = FALSE
) {
  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  latest <- v2_snow_stamp(ctx$con)

  if (v2_request_cache_allowed(ctx$credentials)) {
    out <- v2_snow_info_cached(
      stamp = latest,
      con = ctx$con,
      complete_yrs = complete_yrs,
      stats = stats
    )
  } else {
    out <- YGwater::snowInfo(
      con = ctx$con,
      complete_yrs = complete_yrs,
      inactive = TRUE,
      plots = FALSE,
      quiet = TRUE,
      stats = stats,
      save_path = NULL,
      headers = "object"
    )
  }

  body <- v2_csv_with_header(
    out[[output]],
    header_lines = out$headers[[output]][[1L]]
  )

  if (v2_request_cache_allowed(ctx$credentials)) {
    return(body)
  }

  v2_response(body, headers = list("Cache-Control" = "no-store"))
}

#* Store V2 request credentials for async handlers
#* @header
#* @any /timeseries/*
#* @any /samples
#* @any /samples/*
#* @any /boreholes
#* @any /boreholes/*
#* @any /documents
#* @any /documents/*
#* @any /images/*
#* @any /snow-bulletin/leaflet
#* @any /snow-survey/*
function(request, response, client_id) {
  credentials <- v2_resolve_credentials_header(
    request$get_header("Authorization")
  )

  if (!is.null(credentials$error)) {
    response$status <- 401L
    response$set_header("WWW-Authenticate", 'Basic realm="AquaCache"')
    response$set_header("X-Status", "error")
    response$set_header("Content-Type", "text/csv")
    response$body <- v2_csv_serializer()(v2_error_df(credentials$error))
    return(plumber2::Break)
  }

  if (isTRUE(credentials$authenticated)) {
    v2_store_credentials(client_id, credentials)
  } else {
    v2_clear_credentials(client_id)
  }

  plumber2::Next
}

#* Validate response formats and store them for async tabular handlers
#* @header
#* @any /locations
#* @any /timeseries/measurements
#* @any /timeseries/measurementsDaily
#* @any /samples
#* @any /samples/results
#* @any /boreholes
#* @any /boreholes/documents
#* @any /documents
function(request, response, client_id) {
  path <- sub("/+$", "", request$path)
  if (path %in% v2_geojson_paths) {
    response$set_header("Vary", "Accept")
  }
  format <- tryCatch(v2_format(request, request$query), error = identity)

  if (inherits(format, "error")) {
    response$status <- 400L
    response$set_header("Content-Type", "application/json")
    response$body <- jsonlite::toJSON(
      v2_error_df(conditionMessage(format)),
      dataframe = "rows",
      auto_unbox = TRUE
    )
    return(plumber2::Break)
  }

  if (path != "/locations") {
    v2_store_request_format(client_id, format)
  }

  plumber2::Next
}

#* Return available locations and their metadata
#*
#* The returned `location_id` value can be used in other API endpoints to filter results by location. `location_id` values are unique and stable identifiers for each location, and are not expected to change over time. The `location_name` and `location_description` fields provide human-readable information about each location, and are available in both English and French based on the `lang` query parameter.
#*
#* GeoJSON returns a FeatureCollection with one feature per row. Point coordinates are in longitude, latitude order, and the other fields are in properties. Rows without valid coordinates have null geometry. No matches return an empty FeatureCollection.
#*
#* @get /locations
#* @query lang:string("en") Language for location names and descriptions ("en" or "fr" or things this API recognizes and can coerce to "en" or "fr").
#* @query bbox:[string] Geographic bounding box in decimal degrees, ordered west,south,east,north. West greater than east crosses the antimeridian.
#* @query format:string Response format ("csv", "json", or "geojson"). If omitted, request JSON or GeoJSON with the Accept header (application/json or application/geo+json). The default is CSV.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  lang <- v2_validate_lang(
    v2_query_value(
      query,
      "lang",
      "en"
    )
  )
  if (is.null(lang)) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(
          "Invalid language parameter. Refer to the API documentation."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  bbox_filter <- v2_parse_bbox(query[["bbox"]])
  if (!is.null(bbox_filter$error)) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(bbox_filter$error),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  ctx <- v2_context_request(request)
  if (!is.null(ctx$error)) {
    return(v2_apply_response(ctx$error, response, request, query))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  metadata_view <- if (lang == "en") {
    "public.location_metadata_en"
  } else {
    "public.location_metadata_fr"
  }

  sql <- sprintf("SELECT lm.* FROM %s lm", metadata_view)
  query_params <- list()
  if (!is.null(bbox_filter$bounds)) {
    bbox_sql <- v2_bbox_sql_filter(
      bbox_filter$bounds,
      "l.longitude",
      "l.latitude"
    )
    sql <- paste(
      sql,
      "JOIN public.locations l ON l.location_id = lm.location_id",
      "WHERE",
      bbox_sql$sql
    )
    query_params <- bbox_sql$params
  }
  sql <- paste(sql, "ORDER BY lm.location_id")

  out <- if (length(query_params) > 0L) {
    DBI::dbGetQuery(ctx$con, sql, params = query_params)
  } else {
    DBI::dbGetQuery(ctx$con, sql)
  }

  if (identical(v2_format(request, query), "geojson")) {
    return(v2_apply_response(v2_geojson_response(out), response))
  }

  if (nrow(out) == 0L) {
    return(v2_apply_response(
      v2_response(
        v2_error_df("No locations found in the database.", status = "info"),
        headers = list("X-Status" = "info")
      ),
      response,
      request,
      query
    ))
  }

  v2_serialize_tabular(
    out,
    request = request,
    response = response,
    query = query
  )
}

#* Return available timeseries and their metadata
#*
#* The returned `timeseries_id` value can be used in other API endpoints to filter results by timeseries, such as with the timeseries/measurements endpoint. `timeseries_id` values are unique and stable identifiers for each timeseries, and are not expected to change over time.
#*
#* @get /timeseries
#* @query lang:string("en") Language for timeseries names and descriptions ("en" or "fr" or things this API recognizes and can coerce to "en" or "fr").
#* @query location_id:string Location IDs to target, separated by commas (up to 100 IDs).
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  lang <- v2_validate_lang(
    v2_query_value(
      query,
      "lang",
      "en"
    )
  )
  if (is.null(lang)) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(
          "Invalid language parameter. Refer to the API documentation."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  location_filter <- v2_parse_id_csv(
    v2_query_value(query, "location_id"),
    "location_id"
  )
  if (!is.null(location_filter$error)) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(location_filter$error),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  budget <- api_request_budget(
    id_groups = list(location_id = location_filter$ids)
  )
  if (!budget$valid) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(budget$message),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  ctx <- v2_context_request(request)
  if (!is.null(ctx$error)) {
    return(v2_apply_response(ctx$error, response, request, query))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  filters <- character()

  if (length(location_filter$ids) > 0L) {
    filters <- c(
      filters,
      paste0(
        "ts.location_id IN (",
        paste(location_filter$ids, collapse = ","),
        ")"
      )
    )
  }
  visibility_sql <- if (length(filters) > 0L) {
    paste("WHERE", paste(filters, collapse = " AND "))
  } else {
    ""
  }

  compound_sql <- "
    SELECT
      m.timeseries_id,
      string_agg(
        m.member_alias,
        ',' ORDER BY m.member_priority, m.member_alias
      ) AS compound_member_aliases,
      string_agg(
        m.member_timeseries_id::text,
        ',' ORDER BY m.member_priority, m.member_alias
      ) AS compound_member_timeseries_ids,
      string_agg(
        m.member_priority::text,
        ',' ORDER BY m.member_priority, m.member_alias
      ) AS compound_member_priorities,
      string_agg(
        COALESCE(m.use_from::text, ''),
        ',' ORDER BY m.member_priority, m.member_alias
      ) AS compound_member_use_from,
      string_agg(
        COALESCE(m.use_to::text, ''),
        ',' ORDER BY m.member_priority, m.member_alias
      ) AS compound_member_use_to
    FROM continuous.timeseries_compound_members m
    GROUP BY m.timeseries_id
  "

  metadata_sql <- if (lang == "en") {
    "continuous.timeseries_metadata_en"
  } else {
    "continuous.timeseries_metadata_fr"
  }

  sql <- sprintf(
    "SELECT
       tm.*,
       ts.default_show,
       ts.active,
       ts.default_owner AS default_owner_organization_id,
       org.name AS default_owner,
       org.name_fr AS default_owner_fr,
       ts.timezone_daily_calc,
       ts.last_daily_calculation,
       ts.last_synchronize,
       ts.parameter_id,
       ts.matrix_state_id,
       ms.matrix_state_name,
       ms.matrix_state_name_fr,
      ts.sub_location_id,
       sl.sub_location_name,
       sl.sub_location_name_fr,
       tc.expression_sql AS compound_expression_sql,
       cm.compound_member_aliases,
       cm.compound_member_timeseries_ids,
       cm.compound_member_priorities,
       cm.compound_member_use_from,
       cm.compound_member_use_to
     FROM %s tm
     JOIN continuous.timeseries ts
       ON tm.timeseries_id = ts.timeseries_id
     LEFT JOIN public.organizations org
       ON ts.default_owner = org.organization_id
     LEFT JOIN public.matrix_states ms
       ON ts.matrix_state_id = ms.matrix_state_id
     LEFT JOIN public.sub_locations sl
       ON ts.sub_location_id = sl.sub_location_id
     LEFT JOIN continuous.timeseries_compounds tc
       ON ts.timeseries_id = tc.timeseries_id
     LEFT JOIN (%s) cm
       ON ts.timeseries_id = cm.timeseries_id
     %s
     ORDER BY tm.timeseries_id",
    metadata_sql,
    compound_sql,
    visibility_sql
  )

  out <- DBI::dbGetQuery(ctx$con, sql)

  if (nrow(out) == 0L) {
    return(v2_apply_response(
      v2_response(
        v2_error_df("No timeseries found in the database.", status = "info"),
        headers = list("X-Status" = "info")
      ),
      response,
      request,
      query
    ))
  }

  v2_serialize_tabular(
    out,
    request = request,
    response = response,
    query = query
  )
}

#* Return measurements for a timeseries
#*
#* Returns measurements for one or more timeseries, filtered by the specified start and end date/time range. The response includes measurement values, timestamps, and associated metadata such as grades, approvals, and qualifiers. The `limit` parameter controls the maximum number of records returned, with a default of 100000 and a maximum of 1000000; measurements are returned from earliest to most recent, allowing you to send follow-up queries if needed to fetch all measurements. The `modifiedSince` parameter can be used to return only measurements that have been changed since a specific date/time. The response format can be specified as either "csv" or "json", with "csv" being the default unless the request header specifies "Accept: application/json".
#*
#* Both corrected and uncorrected measurements are returned; where no corrections apply the two values will be the same.
#*
#* @get /timeseries/measurements
#* @query id:string* Timeseries IDs to target, separated by commas.
#* @query start:string* Start date/time, inclusive, in ISO 8601 format.
#* @query end:string End date/time, inclusive, in ISO 8601 format.
#* @query limit:integer(100000) Maximum number of records to return; capped at 1000000.
#* @query modifiedSince:string Only return measurements changed since this ISO 8601 date/time, including changes to corrections, grades, approvals, qualifiers, owners, and contributors.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  id <- v2_query_value(query, "id")
  if (is.null(id)) {
    return(v2_response(
      v2_error_df("Missing required 'id' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  start <- v2_query_value(query, "start")
  if (is.null(start)) {
    return(v2_response(
      v2_error_df("Missing required 'start' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  start <- v2_parse_datetime(start)
  if (is.null(start)) {
    return(v2_response(
      v2_error_df("Invalid 'start' parameter. Must be in ISO 8601 format."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  end <- v2_query_value(query, "end", Sys.time())
  end <- v2_parse_datetime(end)
  if (is.null(end)) {
    return(v2_response(
      v2_error_df("Invalid 'end' parameter. Must be in ISO 8601 format."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  modified_since <- v2_query_value(query, "modifiedSince")
  if (!is.null(modified_since)) {
    modified_since <- v2_parse_datetime(modified_since)
    if (is.null(modified_since)) {
      return(v2_response(
        v2_error_df(
          "Invalid 'modifiedSince' parameter. Must be in ISO 8601 format."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
  }

  ids <- v2_parse_integer_csv(id)
  if (length(ids) == 0L) {
    return(v2_response(
      v2_error_df(
        "Invalid 'id' parameter. Must contain at least one integer timeseries_id."
      ),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(id = ids),
    start = start,
    end = end,
    max_rows = 1000000L
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  lim <- budget$limit

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  measurement_join_sql <- "
    LEFT JOIN LATERAL (
      SELECT
        g.grade_type_id,
        g.grade_type_description
      FROM grade_ranges g
      WHERE g.timeseries_id = m.timeseries_id
        AND g.start_datetime <= m.datetime
        AND g.end_datetime >= m.datetime
      ORDER BY g.start_datetime DESC, g.grade_id DESC
      LIMIT 1
    ) grade ON TRUE
    LEFT JOIN LATERAL (
      SELECT
        a.approval_type_id,
        a.approval_type_description
      FROM approval_ranges a
      WHERE a.timeseries_id = m.timeseries_id
        AND a.start_datetime <= m.datetime
        AND a.end_datetime >= m.datetime
      ORDER BY a.start_datetime DESC, a.approval_id DESC
      LIMIT 1
    ) approval ON TRUE
    LEFT JOIN LATERAL (
      SELECT
        string_agg(
          q.qualifier_type_id::text,
          ',' ORDER BY q.qualifier_type_id
        ) AS qualifier_type_ids,
        string_agg(
          q.qualifier_type_description,
          ',' ORDER BY q.qualifier_type_id
        ) AS qualifier_type_descriptions
      FROM (
        SELECT DISTINCT ON (q.qualifier_type_id)
          q.qualifier_type_id,
          q.qualifier_type_description
        FROM qualifier_ranges q
        WHERE q.timeseries_id = m.timeseries_id
          AND q.start_datetime <= m.datetime
          AND q.end_datetime >= m.datetime
        ORDER BY q.qualifier_type_id, q.start_datetime DESC, q.qualifier_id DESC
      ) q
    ) qualifier ON TRUE
    LEFT JOIN LATERAL (
      SELECT o.owner_organization_id
      FROM owner_ranges o
      WHERE o.timeseries_id = m.timeseries_id
        AND o.start_datetime <= m.datetime
        AND o.end_datetime >= m.datetime
      ORDER BY o.start_datetime DESC, o.owner_id DESC
      LIMIT 1
    ) owner_range ON TRUE
    LEFT JOIN public.organizations owner_org
      ON owner_range.owner_organization_id = owner_org.organization_id
    LEFT JOIN LATERAL (
      SELECT c.contributor_organization_id
      FROM contributor_ranges c
      WHERE c.timeseries_id = m.timeseries_id
        AND c.start_datetime <= m.datetime
        AND c.end_datetime >= m.datetime
      ORDER BY c.start_datetime DESC, c.contributor_id DESC
      LIMIT 1
    ) contributor_range ON TRUE
    LEFT JOIN public.organizations contributor_org
      ON contributor_range.contributor_organization_id =
        contributor_org.organization_id
  "

  measurement_select_sql <- "
    SELECT
      m.timeseries_id,
      m.datetime,
      m.value_raw,
      m.value_corrected,
      m.period,
      m.imputed,
      m.created,
      m.modified,
      grade.grade_type_id,
      grade.grade_type_description,
      approval.approval_type_id,
      approval.approval_type_description,
      qualifier.qualifier_type_ids,
      qualifier.qualifier_type_descriptions,
      owner_range.owner_organization_id,
      owner_org.name AS owner,
      contributor_range.contributor_organization_id,
      contributor_org.name AS contributor
  "

  basic_modified_filter_sql <- ""
  compound_modified_filter_sql <- ""
  modified_ranges_cte_sql <- ""
  query_params <- list(start, end, lim)
  limit_param <- "$3"
  if (!is.null(modified_since)) {
    modified_ranges_cte_sql <- "
         modified_ranges AS MATERIALIZED (
           SELECT
             tt.root_timeseries_id AS timeseries_id,
             c.start_datetime,
             c.end_datetime
           FROM timeseries_tree tt
           JOIN continuous.corrections c
             ON c.timeseries_id = tt.source_timeseries_id
           WHERE c.start_datetime <= $2
             AND c.end_datetime >= $1
             AND (c.created >= $3 OR c.modified >= $3)

           UNION ALL

           SELECT st.timeseries_id, g.start_datetime, g.end_datetime
           FROM selected_timeseries st
           JOIN continuous.grades g USING (timeseries_id)
           WHERE g.start_datetime <= $2
             AND g.end_datetime >= $1
             AND (g.created >= $3 OR g.modified >= $3)

           UNION ALL

           SELECT st.timeseries_id, a.start_datetime, a.end_datetime
           FROM selected_timeseries st
           JOIN continuous.approvals a USING (timeseries_id)
           WHERE a.start_datetime <= $2
             AND a.end_datetime >= $1
             AND (a.created >= $3 OR a.modified >= $3)

           UNION ALL

           SELECT st.timeseries_id, q.start_datetime, q.end_datetime
           FROM selected_timeseries st
           JOIN continuous.qualifiers q USING (timeseries_id)
           WHERE q.start_datetime <= $2
             AND q.end_datetime >= $1
             AND (q.created >= $3 OR q.modified >= $3)

           UNION ALL

           SELECT st.timeseries_id, o.start_datetime, o.end_datetime
           FROM selected_timeseries st
           JOIN continuous.owners o USING (timeseries_id)
           WHERE o.start_datetime <= $2
             AND o.end_datetime >= $1
             AND (o.created >= $3 OR o.modified >= $3)

           UNION ALL

           SELECT st.timeseries_id, c.start_datetime, c.end_datetime
           FROM selected_timeseries st
           JOIN continuous.contributors c USING (timeseries_id)
           WHERE c.start_datetime <= $2
             AND c.end_datetime >= $1
             AND (c.created >= $3 OR c.modified >= $3)
         ),
    "
    basic_modified_filter_sql <- "
       AND (
         mc.created >= $3
         OR mc.modified >= $3
         OR EXISTS (
           SELECT 1
           FROM modified_ranges changed
           WHERE changed.timeseries_id = mc.timeseries_id
             AND changed.start_datetime <= mc.datetime
             AND changed.end_datetime >= mc.datetime
         )
       )"
    compound_modified_filter_sql <- "
       AND (
         source_stamp.created >= $3
         OR source_stamp.modified >= $3
         OR EXISTS (
           SELECT 1
           FROM modified_ranges changed
           WHERE changed.timeseries_id = m.timeseries_id
             AND changed.start_datetime <= m.datetime
             AND changed.end_datetime >= m.datetime
         )
       )"
    query_params <- list(start, end, modified_since, lim)
    limit_param <- "$4"
  }

  # For requests without modifiedSince, retain at most the earliest `lim`
  # observations from each basic timeseries before correction work. No single
  # timeseries can contribute more than `lim` rows to the globally earliest
  # `lim` rows. Keep modifiedSince requests unbounded here so changes on older
  # observations are not skipped before their timestamp filters are applied.
  basic_source_limit_sql <- if (is.null(modified_since)) {
    paste0(
      "\n          ORDER BY mc.datetime ASC\n          LIMIT ",
      limit_param
    )
  } else {
    ""
  }
  basic_measurement_source_sql <- if (is.null(modified_since)) {
    paste0(
      "
           JOIN LATERAL (
             SELECT
               mc.timeseries_id,
               mc.datetime,
               mc.value,
               mc.period,
               mc.imputed,
               mc.created,
               mc.modified
             FROM continuous.measurements_continuous mc
             WHERE mc.timeseries_id = st.timeseries_id
               AND mc.datetime >= $1
               AND mc.datetime <= $2",
      basic_source_limit_sql,
      "
           ) mc ON TRUE"
    )
  } else {
    "
           JOIN continuous.measurements_continuous mc
             ON st.timeseries_id = mc.timeseries_id"
  }
  basic_measurement_filter_sql <- if (is.null(modified_since)) {
    ""
  } else {
    paste0(
      "
             AND mc.datetime >= $1
             AND mc.datetime <= $2",
      basic_modified_filter_sql
    )
  }
  # Basic corrections change values, not the datetime/timeseries ordering keys.
  # Select the global earliest rows before applying them; modifiedSince filters
  # are applied in the source CTEs first. Compound rows keep their existing
  # corrected measurement function.
  # Apply common correction types set-wise and prefetch range metadata once per
  # request. This avoids per-row correction function calls and repeated RLS work.
  # timeseries_id is pasted into SQL only after conversion to integer.
  sql <- paste0(
    "WITH RECURSIVE requested_timeseries(timeseries_id) AS (
           SELECT unnest(ARRAY[",
    paste(ids, collapse = ","),
    "]::integer[])
         ),
         selected_timeseries AS MATERIALIZED (
           SELECT
             ts.timeseries_id,
             ts.timeseries_type
           FROM requested_timeseries r
           JOIN continuous.timeseries ts
             ON r.timeseries_id = ts.timeseries_id
         ),
         timeseries_tree(
           root_timeseries_id,
           source_timeseries_id,
           source_type,
           path
         ) AS (
           SELECT
             st.timeseries_id,
             st.timeseries_id,
             st.timeseries_type,
             ARRAY[st.timeseries_id]
           FROM selected_timeseries st

           UNION ALL

           SELECT
             tt.root_timeseries_id,
             cm.member_timeseries_id,
             member_ts.timeseries_type,
             tt.path || cm.member_timeseries_id
           FROM timeseries_tree tt
           JOIN continuous.timeseries_compound_members cm
             ON tt.source_timeseries_id = cm.timeseries_id
           JOIN continuous.timeseries member_ts
             ON cm.member_timeseries_id = member_ts.timeseries_id
           WHERE tt.source_type = 'compound'
             AND NOT cm.member_timeseries_id = ANY(tt.path)
         ),
         timeseries_sources AS (
           SELECT root_timeseries_id, source_timeseries_id
           FROM timeseries_tree
           WHERE source_type = 'basic'
         ),",
    modified_ranges_cte_sql,
    "
         grade_ranges AS MATERIALIZED (
           SELECT
             g.timeseries_id,
             g.start_datetime,
             g.end_datetime,
             g.grade_id,
             g.grade_type_id,
             gt.grade_type_description
           FROM selected_timeseries st
           JOIN continuous.grades g
             ON g.timeseries_id = st.timeseries_id
           LEFT JOIN public.grade_types gt
             ON g.grade_type_id = gt.grade_type_id
           WHERE g.start_datetime <= $2
             AND g.end_datetime >= $1
         ),
         approval_ranges AS MATERIALIZED (
           SELECT
             a.timeseries_id,
             a.start_datetime,
             a.end_datetime,
             a.approval_id,
             a.approval_type_id,
             at.approval_type_description
           FROM selected_timeseries st
           JOIN continuous.approvals a
             ON a.timeseries_id = st.timeseries_id
           LEFT JOIN public.approval_types at
             ON a.approval_type_id = at.approval_type_id
           WHERE a.start_datetime <= $2
             AND a.end_datetime >= $1
         ),
         qualifier_ranges AS MATERIALIZED (
           SELECT
             q.timeseries_id,
             q.start_datetime,
             q.end_datetime,
             q.qualifier_id,
             q.qualifier_type_id,
             qt.qualifier_type_description
           FROM selected_timeseries st
           JOIN continuous.qualifiers q
             ON q.timeseries_id = st.timeseries_id
           LEFT JOIN public.qualifier_types qt
             ON q.qualifier_type_id = qt.qualifier_type_id
           WHERE q.start_datetime <= $2
             AND q.end_datetime >= $1
         ),
         owner_ranges AS MATERIALIZED (
           SELECT
             o.timeseries_id,
             o.start_datetime,
             o.end_datetime,
             o.owner_id,
             o.organization_id AS owner_organization_id
           FROM selected_timeseries st
           JOIN continuous.owners o
             ON o.timeseries_id = st.timeseries_id
           WHERE o.start_datetime <= $2
             AND o.end_datetime >= $1
         ),
         contributor_ranges AS MATERIALIZED (
           SELECT
             c.timeseries_id,
             c.start_datetime,
             c.end_datetime,
             c.contributor_id,
             c.organization_id AS contributor_organization_id
           FROM selected_timeseries st
           JOIN continuous.contributors c
             ON c.timeseries_id = st.timeseries_id
           WHERE c.start_datetime <= $2
             AND c.end_datetime >= $1
         ),
         basic_slow_correction_timeseries AS MATERIALIZED (
           SELECT DISTINCT c.timeseries_id
           FROM selected_timeseries st
           JOIN continuous.corrections c
             ON c.timeseries_id = st.timeseries_id
           JOIN continuous.correction_types ct
             ON c.correction_type = ct.correction_type_id
           WHERE st.timeseries_type = 'basic'
             AND c.start_datetime <= $2
             AND c.end_datetime >= $1
             AND ct.correction_type NOT IN (
               'delete',
               'trim',
               'offset linear',
               'offset two-point',
               'scale',
               'drift linear'
             )
         ),
         basic_measurements_fast AS MATERIALIZED (
           SELECT
             mc.timeseries_id,
             mc.datetime,
             mc.value AS value_raw,
             mc.value AS value_corrected,
             mc.period,
             mc.imputed,
             mc.created,
             mc.modified
           FROM selected_timeseries st",
    basic_measurement_source_sql,
    "
           LEFT JOIN basic_slow_correction_timeseries slow
             ON slow.timeseries_id = st.timeseries_id
           WHERE st.timeseries_type = 'basic'
             AND slow.timeseries_id IS NULL",
    basic_measurement_filter_sql,
    "
         ),
         basic_measurements_slow AS MATERIALIZED (
           SELECT
             mc.timeseries_id,
             mc.datetime,
             mc.value AS value_raw,
             mc.value AS value_corrected,
             mc.period,
             mc.imputed,
             mc.created,
             mc.modified
           FROM selected_timeseries st
           JOIN basic_slow_correction_timeseries slow
             ON slow.timeseries_id = st.timeseries_id",
    basic_measurement_source_sql,
    "
           WHERE st.timeseries_type = 'basic'",
    basic_measurement_filter_sql,
    "
         ),
         measurement_candidates AS MATERIALIZED (
           SELECT
             timeseries_id,
             datetime,
             value_raw,
             value_corrected,
             period,
             imputed,
             created,
             modified,
             'fast'::text AS correction_mode
           FROM basic_measurements_fast

           UNION ALL

           SELECT
             timeseries_id,
             datetime,
             value_raw,
             value_corrected,
             period,
             imputed,
             created,
             modified,
             'slow'::text AS correction_mode
           FROM basic_measurements_slow

           UNION ALL

           SELECT
             m.timeseries_id,
             m.datetime,
             m.value_raw,
             m.value_corrected,
             m.period,
             m.imputed,
             source_stamp.created,
             source_stamp.modified,
             'compound'::text AS correction_mode
           FROM selected_timeseries st
           JOIN LATERAL continuous.measurements_continuous_corrected(
             st.timeseries_id,
             $1,
             $2
           ) m ON TRUE
           LEFT JOIN LATERAL (
             SELECT
               MAX(mc.created) AS created,
               MAX(mc.modified) AS modified
             FROM timeseries_sources src
             JOIN continuous.measurements_continuous mc
               ON src.source_timeseries_id = mc.timeseries_id
              AND mc.datetime = m.datetime
             WHERE src.root_timeseries_id = m.timeseries_id
           ) source_stamp ON TRUE
           WHERE st.timeseries_type <> 'basic'",
    compound_modified_filter_sql,
    "
         ),
         limited_measurement_candidates AS MATERIALIZED (
           SELECT *
           FROM measurement_candidates
           ORDER BY datetime ASC, timeseries_id ASC
           LIMIT ",
    limit_param,
    "
         ),
         basic_corrections AS MATERIALIZED (
           SELECT
             c.timeseries_id,
             row_number() OVER (
               PARTITION BY c.timeseries_id
               ORDER BY ct.priority ASC, c.correction_id ASC
             ) AS correction_step,
             c.start_datetime,
             c.end_datetime,
             c.value1,
             c.value2,
             c.timestep_window,
             ct.correction_type
           FROM selected_timeseries st
           JOIN continuous.corrections c
             ON c.timeseries_id = st.timeseries_id
           JOIN continuous.correction_types ct
             ON c.correction_type = ct.correction_type_id
           LEFT JOIN basic_slow_correction_timeseries slow
             ON slow.timeseries_id = st.timeseries_id
           WHERE st.timeseries_type = 'basic'
             AND slow.timeseries_id IS NULL
             AND c.start_datetime <= $2
             AND c.end_datetime >= $1
         ),
         basic_correction_counts AS MATERIALIZED (
           SELECT
             timeseries_id,
             count(*)::integer AS correction_count
           FROM basic_corrections
           GROUP BY timeseries_id
         ),
         basic_corrected_recursive AS (
           SELECT
             0::integer AS correction_step,
             m.timeseries_id,
             m.datetime,
             m.value_raw,
             m.value_corrected,
             m.period,
             m.imputed,
             m.created,
             m.modified
           FROM limited_measurement_candidates m
           WHERE m.correction_mode = 'fast'

           UNION ALL

           SELECT
             c.correction_step::integer,
             r.timeseries_id,
             r.datetime,
             r.value_raw,
             CASE
               WHEN r.value_corrected IS NULL THEN NULL
               WHEN NOT (
                 c.start_datetime <= r.datetime
                 AND c.end_datetime >= r.datetime
               ) THEN r.value_corrected
               WHEN c.correction_type = 'delete' THEN NULL
               WHEN c.correction_type = 'trim' THEN
                 CASE
                   WHEN c.value1 IS NOT NULL
                     AND r.value_corrected < c.value1 THEN NULL
                   WHEN c.value2 IS NOT NULL
                     AND r.value_corrected > c.value2 THEN NULL
                   ELSE r.value_corrected
                 END
               WHEN c.correction_type = 'offset linear' THEN
                 r.value_corrected + c.value1
               WHEN c.correction_type = 'offset two-point' THEN
                 r.value_corrected + c.value1 + (
                   (c.value2 - c.value1) /
                   EXTRACT(EPOCH FROM (c.end_datetime - c.start_datetime)) *
                   EXTRACT(EPOCH FROM (r.datetime - c.start_datetime))
                 )
               WHEN c.correction_type = 'scale' THEN
                 r.value_corrected * (c.value1 / 100.0)
               WHEN c.correction_type = 'drift linear' THEN
                 r.value_corrected + (
                   c.value1 /
                   EXTRACT(EPOCH FROM c.timestep_window) *
                   EXTRACT(EPOCH FROM (r.datetime - c.start_datetime))
                 )
               ELSE r.value_corrected
             END AS value_corrected,
             r.period,
             r.imputed,
             r.created,
             r.modified
           FROM basic_corrected_recursive r
           JOIN basic_corrections c
             ON c.timeseries_id = r.timeseries_id
            AND c.correction_step = r.correction_step + 1
         ),
         basic_corrected_measurements AS MATERIALIZED (
           SELECT
             r.timeseries_id,
             r.datetime,
             r.value_raw,
             r.value_corrected,
             r.period,
             r.imputed,
             r.created,
             r.modified
           FROM basic_corrected_recursive r
           LEFT JOIN basic_correction_counts c
             ON c.timeseries_id = r.timeseries_id
           WHERE r.correction_step = COALESCE(c.correction_count, 0)
         ),
         measurement_rows AS MATERIALIZED (
           SELECT
             timeseries_id,
             datetime,
             value_raw,
             value_corrected,
             period,
             imputed,
             created,
             modified
           FROM basic_corrected_measurements

           UNION ALL

           SELECT
             m.timeseries_id,
             m.datetime,
             m.value_raw,
             continuous.apply_corrections(
               m.timeseries_id,
               m.datetime,
               m.value_raw
             ) AS value_corrected,
             m.period,
             m.imputed,
             m.created,
             m.modified
           FROM limited_measurement_candidates m
           WHERE m.correction_mode = 'slow'

           UNION ALL

           SELECT
             timeseries_id,
             datetime,
             value_raw,
             value_corrected,
             period,
             imputed,
             created,
             modified
           FROM limited_measurement_candidates
           WHERE correction_mode = 'compound'
         )
         ",
    measurement_select_sql,
    "
         FROM measurement_rows m",
    measurement_join_sql,
    "ORDER BY m.datetime ASC, m.timeseries_id ASC"
  )
  out <- DBI::dbGetQuery(
    ctx$con,
    sql,
    params = query_params
  )

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        "No measurements found for the specified timeseries and date range.",
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  )
}
#* @then
v2_finalize_tabular_response

#* Return daily calculated measurements for a timeseries
#*
#* Returns daily mean/max/min/median/meteorological mean measurements for one or more timeseries, with the type of statistic calculated dependent on the timeseries metadata, and historic range statistics if requested.
#*
#* @get /timeseries/measurementsDaily
#* @query id:string* Timeseries IDs to target, separated by commas.
#* @query start:string* Start date, inclusive, in ISO 8601 date format.
#* @query end:string End date, inclusive, in ISO 8601 date format.
#* @query limit:integer(100000) Maximum number of records to return; capped at 1000000.
#* @query modifiedSince:string Only return daily measurements created or modified since this ISO 8601 date/time.
#* @query stats:boolean(false) Include historical range statistics.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  id <- v2_query_value(query, "id")
  if (is.null(id)) {
    return(v2_response(
      v2_error_df("Missing required 'id' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  start <- v2_query_value(query, "start")
  if (is.null(start)) {
    return(v2_response(
      v2_error_df("Missing required 'start' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  start <- try(as.Date(start), silent = TRUE)
  if (inherits(start, "try-error") || is.na(start)) {
    return(v2_response(
      v2_error_df(
        "Invalid 'start' parameter. Must be in ISO 8601 date format."
      ),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  end <- try(as.Date(v2_query_value(query, "end", Sys.Date())), silent = TRUE)
  if (inherits(end, "try-error") || is.na(end)) {
    return(v2_response(
      v2_error_df("Invalid 'end' parameter. Must be in ISO 8601 date format."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  modified_since <- v2_query_value(query, "modifiedSince")
  if (!is.null(modified_since)) {
    modified_since <- v2_parse_datetime(modified_since)
    if (is.null(modified_since)) {
      return(v2_response(
        v2_error_df(
          "Invalid 'modifiedSince' parameter. Must be in ISO 8601 format."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
  }

  stats <- tolower(as.character(v2_query_value(query, "stats", "false")[[1L]]))
  if (!stats %in% c("true", "false")) {
    return(v2_response(
      v2_error_df("Invalid 'stats' parameter. Use 'true' or 'false'."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  include_stats <- identical(stats, "true")

  ids <- v2_parse_integer_csv(id)
  if (length(ids) == 0L) {
    return(v2_response(
      v2_error_df(
        "Invalid 'id' parameter. Must contain at least one integer timeseries_id."
      ),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(id = ids),
    start = start,
    end = end,
    max_rows = 1000000L
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  lim <- budget$limit

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  stats_select_sql <- ""
  if (include_stats) {
    thirty_year_columns <- c(
      "percent_historic_range_30yr",
      "max_30yr",
      "min_30yr",
      "q90_30yr",
      "q75_30yr",
      "q50_30yr",
      "q25_30yr",
      "q10_30yr",
      "mean_30yr",
      "doy_count_30yr"
    )
    available_columns <- DBI::dbGetQuery(
      ctx$con,
      "SELECT column_name
       FROM information_schema.columns
       WHERE table_schema = 'continuous'
         AND table_name = 'measurements_calculated_daily'"
    )$column_name
    thirty_year_select_sql <- if (
      all(thirty_year_columns %in% available_columns)
    ) {
      paste0(
        ",\n      m.",
        paste(thirty_year_columns, collapse = ",\n      m.")
      )
    } else {
      paste0(
        ",\n      NULL::numeric AS ",
        paste(
          thirty_year_columns[-length(thirty_year_columns)],
          collapse = ",\n      NULL::numeric AS "
        ),
        ",\n      NULL::integer AS doy_count_30yr"
      )
    }
    stats_select_sql <- paste0(
      ",
      m.percent_historic_range,
      m.max,
      m.min,
      m.q90,
      m.q75,
      m.q50,
      m.q25,
      m.q10,
      m.mean,
      m.doy_count",
      thirty_year_select_sql
    )
  }
  modified_filter_sql <- ""
  query_params <- list(
    start,
    end,
    lim
  )
  limit_param <- "$3"
  if (!is.null(modified_since)) {
    modified_filter_sql <- "
          AND (m.created >= $3 OR m.modified >= $3)"
    query_params <- list(
      start,
      end,
      modified_since,
      lim
    )
    limit_param <- "$4"
  }

  sql <- paste0(
    "WITH selected_timeseries AS MATERIALIZED (
       SELECT timeseries_id, timezone_daily_calc
       FROM continuous.timeseries
       WHERE timeseries_id = ANY(ARRAY[",
    paste(ids, collapse = ","),
    "]::integer[])
     ),
     limited_daily_rows AS MATERIALIZED (
       SELECT m.*
       FROM continuous.measurements_calculated_daily m
       JOIN selected_timeseries ts USING (timeseries_id)
       WHERE m.date BETWEEN $1::date AND $2::date",
    modified_filter_sql,
    "
       ORDER BY m.date ASC, m.timeseries_id ASC
       LIMIT ",
    limit_param,
    "
     )
     SELECT
       m.timeseries_id,
       m.date,
       ts.timezone_daily_calc AS day_timezone,
       m.value,
       m.imputed",
    stats_select_sql,
    "
     FROM limited_daily_rows m
     JOIN selected_timeseries ts USING (timeseries_id)
     ORDER BY m.date ASC, m.timeseries_id ASC"
  )
  out <- DBI::dbGetQuery(ctx$con, sql, params = query_params)

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        paste(
          "No daily measurements found for the specified timeseries and",
          "date range."
        ),
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  )
}
#* @then
v2_finalize_tabular_response

#* Return available parameters in the database
#*
#* Returns a list of parameters available in the database, including their names, descriptions, and units. Use this endpoint to retrieve metadata about the parameters that can be queried in other endpoints, such as `/samples` or `/timeseries/measurements`.
#*
#* @get /parameters
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  ctx <- v2_context_request(request)
  if (!is.null(ctx$error)) {
    return(v2_apply_response(ctx$error, response))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  unit_sql <- YGwater::ac_parameter_unit_select_sql(ctx$con, "p", "units")
  sql <- sprintf(
    "SELECT
       p.parameter_id,
       p.param_name,
       p.param_name_fr,
       p.description,
       p.description_fr,
       %s
     FROM public.parameters p
     ORDER BY p.parameter_id",
    unit_sql
  )

  out <- DBI::dbGetQuery(ctx$con, sql)

  if (nrow(out) == 0L) {
    return(v2_apply_response(
      v2_response(
        v2_error_df("No parameters found in the database.", status = "info"),
        headers = list("X-Status" = "info")
      ),
      response,
      request,
      query
    ))
  }

  v2_serialize_tabular(
    out,
    request = request,
    response = response,
    query = query
  )
}

#* Return grade types in the database
#*
#* Returns a list of grade types available in the database, including their codes, descriptions, and associated color codes. Use this endpoint to retrieve metadata about the grade types that can be assigned to measurements.
#*
#* @get /grades
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  out <- v2_lookup_query_request(
    request,
    response,
    query,
    "SELECT
       grade_type_id,
       grade_type_code,
       grade_type_description,
       grade_type_description_fr,
       color_code
     FROM public.grade_types
     ORDER BY grade_type_id",
    "No grade types found in the database."
  )
}

#* Return approval types in the database
#*
#* Returns a list of approval types available in the database, including their codes, descriptions, and associated color codes. Use this endpoint to retrieve metadata about the approval types that can be assigned to measurements.
#*
#* @get /approvals
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  out <- v2_lookup_query_request(
    request,
    response,
    query,
    "SELECT
       approval_type_id,
       approval_type_code,
       approval_type_description,
       approval_type_description_fr,
       color_code
     FROM public.approval_types
     ORDER BY approval_type_id",
    "No approval types found in the database."
  )
}

#* Return qualifier types in the database
#*
#* Returns a list of qualifier types available in the database, including their codes, descriptions, and associated color codes. Use this endpoint to retrieve metadata about the qualifier types that can be assigned to measurements.
#*
#* @get /qualifiers
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  out <- v2_lookup_query_request(
    request,
    response,
    query,
    "SELECT
       qualifier_type_id,
       qualifier_type_code,
       qualifier_type_description,
       qualifier_type_description_fr,
       color_code
     FROM public.qualifier_types
     ORDER BY qualifier_type_id",
    "No qualifier types found in the database."
  )
}

#* Return organizations in the database
#*
#* Returns a list of organizations available in the database, including their names, contact information, and notes. Use this endpoint to retrieve metadata about the organizations that can be associated with measurements, such as owners and contributors.
#*
#* @get /organizations
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  out <- v2_lookup_query_request(
    request,
    response,
    query,
    "SELECT
       organization_id,
       name,
       name_fr,
       contact_name,
       phone,
       email,
       note
     FROM public.organizations
     ORDER BY name, organization_id",
    "No organizations found in the database."
  )
}

#* Return borehole and well metadata
#*
#* The response includes each borehole's `location_id` when it is linked to a
#* monitoring location. Pass that ID as `locations` to `/samples` to get available water quality data (if available); to get
#* continuous data, match the `/timeseries` response on `location_id`, identify the timeseries of interest, and pass its `timeseries_id` to `timeseries/measurements`. `document_ids` can be used to retrieve related documents, such as driller's logs and stratigraphic logs, from `/documents`.
#*
#* GeoJSON returns a FeatureCollection with one feature per row. Point coordinates are in longitude, latitude order, and the other fields are in properties. Rows without valid coordinates have null geometry. No matches return an empty FeatureCollection.
#*
#* @get /boreholes
#* @query borehole_ids:string Borehole IDs to target, separated by commas (up to 100 IDs).
#* @query well_ids:string Well IDs to target, separated by commas (up to 100 IDs).
#* @query location_ids:string Linked monitoring location IDs to target, separated by commas (up to 100 IDs).
#* @query isWell:boolean Filter to boreholes with wells (`true`) or without wells (`false`). Omit to return both.
#* @query isMonitored:boolean Filter to boreholes with a linked `location_id` (`true`) or without one (`false`). Omit to return both.
#* @query bbox:[string] Geographic bounding box in decimal degrees, ordered west,south,east,north. West greater than east crosses the antimeridian.
#* @query limit:integer(100000) Maximum number of records to return; capped at 100000.
#* @query format:string Response format ("csv", "json", or "geojson"). If omitted, request JSON or GeoJSON with the Accept header (application/json or application/geo+json). The default is CSV.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  borehole_filter <- v2_parse_id_csv(
    v2_query_value(query, "borehole_ids"),
    "borehole_ids"
  )
  well_filter <- v2_parse_id_csv(
    v2_query_value(query, "well_ids"),
    "well_ids"
  )
  location_filter <- v2_parse_id_csv(
    v2_query_value(query, "location_ids"),
    "location_ids"
  )
  is_well_filter <- v2_parse_optional_logical(
    v2_query_value(query, "isWell"),
    "isWell"
  )
  is_monitored_filter <- v2_parse_optional_logical(
    v2_query_value(query, "isMonitored"),
    "isMonitored"
  )
  bbox_filter <- v2_parse_bbox(query[["bbox"]])

  for (parsed in list(
    borehole_filter,
    well_filter,
    location_filter,
    is_well_filter,
    is_monitored_filter,
    bbox_filter
  )) {
    if (!is.null(parsed$error)) {
      return(v2_response(
        v2_error_df(parsed$error),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(
      borehole_ids = borehole_filter$ids,
      well_ids = well_filter$ids,
      location_ids = location_filter$ids
    ),
    max_rows = 100000L
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  filters <- character()
  if (length(borehole_filter$ids) > 0L) {
    filters <- c(
      filters,
      paste0(
        "b.borehole_id IN (",
        paste(borehole_filter$ids, collapse = ","),
        ")"
      )
    )
  }
  if (length(well_filter$ids) > 0L) {
    filters <- c(
      filters,
      paste0("w.well_id IN (", paste(well_filter$ids, collapse = ","), ")")
    )
  }
  if (length(location_filter$ids) > 0L) {
    filters <- c(
      filters,
      paste0(
        "b.location_id IN (",
        paste(location_filter$ids, collapse = ","),
        ")"
      )
    )
  }
  if (!is.null(is_well_filter$value)) {
    filters <- c(
      filters,
      if (is_well_filter$value) {
        "w.well_id IS NOT NULL"
      } else {
        "w.well_id IS NULL"
      }
    )
  }
  if (!is.null(is_monitored_filter$value)) {
    filters <- c(
      filters,
      if (is_monitored_filter$value) {
        "b.location_id IS NOT NULL"
      } else {
        "b.location_id IS NULL"
      }
    )
  }

  query_params <- list()
  if (!is.null(bbox_filter$bounds)) {
    bbox_sql <- v2_bbox_sql_filter(
      bbox_filter$bounds,
      "b.longitude",
      "b.latitude"
    )
    filters <- c(
      filters,
      bbox_sql$sql
    )
    query_params <- bbox_sql$params
  }

  sql <- "
    SELECT
      b.borehole_id,
      b.borehole_name,
      b.location_id,
      document_links.document_ids,
      b.latitude,
      b.longitude,
      b.ground_elevation_m,
      b.elevation_source,
      b.completion_date,
      b.depth_m,
      b.bedrock_reached,
      b.depth_to_bedrock_m,
      b.driller_id,
      d.name AS driller_name,
      b.approval_type_id AS borehole_approval_type_id,
      ba.approval_type_description AS borehole_approval,
      b.borehole_purpose_id,
      bp.purpose_name AS borehole_purpose,
      b.notes AS borehole_notes,
      w.well_id,
      w.well_id IS NOT NULL AS is_well,
      w.well_name,
      w.approval_type_id AS well_approval_type_id,
      wa.approval_type_description AS well_approval,
      w.well_purpose_id,
      wp.purpose_name AS well_purpose,
      w.casing_material_id AS casing_material,
      w.casing_diameter_mm,
      w.casing_depth_to_m,
      w.stick_up_height_m,
      w.seal_diameter_mm,
      w.seal_depth_from_m,
      w.seal_depth_to_m,
      seal_material.material_name AS seal_material,
      w.screen_top_depth_m,
      w.screen_bottom_depth_m,
      screen_material.material_name AS screen_material,
      screen_type.type_name AS screen_type,
      w.static_water_level_m,
      w.estimated_yield_lps,
      w.notes AS well_notes
    FROM boreholes.boreholes b
    LEFT JOIN boreholes.wells w
      ON w.borehole_id = b.borehole_id
    LEFT JOIN boreholes.drillers d
      ON d.driller_id = b.driller_id
    LEFT JOIN boreholes.borehole_well_purposes bp
      ON bp.borehole_well_purpose_id = b.borehole_purpose_id
    LEFT JOIN boreholes.borehole_well_purposes wp
      ON wp.borehole_well_purpose_id = w.well_purpose_id
    LEFT JOIN boreholes.seal_materials seal_material
      ON seal_material.seal_material_id = w.seal_material_id
    LEFT JOIN boreholes.screen_materials screen_material
      ON screen_material.screen_material_id = w.screen_material_id
    LEFT JOIN boreholes.screen_types screen_type
      ON screen_type.screen_type_id = w.screen_type_id
    LEFT JOIN public.approval_types ba
      ON ba.approval_type_id = b.approval_type_id
    LEFT JOIN public.approval_types wa
      ON wa.approval_type_id = w.approval_type_id
    LEFT JOIN (
      SELECT
        bd.borehole_id,
        string_agg(d.document_id::text, ',' ORDER BY d.document_id)
          AS document_ids
      FROM boreholes.boreholes_documents bd
      JOIN files.documents d
        ON d.document_id = bd.document_id
      GROUP BY bd.borehole_id
    ) document_links
      ON document_links.borehole_id = b.borehole_id
  "
  if (length(filters) > 0L) {
    sql <- paste(sql, "WHERE", paste(filters, collapse = " AND "))
  }
  sql <- paste(
    sql,
    "ORDER BY b.borehole_id, w.well_id",
    "LIMIT",
    budget$limit
  )

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  out <- if (length(query_params) > 0L) {
    DBI::dbGetQuery(ctx$con, sql, params = query_params)
  } else {
    DBI::dbGetQuery(ctx$con, sql)
  }

  format <- tolower(v2_query_value(
    query,
    "format",
    v2_client_request_format(client_id) %||% "csv"
  ))
  if (format %in% c("json", "geojson")) {
    out$document_ids <- lapply(out$document_ids, function(ids) {
      if (is.na(ids) || !nzchar(ids)) {
        return(I(integer()))
      }
      I(as.integer(strsplit(ids, ",", fixed = TRUE)[[1L]]))
    })
  }

  if (identical(format, "geojson")) {
    return(v2_geojson_response(out))
  }

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        "No boreholes or wells found for the specified criteria.",
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  )
}
#* @then
v2_finalize_tabular_response

#* Return metadata for documents
#*
#* Use `/documents/download?document_id=...` to fetch a document stored in
#* AquaCache. Documents represented by a URL retain that URL in the metadata.
#*
#* @get /documents
#* @query document_ids:string Document IDs to target, separated by commas (up to 100 IDs).
#* @query limit:integer(100000) Maximum number of records to return; capped at 100000.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  document_filter <- v2_parse_id_csv(
    v2_query_value(query, "document_ids"),
    "document_ids"
  )
  if (!is.null(document_filter$error)) {
    return(v2_response(
      v2_error_df(document_filter$error),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(document_ids = document_filter$ids),
    max_rows = 100000L
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  sql <- "
    SELECT
      d.document_id,
      d.name,
      d.description,
      d.publish_date,
      d.url,
      d.format,
      d.document_type_id AS document_type_id,
      dt.document_type_en,
      dt.document_type_fr,
      d.owner AS owner_organization_id,
      owner.name AS owner,
      d.contributor AS contributor_organization_id,
      contributor.name AS contributor
    FROM files.documents d
    LEFT JOIN files.document_types dt
      ON dt.document_type_id = d.document_type_id
    LEFT JOIN public.organizations owner
      ON owner.organization_id = d.owner
    LEFT JOIN public.organizations contributor
      ON contributor.organization_id = d.contributor
  "
  if (length(document_filter$ids) > 0L) {
    sql <- paste(
      sql,
      paste0(
        "WHERE d.document_id IN (",
        paste(document_filter$ids, collapse = ","),
        ")"
      )
    )
  }
  sql <- paste(
    sql,
    "ORDER BY d.publish_date DESC NULLS LAST, d.document_id",
    "LIMIT",
    budget$limit
  )

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  out <- DBI::dbGetQuery(ctx$con, sql)
  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        "No documents found for the specified criteria.",
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  )
}
#* @then
v2_finalize_tabular_response

#* Download a document by its document ID
#*
#* Downloads files from from the AquaCache database. URL-only records are listed by `/documents` but do not have file bytes to download from the storage system.
#*
#* @get /documents/download
#* @query document_id:integer* AquaCache document ID.
#* @serializer application/octet-stream v2_binary_serializer()
#* @async
function(client_id, query) {
  download_error <- function(message, status = 400L, x_status = "error") {
    v2_response(
      message,
      status = status,
      headers = list(
        "X-Status" = x_status,
        "Content-Type" = "text/plain; charset=UTF-8"
      ),
      serialized = TRUE
    )
  }

  document_id <- v2_parse_id_csv(
    v2_query_value(query, "document_id"),
    "document_id"
  )
  if (!is.null(document_id$error)) {
    return(download_error(document_id$error))
  }
  if (length(document_id$ids) != 1L) {
    return(download_error("Provide exactly one 'document_id' value."))
  }

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(download_error(
      "Database connection failed, check your credentials.",
      status = 503L
    ))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  out <- DBI::dbGetQuery(
    ctx$con,
    "SELECT name, format, document
     FROM files.documents
     WHERE document_id = $1",
    params = list(document_id$ids[[1L]])
  )
  if (nrow(out) != 1L) {
    return(download_error(
      "Document was not found or is not accessible to these credentials.",
      status = 404L,
      x_status = "info"
    ))
  }

  document <- out$document[[1L]]
  if (is.list(document)) {
    document <- if (length(document) > 0L) document[[1L]] else raw(0)
  }
  if (is.character(document) && length(document) == 1L && nzchar(document)) {
    hex <- document[[1L]]
    if (startsWith(hex, "\\x")) {
      hex <- substring(hex, 3L)
    }
    if (grepl("^[0-9A-Fa-f]+$", hex) && (nchar(hex) %% 2L) == 0L) {
      starts <- seq.int(1L, nchar(hex), by = 2L)
      document <- as.raw(strtoi(
        substring(hex, starts, starts + 1L),
        base = 16L
      ))
    }
  }
  if (!is.raw(document) || length(document) == 0L) {
    return(download_error(
      "This document has no stored file content in AquaCache. Check its URL in /documents.",
      status = 404L,
      x_status = "info"
    ))
  }

  name <- as.character(out$name[[1L]] %||% "document")
  if (is.na(name) || !nzchar(name)) {
    name <- "document"
  }
  extension <- as.character(out$format[[1L]] %||% "")
  if (is.na(extension)) {
    extension <- ""
  }
  extension <- gsub("[^A-Za-z0-9._-]", "", trimws(extension))
  extension <- sub("^\\.+", "", extension)
  filename <- if (nzchar(extension)) {
    paste0(name, ".", extension)
  } else {
    name
  }
  filename <- gsub("[/\\\\]", "_", filename)
  filename <- gsub("[[:cntrl:]]", "_", filename)
  ascii_filename <- iconv(filename, to = "ASCII//TRANSLIT")
  if (is.na(ascii_filename) || !nzchar(ascii_filename)) {
    ascii_filename <- "document"
  }
  ascii_filename <- gsub("[^A-Za-z0-9._-]", "_", ascii_filename)
  encoded_filename <- utils::URLencode(enc2utf8(filename), reserved = TRUE)

  v2_response(
    document,
    headers = list(
      "Content-Type" = "application/octet-stream",
      "Content-Disposition" = sprintf(
        "attachment; filename=\"%s\"; filename*=UTF-8''%s",
        ascii_filename,
        encoded_filename
      ),
      "Cache-Control" = "no-store"
    ),
    serialized = TRUE
  )
}
#* @then
v2_finalize_response

#* Return sample metadata
#*
#* AquaCache samples are any point observations, such as field and laboratory water quality measurements, snowpack measurements, and other discrete observations. Each sample may have multiple results for different parameters. Use the `locations` and `parameters` query parameters to filter samples by their locations and measured parameters.
#*
#* @get /samples
#* @query start:string* Start date/time, inclusive, in ISO 8601 format.
#* @query end:string End date/time, inclusive, in ISO 8601 format.
#* @query locations:string Location IDs to target, separated by commas.
#* @query parameters:string Parameter IDs to target, separated by commas.
#* @query limit:integer(100000) Maximum number of records to return.
#* @query modifiedSince:string Only return samples created or modified since this ISO 8601 date/time.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  start <- v2_query_value(query, "start")
  if (is.null(start)) {
    return(v2_response(
      v2_error_df("Missing required 'start' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  start <- v2_parse_datetime(start)
  if (is.null(start)) {
    return(v2_response(
      v2_error_df("Invalid 'start' parameter. Must be in ISO 8601 format."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  end <- v2_query_value(query, "end", Sys.time())
  end <- v2_parse_datetime(end)
  if (is.null(end)) {
    return(v2_response(
      v2_error_df("Invalid 'end' parameter. Must be in ISO 8601 format."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  modified_since <- v2_query_value(query, "modifiedSince")
  if (!is.null(modified_since)) {
    modified_since <- v2_parse_datetime(modified_since)
    if (is.null(modified_since)) {
      return(v2_response(
        v2_error_df(
          "Invalid 'modifiedSince' parameter. Must be in ISO 8601 format."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
  }

  location_ids <- integer()
  parameter_ids <- integer()

  sql <- "SELECT
    sm.*
  FROM discrete.samples_metadata_en sm
  WHERE sm.datetime >= $1 AND sm.datetime <= $2"

  locations <- v2_query_value(query, "locations")
  if (!is.null(locations)) {
    location_ids <- v2_parse_integer_csv(locations)
    if (length(location_ids) == 0L) {
      return(v2_response(
        v2_error_df(
          "Invalid 'locations' parameter. Must contain integer location_id values."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
    sql <- paste0(
      sql,
      " AND sm.location_id IN (",
      paste(location_ids, collapse = ","),
      ")"
    )
  }

  parameters <- v2_query_value(query, "parameters")
  if (!is.null(parameters)) {
    parameter_ids <- v2_parse_integer_csv(parameters)
    if (length(parameter_ids) == 0L) {
      return(v2_response(
        v2_error_df(
          "Invalid 'parameters' parameter. Must contain integer parameter_id values."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
    sql <- paste0(
      sql,
      " AND EXISTS (
        SELECT 1
          FROM discrete.results r
          WHERE r.sample_id = sm.sample_id
            AND r.parameter_id IN (",
      paste(parameter_ids, collapse = ","),
      "))"
    )
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(
      locations = location_ids,
      parameters = parameter_ids
    ),
    start = start,
    end = end
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  lim <- budget$limit

  query_params <- list(start, end)
  limit_param <- "$3"
  if (!is.null(modified_since)) {
    sql <- paste0(
      sql,
      " AND (sm.created >= $3 OR sm.modified >= $3)"
    )
    query_params <- list(start, end, modified_since)
    limit_param <- "$4"
  }
  sql <- paste0(sql, " ORDER BY sm.datetime ASC LIMIT ", limit_param)
  query_params <- c(query_params, list(lim))

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  out <- DBI::dbGetQuery(ctx$con, sql, params = query_params)

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        "No samples found for the specified criteria.",
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  return(v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  ))
}
#* @then
v2_finalize_tabular_response

#* Return sample results
#*
#* Returns results for the specified sample IDs and parameters. Each row represents a single result for a specific parameter in a sample. Use the `samples` endpoint to retrieve sample metadata, including the `sample_id` values needed to query this endpoint. Use POST /samples/results if the number of sample_ids requested results in an excessively long URL.
#*
#* @get /samples/results
#* @query sample_ids:string* Up to 100000 sample IDs, separated by commas.
#* @query parameters:string Parameter IDs to target, separated by commas.
#* @query limit:integer(100000) Maximum number of records to return.
#* @query modifiedSince:string Only return results created or modified since this ISO 8601 date/time.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query) {
  v2_samples_results_response(
    client_id,
    query,
    v2_query_value(query, "sample_ids")
  )
}
#* @then
v2_finalize_tabular_response

#* Query sample results with a JSON body for large sample ID lists
#*
#* Use this POST form when the sample ID list would make a GET URL too long for GET /samples/results/.
#* It returns the same result rows and accepts `parameters`, `limit`,
#* `modifiedSince`, and `format` as query parameters, like GET /samples/results/.
#*
#* @post /samples/results
#* @parser json
#* @body sample_ids:[integer]* Up to 100000 sample IDs as a JSON array.
#* @query parameters:string Parameter IDs to target, separated by commas.
#* @query limit:integer(100000) Maximum number of records to return.
#* @query modifiedSince:string Only return results created or modified since this ISO 8601 date/time.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
#* @async
function(client_id, query, body) {
  v2_samples_results_response(
    client_id,
    query,
    body[["sample_ids"]]
  )
}
#* @then
v2_finalize_tabular_response

v2_samples_results_response <- function(client_id, query, sample_ids) {
  if (v2_query_missing(sample_ids)) {
    return(v2_response(
      v2_error_df("Missing required 'sample_ids' parameter."),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  sample_ids <- v2_parse_integer_csv(sample_ids)
  if (length(sample_ids) == 0L) {
    return(v2_response(
      v2_error_df(
        "Invalid 'sample_ids' parameter. Must contain integer sample_id values."
      ),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }

  parameter_ids <- integer()

  sql <- paste0(
    "SELECT
    r.*
  FROM discrete.results_metadata_en r
  WHERE r.sample_id IN (",
    paste(sample_ids, collapse = ","),
    ")"
  )

  parameters <- v2_query_value(query, "parameters")
  if (!is.null(parameters)) {
    parameter_ids <- v2_parse_integer_csv(parameters)
    if (length(parameter_ids) == 0L) {
      return(v2_response(
        v2_error_df(
          "Invalid 'parameters' parameter. Must contain integer parameter_id values."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
    sql <- paste0(
      sql,
      " AND r.parameter_id IN (",
      paste(parameter_ids, collapse = ","),
      ")"
    )
  }

  budget <- api_request_budget(
    limit = v2_query_value(query, "limit", "100000"),
    id_groups = list(
      sample_ids = sample_ids,
      parameters = parameter_ids
    ),
    max_ids = 100000L
  )
  if (!budget$valid) {
    return(v2_response(
      v2_error_df(budget$message),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  lim <- budget$limit

  modified_since <- v2_query_value(query, "modifiedSince")
  if (!is.null(modified_since)) {
    modified_since <- v2_parse_datetime(modified_since)
    if (is.null(modified_since)) {
      return(v2_response(
        v2_error_df(
          "Invalid 'modifiedSince' parameter. Must be in ISO 8601 format."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ))
    }
    sql <- paste0(
      sql,
      " AND (r.created >= $1 OR r.modified >= $1)"
    )
  }
  limit_param <- if (is.null(modified_since)) "$1" else "$2"
  sql <- paste0(sql, " ORDER BY r.parameter_id LIMIT ", limit_param)

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)
  api_set_query_timeout(ctx$con)

  if (is.null(modified_since)) {
    out <- DBI::dbGetQuery(ctx$con, sql, params = list(lim))
  } else {
    out <- DBI::dbGetQuery(
      ctx$con,
      sql,
      params = list(modified_since, lim)
    )
  }

  if (nrow(out) == 0L) {
    return(v2_response(
      v2_error_df(
        "No results found for the specified sample ID and parameters.",
        status = "info"
      ),
      headers = list("X-Status" = "info")
    ))
  }

  return(v2_make_serialized_tabular_response(
    out,
    client_id = client_id,
    query = query
  ))
}

#* Return image(s)
#*
#* Returns image files stored in AquaCache for a specific location and time window. If only the `start` parameter is provided, the endpoint returns the single image closest to that timestamp. If both `start` and `end` are provided, all images within that time window are returned. If neither `start` nor `end` is provided, the most recent image(s) for the location are returned. Use the `image_type` parameter to filter by specific image types.
#*
#* @get /images/download
#* @query start:string Start timestamp in ISO 8601 format (example: 2026-06-01T14:30:00Z), or date only (YYYY-MM-DD) to select all images for that day.
#* @query end:string End timestamp in ISO 8601 format (example: 2026-06-01T15:30:00Z). Leave empty to download the single image closest to start. If both start and end are empty, the endpoint returns the most recent image(s) for the location.
#* @query location_name:string* Location name (case-insensitive exact match).
#* @query image_type:string Image type name (case-insensitive exact match). Optional.
#* @query limit:integer(1) Maximum number of images to return.
#* @serializer application/octet-stream v2_binary_serializer()
#* @async
function(client_id, query) {
  timestamp_example <- "2026-06-01T14:30:00Z"
  date_only_pattern <- "^\\d{4}-\\d{2}-\\d{2}$"
  download_error <- function(message, status = 400L, x_status = "error") {
    v2_response(
      message,
      status = status,
      headers = list(
        "X-Status" = x_status,
        "Content-Type" = "text/plain; charset=UTF-8"
      ),
      serialized = TRUE
    )
  }

  start_value <- v2_query_value(query, "start")
  end_value <- v2_query_value(query, "end")
  start_missing <- is.null(start_value)
  end_missing <- is.null(end_value)

  if (isTRUE(start_missing) && !isTRUE(end_missing)) {
    return(download_error(
      paste(
        "Missing required 'start' parameter when 'end' is provided.",
        "Example:",
        timestamp_example
      ),
      status = 400L
    ))
  }

  no_time_filter_mode <- isTRUE(start_missing) && isTRUE(end_missing)

  start_ts <- NULL
  start_is_day_only <- FALSE
  if (!isTRUE(start_missing)) {
    start_text <- trimws(start_value)
    start_is_day_only <- grepl(date_only_pattern, start_text)

    if (isTRUE(start_is_day_only)) {
      start_ts <- as.POSIXct(paste0(start_text, " 00:00:00"), tz = "UTC")
    } else {
      start_ts <- v2_parse_datetime(start_value)
    }

    if (is.null(start_ts) || is.na(start_ts)) {
      return(download_error(
        paste(
          "Invalid 'start' parameter.",
          "Must be ISO 8601 (for example:",
          timestamp_example,
          ") or date only (YYYY-MM-DD)."
        ),
        status = 400L
      ))
    }
  }

  end_ts <- NULL
  if (!end_missing) {
    end_text <- trimws(end_value)
    end_is_day_only <- grepl(date_only_pattern, end_text)

    if (isTRUE(end_is_day_only)) {
      end_ts <- as.POSIXct(paste0(end_text, " 23:59:59"), tz = "UTC")
    } else {
      end_ts <- v2_parse_datetime(end_value)
    }

    if (is.null(end_ts) || is.na(end_ts)) {
      return(download_error(
        paste(
          "Invalid 'end' parameter.",
          "Must be ISO 8601 (for example:",
          timestamp_example,
          ") or date only (YYYY-MM-DD)."
        ),
        status = 400L
      ))
    }

    if (end_ts < start_ts) {
      return(download_error(
        "Invalid time window: 'end' must be greater than or equal to 'start'.",
        status = 400L
      ))
    }

    # Normalize identical start/end to "end missing" so the endpoint
    # returns the single image nearest to start.
    if (isTRUE(as.numeric(end_ts) == as.numeric(start_ts))) {
      end_missing <- TRUE
      end_ts <- NULL
    }
  }

  day_window_mode <- !isTRUE(start_missing) &&
    isTRUE(start_is_day_only) &&
    isTRUE(end_missing)
  if (isTRUE(day_window_mode)) {
    end_missing <- FALSE
    end_ts <- start_ts + 24 * 60 * 60 - 1
  }

  location_name <- v2_query_value(query, "location_name")
  if (is.null(location_name) || !nzchar(trimws(location_name))) {
    return(download_error(
      "Missing required 'location_name' parameter.",
      status = 400L
    ))
  }

  image_type <- v2_query_value(query, "image_type")
  has_image_type <- !is.null(image_type) && nzchar(trimws(image_type))

  lim <- suppressWarnings(as.integer(v2_query_value(query, "limit", "1")))
  if (is.na(lim) || lim <= 0L) {
    lim <- 1L
  }
  lim <- min(lim, 500L)

  single_image_mode <-
    (!isTRUE(no_time_filter_mode) &&
      !isTRUE(day_window_mode) &&
      isTRUE(end_missing)) ||
    isTRUE(lim == 1L)

  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(ctx$error)
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  if (isTRUE(no_time_filter_mode)) {
    if (isTRUE(has_image_type)) {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE LOWER(COALESCE(l.name, '')) = LOWER($1)
        AND LOWER(COALESCE(it.image_type, '')) = LOWER($2)
      ORDER BY i.datetime DESC,
        i.image_id DESC
      LIMIT $3"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(
          trimws(location_name),
          trimws(image_type),
          as.integer(lim)
        )
      )
    } else {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE LOWER(COALESCE(l.name, '')) = LOWER($1)
      ORDER BY i.datetime DESC,
        i.image_id DESC
      LIMIT $2"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(trimws(location_name), as.integer(lim))
      )
    }
  } else if (isTRUE(end_missing)) {
    if (isTRUE(has_image_type)) {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE LOWER(COALESCE(l.name, '')) = LOWER($2)
        AND LOWER(COALESCE(it.image_type, '')) = LOWER($3)
      ORDER BY ABS(EXTRACT(EPOCH FROM (i.datetime - $1))),
        i.datetime DESC,
        i.image_id DESC
      LIMIT 1"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(start_ts, trimws(location_name), trimws(image_type))
      )
    } else {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE LOWER(COALESCE(l.name, '')) = LOWER($2)
      ORDER BY ABS(EXTRACT(EPOCH FROM (i.datetime - $1))),
        i.datetime DESC,
        i.image_id DESC
      LIMIT 1"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(start_ts, trimws(location_name))
      )
    }
  } else if (isTRUE(single_image_mode)) {
    if (isTRUE(has_image_type)) {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE i.datetime >= $1
        AND i.datetime <= $2
        AND LOWER(COALESCE(l.name, '')) = LOWER($3)
        AND LOWER(COALESCE(it.image_type, '')) = LOWER($4)
      ORDER BY ABS(EXTRACT(EPOCH FROM (i.datetime - $1))),
        i.datetime DESC,
        i.image_id DESC
      LIMIT 1"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(
          start_ts,
          end_ts,
          trimws(location_name),
          trimws(image_type)
        )
      )
    } else {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE i.datetime >= $1
        AND i.datetime <= $2
        AND LOWER(COALESCE(l.name, '')) = LOWER($3)
      ORDER BY ABS(EXTRACT(EPOCH FROM (i.datetime - $1))),
        i.datetime DESC,
        i.image_id DESC
      LIMIT 1"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(start_ts, end_ts, trimws(location_name))
      )
    }
  } else {
    if (isTRUE(has_image_type)) {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE i.datetime >= $1
        AND i.datetime <= $2
        AND LOWER(COALESCE(l.name, '')) = LOWER($3)
        AND LOWER(COALESCE(it.image_type, '')) = LOWER($4)
      ORDER BY i.datetime DESC, i.image_id DESC
      LIMIT $5"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(
          start_ts,
          end_ts,
          trimws(location_name),
          trimws(image_type),
          as.integer(lim)
        )
      )
    } else {
      sql <- "SELECT
        i.image_id,
        i.img_series_id,
        i.datetime,
        i.location_id,
        l.name AS location_name,
        l.name_fr AS location_name_fr,
        i.image_type_id AS image_type_id,
        it.image_type,
        i.format,
        i.file
      FROM files.images i
      LEFT JOIN public.locations l
        ON l.location_id = i.location_id
      LEFT JOIN files.image_types it
        ON it.image_type_id = i.image_type_id
      WHERE i.datetime >= $1
        AND i.datetime <= $2
        AND LOWER(COALESCE(l.name, '')) = LOWER($3)
      ORDER BY i.datetime DESC, i.image_id DESC
      LIMIT $4"

      out <- DBI::dbGetQuery(
        ctx$con,
        sql,
        params = list(start_ts, end_ts, trimws(location_name), as.integer(lim))
      )
    }
  }

  if (nrow(out) == 0L) {
    no_data_message <- if (isTRUE(no_time_filter_mode)) {
      "No images found for the specified location_name."
    } else if (isTRUE(day_window_mode)) {
      "No images found for the specified date and location_name."
    } else if (isTRUE(end_missing)) {
      "No images found near the specified start timestamp and location_name."
    } else {
      "No images found for the specified start/end window and location_name."
    }
    if (isTRUE(has_image_type)) {
      no_data_message <- paste(no_data_message, "Applied image_type filter.")
    }

    return(download_error(no_data_message, status = 404L, x_status = "info"))
  }

  image_datetimes <- suppressWarnings(as.POSIXct(out$datetime, tz = "UTC"))
  if (any(is.na(image_datetimes))) {
    return(download_error(
      paste(
        "Matched records contain invalid image timestamps in AquaCache.",
        "Please verify image datetime values before downloading."
      ),
      status = 422L
    ))
  }

  blob_to_raw <- function(blob) {
    if (is.null(blob)) {
      return(raw(0))
    }

    if (is.list(blob)) {
      if (length(blob) == 0L || is.null(blob[[1L]])) {
        return(raw(0))
      }
      blob <- blob[[1L]]
    }

    if (is.character(blob) && length(blob) == 1L && nzchar(blob)) {
      hex <- blob[[1L]]
      if (startsWith(hex, "\\x")) {
        hex <- substring(hex, 3L)
      }
      if (grepl("^[0-9A-Fa-f]+$", hex) && (nchar(hex) %% 2L) == 0L) {
        return(as.raw(strtoi(
          substring(
            hex,
            seq.int(1L, nchar(hex), by = 2L),
            seq.int(2L, nchar(hex), by = 2L)
          ),
          16L
        )))
      }
    }

    if (is.raw(blob)) {
      return(blob)
    }

    raw(0)
  }

  if (isTRUE(single_image_mode)) {
    img_raw <- blob_to_raw(out$file[[1L]])
    if (length(img_raw) == 0L) {
      return(download_error(
        "Image bytes are empty for the selected record.",
        status = 404L
      ))
    }

    file_stub <- sprintf(
      "image_%s_%s",
      out$image_id[[1L]],
      format(image_datetimes[[1L]], "%Y%m%dT%H%M%S", tz = "UTC")
    )

    return(v2_response(
      img_raw,
      headers = list(
        "Content-Type" = "image/jpeg",
        "Content-Disposition" = sprintf(
          "attachment; filename=\"%s.jpg\"",
          file_stub
        )
      ),
      serialized = TRUE
    ))
  }

  tmp_dir <- tempfile(pattern = "images_download_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  written_files <- character(0)
  for (i in seq_len(nrow(out))) {
    img_raw <- blob_to_raw(out$file[[i]])
    if (length(img_raw) == 0L) {
      next
    }

    ext <- tolower(trimws(as.character(out$format[[i]] %||% "jpg")))
    ext <- gsub("^\\.", "", ext)
    if (!nzchar(ext)) {
      ext <- "jpg"
    }

    file_name <- sprintf(
      "image_%s_%s.%s",
      out$image_id[[i]],
      format(image_datetimes[[i]], "%Y%m%dT%H%M%S", tz = "UTC"),
      ext
    )
    file_path <- file.path(tmp_dir, file_name)
    writeBin(img_raw, file_path)
    written_files <- c(written_files, file_path)
  }

  if (length(written_files) == 0L) {
    return(download_error(
      "No valid image bytes were available in the selected time window.",
      status = 404L
    ))
  }

  zip_path <- tempfile(pattern = "images_download_", fileext = ".zip")
  on.exit(unlink(zip_path, force = TRUE), add = TRUE)

  zip_built <- FALSE
  zip_error <- NULL
  has_zip_pkg <- requireNamespace("zip", quietly = TRUE)

  if (isTRUE(has_zip_pkg)) {
    zip_result <- try(
      zip::zipr(
        zipfile = zip_path,
        files = basename(written_files),
        root = tmp_dir
      ),
      silent = TRUE
    )

    zip_built <- file.exists(zip_path) && file.info(zip_path)$size > 0
    if (!zip_built && inherits(zip_result, "try-error")) {
      zip_error <- as.character(zip_result)
    }
  }

  if (!zip_built) {
    old_wd <- getwd()
    on.exit(setwd(old_wd), add = TRUE)
    setwd(tmp_dir)

    zip_status <- try(
      utils::zip(
        zipfile = zip_path,
        files = basename(written_files),
        flags = "-j"
      ),
      silent = TRUE
    )

    zip_built <- file.exists(zip_path) && file.info(zip_path)$size > 0
    if (!zip_built && inherits(zip_status, "try-error")) {
      zip_error <- as.character(zip_status)
    }
  }

  if (!zip_built) {
    zip_hint <- if (!isTRUE(has_zip_pkg) && !nzchar(Sys.which("zip"))) {
      "No zip backend is available (R package 'zip' or system zip utility)."
    } else {
      ""
    }
    return(download_error(
      paste(
        "Failed to build zip archive for selected images.",
        zip_hint,
        if (!is.null(zip_error)) paste("Details:", zip_error) else ""
      ),
      status = 500L
    ))
  }

  zip_raw <- readBin(zip_path, what = "raw", n = file.info(zip_path)$size)

  archive_stub <- sprintf(
    "images_%s_%s",
    format(start_ts, "%Y%m%dT%H%M%S", tz = "UTC"),
    format(end_ts, "%Y%m%dT%H%M%S", tz = "UTC")
  )

  v2_response(
    zip_raw,
    headers = list(
      "Content-Type" = "application/zip",
      "Content-Disposition" = sprintf(
        "attachment; filename=\"%s.zip\"",
        archive_stub
      )
    ),
    serialized = TRUE
  )
}
#* @then
v2_finalize_response

#* Return locations with recent images
#*
#* Returns the locations that have at least one image in AquaCache within the last `hours` hours (default 24). Use the returned `location_name` with `/images/download` to retrieve the images. Use the `image_type` parameter to filter by specific image types.
#*
#* @get /images/locations
#* @query hours:number(24) Look-back window in hours, counted back from the current time. Must be greater than 0 and at most 8760 (one year).
#* @query image_type:string Image type name (case-insensitive exact match). Optional.
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  hours <- suppressWarnings(as.numeric(v2_query_value(query, "hours", "24")))
  if (length(hours) != 1L || is.na(hours) || hours <= 0 || hours > 8760) {
    return(v2_apply_response(
      v2_response(
        v2_error_df(
          "Invalid 'hours' parameter. Must be a number greater than 0 and at most 8760."
        ),
        status = 400L,
        headers = list("X-Status" = "error")
      ),
      response,
      request,
      query
    ))
  }

  image_type <- v2_query_value(query, "image_type")
  has_image_type <- !is.null(image_type) && nzchar(trimws(image_type))

  ctx <- v2_context_request(request)
  if (!is.null(ctx$error)) {
    return(v2_apply_response(ctx$error, response, request, query))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  since_ts <- Sys.time() - hours * 60 * 60
  query_params <- list(since_ts)
  image_type_sql <- ""
  if (isTRUE(has_image_type)) {
    image_type_sql <- "AND LOWER(COALESCE(it.image_type, '')) = LOWER($2)"
    query_params <- c(query_params, list(trimws(image_type)))
  }

  sql <- sprintf(
    "SELECT
       l.location_id,
       l.location_code,
       l.name AS location_name,
       l.name_fr AS location_name_fr,
       COUNT(i.image_id)::integer AS image_count,
       MAX(i.datetime) AS latest_image_datetime
     FROM files.images i
     JOIN public.locations l
       ON l.location_id = i.location_id
     LEFT JOIN files.image_types it
       ON it.image_type_id = i.image_type_id
     WHERE i.datetime >= $1
       %s
     GROUP BY l.location_id, l.location_code, l.name, l.name_fr
     ORDER BY l.location_code, l.location_id",
    image_type_sql
  )

  out <- DBI::dbGetQuery(ctx$con, sql, params = query_params)

  if (nrow(out) == 0L) {
    no_data_message <- sprintf(
      "No locations with images in the last %s hours.",
      format(hours)
    )
    if (isTRUE(has_image_type)) {
      no_data_message <- paste(no_data_message, "Applied image_type filter.")
    }
    return(v2_apply_response(
      v2_response(
        v2_error_df(no_data_message, status = "info"),
        headers = list("X-Status" = "info")
      ),
      response,
      request,
      query
    ))
  }

  v2_serialize_tabular(
    out,
    request = request,
    response = response,
    query = query
  )
}

#* Return snow water equivalent map as a leaflet/HTML output
#*
#* @get /snow-bulletin/leaflet
#* @query year:integer Bulletin year.
#* @query month:integer Bulletin month.
#* @query statistic:string("relative_to_med") Statistic to display.
#* @query lang:string("en") Language for labels. "en" or "fr" or things this API recognizes and can coerce to "en" or "fr".
#* @query continuous:boolean(false) Consider continuous data for latest bulletin.
#* @query discrete:boolean(true) Consider discrete data for latest bulletin.
#* @serializer text/html v2_text_serializer()
#* @async
function(client_id, query) {
  ctx <- v2_context(client_id)
  if (!is.null(ctx$error)) {
    return(v2_response(
      "<p>Database connection failed, check your credentials.</p>",
      status = 503L
    ))
  }
  on.exit(DBI::dbDisconnect(ctx$con), add = TRUE)

  year_value <- v2_query_value(query, "year")
  month_value <- v2_query_value(query, "month")
  year_given <- !is.null(year_value)
  month_given <- !is.null(month_value)

  if (xor(year_given, month_given)) {
    return(v2_response(
      "<p>Both 'year' and 'month' must be provided together or not at all.</p>",
      status = 400L
    ))
  }

  if (year_given) {
    year <- suppressWarnings(as.integer(year_value))
    if (is.na(year)) {
      return(v2_response("<p>Invalid 'year' parameter.</p>", status = 400L))
    }
  } else {
    continuous <- v2_parse_logical(v2_query_value(query, "continuous"), FALSE)
    discrete <- v2_parse_logical(v2_query_value(query, "discrete"), TRUE)

    if (discrete) {
      year_disc <- DBI::dbGetQuery(
        ctx$con,
        "
      SELECT MAX(EXTRACT(YEAR FROM s.target_datetime)) AS latest_year
      FROM discrete.samples s
      JOIN discrete.results r ON s.sample_id = r.sample_id
      WHERE r.parameter_id = (
          SELECT parameter_id
          FROM public.parameters
          WHERE param_name = 'snow water equivalent'
        )
        AND r.result IS NOT NULL
        AND DATE(s.target_datetime) >= DATE('1990-10-01')"
      )[1L, 1L]
    } else {
      year_disc <- NA
    }

    if (continuous) {
      year_cont <- DBI::dbGetQuery(
        ctx$con,
        "
      SELECT MAX(EXTRACT(YEAR FROM m.date)) AS latest_year
      FROM continuous.measurements_calculated_daily_corrected m
      JOIN continuous.timeseries t ON m.timeseries_id = t.timeseries_id
      WHERE t.parameter_id = (
          SELECT parameter_id
          FROM public.parameters
          WHERE param_name = 'snow water equivalent'
        )
        AND DATE(m.date) >= DATE('1990-10-01')"
      )[1L, 1L]
    } else {
      year_cont <- NA
    }

    if (all(is.na(c(year_disc, year_cont)))) {
      year <- NULL
    } else {
      year <- max(c(year_disc, year_cont), na.rm = TRUE)
    }
  }

  if (month_given) {
    month <- suppressWarnings(as.integer(month_value))
    if (is.na(month) || month < 1L || month > 12L) {
      return(v2_response(
        "<p>Invalid 'month' parameter. Use 1-12.</p>",
        status = 400L
      ))
    }
  } else if (!is.null(year)) {
    continuous <- v2_parse_logical(v2_query_value(query, "continuous"), FALSE)
    discrete <- v2_parse_logical(v2_query_value(query, "discrete"), TRUE)

    if (discrete) {
      month_disc <- DBI::dbGetQuery(
        ctx$con,
        "
      SELECT MAX(EXTRACT(MONTH FROM s.target_datetime)) AS latest_month
      FROM discrete.samples s
      JOIN discrete.results r ON s.sample_id = r.sample_id
      WHERE r.parameter_id = (
          SELECT parameter_id
          FROM public.parameters
          WHERE param_name = 'snow water equivalent'
        )
        AND r.result IS NOT NULL
        AND DATE(s.target_datetime) >= DATE('1990-10-01')
        AND EXTRACT(YEAR FROM s.target_datetime) = $1",
        params = list(year)
      )[1L, 1L]
    } else {
      month_disc <- NA
    }

    if (continuous) {
      month_cont <- DBI::dbGetQuery(
        ctx$con,
        "
      SELECT MAX(EXTRACT(MONTH FROM date)) AS latest_month
      FROM continuous.measurements_calculated_daily_corrected m
      JOIN continuous.timeseries t ON m.timeseries_id = t.timeseries_id
      WHERE t.parameter_id = (
          SELECT parameter_id
          FROM public.parameters
          WHERE param_name = 'snow water equivalent'
        )
        AND DATE(date) >= DATE('1990-10-01')
        AND EXTRACT(YEAR FROM date) = $1",
        params = list(year)
      )[1L, 1L]
    } else {
      month_cont <- NA
    }

    if (all(is.na(c(month_disc, month_cont)))) {
      month <- NULL
    } else {
      month <- max(c(month_disc, month_cont), na.rm = TRUE)
    }
  } else {
    month <- NULL
  }

  statistic <- v2_query_value(query, "statistic", "relative_to_med")

  lang <- v2_validate_lang(
    v2_query_value(
      query,
      "lang",
      "en"
    )
  )
  if (is.null(lang)) {
    return(v2_response(
      v2_error_df(
        "Invalid language parameter. Refer to the API documentation."
      ),
      status = 400L,
      headers = list("X-Status" = "error")
    ))
  }
  language <- lengthenLanguage(lang)

  continuous <- v2_parse_logical(v2_query_value(query, "continuous"), FALSE)
  discrete <- v2_parse_logical(v2_query_value(query, "discrete"), TRUE)
  latest_stamp <- v2_snowbull_stamp(ctx$con, year, month, continuous, discrete)

  if (v2_request_cache_allowed(ctx$credentials)) {
    map_payload <- v2_snowbull_leaflet_cached(
      stamp = latest_stamp,
      year = year,
      month = month,
      statistic = statistic,
      language = language,
      param_name = "snow water equivalent",
      con = ctx$con
    )
  } else {
    map_payload <- YGwater:::create_snowbull_leaflet_html(
      year = year,
      month = month,
      param_name = "snow water equivalent",
      statistic = statistic,
      language = language,
      con = ctx$con
    )
  }

  headers <- list(
    "X-Map-Year" = as.character(map_payload$year),
    "X-Map-Month" = as.character(map_payload$month)
  )

  if (!v2_request_cache_allowed(ctx$credentials)) {
    headers[["Cache-Control"]] <- "no-store"
  }

  v2_response(map_payload$html, headers = headers)
}
#* @then
v2_finalize_response

#* Return basic snow survey data
#* @get /snow-survey/data
#* @serializer text/csv v2_text_serializer()
#* @async
function(client_id, query) {
  v2_snow_info_endpoint(
    client_id,
    output = "measurements",
    complete_yrs = FALSE,
    stats = FALSE
  )
}
#* @then
v2_finalize_response

#* Return basic snow survey metadata
#* @get /snow-survey/metadata
#* @serializer text/csv v2_text_serializer()
#* @async
function(client_id, query) {
  v2_snow_info_endpoint(
    client_id,
    output = "locations",
    complete_yrs = FALSE,
    stats = FALSE
  )
}
#* @then
v2_finalize_response

#* Return snow survey statistics
#* @get /snow-survey/stats
#* @serializer text/csv v2_text_serializer()
#* @async
function(client_id, query) {
  v2_snow_info_endpoint(
    client_id,
    output = "stats",
    complete_yrs = TRUE,
    stats = TRUE
  )
}
#* @then
v2_finalize_response

#* Return basic snow survey trends
#* @get /snow-survey/trends
#* @serializer text/csv v2_text_serializer()
#* @async
function(client_id, query) {
  v2_snow_info_endpoint(
    client_id,
    output = "trends",
    complete_yrs = TRUE,
    stats = TRUE
  )
}
#* @then
v2_finalize_response

#* Return CSW layer data to drive Yukon Flood Hub maps
#*
#* Returns a CSV or JSON table of CSW layer data for use in Yukon Flood Hub maps. The data is derived from the public.get_csw_layer() database function. This endpoint is likely not useful for most users, but is provided to support Yukon Flood Hub map functionality.
#*
#* @get /csw-layer
#* @query format:string Response format: "csv" or "json". Defaults to "csv" unless Accept: application/json is sent in the request header.
#* @serializer text/plain v2_identity_serializer()
function(request, response, query) {
  v2_lookup_query_request(
    request,
    response,
    query,
    "SELECT * FROM public.get_csw_layer()",
    "No CSW layer data found in the database."
  )
}
