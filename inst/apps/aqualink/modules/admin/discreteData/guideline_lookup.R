# Keep the published decimal text for PostgreSQL numeric literals.
guideline_lookup_number <- function(value, label, optional = FALSE) {
  value <- trimws(value)
  if (optional && !nzchar(value)) {
    return("")
  }
  number <- "^[+-]?(?:[0-9]{1,3}(?:,[0-9]{3})+(?:\\.[0-9]*)?|[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$"
  if (
    !grepl(number, value, perl = TRUE) ||
      !is.finite(as.numeric(gsub(",", "", value, fixed = TRUE)))
  ) {
    stop(label, " must be a finite number.", call. = FALSE)
  }
  gsub(",", "", value, fixed = TRUE)
}

# Use the same editable text and parser for uploaded CSVs and pasted cells.
read_guideline_lookup_csv <- function(path) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  if (any(!validUTF8(lines))) {
    lines <- iconv(lines, from = "CP1252", to = "UTF-8")
  }
  if (!length(lines) || anyNA(lines)) {
    stop(
      "The CSV is empty or uses an unsupported text encoding.",
      call. = FALSE
    )
  }
  lines[1L] <- sub("^\ufeff", "", lines[1L])
  csv <- textConnection(lines, encoding = "UTF-8")
  on.exit(close(csv))
  cells <- utils::read.csv(
    csv,
    header = FALSE,
    colClasses = "character",
    encoding = "UTF-8",
    na.strings = NULL,
    fill = FALSE,
    blank.lines.skip = TRUE
  )
  if (
    anyNA(cells) || any(grepl("[\t\r\n]", unlist(cells, use.names = FALSE)))
  ) {
    stop(
      "CSV cells must fit on one line and cannot contain tabs.",
      call. = FALSE
    )
  }
  paste(apply(cells, 1L, paste, collapse = "\t"), collapse = "\n")
}

# Convert the pasted spreadsheet to one row per threshold. Column headings
# and other display text never become SQL identifiers.
parse_guideline_lookup <- function(pasted, layout) {
  lines <- strsplit(sub("^\ufeff", "", pasted), "\\r\\n|\\n|\\r", perl = TRUE)[[
    1
  ]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2L) {
    stop(
      "Paste a tab-separated header and at least one data row.",
      call. = FALSE
    )
  }
  rows <- lapply(lines, function(line) {
    fields <- strsplit(paste0(line, "\t."), "\t", fixed = TRUE)[[1]]
    trimws(fields[-length(fields)])
  })
  widths <- lengths(rows)
  if (any(widths != widths[1L])) {
    stop("Each pasted row must have the same number of columns.", call. = FALSE)
  }
  table <- do.call(rbind, rows[-1L])
  if (identical(layout, "grid") && widths[1L] >= 2L) {
    cells <- cbind(
      rep(table[, 1L], each = ncol(table) - 1L),
      rep(rows[[1L]][-1L], times = nrow(table)),
      as.vector(t(table[, -1L, drop = FALSE]))
    )
    return(list(table = table, header = rows[[1L]], cells = cells))
  }
  if (
    (identical(layout, "bands") && widths[1L] == 2L) ||
      (identical(layout, "rows") && widths[1L] >= 2L)
  ) {
    return(list(table = table, header = rows[[1L]], cells = table))
  }
  stop(
    "Paste the input columns followed by one threshold column.",
    call. = FALSE
  )
}

# Compile one row of sample chemistry and a VALUES relation. The inner
# aggregate always produces one row, including when no threshold matches.
guideline_lookup_sql <- function(cells, axes, input_sql, factor = "1") {
  n_axes <- length(axes)
  if (ncol(cells) != n_axes + 1L || length(input_sql) != n_axes) {
    stop("Map every lookup axis to a Rule input.", call. = FALSE)
  }
  factor <- guideline_lookup_number(factor, "Threshold multiplier")
  if (as.numeric(factor) <= 0) {
    stop("Threshold multiplier must be positive.", call. = FALSE)
  }
  limits <- vapply(
    seq_len(nrow(cells)),
    function(i) {
      guideline_lookup_number(cells[i, n_axes + 1L], paste("Threshold", i))
    },
    character(1)
  )
  literals <- matrix("", nrow(cells), n_axes)
  cell_keys <- literals
  domain <- character()
  matches <- character(n_axes)
  resolved_inputs <- character(n_axes)
  key_counts <- integer(n_axes)

  for (i in seq_len(n_axes)) {
    axis <- axes[[i]]
    input <- paste0("axis_", i)
    key <- paste0("key_", i)
    label <- paste("Axis", i)
    headers <- unique(cells[, i])
    header_labels <- paste0(label, " key '", headers, "'")
    mapping <- match(cells[, i], headers)
    if (!axis$method %in% c("range", "floor", "exact", "adjacent_min")) {
      stop(label, " needs a lookup method.", call. = FALSE)
    }
    minimum <- guideline_lookup_number(
      axis$minimum,
      paste(label, "minimum"),
      TRUE
    )
    maximum <- guideline_lookup_number(
      axis$maximum,
      paste(label, "maximum"),
      TRUE
    )
    default <- guideline_lookup_number(
      axis$default,
      paste(label, "default"),
      TRUE
    )
    if (
      nzchar(minimum) &&
        nzchar(maximum) &&
        as.numeric(minimum) > as.numeric(maximum)
    ) {
      stop(label, " minimum exceeds its maximum.", call. = FALSE)
    }
    if (
      nzchar(default) &&
        ((nzchar(minimum) && as.numeric(default) < as.numeric(minimum)) ||
          (nzchar(maximum) && as.numeric(default) > as.numeric(maximum)))
    ) {
      stop(label, " default is outside its domain.", call. = FALSE)
    }
    resolved_inputs[i] <- if (nzchar(default)) {
      sprintf("COALESCE(%s, %s::numeric) AS %s", input, default, input)
    } else {
      input
    }
    if (nzchar(minimum)) {
      domain <- c(domain, sprintf("s.%s >= %s::numeric", input, minimum))
    }
    if (nzchar(maximum)) {
      domain <- c(domain, sprintf("s.%s <= %s::numeric", input, maximum))
    }

    # A dash-separated label is interpreted as a breakpoint only when the
    # author chooses that policy. Ranges use explicit inclusive/exclusive ends.
    headers <- gsub("\u2265", ">=", headers, fixed = TRUE)
    headers <- gsub("\u2264", "<=", headers, fixed = TRUE)
    if (identical(axis$method, "range")) {
      bounds <- lapply(seq_along(headers), function(j) {
        h <- headers[j]
        if (grepl("^(<=|>=|<|>)", h)) {
          op <- sub("^(<=|>=|<|>).*", "\\1", h)
          endpoint <- guideline_lookup_number(
            substring(h, nchar(op) + 1L),
            header_labels[j]
          )
          h <- switch(
            op,
            "<" = paste0("(,", endpoint, ")"),
            "<=" = paste0("(,", endpoint, "]"),
            ">" = paste0("(", endpoint, ",)"),
            ">=" = paste0("[", endpoint, ",)")
          )
        }
        parsed <- regmatches(
          h,
          regexec(
            "^([\\[(])([^,]*),([^,]*)([)\\]])$",
            h,
            perl = TRUE
          )
        )[[1]]
        if (!length(parsed)) {
          stop(
            header_labels[j],
            " must be a range such as [25,50) or >=50.",
            call. = FALSE
          )
        }
        lower <- guideline_lookup_number(parsed[3L], header_labels[j], TRUE)
        upper <- guideline_lookup_number(parsed[4L], header_labels[j], TRUE)
        lo <- if (nzchar(lower)) as.numeric(lower) else -Inf
        hi <- if (nzchar(upper)) as.numeric(upper) else Inf
        include_lo <- is.finite(lo) && parsed[2L] == "["
        include_hi <- is.finite(hi) && parsed[5L] == "]"
        if (lo > hi || (lo == hi && !(include_lo && include_hi))) {
          stop(
            header_labels[j],
            " is an empty or reversed range.",
            call. = FALSE
          )
        }
        list(
          lo = lo,
          hi = hi,
          include_lo = include_lo,
          include_hi = include_hi,
          sql = sprintf(
            "'%s%s,%s%s'::numrange",
            if (include_lo) "[" else "(",
            lower,
            upper,
            if (include_hi) "]" else ")"
          )
        )
      })
      lower <- vapply(bounds, function(x) x$lo, numeric(1))
      upper <- vapply(bounds, function(x) x$hi, numeric(1))
      ordered <- order(lower, upper)
      for (j in seq_len(length(ordered) - 1L)) {
        a <- bounds[[ordered[j]]]
        b <- bounds[[ordered[j + 1L]]]
        if (a$hi > b$lo || (a$hi == b$lo && a$include_hi && b$include_lo)) {
          stop(label, " has overlapping ranges.", call. = FALSE)
        }
      }
      keys <- vapply(bounds, function(x) x$sql, character(1))
      matches[i] <- sprintf("g.%s @> s.%s", key, input)
    } else {
      if (identical(axis$method, "floor")) {
        headers <- sub("^>=\\s*", "", headers)
        headers <- gsub("\u2013", "~", headers, fixed = TRUE)
        headers <- gsub("\u2014", "~", headers, fixed = TRUE)
        for (j in which(grepl("~|[[:blank:]]+-[[:blank:]]+", headers))) {
          endpoints <- strsplit(headers[j], "~|[[:blank:]]+-[[:blank:]]+")[[1]]
          if (length(endpoints) != 2L) {
            stop(
              header_labels[j],
              " must have two numeric endpoints.",
              call. = FALSE
            )
          }
          endpoints <- vapply(
            endpoints,
            guideline_lookup_number,
            character(1),
            label = header_labels[j]
          )
          if (as.numeric(endpoints[1L]) > as.numeric(endpoints[2L])) {
            stop(header_labels[j], " has reversed endpoints.", call. = FALSE)
          }
          headers[j] <- endpoints[1L]
        }
      }
      keys <- vapply(
        seq_along(headers),
        function(j) {
          guideline_lookup_number(headers[j], header_labels[j])
        },
        character(1)
      )
      if (anyDuplicated(as.numeric(keys))) {
        stop(
          label,
          " has repeated numeric keys. Use the same label for each repeated key.",
          call. = FALSE
        )
      }
      lower_key <- sprintf(
        "(SELECT max(%s) FROM lookup_cells WHERE %s <= s.%s)",
        key,
        key,
        input
      )
      matches[i] <- switch(
        axis$method,
        exact = sprintf("g.%s = s.%s", key, input),
        floor = sprintf("g.%s = %s", key, lower_key),
        adjacent_min = sprintf(
          "g.%s IN (%s, (SELECT min(%s) FROM lookup_cells WHERE %s >= s.%s))",
          key,
          lower_key,
          key,
          key,
          input
        )
      )
      if (identical(axis$method, "adjacent_min")) {
        endpoints <- keys[order(as.numeric(keys))]
        domain <- c(
          domain,
          sprintf(
            "s.%s BETWEEN %s::numeric AND %s::numeric",
            input,
            endpoints[1L],
            endpoints[length(endpoints)]
          )
        )
      }
      keys <- paste0(keys, "::numeric")
    }
    literals[, i] <- keys[mapping]
    cell_keys[, i] <- mapping
    key_counts[i] <- length(keys)
  }
  if (anyDuplicated(as.data.frame(cell_keys))) {
    stop("A combination of lookup keys appears more than once.", call. = FALSE)
  }
  if (
    any(vapply(
      axes,
      function(axis) axis$method == "adjacent_min",
      logical(1)
    )) &&
      prod(key_counts) != nrow(cells)
  ) {
    stop(
      "Taking the lower adjacent threshold requires a complete grid.",
      call. = FALSE
    )
  }
  rows <- apply(
    cbind(literals, paste0(limits, "::numeric")),
    1L,
    paste,
    collapse = ", "
  )
  paste0(
    "WITH sample_chemistry AS (\n  SELECT\n    ",
    paste(input_sql, collapse = ",\n    "),
    "\n),\nlookup_inputs AS (\n  SELECT ",
    paste(resolved_inputs, collapse = ", "),
    "\n  FROM sample_chemistry\n),\nlookup_cells(",
    paste(c(paste0("key_", seq_len(n_axes)), "threshold"), collapse = ", "),
    ") AS (\n  VALUES\n    (",
    paste(rows, collapse = "),\n    ("),
    ")\n)\n",
    "SELECT (\n  SELECT min(g.threshold)\n  FROM lookup_cells AS g\n  WHERE ",
    paste(c(domain, matches), collapse = "\n    AND "),
    "\n) * ",
    factor,
    "::numeric AS guideline_value\nFROM lookup_inputs AS s"
  )
}
