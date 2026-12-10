# Viewport-aware resampling helpers for ribbon plots
#
# These helpers keep the full-resolution data on the server and reduce the
# number of points sent to the browser based on the current x-axis viewport.
# They are intended for Shiny + plotly integrations where line traces and
# uncertainty bands need to stay responsive at very large row counts.

#' Calculate target number of bins for viewport resampling based on viewport width
#' @param width_px Numeric viewport width in pixels, used to estimate appropriate bin count for resampling
#' @param density Numeric multiplier for bin count based on pixel width, allowing for finer or coarser resampling
#' @param min_bins Integer minimum number of bins to return, ensuring a baseline level of detail even for narrow viewports
#' @param max_bins Integer maximum number of bins to return, preventing excessive points for very wide viewports
#' @param fallback Integer fallback number of bins to return if `width_px` is invalid or not provided, ensuring a reasonable default for resampling
#' @return The target bin count as an integer.
#' @keywords internal
#' @noRd

viewport_ribbon_target_bins <- function(
  width_px = NULL,
  density = 1,
  min_bins = 120L,
  max_bins = 1500L,
  fallback = 700L
) {
  if (is.null(width_px) || !is.finite(width_px) || width_px <= 0) {
    return(as.integer(fallback))
  }

  bins <- as.integer(round(width_px * density))
  bins <- max(as.integer(min_bins), bins)
  bins <- min(as.integer(max_bins), bins)
  bins
}

#' Convert various x-axis inputs to POSIXct for viewport calculations
#' @param x Date-time input or numeric Unix timestamps in seconds or milliseconds.
#' @param tz Timezone to use for parsing character inputs; defaults to UTC.
#'   Available R names can be checked with `OlsonNames()`. See the IANA
#'   [zone1970.tab](https://data.iana.org/time-zones/tzdb/zone1970.tab) for
#'   geographic names.
#' @return A `POSIXct` vector.
#' @keywords internal
#' @noRd
viewport_ribbon_as_posixct <- function(x, tz = "UTC") {
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = tz))
  }

  if (is.numeric(x)) {
    origin_x <- if (max(abs(x), na.rm = TRUE) > 1e11) x / 1000 else x
    return(as.POSIXct(origin_x, origin = "1970-01-01", tz = tz))
  }

  as.POSIXct(x, tz = tz)
}

#' Extract x-axis limits from plotly relayout data for viewport resampling
#' @param relayout Named list of Plotly relayout event values.
#' @param tz Timezone to use for parsing character inputs; defaults to UTC.
#'   Available R names can be checked with `OlsonNames()`. See the IANA
#'   [zone1970.tab](https://data.iana.org/time-zones/tzdb/zone1970.tab) for
#'   geographic names.
#' @return Two date-time bounds, or `NULL` for autorange or an unavailable range.
#' @keywords internal
#' @noRd
viewport_ribbon_relayout_xlim <- function(relayout, tz = "UTC") {
  if (is.null(relayout) || length(relayout) == 0) {
    return(NULL)
  }

  autorange_keys <- grep(
    "^xaxis[0-9]*\\.autorange$",
    names(relayout),
    value = TRUE
  )
  if (
    length(autorange_keys) > 0 &&
      any(vapply(
        autorange_keys,
        function(key) isTRUE(relayout[[key]]),
        logical(1)
      ))
  ) {
    return(NULL)
  }

  range0_keys <- grep(
    "^xaxis[0-9]*\\.range\\[0\\]$",
    names(relayout),
    value = TRUE
  )
  range1_keys <- grep(
    "^xaxis[0-9]*\\.range\\[1\\]$",
    names(relayout),
    value = TRUE
  )

  if (length(range0_keys) == 0 || length(range1_keys) == 0) {
    return(NULL)
  }

  axis_prefix <- sub("\\.range\\[0\\]$", "", range0_keys[[1]])
  range1_key <- paste0(axis_prefix, ".range[1]")
  if (!(range1_key %in% range1_keys)) {
    range1_key <- range1_keys[[1]]
  }

  x0 <- relayout[[range0_keys[[1]]]]
  x1 <- relayout[[range1_key]]

  if (is.null(x0) || is.null(x1)) {
    return(NULL)
  }

  out <- c(
    viewport_ribbon_as_posixct(x0, tz = tz),
    viewport_ribbon_as_posixct(x1, tz = tz)
  )

  if (any(is.na(out))) {
    return(NULL)
  }

  sort(out)
}

#' Infer the sampling cadence along a time series
#' @param x Ordered date-times or numeric timestamps in seconds.
#' @param min_run_length Minimum run length for treating a cadence as stable.
#' @param max_cadence_seconds Longest gap eligible for use as a cadence.
#' @return The inferred cadence in seconds at each input position, with `NA`
#'   where it could not be inferred.
#' @keywords internal
#' @noRd
viewport_infer_cadence_seconds <- function(
  x,
  min_run_length = 3L,
  max_cadence_seconds = 25 * 60 * 60
) {
  x_num <- as.numeric(x)
  cadence <- rep(NA_real_, length(x_num))
  if (length(x_num) < 4L) {
    return(cadence)
  }

  diffs <- diff(x_num)
  diffs[!is.finite(diffs) | diffs <= 0] <- NA_real_
  n_diffs <- length(diffs)
  smoothed <- rep(NA_real_, n_diffs)
  if (n_diffs >= 3L) {
    prev_diff <- diffs[seq_len(n_diffs - 2L)]
    mid_diff <- diffs[2L:(n_diffs - 1L)]
    next_diff <- diffs[3L:n_diffs]
    valid <- is.finite(prev_diff) &
      is.finite(mid_diff) &
      is.finite(next_diff)
    smooth_idx <- 2L:(n_diffs - 1L)
    smoothed[smooth_idx[valid]] <- prev_diff[valid] +
      mid_diff[valid] +
      next_diff[valid] -
      pmin(prev_diff[valid], mid_diff[valid], next_diff[valid]) -
      pmax(prev_diff[valid], mid_diff[valid], next_diff[valid])
  }
  if (!any(!is.na(smoothed))) {
    return(cadence)
  }

  if (length(smoothed) == 1L) {
    run_start <- 1L
  } else {
    prev_na <- is.na(smoothed[-length(smoothed)])
    curr_na <- is.na(smoothed[-1L])
    value_changed <- smoothed[-1L] != smoothed[-length(smoothed)]
    value_changed[prev_na | curr_na] <- FALSE
    run_start <- which(c(TRUE, value_changed | (prev_na != curr_na)))
  }
  run_end <- c(run_start[-1L] - 1L, length(smoothed))
  run_len <- run_end - run_start + 1L
  run_diff <- smoothed[run_start]
  keep <- !is.na(run_diff) &
    run_diff > 0 &
    run_diff < max_cadence_seconds &
    run_len >= min_run_length
  if (!any(keep)) {
    return(cadence)
  }

  cadence[run_start[keep]] <- run_diff[keep]
  cadence_idx <- which(!is.na(cadence))
  fill_idx <- findInterval(seq_along(cadence), cadence_idx)
  fill_idx[fill_idx == 0L] <- 1L
  cadence[cadence_idx[fill_idx]]
}

#' Break plotted lines at gaps in the inferred sampling cadence
#' @param dt Ordered data.table of time series observations.
#' @param x_col Name of the timestamp column.
#' @param line_col Name of the plotted value column.
#' @param row_id_col Optional row-order column to use when inserting markers.
#' @return The table with missing-value rows inserted at the gaps.
#' @keywords internal
#' @noRd
viewport_add_inferred_gap_markers <- function(
  dt,
  x_col,
  line_col,
  row_id_col = ".row_id"
) {
  if (
    is.null(line_col) ||
      !(line_col %in% names(dt)) ||
      !(x_col %in% names(dt)) ||
      nrow(dt) < 4L
  ) {
    return(dt)
  }

  cadence <- viewport_infer_cadence_seconds(dt[[x_col]])
  cadence_available <- any(is.finite(cadence))
  x_num <- as.numeric(dt[[x_col]])
  next_x <- data.table::shift(x_num, type = "lead")
  gap_idx <- which(
    is.finite(cadence) &
      is.finite(next_x) &
      next_x > x_num + cadence
  )
  if (length(gap_idx) == 0L) {
    data.table::setattr(
      dt,
      "viewport_inferred_cadence_available",
      cadence_available
    )
    return(dt)
  }

  gap_rows <- data.table::copy(dt[gap_idx])
  gap_rows[, (x_col) := get(x_col) + 1]
  gap_rows[, (line_col) := NA_real_]
  if (row_id_col %in% names(gap_rows)) {
    gap_rows[, (row_id_col) := as.numeric(get(row_id_col)) + 0.5]
  }

  for (col in setdiff(names(gap_rows), c(x_col, line_col, row_id_col))) {
    data.table::set(
      gap_rows,
      j = col,
      value = gap_rows[[col]][NA_integer_]
    )
  }
  if ("imputed" %in% names(gap_rows)) {
    gap_rows[, imputed := FALSE]
  }

  out <- data.table::rbindlist(
    list(dt, gap_rows),
    use.names = TRUE,
    fill = TRUE
  )
  if (row_id_col %in% names(out)) {
    data.table::setorderv(out, row_id_col)
  } else {
    data.table::setorderv(out, x_col)
  }
  data.table::setattr(out, "viewport_inferred_cadence_available", TRUE)
  out
}


viewport_ribbon_prepare <- function(data, x_col, stable_gaps = FALSE, gap_multiplier = 20) {
  dt <- if (data.table::is.data.table(data)) data else data.table::as.data.table(data)
  x <- as.numeric(dt[[x_col]])
  if (nrow(dt) && !any(is.finite(x))) {
    stop("`data` must contain finite x values.")
  }
  if (is.unsorted(x, na.rm = TRUE)) {
    dt <- data.table::copy(dt)
    data.table::setorderv(dt, x_col)
    x <- as.numeric(dt[[x_col]])
  }
  gaps <- NULL
  if (isTRUE(stable_gaps)) {
    # Infer the recording cadence on the complete trace so outages do not
    # become connected lines when a zoom window contains only a few readings.
    cadence <- viewport_infer_cadence_seconds(x)
    step <- diff(x)
    if (any(is.finite(cadence))) {
      i <- seq_along(step)
      gaps <- which(is.finite(cadence[i]) & is.finite(x[i + 1L]) & x[i + 1L] > x[i] + cadence[i])
    } else {
      positive <- step[is.finite(step) & step > 0]
      threshold <- stats::median(positive) * gap_multiplier
      if (!is.finite(threshold) || threshold <= 0) {
        threshold <- Inf
      }
      gaps <- which(step > threshold)
    }
  }
  list(data = dt, x = x, gaps = gaps)
}

#' Resample line and band data for a given x-axis viewport
#' @param data Table containing the line or band observations.
#' @param x_col Name of the x-axis column.
#' @param line_col Name of the line value column, or `NULL` to omit the line.
#' @param bands Named list of lower and upper column names for each ribbon.
#' @param line_hover_x_col Optional timestamp column for line hover labels.
#' @param band_hover_x_col Optional timestamp column for ribbon hover labels.
#' @param xlim Two visible x-axis bounds, or `NULL` for the full range.
#' @param n_bins Target number of bins.
#' @param pad_fraction Fraction of the displayed range to include beyond each end.
#' @param gap_multiplier Multiple of the median step used to detect gaps
#'   when no sampling cadence can be inferred.
#' @param prepared Optional ordered data and timestamps from `viewport_ribbon_prepare()`.
#' @param stable_gaps Use gaps inferred from the complete trace and retain
#'   observations bracketing the window, including when zoomed between readings.
#' @return A list with the resampled `line`, `bands`, and viewport metadata.
#' @keywords internal
#' @noRd
viewport_ribbon_resample <- function(
  data,
  x_col = "x",
  line_col = "y",
  bands = NULL,
  line_hover_x_col = NULL,
  band_hover_x_col = NULL,
  xlim = NULL,
  n_bins = 700L,
  pad_fraction = 0.02,
  gap_multiplier = 20,
  prepared = NULL,
  stable_gaps = FALSE
) {
  if (is.null(prepared) || (isTRUE(stable_gaps) && is.null(prepared$gaps))) {
    prepared <- viewport_ribbon_prepare(data, x_col, stable_gaps, gap_multiplier)
  }
  dt <- prepared$data

  if (!nrow(dt)) {
    return(list(
      line = data.table::data.table(),
      bands = list(),
      meta = list(
        total_rows = 0L,
        window_rows = 0L,
        visible_rows = 0L,
        line_rows = 0L,
        band_rows = 0L,
        n_bins = 0L,
        x_window = NULL,
        x_visible = NULL
      )
    ))
  }

  x_all_num <- prepared$x
  if (!is.null(line_hover_x_col) && !(line_hover_x_col %in% names(dt))) {
    line_hover_x_col <- NULL
  }
  if (!is.null(band_hover_x_col) && !(band_hover_x_col %in% names(dt))) {
    band_hover_x_col <- NULL
  }
  xlim_num <- NULL
  window_rows <- nrow(dt)
  visible <- NULL
  lower_bound <- function(x, value) {
    lo <- 1L
    hi <- length(x) + 1L
    while (lo < hi) {
      mid <- floor((lo + hi) / 2L)
      if (x[[mid]] < value) {
        lo <- mid + 1L
      } else {
        hi <- mid
      }
    }
    lo
  }
  upper_bound <- function(x, value) {
    lo <- 1L
    hi <- length(x) + 1L
    while (lo < hi) {
      mid <- floor((lo + hi) / 2L)
      if (x[[mid]] <= value) {
        lo <- mid + 1L
      } else {
        hi <- mid
      }
    }
    lo - 1L
  }

  if (!is.null(xlim) && length(xlim) == 2 && all(!is.na(xlim))) {
    xlim_num <- sort(as.numeric(xlim))
    window_first_idx <- lower_bound(x_all_num, xlim_num[1])
    window_last_idx <- upper_bound(x_all_num, xlim_num[2])
    window_rows <- max(0L, window_last_idx - window_first_idx + 1L)

    span <- diff(xlim_num)
    if (!is.finite(span) || span <= 0) {
      span <- diff(range(x_all_num, na.rm = TRUE))
      if (!is.finite(span) || span <= 0) {
        span <- 1
      }
    }

    pad <- span * pad_fraction
    keep_first_idx <- lower_bound(x_all_num, xlim_num[1] - pad)
    keep_last_idx <- upper_bound(x_all_num, xlim_num[2] + pad)

    if (
      keep_first_idx <= keep_last_idx ||
        (isTRUE(stable_gaps) && keep_first_idx > 1L && keep_first_idx <= nrow(dt))
    ) {
      first_idx <- max(1L, keep_first_idx - 1L)
      last_idx <- min(nrow(dt), keep_last_idx + 1L)
      visible <- dt[first_idx:last_idx]
      visible[, .row_id := first_idx:last_idx]
    } else {
      visible <- dt[0]
      visible[, .row_id := integer(0)]
    }
  }

  if (is.null(visible)) {
    visible <- data.table::copy(dt)
    visible[, .row_id := .I]
  }

  if (!isTRUE(stable_gaps)) {
    visible <- viewport_add_inferred_gap_markers(visible, x_col, line_col)
  }

  if (!nrow(visible)) {
    if (!is.null(xlim_num)) {
      return(list(
        line = data.table::data.table(
          x = dt[[x_col]][0],
          y = numeric(0),
          .run = integer(0),
          .bin = integer(0),
          .row_id = integer(0)
        ),
        bands = stats::setNames(
          vector("list", length(if (is.null(bands)) list() else bands)),
          names(bands)
        ),
        meta = list(
          total_rows = nrow(dt),
          window_rows = window_rows,
          visible_rows = 0L,
          line_rows = 0L,
          band_rows = 0L,
          n_bins = 0L,
          x_window = sort(xlim),
          x_visible = NULL
        )
      ))
    }

    visible <- dt
  }

  visible_x_num <- as.numeric(visible[[x_col]])
  if (isTRUE(stable_gaps)) {
    visible[, .run := findInterval(.row_id - 1L, prepared$gaps) + 1L]
  } else if (
    nrow(visible) > 1 &&
      !isTRUE(attr(visible, "viewport_inferred_cadence_available"))
  ) {
    visible_diffs <- diff(visible_x_num)
    positive_diffs <- visible_diffs[is.finite(visible_diffs) & visible_diffs > 0]
    threshold <- if (length(positive_diffs)) {
      stats::median(positive_diffs) * gap_multiplier
    } else {
      Inf
    }
    if (!is.finite(threshold) || threshold <= 0) {
      threshold <- Inf
    }
    visible[, .run := cumsum(c(1L, visible_diffs > threshold))]
  } else {
    visible[, .run := 1L]
  }

  # Measure line bins on the displayed range. Outside observations get
  # separate bins so an off-screen spike cannot replace a visible extremum.
  viewport_bins <- !is.null(line_col) && !is.null(xlim_num) &&
    is.finite(diff(xlim_num)) && diff(xlim_num) > 0
  bin_range <- if (viewport_bins) xlim_num else range(visible_x_num, na.rm = TRUE)
  span <- diff(bin_range)
  if (!is.finite(span) || span <= 0) {
    visible[, .bin := 1L]
  } else {
    n_bins <- max(1L, as.integer(n_bins))
    bin_width <- span / n_bins
    bin_index <- floor((visible_x_num - bin_range[1L]) / bin_width) + 1L
    bins <- as.integer(pmin(n_bins, pmax(1L, bin_index)))
    if (viewport_bins) {
      bins[which(visible_x_num < bin_range[1L])] <- 0L
      bins[which(visible_x_num > bin_range[2L])] <- n_bins + 1L
    }
    visible[, .bin := bins]
  }

  line_dt <- data.table::data.table(
    x = dt[[x_col]][0],
    y = numeric(0),
    .run = integer(0),
    .bin = integer(0),
    .row_id = integer(0)
  )
  if (!is.null(line_col)) {
    if (!(line_col %in% names(visible))) {
      stop("`line_col` was not found in `data`.")
    }

    line_cols <- unique(c(x_col, line_col, line_hover_x_col, ".row_id"))
    line_values <- visible[[line_col]]
    # Bins are contiguous within runs of sorted timestamps.
    if (
      typeof(line_values) %in% c("integer", "double") && !is.object(line_values) &&
        identical(is.unsorted(visible_x_num), FALSE) && !anyNA(visible$.bin) &&
        !anyNA(visible$.run)
    ) {
      selected <- .Call(
        C_continuous_viewport_line_indices,
        as.numeric(line_values), visible$.bin, visible$.run
      )
      row_positions <- selected[[1L]]
      columns <- c(".bin", line_cols)
      values <- lapply(stats::setNames(columns, columns), function(column) {
        visible[[column]][row_positions]
      })
      line_dt <- data.table::setDT(c(list(.run = selected[[2L]]), values))
    } else {
      visible[, .line_run := cumsum(c(
        1L, diff(.run) != 0L | utils::head(is.na(line_values), -1L)
      ))]
      line_dt <- visible[
        !is.na(line_values),
        {
          local <- .SD
          local[unique(c(1L, which.min(local[[line_col]]), which.max(local[[line_col]]), .N))]
        },
        by = .(.run = .line_run, .bin),
        .SDcols = line_cols
      ]
      data.table::setorderv(line_dt, ".row_id")
      line_dt <- unique(line_dt, by = ".row_id")
    }

    if (nrow(line_dt) > 0) {
      data.table::setnames(
        line_dt,
        old = c(x_col, line_col),
        new = c("x", "y")
      )
      if (!is.null(line_hover_x_col)) {
        if (identical(line_hover_x_col, x_col)) {
          line_dt[, hover_x := x]
        } else if (line_hover_x_col %in% names(line_dt)) {
          data.table::setnames(line_dt, line_hover_x_col, "hover_x")
        }
      }
    }
  }

  band_list <- list()
  band_row_count <- 0L
  if (!is.null(bands) && length(bands) > 0) {
    for (band_name in names(bands)) {
      cols <- bands[[band_name]]
      if (length(cols) != 2 || !all(cols %in% names(visible))) {
        next
      }

      lower_col <- cols[[1]]
      upper_col <- cols[[2]]

      if (nrow(visible) > 1) {
        band_missing <- is.na(visible[[lower_col]]) |
          is.na(visible[[upper_col]])
        visible[,
          .band_run := cumsum(c(
            1L,
            diff(.run) != 0L | utils::head(band_missing, -1L)
          ))
        ]
      } else {
        visible[, .band_run := 1L]
      }

      band_dt <- visible[
        !is.na(get(lower_col)) & !is.na(get(upper_col)),
        {
          mid <- ceiling(.N / 2)
          out <- list(
            x = get(x_col)[mid],
            ymin = min(get(lower_col), na.rm = TRUE),
            ymax = max(get(upper_col), na.rm = TRUE),
            n_raw = .N
          )
          if (!is.null(band_hover_x_col)) {
            out$hover_x <- get(band_hover_x_col)[mid]
          }
          out
        },
        by = .(.run = .band_run, .bin)
      ]

      if (nrow(band_dt) > 0) {
        data.table::setorderv(band_dt, c(".run", ".bin"))
      }

      band_row_count <- band_row_count + nrow(band_dt)
      band_list[[band_name]] <- band_dt
    }
  }

  list(
    line = line_dt,
    bands = band_list,
    meta = list(
      total_rows = nrow(dt),
      window_rows = window_rows,
      visible_rows = nrow(visible),
      line_rows = nrow(line_dt),
      band_rows = band_row_count,
      n_bins = if (viewport_bins) n_bins else max(visible$.bin),
      x_window = if (is.null(xlim)) range(dt[[x_col]]) else sort(xlim),
      x_visible = range(visible[[x_col]])
    )
  )
}

#' Generate plotly trace bundle for line and band data from viewport resampling
#' @param summary A resampled result from `viewport_ribbon_resample()`.
#' @param line_name Display name of the line trace.
#' @param line_color Colour of the line trace.
#' @param line_width Width of the line in pixels.
#' @param band_styles Optional named list of Plotly ribbon styles.
#' @param hover Whether to include hover labels.
#' @param line_showlegend Whether the line appears in the legend.
#' @param line_legendgroup Plotly legend group for the line.
#' @param band_showlegend Logical flag or named flags for the ribbon legend entries.
#' @param band_legendgroups Optional named mapping from ribbons to legend groups.
#' @param simplify_line Allow Plotly to simplify the line after sampling.
#' @return A list of trace definitions, number of traces, and client point count.
#' @keywords internal
#' @noRd
viewport_ribbon_trace_bundle <- function(
  summary,
  line_name = "Observed",
  line_color = "#00454e",
  line_width = 1.4,
  band_styles = NULL,
  hover = TRUE,
  line_showlegend = TRUE,
  line_legendgroup = line_name,
  band_showlegend = TRUE,
  band_legendgroups = NULL,
  simplify_line = TRUE
) {
  if (is.null(band_styles)) {
    band_styles <- list(
      Historic = list(
        fillcolor = "rgba(212, 236, 239, 0.85)",
        line = list(color = "rgba(212, 236, 239, 1)", width = 0.3)
      ),
      Typical = list(
        fillcolor = "rgba(95, 157, 166, 0.45)",
        line = list(color = "rgba(95, 157, 166, 0.85)", width = 0.3)
      )
    )
  }

  traces <- list()
  client_points <- 0L

  for (band_name in names(summary$bands)) {
    band_dt <- summary$bands[[band_name]]
    if (is.null(band_dt)) {
      next
    }
    band_dt <- data.table::as.data.table(band_dt)
    if (
      nrow(band_dt) == 0L ||
        !all(c("x", "ymin", "ymax", ".run") %in% names(band_dt))
    ) {
      next
    }

    style <- band_styles[[band_name]]
    if (is.null(style)) {
      style <- list(
        fillcolor = "rgba(160, 160, 160, 0.30)",
        line = list(color = "rgba(120, 120, 120, 0.75)", width = 0.3)
      )
    }
    show_band_legend <- if (length(band_showlegend) == 1L) {
      isTRUE(band_showlegend)
    } else {
      isTRUE(band_showlegend[[band_name]])
    }
    band_legendgroup <- if (!is.null(band_legendgroups)) {
      band_legendgroups[[band_name]]
    } else {
      band_name
    }

    lower_label <- if (
      grepl("typical|typique", band_name, ignore.case = TRUE)
    ) {
      "Q25"
    } else {
      "Min"
    }
    upper_label <- if (
      grepl("typical|typique", band_name, ignore.case = TRUE)
    ) {
      "Q75"
    } else {
      "Max"
    }
    band_runs <- split(band_dt, by = ".run", keep.by = FALSE)
    showlegend <- show_band_legend

    for (seg in band_runs) {
      x_poly <- c(seg$x, rev(seg$x))
      y_poly <- c(seg$ymin, rev(seg$ymax))
      hover_x <- if ("hover_x" %in% names(seg)) {
        seg$hover_x
      } else {
        seg$x
      }
      hover_text <- paste0(
        band_name,
        "<br>",
        format(hover_x, usetz = TRUE),
        "<br>",
        lower_label,
        ": ",
        signif(seg$ymin, 5),
        "<br>",
        upper_label,
        ": ",
        signif(seg$ymax, 5)
      )

      traces[[length(traces) + 1L]] <- list(
        x = x_poly,
        y = y_poly,
        type = "scatter",
        mode = "lines",
        fill = "toself",
        hoveron = if (hover) "points" else NULL,
        fillcolor = style$fillcolor,
        line = style$line,
        name = band_name,
        legendgroup = band_legendgroup,
        showlegend = showlegend,
        hoverinfo = if (hover) "text" else "skip",
        hovertemplate = if (hover) "%{text}<extra></extra>" else NULL,
        text = if (hover) c(hover_text, rev(hover_text)) else NULL
      )

      client_points <- client_points + length(x_poly)
      showlegend <- FALSE
    }
  }

  if (nrow(summary$line) > 0) {
    line_dt <- data.table::as.data.table(summary$line)
    run_id <- if (".run" %in% names(line_dt)) {
      line_dt$.run
    } else {
      rep(1L, nrow(line_dt))
    }
    run_change <- c(FALSE, diff(run_id) != 0L)
    run_change[is.na(run_change)] <- FALSE
    out_len <- nrow(line_dt) + sum(run_change)
    out_pos <- seq_len(nrow(line_dt)) + cumsum(run_change)
    x_out <- rep(line_dt$x[NA_integer_], out_len)
    y_out <- rep(NA_real_, out_len)
    text_out <- rep(NA_character_, out_len)
    hover_x <- if ("hover_x" %in% names(line_dt)) {
      line_dt$hover_x
    } else {
      line_dt$x
    }

    x_out[out_pos] <- line_dt$x
    y_out[out_pos] <- line_dt$y
    if (hover) {
      text_out[out_pos] <- paste0(
        line_name,
        "<br>",
        format(hover_x, usetz = TRUE),
        "<br>Value: ",
        signif(line_dt$y, 5)
      )
    }

    line_style <- list(color = line_color, width = line_width)
    if (!isTRUE(simplify_line)) {
      line_style$simplify <- FALSE
    }
    traces[[length(traces) + 1L]] <- list(
      x = x_out,
      y = y_out,
      type = "scatter",
      mode = "lines",
      connectgaps = FALSE,
      line = line_style,
      name = line_name,
      legendgroup = line_legendgroup,
      showlegend = isTRUE(line_showlegend),
      hoverinfo = if (hover) "text" else "skip",
      hovertemplate = if (hover) "%{text}<extra></extra>" else NULL,
      text = if (hover) text_out else NULL
    )

    client_points <- client_points + out_len
  }

  list(
    traces = traces,
    trace_count = length(traces),
    client_points = client_points
  )
}

#' Build a Plotly ribbon plot from resampled data
#' @inheritParams viewport_ribbon_trace_bundle
#' @param title Optional plot title.
#' @param source Plotly source ID used to match events to the widget.
#' @param yaxis_title Optional vertical axis title.
#' @param xaxis_title Optional horizontal axis title.
#' @return A list with the Plotly widget and its trace definitions and counts.
#' @keywords internal
#' @noRd
viewport_ribbon_plot <- function(
  summary,
  title = NULL,
  source = NULL,
  line_name = "Observed",
  line_color = "#00454e",
  line_width = 1.4,
  band_styles = NULL,
  hover = TRUE,
  yaxis_title = NULL,
  xaxis_title = NULL
) {
  trace_bundle <- viewport_ribbon_trace_bundle(
    summary = summary,
    line_name = line_name,
    line_color = line_color,
    line_width = line_width,
    band_styles = band_styles,
    hover = hover
  )

  p <- plotly::plot_ly(source = source)

  for (trace in trace_bundle$traces) {
    p <- do.call(
      plotly::add_trace,
      c(list(p = p), trace)
    )
  }

  p <- p |>
    plotly::layout(
      title = title,
      xaxis = list(
        title = xaxis_title,
        showline = TRUE,
        zeroline = FALSE
      ),
      yaxis = list(
        title = yaxis_title,
        showline = TRUE,
        zeroline = FALSE
      ),
      hovermode = if (hover) "closest" else FALSE,
      legend = list(orientation = "h"),
      font = list(family = "Nunito Sans")
    ) |>
    plotly::config(displayModeBar = TRUE)
  p <- viewport_event_register(p)

  list(
    plot = p,
    trace_bundle = trace_bundle
  )
}

#' Resample one time series and its historical ranges for Plotly
#' @param trace_data Table of observations with `datetime` and `value` columns.
#' @param range_data Optional table of historical ranges with `datetime`,
#'   `min`, `max`, `q25`, and `q75` columns.
#' @param meta List of display metadata such as titles, trace styles, and hover options.
#' @param source Plotly source ID used to match events to the widget.
#' @param xlim Two visible x-axis bounds, or `NULL` for the full range.
#' @param n_bins Target number of resampling bins.
#' @param legend_orientation Optional Plotly legend orientation.
#' @return A list with the Plotly widget, trace bundle, and resampled tables.
#' @keywords internal
#' @noRd
viewport_timeseries_plot <- function(
  trace_data,
  range_data = NULL,
  meta,
  source = NULL,
  xlim = NULL,
  n_bins = 700L,
  legend_orientation = NULL
) {
  trace_dt <- data.table::copy(data.table::as.data.table(trace_data))
  if (!nrow(trace_dt)) {
    stop("`trace_data` must contain at least one row.")
  }
  if (!all(c("datetime", "value") %in% names(trace_dt))) {
    stop("`trace_data` must contain `datetime` and `value` columns.")
  }

  range_dt <- data.table::copy(data.table::as.data.table(range_data))
  if (!all(c("datetime", "min", "max", "q25", "q75") %in% names(range_dt))) {
    range_dt <- data.table::data.table()
  }

  hover <- isTRUE(meta$hover)
  line_name <- if (!is.null(meta$line_name)) {
    meta$line_name
  } else {
    "Observed"
  }
  line_color <- if (!is.null(meta$line_color)) {
    meta$line_color
  } else {
    "#00454e"
  }
  line_width <- if (!is.null(meta$line_width)) {
    meta$line_width
  } else {
    1.4
  }

  line_summary <- viewport_ribbon_resample(
    data = trace_dt,
    x_col = "datetime",
    line_col = "value",
    xlim = xlim,
    n_bins = n_bins
  )

  band_summary <- list(
    line = data.table::data.table(),
    bands = list(),
    meta = NULL
  )

  if (nrow(range_dt) > 0) {
    band_names <- meta$band_names
    if (is.null(band_names)) {
      band_names <- list(
        historic = "Historic",
        typical = "Typical"
      )
    }

    band_defs <- list()
    band_defs[[band_names$historic]] <- c("min", "max")
    band_defs[[band_names$typical]] <- c("q25", "q75")

    band_summary <- viewport_ribbon_resample(
      data = range_dt,
      x_col = "datetime",
      line_col = NULL,
      bands = band_defs,
      xlim = xlim,
      n_bins = n_bins
    )
  }

  combined_summary <- list(
    line = line_summary$line,
    bands = band_summary$bands,
    meta = NULL
  )
  trace_bundle <- viewport_ribbon_trace_bundle(
    summary = combined_summary,
    line_name = line_name,
    line_color = line_color,
    line_width = line_width,
    band_styles = meta$band_styles,
    hover = hover
  )
  traces <- trace_bundle$traces

  p <- plotly::plot_ly(source = source)
  for (trace in traces) {
    p <- do.call(
      plotly::add_trace,
      c(list(p = p), trace)
    )
  }

  layout_args <- meta$layout
  if (is.null(layout_args)) {
    layout_args <- list()
  }
  if (!is.null(legend_orientation)) {
    if (is.null(layout_args$legend)) {
      layout_args$legend <- list()
    }
    layout_args$legend$orientation <- legend_orientation
  }
  if (is.null(layout_args$legend)) {
    layout_args$legend <- list()
  }
  if (is.null(layout_args$legend$groupclick)) {
    layout_args$legend$groupclick <- "togglegroup"
  }

  if (length(layout_args) > 0) {
    p <- do.call(
      plotly::layout,
      c(list(p = p), layout_args)
    )
  }

  config_args <- meta$config
  if (is.null(config_args)) {
    config_args <- list()
  }
  p <- do.call(
    plotly::config,
    c(list(p = p), config_args)
  )
  p <- viewport_event_register(p)

  list(
    plot = p,
    trace_bundle = list(
      traces = traces,
      trace_count = length(traces),
      client_points = trace_bundle$client_points
    ),
    summaries = list(
      line = line_summary,
      bands = band_summary
    )
  )
}

#' Format a Plotly trace axis reference
#' @param prefix Axis letter, such as `"x"` or `"y"`.
#' @param index Axis number. Missing values and values at most one use the first axis.
#' @return A Plotly trace axis reference, such as `"x"` or `"x2"`.
#' @keywords internal
#' @noRd
viewport_axis_ref <- function(prefix, index) {
  if (is.null(index) || is.na(index) || index <= 1) {
    return(prefix)
  }

  paste0(prefix, as.integer(index))
}

#' Format a Plotly layout axis name
#' @param prefix Axis letter, such as `"x"` or `"y"`.
#' @param index Axis number. Missing values and values at most one use the first axis.
#' @return A Plotly layout key, such as `"xaxis"` or `"xaxis2"`.
#' @keywords internal
#' @noRd
viewport_layout_axis_name <- function(prefix, index) {
  if (is.null(index) || is.na(index) || index <= 1) {
    return(paste0(prefix, "axis"))
  }

  paste0(prefix, "axis", as.integer(index))
}

#' Assign axes to a Plotly trace
#' @param trace Plotly trace definition as a list.
#' @param xaxis Optional horizontal trace axis reference.
#' @param yaxis Optional vertical trace axis reference.
#' @return The trace list with the supplied axis references applied.
#' @keywords internal
#' @noRd
viewport_trace_apply_axes <- function(trace, xaxis = NULL, yaxis = NULL) {
  if (!is.null(xaxis)) {
    trace$xaxis <- xaxis
  }
  if (!is.null(yaxis)) {
    trace$yaxis <- yaxis
  }
  trace
}

#' Register Plotly events used by the viewport
#' @param plot Plotly widget.
#' @param events Character vector of Plotly event names.
#' @return The widget with the supplied events registered.
#' @keywords internal
#' @noRd
viewport_event_register <- function(plot, events = "plotly_relayout") {
  for (event in events) {
    plot <- plotly::event_register(plot, event)
  }
  plot
}

#' Build Plotly traces for status bands
#' @param status_bands A status-band specification with `polygons`, or a list
#'   of specifications for several panels.
#' @param xlim Optional x-axis bounds or named list of bounds by layout axis.
#' @return A list of trace definitions, number of traces, and client point count.
#' @keywords internal
#' @noRd
viewport_status_band_trace_bundle <- function(status_bands, xlim = NULL) {
  datetime <- y <- id <- starts_before_end <- ends_after_start <- NULL
  empty_bundle <- list(
    traces = list(),
    trace_count = 0L,
    client_points = 0L
  )

  if (is.null(status_bands)) {
    return(empty_bundle)
  }

  if (is.null(status_bands$polygons) && length(status_bands) > 0) {
    bundles <- lapply(
      status_bands,
      viewport_status_band_trace_bundle,
      xlim = xlim
    )
    traces <- unlist(lapply(bundles, `[[`, "traces"), recursive = FALSE)
    return(list(
      traces = traces,
      trace_count = length(traces),
      client_points = sum(vapply(
        bundles,
        function(bundle) bundle$client_points,
        integer(1)
      ))
    ))
  }

  if (is.list(xlim) && !inherits(xlim, "POSIXt")) {
    xlim_axis <- status_bands$xlim_axis
    if (is.null(xlim_axis)) {
      xlim_axis <- status_bands$xaxis
    }
    xlim_axis <- if (is.null(xlim_axis) || identical(xlim_axis, "x")) {
      "xaxis"
    } else {
      sub("^x", "xaxis", xlim_axis)
    }
    xlim <- xlim[[xlim_axis]]
  }

  if (is.null(status_bands$polygons)) {
    return(empty_bundle)
  }

  polygons <- data.table::copy(data.table::as.data.table(
    status_bands$polygons
  ))
  required_cols <- c("datetime", "y", "color", "text", "id")
  if (!nrow(polygons) || !all(required_cols %in% names(polygons))) {
    return(empty_bundle)
  }

  polygons[, datetime := viewport_ribbon_as_posixct(datetime, tz = "UTC")]
  polygons <- polygons[!is.na(datetime) & !is.na(y)]
  if (!nrow(polygons)) {
    return(empty_bundle)
  }

  if (!is.null(xlim) && length(xlim) == 2 && all(!is.na(xlim))) {
    xlim_num <- sort(as.numeric(xlim))
    keep_ids <- polygons[,
      .(
        starts_before_end = min(as.numeric(datetime), na.rm = TRUE) <=
          xlim_num[2],
        ends_after_start = max(as.numeric(datetime), na.rm = TRUE) >=
          xlim_num[1]
      ),
      by = id
    ][starts_before_end & ends_after_start, id]
    polygons <- polygons[id %in% keep_ids]
    if (!nrow(polygons)) {
      return(empty_bundle)
    }
    polygons[,
      datetime := as.POSIXct(
        pmin(pmax(as.numeric(datetime), xlim_num[1]), xlim_num[2]),
        origin = "1970-01-01",
        tz = "UTC"
      )
    ]
  }

  xaxis <- if (!is.null(status_bands$xaxis)) status_bands$xaxis else "x"
  yaxis <- if (!is.null(status_bands$yaxis)) status_bands$yaxis else "y2"
  hover <- if (!is.null(status_bands$hover)) {
    isTRUE(status_bands$hover)
  } else {
    TRUE
  }

  traces <- list()
  client_points <- 0L
  for (status_id in unique(polygons$id)) {
    seg <- polygons[id == status_id]
    if (nrow(seg) < 3) {
      next
    }
    status_text <- as.character(seg$text[[1]])

    traces[[length(traces) + 1L]] <- list(
      x = seg$datetime,
      y = seg$y,
      type = "scatter",
      mode = "lines",
      fill = "toself",
      hoveron = "fills",
      fillcolor = as.character(seg$color[[1]]),
      line = list(width = 1, color = "black"),
      name = status_text,
      legendgroup = status_text,
      hoverinfo = if (hover) "text" else "skip",
      hovertemplate = if (hover) "%{text}<extra></extra>" else NULL,
      text = rep(status_text, nrow(seg)),
      showlegend = FALSE,
      xaxis = xaxis,
      yaxis = yaxis
    )

    client_points <- client_points + nrow(seg)
  }

  list(
    traces = traces,
    trace_count = length(traces),
    client_points = client_points
  )
}

#' Reserve Plotly axis space for status bands
#' @param layout Plotly layout list, or `NULL` to start a layout.
#' @param status_bands Status-band specification, or `NULL` to keep the layout.
#' @param main_xaxis_name Layout key for the main horizontal axis.
#' @param main_yaxis_name Layout key for the main vertical axis.
#' @param status_xaxis_name Optional layout key for a separate status-band x-axis.
#' @param status_yaxis_name Layout key for the status-band y-axis.
#' @return The layout with axes and domains configured for the status bands.
#' @keywords internal
#' @noRd
viewport_layout_add_status_bands <- function(
  layout,
  status_bands,
  main_xaxis_name = "xaxis",
  main_yaxis_name = "yaxis",
  status_xaxis_name = NULL,
  status_yaxis_name = "yaxis2"
) {
  if (is.null(status_bands)) {
    return(layout)
  }

  if (is.null(layout)) {
    layout <- list()
  }

  status_height <- status_bands$height
  if (
    is.null(status_height) ||
      length(status_height) != 1 ||
      is.na(status_height)
  ) {
    status_height <- 0.04
  }
  status_height <- min(0.20, max(0.02, as.numeric(status_height)))

  if (is.null(layout[[main_xaxis_name]])) {
    layout[[main_xaxis_name]] <- list()
  }
  if (is.null(layout[[main_yaxis_name]])) {
    layout[[main_yaxis_name]] <- list()
  }

  main_xaxis <- layout[[main_xaxis_name]]
  main_yaxis <- layout[[main_yaxis_name]]
  main_xaxis_ref <- sub("axis", "", main_xaxis_name, fixed = TRUE)
  main_yaxis_ref <- sub("axis", "", main_yaxis_name, fixed = TRUE)
  status_xaxis_ref <- if (!is.null(status_xaxis_name)) {
    sub("axis", "", status_xaxis_name, fixed = TRUE)
  } else {
    main_xaxis_ref
  }
  status_yaxis_ref <- sub("axis", "", status_yaxis_name, fixed = TRUE)
  panel_domain <- main_yaxis$domain
  if (
    is.null(panel_domain) ||
      length(panel_domain) != 2 ||
      any(is.na(panel_domain))
  ) {
    panel_domain <- c(0, 1)
  }
  panel_domain <- sort(as.numeric(panel_domain))
  panel_span <- diff(panel_domain)
  status_domain_height <- panel_span * status_height
  status_domain_top <- panel_domain[1] + status_domain_height

  original_showticklabels <- main_xaxis$showticklabels
  if (is.null(original_showticklabels)) {
    original_showticklabels <- TRUE
  }

  main_yaxis$domain <- c(status_domain_top, panel_domain[2])
  main_yaxis$anchor <- main_xaxis_ref
  layout[[main_yaxis_name]] <- main_yaxis

  if (is.null(main_xaxis$type)) {
    main_xaxis$type <- "date"
  }
  if (!is.null(main_xaxis$rangeslider)) {
    main_xaxis$rangeslider$visible <- FALSE
  }

  if (!is.null(status_xaxis_name)) {
    main_xaxis$anchor <- main_yaxis_ref
    main_xaxis$showticklabels <- FALSE
    main_xaxis$automargin <- TRUE
    layout[[main_xaxis_name]] <- main_xaxis

    status_xaxis <- main_xaxis
    status_xaxis$anchor <- status_yaxis_ref
    status_xaxis$matches <- main_xaxis_ref
    status_xaxis$showticklabels <- original_showticklabels
    status_xaxis$showgrid <- FALSE
    status_xaxis$type <- "date"
    status_xaxis$fixedrange <- FALSE
    status_xaxis$side <- "bottom"
    status_xaxis$ticks <- if (!is.null(status_xaxis$ticks)) {
      status_xaxis$ticks
    } else {
      "outside"
    }
    status_xaxis$automargin <- TRUE
    status_xaxis$title <- list(standoff = 0)
    if (!is.null(status_xaxis$rangeslider)) {
      status_xaxis$rangeslider$visible <- FALSE
    }
    layout[[status_xaxis_name]] <- status_xaxis
  } else {
    main_xaxis$anchor <- status_yaxis_ref
    main_xaxis$showticklabels <- original_showticklabels
    main_xaxis$automargin <- TRUE
    layout[[main_xaxis_name]] <- main_xaxis
  }

  if (isTRUE(original_showticklabels)) {
    if (is.null(layout$margin)) {
      layout$margin <- list()
    }
    current_bottom_margin <- suppressWarnings(as.numeric(layout$margin$b))
    if (
      length(current_bottom_margin) != 1L ||
        is.na(current_bottom_margin) ||
        current_bottom_margin < 35
    ) {
      layout$margin$b <- 35
    }
  }

  y_range <- status_bands$y_range
  if (is.null(y_range) || length(y_range) != 2 || any(is.na(y_range))) {
    y_range <- c(0, 1)
  }

  layout[[status_yaxis_name]] <- list(
    domain = c(panel_domain[1], status_domain_top),
    anchor = status_xaxis_ref,
    range = y_range,
    fixedrange = FALSE,
    showticklabels = FALSE,
    showgrid = FALSE,
    zeroline = FALSE
  )

  annotations <- status_bands$annotations
  if (!is.null(annotations) && length(annotations) > 0) {
    layout$annotations <- c(layout$annotations, annotations)
  }

  layout
}

#' Apply viewport bounds to Plotly layout axes
#' @param layout Plotly layout list.
#' @param xlim Two bounds shared by the axes, or a named list of bounds by axis.
#' @param xaxis_names Layout keys of the axes to update. Defaults to `"xaxis"`.
#' @return The layout with each supplied range applied.
#' @keywords internal
#' @noRd
viewport_layout_apply_xlim <- function(
  layout,
  xlim = NULL,
  xaxis_names = NULL
) {
  if (is.null(xlim)) {
    return(layout)
  }

  if (is.null(xaxis_names) || length(xaxis_names) == 0) {
    xaxis_names <- "xaxis"
  }

  for (axis_name in xaxis_names) {
    axis_xlim <- xlim
    if (is.list(xlim) && !inherits(xlim, "POSIXt")) {
      axis_xlim <- xlim[[axis_name]]
    }
    if (
      is.null(axis_xlim) ||
        length(axis_xlim) != 2 ||
        any(is.na(axis_xlim))
    ) {
      next
    }
    if (is.null(layout[[axis_name]])) {
      layout[[axis_name]] <- list()
    }
    layout[[axis_name]]$range <- axis_xlim
  }

  layout
}

# Prepare numeric timestamps once for subsequent binary searches. The ordered
# tables are read-only and can share their storage with the download data.
viewport_prepare_adaptive_payload <- function(payload) {
  payload$series <- lapply(payload$series, function(item) {
    x_col <- if (is.null(item$x_col)) "datetime" else item$x_col
    y_col <- if (is.null(item$y_col)) "value" else item$y_col
    range_x_col <- if (is.null(item$range_x_col)) x_col else item$range_x_col
    if (all(c(x_col, y_col) %in% names(item$trace_data))) {
      item$prepared_trace <- viewport_ribbon_prepare(item$trace_data, x_col, stable_gaps = TRUE)
    }
    if (range_x_col %in% names(item$range_data)) {
      item$prepared_range <- viewport_ribbon_prepare(item$range_data, range_x_col)
    }
    item
  })
  payload
}

viewport_xlim_key <- function(xlim) {
  if (is.list(xlim) && !inherits(xlim, "POSIXt")) {
    lapply(xlim, as.numeric)
  } else {
    as.numeric(xlim)
  }
}

#' Resample multiple series and build an adaptive Plotly plot
#' @param payload List with series data and metadata, plus optional layout,
#'   configuration, and status bands.
#' @param source Plotly source ID used to match events to the widget.
#' @param xlim Two visible bounds or a named list of bounds by layout axis.
#' @param n_bins Target number of resampling bins per series.
#' @param legend_orientation Optional Plotly legend orientation.
#' @param build_plot Whether to construct a Plotly widget.
#' @param previous_view Cached geometry for the same immutable plot payload.
#' @param keep_summaries Retain the resampled tables as well as the display traces.
#' @return A list of trace definitions and counts, per-series summaries, and
#'   the widget or `NULL` when only traces and summaries were requested. The
#'   `view` member can be reused for unchanged axes.
#' @keywords internal
#' @noRd
viewport_adaptive_plot <- function(
  payload,
  source = NULL,
  xlim = NULL,
  n_bins = 700L,
  legend_orientation = NULL,
  build_plot = TRUE,
  previous_view = NULL,
  keep_summaries = TRUE
) {
  series <- payload$series
  if (is.null(series) || length(series) == 0) {
    stop("`payload$series` must contain at least one series.")
  }

  traces <- list()
  series_views <- vector("list", length(series))
  client_points <- 0L
  reuse_series <- identical(previous_view$n_bins, n_bins)

  for (i in seq_along(series)) {
    item <- series[[i]]
    meta <- item$meta
    if (is.null(meta)) {
      meta <- list()
    }
    hover <- if (is.null(meta$hover)) TRUE else isTRUE(meta$hover)

    x_col <- if (!is.null(item$x_col)) item$x_col else "datetime"
    y_col <- if (!is.null(item$y_col)) item$y_col else "value"
    range_x_col <- if (!is.null(item$range_x_col)) {
      item$range_x_col
    } else {
      x_col
    }
    item_xlim <- xlim
    if (is.list(xlim) && !inherits(xlim, "POSIXt")) {
      item_xaxis <- if (is.null(item$xaxis) || identical(item$xaxis, "x")) {
        "xaxis"
      } else {
        sub("^x", "xaxis", item$xaxis)
      }
      item_xlim <- xlim[[item_xaxis]]
    }
    window_key <- viewport_xlim_key(item_xlim)
    previous <- if (reuse_series) previous_view$series[[i]] else NULL
    if (!is.null(previous) && identical(previous$window, window_key)) {
      series_views[[i]] <- previous
      traces <- c(traces, previous$traces)
      client_points <- client_points + previous$client_points
      next
    }

    line_name <- if (!is.null(item$line_name)) {
      item$line_name
    } else if (!is.null(meta$line_name)) {
      meta$line_name
    } else {
      paste("Series", i)
    }
    line_color <- if (!is.null(item$line_color)) {
      item$line_color
    } else if (!is.null(meta$line_color)) {
      meta$line_color
    } else {
      "#00454e"
    }
    line_width <- if (!is.null(item$line_width)) {
      item$line_width
    } else if (!is.null(meta$line_width)) {
      meta$line_width
    } else {
      1.4
    }

    line_summary <- NULL
    if (
      NROW(item$trace_data) > 0 &&
        all(c(x_col, y_col) %in% names(item$trace_data))
    ) {
      line_summary <- viewport_ribbon_resample(
        data = item$trace_data,
        x_col = x_col,
        line_col = y_col,
        line_hover_x_col = item$line_hover_x_col,
        xlim = item_xlim,
        n_bins = n_bins,
        prepared = item$prepared_trace,
        stable_gaps = TRUE
      )
    }

    band_summary <- NULL
    if (NROW(item$range_data) > 0) {
      band_defs <- item$band_defs
      if (is.null(band_defs)) {
        band_defs <- meta$band_defs
      }
      if (is.null(band_defs)) {
        band_names <- meta$band_names
        if (is.null(band_names)) {
          band_names <- list(historic = "Historic", typical = "Typical")
        }

        band_defs <- list()
        band_defs[[band_names$historic]] <- c("min", "max")
        band_defs[[band_names$typical]] <- c("q25", "q75")
      }

      required_band_cols <- unique(unlist(band_defs, use.names = FALSE))
      if (
        length(band_defs) > 0 &&
          all(c(range_x_col, required_band_cols) %in% names(item$range_data))
      ) {
        band_summary <- viewport_ribbon_resample(
          data = item$range_data,
          x_col = range_x_col,
          line_col = NULL,
          bands = band_defs,
          band_hover_x_col = item$range_hover_x_col,
          xlim = item_xlim,
          n_bins = n_bins,
          prepared = item$prepared_range
        )
      }
    }

    xaxis <- item$xaxis
    yaxis <- item$yaxis
    item_bundle <- viewport_ribbon_trace_bundle(
      summary = list(
        line = if (!is.null(line_summary)) {
          line_summary$line
        } else {
          data.table::data.table()
        },
        bands = if (!is.null(band_summary)) {
          band_summary$bands
        } else {
          list()
        },
        meta = NULL
      ),
      line_name = line_name,
      line_color = line_color,
      line_width = line_width,
      band_styles = meta$band_styles,
      hover = hover,
      line_showlegend = if (!is.null(item$line_showlegend)) {
        item$line_showlegend
      } else {
        TRUE
      },
      line_legendgroup = if (!is.null(item$line_legendgroup)) {
        item$line_legendgroup
      } else {
        line_name
      },
      band_showlegend = if (!is.null(item$band_showlegend)) {
        item$band_showlegend
      } else {
        TRUE
      },
      band_legendgroups = item$band_legendgroups,
      simplify_line = FALSE
    )
    item_traces <- item_bundle$traces
    item_traces <- lapply(
      item_traces,
      viewport_trace_apply_axes,
      xaxis = xaxis,
      yaxis = yaxis
    )
    if (!is.null(item$showlegend) && !isTRUE(item$showlegend)) {
      item_traces <- lapply(item_traces, function(trace) {
        trace$showlegend <- FALSE
        trace
      })
    }

    traces <- c(traces, item_traces)
    client_points <- client_points + item_bundle$client_points
    series_views[[i]] <- list(
      window = window_key,
      traces = item_traces,
      client_points = item_bundle$client_points,
      summary = if (keep_summaries) list(line = line_summary, bands = band_summary)
    )
  }

  window_key <- viewport_xlim_key(xlim)
  status_bundle <- if (identical(previous_view$window, window_key)) {
    previous_view$status
  } else {
    viewport_status_band_trace_bundle(payload$status_bands, xlim = xlim)
  }
  if (status_bundle$trace_count > 0) {
    traces <- c(traces, status_bundle$traces)
    client_points <- client_points + status_bundle$client_points
  }

  layout_args <- payload$layout
  if (is.null(layout_args)) {
    layout_args <- list()
  }
  if (!is.null(legend_orientation)) {
    if (is.null(layout_args$legend)) {
      layout_args$legend <- list()
    }
    layout_args$legend$orientation <- legend_orientation
  }
  if (is.null(layout_args$legend)) {
    layout_args$legend <- list()
  }
  if (is.null(layout_args$legend$groupclick)) {
    layout_args$legend$groupclick <- "togglegroup"
  }
  layout_args <- viewport_layout_apply_xlim(
    layout_args,
    xlim = xlim,
    xaxis_names = payload$xaxis_names
  )

  p <- NULL
  if (isTRUE(build_plot)) {
    p <- plotly::plot_ly(source = source)
    for (trace in traces) {
      p <- do.call(plotly::add_trace, c(list(p = p), trace))
    }
    if (length(layout_args) > 0) {
      p <- do.call(plotly::layout, c(list(p = p), layout_args))
    }

    config_args <- payload$config
    if (is.null(config_args)) {
      config_args <- list()
    }
    p <- do.call(plotly::config, c(list(p = p), config_args))
    p <- viewport_event_register(p)
  }

  list(
    plot = p,
    trace_bundle = list(
      traces = traces,
      trace_count = length(traces),
      client_points = client_points
    ),
    summaries = if (keep_summaries) lapply(series_views, `[[`, "summary"),
    view = list(n_bins = n_bins, window = window_key, series = series_views, status = status_bundle)
  )
}

# Plotly.restyle takes one array per changed trace, including one-point arrays.
# Return NULL when the browser needs to replace traces of a different shape.
viewport_trace_patch <- function(previous, current) {
  if (length(previous) != length(current)) {
    return(NULL)
  }
  indices <- which(!vapply(seq_along(current), function(i) {
    identical(previous[[i]], current[[i]])
  }, logical(1)))
  columns <- c("x", "y", "text")
  same_style <- vapply(indices, function(i) {
    before <- previous[[i]]
    after <- current[[i]]
    identical(before[setdiff(names(before), columns)], after[setdiff(names(after), columns)])
  }, logical(1))
  if (!all(same_style)) {
    return(NULL)
  }
  data <- lapply(stats::setNames(columns, columns), function(column) {
    lapply(current[indices], function(trace) {
      value <- trace[[column]]
      if (!is.null(value)) I(value)
    })
  })
  list(indices = indices - 1L, data = data)
}
