# Community flood dashboard: a simplified, resident-facing view of the flood
# dashboard. Communities are drawn as the drainage area of their key gauge(s)
# (encoding 0 in flood_vulnerable_gauges_encoded.json). Clicking an area shrinks
# the map to the left and shows this year's water level (and flow, where
# measured) against the historical range.

# Drainage polygons are large (up to ~110k vertices) and do not change during a
# session, so they are simplified in the database and cached for the process.
.community_flood_cache <- new.env(parent = emptyenv())

cfd_or <- function(a, b) if (is.null(a) || !length(a)) b else a

# Lookback windows offered under "Advanced", in days.
.community_flood_lookbacks <- c("1y" = 365L, "6m" = 182L, "14d" = 14L, "1w" = 7L)

community_flood_lookback_days <- function(lookback) {
    days <- .community_flood_lookbacks[cfd_or(lookback, "14d")]
    if (is.na(days)) 14L else unname(days)
}

#' Oct 1 that starts the water year containing `date`
#' @keywords internal
#' @noRd
community_flood_water_year_start <- function(date) {
    y <- as.integer(format(date, "%Y")) - (as.integer(format(date, "%m")) < 10L)
    as.Date(paste0(y, "-10-01"))
}

#' Plain-language strings for the community flood dashboard
#' @keywords internal
#' @noRd
community_flood_text <- function(key, lang = "en") {
    strings <- list(
        title = c(
            en = "Community flood dashboard",
            fr = "Tableau de bord des crues par collectivit\u00e9"
        ),
        map_hint = c(
            en = "Click a community's area on the map to see current water conditions.",
            fr = "Cliquez sur la zone d'une collectivit\u00e9 pour voir les conditions actuelles de l'eau."
        ),
        back = c(
            en = "All communities",
            fr = "Toutes les collectivit\u00e9s"
        ),
        area_note = c(
            en = "The shaded area is the land that drains to the river or lake at %s.",
            fr = "La zone ombr\u00e9e correspond au territoire qui s'\u00e9coule vers la rivi\u00e8re ou le lac \u00e0 %s."
        ),
        plot_note = c(
            en = "The line shows recent values. The shaded bands show the range seen in past years at the same time of year.",
            fr = "La ligne montre les valeurs quotidiennes de cette ann\u00e9e. Les bandes ombr\u00e9es montrent l'\u00e9tendue observ\u00e9e les ann\u00e9es pass\u00e9es \u00e0 la m\u00eame p\u00e9riode."
        ),
        water_level = c(en = "Water level", fr = "Niveau d'eau"),
        water_flow = c(en = "Water flow", fr = "D\u00e9bit"),
        precipitation = c(en = "Precipitation", fr = "Pr\u00e9cipitations"),
        air_temperature = c(en = "Air temperature", fr = "Temp\u00e9rature de l'air"),
        hydro_station = c(en = "River or lake gauge", fr = "Station hydrom\u00e9trique"),
        met_station = c(en = "Weather station", fr = "Station m\u00e9t\u00e9orologique"),
        selected_station = c(en = "Selected station", fr = "Station s\u00e9lectionn\u00e9e"),
        station_hint = c(
            en = "Click another station on the map to see its data.",
            fr = "Cliquez sur une autre station de la carte pour voir ses donn\u00e9es."
        ),
        stations_legend = c(en = "Stations", fr = "Stations"),
        meteogram_title = c(
            en = "Weather across the drainage area",
            fr = "M\u00e9t\u00e9o sur le bassin versant"
        ),
        advanced = c(en = "Advanced", fr = "Options avanc\u00e9es"),
        lookback = c(en = "Look back", fr = "P\u00e9riode affich\u00e9e"),
        lookback_1y = c(en = "1 year", fr = "1 an"),
        lookback_6m = c(en = "6 months", fr = "6 mois"),
        lookback_14d = c(en = "14 days", fr = "14 jours"),
        lookback_1w = c(en = "1 week", fr = "1 semaine"),
        lookback_help = c(
            en = "For 14 days or 1 week, each day's mean temperature is written on the weather plot.",
            fr = "Pour 14 jours ou 1 semaine, la temp\u00e9rature moyenne de chaque jour est inscrite sur le graphique m\u00e9t\u00e9o."
        ),
        meteogram_note = c(
            en = "Daily averages for the whole drainage area, estimated from %d weather station(s) by inverse-distance weighting.",
            fr = "Moyennes quotidiennes pour tout le bassin versant, estim\u00e9es \u00e0 partir de %d station(s) m\u00e9t\u00e9orologique(s) par pond\u00e9ration inverse \u00e0 la distance."
        ),
        no_met = c(
            en = "No weather stations with data this year in this drainage area.",
            fr = "Aucune station m\u00e9t\u00e9orologique avec des donn\u00e9es cette ann\u00e9e dans ce bassin."
        ),
        precip_daily = c(en = "Precipitation", fr = "Pr\u00e9cipitations"),
        temp_daily = c(en = "Mean temperature", fr = "Temp\u00e9rature moyenne"),
        temp_min = c(en = "Minimum temperature", fr = "Temp\u00e9rature minimale"),
        temp_max = c(en = "Maximum temperature", fr = "Temp\u00e9rature maximale"),
        precip_cumulative = c(
            en = "Cumulative precipitation (water year, from Oct 1)",
            fr = "Pr\u00e9cipitations cumul\u00e9es (ann\u00e9e hydrologique, depuis le 1er oct.)"
        ),
        precip_axis = c(en = "Precipitation (mm)", fr = "Pr\u00e9cipitations (mm)"),
        temp_axis = c(en = "Temperature (\u00b0C)", fr = "Temp\u00e9rature (\u00b0C)"),
        no_data = c(
            en = "No recent measurements are available for this community.",
            fr = "Aucune mesure r\u00e9cente n'est disponible pour cette collectivit\u00e9."
        ),
        plot_failed = c(
            en = "This plot could not be created.",
            fr = "Ce graphique n'a pas pu \u00eatre cr\u00e9\u00e9."
        ),
        map_failed = c(
            en = "Community areas could not be loaded.",
            fr = "Les zones des collectivit\u00e9s n'ont pas pu \u00eatre charg\u00e9es."
        )
    )
    lang <- if (identical(lang, "fr")) "fr" else "en"
    strings[[key]][[lang]]
}

#' Key gauges (encoding 0) for each flood-vulnerable community
#' @return Data frame with columns community, gauge_name, location_code.
#' @keywords internal
#' @noRd
community_flood_key_gauges <- function() {
    fva <- jsonlite::fromJSON(
        system.file(
            "extdata/flood_vulnerable_gauges_encoded.json",
            package = "YGwater",
            mustWork = TRUE
        ),
        simplifyVector = FALSE
    )
    rows <- lapply(names(fva), function(community) {
        gauges <- fva[[community]]
        do.call(rbind, lapply(names(gauges), function(gauge_name) {
            entries <- gauges[[gauge_name]]
            codes <- vapply(
                entries,
                function(e) as.character(cfd_or(e$location_code, NA_character_)),
                character(1)
            )
            encodings <- vapply(
                entries,
                function(e) suppressWarnings(as.numeric(cfd_or(e$encoding, NA))),
                numeric(1)
            )
            key <- codes[!is.na(encodings) & encodings == 0]
            if (!length(key)) {
                return(NULL)
            }
            data.frame(
                community = community,
                gauge_name = gauge_name,
                location_code = key,
                stringsAsFactors = FALSE
            )
        }))
    })
    do.call(rbind, rows)
}

#' Community drainage areas with label positions
#'
#' One (multi)polygon per community: the union of the drainage basins of its
#' key gauges. Labels sit at the first key gauge, which is at or near the
#' community. Rows are ordered from largest to smallest so that nested areas
#' are drawn on top of the areas that contain them and stay clickable.
#' @keywords internal
#' @noRd
community_flood_areas <- function(con, tolerance = 0.005) {
    if (!is.null(.community_flood_cache$areas)) {
        return(.community_flood_cache$areas)
    }
    gauges <- community_flood_key_gauges()
    codes_sql <- paste(
        DBI::dbQuoteString(con, unique(gauges$location_code)),
        collapse = ","
    )
    basins <- DBI::dbGetQuery(
        con,
        sprintf(
            paste(
                "SELECT feature_name AS location_code,",
                "  ST_AsText(ST_SimplifyPreserveTopology(",
                "    ST_Transform(geom, 4326), %f)) AS geom_wkt",
                "FROM spatial.vectors",
                "WHERE layer_name = 'Drainage basins'",
                "  AND feature_name IN (%s)"
            ),
            tolerance,
            codes_sql
        )
    )
    locations <- DBI::dbGetQuery(
        con,
        sprintf(
            paste(
                "SELECT location_code, latitude, longitude",
                "FROM public.locations",
                "WHERE location_code IN (%s)"
            ),
            codes_sql
        )
    )
    basins <- sf::st_as_sf(basins, wkt = "geom_wkt", crs = 4326)
    basins <- sf::st_make_valid(basins)

    areas <- lapply(unique(gauges$community), function(community) {
        codes <- gauges$location_code[gauges$community == community]
        geoms <- sf::st_geometry(basins[basins$location_code %in% codes, ])
        if (!length(geoms)) {
            return(NULL)
        }
        geom <- tryCatch(
            sf::st_union(geoms),
            error = function(e) sf::st_combine(geoms)
        )
        label <- locations[match(codes, locations$location_code), ]
        label <- label[stats::complete.cases(label[, c("latitude", "longitude")]), ]
        if (!nrow(label)) {
            centre <- sf::st_coordinates(sf::st_point_on_surface(geom))
            label <- data.frame(longitude = centre[1, 1], latitude = centre[1, 2])
        }
        sf::st_sf(
            community = community,
            label_lng = label$longitude[[1]],
            label_lat = label$latitude[[1]],
            geometry = sf::st_sfc(geom[[1]], crs = 4326)
        )
    })
    areas <- do.call(rbind, areas[!vapply(areas, is.null, logical(1))])
    areas$area_km2 <- as.numeric(sf::st_area(areas)) / 1e6
    areas <- areas[order(areas$area_km2, decreasing = TRUE), ]
    .community_flood_cache$areas <- areas
    areas
}

#' Classify a location code as a hydrometric gauge or a weather station
#' @return "hydro", "met" or NA (snow courses, wells, etc. are not shown).
#' @keywords internal
#' @noRd
community_flood_station_type <- function(location_code) {
    ifelse(
        grepl("-MET-|-M[0-9]+[A-Z]?$", location_code),
        "met",
        ifelse(
            grepl("^[0-9]{2}[A-Z]{2}[0-9]{3}$", location_code),
            "hydro",
            NA_character_
        )
    )
}

#' Stations in a community's drainage area and the series to plot for each
#'
#' Stations come from the community's entry in
#' flood_vulnerable_gauges_encoded.json. Gauges get water level and flow;
#' weather stations get total precipitation and air temperature. Series that
#' stopped reporting before the start of last year are dropped. For each
#' station and parameter a daily mean is preferred over raw values, and daily
#' minimum/maximum series are skipped.
#' @return Data frame with one row per station and parameter, key gauge(s)
#'   first.
#' @keywords internal
#' @noRd
community_flood_stations <- function(con, community) {
    fva <- jsonlite::fromJSON(
        system.file(
            "extdata/flood_vulnerable_gauges_encoded.json",
            package = "YGwater",
            mustWork = TRUE
        ),
        simplifyVector = FALSE
    )
    entries <- unlist(fva[[community]], recursive = FALSE, use.names = FALSE)
    codes <- unique(vapply(
        entries,
        function(e) as.character(cfd_or(e$location_code, NA_character_)),
        character(1)
    ))
    codes <- codes[!is.na(codes) & !is.na(community_flood_station_type(codes))]
    if (!length(codes)) {
        return(data.frame())
    }
    dat <- DBI::dbGetQuery(
        con,
        sprintf(
            paste(
                "SELECT ts.timeseries_id, l.location_code, l.name AS location_name,",
                "  l.latitude, l.longitude, p.param_name, ts.end_datetime,",
                "  at.aggregation_type",
                "FROM continuous.timeseries ts",
                "JOIN public.locations l ON l.location_id = ts.location_id",
                "JOIN public.parameters p ON p.parameter_id = ts.parameter_id",
                "LEFT JOIN continuous.aggregation_types at",
                "  ON at.aggregation_type_id = ts.aggregation_type_id",
                "WHERE l.location_code IN (%s)",
                "  AND p.param_name IN ('water level', 'water flow',",
                "    'precipitation, total', 'temperature, air')",
                "  AND ts.end_datetime >= date_trunc('year', now()) - interval '1 year'",
                "  AND l.latitude IS NOT NULL AND l.longitude IS NOT NULL"
            ),
            paste(DBI::dbQuoteString(con, codes), collapse = ",")
        )
    )
    if (!nrow(dat)) {
        return(dat)
    }
    dat$station_type <- community_flood_station_type(dat$location_code)
    keep <- (dat$station_type == "hydro" &
        dat$param_name %in% c("water level", "water flow")) |
        (dat$station_type == "met" &
            dat$param_name %in% c("precipitation, total", "temperature, air"))
    keep <- keep & !dat$aggregation_type %in% c("minimum", "maximum")
    dat <- dat[keep, ]
    if (!nrow(dat)) {
        return(dat)
    }
    # One series per station and parameter.
    agg_pref <- match(dat$aggregation_type, c("(min+max)/2", "sum", "instantaneous"))
    agg_pref[is.na(agg_pref)] <- 4L
    dat <- dat[order(agg_pref, -as.numeric(dat$end_datetime)), ]
    dat <- dat[!duplicated(dat[, c("location_code", "param_name")]), ]

    key <- community_flood_key_gauges()
    key <- key$location_code[key$community == community]
    dat$is_key <- dat$location_code %in% key
    dat$param_order <- match(
        dat$param_name,
        c("water level", "water flow", "precipitation, total", "temperature, air")
    )
    dat[order(
        !dat$is_key,
        match(dat$location_code, key),
        dat$station_type,
        dat$location_name,
        dat$param_order
    ), ]
}

#' Inverse-distance weights from stations to points spread over a basin
#'
#' Points are laid on a regular grid inside the basin (in Yukon Albers,
#' EPSG:3578). Each row of the result holds one grid point's weights
#' 1 / d^2 (d in km, floored at 1 km) to every station; rows are not
#' normalised, so a day's estimate can drop stations that did not report.
#' @keywords internal
#' @noRd
community_flood_idw_weights <- function(area, stations, n_points = 300, power = 2) {
    area <- sf::st_transform(sf::st_geometry(area), 3578)
    grid <- suppressMessages(sf::st_sample(area, n_points, type = "regular"))
    if (!length(grid)) {
        grid <- suppressWarnings(sf::st_point_on_surface(area))
    }
    pts <- sf::st_transform(
        sf::st_as_sf(stations, coords = c("longitude", "latitude"), crs = 4326),
        3578
    )
    d_km <- matrix(
        as.numeric(sf::st_distance(grid, pts)) / 1000,
        nrow = length(grid)
    )
    1 / pmax(d_km, 1)^power
}

#' Basin-average daily precipitation and temperature for the current year
#'
#' Daily station values (precipitation totals and mean air temperature from
#' continuous.measurements_calculated_daily) are combined by inverse-distance
#' weighting onto a grid over the community's drainage area, then averaged
#' over the grid. Each day uses only the stations that reported that day.
#' @param stations Output of community_flood_stations().
#' @param area The community's row of community_flood_areas().
#' @return list(daily = data.frame(date, precip_mm, temp_c),
#'   n_precip, n_temp) or NULL when there are no met stations.
#' @keywords internal
#' @noRd
community_flood_basin_met <- function(con, stations, area) {
    met <- stations[
        stations$station_type == "met" &
            stations$param_name %in% c("precipitation, total", "temperature, air"),
    ]
    if (!nrow(met)) {
        return(NULL)
    }
    # Start at the water year (Oct 1) containing the longest lookback, so the
    # cumulative precipitation is complete for any window shown.
    start <- community_flood_water_year_start(
        Sys.Date() - max(.community_flood_lookbacks)
    )
    vals <- DBI::dbGetQuery(
        con,
        sprintf(
            paste(
                "SELECT timeseries_id, date, value",
                "FROM continuous.measurements_calculated_daily",
                "WHERE timeseries_id IN (%s) AND date >= %s AND value IS NOT NULL"
            ),
            paste(met$timeseries_id, collapse = ","),
            DBI::dbQuoteString(con, as.character(start))
        )
    )
    dates <- seq(start, Sys.Date(), by = "day")
    vals$date <- as.Date(vals$date)

    basin_series <- function(param) {
        m <- met[met$param_name == param, ]
        m <- m[m$timeseries_id %in% vals$timeseries_id, ]
        if (!nrow(m)) {
            return(list(values = rep(NA_real_, length(dates)), n = 0L))
        }
        # Stations x days, NA where a station did not report.
        x <- matrix(NA_real_, nrow(m), length(dates))
        v <- vals[vals$timeseries_id %in% m$timeseries_id & vals$date %in% dates, ]
        x[cbind(match(v$timeseries_id, m$timeseries_id), match(v$date, dates))] <- v$value
        w <- community_flood_idw_weights(area, m)
        reported <- !is.na(x)
        x[!reported] <- 0
        num <- w %*% x
        den <- w %*% (reported * 1)
        est <- colMeans(num / den)
        est[colSums(reported) == 0] <- NA_real_
        list(values = as.numeric(est), n = nrow(m))
    }
    precip <- basin_series("precipitation, total")
    temp <- basin_series("temperature, air")
    list(
        daily = data.frame(
            date = dates,
            precip_mm = precip$values,
            temp_c = temp$values
        ),
        n_precip = precip$n,
        n_stations = length(unique(met$location_code[
            met$timeseries_id %in% vals$timeseries_id
        ])),
        n_temp = temp$n
    )
}

#' Met stations from any community within a distance of a basin
#'
#' Fallback for drainage areas whose own station list has no weather
#' stations (e.g. Aishihik).
#' @keywords internal
#' @noRd
community_flood_nearby_met <- function(con, area, max_km = 100) {
    all <- lapply(unique(community_flood_key_gauges()$community), function(cm) {
        tryCatch(community_flood_stations(con, cm), error = function(e) NULL)
    })
    all <- do.call(rbind, lapply(all, function(d) {
        if (is.null(d) || !nrow(d)) return(NULL)
        d[d$station_type == "met", c("timeseries_id", "location_code",
            "location_name", "latitude", "longitude", "param_name", "station_type")]
    }))
    if (is.null(all) || !nrow(all)) {
        return(data.frame())
    }
    all <- all[!duplicated(all$timeseries_id), ]
    pts <- sf::st_as_sf(all, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
    d_km <- as.numeric(sf::st_distance(
        sf::st_transform(pts, 3578),
        sf::st_transform(sf::st_geometry(area), 3578)
    )) / 1000
    all[d_km <= max_km, ]
}

#' Met series used for a basin's meteogram
#'
#' A community's own station list can miss weather stations in or next to its
#' basin (Mayo's lists Withers Lake, which has no air temperature, while Mayo
#' ECCC Met is listed under Dawson). So met stations from every community that
#' lie within `near_km` of the basin are added. If precipitation or
#' temperature then has fewer than `min_stations` stations, the search widens
#' to `wide_km`.
#' @keywords internal
#' @noRd
community_flood_met_stations <- function(con, stations, area, near_km = 50,
                                         wide_km = 100, min_stations = 3) {
    cols <- c("timeseries_id", "location_code", "location_name", "latitude",
        "longitude", "param_name", "station_type")
    own <- if (nrow(stations)) stations[stations$station_type == "met", cols] else NULL
    combine <- function(...) {
        d <- do.call(rbind, list(...))
        if (is.null(d) || !nrow(d)) return(data.frame())
        d[!duplicated(d$timeseries_id), ]
    }
    met <- combine(own, community_flood_nearby_met(con, area, near_km))
    n_param <- vapply(
        c("precipitation, total", "temperature, air"),
        function(param) if (nrow(met)) sum(met$param_name == param) else 0L,
        integer(1)
    )
    if (any(n_param < min_stations)) {
        met <- combine(met, community_flood_nearby_met(con, area, wide_km))
    }
    met
}

#' Basin-average daily minimum and maximum air temperature
#'
#' For each met station, daily min/max come from its sub-daily temperature
#' readings (continuous.measurements_continuous, grouped by Yukon local date)
#' or, for stations without sub-daily data, from its daily minimum/maximum
#' series. Station values are then combined over the basin by the same
#' inverse-distance weighting as the daily means. Only the last
#' `lookback_days` are loaded, which keeps the query fast.
#' @param met Output of community_flood_met_stations().
#' @return data.frame(date, tmin_c, tmax_c) or NULL.
#' @keywords internal
#' @noRd
community_flood_basin_minmax <- function(con, met, area, lookback_days) {
    if (!nrow(met)) {
        return(NULL)
    }
    codes <- unique(met$location_code)
    ts <- DBI::dbGetQuery(
        con,
        sprintf(
            paste(
                "SELECT ts.timeseries_id, l.location_code, l.latitude, l.longitude,",
                "  at.aggregation_type",
                "FROM continuous.timeseries ts",
                "JOIN public.locations l ON l.location_id = ts.location_id",
                "JOIN public.parameters p ON p.parameter_id = ts.parameter_id",
                "LEFT JOIN continuous.aggregation_types at",
                "  ON at.aggregation_type_id = ts.aggregation_type_id",
                "WHERE p.param_name = 'temperature, air' AND l.location_code IN (%s)"
            ),
            paste(DBI::dbQuoteString(con, codes), collapse = ",")
        )
    )
    if (!nrow(ts)) {
        return(NULL)
    }
    today <- Sys.Date()
    dates <- seq(today - lookback_days + 1L, today, by = "day")
    start <- DBI::dbQuoteString(con, as.character(min(dates)))

    inst <- ts[ts$aggregation_type %in% "instantaneous", ]
    sub_daily <- if (nrow(inst)) {
        DBI::dbGetQuery(
            con,
            sprintf(
                paste(
                    "SELECT timeseries_id,",
                    "  (datetime AT TIME ZONE 'Etc/GMT+7')::date AS date,",
                    "  min(value) AS tmin, max(value) AS tmax",
                    "FROM continuous.measurements_continuous",
                    "WHERE timeseries_id IN (%s) AND value IS NOT NULL",
                    "  AND datetime >= (%s::date)::timestamp AT TIME ZONE 'Etc/GMT+7'",
                    "GROUP BY 1, 2"
                ),
                paste(inst$timeseries_id, collapse = ","),
                start
            )
        )
    } else {
        data.frame()
    }
    if (nrow(sub_daily)) {
        sub_daily$location_code <- inst$location_code[
            match(sub_daily$timeseries_id, inst$timeseries_id)
        ]
    }

    # Daily min/max series, for stations with no sub-daily readings.
    extremes <- ts[
        ts$aggregation_type %in% c("minimum", "maximum") &
            !ts$location_code %in% unique(sub_daily$location_code),
    ]
    daily <- if (nrow(extremes)) {
        d <- DBI::dbGetQuery(
            con,
            sprintf(
                paste(
                    "SELECT timeseries_id, date, value",
                    "FROM continuous.measurements_calculated_daily",
                    "WHERE timeseries_id IN (%s) AND date >= %s AND value IS NOT NULL"
                ),
                paste(extremes$timeseries_id, collapse = ","),
                start
            )
        )
        if (nrow(d)) {
            i <- match(d$timeseries_id, extremes$timeseries_id)
            d$location_code <- extremes$location_code[i]
            is_min <- extremes$aggregation_type[i] == "minimum"
            d$tmin <- ifelse(is_min, d$value, NA_real_)
            d$tmax <- ifelse(is_min, NA_real_, d$value)
        }
        d
    } else {
        data.frame()
    }

    cols <- c("location_code", "date", "tmin", "tmax")
    vals <- rbind(
        if (nrow(sub_daily)) sub_daily[, cols] else NULL,
        if (nrow(daily)) daily[, cols] else NULL
    )
    if (is.null(vals) || !nrow(vals)) {
        return(NULL)
    }
    vals$date <- as.Date(vals$date)
    vals$tmin <- as.numeric(vals$tmin)
    vals$tmax <- as.numeric(vals$tmax)
    vals <- vals[vals$date %in% dates, ]

    # One station value per day: the extremes across that station's series.
    stations <- ts[!duplicated(ts$location_code), c("location_code", "latitude", "longitude")]
    stations <- stations[stations$location_code %in% vals$location_code, ]
    if (!nrow(stations)) {
        return(NULL)
    }
    w <- community_flood_idw_weights(area, stations)
    basin <- function(field, fun) {
        x <- matrix(NA_real_, nrow(stations), length(dates))
        for (k in seq_len(nrow(stations))) {
            v <- vals[vals$location_code == stations$location_code[[k]] & !is.na(vals[[field]]), ]
            if (!nrow(v)) next
            agg <- tapply(v[[field]], v$date, fun)
            x[k, match(as.Date(names(agg)), dates)] <- as.numeric(agg)
        }
        reported <- !is.na(x)
        x[!reported] <- 0
        est <- colMeans((w %*% x) / (w %*% (reported * 1)))
        est[colSums(reported) == 0] <- NA_real_
        as.numeric(est)
    }
    data.frame(
        date = dates,
        tmin_c = basin("tmin", min),
        tmax_c = basin("tmax", max)
    )
}

#' Basin meteogram: daily precipitation bars and mean temperature line
#' @keywords internal
#' @noRd
community_flood_meteogram <- function(met, lang = "en", lookback_days = 14L,
                                      minmax = NULL) {
    d <- met$daily
    today <- Sys.Date()
    first_day <- today - lookback_days + 1L
    # Half a day of padding so the first and last bars are whole.
    x_range <- format(
        as.POSIXct(c(first_day, today), tz = "UTC") + c(-12, 12) * 3600,
        "%Y-%m-%d %H:%M"
    )
    short <- lookback_days <= 14L
    x_axis <- list(title = "", range = x_range, tickformat = "%b %-d")
    if (short) {
        # One tick per day for a week, every second day for 14 days. Leave
        # dtick unset otherwise: a NULL is sent as [] and read as daily.
        x_axis$dtick <- 86400000 * (if (lookback_days > 7L) 2 else 1)
    }
    # Water year runs Oct 1 - Sep 30; days without any report add nothing.
    water_year <- as.integer(format(d$date, "%Y")) +
        (as.integer(format(d$date, "%m")) >= 10L)
    precip0 <- ifelse(is.na(d$precip_mm), 0, d$precip_mm)
    d$precip_cum <- stats::ave(precip0, water_year, FUN = cumsum)
    d$precip_cum[is.na(d$precip_mm) & cumsum(!is.na(d$precip_mm)) == 0] <- NA_real_
    # Break the cumulative line where it resets on Oct 1 rather than drawing
    # a vertical drop: insert an empty point just before each reset.
    cum <- d[, c("date", "precip_cum")]
    cum$date <- as.POSIXct(paste(cum$date, "12:00"), tz = "UTC")
    resets <- which(diff(water_year) != 0) + 1L
    if (length(resets)) {
        gaps <- data.frame(
            date = cum$date[resets] - 6 * 3600,
            precip_cum = NA_real_
        )
        cum <- rbind(cum, gaps)
        cum <- cum[order(cum$date), ]
    }
    # Traces: 0 = daily precipitation, 1 = temperature, 2 = cumulative.
    # Showing one precipitation trace from the legend hides the other.
    toggle_js <- paste(
        "function(el) {",
        "  el.on('plotly_legendclick', function(ev) {",
        "    var i = ev.curveNumber;",
        "    if (i !== 0 && i !== 2) return true;",
        "    var other = i === 0 ? 2 : 0;",
        "    var vis = el.data[i].visible;",
        "    var hidden = vis === 'legendonly' || vis === false;",
        "    if (!hidden) return true;",
        "    Plotly.restyle(el, {visible: [true, 'legendonly']}, [i, other]);",
        "    return false;",
        "  });",
        "}"
    )
    # For short windows, write each day's mean temperature above the line
    # (added last, so the legend-toggle trace indices above stay 0-2).
    add_temp_labels <- function(p) {
        lab <- d[d$date >= first_day & d$date <= today & !is.na(d$temp_c), ]
        if (!short || !nrow(lab)) {
            return(p)
        }
        plotly::add_text(
            p,
            data = lab,
            x = ~date,
            y = ~temp_c,
            text = sprintf("%.0f\u00b0", lab$temp_c),
            textposition = "top center",
            textfont = list(color = "#991b1b", size = 11),
            showlegend = FALSE,
            legendgroup = "temp_mean",
            hoverinfo = "skip",
            inherit = FALSE
        )
    }
    # Basin daily minimum and maximum, hidden until switched on in the legend
    # (traces 3 and 4).
    add_minmax <- function(p) {
        if (is.null(minmax) || !nrow(minmax)) {
            return(p)
        }
        p |>
            plotly::add_lines(
                data = minmax,
                x = ~date,
                y = ~tmin_c,
                name = community_flood_text("temp_min", lang),
                line = list(color = "#7c3aed", width = 1.2, dash = "dot"),
                visible = "legendonly",
                connectgaps = FALSE,
                hovertemplate = "%{x|%b %d}: %{y:.1f} \u00b0C<extra></extra>",
                inherit = FALSE
            ) |>
            plotly::add_lines(
                data = minmax,
                x = ~date,
                y = ~tmax_c,
                name = community_flood_text("temp_max", lang),
                line = list(color = "#ea580c", width = 1.2, dash = "dot"),
                visible = "legendonly",
                connectgaps = FALSE,
                hovertemplate = "%{x|%b %d}: %{y:.1f} \u00b0C<extra></extra>",
                inherit = FALSE
            )
    }
    plotly::plot_ly(d, x = ~date) |>
        plotly::add_bars(
            y = ~precip_mm,
            name = community_flood_text("precip_daily", lang),
            marker = list(color = "#3b82f6"),
            yaxis = "y2",
            hovertemplate = "%{x|%b %d}: %{y:.1f} mm<extra></extra>"
        ) |>
        plotly::add_lines(
            y = ~temp_c,
            name = community_flood_text("temp_daily", lang),
            # The daily labels share this group, so hiding the mean hides them.
            legendgroup = "temp_mean",
            line = list(color = "#dc2626", width = 1.5),
            connectgaps = FALSE,
            hovertemplate = "%{x|%b %d}: %{y:.1f} \u00b0C<extra></extra>"
        ) |>
        plotly::add_lines(
            data = cum,
            x = ~date,
            y = ~precip_cum,
            connectgaps = FALSE,
            name = community_flood_text("precip_cumulative", lang),
            line = list(color = "#1d4ed8", width = 2),
            yaxis = "y2",
            visible = "legendonly",
            hovertemplate = "%{x|%b %d}: %{y:.0f} mm<extra></extra>"
        ) |>
        plotly::layout(
            xaxis = x_axis,
            yaxis = list(
                title = community_flood_text("temp_axis", lang),
                zeroline = TRUE,
                zerolinecolor = "#94a3b8"
            ),
            yaxis2 = list(
                title = community_flood_text("precip_axis", lang),
                overlaying = "y",
                side = "right",
                showgrid = FALSE,
                rangemode = "tozero"
            ),
            legend = list(orientation = "h", y = -0.15),
            margin = list(r = 60),
            bargap = 0
        ) |>
        plotly::config(displaylogo = FALSE) |>
        add_minmax() |>
        add_temp_labels() |>
        htmlwidgets::onRender(toggle_js)
}

#' Community flood dashboard UI module
#' @param id Module identifier.
#' @param language Reactive values with `abbrev` ("en" or "fr").
#' @keywords internal
#' @noRd
communityFloodDashboardUIMod <- function(id, language) {
    ns <- shiny::NS(id)
    lang <- cfd_or(language$abbrev, "en")
    layout_id <- ns("layout")
    map_id <- ns("map")

    css <- sprintf(
        paste(
            "#%1$s { display:grid; grid-template-columns: minmax(0, 1fr) 0fr;",
            "  gap:0; height: calc(100vh - 230px); min-height: 420px;",
            "  transition: grid-template-columns 0.45s ease, gap 0.45s ease; }",
            "#%1$s.cfd-selected { grid-template-columns: minmax(240px, 30%%) minmax(0, 1fr); gap:1rem; }",
            "#%1$s .cfd-map-pane { display:flex; flex-direction:column; min-width:0; min-height:0; }",
            "#%1$s .cfd-map-pane .leaflet-container { flex:1 1 auto; border-radius:0.5rem; }",
            "#%1$s .cfd-map-hint { margin:0 0 0.5rem 0; color:#475569; }",
            "#%1$s .cfd-plot-pane { min-width:0; min-height:0; overflow:hidden; opacity:0;",
            "  transition: opacity 0.3s ease; }",
            "#%1$s.cfd-selected .cfd-plot-pane { opacity:1; }",
            "#%1$s .cfd-plot-header { display:flex; align-items:center; justify-content:space-between;",
            "  gap:0.75rem; margin-bottom:0.25rem; }",
            "#%1$s .cfd-plot-header h3 { margin:0; }",
            "#%1$s .cfd-note { color:#475569; margin-bottom:0.75rem; }",
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout > .main { overflow-y:auto; padding:0 2.4rem 0 0; }",
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout:not(.sidebar-collapsed) > .main { padding:0 0.5rem 0 0; }",
            # Collapsed, the toggle is a slim vertical tab labelled Advanced.
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout > .collapse-toggle {",
            "  top:0; right:0; width:1.9rem; height:auto; padding:0.5rem 0;",
            "  flex-direction:column; gap:0.4rem; align-items:center;",
            "  background:#f1f5f9; border:1px solid #cbd5e1; border-radius:0.4rem; color:#475569; }",
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout > .collapse-toggle:hover { background:#e2e8f0; color:#0f172a; }",
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout.sidebar-collapsed > .collapse-toggle::after {",
            "  content:'%2$s'; writing-mode:vertical-rl; transform:rotate(180deg);",
            "  font-size:0.75rem; font-weight:600; letter-spacing:0.03em; }",
            "#%1$s .cfd-plot-pane .bslib-sidebar-layout > .sidebar { font-size:0.85rem; }",
            "#%1$s .cfd-advanced-title { font-size:0.9rem; font-weight:600; display:inline-flex; gap:0.4rem; align-items:center; }",
            "#%1$s .cfd-advanced-help { font-size:0.78rem; }",
            "#%1$s .cfd-station-type { font-size:0.8rem; color:#475569; font-weight:400; margin-left:0.5rem; }",
            "#%1$s .cfd-community-label { font-weight:700; font-size:12px; color:#0f172a;",
            "  text-shadow: 0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff;",
            "  pointer-events:auto; cursor:pointer; }",
            "@media (max-width: 900px) {",
            "  #%1$s, #%1$s.cfd-selected { grid-template-columns: 1fr; height:auto; }",
            "  #%1$s .cfd-map-pane { height: 60vh; }",
            "  #%1$s.cfd-selected .cfd-map-pane { height: 35vh; }",
            "}"
        ),
        layout_id,
        gsub("'", "\\\\'", community_flood_text("advanced", lang))
    )

    # Toggle the split layout, then resize the map once the column animation
    # ends and zoom to the requested bounds.
    js <- sprintf(
        paste(
            "Shiny.addCustomMessageHandler('%1$s', function(msg) {",
            "  var el = document.getElementById('%2$s');",
            "  if (!el) return;",
            "  var done = false;",
            "  var refit = function() {",
            "    if (done) return; done = true;",
            "    var w = window.HTMLWidgets && HTMLWidgets.find('#%3$s');",
            "    var map = w && w.getMap && w.getMap();",
            "    if (!map) return;",
            "    map.invalidateSize();",
            "    if (msg.bounds) map.fitBounds(msg.bounds, {padding: [20, 20]});",
            "    window.dispatchEvent(new Event('resize'));",
            "  };",
            "  var changed = el.classList.contains('cfd-selected') !== !!msg.selected;",
            "  el.classList.toggle('cfd-selected', !!msg.selected);",
            "  if (changed) {",
            "    el.addEventListener('transitionend', function handler(e) {",
            "      if (e.target !== el) return;",
            "      el.removeEventListener('transitionend', handler); refit();",
            "    });",
            "    setTimeout(refit, 600);",
            "  } else { refit(); }",
            "});",
            # Leaflet 1.3 tooltips cannot be made interactive, so clicks on
            # the permanent community labels are caught here.
            "$(document).off('click.cfd%2$s').on('click.cfd%2$s', '#%2$s .cfd-community-label', function(e) {",
            "  e.stopPropagation();",
            "  Shiny.setInputValue('%4$s', $(this).text(), {priority: 'event'});",
            "});"
        ),
        ns("set-selected"),
        layout_id,
        map_id,
        ns("label_click")
    )

    shiny::tagList(
        shiny::tags$style(shiny::HTML(css)),
        shiny::tags$script(shiny::HTML(js)),
        shiny::h3(community_flood_text("title", lang)),
        shiny::tags$div(
            id = layout_id,
            shiny::tags$div(
                class = "cfd-map-pane",
                shiny::tags$p(
                    class = "cfd-map-hint",
                    community_flood_text("map_hint", lang)
                ),
                leaflet::leafletOutput(map_id, height = "100%")
            ),
            shiny::tags$div(
                class = "cfd-plot-pane",
                # Advanced options sit in a narrow sidebar on the right that
                # starts collapsed; only its toggle shows until opened.
                bslib::layout_sidebar(
                    sidebar = bslib::sidebar(
                        id = ns("advanced"),
                        position = "right",
                        open = "closed",
                        width = 190,
                        title = shiny::tags$span(
                            class = "cfd-advanced-title",
                            shiny::icon("sliders"),
                            community_flood_text("advanced", lang)
                        ),
                        shiny::selectInput(
                            ns("lookback"),
                            community_flood_text("lookback", lang),
                            choices = stats::setNames(
                                names(.community_flood_lookbacks),
                                vapply(
                                    paste0("lookback_", names(.community_flood_lookbacks)),
                                    community_flood_text,
                                    character(1),
                                    lang = lang
                                )
                            ),
                            selected = "14d"
                        ),
                        shiny::tags$p(
                            class = "cfd-note cfd-advanced-help",
                            community_flood_text("lookback_help", lang)
                        )
                    ),
                    border = FALSE,
                    border_radius = FALSE,
                    fillable = FALSE,
                    height = "100%",
                    shiny::uiOutput(ns("plots"))
                )
            )
        )
    )
}

#' Community flood dashboard server module
#' @param id Module identifier.
#' @param language Reactive values with `abbrev` ("en" or "fr").
#' @param inputs Unused, retained for app compatibility.
#' @keywords internal
#' @noRd
communityFloodDashboardMod <- function(id, language, inputs = NULL) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        con <- session$userData$AquaCache
        shiny::req(con)
        lang <- shiny::reactive(cfd_or(language$abbrev, "en"))

        areas <- tryCatch(
            community_flood_areas(con),
            error = function(e) {
                message("Community flood dashboard: ", conditionMessage(e))
                NULL
            }
        )

        selected <- shiny::reactiveVal(NULL)

        all_bounds <- function() {
            bb <- sf::st_bbox(areas)
            list(
                list(bb[["ymin"]], bb[["xmin"]]),
                list(bb[["ymax"]], bb[["xmax"]])
            )
        }

        # Community markers with permanent labels. A label whose gauge sits
        # close to an earlier one (e.g. Klondike next to Dawson) goes on the
        # left so the two do not overlap.
        label_side <- function(labels) {
            side <- rep("right", nrow(labels))
            for (i in seq_len(nrow(labels))[-1]) {
                near <- abs(labels$label_lng[seq_len(i - 1)] - labels$label_lng[[i]]) < 3 &
                    abs(labels$label_lat[seq_len(i - 1)] - labels$label_lat[[i]]) < 0.3 &
                    side[seq_len(i - 1)] == "right"
                if (any(near)) side[[i]] <- "left"
            }
            side
        }
        add_community_labels <- function(m, labels) {
            labels$side <- label_side(labels)
            for (side in unique(labels$side)) {
                m <- leaflet::addCircleMarkers(
                    m,
                    data = labels[labels$side == side, ],
                    lng = ~label_lng,
                    lat = ~label_lat,
                    layerId = ~community,
                    radius = 4,
                    stroke = TRUE,
                    color = "#ffffff",
                    weight = 1.5,
                    fillColor = "#0f172a",
                    fillOpacity = 1,
                    label = ~community,
                    labelOptions = leaflet::labelOptions(
                        noHide = TRUE,
                        direction = side,
                        textOnly = TRUE,
                        className = "cfd-community-label"
                    )
                )
            }
            m
        }

        output$map <- leaflet::renderLeaflet({
            m <- leaflet::leaflet(
                options = leaflet::leafletOptions(zoomSnap = 0.25)
            ) |>
                leaflet::addTiles(
                    urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
                    attribution = "&copy; OpenStreetMap contributors"
                )
            if (is.null(areas) || !nrow(areas)) {
                shiny::showNotification(
                    community_flood_text("map_failed", shiny::isolate(lang())),
                    type = "error"
                )
                return(leaflet::setView(m, lng = -135, lat = 64, zoom = 5))
            }
            bb <- sf::st_bbox(areas)
            m |>
                leaflet::addPolygons(
                    data = areas,
                    layerId = ~community,
                    group = "areas",
                    color = "#1d4ed8",
                    weight = 1.5,
                    opacity = 0.9,
                    fillColor = "#60a5fa",
                    fillOpacity = 0.12,
                    label = ~community,
                    highlightOptions = leaflet::highlightOptions(
                        weight = 3,
                        color = "#1e3a8a",
                        fillOpacity = 0.3,
                        bringToFront = FALSE
                    )
                ) |>
                add_community_labels(sf::st_drop_geometry(areas)) |>
                leaflet::fitBounds(
                    bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]
                )
        })

        select_community <- function(community) {
            if (is.null(areas) || !community %in% areas$community) {
                return()
            }
            selected(community)
        }
        shiny::observeEvent(input$map_shape_click, {
            select_community(input$map_shape_click$id)
        })
        shiny::observeEvent(input$map_marker_click, {
            id <- cfd_or(input$map_marker_click$id, "")
            if (!startsWith(id, "stn:")) {
                select_community(id)
            }
        })
        shiny::observeEvent(input$label_click, {
            select_community(input$label_click)
        })
        shiny::observeEvent(input$back, selected(NULL))
        # A language change re-renders the module UI with the full-width map,
        # so start again from the all-communities view.
        shiny::observeEvent(language$abbrev, selected(NULL), ignoreInit = TRUE)

        # Outline the selected area and switch the layout.
        shiny::observeEvent(selected(), ignoreNULL = FALSE, ignoreInit = TRUE, {
            proxy <- leaflet::leafletProxy("map", session = session) |>
                leaflet::clearGroup("selected")
            community <- selected()
            if (is.null(community)) {
                selected_station(NULL)
                session$sendCustomMessage(
                    ns("set-selected"),
                    list(selected = FALSE, bounds = all_bounds())
                )
                return()
            }
            area <- areas[areas$community == community, ]
            proxy |>
                leaflet::addPolylines(
                    data = sf::st_cast(sf::st_boundary(area), "MULTILINESTRING"),
                    group = "selected",
                    color = "#f97316",
                    weight = 4,
                    opacity = 1
                )
            bb <- sf::st_bbox(area)
            session$sendCustomMessage(
                ns("set-selected"),
                list(
                    selected = TRUE,
                    bounds = list(
                        list(bb[["ymin"]], bb[["xmin"]]),
                        list(bb[["ymax"]], bb[["xmax"]])
                    )
                )
            )
        })

        stations <- shiny::reactive({
            shiny::req(selected())
            tryCatch(
                community_flood_stations(con, selected()),
                error = function(e) {
                    message("Community flood dashboard: ", conditionMessage(e))
                    data.frame()
                }
            )
        })

        basin_met_stations <- shiny::reactive({
            community <- shiny::req(selected())
            tryCatch(
                community_flood_met_stations(
                    con,
                    stations(),
                    areas[areas$community == community, ]
                ),
                error = function(e) {
                    message("Community flood dashboard meteogram: ", conditionMessage(e))
                    data.frame()
                }
            )
        })

        # Loaded per lookback window: the sub-daily query is the slow part.
        basin_minmax <- shiny::reactive({
            community <- shiny::req(selected())
            tryCatch(
                community_flood_basin_minmax(
                    con,
                    basin_met_stations(),
                    areas[areas$community == community, ],
                    community_flood_lookback_days(input$lookback)
                ),
                error = function(e) {
                    message("Community flood dashboard min/max: ", conditionMessage(e))
                    NULL
                }
            )
        })

        basin_met <- shiny::reactive({
            community <- shiny::req(selected())
            area <- areas[areas$community == community, ]
            dat <- basin_met_stations()
            tryCatch(
                community_flood_basin_met(con, dat, area),
                error = function(e) {
                    message("Community flood dashboard meteogram: ", conditionMessage(e))
                    NULL
                }
            )
        })

        output$meteogram <- plotly::renderPlotly({
            met <- basin_met()
            l <- lang()
            shiny::validate(shiny::need(
                !is.null(met) && any(!is.na(met$daily$precip_mm) | !is.na(met$daily$temp_c)),
                community_flood_text("no_met", l)
            ))
            community_flood_meteogram(
                met,
                l,
                community_flood_lookback_days(input$lookback),
                minmax = basin_minmax()
            )
        })

        output$meteogram_note <- shiny::renderText({
            met <- basin_met()
            shiny::req(met)
            sprintf(
                community_flood_text("meteogram_note", lang()),
                met$n_stations
            )
        })

        # The selected station defaults to the community's key gauge.
        selected_station <- shiny::reactiveVal(NULL)
        shiny::observeEvent(stations(), {
            dat <- stations()
            selected_station(if (nrow(dat)) dat$location_code[[1]] else NULL)
        })
        shiny::observeEvent(input$map_marker_click, {
            id <- cfd_or(input$map_marker_click$id, "")
            if (startsWith(id, "stn:")) {
                selected_station(sub("^stn:", "", id))
            }
        })

        station_colours <- c(hydro = "#2563eb", met = "#16a34a")
        selected_colour <- "#f97316"

        # Station markers for the selected community. The selected station is
        # drawn last (on top), larger and in orange.
        shiny::observe({
            proxy <- leaflet::leafletProxy("map", session = session) |>
                leaflet::clearGroup("stations") |>
                leaflet::removeControl("station_legend")
            if (is.null(selected())) {
                return()
            }
            dat <- stations()
            if (!nrow(dat)) {
                return()
            }
            l <- lang()
            sel <- selected_station()
            pts <- dat[!duplicated(dat$location_code), ]
            pts$is_selected <- pts$location_code %in% sel
            pts <- pts[order(pts$is_selected), ]
            pts$type_label <- ifelse(
                pts$station_type == "met",
                community_flood_text("met_station", l),
                community_flood_text("hydro_station", l)
            )
            proxy |>
                leaflet::addCircleMarkers(
                    data = pts,
                    lng = ~longitude,
                    lat = ~latitude,
                    layerId = ~paste0("stn:", location_code),
                    group = "stations",
                    radius = ifelse(pts$is_selected, 9, 6),
                    stroke = TRUE,
                    color = "#ffffff",
                    weight = 2,
                    fillColor = ifelse(
                        pts$is_selected,
                        selected_colour,
                        unname(station_colours[pts$station_type])
                    ),
                    fillOpacity = 1,
                    label = ~paste0(location_name, " (", type_label, ")")
                ) |>
                leaflet::addLegend(
                    position = "bottomright",
                    layerId = "station_legend",
                    colors = c(
                        station_colours[["hydro"]],
                        station_colours[["met"]],
                        selected_colour
                    ),
                    labels = c(
                        community_flood_text("hydro_station", l),
                        community_flood_text("met_station", l),
                        community_flood_text("selected_station", l)
                    ),
                    title = community_flood_text("stations_legend", l),
                    opacity = 1
                )
        })

        station_series <- shiny::reactive({
            dat <- stations()
            sel <- selected_station()
            if (!nrow(dat) || is.null(sel)) {
                return(dat[0, , drop = FALSE])
            }
            dat[dat$location_code == sel, ]
        })

        param_key <- c(
            "water level" = "water_level",
            "water flow" = "water_flow",
            "precipitation, total" = "precipitation",
            "temperature, air" = "air_temperature"
        )

        output$plots <- shiny::renderUI({
            community <- selected()
            if (is.null(community)) {
                return(NULL)
            }
            l <- lang()
            gauge_names <- community_flood_key_gauges()
            gauge_names <- gauge_names$gauge_name[gauge_names$community == community]

            header <- shiny::tags$div(
                class = "cfd-plot-header",
                shiny::h3(community),
                shiny::actionButton(
                    ns("back"),
                    community_flood_text("back", l),
                    icon = shiny::icon("arrow-left"),
                    class = "btn-outline-secondary btn-sm"
                )
            )
            notes <- shiny::tagList(
                shiny::tags$p(
                    class = "cfd-note",
                    sprintf(
                        community_flood_text("area_note", l),
                        paste(unique(gauge_names), collapse = " / ")
                    ),
                    " ",
                    community_flood_text("station_hint", l)
                ),
                shiny::tags$p(class = "cfd-note", community_flood_text("plot_note", l))
            )
            meteogram <- bslib::card(
                bslib::card_header(community_flood_text("meteogram_title", l)),
                shiny::tags$p(class = "cfd-note", shiny::textOutput(ns("meteogram_note"), inline = TRUE)),
                plotly::plotlyOutput(ns("meteogram"), height = "280px")
            )
            dat <- station_series()
            if (!nrow(dat)) {
                return(shiny::tagList(
                    header,
                    notes,
                    meteogram,
                    shiny::tags$p(community_flood_text("no_data", l))
                ))
            }

            type_label <- community_flood_text(
                if (dat$station_type[[1]] == "met") "met_station" else "hydro_station",
                l
            )
            card <- bslib::card(
                bslib::card_header(
                    dat$location_name[[1]],
                    shiny::tags$span(class = "cfd-station-type", type_label)
                ),
                lapply(seq_len(nrow(dat)), function(i) {
                    shiny::tagList(
                        shiny::tags$h6(
                            community_flood_text(param_key[[dat$param_name[[i]]]], l)
                        ),
                        plotly::plotlyOutput(
                            ns(paste0("plot_", dat$timeseries_id[[i]])),
                            height = "320px"
                        )
                    )
                })
            )
            shiny::tagList(header, notes, meteogram, card)
        })

        # Each series gets its own output, so plots appear as they are built.
        defined_outputs <- character(0)
        shiny::observe({
            dat <- station_series()
            for (ts_id in dat$timeseries_id) {
                output_id <- paste0("plot_", ts_id)
                if (output_id %in% defined_outputs) {
                    next
                }
                defined_outputs <<- c(defined_outputs, output_id)
                local({
                    this_ts <- ts_id
                    output[[output_id]] <- plotly::renderPlotly({
                        l <- lang()
                        days <- community_flood_lookback_days(input$lookback)
                        p <- tryCatch(
                            YGwater::plotOverlap(
                                timeseries_id = this_ts,
                                # years = NULL lets a window that crosses
                                # Jan 1 run from last year into this one.
                                startDay = Sys.Date() - days + 1L,
                                endDay = Sys.Date(),
                                years = NULL,
                                resolution = if (days <= 14L) "hour" else "day",
                                historic_range = "last",
                                title = FALSE,
                                slider = FALSE,
                                legend_position = "h",
                                lang = l,
                                con = con
                            ),
                            error = function(e) {
                                message(
                                    "Community flood dashboard plot ",
                                    this_ts,
                                    ": ",
                                    conditionMessage(e)
                                )
                                NULL
                            }
                        )
                        if (is.list(p) && !inherits(p, "plotly") && !is.null(p$plot)) {
                            p <- p$plot
                        }
                        shiny::validate(shiny::need(
                            !is.null(p),
                            community_flood_text("plot_failed", l)
                        ))
                        plotly::config(p, displaylogo = FALSE)
                    })
                })
            }
        })
    })
}
