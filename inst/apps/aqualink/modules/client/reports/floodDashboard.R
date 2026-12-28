#' Flood Dashboard UI Module
#'
#' @description Builds the UI for the flood dashboard, including controls,
#' summary table, station plot, map, and image panel.
#' @param id Character module id.
#' @return A Shiny UI definition.
#' @keywords internal
#' @noRd
flood_dashboard_parameter_choices <- function(
    lang,
    include_none = FALSE,
    none_value = NULL
) {
    parameter_values <- c(
        "water level",
        "water flow",
        "precipitation (1wk)",
        "temperature, air",
        "FDD",
        "DDT",
        "snow water eq (pillow)",
        "snow depth (pillow)",
        "snow water eq (survey)",
        "snow depth (survey)"
    )
    parameter_keys <- c(
        "water_level",
        "water_flow",
        "precipitation",
        "air_temperature",
        "flood_parameter_fdd",
        "flood_parameter_ddt",
        "flood_parameter_swe_pillow",
        "flood_parameter_depth_pillow",
        "flood_parameter_swe_survey",
        "flood_parameter_depth_survey"
    )
    parameter_labels <- vapply(
        parameter_keys,
        tr,
        character(1),
        lang = lang
    )
    choices <- stats::setNames(parameter_values, parameter_labels)
    if (isTRUE(include_none)) {
        choices <- c(
            stats::setNames(none_value, tr("none_m", lang)),
            choices
        )
    }
    choices
}

floodDashboardUIMod <- function(id, language, parent_inputs = NULL) {
    ns <- shiny::NS(id)
    lang <- shiny::req(language$language)
    saved_ids <- c(
        "community",
        "view_mode",
        "relative_view_weeks_before",
        "time0",
        "relative_view_weeks_after",
        "parameter",
        "primary_historical_years",
        "station",
        "summary_mode",
        "station_plot_show_legend",
        "station_plot_label_traces",
        "overview_mode",
        "filter_upstream_gauges",
        "precip_accumulation",
        "secondary_parameter",
        "secondary_historical_years",
        "secondary_station"
    )
    saved_inputs <- if (is.null(parent_inputs)) {
        list()
    } else {
        shiny::isolate(stats::setNames(
            lapply(saved_ids, function(input_id) {
                value <- parent_inputs[[ns(input_id)]]
                if (is.null(value)) parent_inputs[[input_id]] else value
            }),
            saved_ids
        ))
    }
    saved_input <- function(input_id, default = NULL) {
        value <- saved_inputs[[input_id]]
        if (is.null(value) || !length(value)) default else value
    }

    tooltip_label <- function(text, tip) {
        bslib::tooltip(
            shiny::tags$span(
                class = "input-help-trigger",
                text
            ),
            tip,
            placement = "right"
        )
    }

    bslib::page_fillable(
        # Report a distinct value after each UI binding, so server-side choices
        # are also restored after rendering in another language.
        YGwater:::shiny_ui_ready(ns("ui_ready")),
        shiny::tags$style(shiny::HTML(paste(
            paste0(
                "#",
                ns("dashboard-panels"),
                " { display:grid; gap:1rem; align-items:start; }"
            ),
            paste0(
                "#",
                ns("dashboard-panels"),
                ".compact { grid-template-columns: repeat(2, minmax(0, 1fr)); }"
            ),
            paste0(
                "#",
                ns("dashboard-panels"),
                ".single-column { grid-template-columns: 1fr; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-wrap { display:flex; flex-direction:column; gap:0.2rem; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row { display:grid; gap:0.25rem; align-items:start; justify-items:stretch; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-top { grid-template-columns: repeat(6, minmax(0, 1fr)); justify-content:start; align-items:end; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-plot { grid-template-columns: repeat(4, minmax(0, 1fr)); }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-toggles { grid-template-columns: repeat(5, minmax(0, 1fr)); }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-secondary { grid-template-columns: repeat(3, minmax(0, 1fr)); }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-cell { min-width:0; display:flex; flex-direction:column; justify-content:flex-start; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-cell > * { width:100%; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-top .dashboard-controls-cell > .shiny-input-container { display:flex; flex-direction:column; justify-content:flex-start; height:100%; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .shiny-input-container { margin-bottom: 0; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .control-label { margin-bottom: 0.05rem; font-size: 0.62rem; line-height: 1; letter-spacing: 0.01em; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .checkbox label { font-size: 0.62rem; line-height: 1.05; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .form-control { min-height: calc(1.05rem + 2px); padding: 0.02rem 0.2rem; font-size: 0.68rem; line-height: 1.05; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row input[type='datetime-local'].form-control { height: calc(1.05rem + 2px); }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .selectize-control { margin-bottom: 0; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .selectize-control.single .selectize-input, #",
                ns("controls"),
                " .dashboard-controls-row .selectize-control.multi .selectize-input { min-height: calc(1.05rem + 2px); padding: 0.02rem 0.2rem; font-size: 0.68rem; line-height: 1.05; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .selectize-input > input { font-size: 0.68rem; line-height: 1.05; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .selectize-control.single .selectize-input, #",
                ns("controls"),
                " .dashboard-controls-row .selectize-input .item, #",
                ns("controls"),
                " .dashboard-controls-row .selectize-dropdown .option { text-align: left !important; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .selectize-dropdown { font-size: 0.68rem; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .btn { min-height: calc(1.05rem + 2px); padding: 0.08rem 0.28rem; font-size: 0.68rem; line-height: 1.05; }"
            ),
            paste0(
                "#",
                ns("controls"),
                " .dashboard-controls-row .form-group { margin-bottom: 0; }"
            ),
            ".input-help-trigger { cursor: help; }",
            ".station-plot-header { display:flex; flex-direction:row; align-items:center; justify-content:space-between; gap:0.75rem; width:100%; }",
            ".station-plot-title { flex:1 1 auto; min-width:0; }",
            ".station-plot-actions { display:flex; align-items:center; justify-content:flex-end; flex:0 0 auto; gap:0.75rem; width:auto; }",
            ".station-plot-actions .shiny-input-container { margin-bottom:0; }",
            ".station-plot-actions .checkbox { margin:0; }",
            ".station-plot-actions .btn { white-space:nowrap; }",
            ".station-plot-card { display:flex; flex-direction:column; }",
            ".station-plot-card > .card-header { flex: 0 0 auto; }",
            ".station-plot-card > .card-body { flex: 1 1 auto; min-height: 0; overflow: hidden; }",
            ".station-plot-shell { position: relative; }",
            ".station-plot-card .station-plot-shell { height: 100%; min-height: 0; overflow: hidden; }",
            paste0(
                ".station-plot-shell.is-stale .js-plotly-plot { opacity: 0.45; filter: grayscale(1); }"
            ),
            paste0(
                ".station-plot-stale-banner { position: absolute; top: 0.75rem; left: 50%; transform: translateX(-50%); z-index: 10; padding: 0.35rem 0.75rem; border: 1px solid #64748b; border-radius: 999px; background: rgba(255,255,255,0.92); color: #334155; font-size: 0.9rem; font-weight: 600; pointer-events: none; }"
            ),
            paste0(
                "@media (max-width: 1100px) { #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-top, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-plot, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-toggles, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-secondary { grid-template-columns: repeat(2, minmax(0, 1fr)); } }"
            ),
            paste0(
                "@media (max-width: 700px) { #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-top, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-plot, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-toggles, #",
                ns("controls"),
                " .dashboard-controls-row.dashboard-controls-detailed-secondary { grid-template-columns: 1fr; } }"
            ),
            paste0(
                "@media (max-width: 992px) { #",
                ns("dashboard-panels"),
                ".compact { grid-template-columns: 1fr; } }"
            ),
            sep = "\n"
        ))),
        shiny::tags$script(shiny::HTML(paste(
            sprintf(
                "Shiny.addCustomMessageHandler('%s', function(mode) { var el = document.getElementById('%s'); if (!el) return; el.classList.remove('compact', 'single-column'); el.classList.add(mode === 'single-column' ? 'single-column' : 'compact'); });",
                ns("set-dashboard-mode"),
                ns("dashboard-panels")
            ),
            sprintf(
                "Shiny.addCustomMessageHandler('%s', function(isStale) { var el = document.getElementById('%s'); if (!el) return; el.classList.toggle('is-stale', !!isStale); });",
                ns("set-station-plot-stale"),
                ns("station-plot-shell")
            ),
            sep = "\n"
        ))),
        bslib::accordion(
            id = ns("controls"),
            open = c("main"),
            bslib::accordion_panel(
                tr("flood_main", lang),
                value = "main",
                shiny::tags$div(
                    class = "dashboard-controls-wrap",
                    shiny::tags$div(
                        class = "dashboard-controls-row dashboard-controls-top",
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectInput(
                                inputId = ns("community"),
                                label = tooltip_label(
                                    tr("community", lang),
                                    tr("flood_community_help", lang)
                                ),
                                choices = character(0),
                                selected = saved_input("community")
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectInput(
                                inputId = ns("view_mode"),
                                label = tooltip_label(
                                    tr("flood_layout", lang),
                                    tr("flood_layout_help", lang)
                                ),
                                choices = stats::setNames(
                                    c("compact", "single-column"),
                                    c(
                                        tr("flood_layout_compact", lang),
                                        tr("flood_layout_single_column", lang)
                                    )
                                ),
                                selected = saved_input("view_mode", "compact")
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::numericInput(
                                inputId = ns("relative_view_weeks_before"),
                                label = tooltip_label(
                                    tr("flood_past_weeks", lang),
                                    tr("flood_past_weeks_help", lang)
                                ),
                                value = saved_input(
                                    "relative_view_weeks_before",
                                    4
                                ),
                                min = 0,
                                max = 520,
                                step = 1,
                                width = "100%"
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::tags$div(
                                class = "form-group shiny-input-container",
                                style = "margin-bottom:0;",
                                shiny::tags$label(
                                    `for` = ns("time0"),
                                    tooltip_label(
                                        tr("reference_time", lang),
                                        tr("flood_reference_time_help", lang)
                                    ),
                                    class = "control-label"
                                ),
                                shiny::tags$input(
                                    id = ns("time0"),
                                    type = "datetime-local",
                                    class = "form-control",
                                    value = saved_input(
                                        "time0",
                                        format(Sys.time(), "%Y-%m-%dT%H:%M")
                                    ),
                                    max = format(Sys.time(), "%Y-%m-%dT%H:%M"),
                                    oninput = paste0(
                                        "if(this.max && this.value > this.max){ this.value = this.max; }",
                                        " Shiny.setInputValue('",
                                        ns("time0"),
                                        "', this.value, {priority: 'event'});"
                                    )
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::numericInput(
                                inputId = ns("relative_view_weeks_after"),
                                label = tooltip_label(
                                    tr("flood_future_weeks", lang),
                                    tr("flood_future_weeks_help", lang)
                                ),
                                value = saved_input(
                                    "relative_view_weeks_after",
                                    4
                                ),
                                min = 0,
                                max = 520,
                                step = 1,
                                width = "100%"
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::tags$div(
                                class = "form-group shiny-input-container",
                                style = "margin-bottom:0;",
                                shiny::tags$label(
                                    `for` = ns("export_html_report"),
                                    tooltip_label(
                                        tr("flood_export", lang),
                                        tr("flood_export_help", lang)
                                    ),
                                    class = "control-label"
                                ),
                                shiny::downloadButton(
                                    ns("export_html_report"),
                                    tr("download_report_html", lang),
                                    style = "width:100%;"
                                )
                            )
                        )
                    ),
                    shiny::tags$div(
                        class = "dashboard-controls-row dashboard-controls-plot",
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("parameter"),
                                label = tooltip_label(
                                    tr("parameter", lang),
                                    tr("flood_parameter_help", lang)
                                ),
                                choices = flood_dashboard_parameter_choices(
                                    lang
                                ),
                                selected = saved_input(
                                    "parameter",
                                    "water level"
                                ),
                                options = list(
                                    placeholder = tr(
                                        "flood_parameter_placeholder",
                                        lang
                                    )
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("historical_norms"),
                                label = tooltip_label(
                                    "Historical norms",
                                    "The record used to calculate percentile bands and historical comparisons."
                                ),
                                choices = c(
                                    "Entire record" = "entire-record",
                                    "1990–2020" = "1990-2020",
                                    stats::setNames(
                                        "last-30-years",
                                        sprintf(
                                            "%d–%d",
                                            as.integer(format(
                                                Sys.Date(),
                                                "%Y"
                                            )) -
                                                30L,
                                            as.integer(format(Sys.Date(), "%Y"))
                                        )
                                    )
                                ),
                                selected = "1990-2020",
                                multiple = FALSE,
                                options = list(placeholder = "Norms")
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("primary_historical_years"),
                                label = tooltip_label(
                                    tr("flood_historical_traces", lang),
                                    tr("flood_primary_historical_help", lang)
                                ),
                                choices = character(0),
                                selected = saved_input(
                                    "primary_historical_years",
                                    character(0)
                                ),
                                multiple = TRUE,
                                options = list(
                                    placeholder = tr(
                                        "flood_years_placeholder",
                                        lang
                                    ),
                                    plugins = list("remove_button")
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("station"),
                                label = tooltip_label(
                                    tr("station", lang),
                                    tr("flood_primary_station_help", lang)
                                ),
                                choices = character(0),
                                selected = saved_input("station", character(0)),
                                multiple = FALSE,
                                options = list(
                                    placeholder = tr(
                                        "flood_station_placeholder",
                                        lang
                                    )
                                )
                            )
                        )
                    )
                )
            ),
            bslib::accordion_panel(
                tr("advanced_settings", lang),
                value = "advanced",
                shiny::tags$div(
                    class = "dashboard-controls-wrap",
                    shiny::tags$div(
                        class = "dashboard-controls-row dashboard-controls-detailed-toggles",
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("summary_mode"),
                                label = tooltip_label(
                                    tr("flood_summary_mode", lang),
                                    tr("flood_summary_mode_help", lang)
                                ),
                                choices = stats::setNames(
                                    c(
                                        "recent",
                                        "compared_recent",
                                        "compared_historical"
                                    ),
                                    c(
                                        tr("flood_summary_relative", lang),
                                        tr("flood_summary_changes", lang),
                                        tr("flood_summary_historical", lang)
                                    )
                                ),
                                selected = saved_input(
                                    "summary_mode",
                                    "recent"
                                ),
                                multiple = FALSE,
                                options = list(
                                    placeholder = tr(
                                        "flood_mode_placeholder",
                                        lang
                                    )
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::checkboxInput(
                                inputId = ns("station_plot_show_legend"),
                                label = tooltip_label(
                                    tr("flood_show_legend", lang),
                                    tr("flood_show_legend_help", lang)
                                ),
                                value = saved_input(
                                    "station_plot_show_legend",
                                    FALSE
                                ),
                                width = NULL
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::checkboxInput(
                                inputId = ns("station_plot_label_traces"),
                                label = tooltip_label(
                                    tr("flood_label_traces", lang),
                                    tr("flood_label_traces_help", lang)
                                ),
                                value = saved_input(
                                    "station_plot_label_traces",
                                    TRUE
                                ),
                                width = NULL
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::checkboxInput(
                                inputId = ns("filter_upstream_gauges"),
                                label = tooltip_label(
                                    tr("flood_filter_upstream", lang),
                                    tr("flood_filter_upstream_help", lang)
                                ),
                                value = saved_input(
                                    "filter_upstream_gauges",
                                    TRUE
                                ),
                                width = NULL
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("precip_accumulation"),
                                label = tooltip_label(
                                    tr("flood_precip_accumulation", lang),
                                    tr("flood_precip_accumulation_help", lang)
                                ),
                                choices = stats::setNames(
                                    c(
                                        "1 week",
                                        "48h",
                                        "24h",
                                        "12h",
                                        "6h",
                                        "1h"
                                    ),
                                    c(
                                        tr("flood_accumulation_week", lang),
                                        "48 h",
                                        "24 h",
                                        "12 h",
                                        "6 h",
                                        "1 h"
                                    )
                                ),
                                selected = saved_input(
                                    "precip_accumulation",
                                    "1 week"
                                ),
                                multiple = FALSE,
                                options = list(
                                    placeholder = tr(
                                        "flood_accumulation_placeholder",
                                        lang
                                    )
                                )
                            )
                        )
                    ),
                    shiny::tags$div(
                        class = "dashboard-controls-row dashboard-controls-detailed-secondary",
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("secondary_parameter"),
                                label = tooltip_label(
                                    tr("flood_secondary_parameter", lang),
                                    tr("flood_secondary_parameter_help", lang)
                                ),
                                choices = flood_dashboard_parameter_choices(
                                    lang,
                                    TRUE,
                                    "__none__"
                                ),
                                selected = saved_input(
                                    "secondary_parameter",
                                    "__none__"
                                ),
                                options = list(
                                    placeholder = tr(
                                        "flood_parameter_placeholder",
                                        lang
                                    )
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("secondary_historical_years"),
                                label = tooltip_label(
                                    tr("flood_historical_traces", lang),
                                    tr("flood_secondary_historical_help", lang)
                                ),
                                choices = character(0),
                                selected = saved_input(
                                    "secondary_historical_years",
                                    character(0)
                                ),
                                multiple = TRUE,
                                options = list(
                                    placeholder = tr(
                                        "flood_years_placeholder",
                                        lang
                                    ),
                                    plugins = list("remove_button")
                                )
                            )
                        ),
                        shiny::tags$div(
                            class = "dashboard-controls-cell",
                            shiny::selectizeInput(
                                inputId = ns("secondary_station"),
                                label = tooltip_label(
                                    tr("station", lang),
                                    tr("flood_secondary_station_help", lang)
                                ),
                                choices = character(0),
                                selected = saved_input(
                                    "secondary_station",
                                    "__none__"
                                ),
                                options = list(
                                    placeholder = tr(
                                        "flood_station_placeholder",
                                        lang
                                    )
                                )
                            )
                        )
                    )
                )
            )
        ),
        shiny::tags$div(
            id = ns("dashboard-panels"),
            class = "compact",
            bslib::card(
                style = "min-height:520px;",
                bslib::card_header(tr("flood_summary", lang)),
                bslib::card_body(
                    style = "height:460px; overflow:auto;",
                    DT::DTOutput(ns("summary_table"))
                )
            ),
            bslib::card(
                class = "station-plot-card",
                style = "height:520px;",
                bslib::card_header(
                    shiny::tags$div(
                        class = "station-plot-header",
                        shiny::tags$div(
                            class = "station-plot-title",
                            shiny::textOutput(
                                ns("station_plot_title"),
                                inline = TRUE
                            )
                        ),
                        shiny::tags$div(
                            class = "station-plot-actions",
                            style = "display:flex; gap:0.5rem; align-items:center;",
                            shiny::tags$div(
                                title = "Y-axis of the all-stations view shown before a single station is plotted.",
                                shiny::selectInput(
                                    inputId = ns("overview_mode"),
                                    label = NULL,
                                    choices = c(
                                        "Departure from daily median" = "historical_median",
                                        "Change from window median" = "window_median",
                                        "Observed values" = "observed"
                                    ),
                                    selected = saved_input(
                                        "overview_mode",
                                        "historical_median"
                                    ),
                                    width = "230px",
                                    selectize = FALSE
                                )
                            ),
                            shiny::actionButton(
                                inputId = ns("create_plot"),
                                label = tr("create_plot", lang),
                                class = "btn btn-primary btn-sm"
                            )
                        )
                    )
                ),
                bslib::card_body(
                    style = "padding:0.5rem;",
                    shiny::tags$div(
                        id = ns("station-plot-shell"),
                        class = "station-plot-shell",
                        style = "height:100%;",
                        plotly::plotlyOutput(
                            ns("station_plot"),
                            height = "100%"
                        ),
                        shiny::uiOutput(ns("station_plot_stale_banner"))
                    )
                )
            ),
            bslib::card(
                style = "height:450px;",
                bslib::card_header(
                    tr("flood_station_map_heading", lang)
                ),
                leaflet::leafletOutput(ns("stations_map"), height = "390px")
            ),
            bslib::card(
                style = "height:450px;",
                bslib::card_header(shiny::uiOutput(ns("image_series_header"))),
                bslib::card_body(
                    style = "height:390px; overflow:auto;",
                    shiny::uiOutput(ns("image_series_navigation")),
                    shiny::uiOutput(ns("station_image"))
                )
            )
        )
    )
}

#' Flood Dashboard Server Module
#'
#' @description Server logic for the flood dashboard module, including data
#' retrieval, station summaries, map rendering, and plot generation.
#' @param id Character module id.
#' @param language Reactive language object used for localized labels.
#' @param inputs Optional list of pre-specified input values.
#' @return A Shiny module server binding.
#' @keywords internal
#' @noRd
floodDashboardMod <- function(id, language, inputs = NULL) {
    #' Read flood-vulnerable gauge mapping JSON
    #'
    #' @return Nested list parsed from flood vulnerable gauge JSON metadata.
    #' @keywords internal
    #' @noRd
    read_fva_json <- function() {
        jsonlite::fromJSON(
            system.file(
                "extdata/flood_vulnerable_gauges_encoded.json",
                package = "YGwater"
            ),
            simplifyVector = FALSE
        )
    }

    `%||%` <- function(a, b) if (!is.null(a)) a else b

    #' Normalize selected historical years
    #'
    #' @param years Character or integer vector of years.
    #' @return Integer vector of unique years sorted descending.
    #' @keywords internal
    #' @noRd
    normalize_selected_historical_years <- function(years) {
        if (is.null(years) || length(years) == 0) {
            return(integer(0))
        }
        valid <- suppressWarnings(as.integer(years))
        sort(unique(valid[!is.na(valid)]), decreasing = TRUE)
    }

    #' Map UI parameter names to database parameter names
    #'
    #' @param parameter Character parameter label from dashboard controls.
    #' @return Character parameter name suitable for SQL filtering.
    #' @keywords internal
    #' @noRd
    parameter_query_name <- function(parameter) {
        aliases <- c(
            "FDD" = "temperature, air",
            "DDT" = "temperature, air",
            "precipitation (1wk)" = "precipitation, total",
            "snow water eq (pillow)" = "snow water equivalent",
            "snow depth (pillow)" = "snow depth",
            "snow water eq (survey)" = "snow water equivalent",
            "snow depth (survey)" = "snow depth"
        )

        if (parameter %in% names(aliases)) {
            aliases[[parameter]]
        } else {
            parameter
        }
    }

    #' Return available historical trace years for a station/parameter
    #'
    #' @param location_code Character station location code.
    #' @param parameter Character dashboard parameter label.
    #' @param con DBI database connection.
    #' @return Integer vector of available years sorted descending.
    #' @keywords internal
    #' @noRd
    get_available_historical_trace_years <- function(
        location_code,
        parameter,
        con
    ) {
        if (
            is.null(location_code) ||
                length(location_code) == 0 ||
                !nzchar(location_code) ||
                is.null(parameter) ||
                !nzchar(parameter)
        ) {
            return(integer(0))
        }

        location_sql <- DBI::dbQuoteString(con, location_code)
        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )

        sql <- if (
            parameter %in% c("snow water eq (survey)", "snow depth (survey)")
        ) {
            sprintf(
                paste(
                    "SELECT DISTINCT EXTRACT(YEAR FROM s.target_datetime)::int AS year",
                    "FROM samples s",
                    "JOIN discrete.results dr",
                    "  ON dr.sample_id = s.sample_id",
                    "JOIN parameters p",
                    "  ON p.parameter_id = dr.parameter_id",
                    "JOIN locations l",
                    "  ON l.location_id = s.location_id",
                    "WHERE l.location_code = %s",
                    "  AND p.param_name = %s",
                    "  AND dr.result IS NOT NULL",
                    "  AND s.target_datetime IS NOT NULL",
                    "ORDER BY year DESC"
                ),
                location_sql,
                parameter_sql
            )
        } else {
            sprintf(
                paste(
                    "SELECT DISTINCT EXTRACT(YEAR FROM mcd.date)::int AS year",
                    "FROM measurements_calculated_daily mcd",
                    "JOIN timeseries ts",
                    "  ON ts.timeseries_id = mcd.timeseries_id",
                    "JOIN parameters p",
                    "  ON p.parameter_id = ts.parameter_id",
                    "JOIN locations l",
                    "  ON l.location_id = ts.location_id",
                    "WHERE l.location_code = %s",
                    "  AND p.param_name = %s",
                    "  AND mcd.value IS NOT NULL",
                    "ORDER BY year DESC"
                ),
                location_sql,
                parameter_sql
            )
        }

        dat <- tryCatch(
            YGwater::dbGetQueryDT(sql, con = con),
            error = function(e) data.frame()
        )

        if (is.null(dat) || nrow(dat) == 0 || !"year" %in% names(dat)) {
            return(integer(0))
        }

        years <- suppressWarnings(as.integer(dat$year))
        sort(unique(years[!is.na(years)]), decreasing = TRUE)
    }

    daily_temperature_aggregation_name <- function() {
        "(min+max)/2"
    }

    #' Encode gauge metadata from community JSON data
    #'
    #' Extracts gauge names, location codes, location IDs, and encodings from the
    #' nested community configuration list and returns them as a flat data frame.
    #'
    #' @param community_data Named list of gauge configuration entries. Each
    #'   top-level name is a gauge name, and each element is a list of entries with
    #'   fields `location_code`, `location_id`, and `encoding`.
    #'
    #' @return A data frame with columns `gauge_name` (character),
    #'   `location_code` (character), `location_id` (integer), and
    #'   `encoding` (numeric). Rows with missing `location_code` and duplicate
    #'   `location_code` values are removed. Returns an empty data frame when
    #'   `community_data` is `NULL` or has length zero.
    get_encoded_gauge_metadata <- function(community_data) {
        if (is.null(community_data) || length(community_data) == 0) {
            return(data.frame())
        }

        extract_scalar <- function(entry, field, default = NA_character_) {
            value <- entry[[field]]
            if (is.null(value) || length(value) == 0) {
                return(default)
            }
            as.character(value[[1]])
        }

        gauge_names <- names(community_data)
        rows <- lapply(gauge_names, function(gauge_name) {
            entries <- community_data[[gauge_name]]
            if (is.null(entries) || length(entries) == 0) {
                return(NULL)
            }

            data.frame(
                gauge_name = rep(gauge_name, length(entries)),
                location_code = vapply(
                    entries,
                    extract_scalar,
                    field = "location_code",
                    FUN.VALUE = character(1),
                    default = NA_character_
                ),
                location_id = suppressWarnings(as.integer(vapply(
                    entries,
                    extract_scalar,
                    field = "location_id",
                    FUN.VALUE = character(1),
                    default = NA_character_
                ))),
                encoding = suppressWarnings(as.numeric(vapply(
                    entries,
                    extract_scalar,
                    field = "encoding",
                    FUN.VALUE = character(1),
                    default = NA_character_
                ))),
                stringsAsFactors = FALSE
            )
        })

        rows <- rows[vapply(rows, Negate(is.null), logical(1))]
        if (length(rows) == 0) {
            return(data.frame())
        }

        out <- do.call(rbind, rows)
        out <- out[
            !is.na(out$location_code) & nzchar(out$location_code),
            ,
            drop = FALSE
        ]
        out[!duplicated(out$location_code), , drop = FALSE]
    }

    #' Filter locations that have a parameter timeseries
    #'
    #' @param location_ids Integer vector of location ids.
    #' @param parameter Character parameter label.
    #' @param con DBI database connection.
    #' @return Integer vector of location ids with matching parameter records.
    #' @keywords internal
    #' @noRd
    get_location_ids_with_parameter <- function(location_ids, parameter, con) {
        location_ids <- unique(stats::na.omit(as.integer(location_ids)))
        if (length(location_ids) == 0) {
            return(integer(0))
        }

        param_sql <- DBI::dbQuoteString(con, parameter_query_name(parameter))

        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "SELECT DISTINCT ts.location_id",
                    "FROM timeseries ts",
                    "JOIN parameters p",
                    "  ON p.parameter_id = ts.parameter_id",
                    "WHERE ts.location_id IN (%s)",
                    "  AND p.param_name = %s"
                ),
                paste(location_ids, collapse = ","),
                param_sql
            ),
            con = con
        )

        unique(stats::na.omit(as.integer(dat$location_id)))
    }

    dashboard_recent_cutoff_timestamp_sql <- function(reference_time = NULL) {
        base_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }

        paste0("(", base_sql, " - INTERVAL '14 days')")
    }

    dashboard_recent_cutoff_date_sql <- function(reference_time = NULL) {
        base_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }

        paste0("(", base_sql, " - INTERVAL '14 days')::date")
    }

    #' Convert loaded datetime fields to UTC-7 local time
    #'
    #' @param dat Data frame containing datetime-like columns.
    #' @param time_columns Character vector of columns to coerce.
    #' @return Data frame with specified columns coerced to `Etc/GMT+7`.
    #' @keywords internal
    #' @noRd
    interpret_loaded_times_as_local <- function(
        dat,
        time_columns = c("datetime", "latest_time")
    ) {
        fixed_timezone <- "Etc/GMT+7"

        if (is.null(dat) || nrow(dat) == 0) {
            return(dat)
        }

        for (col_name in intersect(time_columns, names(dat))) {
            if (inherits(dat[[col_name]], c("POSIXct", "POSIXt"))) {
                existing_tz <- attr(dat[[col_name]], "tzone")
                if (
                    length(existing_tz) > 0 &&
                        is.character(existing_tz[[1]]) &&
                        nzchar(existing_tz[[1]]) &&
                        identical(existing_tz[[1]], fixed_timezone)
                ) {
                    next
                }
                # Convert the same instant to fixed UTC-7 for plotting.
                source_tz <- if (
                    length(existing_tz) > 0 &&
                        is.character(existing_tz[[1]]) &&
                        nzchar(existing_tz[[1]])
                ) {
                    existing_tz[[1]]
                } else {
                    "UTC"
                }
                source_instant <- suppressWarnings(as.POSIXct(
                    dat[[col_name]],
                    tz = source_tz
                ))
                x <- suppressWarnings(as.POSIXct(
                    format(
                        source_instant,
                        "%Y-%m-%d %H:%M:%S",
                        tz = fixed_timezone
                    ),
                    tz = fixed_timezone,
                    format = "%Y-%m-%d %H:%M:%S"
                ))
                if (all(is.na(x))) {
                    next
                }
                attr(x, "tzone") <- fixed_timezone
                dat[[col_name]] <- x
                next
            } else {
                local_text <- as.character(dat[[col_name]])
            }

            parsed_utc <- suppressWarnings(as.POSIXct(
                local_text,
                tz = "UTC",
                format = "%Y-%m-%d %H:%M:%S"
            ))
            x <- suppressWarnings(as.POSIXct(
                format(parsed_utc, "%Y-%m-%d %H:%M:%S", tz = fixed_timezone),
                tz = fixed_timezone,
                format = "%Y-%m-%d %H:%M:%S"
            ))
            if (all(is.na(x))) {
                x <- suppressWarnings(as.POSIXct(
                    local_text,
                    tz = fixed_timezone,
                    format = "%Y-%m-%d %H:%M:%S"
                ))
            }
            if (all(is.na(x))) {
                next
            }

            attr(x, "tzone") <- fixed_timezone
            dat[[col_name]] <- x
        }

        dat
    }

    #' Summarize latest continuous/daily parameter values by location code
    #'
    #' @param location_codes Character vector of location codes.
    #' @param parameter Character parameter label.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest value and recent deltas per location.
    #' @keywords internal
    #' @noRd
    get_latest_parameter_summary <- function(
        location_codes,
        parameter,
        con,
        reference_time = NULL
    ) {
        location_codes <- unique(stats::na.omit(unlist(
            location_codes,
            use.names = FALSE
        )))
        if (length(location_codes) == 0) {
            return(data.frame())
        }

        location_codes_sql <- paste(
            DBI::dbQuoteString(con, location_codes),
            collapse = ","
        )
        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )

        ref_ts_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        ref_date_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }
        if (identical(parameter, "temperature, air")) {
            aggregation_sql <- DBI::dbQuoteString(
                con,
                daily_temperature_aggregation_name()
            )

            dat <- YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH target_locations AS (",
                        "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                        "),",
                        "target_timeseries AS (",
                        "    SELECT ts.location_id, ts.timeseries_id,",
                        "        CASE",
                        "            WHEN a.aggregation_type = %s THEN 1",
                        "            WHEN LOWER(a.aggregation_type) IN ('average', 'mean') THEN 2",
                        "            ELSE 3",
                        "        END AS aggregation_priority",
                        "    FROM timeseries ts",
                        "    JOIN locations l ON l.location_id = ts.location_id",
                        "    JOIN target_locations tl ON tl.location_code = l.location_code",
                        "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "    JOIN aggregation_types a ON a.aggregation_type_id = ts.aggregation_type_id",
                        "    WHERE p.param_name = 'temperature, air'",
                        "),",
                        "daily_candidates AS (",
                        "    SELECT tt.location_id, tt.timeseries_id, tt.aggregation_priority,",
                        "        mcd.date::timestamp AS latest_time, mcd.value AS current_value",
                        "    FROM target_timeseries tt",
                        "    JOIN LATERAL (",
                        "        SELECT date, value FROM measurements_calculated_daily",
                        "        WHERE timeseries_id = tt.timeseries_id",
                        "          AND value IS NOT NULL",
                        paste0("          AND date <= ", ref_date_sql),
                        "        ORDER BY date DESC LIMIT 1",
                        "    ) mcd ON TRUE",
                        "),",
                        "daily_latest AS (",
                        "    SELECT DISTINCT ON (location_id)",
                        "        location_id, timeseries_id, latest_time, current_value",
                        "    FROM daily_candidates",
                        "    ORDER BY location_id, latest_time DESC, aggregation_priority, timeseries_id",
                        "),",
                        "daily_change AS (",
                        "    SELECT",
                        "        dl.location_id, dl.timeseries_id, dl.latest_time, dl.current_value,",
                        "        dl.current_value - prev.value AS change_24h,",
                        "        dl.current_value - prev48.value AS change_48h,",
                        "        dl.current_value - prev1w.value AS change_1w",
                        "    FROM daily_latest dl",
                        "    LEFT JOIN LATERAL (",
                        "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                        "        WHERE mcd.timeseries_id = dl.timeseries_id",
                        "          AND mcd.value IS NOT NULL",
                        "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '1 day'",
                        "        ORDER BY mcd.date DESC LIMIT 1",
                        "    ) prev ON TRUE",
                        "    LEFT JOIN LATERAL (",
                        "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                        "        WHERE mcd.timeseries_id = dl.timeseries_id",
                        "          AND mcd.value IS NOT NULL",
                        "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '2 days'",
                        "        ORDER BY mcd.date DESC LIMIT 1",
                        "    ) prev48 ON TRUE",
                        "    LEFT JOIN LATERAL (",
                        "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                        "        WHERE mcd.timeseries_id = dl.timeseries_id",
                        "          AND mcd.value IS NOT NULL",
                        "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '7 days'",
                        "        ORDER BY mcd.date DESC LIMIT 1",
                        "    ) prev1w ON TRUE",
                        ")",
                        "SELECT loc.location_id, loc.location_code, loc.name, d.timeseries_id,",
                        "    d.latest_time, d.current_value, d.change_24h, d.change_48h, d.change_1w,",
                        paste0(
                            "    EXTRACT(EPOCH FROM (",
                            ref_ts_sql,
                            " - d.latest_time)) / 3600.0 AS last_data_age_hours"
                        ),
                        "FROM daily_change d",
                        "JOIN locations loc ON loc.location_id = d.location_id",
                        "ORDER BY loc.location_code"
                    ),
                    location_codes_sql,
                    aggregation_sql
                ),
                con = con
            )

            return(interpret_loaded_times_as_local(
                dat,
                time_columns = c("latest_time")
            ))
        }

        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                    "),",
                    "target_timeseries AS (",
                    "    SELECT ts.location_id, ts.timeseries_id",
                    "    FROM timeseries ts",
                    "    JOIN locations l ON l.location_id = ts.location_id",
                    "    JOIN target_locations tl ON tl.location_code = l.location_code",
                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "    WHERE p.param_name = %s",
                    "),",
                    "continuous_candidates AS (",
                    "    SELECT tt.location_id, tt.timeseries_id,",
                    "        mc.datetime AS latest_time, mc.value AS current_value",
                    "    FROM target_timeseries tt",
                    "    JOIN LATERAL (",
                    "        SELECT datetime, value FROM measurements_continuous",
                    "        WHERE timeseries_id = tt.timeseries_id",
                    "          AND value IS NOT NULL",
                    paste0("          AND datetime <= ", ref_ts_sql),
                    "        ORDER BY datetime DESC LIMIT 1",
                    "    ) mc ON TRUE",
                    "),",
                    "continuous_latest AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        location_id, timeseries_id, latest_time, current_value",
                    "    FROM continuous_candidates",
                    "    ORDER BY location_id, latest_time DESC, timeseries_id",
                    "),",
                    "continuous_change AS (",
                    "    SELECT",
                    "        cl.location_id, cl.timeseries_id, cl.latest_time, cl.current_value,",
                    "        cl.current_value - prev.value AS change_24h,",
                    "        cl.current_value - prev48.value AS change_48h,",
                    "        cl.current_value - prev1w.value AS change_1w,",
                    "        1 AS source_priority",
                    "    FROM continuous_latest cl",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '24 hours'",
                    "        ORDER BY mc.datetime DESC LIMIT 1",
                    "    ) prev ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '48 hours'",
                    "        ORDER BY mc.datetime DESC LIMIT 1",
                    "    ) prev48 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '7 days'",
                    "        ORDER BY mc.datetime DESC LIMIT 1",
                    "    ) prev1w ON TRUE",
                    "),",
                    "daily_candidates AS (",
                    "    SELECT tt.location_id, tt.timeseries_id,",
                    "        mcd.date::timestamp AS latest_time, mcd.value AS current_value",
                    "    FROM target_timeseries tt",
                    "    JOIN LATERAL (",
                    "        SELECT date, value FROM measurements_calculated_daily",
                    "        WHERE timeseries_id = tt.timeseries_id",
                    "          AND value IS NOT NULL",
                    paste0("          AND date <= ", ref_date_sql),
                    "        ORDER BY date DESC LIMIT 1",
                    "    ) mcd ON TRUE",
                    "),",
                    "daily_latest AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        location_id, timeseries_id, latest_time, current_value",
                    "    FROM daily_candidates",
                    "    ORDER BY location_id, latest_time DESC, timeseries_id",
                    "),",
                    "daily_change AS (",
                    "    SELECT",
                    "        dl.location_id, dl.timeseries_id, dl.latest_time, dl.current_value,",
                    "        dl.current_value - prev.value AS change_24h,",
                    "        dl.current_value - prev48.value AS change_48h,",
                    "        dl.current_value - prev1w.value AS change_1w,",
                    "        2 AS source_priority",
                    "    FROM daily_latest dl",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '1 day'",
                    "        ORDER BY mcd.date DESC LIMIT 1",
                    "    ) prev ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '2 days'",
                    "        ORDER BY mcd.date DESC LIMIT 1",
                    "    ) prev48 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '7 days'",
                    "        ORDER BY mcd.date DESC LIMIT 1",
                    "    ) prev1w ON TRUE",
                    "),",
                    "latest AS (",
                    "    SELECT location_id, timeseries_id, latest_time, current_value, change_24h, change_48h, change_1w, source_priority FROM continuous_change",
                    "    UNION ALL",
                    "    SELECT location_id, timeseries_id, latest_time, current_value, change_24h, change_48h, change_1w, source_priority FROM daily_change",
                    "),",
                    "best_latest AS (",
                    "    SELECT l.*,",
                    "        ROW_NUMBER() OVER (PARTITION BY l.location_id ORDER BY l.latest_time DESC, l.source_priority, l.timeseries_id) AS rn",
                    "    FROM latest l",
                    ")",
                    "SELECT loc.location_id, loc.location_code, loc.name, b.timeseries_id,",
                    "    b.latest_time, b.current_value, b.change_24h, b.change_48h, b.change_1w,",
                    paste0(
                        "    EXTRACT(EPOCH FROM (",
                        ref_ts_sql,
                        " - b.latest_time)) / 3600.0 AS last_data_age_hours"
                    ),
                    "FROM best_latest b",
                    "JOIN locations loc ON loc.location_id = b.location_id",
                    "WHERE b.rn = 1",
                    "ORDER BY loc.location_code"
                ),
                location_codes_sql,
                parameter_sql
            ),
            con = con
        )

        interpret_loaded_times_as_local(dat, time_columns = c("latest_time"))
    }

    #' Summarize freezing degree days (FDD) by location
    #'
    #' @param location_codes Character vector of location codes.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest FDD and recent deltas by location.
    #' @keywords internal
    #' @noRd
    get_fdd_summary <- function(location_codes, con, reference_time = NULL) {
        location_codes <- unique(stats::na.omit(unlist(
            location_codes,
            use.names = FALSE
        )))
        if (length(location_codes) == 0) {
            return(data.frame())
        }

        location_codes_sql <- paste(
            DBI::dbQuoteString(con, location_codes),
            collapse = ","
        )
        aggregation_sql <- DBI::dbQuoteString(
            con,
            daily_temperature_aggregation_name()
        )

        ref_ts_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        ref_date_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }
        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                    "),",
                    "target_timeseries AS (",
                    "    SELECT ts.location_id, ts.timeseries_id",
                    "    FROM timeseries ts",
                    "    JOIN locations l",
                    "      ON l.location_id = ts.location_id",
                    "    JOIN target_locations tl",
                    "      ON tl.location_code = l.location_code",
                    "    JOIN parameters p",
                    "      ON p.parameter_id = ts.parameter_id",
                    "    JOIN aggregation_types a",
                    "      ON a.aggregation_type_id = ts.aggregation_type_id",
                    "    WHERE p.param_name = 'temperature, air'",
                    "),",
                    "daily_temp AS (",
                    "    SELECT",
                    "        tt.location_id,",
                    "        tt.timeseries_id,",
                    "        mcd.date AS date,",
                    "        mcd.value AS mean_temp",
                    "    FROM target_timeseries tt",
                    "    JOIN measurements_calculated_daily mcd",
                    "      ON mcd.timeseries_id = tt.timeseries_id",
                    "    WHERE mcd.value IS NOT NULL",
                    paste0("      AND mcd.date <= ", ref_date_sql),
                    "),",
                    "daily_fdd AS (",
                    "    SELECT",
                    "        dt.location_id,",
                    "        dt.timeseries_id,",
                    "        dt.date,",
                    "        GREATEST(-dt.mean_temp, 0) AS fdd_day,",
                    "        CASE",
                    "            WHEN EXTRACT(MONTH FROM dt.date) >= 10",
                    "            THEN EXTRACT(YEAR FROM dt.date)::int",
                    "            ELSE EXTRACT(YEAR FROM dt.date)::int - 1",
                    "        END AS season_start_year",
                    "    FROM daily_temp dt",
                    "    WHERE dt.date <= ",
                    ref_date_sql,
                    "),",
                    "seasonal_fdd AS (",
                    "    SELECT",
                    "        df.location_id,",
                    "        df.timeseries_id,",
                    "        df.date,",
                    "        1 +",
                    "            SUM(df.fdd_day) OVER (",
                    "                PARTITION BY df.location_id, df.timeseries_id, df.season_start_year",
                    "                ORDER BY df.date",
                    "                ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW",
                    "            ) -",
                    "            FIRST_VALUE(df.fdd_day) OVER (",
                    "                PARTITION BY df.location_id, df.timeseries_id, df.season_start_year",
                    "                ORDER BY df.date",
                    "                ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW",
                    "            ) AS fdd",
                    "    FROM daily_fdd df",
                    "),",
                    "latest_by_location AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        location_id,",
                    "        timeseries_id,",
                    "        date,",
                    "        fdd",
                    "    FROM seasonal_fdd",
                    "    ORDER BY location_id, date DESC, timeseries_id",
                    ")",
                    "SELECT",
                    "    loc.location_id,",
                    "    loc.location_code,",
                    "    loc.name,",
                    "    l.timeseries_id,",
                    "    l.date::timestamp AS latest_time,",
                    "    l.fdd AS current_value,",
                    "    l.fdd - prev24.fdd AS change_24h,",
                    "    l.fdd - prev48.fdd AS change_48h,",
                    "    l.fdd - prev1w.fdd AS change_1w,",
                    paste0(
                        "    EXTRACT(EPOCH FROM (",
                        ref_ts_sql,
                        " - l.date::timestamp)) / 3600.0 AS last_data_age_hours"
                    ),
                    "FROM latest_by_location l",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sf.fdd",
                    "    FROM seasonal_fdd sf",
                    "    WHERE sf.location_id = l.location_id",
                    "      AND sf.timeseries_id = l.timeseries_id",
                    "      AND sf.date <= l.date - INTERVAL '1 day'",
                    "    ORDER BY sf.date DESC",
                    "    LIMIT 1",
                    ") prev24 ON TRUE",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sf.fdd",
                    "    FROM seasonal_fdd sf",
                    "    WHERE sf.location_id = l.location_id",
                    "      AND sf.timeseries_id = l.timeseries_id",
                    "      AND sf.date <= l.date - INTERVAL '2 days'",
                    "    ORDER BY sf.date DESC",
                    "    LIMIT 1",
                    ") prev48 ON TRUE",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sf.fdd",
                    "    FROM seasonal_fdd sf",
                    "    WHERE sf.location_id = l.location_id",
                    "      AND sf.timeseries_id = l.timeseries_id",
                    "      AND sf.date <= l.date - INTERVAL '7 days'",
                    "    ORDER BY sf.date DESC",
                    "    LIMIT 1",
                    ") prev1w ON TRUE",
                    "JOIN locations loc",
                    "  ON loc.location_id = l.location_id",
                    "WHERE TRUE",
                    "ORDER BY loc.location_code"
                ),
                location_codes_sql
            ),
            con = con
        )

        interpret_loaded_times_as_local(dat, time_columns = c("latest_time"))
    }

    #' Summarize thawing degree days (DDT) by location
    #'
    #' @param location_codes Character vector of location codes.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest DDT and recent deltas by location.
    #' @keywords internal
    #' @noRd
    get_ddt_summary <- function(location_codes, con, reference_time = NULL) {
        location_codes <- unique(stats::na.omit(unlist(
            location_codes,
            use.names = FALSE
        )))
        if (length(location_codes) == 0) {
            return(data.frame())
        }

        location_codes_sql <- paste(
            DBI::dbQuoteString(con, location_codes),
            collapse = ","
        )
        aggregation_sql <- DBI::dbQuoteString(
            con,
            daily_temperature_aggregation_name()
        )

        ref_ts_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        ref_date_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }
        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                    "),",
                    "target_timeseries AS (",
                    "    SELECT ts.location_id, ts.timeseries_id",
                    "    FROM timeseries ts",
                    "    JOIN locations l",
                    "      ON l.location_id = ts.location_id",
                    "    JOIN target_locations tl",
                    "      ON tl.location_code = l.location_code",
                    "    JOIN parameters p",
                    "      ON p.parameter_id = ts.parameter_id",
                    "    JOIN aggregation_types a",
                    "      ON a.aggregation_type_id = ts.aggregation_type_id",
                    "    WHERE p.param_name = 'temperature, air'",
                    "),",
                    "daily_temp AS (",
                    "    SELECT",
                    "        tt.location_id,",
                    "        tt.timeseries_id,",
                    "        mcd.date AS date,",
                    "        mcd.value AS mean_temp",
                    "    FROM target_timeseries tt",
                    "    JOIN measurements_calculated_daily mcd",
                    "      ON mcd.timeseries_id = tt.timeseries_id",
                    "    WHERE mcd.value IS NOT NULL",
                    paste0("      AND mcd.date <= ", ref_date_sql),
                    "),",
                    "daily_ddt AS (",
                    "    SELECT",
                    "        dt.location_id,",
                    "        dt.timeseries_id,",
                    "        dt.date,",
                    "        GREATEST(dt.mean_temp, 0) AS ddt_day,",
                    "        CASE",
                    "            WHEN EXTRACT(MONTH FROM dt.date) >= 4",
                    "            THEN EXTRACT(YEAR FROM dt.date)::int",
                    "            ELSE EXTRACT(YEAR FROM dt.date)::int - 1",
                    "        END AS season_start_year",
                    "    FROM daily_temp dt",
                    "    WHERE dt.date <= ",
                    ref_date_sql,
                    "),",
                    "seasonal_ddt AS (",
                    "    SELECT",
                    "        df.location_id,",
                    "        df.timeseries_id,",
                    "        df.date,",
                    "        1 +",
                    "            SUM(df.ddt_day) OVER (",
                    "                PARTITION BY df.location_id, df.timeseries_id, df.season_start_year",
                    "                ORDER BY df.date",
                    "                ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW",
                    "            ) -",
                    "            FIRST_VALUE(df.ddt_day) OVER (",
                    "                PARTITION BY df.location_id, df.timeseries_id, df.season_start_year",
                    "                ORDER BY df.date",
                    "                ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW",
                    "            ) AS ddt",
                    "    FROM daily_ddt df",
                    "),",
                    "latest_by_location AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        location_id,",
                    "        timeseries_id,",
                    "        date,",
                    "        ddt",
                    "    FROM seasonal_ddt",
                    "    ORDER BY location_id, date DESC, timeseries_id",
                    ")",
                    "SELECT",
                    "    loc.location_id,",
                    "    loc.location_code,",
                    "    loc.name,",
                    "    l.timeseries_id,",
                    "    l.date::timestamp AS latest_time,",
                    "    l.ddt AS current_value,",
                    "    l.ddt - prev24.ddt AS change_24h,",
                    "    l.ddt - prev48.ddt AS change_48h,",
                    "    l.ddt - prev1w.ddt AS change_1w,",
                    paste0(
                        "    EXTRACT(EPOCH FROM (",
                        ref_ts_sql,
                        " - l.date::timestamp)) / 3600.0 AS last_data_age_hours"
                    ),
                    "FROM latest_by_location l",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sd.ddt",
                    "    FROM seasonal_ddt sd",
                    "    WHERE sd.location_id = l.location_id",
                    "      AND sd.timeseries_id = l.timeseries_id",
                    "      AND sd.date <= l.date - INTERVAL '1 day'",
                    "    ORDER BY sd.date DESC",
                    "    LIMIT 1",
                    ") prev24 ON TRUE",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sd.ddt",
                    "    FROM seasonal_ddt sd",
                    "    WHERE sd.location_id = l.location_id",
                    "      AND sd.timeseries_id = l.timeseries_id",
                    "      AND sd.date <= l.date - INTERVAL '2 days'",
                    "    ORDER BY sd.date DESC",
                    "    LIMIT 1",
                    ") prev48 ON TRUE",
                    "LEFT JOIN LATERAL (",
                    "    SELECT sd.ddt",
                    "    FROM seasonal_ddt sd",
                    "    WHERE sd.location_id = l.location_id",
                    "      AND sd.timeseries_id = l.timeseries_id",
                    "      AND sd.date <= l.date - INTERVAL '7 days'",
                    "    ORDER BY sd.date DESC",
                    "    LIMIT 1",
                    ") prev1w ON TRUE",
                    "JOIN locations loc",
                    "  ON loc.location_id = l.location_id",
                    "WHERE TRUE",
                    "ORDER BY loc.location_code"
                ),
                location_codes_sql
            ),
            con = con
        )

        interpret_loaded_times_as_local(dat, time_columns = c("latest_time"))
    }

    #' Summarize precipitation accumulations by location
    #'
    #' @param location_codes Character vector of location codes.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest time and 1-week, 1-month, 6-month totals.
    #' @keywords internal
    #' @noRd
    get_precipitation_timeseries_summary <- function(
        location_codes,
        con,
        reference_time = NULL
    ) {
        location_codes <- unique(stats::na.omit(unlist(
            location_codes,
            use.names = FALSE
        )))
        if (length(location_codes) == 0) {
            return(data.frame())
        }

        location_codes_sql <- paste(
            DBI::dbQuoteString(con, location_codes),
            collapse = ","
        )

        ref_ts_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        ref_date_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }

        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                    "),",
                    "target_timeseries AS (",
                    "    SELECT ts.location_id, ts.timeseries_id",
                    "    FROM timeseries ts",
                    "    JOIN locations loc ON loc.location_id = ts.location_id",
                    "    JOIN target_locations tl ON tl.location_code = loc.location_code",
                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "    WHERE p.param_name = 'precipitation, total'",
                    "),",
                    "latest_by_location AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        t.location_id, t.timeseries_id, mc.date AS last_date",
                    "    FROM target_timeseries t",
                    "    JOIN LATERAL (",
                    "        SELECT date FROM measurements_calculated_daily",
                    "        WHERE timeseries_id = t.timeseries_id",
                    "          AND value IS NOT NULL",
                    paste0(
                        "          AND date < ",
                        ref_date_sql,
                        " + INTERVAL '1 day'"
                    ),
                    "        ORDER BY date DESC LIMIT 1",
                    "    ) mc ON TRUE",
                    "    ORDER BY location_id, mc.date DESC, timeseries_id",
                    "),",
                    "current_accumulations AS (",
                    "    SELECT",
                    "        l.location_id,",
                    "        SUM(mc.value) FILTER (WHERE mc.date > l.last_date - INTERVAL '7 days' AND mc.date <= l.last_date) AS precipitation_1w_accumulation,",
                    "        SUM(mc.value) FILTER (WHERE mc.date > l.last_date - INTERVAL '1 month' AND mc.date <= l.last_date) AS precipitation_1m_accumulation,",
                    "        SUM(mc.value) FILTER (WHERE mc.date > l.last_date - INTERVAL '6 months' AND mc.date <= l.last_date) AS precipitation_6m_accumulation",
                    "    FROM latest_by_location l",
                    "    JOIN measurements_calculated_daily mc ON mc.timeseries_id = l.timeseries_id",
                    "    WHERE mc.value IS NOT NULL",
                    "      AND mc.date > l.last_date - INTERVAL '6 months'",
                    "      AND mc.date <= l.last_date",
                    "    GROUP BY l.location_id",
                    ")",
                    "SELECT",
                    "    loc.location_id, loc.location_code, loc.name,",
                    "    l.last_date::timestamp AS latest_time,",
                    "    ca.precipitation_1w_accumulation,",
                    "    ca.precipitation_1m_accumulation,",
                    "    ca.precipitation_6m_accumulation,",
                    paste0(
                        "    EXTRACT(EPOCH FROM (",
                        ref_ts_sql,
                        " - l.last_date::timestamp)) / 3600.0 AS last_data_age_hours"
                    ),
                    "FROM target_locations tl",
                    "JOIN locations loc ON loc.location_code = tl.location_code",
                    "LEFT JOIN latest_by_location l ON l.location_id = loc.location_id",
                    "LEFT JOIN current_accumulations ca ON ca.location_id = loc.location_id",
                    "WHERE l.last_date IS NOT NULL",
                    "ORDER BY loc.location_code"
                ),
                location_codes_sql
            ),
            con = con
        )

        interpret_loaded_times_as_local(dat, time_columns = c("latest_time"))
    }

    #' Summarize latest snow survey observations by location
    #'
    #' @param location_codes Character vector of location codes.
    #' @param parameter Snow survey parameter label.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest and March/April/May values.
    #' @keywords internal
    #' @noRd
    get_snow_survey_summary <- function(
        location_codes,
        parameter,
        con,
        reference_time = NULL
    ) {
        location_codes <- unique(stats::na.omit(unlist(
            location_codes,
            use.names = FALSE
        )))
        if (length(location_codes) == 0) {
            return(data.frame())
        }

        location_codes_sql <- paste(
            DBI::dbQuoteString(con, location_codes),
            collapse = ","
        )
        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )

        ref_ts <- if (is.null(reference_time)) {
            Sys.time()
        } else {
            as.POSIXct(reference_time)
        }
        ref_ts_sql <- paste0(
            "'",
            format(ref_ts, "%Y-%m-%d %H:%M:%S"),
            "'::timestamp"
        )
        ref_year <- as.integer(format(ref_ts, "%Y"))

        dat <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::text[]) AS location_code",
                    "),",
                    "survey_values AS (",
                    "    SELECT l.location_id, l.location_code, s.sample_id,",
                    "        s.target_datetime, dr.result AS value",
                    "    FROM target_locations tl",
                    "    JOIN locations l ON l.location_code = tl.location_code",
                    "    JOIN samples s ON s.location_id = l.location_id",
                    "    JOIN discrete.results dr ON dr.sample_id = s.sample_id",
                    "    JOIN parameters p ON p.parameter_id = dr.parameter_id",
                    "    WHERE p.param_name = %s",
                    "      AND dr.result IS NOT NULL",
                    "      AND s.target_datetime IS NOT NULL",
                    paste0("      AND s.target_datetime <= ", ref_ts_sql),
                    "      AND EXTRACT(MONTH FROM s.target_datetime) IN (3, 4, 5)",
                    "      AND EXTRACT(DAY FROM s.target_datetime) = 1",
                    "),",
                    "latest_by_location AS (",
                    "    SELECT DISTINCT ON (location_id)",
                    "        location_id, sample_id, target_datetime AS latest_time, value AS current_value",
                    "    FROM survey_values",
                    "    ORDER BY location_id, target_datetime DESC, sample_id DESC",
                    "),",
                    "current_year_values AS (",
                    "    SELECT location_id,",
                    sprintf(
                        "        MAX(value) FILTER (WHERE EXTRACT(YEAR FROM target_datetime)::int = %d AND EXTRACT(MONTH FROM target_datetime) = 3) AS march_1_value,",
                        ref_year
                    ),
                    sprintf(
                        "        MAX(value) FILTER (WHERE EXTRACT(YEAR FROM target_datetime)::int = %d AND EXTRACT(MONTH FROM target_datetime) = 4) AS april_1_value,",
                        ref_year
                    ),
                    sprintf(
                        "        MAX(value) FILTER (WHERE EXTRACT(YEAR FROM target_datetime)::int = %d AND EXTRACT(MONTH FROM target_datetime) = 5) AS may_1_value",
                        ref_year
                    ),
                    "    FROM survey_values GROUP BY location_id",
                    ")",
                    "SELECT loc.location_id, loc.location_code, loc.name,",
                    "    l.latest_time, l.current_value,",
                    "    cy.march_1_value, cy.april_1_value, cy.may_1_value,",
                    paste0(
                        "    EXTRACT(EPOCH FROM (",
                        ref_ts_sql,
                        " - l.latest_time)) / 3600.0 AS last_data_age_hours"
                    ),
                    "FROM latest_by_location l",
                    "JOIN locations loc ON loc.location_id = l.location_id",
                    "LEFT JOIN current_year_values cy ON cy.location_id = l.location_id",
                    "ORDER BY loc.location_code"
                ),
                location_codes_sql,
                parameter_sql
            ),
            con = con
        )

        interpret_loaded_times_as_local(dat, time_columns = c("latest_time"))
    }

    #' Summarize latest parameter values by location id
    #'
    #' @param location_ids Integer vector of location ids.
    #' @param parameter Character parameter label.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Data frame with latest values and deltas by location id.
    #' @keywords internal
    #' @noRd
    get_latest_parameter_summary_by_location_id <- function(
        location_ids,
        parameter,
        con,
        reference_time = NULL
    ) {
        location_ids <- unique(stats::na.omit(as.integer(location_ids)))
        if (length(location_ids) == 0) {
            return(data.frame())
        }

        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )
        reference_ts <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        reference_date <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }

        YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH target_locations AS (",
                    "    SELECT UNNEST(ARRAY[%s]::int[]) AS location_id",
                    "),",
                    "target_timeseries AS (",
                    "    SELECT ts.location_id, ts.timeseries_id",
                    "    FROM timeseries ts",
                    "    JOIN target_locations tl ON tl.location_id = ts.location_id",
                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "    WHERE p.param_name = %s",
                    "),",
                    "continuous_latest AS (",
                    "    SELECT DISTINCT ON (tt.location_id)",
                    "        tt.location_id,",
                    "        tt.timeseries_id,",
                    "        mc.datetime AS latest_time,",
                    "        mc.value AS current_value",
                    "    FROM target_timeseries tt",
                    "    JOIN measurements_continuous mc ON mc.timeseries_id = tt.timeseries_id",
                    "    WHERE mc.value IS NOT NULL",
                    paste0("      AND mc.datetime <= ", reference_ts),
                    "    ORDER BY tt.location_id, mc.datetime DESC, tt.timeseries_id",
                    "),",
                    "continuous_change AS (",
                    "    SELECT",
                    "        cl.location_id,",
                    "        cl.latest_time,",
                    paste0(
                        "        EXTRACT(EPOCH FROM (",
                        reference_ts,
                        " - cl.latest_time)) / 3600.0 AS last_data_age_hours,"
                    ),
                    "        cl.current_value,",
                    "        cl.current_value - prev24.value AS change_24h,",
                    "        cl.current_value - prev48.value AS change_48h,",
                    "        cl.current_value - prev1w.value AS change_1w,",
                    "        1 AS source_priority",
                    "    FROM continuous_latest cl",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value",
                    "        FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '24 hours'",
                    "        ORDER BY mc.datetime DESC",
                    "        LIMIT 1",
                    "    ) prev24 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value",
                    "        FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '48 hours'",
                    "        ORDER BY mc.datetime DESC",
                    "        LIMIT 1",
                    "    ) prev48 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mc.value",
                    "        FROM measurements_continuous mc",
                    "        WHERE mc.timeseries_id = cl.timeseries_id",
                    "          AND mc.value IS NOT NULL",
                    "          AND mc.datetime <= cl.latest_time - INTERVAL '7 days'",
                    "        ORDER BY mc.datetime DESC",
                    "        LIMIT 1",
                    "    ) prev1w ON TRUE",
                    "),",
                    "daily_latest AS (",
                    "    SELECT DISTINCT ON (tt.location_id)",
                    "        tt.location_id,",
                    "        tt.timeseries_id,",
                    "        mcd.date::timestamp AS latest_time,",
                    "        mcd.value AS current_value",
                    "    FROM target_timeseries tt",
                    "    JOIN measurements_calculated_daily mcd ON mcd.timeseries_id = tt.timeseries_id",
                    "    WHERE mcd.value IS NOT NULL",
                    paste0("      AND mcd.date <= ", reference_date),
                    "    ORDER BY tt.location_id, mcd.date DESC, tt.timeseries_id",
                    "),",
                    "daily_change AS (",
                    "    SELECT",
                    "        dl.location_id,",
                    "        dl.latest_time,",
                    paste0(
                        "        EXTRACT(EPOCH FROM (",
                        reference_ts,
                        " - dl.latest_time)) / 3600.0 AS last_data_age_hours,"
                    ),
                    "        dl.current_value,",
                    "        dl.current_value - prev24.value AS change_24h,",
                    "        dl.current_value - prev48.value AS change_48h,",
                    "        dl.current_value - prev1w.value AS change_1w,",
                    "        2 AS source_priority",
                    "    FROM daily_latest dl",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value",
                    "        FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '1 day'",
                    "        ORDER BY mcd.date DESC",
                    "        LIMIT 1",
                    "    ) prev24 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value",
                    "        FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '2 day'",
                    "        ORDER BY mcd.date DESC",
                    "        LIMIT 1",
                    "    ) prev48 ON TRUE",
                    "    LEFT JOIN LATERAL (",
                    "        SELECT mcd.value",
                    "        FROM measurements_calculated_daily mcd",
                    "        WHERE mcd.timeseries_id = dl.timeseries_id",
                    "          AND mcd.value IS NOT NULL",
                    "          AND mcd.date::timestamp <= dl.latest_time - INTERVAL '7 day'",
                    "        ORDER BY mcd.date DESC",
                    "        LIMIT 1",
                    "    ) prev1w ON TRUE",
                    "),",
                    "combined AS (",
                    "    SELECT location_id, latest_time, last_data_age_hours, current_value, change_24h, change_48h, change_1w, source_priority FROM continuous_change",
                    "    UNION ALL",
                    "    SELECT location_id, latest_time, last_data_age_hours, current_value, change_24h, change_48h, change_1w, source_priority FROM daily_change",
                    "),",
                    "ranked AS (",
                    "    SELECT",
                    "        c.*,",
                    "        ROW_NUMBER() OVER (",
                    "            PARTITION BY c.location_id",
                    "            ORDER BY c.latest_time DESC, c.source_priority",
                    "        ) AS rn",
                    "    FROM combined c",
                    ")",
                    "SELECT",
                    "    location_id,",
                    "    latest_time,",
                    "    last_data_age_hours,",
                    "    current_value,",
                    "    change_24h,",
                    "    change_48h,",
                    "    change_1w",
                    "FROM ranked",
                    "WHERE rn = 1"
                ),
                paste(location_ids, collapse = ","),
                parameter_sql
            ),
            con = con
        )
    }

    #' Fetch a spatial vector layer from the database as an sf object
    #'
    #' Queries the `spatial.vectors` table, optionally filtering by feature name,
    #' reprojects geometries to the requested CRS, and returns an `sf` object.
    #'
    #' @param feature_name Character vector of feature names to include. When
    #'   `NULL` (default) all features in the matching layer(s) are returned.
    #' @param layer_name Character vector of layer names to query (matched against
    #'   the `layer_name` column of `spatial.vectors`).
    #' @param con A DBI database connection.
    #' @param epsg Integer EPSG code for the output CRS. Defaults to `4326`
    #'   (WGS 84).
    #'
    #' @return An `sf` object with all columns from `spatial.vectors` plus the
    #'   well-known-text geometry reprojected to `epsg`, or `NULL` when no rows
    #'   match the supplied filters.
    get_spatial_layer_as_sf <- function(
        feature_name = NULL,
        layer_name,
        con,
        epsg = 4326
    ) {
        layer_values <- unlist(layer_name, use.names = FALSE)
        if (length(layer_values) == 0) {
            return(NULL)
        }

        layer_sql <- paste(
            DBI::dbQuoteString(con, layer_values),
            collapse = ","
        )
        where_clauses <- c(sprintf("layer_name IN (%s)", layer_sql))

        if (!is.null(feature_name)) {
            feature_values <- unique(stats::na.omit(unlist(
                feature_name,
                use.names = FALSE
            )))
            feature_values <- feature_values[nzchar(feature_values)]

            if (length(feature_values) > 0) {
                feature_sql <- paste(
                    DBI::dbQuoteString(con, feature_values),
                    collapse = ","
                )
                where_clauses <- c(
                    where_clauses,
                    sprintf("feature_name IN (%s)", feature_sql)
                )
            }
        }

        query <- sprintf(
            paste(
                "SELECT",
                "    *,",
                "    ST_AsText(ST_Transform(geom, %d)) AS geom_wkt",
                "FROM spatial.vectors",
                "WHERE %s"
            ),
            epsg,
            paste(where_clauses, collapse = " AND ")
        )

        dat <- YGwater::dbGetQueryDT(query, con = con)
        if (is.null(dat) || nrow(dat) == 0) {
            return(NULL)
        }

        sf::st_as_sf(dat, wkt = "geom_wkt", crs = epsg)
    }

    #' Look up location records for gauges in a community configuration
    #'
    #' Resolves location metadata (name, code, ID, latitude, longitude) from the
    #' database for all gauges described in a community JSON configuration. The
    #' lookup first attempts to match by explicit `location_id` / `location_code`
    #' values found in the configuration entries; if no rows are found it falls
    #' back to matching by gauge name.
    #'
    #' @param community_data Named list of gauge configuration entries (same
    #'   structure as accepted by `get_encoded_gauge_metadata`).
    #' @param con A DBI database connection.
    #'
    #' @return A data frame with columns `name`, `location_code`, `location_id`,
    #'   `latitude`, and `longitude` (one row per unique matching location), or an
    #'   empty data frame when no matches are found or `community_data` is `NULL`.
    location_lookup_for_community <- function(community_data, con) {
        if (is.null(community_data) || length(community_data) == 0) {
            return(data.frame())
        }

        location_names <- unique(stats::na.omit(unlist(
            names(community_data),
            use.names = FALSE
        )))

        entry_list <- unlist(
            community_data,
            recursive = FALSE,
            use.names = FALSE
        )

        extract_entry_scalar <- function(entry, field) {
            value <- entry[[field]]
            if (is.null(value) || length(value) == 0) {
                return(NA_character_)
            }
            as.character(value[[1]])
        }

        location_ids <- integer(0)
        location_codes <- character(0)

        if (length(entry_list) > 0) {
            location_ids <- suppressWarnings(as.integer(vapply(
                entry_list,
                extract_entry_scalar,
                field = "location_id",
                FUN.VALUE = character(1)
            )))
            location_ids <- unique(stats::na.omit(location_ids))

            location_codes <- vapply(
                entry_list,
                extract_entry_scalar,
                field = "location_code",
                FUN.VALUE = character(1)
            )
            location_codes <- unique(stats::na.omit(location_codes))
            location_codes <- location_codes[nzchar(location_codes)]
        }

        dat <- data.frame()

        # Prefer strict DB matches by explicit IDs/codes from JSON metadata.
        where_clauses <- character(0)
        if (length(location_ids) > 0) {
            where_clauses <- c(
                where_clauses,
                sprintf(
                    "location_id IN (%s)",
                    paste(location_ids, collapse = ",")
                )
            )
        }
        if (length(location_codes) > 0) {
            location_codes_sql <- paste(
                DBI::dbQuoteString(con, location_codes),
                collapse = ","
            )
            where_clauses <- c(
                where_clauses,
                sprintf("location_code IN (%s)", location_codes_sql)
            )
        }

        if (length(where_clauses) > 0) {
            dat <- YGwater::dbGetQueryDT(
                paste(
                    "SELECT DISTINCT",
                    "    name,",
                    "    location_code,",
                    "    location_id,",
                    "    latitude,",
                    "    longitude",
                    "FROM locations",
                    sprintf(
                        "WHERE %s",
                        paste(where_clauses, collapse = " OR ")
                    ),
                    "ORDER BY name"
                ),
                con = con
            )
        }

        # Fallback: if no strict ID/code hits, try matching by location name.
        if ((is.null(dat) || nrow(dat) == 0) && length(location_names) > 0) {
            location_names_sql <- paste(
                DBI::dbQuoteString(con, location_names),
                collapse = ","
            )
            dat <- YGwater::dbGetQueryDT(
                paste(
                    "SELECT DISTINCT",
                    "    name,",
                    "    location_code,",
                    "    location_id,",
                    "    latitude,",
                    "    longitude",
                    "FROM locations",
                    sprintf("WHERE name IN (%s)", location_names_sql),
                    "ORDER BY name"
                ),
                con = con
            )
        }

        if (is.null(dat) || nrow(dat) == 0) {
            return(data.frame())
        }

        dat$location_code <- as.character(dat$location_code)
        dat$name <- as.character(dat$name)
        dat
    }

    #' Extract location codes from a community JSON configuration
    #'
    #' Walks the nested community configuration list and collects every unique,
    #' non-empty `location_code` string found in the leaf entries.
    #'
    #' @param community_data Named list of gauge configuration entries (same
    #'   structure as accepted by `get_encoded_gauge_metadata`).
    #'
    #' @return A character vector of unique, non-empty location codes, or
    #'   `character(0)` when `community_data` is `NULL`, empty, or contains no
    #'   valid codes.
    community_location_codes_from_json <- function(community_data) {
        if (is.null(community_data) || length(community_data) == 0) {
            return(character(0))
        }

        entry_list <- unlist(
            community_data,
            recursive = FALSE,
            use.names = FALSE
        )
        if (length(entry_list) == 0) {
            return(character(0))
        }

        extract_code <- function(entry) {
            value <- entry[["location_code"]]
            if (is.null(value) || length(value) == 0) {
                return(NA_character_)
            }
            as.character(value[[1]])
        }

        codes <- vapply(entry_list, extract_code, FUN.VALUE = character(1))
        codes <- unique(stats::na.omit(codes))
        codes[nzchar(codes)]
    }

    # ---------------------------------------------------------------------------
    # Plot helpers (ported from dev/freshet_forecasting/dashboard.r)
    # ---------------------------------------------------------------------------

    #' Normalize historical start year for climatology windows
    #'
    #' @param historical_start_year Candidate start year input.
    #' @return Integer year constrained to a valid range, defaulting to 2020.
    #' @keywords internal
    #' @noRd
    normalize_historical_start_year <- function(historical_start_year) {
        current_year <- as.integer(format(Sys.Date(), "%Y"))
        historical_start_year <- suppressWarnings(as.integer(
            historical_start_year[[1]]
        ))
        if (
            length(historical_start_year) != 1 ||
                is.na(historical_start_year) ||
                historical_start_year < 1980 ||
                historical_start_year > current_year
        ) {
            return(2020L)
        }
        historical_start_year
    }

    historical_norm_years <- function(value) {
        selected <- as.character(value[[1]] %||% "1990-2020")
        current_year <- as.integer(format(Sys.Date(), "%Y"))

        switch(
            selected,
            "entire-record" = list(
                start = NA_integer_,
                end = NA_integer_
            ),
            "last-30-years" = list(
                start = current_year - 30L,
                end = current_year
            ),
            list(start = 1990L, end = 2020L)
        )
    }

    normalize_precip_accumulation <- function(value) {
        allowed <- c("1 week", "48h", "24h", "12h", "6h", "1h")
        selected <- as.character(value[[1]] %||% "1 week")
        if (!selected %in% allowed) {
            return("1 week")
        }
        selected
    }

    precip_accumulation_hours <- function(value) {
        selected <- normalize_precip_accumulation(value)
        switch(
            selected,
            "1 week" = 168L,
            "48h" = 48L,
            "24h" = 24L,
            "12h" = 12L,
            "6h" = 6L,
            "1h" = 1L,
            168L
        )
    }

    precip_accumulation_display <- function(
        value,
        lang = language$language
    ) {
        selected <- normalize_precip_accumulation(value)
        switch(
            selected,
            "1 week" = tr("flood_accumulation_week", lang),
            "48h" = "48 h",
            "24h" = "24 h",
            "12h" = "12 h",
            "6h" = "6 h",
            "1h" = "1 h",
            selected
        )
    }

    parameter_display_label <- function(
        parameter,
        precip_accumulation = "1 week",
        lang = language$language
    ) {
        if (identical(parameter, "precipitation (1wk)")) {
            return(sprintf(
                tr("flood_precipitation_display", lang),
                precip_accumulation_display(precip_accumulation)
            ))
        }
        choices <- flood_dashboard_parameter_choices(lang)
        label <- names(choices)[match(parameter, unname(choices))]
        if (length(label) == 1 && !is.na(label)) label else parameter
    }

    #' Get y-axis title for a parameter
    #'
    #' @param parameter Character parameter label.
    #' @return Character axis title.
    #' @keywords internal
    #' @noRd
    parameter_axis_title <- function(
        parameter,
        precip_accumulation = "1 week",
        lang = language$language
    ) {
        if (identical(parameter, "precipitation (1wk)")) {
            return(sprintf(
                tr("flood_precipitation_axis", lang),
                precip_accumulation_display(precip_accumulation)
            ))
        }
        parameter_display_label(parameter, precip_accumulation, lang)
    }

    sanitize_loaded_series_values <- function(dat, parameter) {
        if (
            is.null(dat) ||
                nrow(dat) == 0 ||
                !"value" %in% names(dat) ||
                identical(parameter, "temperature, air")
        ) {
            return(dat)
        }
        dat$value[!is.na(dat$value) & dat$value < 0] <- NA_real_
        dat
    }

    empty_plotly_widget <- function(title = NULL, annotations = NULL) {
        widget <- plotly::plot_ly(
            x = numeric(0),
            y = numeric(0),
            type = "scatter",
            mode = "lines",
            hoverinfo = "skip",
            showlegend = FALSE
        )
        plotly::layout(widget, title = title, annotations = annotations)
    }

    get_return_period_discharge <- function(
        location_codes,
        parameter = "water flow",
        return_periods = c(2, 5, 10, 25, 50, 100),
        con
    ) {
        location_codes_str <- paste(
            sprintf("'%s'", location_codes),
            collapse = ","
        )
        percentiles <- 1 - (1 / return_periods)
        percentile_cols <- paste(
            sprintf(
                "percentile_cont(%.4f) WITHIN GROUP (ORDER BY annual_peak) AS rp_%d",
                percentiles,
                return_periods
            ),
            collapse = ", "
        )
        YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH annual_peaks AS (",
                    "    SELECT",
                    "        ts.location_id,",
                    "        l.location_code,",
                    "        EXTRACT(YEAR FROM mc.date)::int AS year,",
                    "        MAX(mc.value) AS annual_peak",
                    "    FROM measurements_calculated_daily mc",
                    "    JOIN timeseries ts ON mc.timeseries_id = ts.timeseries_id",
                    "    JOIN locations l ON ts.location_id = l.location_id",
                    "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                    "    WHERE l.location_code IN (%s)",
                    "      AND p.param_name = '%s'",
                    "    GROUP BY ts.location_id, l.location_code, EXTRACT(YEAR FROM mc.date)",
                    ")",
                    "SELECT location_id, location_code, COUNT(*) AS n_years, %s",
                    "FROM annual_peaks",
                    "GROUP BY location_id, location_code"
                ),
                location_codes_str,
                parameter,
                percentile_cols
            ),
            con = con
        )
    }

    get_daily_percentiles <- function(
        location_codes,
        parameter = "water flow",
        con,
        historical_start_year = 1990,
        historical_end_year = 2020,
        precip_accumulation = "1 week"
    ) {
        query_parameter <- parameter_query_name(parameter)
        location_codes_str <- paste(
            sprintf("'%s'", location_codes),
            collapse = ","
        )
        current_year <- as.integer(format(Sys.Date(), "%Y"))
        historical_start_year <- suppressWarnings(as.integer(
            historical_start_year[[1]]
        ))
        historical_end_year <- suppressWarnings(as.integer(
            historical_end_year[[1]]
        ))
        entire_record <-
            length(historical_start_year) != 1 ||
            length(historical_end_year) != 1 ||
            is.na(historical_start_year) ||
            is.na(historical_end_year)

        if (entire_record) {
            historical_start_date_sql <- "DATE '0001-01-01'"
            historical_end_date_sql <- "DATE '9999-12-31'"
        } else {
            if (
                historical_start_year < 1980 ||
                    historical_start_year > current_year
            ) {
                historical_start_year <- 1990L
            }
            if (
                historical_end_year < 1980 || historical_end_year > current_year
            ) {
                historical_end_year <- 2020L
            }
            if (historical_end_year < historical_start_year) {
                historical_end_year <- historical_start_year
            }
            historical_start_date_sql <- paste0(
                "MAKE_DATE(",
                historical_start_year,
                ", 1, 1)"
            )
            historical_end_date_sql <- paste0(
                "MAKE_DATE(",
                historical_end_year,
                ", 12, 31)"
            )
        }

        if (identical(parameter, "temperature, air")) {
            aggregation_sql <- DBI::dbQuoteString(
                con,
                daily_temperature_aggregation_name()
            )
            return(YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH selected_timeseries AS (",
                        "    SELECT DISTINCT ON (l.location_code)",
                        "        l.location_code, ts.timeseries_id",
                        "    FROM timeseries ts",
                        "    JOIN locations l ON ts.location_id = l.location_id",
                        "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                        "    JOIN aggregation_types a ON a.aggregation_type_id = ts.aggregation_type_id",
                        "    WHERE l.location_code IN (%s)",
                        "      AND p.param_name = 'temperature, air'",
                        "    ORDER BY l.location_code,",
                        "      CASE WHEN a.aggregation_type = %s THEN 1",
                        "           WHEN LOWER(a.aggregation_type) IN ('average', 'mean') THEN 2",
                        "           ELSE 3 END,",
                        "      ts.timeseries_id",
                        "),",
                        "daily_values AS (",
                        "    SELECT st.location_code,",
                        "        CASE WHEN EXTRACT(MONTH FROM mc.date) > 2 AND ((EXTRACT(YEAR FROM mc.date)::int %% 4 = 0 AND EXTRACT(YEAR FROM mc.date)::int %% 100 <> 0) OR EXTRACT(YEAR FROM mc.date)::int %% 400 = 0)",
                        "            THEN EXTRACT(DOY FROM mc.date)::int - 1 ELSE EXTRACT(DOY FROM mc.date)::int END AS doy,",
                        "        mc.value",
                        "    FROM measurements_calculated_daily mc",
                        "    JOIN selected_timeseries st ON mc.timeseries_id = st.timeseries_id",
                        "    WHERE TRUE",
                        paste0(
                            "      AND mc.date >= ",
                            historical_start_date_sql
                        ),
                        paste0(
                            "      AND mc.date <= ",
                            historical_end_date_sql
                        ),
                        "      AND NOT (EXTRACT(MONTH FROM mc.date) = 2 AND EXTRACT(DAY FROM mc.date) = 29)",
                        "      AND mc.value IS NOT NULL",
                        "),",
                        "by_doy AS (",
                        "    SELECT location_code, doy, COUNT(*) AS n_values,",
                        "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                        "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                        "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                        "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                        "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                        "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                        "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                        "    FROM daily_values GROUP BY location_code, doy",
                        ")",
                        "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                        "FROM (SELECT DISTINCT location_code FROM daily_values) lc",
                        "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                        "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                        "ORDER BY lc.location_code, gs.doy"
                    ),
                    location_codes_str,
                    aggregation_sql
                ),
                con = con
            ))
        }

        if (identical(parameter, "FDD")) {
            return(YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH daily_temp AS (",
                        "    SELECT l.location_code,",
                        "        mcd.date AS date,",
                        "        mcd.value AS mean_temp",
                        "    FROM measurements_calculated_daily mcd",
                        "    JOIN timeseries ts ON mcd.timeseries_id = ts.timeseries_id",
                        "    JOIN locations l ON ts.location_id = l.location_id",
                        "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                        "    WHERE l.location_code IN (%s)",
                        "      AND p.param_name = 'temperature, air'",
                        "      AND mcd.value IS NOT NULL",
                        paste0(
                            "      AND mcd.date >= ",
                            historical_start_date_sql
                        ),
                        paste0(
                            "      AND mcd.date <= ",
                            historical_end_date_sql
                        ),
                        "),",
                        "daily_fdd AS (",
                        "    SELECT dt.location_code, dt.date,",
                        "        GREATEST(-dt.mean_temp, 0) AS fdd_day,",
                        "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 10",
                        "            THEN EXTRACT(YEAR FROM dt.date)::int",
                        "            ELSE EXTRACT(YEAR FROM dt.date)::int - 1",
                        "        END AS season_start_year",
                        "    FROM daily_temp dt",
                        "),",
                        "seasonal_fdd AS (",
                        "    SELECT df.location_code, df.date,",
                        "        1 + SUM(df.fdd_day) OVER (PARTITION BY df.location_code, df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                        "          - FIRST_VALUE(df.fdd_day) OVER (PARTITION BY df.location_code, df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                        "    FROM daily_fdd df",
                        "),",
                        "daily_values AS (",
                        "    SELECT location_code,",
                        "        CASE WHEN EXTRACT(MONTH FROM date) > 2 AND ((EXTRACT(YEAR FROM date)::int %% 4 = 0 AND EXTRACT(YEAR FROM date)::int %% 100 <> 0) OR EXTRACT(YEAR FROM date)::int %% 400 = 0)",
                        "            THEN EXTRACT(DOY FROM date)::int - 1 ELSE EXTRACT(DOY FROM date)::int END AS doy,",
                        "        value FROM seasonal_fdd",
                        "    WHERE NOT (EXTRACT(MONTH FROM date) = 2 AND EXTRACT(DAY FROM date) = 29) AND value IS NOT NULL",
                        "),",
                        "by_doy AS (",
                        "    SELECT location_code, doy, COUNT(*) AS n_values,",
                        "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                        "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                        "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                        "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                        "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                        "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                        "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                        "    FROM daily_values GROUP BY location_code, doy",
                        ")",
                        "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                        "FROM (SELECT DISTINCT location_code FROM daily_values) lc",
                        "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                        "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                        "ORDER BY lc.location_code, gs.doy"
                    ),
                    location_codes_str
                ),
                con = con
            ))
        }

        if (identical(parameter, "DDT")) {
            return(YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH daily_temp AS (",
                        "    SELECT l.location_code,",
                        "        mcd.date AS date,",
                        "        mcd.value AS mean_temp",
                        "    FROM measurements_calculated_daily mcd",
                        "    JOIN timeseries ts ON mcd.timeseries_id = ts.timeseries_id",
                        "    JOIN locations l ON ts.location_id = l.location_id",
                        "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                        "    WHERE l.location_code IN (%s)",
                        "      AND p.param_name = 'temperature, air'",
                        "      AND mcd.value IS NOT NULL",
                        paste0(
                            "      AND mcd.date >= ",
                            historical_start_date_sql
                        ),
                        paste0(
                            "      AND mcd.date <= ",
                            historical_end_date_sql
                        ),
                        "),",
                        "daily_ddt AS (",
                        "    SELECT dt.location_code, dt.date,",
                        "        GREATEST(dt.mean_temp, 0) AS ddt_day,",
                        "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 4",
                        "            THEN EXTRACT(YEAR FROM dt.date)::int",
                        "            ELSE EXTRACT(YEAR FROM dt.date)::int - 1",
                        "        END AS season_start_year",
                        "    FROM daily_temp dt",
                        "),",
                        "seasonal_ddt AS (",
                        "    SELECT df.location_code, df.date,",
                        "        1 + SUM(df.ddt_day) OVER (PARTITION BY df.location_code, df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                        "          - FIRST_VALUE(df.ddt_day) OVER (PARTITION BY df.location_code, df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                        "    FROM daily_ddt df",
                        "),",
                        "daily_values AS (",
                        "    SELECT location_code,",
                        "        CASE WHEN EXTRACT(MONTH FROM date) > 2 AND ((EXTRACT(YEAR FROM date)::int %% 4 = 0 AND EXTRACT(YEAR FROM date)::int %% 100 <> 0) OR EXTRACT(YEAR FROM date)::int %% 400 = 0)",
                        "            THEN EXTRACT(DOY FROM date)::int - 1 ELSE EXTRACT(DOY FROM date)::int END AS doy,",
                        "        value FROM seasonal_ddt",
                        "    WHERE NOT (EXTRACT(MONTH FROM date) = 2 AND EXTRACT(DAY FROM date) = 29) AND value IS NOT NULL",
                        "),",
                        "by_doy AS (",
                        "    SELECT location_code, doy, COUNT(*) AS n_values,",
                        "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                        "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                        "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                        "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                        "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                        "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                        "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                        "    FROM daily_values GROUP BY location_code, doy",
                        ")",
                        "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                        "FROM (SELECT DISTINCT location_code FROM daily_values) lc",
                        "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                        "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                        "ORDER BY lc.location_code, gs.doy"
                    ),
                    location_codes_str
                ),
                con = con
            ))
        }

        if (identical(parameter, "precipitation (1wk)")) {
            accumulation_hours <- precip_accumulation_hours(
                precip_accumulation
            )
            if ((accumulation_hours %% 24L) != 0L) {
                return(data.frame())
            }
            lookback_days <- max((accumulation_hours %/% 24L) - 1L, 0L)
            return(YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH daily_values AS (",
                        "    SELECT l.location_code, mc.date, mc.value",
                        "    FROM measurements_calculated_daily mc",
                        "    JOIN timeseries ts ON mc.timeseries_id = ts.timeseries_id",
                        "    JOIN locations l ON ts.location_id = l.location_id",
                        "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                        "    WHERE l.location_code IN (%s)",
                        "      AND p.param_name = 'precipitation, total'",
                        paste0(
                            "      AND mc.date >= ",
                            historical_start_date_sql
                        ),
                        paste0(
                            "      AND mc.date <= ",
                            historical_end_date_sql
                        ),
                        "      AND NOT (EXTRACT(MONTH FROM mc.date) = 2 AND EXTRACT(DAY FROM mc.date) = 29)",
                        "      AND mc.value IS NOT NULL",
                        "),",
                        "rolling_week AS (",
                        "    SELECT location_code, date,",
                        "        SUM(value) OVER (PARTITION BY location_code ORDER BY date ROWS BETWEEN %d PRECEDING AND CURRENT ROW) AS rolling_accumulation",
                        "    FROM daily_values",
                        "),",
                        "daily_weekly AS (",
                        "    SELECT location_code,",
                        "        CASE WHEN EXTRACT(MONTH FROM date) > 2 AND ((EXTRACT(YEAR FROM date)::int %% 4 = 0 AND EXTRACT(YEAR FROM date)::int %% 100 <> 0) OR EXTRACT(YEAR FROM date)::int %% 400 = 0)",
                        "            THEN EXTRACT(DOY FROM date)::int - 1 ELSE EXTRACT(DOY FROM date)::int END AS doy,",
                        "        rolling_accumulation AS value FROM rolling_week",
                        "),",
                        "by_doy AS (",
                        "    SELECT location_code, doy, COUNT(*) AS n_values,",
                        "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                        "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                        "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                        "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                        "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                        "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                        "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                        "    FROM daily_weekly GROUP BY location_code, doy",
                        ")",
                        "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                        "FROM (SELECT DISTINCT location_code FROM daily_weekly) lc",
                        "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                        "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                        "ORDER BY lc.location_code, gs.doy"
                    ),
                    location_codes_str,
                    lookback_days
                ),
                con = con
            ))
        }

        if (parameter %in% c("snow water eq (survey)", "snow depth (survey)")) {
            return(tryCatch(
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "WITH survey_values AS (",
                            "    SELECT l.location_code,",
                            "        CASE WHEN EXTRACT(MONTH FROM s.target_datetime) > 2",
                            "            AND ((EXTRACT(YEAR FROM s.target_datetime)::int %% 4 = 0",
                            "                 AND EXTRACT(YEAR FROM s.target_datetime)::int %% 100 <> 0)",
                            "                 OR EXTRACT(YEAR FROM s.target_datetime)::int %% 400 = 0)",
                            "            THEN EXTRACT(DOY FROM s.target_datetime)::int - 1",
                            "            ELSE EXTRACT(DOY FROM s.target_datetime)::int",
                            "        END AS doy,",
                            "        dr.result AS value",
                            "    FROM samples s",
                            "    JOIN discrete.results dr ON dr.sample_id = s.sample_id",
                            "    JOIN parameters p ON p.parameter_id = dr.parameter_id",
                            "    JOIN locations l ON l.location_id = s.location_id",
                            "    WHERE l.location_code IN (%s)",
                            "      AND p.param_name = '%s'",
                            "      AND dr.result IS NOT NULL",
                            "      AND s.target_datetime IS NOT NULL",
                            paste0(
                                "      AND s.target_datetime >= ",
                                historical_start_date_sql
                            ),
                            paste0(
                                "      AND s.target_datetime <= ",
                                historical_end_date_sql,
                                "::timestamp"
                            ),
                            "      AND NOT (EXTRACT(MONTH FROM s.target_datetime) = 2",
                            "               AND EXTRACT(DAY FROM s.target_datetime) = 29)",
                            "),",
                            "by_doy AS (",
                            "    SELECT location_code, doy, COUNT(*) AS n_values,",
                            "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                            "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                            "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                            "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                            "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                            "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                            "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                            "    FROM survey_values GROUP BY location_code, doy",
                            ")",
                            "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                            "FROM (SELECT DISTINCT location_code FROM survey_values) lc",
                            "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                            "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                            "ORDER BY lc.location_code, gs.doy"
                        ),
                        location_codes_str,
                        query_parameter
                    ),
                    con = con
                ),
                error = function(e) data.frame()
            ))
        }

        YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH daily_values AS (",
                    "    SELECT l.location_code,",
                    "        CASE WHEN EXTRACT(MONTH FROM mc.date) > 2 AND ((EXTRACT(YEAR FROM mc.date)::int %% 4 = 0 AND EXTRACT(YEAR FROM mc.date)::int %% 100 <> 0) OR EXTRACT(YEAR FROM mc.date)::int %% 400 = 0)",
                    "            THEN EXTRACT(DOY FROM mc.date)::int - 1 ELSE EXTRACT(DOY FROM mc.date)::int END AS doy,",
                    "        mc.value",
                    "    FROM measurements_calculated_daily mc",
                    "    JOIN timeseries ts ON mc.timeseries_id = ts.timeseries_id",
                    "    JOIN locations l ON ts.location_id = l.location_id",
                    "    JOIN parameters p ON ts.parameter_id = p.parameter_id",
                    "    WHERE l.location_code IN (%s)",
                    "      AND p.param_name = '%s'",
                    paste0("      AND mc.date >= ", historical_start_date_sql),
                    paste0("      AND mc.date <= ", historical_end_date_sql),
                    "      AND NOT (EXTRACT(MONTH FROM mc.date) = 2 AND EXTRACT(DAY FROM mc.date) = 29)",
                    "      AND mc.value IS NOT NULL",
                    "),",
                    "by_doy AS (",
                    "    SELECT location_code, doy, COUNT(*) AS n_values,",
                    "        percentile_cont(0.00) WITHIN GROUP (ORDER BY value) AS p0,",
                    "        percentile_cont(0.10) WITHIN GROUP (ORDER BY value) AS p10,",
                    "        percentile_cont(0.25) WITHIN GROUP (ORDER BY value) AS p25,",
                    "        percentile_cont(0.50) WITHIN GROUP (ORDER BY value) AS p50,",
                    "        percentile_cont(0.75) WITHIN GROUP (ORDER BY value) AS p75,",
                    "        percentile_cont(0.90) WITHIN GROUP (ORDER BY value) AS p90,",
                    "        percentile_cont(1.00) WITHIN GROUP (ORDER BY value) AS p100",
                    "    FROM daily_values GROUP BY location_code, doy",
                    ")",
                    "SELECT lc.location_code, gs.doy, b.n_values, b.p0, b.p10, b.p25, b.p50, b.p75, b.p90, b.p100",
                    "FROM (SELECT DISTINCT location_code FROM daily_values) lc",
                    "CROSS JOIN generate_series(1, 365) AS gs(doy)",
                    "LEFT JOIN by_doy b ON b.location_code = lc.location_code AND b.doy = gs.doy",
                    "ORDER BY lc.location_code, gs.doy"
                ),
                location_codes_str,
                query_parameter
            ),
            con = con
        )
    }

    #' Load station timeseries for plotting
    #'
    #' @param location_code Character location code.
    #' @param parameter Character parameter label.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @param load_entire_record Logical; if TRUE load full historical record.
    #' @param historical_start_year Integer start year for historical daily data.
    #' @return Data frame with `datetime`, `value`, and trace source metadata.
    #' @keywords internal
    #' @noRd
    get_station_timeseries <- function(
        location_code,
        parameter,
        con,
        reference_time = NULL,
        load_entire_record = FALSE,
        historical_start_year = 2020,
        precip_accumulation = "1 week"
    ) {
        if (is.na(location_code) || length(location_code) == 0) {
            return(data.frame(
                datetime = as.POSIXct(character()),
                value = numeric()
            ))
        }

        location_sql <- DBI::dbQuoteString(con, location_code)
        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )
        historical_start_year <- normalize_historical_start_year(
            historical_start_year
        )

        finalize_series <- function(dat) {
            dat <- interpret_loaded_times_as_local(
                dat,
                time_columns = c("datetime")
            )
            if (
                !is.null(dat) &&
                    nrow(dat) > 0 &&
                    "datetime" %in% names(dat)
            ) {
                dat <- dat[order(dat$datetime), , drop = FALSE]
            }
            dat
        }

        ref_ts_sql <- if (is.null(reference_time)) {
            "NOW()"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d %H:%M:%S"),
                "'::timestamp"
            )
        }
        ref_date_sql <- if (is.null(reference_time)) {
            "CURRENT_DATE"
        } else {
            paste0(
                "'",
                format(as.POSIXct(reference_time), "%Y-%m-%d"),
                "'::date"
            )
        }
        recent_cutoff_ts_sql <- dashboard_recent_cutoff_timestamp_sql(
            reference_time
        )
        recent_cutoff_date_sql <- dashboard_recent_cutoff_date_sql(
            reference_time
        )
        historical_daily_min_date_sql <- paste0(
            "MAKE_DATE(",
            historical_start_year,
            ", 1, 1)"
        )

        recent_parameter_sql <- if (parameter %in% c("FDD", "DDT")) {
            DBI::dbQuoteString(con, "temperature, air")
        } else if (identical(parameter, "precipitation (1wk)")) {
            DBI::dbQuoteString(con, "precipitation, total")
        } else {
            parameter_sql
        }

        has_recent_data <- YGwater::dbGetQueryDT(
            sprintf(
                paste(
                    "WITH recent_continuous AS (",
                    "    SELECT 1 FROM measurements_continuous mc",
                    "    JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "    JOIN locations l ON l.location_id = ts.location_id",
                    "    WHERE l.location_code = %s AND p.param_name = %s AND mc.value IS NOT NULL",
                    paste0("      AND mc.datetime >= ", recent_cutoff_ts_sql),
                    paste0("      AND mc.datetime <= ", ref_ts_sql),
                    "    LIMIT 1",
                    "),",
                    "recent_daily AS (",
                    "    SELECT 1 FROM measurements_calculated_daily mcd",
                    "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "    JOIN locations l ON l.location_id = ts.location_id",
                    "    WHERE l.location_code = %s AND p.param_name = %s AND mcd.value IS NOT NULL",
                    paste0("      AND mcd.date >= ", recent_cutoff_date_sql),
                    paste0("      AND mcd.date <= ", ref_date_sql),
                    "    LIMIT 1",
                    ")",
                    "SELECT EXISTS(SELECT 1 FROM recent_continuous) OR EXISTS(SELECT 1 FROM recent_daily) AS has_recent_data"
                ),
                location_sql,
                recent_parameter_sql,
                location_sql,
                recent_parameter_sql
            ),
            con = con
        )

        if (
            nrow(has_recent_data) == 0 ||
                !isTRUE(has_recent_data$has_recent_data[[1]])
        ) {
            if (
                parameter %in%
                    c(
                        "temperature, air",
                        "precipitation (1wk)",
                        "FDD",
                        "DDT"
                    )
            ) {
                # Continue; these parameters are queried from daily series and may be older.
            } else {
                return(data.frame(
                    datetime = as.POSIXct(character()),
                    value = numeric()
                ))
            }
        }

        precip_start_filter_sql <- if (isTRUE(load_entire_record)) {
            paste0("  AND mcd.date >= ", historical_daily_min_date_sql)
        } else {
            paste0("  AND mcd.date >= ", ref_date_sql, " - INTERVAL '2 months'")
        }
        continuous_start_filter_sql <- paste0(
            "  AND mc.datetime >= ",
            ref_ts_sql,
            " - INTERVAL '7 days'"
        )
        daily_fallback_start_filter_sql <- if (isTRUE(load_entire_record)) {
            paste0("  AND mcd.date >= ", historical_daily_min_date_sql)
        } else {
            paste0("  AND mcd.date >= ", ref_date_sql, " - INTERVAL '2 months'")
        }

        if (identical(parameter, "temperature, air")) {
            temperature_daily <- YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "SELECT mcd.date::timestamp AS datetime, mcd.value AS value",
                        "FROM measurements_calculated_daily mcd",
                        "JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                        "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "JOIN locations l ON l.location_id = ts.location_id",
                        "WHERE l.location_code = %s",
                        "  AND p.param_name = 'temperature, air'",
                        "  AND mcd.value IS NOT NULL",
                        daily_fallback_start_filter_sql,
                        paste0("  AND mcd.date <= ", ref_date_sql),
                        "ORDER BY mcd.date"
                    ),
                    location_sql
                ),
                con = con
            )
            temperature_daily <- sanitize_loaded_series_values(
                temperature_daily,
                parameter
            )
            temperature_daily$trace_source <- "observed"
            return(finalize_series(temperature_daily))
        }

        if (identical(parameter, "FDD")) {
            fdd_start_filter_sql <- if (isTRUE(load_entire_record)) {
                paste0("  AND dt.date >= ", historical_daily_min_date_sql)
            } else {
                paste0(
                    "  AND dt.date >= MAKE_DATE(",
                    "CASE WHEN EXTRACT(MONTH FROM ld.latest_date) >= 10 ",
                    "THEN EXTRACT(YEAR FROM ld.latest_date)::int ",
                    "ELSE EXTRACT(YEAR FROM ld.latest_date)::int - 1 END, ",
                    "10, 1)"
                )
            }
            fdd <- YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH daily_temp AS (",
                        "    SELECT mcd.date AS date, mcd.value AS mean_temp",
                        "    FROM measurements_calculated_daily mcd",
                        "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                        "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "    JOIN locations l ON l.location_id = ts.location_id",
                        "    WHERE l.location_code = %s AND p.param_name = 'temperature, air' AND mcd.value IS NOT NULL",
                        paste0("      AND mcd.date <= ", ref_date_sql),
                        "),",
                        "latest_temperature_date AS (",
                        "    SELECT MAX(date) AS latest_date FROM daily_temp",
                        "),",
                        "daily_fdd AS (",
                        "    SELECT dt.date, GREATEST(-dt.mean_temp, 0) AS fdd_day,",
                        "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 10 THEN EXTRACT(YEAR FROM dt.date)::int ELSE EXTRACT(YEAR FROM dt.date)::int - 1 END AS season_start_year",
                        "    FROM daily_temp dt",
                        "    CROSS JOIN latest_temperature_date ld",
                        "    WHERE ld.latest_date IS NOT NULL",
                        fdd_start_filter_sql,
                        "),",
                        "seasonal_fdd AS (",
                        "    SELECT df.date::timestamp AS datetime,",
                        "        1 + SUM(df.fdd_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                        "          - FIRST_VALUE(df.fdd_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                        "    FROM daily_fdd df",
                        ")",
                        "SELECT datetime, value FROM seasonal_fdd ORDER BY datetime"
                    ),
                    location_sql
                ),
                con = con
            )
            fdd$trace_source <- "observed"
            return(finalize_series(fdd))
        }

        if (identical(parameter, "DDT")) {
            ddt_start_filter_sql <- if (isTRUE(load_entire_record)) {
                paste0("  AND dt.date >= ", historical_daily_min_date_sql)
            } else {
                paste0(
                    "  AND dt.date >= MAKE_DATE(",
                    "CASE WHEN EXTRACT(MONTH FROM ld.latest_date) >= 4 ",
                    "THEN EXTRACT(YEAR FROM ld.latest_date)::int ",
                    "ELSE EXTRACT(YEAR FROM ld.latest_date)::int - 1 END, ",
                    "4, 1)"
                )
            }
            ddt <- YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "WITH daily_temp AS (",
                        "    SELECT mcd.date AS date, mcd.value AS mean_temp",
                        "    FROM measurements_calculated_daily mcd",
                        "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                        "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "    JOIN locations l ON l.location_id = ts.location_id",
                        "    WHERE l.location_code = %s AND p.param_name = 'temperature, air' AND mcd.value IS NOT NULL",
                        paste0("      AND mcd.date <= ", ref_date_sql),
                        "),",
                        "latest_temperature_date AS (",
                        "    SELECT MAX(date) AS latest_date FROM daily_temp",
                        "),",
                        "daily_ddt AS (",
                        "    SELECT dt.date, GREATEST(dt.mean_temp, 0) AS ddt_day,",
                        "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 4 THEN EXTRACT(YEAR FROM dt.date)::int ELSE EXTRACT(YEAR FROM dt.date)::int - 1 END AS season_start_year",
                        "    FROM daily_temp dt",
                        "    CROSS JOIN latest_temperature_date ld",
                        "    WHERE ld.latest_date IS NOT NULL",
                        ddt_start_filter_sql,
                        "),",
                        "seasonal_ddt AS (",
                        "    SELECT df.date::timestamp AS datetime,",
                        "        1 + SUM(df.ddt_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                        "          - FIRST_VALUE(df.ddt_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                        "    FROM daily_ddt df",
                        ")",
                        "SELECT datetime, value FROM seasonal_ddt ORDER BY datetime"
                    ),
                    location_sql
                ),
                con = con
            )
            ddt$trace_source <- "observed"
            return(finalize_series(ddt))
        }

        if (identical(parameter, "precipitation (1wk)")) {
            accumulation_hours <- precip_accumulation_hours(
                precip_accumulation
            )
            accumulation_days <- accumulation_hours %/% 24L
            continuous_precip_start_filter_sql <- if (
                isTRUE(load_entire_record)
            ) {
                paste0(
                    "  AND mc.datetime >= ",
                    historical_daily_min_date_sql,
                    "::timestamp"
                )
            } else {
                paste0(
                    "  AND mc.datetime >= ",
                    ref_ts_sql,
                    " - INTERVAL '2 months'"
                )
            }
            precip_db_sql <- DBI::dbQuoteString(con, "precipitation, total")
            precipitation_continuous <- tryCatch(
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "SELECT mc.datetime AS datetime,",
                            "    SUM(mc.value) OVER (ORDER BY mc.datetime RANGE BETWEEN INTERVAL '%s hours' PRECEDING AND CURRENT ROW) AS value",
                            "FROM measurements_continuous mc",
                            "JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                            "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                            "JOIN locations l ON l.location_id = ts.location_id",
                            "WHERE l.location_code = %s AND p.param_name = %s AND mc.value IS NOT NULL",
                            continuous_precip_start_filter_sql,
                            paste0("  AND mc.datetime <= ", ref_ts_sql),
                            "ORDER BY mc.datetime"
                        ),
                        accumulation_hours,
                        location_sql,
                        precip_db_sql
                    ),
                    con = con
                ),
                error = function(e) {
                    # Fallback for PostgreSQL variants that do not support
                    # RANGE ... INTERVAL windows on timestamps.
                    tryCatch(
                        YGwater::dbGetQueryDT(
                            sprintf(
                                paste(
                                    "WITH precip AS (",
                                    "    SELECT mc.datetime, mc.value",
                                    "    FROM measurements_continuous mc",
                                    "    JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                                    "    JOIN locations l ON l.location_id = ts.location_id",
                                    "    WHERE l.location_code = %s",
                                    "      AND p.param_name = %s",
                                    "      AND mc.value IS NOT NULL",
                                    continuous_precip_start_filter_sql,
                                    paste0(
                                        "      AND mc.datetime <= ",
                                        ref_ts_sql
                                    ),
                                    "),",
                                    "stamps AS (",
                                    "    SELECT DISTINCT datetime FROM precip",
                                    "),",
                                    "rolling AS (",
                                    "    SELECT s.datetime, SUM(p.value) AS value",
                                    "    FROM stamps s",
                                    "    JOIN precip p",
                                    "      ON p.datetime >= s.datetime - INTERVAL '%s hours'",
                                    "     AND p.datetime <= s.datetime",
                                    "    GROUP BY s.datetime",
                                    ")",
                                    "SELECT datetime, value",
                                    "FROM rolling",
                                    "ORDER BY datetime"
                                ),
                                location_sql,
                                precip_db_sql,
                                accumulation_hours
                            ),
                            con = con
                        ),
                        error = function(e2) data.frame()
                    )
                }
            )
            precipitation_continuous <- sanitize_loaded_series_values(
                precipitation_continuous,
                parameter
            )
            precipitation_continuous$trace_source <- "realtime_continuous"

            precipitation_daily <- data.frame()
            if ((accumulation_hours %% 24L) == 0L) {
                lookback_days <- max(accumulation_days - 1L, 0L)
                precip_sql <- paste(
                    "SELECT mcd.date::timestamp AS datetime,",
                    sprintf(
                        "    SUM(mcd.value) OVER (ORDER BY mcd.date ROWS BETWEEN %d PRECEDING AND CURRENT ROW) AS value",
                        lookback_days
                    ),
                    "FROM measurements_calculated_daily mcd",
                    "JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                    "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                    "JOIN locations l ON l.location_id = ts.location_id",
                    "WHERE l.location_code = %s AND p.param_name = %s AND mcd.value IS NOT NULL",
                    precip_start_filter_sql,
                    paste0("  AND mcd.date <= ", ref_date_sql),
                    "ORDER BY mcd.date"
                )

                precipitation_daily <- tryCatch(
                    YGwater::dbGetQueryDT(
                        sprintf(precip_sql, location_sql, precip_db_sql),
                        con = con
                    ),
                    error = function(e) data.frame()
                )
                precipitation_daily <- sanitize_loaded_series_values(
                    precipitation_daily,
                    parameter
                )
                precipitation_daily$trace_source <- "historical_daily"
            }

            if (isTRUE(load_entire_record)) {
                if (nrow(precipitation_continuous) == 0) {
                    if (nrow(precipitation_daily) > 0) {
                        precipitation_daily$trace_source <- "observed"
                    }
                    return(finalize_series(precipitation_daily))
                }
                if (nrow(precipitation_daily) == 0) {
                    precipitation_continuous$trace_source <- "observed"
                    return(finalize_series(precipitation_continuous))
                }

                first_continuous_time <- min(
                    precipitation_continuous$datetime,
                    na.rm = TRUE
                )
                first_continuous_date <- as.POSIXct(
                    format(first_continuous_time, "%Y-%m-%d"),
                    tz = attr(first_continuous_time, "tzone") %||% "Etc/GMT+7"
                )
                daily_history <- precipitation_daily[
                    precipitation_daily$datetime <= first_continuous_date,
                ]
                merged_series <- rbind(
                    daily_history[, c("datetime", "value", "trace_source")],
                    precipitation_continuous[, c(
                        "datetime",
                        "value",
                        "trace_source"
                    )]
                )
                merged_series <- merged_series[order(merged_series$datetime), ]
                return(finalize_series(merged_series))
            }

            if (nrow(precipitation_continuous) == 0) {
                precipitation_daily$trace_source <- "observed"
                return(finalize_series(precipitation_daily))
            }

            if (nrow(precipitation_daily) == 0) {
                precipitation_continuous$trace_source <- "observed"
                return(finalize_series(precipitation_continuous))
            }

            latest_continuous <- max(
                precipitation_continuous$datetime,
                na.rm = TRUE
            )
            latest_daily <- max(precipitation_daily$datetime, na.rm = TRUE)

            selected_series <- if (
                is.finite(latest_daily) &&
                    (!is.finite(latest_continuous) ||
                        latest_daily > latest_continuous)
            ) {
                precipitation_daily
            } else {
                precipitation_continuous
            }

            selected_series$trace_source <- "observed"
            return(finalize_series(selected_series))
        }

        continuous <- tryCatch(
            YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "SELECT mc.datetime, mc.value AS value",
                        "FROM measurements_continuous mc",
                        "JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                        "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "JOIN locations l ON l.location_id = ts.location_id",
                        "WHERE l.location_code = %s AND p.param_name = %s AND mc.value IS NOT NULL",
                        continuous_start_filter_sql,
                        paste0("  AND mc.datetime <= ", ref_ts_sql),
                        "ORDER BY mc.datetime"
                    ),
                    location_sql,
                    parameter_sql
                ),
                con = con
            ),
            error = function(e) data.frame()
        )

        daily_fallback <- tryCatch(
            YGwater::dbGetQueryDT(
                sprintf(
                    paste(
                        "SELECT mcd.date::timestamp AS datetime, mcd.value",
                        "FROM measurements_calculated_daily mcd",
                        "JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                        "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                        "JOIN locations l ON l.location_id = ts.location_id",
                        "WHERE l.location_code = %s AND p.param_name = %s AND mcd.value IS NOT NULL",
                        daily_fallback_start_filter_sql,
                        paste0("  AND mcd.date <= ", ref_date_sql),
                        "ORDER BY mcd.date"
                    ),
                    location_sql,
                    parameter_sql
                ),
                con = con
            ),
            error = function(e) data.frame()
        )

        continuous <- sanitize_loaded_series_values(continuous, parameter)
        daily_fallback <- sanitize_loaded_series_values(
            daily_fallback,
            parameter
        )
        continuous$trace_source <- "realtime_continuous"
        daily_fallback$trace_source <- "historical_daily"

        if (isTRUE(load_entire_record)) {
            if (nrow(continuous) == 0) {
                return(finalize_series(daily_fallback))
            }
            if (nrow(daily_fallback) == 0) {
                return(finalize_series(continuous))
            }
            first_continuous_time <- min(continuous$datetime, na.rm = TRUE)
            first_continuous_date <- as.POSIXct(
                format(first_continuous_time, "%Y-%m-%d"),
                tz = attr(first_continuous_time, "tzone") %||%
                    "Etc/GMT+7"
            )
            daily_history <- daily_fallback[
                daily_fallback$datetime <= first_continuous_date,
            ]
            merged_series <- rbind(
                daily_history[, c("datetime", "value", "trace_source")],
                continuous[, c("datetime", "value", "trace_source")]
            )
            merged_series <- merged_series[order(merged_series$datetime), ]
            return(finalize_series(merged_series))
        }

        if (nrow(continuous) == 0) {
            daily_fallback$trace_source <- "observed"
            return(finalize_series(daily_fallback))
        }

        if (nrow(daily_fallback) == 0) {
            continuous$trace_source <- "observed"
            return(finalize_series(continuous))
        }

        latest_continuous <- max(continuous$datetime, na.rm = TRUE)
        latest_daily <- max(daily_fallback$datetime, na.rm = TRUE)

        selected_series <- if (
            is.finite(latest_daily) &&
                (!is.finite(latest_continuous) ||
                    latest_daily > latest_continuous)
        ) {
            daily_fallback
        } else {
            continuous
        }

        selected_series$trace_source <- "observed"
        finalize_series(selected_series)
    }

    empty_historical_overlay_data <- function() {
        data.frame(
            location_code = character(),
            datetime = as.POSIXct(character(), tz = "Etc/GMT+7"),
            value = numeric(),
            overlay_year = integer(),
            trace_source = character(),
            trace_label = character(),
            stringsAsFactors = FALSE
        )
    }

    empty_historical_overlay_traces <- function() {
        list()
    }

    #' Build historical overlay traces for selected years
    #'
    #' @param location_code Character location code.
    #' @param parameter Character parameter label.
    #' @param years Integer years selected for overlays.
    #' @param con DBI database connection.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @return Named list of per-year data frames aligned to the target year.
    #' @keywords internal
    #' @noRd
    get_historical_overlay_timeseries <- function(
        location_code,
        parameter,
        years,
        con,
        reference_time = NULL,
        precip_accumulation = "1 week"
    ) {
        if (
            is.na(location_code) ||
                length(location_code) == 0 ||
                !nzchar(location_code)
        ) {
            return(empty_historical_overlay_traces())
        }
        plot_timezone <- "Etc/GMT+7"
        target_time <- if (is.null(reference_time)) {
            as.POSIXct(Sys.time(), tz = plot_timezone)
        } else {
            suppressWarnings(as.POSIXct(reference_time, tz = plot_timezone))
        }
        if (is.na(target_time)) {
            target_time <- as.POSIXct(Sys.time(), tz = plot_timezone)
        }
        target_year <- as.integer(format(target_time, "%Y", tz = plot_timezone))

        selected_years <- normalize_selected_historical_years(years)
        selected_years <- selected_years[selected_years < target_year]
        if (length(selected_years) == 0) {
            return(empty_historical_overlay_traces())
        }

        location_sql <- DBI::dbQuoteString(con, location_code)
        parameter_sql <- DBI::dbQuoteString(
            con,
            parameter_query_name(parameter)
        )

        shift_dates_to_target_year <- function(dat, overlay_year) {
            if (is.null(dat) || nrow(dat) == 0) {
                return(empty_historical_overlay_data())
            }
            dat <- interpret_loaded_times_as_local(
                dat,
                time_columns = c("datetime")
            )
            dat <- sanitize_loaded_series_values(dat, parameter)
            source_dates <- as.Date(dat$datetime, tz = plot_timezone)
            source_month <- as.integer(format(source_dates, "%m"))
            source_day <- as.integer(format(source_dates, "%d"))

            # Align overlays by calendar day in the target year to avoid leap-year
            # DOY drift that shifts post-February values and clips fills.
            target_date_str <- sprintf(
                "%04d-%02d-%02d",
                target_year,
                source_month,
                source_day
            )
            shifted_dates <- as.Date(target_date_str)
            shifted_dates[source_month == 2 & source_day == 29] <- as.Date(NA)
            shifted_datetimes <- as.POSIXct(shifted_dates, tz = plot_timezone)
            dat$datetime <- shifted_datetimes
            dat <- dat[stats::complete.cases(dat[, c("datetime", "value")]), ]
            if (nrow(dat) == 0) {
                return(empty_historical_overlay_data())
            }
            dat$location_code <- location_code
            dat$overlay_year <- as.integer(overlay_year)
            dat$trace_source <- "selected_historical_year"
            dat$trace_label <- sprintf("%d", overlay_year)
            dat[, c(
                "location_code",
                "datetime",
                "value",
                "overlay_year",
                "trace_source",
                "trace_label"
            )]
        }

        overlay_frames <- lapply(selected_years, function(overlay_year) {
            year_start_sql <- sprintf("MAKE_DATE(%d, 1, 1)", overlay_year)
            year_end_sql <- sprintf("MAKE_DATE(%d, 12, 31)", overlay_year)

            overlay_data <- if (
                parameter %in%
                    c("snow water eq (survey)", "snow depth (survey)")
            ) {
                tryCatch(
                    YGwater::dbGetQueryDT(
                        sprintf(
                            paste(
                                "SELECT s.target_datetime AS datetime,",
                                "  dr.result AS value",
                                "FROM samples s",
                                "JOIN discrete.results dr",
                                "  ON dr.sample_id = s.sample_id",
                                "JOIN parameters p",
                                "  ON p.parameter_id = dr.parameter_id",
                                "JOIN locations l",
                                "  ON l.location_id = s.location_id",
                                "WHERE l.location_code = %s",
                                "  AND p.param_name = %s",
                                "  AND dr.result IS NOT NULL",
                                "  AND s.target_datetime IS NOT NULL",
                                "  AND EXTRACT(YEAR FROM s.target_datetime) = %d",
                                "ORDER BY s.target_datetime"
                            ),
                            location_sql,
                            parameter_sql,
                            overlay_year
                        ),
                        con = con
                    ),
                    error = function(e) NULL
                )
            } else if (identical(parameter, "FDD")) {
                season_start_sql <- sprintf(
                    "MAKE_DATE(%d, 10, 1)",
                    overlay_year - 1L
                )
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "WITH daily_temp AS (",
                            "    SELECT mcd.date AS date, mcd.value AS mean_temp",
                            "    FROM measurements_calculated_daily mcd",
                            "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                            "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                            "    JOIN locations l ON l.location_id = ts.location_id",
                            "    WHERE l.location_code = %s AND p.param_name = 'temperature, air' AND mcd.value IS NOT NULL",
                            paste0(
                                "      AND mcd.date >= ",
                                season_start_sql
                            ),
                            paste0(
                                "      AND mcd.date <= ",
                                year_end_sql
                            ),
                            "),",
                            "daily_fdd AS (",
                            "    SELECT dt.date, GREATEST(-dt.mean_temp, 0) AS fdd_day,",
                            "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 10 THEN EXTRACT(YEAR FROM dt.date)::int ELSE EXTRACT(YEAR FROM dt.date)::int - 1 END AS season_start_year",
                            "    FROM daily_temp dt",
                            "),",
                            "seasonal_fdd AS (",
                            "    SELECT df.date::timestamp AS datetime,",
                            "        1 + SUM(df.fdd_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                            "          - FIRST_VALUE(df.fdd_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                            "    FROM daily_fdd df",
                            ")",
                            "SELECT datetime, value FROM seasonal_fdd",
                            paste0("WHERE datetime::date >= ", year_start_sql),
                            paste0("  AND datetime::date <= ", year_end_sql),
                            "ORDER BY datetime"
                        ),
                        location_sql
                    ),
                    con = con
                )
            } else if (identical(parameter, "DDT")) {
                season_start_sql <- sprintf(
                    "MAKE_DATE(%d, 4, 1)",
                    overlay_year - 1L
                )
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "WITH daily_temp AS (",
                            "    SELECT mcd.date AS date, mcd.value AS mean_temp",
                            "    FROM measurements_calculated_daily mcd",
                            "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                            "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                            "    JOIN locations l ON l.location_id = ts.location_id",
                            "    WHERE l.location_code = %s AND p.param_name = 'temperature, air' AND mcd.value IS NOT NULL",
                            paste0(
                                "      AND mcd.date >= ",
                                season_start_sql
                            ),
                            paste0(
                                "      AND mcd.date <= ",
                                year_end_sql
                            ),
                            "),",
                            "daily_ddt AS (",
                            "    SELECT dt.date, GREATEST(dt.mean_temp, 0) AS ddt_day,",
                            "        CASE WHEN EXTRACT(MONTH FROM dt.date) >= 4 THEN EXTRACT(YEAR FROM dt.date)::int ELSE EXTRACT(YEAR FROM dt.date)::int - 1 END AS season_start_year",
                            "    FROM daily_temp dt",
                            "),",
                            "seasonal_ddt AS (",
                            "    SELECT df.date::timestamp AS datetime,",
                            "        1 + SUM(df.ddt_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)",
                            "          - FIRST_VALUE(df.ddt_day) OVER (PARTITION BY df.season_start_year ORDER BY df.date ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS value",
                            "    FROM daily_ddt df",
                            ")",
                            "SELECT datetime, value FROM seasonal_ddt",
                            paste0("WHERE datetime::date >= ", year_start_sql),
                            paste0("  AND datetime::date <= ", year_end_sql),
                            "ORDER BY datetime"
                        ),
                        location_sql
                    ),
                    con = con
                )
            } else if (identical(parameter, "precipitation (1wk)")) {
                accumulation_hours <- precip_accumulation_hours(
                    precip_accumulation
                )
                if ((accumulation_hours %% 24L) != 0L) {
                    return(empty_historical_overlay_data())
                }
                lookback_days <- max((accumulation_hours %/% 24L) - 1L, 0L)
                lookback_start_sql <- sprintf(
                    "MAKE_DATE(%d, 1, 1) - INTERVAL '%d days'",
                    overlay_year,
                    lookback_days
                )
                precip_sql_q <- DBI::dbQuoteString(con, "precipitation, total")
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "WITH daily_values AS (",
                            "    SELECT mcd.date, mcd.value",
                            "    FROM measurements_calculated_daily mcd",
                            "    JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                            "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                            "    JOIN locations l ON l.location_id = ts.location_id",
                            "    WHERE l.location_code = %s AND p.param_name = %s AND mcd.value IS NOT NULL",
                            paste0(
                                "      AND mcd.date >= ",
                                lookback_start_sql
                            ),
                            paste0("      AND mcd.date <= ", year_end_sql),
                            "),",
                            "rolling_week AS (",
                            "    SELECT date::timestamp AS datetime,",
                            "        SUM(value) OVER (ORDER BY date ROWS BETWEEN %d PRECEDING AND CURRENT ROW) AS value",
                            "    FROM daily_values",
                            ")",
                            "SELECT datetime, value FROM rolling_week",
                            paste0("WHERE datetime::date >= ", year_start_sql),
                            paste0("  AND datetime::date <= ", year_end_sql),
                            "ORDER BY datetime"
                        ),
                        lookback_days,
                        location_sql,
                        precip_sql_q
                    ),
                    con = con
                )
            } else {
                q_param_sql <- parameter_sql
                YGwater::dbGetQueryDT(
                    sprintf(
                        paste(
                            "SELECT mcd.date::timestamp AS datetime, mcd.value AS value",
                            "FROM measurements_calculated_daily mcd",
                            "JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                            "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                            "JOIN locations l ON l.location_id = ts.location_id",
                            "WHERE l.location_code = %s AND p.param_name = %s AND mcd.value IS NOT NULL",
                            paste0("  AND mcd.date >= ", year_start_sql),
                            paste0("  AND mcd.date <= ", year_end_sql),
                            "ORDER BY mcd.date"
                        ),
                        location_sql,
                        q_param_sql
                    ),
                    con = con
                )
            }

            shift_dates_to_target_year(overlay_data, overlay_year)
        })

        overlay_frames <- overlay_frames[
            vapply(overlay_frames, nrow, integer(1)) > 0
        ]
        if (length(overlay_frames) == 0) {
            return(empty_historical_overlay_traces())
        }
        names(overlay_frames) <- vapply(
            overlay_frames,
            function(dat) as.character(dat$overlay_year[[1]]),
            character(1)
        )
        lapply(overlay_frames, function(dat) {
            dat[order(dat$datetime), , drop = FALSE]
        })
    }

    #' Build a minimal observed-timeseries Plotly widget
    #'
    #' @param location_code Character location code.
    #' @param parameter Character parameter label.
    #' @param continuous_data Data frame of observed points.
    #' @param title_prefix Optional plot title text.
    #' @return Plotly widget.
    #' @keywords internal
    #' @noRd
    simple_continuous_plotly_widget <- function(
        location_code,
        parameter,
        continuous_data,
        title_prefix = NULL,
        precip_accumulation = "1 week"
    ) {
        if (is.null(continuous_data) || nrow(continuous_data) == 0) {
            return(empty_plotly_widget(
                title = title_prefix,
                annotations = list(list(
                    text = sprintf(
                        tr("flood_no_data", language$language),
                        location_code
                    ),
                    x = 0.5,
                    y = 0.5,
                    xref = "paper",
                    yref = "paper",
                    showarrow = FALSE
                ))
            ))
        }
        series <- continuous_data
        if ("location_code" %in% names(series)) {
            series <- series[
                series$location_code == location_code,
                ,
                drop = FALSE
            ]
        }
        if (
            nrow(series) == 0 || !all(c("datetime", "value") %in% names(series))
        ) {
            return(empty_plotly_widget(
                title = title_prefix,
                annotations = list(list(
                    text = sprintf(
                        tr("flood_no_plottable_data", language$language),
                        location_code
                    ),
                    x = 0.5,
                    y = 0.5,
                    xref = "paper",
                    yref = "paper",
                    showarrow = FALSE
                ))
            ))
        }
        plot_timezone <- attr(series$datetime, "tzone") %||%
            "Etc/GMT+7"
        series$datetime <- suppressWarnings(as.POSIXct(
            series$datetime,
            tz = plot_timezone
        ))
        series$value <- suppressWarnings(as.numeric(series$value))
        series <- series[
            stats::complete.cases(series[, c("datetime", "value")]),
            ,
            drop = FALSE
        ]
        series <- series[order(series$datetime), , drop = FALSE]
        if (nrow(series) == 0) {
            return(empty_plotly_widget(title = title_prefix))
        }
        title_text <- if (!is.null(title_prefix) && nzchar(title_prefix)) {
            title_prefix
        } else {
            sprintf(
                "%s [%s]",
                location_code,
                parameter_display_label(parameter)
            )
        }
        plotly::plot_ly(
            data = series,
            x = ~datetime,
            y = ~value,
            type = "scatter",
            mode = "lines",
            name = tr("flood_observed", language$language),
            line = list(color = "#000000", width = 1.5),
            hovertemplate = paste0(
                tr("flood_observed_hover", language$language),
                "<extra></extra>"
            )
        ) %>%
            plotly::layout(
                title = title_text,
                xaxis = list(title = tr("date", language$language)),
                yaxis = list(
                    title = parameter_axis_title(
                        parameter,
                        precip_accumulation = precip_accumulation
                    )
                ),
                hovermode = "x unified",
                showlegend = FALSE
            )
    }

    #' Build a continuous plot with percentile ribbons and return periods
    #'
    #' @param location_code Character location code.
    #' @param continuous_data Optional observed data frame.
    #' @param percentiles Optional daily percentile table.
    #' @param return_periods Optional return-period table.
    #' @param parameter Character parameter label.
    #' @param return_period_values Numeric vector of RP intervals.
    #' @param start_date Optional x-axis start date.
    #' @param end_date Optional x-axis end date.
    #' @param reference_time Optional POSIXct-like reference time.
    #' @param load_entire_record Logical; include full observed record.
    #' @param con Optional DBI connection for lazy data retrieval.
    #' @param historical_start_year Integer climatology start year.
    #' @return Plotly widget.
    #' @keywords internal
    #' @noRd
    plot_continuous_with_percentiles_and_return_periods <- function(
        location_code,
        continuous_data = NULL,
        percentiles = NULL,
        return_periods = NULL,
        parameter = "water flow",
        return_period_values = c(2, 5, 10, 25, 50, 100),
        start_date = NULL,
        end_date = NULL,
        reference_time = NULL,
        load_entire_record = FALSE,
        con = NULL,
        historical_start_year = 1990,
        historical_end_year = 2020,
        precip_accumulation = "1 week"
    ) {
        include_return_periods <- parameter %in% c("water flow", "water level")
        include_percentiles <- parameter %in%
            c(
                "water flow",
                "water level",
                "precipitation (1wk)",
                "temperature, air",
                "FDD",
                "DDT",
                "snow water equivalent",
                "snow depth",
                "snow water eq (pillow)",
                "snow depth (pillow)"
            )
        if (!is.na(historical_start_year[[1]])) {
            historical_start_year <- normalize_historical_start_year(
                historical_start_year
            )
        }

        safe_as_posix <- function(x, tz) {
            tryCatch(
                suppressWarnings(as.POSIXct(x, tz = tz)),
                error = function(e) {
                    as.POSIXct(NA, tz = tz)
                }
            )
        }

        plot_timezone <- "Etc/GMT+7"
        now_ts <- if (is.null(reference_time)) {
            Sys.time()
        } else {
            safe_as_posix(reference_time, plot_timezone)
        }
        if (is.na(now_ts)) {
            now_ts <- Sys.time()
        }

        default_view_start <- now_ts - as.difftime(7, units = "days")
        default_view_end <- now_ts + as.difftime(28, units = "days")

        view_start <- if (!is.null(start_date)) {
            safe_as_posix(start_date, plot_timezone)
        } else {
            default_view_start
        }
        view_end <- if (!is.null(end_date)) {
            safe_as_posix(end_date, plot_timezone)
        } else {
            default_view_end
        }
        if (is.na(view_start)) {
            view_start <- default_view_start
        }
        if (is.na(view_end)) {
            view_end <- default_view_end
        }

        if (is.null(continuous_data) && !is.null(con)) {
            continuous_data <- get_station_timeseries(
                location_code = location_code,
                parameter = parameter,
                reference_time = now_ts,
                load_entire_record = load_entire_record,
                con = con,
                historical_start_year = historical_start_year,
                precip_accumulation = precip_accumulation
            )
        }
        if (!"location_code" %in% names(continuous_data)) {
            continuous_data$location_code <- location_code
        }

        series <- continuous_data[
            continuous_data$location_code == location_code,
        ]
        if (nrow(series) == 0) {
            return(empty_plotly_widget(
                title = sprintf(
                    tr("flood_plot_no_data", language$language),
                    location_code,
                    parameter_display_label(parameter)
                )
            ))
        }

        tz_attr <- attr(series$datetime, "tzone")
        if (
            length(tz_attr) == 0 || is.na(tz_attr[[1]]) || !nzchar(tz_attr[[1]])
        ) {
            plot_timezone <- "Etc/GMT+7"
        } else {
            plot_timezone <- tz_attr[[1]]
        }

        coerce_tz <- function(x) {
            x <- safe_as_posix(x, tz = plot_timezone)
            attr(x, "tzone") <- plot_timezone
            x
        }
        series$datetime <- coerce_tz(series$datetime)
        series <- series[order(series$datetime), , drop = FALSE]
        now_ts <- coerce_tz(now_ts)
        view_start <- coerce_tz(view_start)
        view_end <- coerce_tz(view_end)

        latest_obs <- max(series$datetime, na.rm = TRUE)
        fixed_view_end <- now_ts + as.difftime(28, units = "days")
        if (is.finite(latest_obs)) {
            view_start <- min(view_start, latest_obs, now_ts)
            view_end <- fixed_view_end
        } else {
            view_start <- min(view_start, now_ts)
            view_end <- fixed_view_end
        }

        pct <- data.frame()
        envelope_xlim <- NULL
        if (include_percentiles) {
            if (is.null(percentiles) && !is.null(con)) {
                percentiles <- get_daily_percentiles(
                    location_codes = c(location_code),
                    parameter = parameter,
                    con = con,
                    historical_start_year = historical_start_year,
                    historical_end_year = historical_end_year,
                    precip_accumulation = precip_accumulation
                )
            }
            if (!is.null(percentiles) && nrow(percentiles) > 0) {
                pct <- percentiles[percentiles$location_code == location_code, ]
            }
        }

        p <- plotly::plot_ly()

        if (include_percentiles && nrow(pct) > 0) {
            ref_year <- suppressWarnings(as.integer(format(
                now_ts,
                "%Y",
                tz = plot_timezone
            )))
            if (is.na(ref_year)) {
                ref_year <- as.integer(format(
                    Sys.time(),
                    "%Y",
                    tz = plot_timezone
                ))
            }
            # Show percentile envelope for a fixed 3-year cycle:
            # one year before to one year after the reference year.
            pct_cycle_start <- as.Date(sprintf("%d-01-01", ref_year - 1L))
            pct_cycle_end <- as.Date(sprintf("%d-12-31", ref_year + 1L))
            pct_dates <- seq(pct_cycle_start, pct_cycle_end, by = "day")
            pct_years <- as.integer(format(pct_dates, "%Y"))
            pct_months <- as.integer(format(pct_dates, "%m"))
            pct_days <- as.integer(format(pct_dates, "%d"))
            pct_doys <- as.integer(format(pct_dates, "%j"))
            pct_is_leap <- (pct_years %% 4 == 0 & pct_years %% 100 != 0) |
                (pct_years %% 400 == 0)

            pct_plot <- data.frame(
                location_code = location_code,
                datetime = as.POSIXct(pct_dates, tz = plot_timezone),
                doy = ifelse(
                    pct_months > 2 & pct_is_leap,
                    pct_doys - 1L,
                    pct_doys
                ),
                stringsAsFactors = FALSE
            )
            pct_plot$is_feb29 <- pct_months == 2 & pct_days == 29

            pct_lookup <- pct[, c(
                "location_code",
                "doy",
                "p0",
                "p10",
                "p25",
                "p50",
                "p75",
                "p90",
                "p100"
            )]
            pct_key <- paste(pct_lookup$location_code, pct_lookup$doy)
            plot_key <- paste(pct_plot$location_code, pct_plot$doy)
            match_idx <- match(plot_key, pct_key)
            for (col in c("p0", "p10", "p25", "p50", "p75", "p90", "p100")) {
                pct_plot[[col]] <- pct_lookup[[col]][match_idx]
            }

            # Percentile queries intentionally exclude Feb 29; synthesize leap-day
            # values by linear interpolation between Feb 28 (DOY 59) and Mar 1 (DOY 60).
            feb29_rows <- which(pct_plot$is_feb29)
            if (length(feb29_rows) > 0) {
                feb28_key <- paste(location_code, 59L)
                mar01_key <- paste(location_code, 60L)
                feb28_idx <- match(feb28_key, pct_key)
                mar01_idx <- match(mar01_key, pct_key)

                for (col in c(
                    "p0",
                    "p10",
                    "p25",
                    "p50",
                    "p75",
                    "p90",
                    "p100"
                )) {
                    v0 <- pct_lookup[[col]][feb28_idx]
                    v1 <- pct_lookup[[col]][mar01_idx]
                    if (is.finite(v0) && is.finite(v1)) {
                        pct_plot[feb29_rows, col] <- (v0 + v1) / 2
                    }
                }
            }
            pct_plot <- pct_plot[order(pct_plot$datetime), ]

            # Prevent ribbon self-clipping caused by NA gaps in percentile bands.
            pct_plot <- pct_plot[
                stats::complete.cases(pct_plot[, c(
                    "datetime",
                    "p0",
                    "p10",
                    "p25",
                    "p50",
                    "p75",
                    "p90",
                    "p100"
                )]),
            ]
            pct_plot$is_feb29 <- NULL

            if (nrow(pct_plot) > 0) {
                envelope_xlim <- range(pct_plot$datetime, na.rm = TRUE)
                if (any(!is.finite(envelope_xlim))) {
                    envelope_xlim <- NULL
                }

                p <- p %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p0,
                        ymax = ~p10,
                        name = "P0-P10",
                        legendrank = 80,
                        hovertemplate = "P0-P10<extra></extra>",
                        fillcolor = "rgba(127, 29, 29, 0.3)",
                        line = list(color = "transparent")
                    ) %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p10,
                        ymax = ~p25,
                        name = "P10-P25",
                        legendrank = 70,
                        hovertemplate = "P10-P25<extra></extra>",
                        fillcolor = "rgba(180, 83, 9, 0.3)",
                        line = list(color = "transparent")
                    ) %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p25,
                        ymax = ~p50,
                        name = "P25-P50",
                        legendrank = 60,
                        hovertemplate = "P25-P50<extra></extra>",
                        fillcolor = "rgba(245, 158, 11, 0.3)",
                        line = list(color = "transparent")
                    ) %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p50,
                        ymax = ~p75,
                        name = "P50-P75",
                        legendrank = 50,
                        hovertemplate = "P50-P75<extra></extra>",
                        fillcolor = "rgba(163, 230, 53, 0.3)",
                        line = list(color = "transparent")
                    ) %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p75,
                        ymax = ~p90,
                        name = "P75-P90",
                        legendrank = 40,
                        hovertemplate = "P75-P90<extra></extra>",
                        fillcolor = "rgba(34, 197, 94, 0.3)",
                        line = list(color = "transparent")
                    ) %>%
                    plotly::add_ribbons(
                        data = pct_plot,
                        x = ~datetime,
                        ymin = ~p90,
                        ymax = ~p100,
                        name = "P90-P100",
                        legendrank = 30,
                        hovertemplate = "P90-P100<extra></extra>",
                        fillcolor = "rgba(15, 118, 110, 0.3)",
                        line = list(color = "transparent")
                    )
            }
        }

        observed_name <- if (identical(parameter, "precipitation (1wk)")) {
            sprintf(
                tr("flood_observed_accumulation", language$language),
                precip_accumulation_display(precip_accumulation)
            )
        } else {
            tr("flood_observed", language$language)
        }

        if (!"trace_source" %in% names(series)) {
            series$trace_source <- "observed"
        }

        if (isTRUE(load_entire_record)) {
            hist_series <- series[series$trace_source == "historical_daily", ]
            rt_series <- series[series$trace_source == "realtime_continuous", ]
            if (nrow(hist_series) > 0) {
                p <- p %>%
                    plotly::add_lines(
                        data = hist_series,
                        x = ~datetime,
                        y = ~value,
                        name = tr("flood_daily_observed", language$language),
                        legendrank = 20,
                        hovertemplate = paste0(
                            tr("flood_daily_observed", language$language),
                            ": %{y:.3f}<extra></extra>"
                        ),
                        line = list(color = "#4b5563", width = 1)
                    )
            }
            if (nrow(rt_series) > 0) {
                p <- p %>%
                    plotly::add_lines(
                        data = rt_series,
                        x = ~datetime,
                        y = ~value,
                        name = observed_name,
                        legendrank = 10,
                        hovertemplate = paste0(
                            observed_name,
                            ": %{y:.3f}<extra></extra>"
                        ),
                        line = list(color = "#000000", width = 2)
                    )
            }
            if (nrow(hist_series) == 0 && nrow(rt_series) == 0) {
                p <- p %>%
                    plotly::add_lines(
                        data = series,
                        x = ~datetime,
                        y = ~value,
                        name = observed_name,
                        legendrank = 10,
                        hovertemplate = paste0(
                            observed_name,
                            ": %{y:.3f}<extra></extra>"
                        ),
                        line = list(color = "#000000", width = 2)
                    )
            }
        } else {
            p <- p %>%
                plotly::add_lines(
                    data = series,
                    x = ~datetime,
                    y = ~value,
                    name = observed_name,
                    legendrank = 10,
                    hovertemplate = paste0(
                        observed_name,
                        ": %{y:.3f}<extra></extra>"
                    ),
                    line = list(color = "#000000", width = 1)
                )
        }

        rp_shapes <- list()
        rp_annotations <- list()
        if (include_return_periods) {
            if (is.null(return_periods) && !is.null(con)) {
                return_periods <- tryCatch(
                    get_return_period_discharge(
                        location_codes = c(location_code),
                        parameter = parameter,
                        con = con
                    ),
                    error = function(e) data.frame()
                )
            }
            if (!is.null(return_periods) && nrow(return_periods) > 0) {
                rp <- return_periods[
                    return_periods$location_code == location_code,
                ]
                if (nrow(rp) > 0) {
                    rp_cols <- grep("^rp_", names(rp), value = TRUE)
                    if (length(rp_cols) > 0) {
                        rp_x0 <- if (!is.null(envelope_xlim)) {
                            envelope_xlim[[1]]
                        } else {
                            min(series$datetime, na.rm = TRUE)
                        }
                        rp_x1 <- if (!is.null(envelope_xlim)) {
                            envelope_xlim[[2]]
                        } else {
                            max(series$datetime, na.rm = TRUE)
                        }
                        rp_label_x <- 0.995 - c(0, 0.03, 0.06, 0.09)
                        for (i in seq_along(rp_cols)) {
                            rp_years <- sub("^rp_", "", rp_cols[i])
                            rp_val <- rp[[rp_cols[i]]][1]
                            rp_shapes[[i]] <- list(
                                type = "line",
                                x0 = rp_x0,
                                x1 = rp_x1,
                                y0 = rp_val,
                                y1 = rp_val,
                                line = list(color = "#dc2626", width = 1)
                            )
                            rp_annotations[[i]] <- list(
                                x = rp_label_x[
                                    ((i - 1) %% length(rp_label_x)) + 1
                                ],
                                y = rp_val,
                                xref = "paper",
                                yref = "y",
                                text = sprintf("RP %s", rp_years),
                                showarrow = FALSE,
                                xanchor = "right",
                                bgcolor = "rgba(255,255,255,0.85)",
                                bordercolor = "rgba(220,38,38,0.35)",
                                borderwidth = 1
                            )
                        }
                    }
                }
            }
        }

        now_line <- list(
            type = "line",
            x0 = now_ts,
            x1 = now_ts,
            xref = "x",
            y0 = 0,
            y1 = 1,
            yref = "paper",
            line = list(color = "#9ca3af", dash = "dash")
        )

        p %>%
            plotly::layout(
                xaxis = list(
                    title = tr("date", language$language),
                    range = c(
                        format(
                            view_start,
                            "%Y-%m-%d %H:%M:%S",
                            tz = plot_timezone
                        ),
                        format(
                            view_end,
                            "%Y-%m-%d %H:%M:%S",
                            tz = plot_timezone
                        )
                    ),
                    hoverformat = "%Y-%m-%d"
                ),
                yaxis = list(
                    title = parameter_axis_title(
                        parameter,
                        precip_accumulation = precip_accumulation
                    )
                ),
                hovermode = "x unified",
                showlegend = FALSE,
                shapes = c(list(now_line), rp_shapes),
                annotations = rp_annotations,
                legend = list(orientation = "v", x = 0.01, y = 0.99),
                margin = list(r = 80, t = 60)
            )
    }

    #' Build the primary station plot for dashboard display
    #'
    #' @param location_code Character location code.
    #' @param parameter Character parameter label.
    #' @param reference_time POSIXct-like reference time.
    #' @param con DBI database connection.
    #' @param snow_survey_parameters Character vector of survey parameters.
    #' @param load_entire_record Logical; include full observed record.
    #' @param continuous_data Optional preloaded observed data.
    #' @param percentiles Optional preloaded percentile table.
    #' @param return_periods Optional preloaded return-period table.
    #' @return Plotly widget.
    #' @keywords internal
    #' @noRd
    build_station_plot <- function(
        location_code,
        parameter,
        reference_time,
        con,
        snow_survey_parameters,
        load_entire_record = FALSE,
        continuous_data = NULL,
        percentiles = NULL,
        return_periods = NULL,
        precip_accumulation = "1 week"
    ) {
        tryCatch(
            suppressWarnings({
                if (is.null(continuous_data)) {
                    continuous_data <- get_station_timeseries(
                        location_code = location_code,
                        parameter = parameter,
                        reference_time = reference_time,
                        load_entire_record = load_entire_record,
                        con = con,
                        historical_start_year = 1990L,
                        precip_accumulation = precip_accumulation
                    )
                }
                if (is.null(continuous_data) || nrow(continuous_data) == 0) {
                    return(simple_continuous_plotly_widget(
                        location_code = location_code,
                        parameter = parameter,
                        continuous_data = continuous_data,
                        title_prefix = sprintf(
                            "%s [%s]",
                            location_code,
                            parameter_display_label(
                                parameter,
                                precip_accumulation = precip_accumulation
                            )
                        ),
                        precip_accumulation = precip_accumulation
                    ))
                }
                if (!"location_code" %in% names(continuous_data)) {
                    continuous_data$location_code <- location_code
                }
                tryCatch(
                    plot_continuous_with_percentiles_and_return_periods(
                        location_code = location_code,
                        continuous_data = continuous_data,
                        percentiles = percentiles,
                        return_periods = return_periods,
                        parameter = parameter,
                        reference_time = as.character(reference_time),
                        load_entire_record = load_entire_record,
                        con = con,
                        historical_start_year = 1990L,
                        historical_end_year = 2020L,
                        precip_accumulation = precip_accumulation
                    ),
                    error = function(e) {
                        simple_continuous_plotly_widget(
                            location_code = location_code,
                            parameter = parameter,
                            continuous_data = continuous_data,
                            title_prefix = sprintf(
                                "%s [%s]",
                                location_code,
                                parameter_display_label(
                                    parameter,
                                    precip_accumulation = precip_accumulation
                                )
                            ),
                            precip_accumulation = precip_accumulation
                        )
                    }
                )
            }),
            error = function(e) {
                simple_continuous_plotly_widget(
                    location_code = location_code,
                    parameter = parameter,
                    continuous_data = NULL,
                    title_prefix = sprintf(
                        "%s [%s]",
                        location_code,
                        parameter_display_label(
                            parameter,
                            precip_accumulation = precip_accumulation
                        )
                    ),
                    precip_accumulation = precip_accumulation
                )
            }
        )
    }

    # End plot helpers -----------------------------------------------------------

    shiny::moduleServer(id, function(input, output, session) {
        shiny::req(language$language)

        connection_version <- session$userData$AquaCache_version
        shiny::req(connection_version, session$userData$AquaCache)

        # Resolve the current session connection wherever existing dashboard
        # helpers read `con`; the version signal invalidates queries that used
        # the previous connection after login/logout.
        makeActiveBinding(
            "con",
            function(value) {
                if (!missing(value)) {
                    stop(
                        "The flood dashboard connection is managed by the app session.",
                        call. = FALSE
                    )
                }

                # Reactive reads subscribe to connection changes. Callers
                # outside a reactive context still need a plain current value.
                tryCatch(
                    connection_version(),
                    error = function(e) shiny::isolate(connection_version())
                )
                session$userData$AquaCache
            },
            environment()
        )
        shiny::req(con)

        has_valid_connection <- function() {
            !is.null(con) &&
                isTRUE(tryCatch(
                    DBI::dbIsValid(con),
                    error = function(e) FALSE
                ))
        }

        # Toggle dashboard panel layout between compact (2-column) and
        # single-column (full-width cards).
        shiny::observe({
            selected_mode <- input$view_mode
            if (is.null(selected_mode) || !nzchar(selected_mode)) {
                selected_mode <- "compact"
            }
            selected_mode <- if (selected_mode %in% c("single-column")) {
                "single-column"
            } else {
                "compact"
            }
            session$sendCustomMessage(
                type = session$ns("set-dashboard-mode"),
                message = selected_mode
            )
        })

        fva <- read_fva_json()
        communities <- names(fva)
        community_selection <- shiny::reactiveVal(NULL)
        shiny::observeEvent(input$community, {
            shiny::req(input$community %in% communities)
            community_selection(input$community)
        })

        # Input updates sent before the lazy renderUI binds are discarded by
        # Shiny. The browser reports ui_ready on every render, including a
        # language change; onFlushed() alone cannot establish that ordering.
        shiny::observeEvent(
            input$ui_ready,
            {
                shiny::req(length(communities) > 0)
                current <- input$community
                selected <- if (!is.null(current) && current %in% communities) {
                    current
                } else if (isTRUE(community_selection() %in% communities)) {
                    community_selection()
                } else {
                    communities[[1]]
                }
                shiny::updateSelectInput(
                    session,
                    inputId = "community",
                    choices = communities,
                    selected = selected
                )
            },
            ignoreInit = FALSE
        )

        community_locations <- shiny::reactive({
            shiny::req(input$community)
            if (!has_valid_connection()) {
                return(data.frame())
            }

            community_data <- fva[[input$community]]
            dat <- tryCatch(
                location_lookup_for_community(community_data, con),
                error = function(e) data.frame()
            )
            encoded <- get_encoded_gauge_metadata(community_data)

            if (is.null(dat) || nrow(dat) == 0) {
                return(dat)
            }

            if (!is.null(encoded) && nrow(encoded) > 0) {
                dat$encoding <- encoded$encoding[
                    match(dat$location_code, encoded$location_code)
                ]
                dat$gauge_name <- encoded$gauge_name[
                    match(dat$location_code, encoded$location_code)
                ]
            } else {
                dat$encoding <- NA_real_
                dat$gauge_name <- NA_character_
            }

            dat <- dat[
                !is.na(dat$longitude) & !is.na(dat$latitude),
                ,
                drop = FALSE
            ]
            dat
        })

        snow_survey_parameters <- c(
            "snow water eq (survey)",
            "snow depth (survey)"
        )
        none_select_value <- "__none__"
        precipitation_parameters <- c(
            "precipitation (1wk)"
        )
        report_parameters <- c(
            "water level",
            "water flow",
            "precipitation (1wk)",
            "temperature, air",
            "FDD",
            "DDT",
            "snow water eq (pillow)",
            "snow depth (pillow)",
            "snow water eq (survey)",
            "snow depth (survey)"
        )

        summary_data <- shiny::reactive({
            if (!has_valid_connection()) {
                return(data.frame())
            }

            dat <- community_locations()
            if (is.null(dat) || nrow(dat) == 0) {
                return(data.frame())
            }

            selected_parameter <- input$parameter
            if (is.null(selected_parameter) || !nzchar(selected_parameter)) {
                selected_parameter <- "water level"
            }

            reference_time <- if (
                !is.null(input$time0) && nzchar(input$time0)
            ) {
                suppressWarnings(as.POSIXct(
                    input$time0,
                    format = "%Y-%m-%dT%H:%M"
                ))
            } else {
                NULL
            }

            location_codes <- unique(stats::na.omit(as.character(
                dat$location_code
            )))

            if (selected_parameter %in% precipitation_parameters) {
                summary_metrics <- get_precipitation_timeseries_summary(
                    location_codes = location_codes,
                    con = con,
                    reference_time = reference_time
                )
                if (is.null(summary_metrics) || nrow(summary_metrics) == 0) {
                    return(data.frame())
                }
                idx <- match(dat$location_code, summary_metrics$location_code)
                dat$current_value <- summary_metrics$precipitation_1w_accumulation[
                    idx
                ]
                dat$precip_1w <- summary_metrics$precipitation_1w_accumulation[
                    idx
                ]
                dat$precip_1m <- summary_metrics$precipitation_1m_accumulation[
                    idx
                ]
                dat$precip_6m <- summary_metrics$precipitation_6m_accumulation[
                    idx
                ]
                dat$latest_time <- summary_metrics$latest_time[idx]
                dat$last_data_age_hours <- summary_metrics$last_data_age_hours[
                    idx
                ]
                dat <- dat[!is.na(dat$latest_time), , drop = FALSE]
                dat$summary_type <- "precipitation"
                return(dat)
            }

            if (selected_parameter %in% snow_survey_parameters) {
                summary_metrics <- get_snow_survey_summary(
                    location_codes = location_codes,
                    parameter = selected_parameter,
                    con = con,
                    reference_time = reference_time
                )
                if (is.null(summary_metrics) || nrow(summary_metrics) == 0) {
                    return(data.frame())
                }
                idx <- match(dat$location_code, summary_metrics$location_code)
                dat$current_value <- summary_metrics$current_value[idx]
                dat$march_1_value <- summary_metrics$march_1_value[idx]
                dat$april_1_value <- summary_metrics$april_1_value[idx]
                dat$may_1_value <- summary_metrics$may_1_value[idx]
                dat$latest_time <- summary_metrics$latest_time[idx]
                dat$last_data_age_hours <- summary_metrics$last_data_age_hours[
                    idx
                ]
                dat <- dat[!is.na(dat$current_value), , drop = FALSE]
                dat$summary_type <- "snow_survey"
                return(dat)
            }

            summary_metrics <- if (identical(selected_parameter, "FDD")) {
                get_fdd_summary(
                    location_codes = location_codes,
                    con = con,
                    reference_time = reference_time
                )
            } else if (identical(selected_parameter, "DDT")) {
                get_ddt_summary(
                    location_codes = location_codes,
                    con = con,
                    reference_time = reference_time
                )
            } else {
                get_latest_parameter_summary(
                    location_codes = location_codes,
                    parameter = selected_parameter,
                    con = con,
                    reference_time = reference_time
                )
            }

            if (is.null(summary_metrics) || nrow(summary_metrics) == 0) {
                return(data.frame())
            }

            idx <- match(dat$location_code, summary_metrics$location_code)
            dat$current_value <- summary_metrics$current_value[idx]
            dat$change_24h <- summary_metrics$change_24h[idx]
            dat$change_48h <- summary_metrics$change_48h[idx]
            dat$change_1w <- summary_metrics$change_1w[idx]
            dat$latest_time <- summary_metrics$latest_time[idx]
            dat$last_data_age_hours <- summary_metrics$last_data_age_hours[idx]

            dat <- dat[
                !is.na(dat$current_value) | !is.na(dat$latest_time),
                ,
                drop = FALSE
            ]
            dat$summary_type <- "standard"
            dat
        })

        safe_summary_data <- shiny::reactive({
            tryCatch(
                summary_data(),
                error = function(e) data.frame()
            )
        })

        filtered_summary_data <- shiny::reactive({
            dat <- safe_summary_data()
            if (is.null(dat) || nrow(dat) == 0) {
                return(dat)
            }

            if (isTRUE(input$filter_upstream_gauges)) {
                upstream_mask <- !is.na(dat$encoding) &
                    suppressWarnings(as.integer(dat$encoding)) == 2L
                dat <- dat[!upstream_mask, , drop = FALSE]
            }

            dat
        })

        available_primary_stations <- shiny::reactive({
            dat <- community_locations()
            if (is.null(dat) || nrow(dat) == 0) {
                return(data.frame())
            }

            selected_parameter <- input$parameter
            if (is.null(selected_parameter) || !nzchar(selected_parameter)) {
                selected_parameter <- "water level"
            }

            # Snow survey data lives in the discrete samples tables, not in
            # timeseries. Use summary_data() which already queries that path.
            if (selected_parameter %in% snow_survey_parameters) {
                sd <- safe_summary_data()
                if (is.null(sd) || nrow(sd) == 0) {
                    return(data.frame())
                }
                return(dat[
                    dat$location_id %in% sd$location_id,
                    ,
                    drop = FALSE
                ])
            }

            eligible_ids <- tryCatch(
                get_location_ids_with_parameter(
                    location_ids = dat$location_id,
                    parameter = selected_parameter,
                    con = con
                ),
                error = function(e) integer(0)
            )

            dat[
                dat$location_id %in% eligible_ids,
                ,
                drop = FALSE
            ]
        })

        # Keep the primary station choices synchronized with the selected
        # parameter without repeatedly re-sending an identical Selectize update.
        # Repeated updateSelectizeInput() calls can cause visible flashing and can
        # amplify feedback loops with the summary table and map selections.
        last_station_choice_signature <- shiny::reactiveVal(NULL)

        shiny::observe({
            dat <- available_primary_stations()
            current_station <- shiny::isolate(input$station %||% "")

            if (is.null(dat) || nrow(dat) == 0) {
                signature <- "__NO_STATIONS__"

                if (
                    !identical(
                        shiny::isolate(last_station_choice_signature()),
                        signature
                    )
                ) {
                    shiny::updateSelectizeInput(
                        session,
                        inputId = "station",
                        choices = stats::setNames(
                            "",
                            tr("flood_no_stations_available", language$language)
                        ),
                        selected = "",
                        server = TRUE
                    )
                    last_station_choice_signature(signature)
                }
                return()
            }

            station_choices <- stats::setNames(
                dat$location_code,
                ifelse(
                    !is.na(dat$name) & nzchar(dat$name),
                    paste0(dat$name, " (", dat$location_code, ")"),
                    dat$location_code
                )
            )

            selected_station <- if (
                nzchar(current_station) &&
                    current_station %in% dat$location_code
            ) {
                current_station
            } else {
                dat$location_code[[1]]
            }

            # Include both values and labels in the signature so the Selectize
            # widget is refreshed if station names change, but not otherwise.
            signature <- paste(
                paste(
                    names(station_choices),
                    unname(station_choices),
                    sep = "="
                ),
                collapse = "|"
            )

            if (
                !identical(
                    shiny::isolate(last_station_choice_signature()),
                    signature
                )
            ) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "station",
                    choices = station_choices,
                    selected = selected_station,
                    server = TRUE
                )
                last_station_choice_signature(signature)
            } else if (!identical(current_station, selected_station)) {
                # Choices are unchanged, but the current selection is no longer
                # valid (for example after a filter change).
                shiny::updateSelectizeInput(
                    session,
                    inputId = "station",
                    selected = selected_station
                )
            }
        })

        # Update secondary_parameter choices from community stations.
        shiny::observe({
            dat <- community_locations()

            lang <- language$language
            parameter_choices <- flood_dashboard_parameter_choices(lang)
            parameter_candidates <- unname(parameter_choices)

            if (is.null(dat) || nrow(dat) == 0) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_parameter",
                    choices = stats::setNames(
                        none_select_value,
                        tr("none_m", lang)
                    ),
                    selected = none_select_value,
                    server = TRUE
                )
                return()
            }

            current <- shiny::isolate(input$secondary_parameter)
            new_selected <- if (
                !is.null(current) &&
                    (identical(current, none_select_value) ||
                        (nzchar(current) &&
                            current %in% parameter_candidates))
            ) {
                current
            } else {
                none_select_value
            }

            shiny::updateSelectizeInput(
                session,
                inputId = "secondary_parameter",
                choices = flood_dashboard_parameter_choices(
                    lang,
                    include_none = TRUE,
                    none_value = none_select_value
                ),
                selected = new_selected,
                server = TRUE
            )
        })

        eligible_secondary_locations <- function(
            sec_param,
            all_locs,
            primary_station_code = ""
        ) {
            if (
                is.null(sec_param) ||
                    !nzchar(sec_param) ||
                    is.null(all_locs) ||
                    nrow(all_locs) == 0
            ) {
                return(all_locs[integer(0), , drop = FALSE])
            }

            eligible <- if (sec_param %in% snow_survey_parameters) {
                sd <- tryCatch(
                    get_snow_survey_summary(
                        location_codes = all_locs$location_code,
                        parameter = sec_param,
                        con = con
                    ),
                    error = function(e) data.frame()
                )
                if (is.null(sd) || nrow(sd) == 0) {
                    all_locs[integer(0), , drop = FALSE]
                } else {
                    all_locs[
                        all_locs$location_id %in% sd$location_id,
                        ,
                        drop = FALSE
                    ]
                }
            } else {
                eligible_ids <- tryCatch(
                    get_location_ids_with_parameter(
                        location_ids = all_locs$location_id,
                        parameter = sec_param,
                        con = con
                    ),
                    error = function(e) integer(0)
                )
                all_locs[
                    all_locs$location_id %in% eligible_ids,
                    ,
                    drop = FALSE
                ]
            }

            eligible[
                eligible$location_code != (primary_station_code %||% ""),
                ,
                drop = FALSE
            ]
        }

        # Update secondary_station choices when secondary_parameter changes.
        shiny::observe({
            sec_param <- input$secondary_parameter
            if (identical(sec_param, none_select_value)) {
                sec_param <- ""
            }
            all_locs <- community_locations()
            primary <- input$station %||% ""

            if (
                is.null(sec_param) ||
                    !nzchar(sec_param) ||
                    is.null(all_locs) ||
                    nrow(all_locs) == 0
            ) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_station",
                    choices = stats::setNames(
                        none_select_value,
                        tr("none_m", language$language)
                    ),
                    selected = none_select_value,
                    server = TRUE
                )
                return()
            }

            eligible <- eligible_secondary_locations(
                sec_param = sec_param,
                all_locs = all_locs,
                primary_station_code = primary
            )

            if (nrow(eligible) == 0) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_station",
                    choices = stats::setNames(
                        none_select_value,
                        tr("none_m", language$language)
                    ),
                    selected = none_select_value,
                    server = TRUE
                )
                return()
            }

            sec_choices <- stats::setNames(
                eligible$location_code,
                ifelse(
                    !is.na(eligible$name) & nzchar(eligible$name),
                    paste0(eligible$name, " (", eligible$location_code, ")"),
                    eligible$location_code
                )
            )

            current <- shiny::isolate(input$secondary_station)
            new_selected <- if (
                !is.null(current) &&
                    (identical(current, none_select_value) ||
                        (nzchar(current) &&
                            current %in% eligible$location_code))
            ) {
                current
            } else {
                none_select_value
            }

            shiny::updateSelectizeInput(
                session,
                inputId = "secondary_station",
                choices = c(
                    stats::setNames(
                        none_select_value,
                        tr("none_m", language$language)
                    ),
                    sec_choices
                ),
                selected = new_selected,
                server = TRUE
            )
        })

        community_basins <- shiny::reactive({
            shiny::req(input$community)

            community_data <- fva[[input$community]]
            basin_codes <- community_location_codes_from_json(community_data)

            if (length(basin_codes) == 0) {
                return(NULL)
            }

            get_spatial_layer_as_sf(
                layer_name = "Drainage basins",
                feature_name = basin_codes,
                con = con,
                epsg = 4326
            )
        })

        community_roads <- shiny::reactive({
            roads <- get_spatial_layer_as_sf(
                layer_name = "Roads",
                con = con,
                epsg = 4326
            )

            if (is.null(roads) || nrow(roads) == 0) {
                return(NULL)
            }

            roads
        })

        community_communities <- shiny::reactive({
            communities <- get_spatial_layer_as_sf(
                layer_name = "Communities",
                con = con,
                epsg = 4326
            )

            if (is.null(communities) || nrow(communities) == 0) {
                return(NULL)
            }

            communities
        })

        #' Normalize image format strings for MIME construction
        #'
        #' @param format_value Character-like image format value.
        #' @return Character normalized extension (e.g., `jpeg`, `tiff`).
        #' @keywords internal
        #' @noRd
        normalize_image_extension <- function(format_value) {
            ext <- tolower(trimws(as.character(format_value[[1]])))
            if (is.na(ext) || !nzchar(ext)) {
                ext <- "jpg"
            }
            ext <- gsub("^\\.", "", ext)

            if (ext %in% c("jpg", "jpeg")) {
                return("jpeg")
            }
            if (ext %in% c("tif", "tiff")) {
                return("tiff")
            }
            if (ext == "svg") {
                return("svg+xml")
            }

            ext
        }

        #' Coerce database image payloads to raw bytes
        #'
        #' @param blob Image payload in list/raw/hex/integer form.
        #' @return Raw vector of image bytes or NULL.
        #' @keywords internal
        #' @noRd
        coerce_image_blob_to_raw <- function(blob) {
            if (is.null(blob)) {
                return(NULL)
            }

            if (is.list(blob)) {
                if (length(blob) == 0) {
                    return(NULL)
                }
                return(coerce_image_blob_to_raw(blob[[1]]))
            }

            if (is.raw(blob)) {
                return(blob)
            }

            if (is.character(blob) && length(blob) == 1 && nzchar(blob)) {
                hex <- blob[[1]]
                if (startsWith(hex, "\\\\x")) {
                    hex <- substr(hex, 3, nchar(hex))
                }
                is_hex <- grepl("^[0-9A-Fa-f]+$", hex)
                if (is_hex && (nchar(hex) %% 2) == 0) {
                    bytes <- substring(
                        hex,
                        first = seq(1, nchar(hex), by = 2),
                        last = seq(2, nchar(hex), by = 2)
                    )
                    return(as.raw(strtoi(bytes, base = 16L)))
                }
            }

            if (is.numeric(blob) || is.integer(blob)) {
                vals <- as.integer(blob)
                vals <- vals[!is.na(vals)]
                if (length(vals) == 0) {
                    return(NULL)
                }
                vals <- pmin(255L, pmax(0L, vals))
                return(as.raw(vals))
            }

            stop("Unsupported image byte format")
        }

        #' Convert image bytes to a data URI
        #'
        #' @param image_blob Raw-like image payload.
        #' @param image_format Image format/extension value.
        #' @return Character data URI, or NULL when bytes are unavailable.
        #' @keywords internal
        #' @noRd
        image_blob_to_data_uri <- function(image_blob, image_format) {
            raw_bytes <- coerce_image_blob_to_raw(image_blob)
            if (is.null(raw_bytes) || length(raw_bytes) == 0) {
                return(NULL)
            }

            mime <- paste0("image/", normalize_image_extension(image_format))
            base64enc::dataURI(data = raw_bytes, mime = mime)
        }

        #' Load image-series locations as sf points
        #'
        #' @param con DBI database connection.
        #' @return `sf` point object for image series station locations.
        #' @keywords internal
        #' @noRd
        get_image_series_locations_as_sf <- function(con) {
            image_series_locations <- YGwater::dbGetQueryDT(
                paste(
                    "SELECT",
                    "    s.img_series_id,",
                    "    s.location_id,",
                    "    l.location_code,",
                    "    l.name,",
                    "    l.latitude,",
                    "    l.longitude",
                    "FROM image_series s",
                    "JOIN locations l",
                    "  ON l.location_id = s.location_id",
                    "WHERE l.latitude IS NOT NULL",
                    "  AND l.longitude IS NOT NULL",
                    "ORDER BY l.name, s.img_series_id"
                ),
                con = con
            )

            sf::st_as_sf(
                image_series_locations,
                coords = c("longitude", "latitude"),
                crs = 4326,
                remove = FALSE
            )
        }

        image_series_locations_sf <- shiny::reactive({
            tryCatch(
                get_image_series_locations_as_sf(con),
                error = function(e) {
                    sf::st_as_sf(
                        data.frame(
                            img_series_id = integer(),
                            location_id = integer(),
                            location_code = character(),
                            name = character(),
                            latitude = numeric(),
                            longitude = numeric(),
                            stringsAsFactors = FALSE
                        ),
                        coords = c("longitude", "latitude"),
                        crs = 4326,
                        remove = FALSE
                    )
                }
            )
        })

        selected_img_series_id <- shiny::reactiveVal(NULL)
        selected_image_ts_index <- shiny::reactiveVal(NA_integer_)
        selected_image_date <- shiny::reactiveVal(as.character(Sys.Date()))

        community_image_series <- shiny::reactive({
            basins <- community_basins()
            image_series_sf <- image_series_locations_sf()

            if (
                is.null(basins) ||
                    nrow(basins) == 0 ||
                    is.null(image_series_sf) ||
                    nrow(image_series_sf) == 0
            ) {
                return(image_series_sf[0, , drop = FALSE])
            }

            basins_projected <- sf::st_transform(basins, 3578)
            image_series_projected <- sf::st_transform(image_series_sf, 3578)

            basin_cols <- intersect(
                c("feature_name", "layer_name"),
                names(
                    basins_projected
                )
            )

            basins_buffered <- sf::st_buffer(
                basins_projected[basin_cols],
                25000
            )

            series_in_basins <- sf::st_join(
                image_series_projected,
                basins_buffered,
                join = sf::st_intersects,
                left = FALSE
            )

            if (nrow(series_in_basins) == 0) {
                return(series_in_basins)
            }

            series_in_basins <- series_in_basins[
                order(series_in_basins$name, series_in_basins$img_series_id),
            ]
            series_in_basins <- series_in_basins[
                !duplicated(series_in_basins$img_series_id),
            ]

            sf::st_transform(series_in_basins, 4326)
        })

        selected_image_series <- shiny::reactive({
            series <- community_image_series()
            shiny::req(nrow(series) > 0)

            sid <- selected_img_series_id()
            if (!is.null(sid) && sid %in% series$img_series_id) {
                series[series$img_series_id == sid, , drop = FALSE][
                    1,
                    ,
                    drop = FALSE
                ]
            } else {
                series[1, , drop = FALSE]
            }
        })

        # Dates are fetched for the active series rather than derived from the
        # recent-image carousel, so historical images remain discoverable.
        available_image_dates <- shiny::reactive({
            if (!has_valid_connection()) {
                return(as.Date(character()))
            }

            image_series <- selected_image_series()
            shiny::req(!is.null(image_series) && nrow(image_series) > 0)
            img_series_id <- suppressWarnings(as.integer(
                image_series$img_series_id[[1]]
            ))
            if (is.na(img_series_id)) {
                return(as.Date(character()))
            }

            tryCatch(
                {
                    dates <- DBI::dbGetQuery(
                        con,
                        paste0(
                            "SELECT DISTINCT DATE(datetime) AS image_date ",
                            "FROM images WHERE img_series_id = ",
                            img_series_id,
                            " AND file IS NOT NULL ORDER BY image_date DESC"
                        )
                    )
                    sort(as.Date(dates$image_date))
                },
                error = function(e) as.Date(character())
            )
        })

        available_image_timestamps <- shiny::reactive({
            if (!has_valid_connection()) {
                return(data.frame(
                    image_id = integer(0),
                    datetime = character(0)
                ))
            }

            image_series <- selected_image_series()
            shiny::req(!is.null(image_series) && nrow(image_series) > 0)

            img_series_id <- image_series$img_series_id[[1]]

            selected_date <- suppressWarnings(as.Date(selected_image_date()))
            time0 <- if (!is.na(selected_date)) {
                as.POSIXct(selected_date + 1, tz = "Etc/GMT+7")
            } else {
                Sys.time()
            }

            img_series_id_int <- as.integer(img_series_id)
            if (is.na(img_series_id_int)) {
                return(data.frame(
                    image_id = integer(0),
                    datetime = character(0)
                ))
            }

            tryCatch(
                {
                    time0_sql <- DBI::dbQuoteString(
                        con,
                        format(as.POSIXct(time0), "%Y-%m-%d %H:%M:%S")
                    )
                    time_min <- as.POSIXct(selected_date, tz = "Etc/GMT+7")
                    time_min_sql <- DBI::dbQuoteString(
                        con,
                        format(
                            time_min,
                            "%Y-%m-%d %H:%M:%S"
                        )
                    )
                    interpret_loaded_times_as_local(
                        DBI::dbGetQuery(
                            con,
                            paste0(
                                "SELECT image_id, datetime FROM images WHERE img_series_id = ",
                                img_series_id_int,
                                " AND datetime < ",
                                time0_sql,
                                " AND datetime >= ",
                                time_min_sql,
                                " AND file IS NOT NULL",
                                " ORDER BY datetime ASC"
                            )
                        ),
                        time_columns = "datetime"
                    )
                },
                error = function(e) {
                    data.frame(
                        image_id = integer(0),
                        datetime = character(0)
                    )
                }
            )
        })

        shiny::observeEvent(
            input$community,
            {
                selected_img_series_id(NULL)
                selected_image_ts_index(NA_integer_)
            },
            ignoreInit = FALSE
        )

        shiny::observeEvent(
            community_image_series(),
            {
                series <- community_image_series()
                if (is.null(series) || nrow(series) == 0) {
                    selected_img_series_id(NULL)
                    selected_image_ts_index(NA_integer_)
                    return()
                }

                sid <- selected_img_series_id()
                if (is.null(sid) || !(sid %in% series$img_series_id)) {
                    selected_img_series_id(series$img_series_id[[1]])
                }
                selected_image_ts_index(NA_integer_)
            },
            ignoreInit = FALSE
        )

        shiny::observeEvent(
            input$image_location_select,
            {
                selected_img_series_id(as.integer(input$image_location_select))
                selected_image_ts_index(NA_integer_)
            },
            ignoreNULL = TRUE
        )

        shiny::observeEvent(
            input$image_date_select,
            {
                selected_date <- suppressWarnings(as.Date(
                    input$image_date_select
                ))
                if (
                    length(selected_date) == 1L &&
                        !is.na(selected_date) &&
                        !identical(
                            as.character(selected_date),
                            selected_image_date()
                        )
                ) {
                    selected_image_date(as.character(selected_date))
                    selected_image_ts_index(NA_integer_)
                }
            },
            ignoreInit = TRUE
        )

        shiny::observeEvent(
            selected_image_date(),
            {
                selected_date <- selected_image_date()
                if (
                    !identical(
                        as.character(input$image_date_select),
                        selected_date
                    )
                ) {
                    shiny::updateDateInput(
                        session,
                        "image_date_select",
                        value = as.Date(selected_date)
                    )
                }
            },
            ignoreInit = TRUE
        )

        shiny::observeEvent(
            input$time0,
            {
                if (is.null(input$time0) || !nzchar(input$time0)) {
                    return()
                }
                timestamp <- suppressWarnings(as.POSIXct(
                    input$time0,
                    format = "%Y-%m-%dT%H:%M",
                    tz = "Etc/GMT+7"
                ))
                if (!is.na(timestamp)) {
                    selected_image_date(format(
                        timestamp,
                        "%Y-%m-%d",
                        tz = "Etc/GMT+7"
                    ))
                    timestamps <- available_image_timestamps()
                    if (nrow(timestamps)) {
                        valid <- which(
                            as.POSIXct(
                                timestamps$datetime,
                                tz = "Etc/GMT+7"
                            ) <=
                                timestamp
                        )
                        selected_image_ts_index(
                            if (length(valid)) {
                                max(valid)
                            } else {
                                1L
                            }
                        )
                    } else {
                        selected_image_ts_index(NA_integer_)
                    }
                }
            },
            ignoreInit = TRUE
        )

        shiny::observeEvent(input$previous_image_series, {
            dates <- available_image_dates()
            shiny::req(length(dates) > 0)
            current <- suppressWarnings(as.Date(selected_image_date()))
            previous_dates <- dates[dates < current]
            selected_image_date(as.character(
                if (length(previous_dates)) {
                    max(previous_dates)
                } else {
                    min(dates)
                }
            ))
            selected_image_ts_index(NA_integer_)
        })

        shiny::observeEvent(input$next_image_series, {
            dates <- available_image_dates()
            shiny::req(length(dates) > 0)
            current <- suppressWarnings(as.Date(selected_image_date()))
            next_dates <- dates[dates > current]
            selected_image_date(as.character(
                if (length(next_dates)) {
                    min(next_dates)
                } else {
                    max(dates)
                }
            ))
            selected_image_ts_index(NA_integer_)
        })

        # Timestamp changes must not rebuild and rebind the navigation buttons.
        output$image_series_header <- shiny::renderUI({
            series <- community_image_series()

            if (is.null(series) || nrow(series) == 0) {
                return(shiny::tags$span(paste(
                    tr("flood_images", language$language),
                    "\u2014",
                    tr("flood_no_images", language$language)
                )))
            }

            choices <- stats::setNames(
                as.character(series$img_series_id),
                ifelse(
                    !is.na(series$name) & nzchar(as.character(series$name)),
                    as.character(series$name),
                    as.character(series$img_series_id)
                )
            )

            sid <- selected_img_series_id()
            selected_val <- if (
                !is.null(sid) &&
                    as.character(sid) %in% as.character(series$img_series_id)
            ) {
                as.character(sid)
            } else {
                as.character(series$img_series_id[[1]])
            }
            image_dates <- tryCatch(
                available_image_dates(),
                error = function(e) as.Date(character())
            )
            selected_date <- shiny::isolate(selected_image_date())
            earliest_date <- if (length(image_dates)) min(image_dates) else NULL

            shiny::tags$div(
                style = "display:flex; align-items:center; gap:0.4rem; flex-wrap:wrap;",
                bslib::tooltip(
                    shiny::selectInput(
                        inputId = session$ns("image_location_select"),
                        label = NULL,
                        choices = choices,
                        selected = selected_val,
                        width = "auto",
                        selectize = FALSE
                    ),
                    tr("flood_image_location_help", language$language),
                    placement = "top"
                ),
                bslib::tooltip(
                    shiny::dateInput(
                        inputId = session$ns("image_date_select"),
                        label = NULL,
                        value = as.Date(selected_date),
                        min = earliest_date,
                        max = Sys.Date(),
                        format = "yyyy-mm-dd",
                        width = "180px"
                    ),
                    "Choose a date to load all images from that day.",
                    placement = "top"
                ),
                bslib::tooltip(
                    shiny::actionButton(
                        inputId = session$ns("previous_image_series"),
                        label = "\u25c0",
                        style = "padding:0.15rem 0.4rem; font-size:0.85rem; height:auto;"
                    ),
                    tr("flood_previous_image_help", language$language),
                    placement = "top"
                ),
                bslib::tooltip(
                    shiny::actionButton(
                        inputId = session$ns("next_image_series"),
                        label = "\u25b6",
                        style = "padding:0.15rem 0.4rem; font-size:0.85rem; height:auto;"
                    ),
                    tr("flood_next_image_help", language$language),
                    placement = "top"
                )
            )
        })

        output$image_series_navigation <- shiny::renderUI({
            timestamps <- available_image_timestamps()
            if (!nrow(timestamps)) {
                return(shiny::tags$span(
                    "No images available",
                    style = "font-size:0.85rem; color:#6b7280;"
                ))
            }
            index <- selected_image_ts_index()
            if (
                length(index) != 1 ||
                    is.na(index) ||
                    index < 1 ||
                    index > nrow(timestamps)
            ) {
                index <- nrow(timestamps)
            }
            shiny::tags$span(
                format(
                    as.POSIXct(timestamps$datetime[[index]], tz = "Etc/GMT+7"),
                    "%d-%b-%y %H:%M",
                    tz = "Etc/GMT+7"
                ),
                style = "display:block; margin-bottom:0.35rem; font-size:0.85rem; color:#6b7280;"
            )
        })

        output$station_image <- shiny::renderUI({
            if (!has_valid_connection()) {
                return(shiny::tags$div(
                    style = "color:#6b7280;",
                    tr("flood_image_connection_unavailable", language$language)
                ))
            }

            timestamps <- available_image_timestamps()
            if (is.null(timestamps) || nrow(timestamps) == 0) {
                return(shiny::tags$div(
                    style = "color:#6b7280;",
                    tr("flood_recent_images_unavailable", language$language)
                ))
            }

            idx <- selected_image_ts_index()
            if (
                length(idx) != 1 ||
                    is.na(idx) ||
                    idx < 1 ||
                    idx > nrow(timestamps)
            ) {
                idx <- nrow(timestamps)
            }

            image_id <- timestamps$image_id[[idx]]

            image <- tryCatch(
                DBI::dbGetQuery(
                    con,
                    paste0(
                        "SELECT format, file FROM images WHERE image_id = ",
                        image_id
                    )
                ),
                error = function(e) data.frame()
            )

            if (nrow(image) == 0 || is.null(image$file[[1]])) {
                return(shiny::tags$div(tr(
                    "flood_image_bytes_unavailable",
                    language$language
                )))
            }

            img_src <- tryCatch(
                image_blob_to_data_uri(
                    image_blob = image$file[[1]],
                    image_format = image$format[[1]]
                ),
                error = function(e) NULL
            )

            if (is.null(img_src)) {
                return(shiny::tags$div(tr(
                    "flood_image_render_error",
                    language$language
                )))
            }

            shiny::tags$img(
                src = img_src,
                style = "max-width:100%; max-height:420px; object-fit:contain;"
            )
        })

        output$stations_map <- leaflet::renderLeaflet({
            lang <- language$language
            dat <- tryCatch(community_locations(), error = function(e) {
                data.frame()
            })
            image_series_sf <- tryCatch(
                community_image_series(),
                error = function(e) NULL
            )
            basins <- tryCatch(community_basins(), error = function(e) NULL)
            roads <- tryCatch(community_roads(), error = function(e) NULL)
            communities <- tryCatch(
                community_communities(),
                error = function(e) NULL
            )

            if (is.null(dat) || !is.data.frame(dat)) {
                dat <- data.frame()
            }
            if (!"longitude" %in% names(dat)) {
                dat$longitude <- rep(NA_real_, nrow(dat))
            }
            if (!"latitude" %in% names(dat)) {
                dat$latitude <- rep(NA_real_, nrow(dat))
            }
            if (!"name" %in% names(dat)) {
                dat$name <- rep("", nrow(dat))
            }
            if (!"location_code" %in% names(dat)) {
                dat$location_code <- rep("", nrow(dat))
            }
            if (!"location_id" %in% names(dat)) {
                dat$location_id <- rep(NA_integer_, nrow(dat))
            }

            dat$longitude <- suppressWarnings(as.numeric(dat$longitude))
            dat$latitude <- suppressWarnings(as.numeric(dat$latitude))
            dat <- dat[
                !is.na(dat$longitude) & !is.na(dat$latitude),
                ,
                drop = FALSE
            ]

            basin_colors <- c(
                "Hydrometric" = "#2563eb",
                "Meteorological" = "#16a34a",
                "Snow survey" = "#d97706",
                "Other" = "#94a3b8"
            )
            station_type_labels <- c(
                "Hydrometric" = tr("hydrometric", lang),
                "Meteorological" = tr("meteorological", lang),
                "Snow survey" = tr("snow_survey", lang),
                "Other" = tr("other", lang)
            )

            map <- leaflet::leaflet() %>%
                leaflet::addProviderTiles(leaflet::providers$Esri.WorldTopoMap)

            map_primary_selection_input <- session$ns("map_primary_selection")

            popup_parameter_order <- c(
                "water level",
                "water flow",
                "precipitation (1wk)",
                "temperature, air",
                "snow water eq (survey)",
                "snow depth (survey)"
            )

            build_popup_parameter_links <- function(
                station_code,
                station_location_id,
                parameter_location_id_map
            ) {
                available_parameters <- popup_parameter_order[vapply(
                    popup_parameter_order,
                    function(parameter_name) {
                        station_location_id %in%
                            (parameter_location_id_map[[parameter_name]] %||%
                                integer(0))
                    },
                    logical(1)
                )]

                if (length(available_parameters) == 0) {
                    return(sprintf(
                        "<em>%s</em>",
                        htmltools::htmlEscape(tr(
                            "flood_popup_no_parameters",
                            lang
                        ))
                    ))
                }

                parameter_links <- vapply(
                    available_parameters,
                    function(parameter_name) {
                        payload <- jsonlite::toJSON(
                            list(
                                station = as.character(station_code),
                                parameter = as.character(parameter_name)
                            ),
                            auto_unbox = TRUE
                        )

                        sprintf(
                            paste0(
                                "<a href='#' onclick='",
                                "Shiny.setInputValue(\"%s\", %s, {priority:\"event\"});",
                                " return false;'>%s</a>"
                            ),
                            map_primary_selection_input,
                            payload,
                            htmltools::htmlEscape(parameter_display_label(
                                parameter_name,
                                lang = lang
                            ))
                        )
                    },
                    character(1)
                )

                paste(parameter_links, collapse = "<br/>")
            }

            if (nrow(dat) > 0) {
                location_ids_all <- unique(stats::na.omit(as.integer(
                    dat$location_id
                )))
                location_codes_all <- unique(stats::na.omit(as.character(
                    dat$location_code
                )))
                location_codes_all <- location_codes_all[nzchar(
                    location_codes_all
                )]

                parameter_location_id_map <- list(
                    "water level" = tryCatch(
                        get_location_ids_with_parameter(
                            location_ids = location_ids_all,
                            parameter = "water level",
                            con = con
                        ),
                        error = function(e) integer(0)
                    ),
                    "water flow" = tryCatch(
                        get_location_ids_with_parameter(
                            location_ids = location_ids_all,
                            parameter = "water flow",
                            con = con
                        ),
                        error = function(e) integer(0)
                    ),
                    "precipitation (1wk)" = tryCatch(
                        get_location_ids_with_parameter(
                            location_ids = location_ids_all,
                            parameter = "precipitation (1wk)",
                            con = con
                        ),
                        error = function(e) integer(0)
                    ),
                    "temperature, air" = tryCatch(
                        get_location_ids_with_parameter(
                            location_ids = location_ids_all,
                            parameter = "temperature, air",
                            con = con
                        ),
                        error = function(e) integer(0)
                    ),
                    "snow water eq (survey)" = tryCatch(
                        as.integer(
                            get_snow_survey_summary(
                                location_codes = location_codes_all,
                                parameter = "snow water eq (survey)",
                                con = con
                            )$location_id
                        ),
                        error = function(e) integer(0)
                    ),
                    "snow depth (survey)" = tryCatch(
                        as.integer(
                            get_snow_survey_summary(
                                location_codes = location_codes_all,
                                parameter = "snow depth (survey)",
                                con = con
                            )$location_id
                        ),
                        error = function(e) integer(0)
                    )
                )

                hydro_ids <- unique(unlist(
                    parameter_location_id_map[c("water level", "water flow")],
                    use.names = FALSE
                ))
                hydro_codes <- unique(dat$location_code[
                    dat$location_id %in% hydro_ids
                ])

                met_ids <- unique(unlist(
                    parameter_location_id_map[c(
                        "precipitation (1wk)",
                        "temperature, air"
                    )],
                    use.names = FALSE
                ))
                met_codes <- unique(dat$location_code[
                    dat$location_id %in% met_ids
                ])

                snow_ids <- unique(unlist(
                    parameter_location_id_map[c(
                        "snow water eq (survey)",
                        "snow depth (survey)"
                    )],
                    use.names = FALSE
                ))
                snow_codes <- unique(dat$location_code[
                    dat$location_id %in% snow_ids
                ])

                dat$has_hydro <- dat$location_code %in% hydro_codes
                dat$has_met <- dat$location_code %in% met_codes
                dat$has_snow <- dat$location_code %in% snow_codes

                dat$station_type <- "Other"
                # Priority assignment avoids a separate mixed class.
                dat$station_type[dat$has_hydro] <- "Hydrometric"
                dat$station_type[!dat$has_hydro & dat$has_met] <-
                    "Meteorological"
                dat$station_type[
                    !dat$has_hydro & !dat$has_met & dat$has_snow
                ] <- "Snow survey"

                if (
                    !is.null(basins) &&
                        inherits(basins, "sf") &&
                        nrow(basins) > 0
                ) {
                    if (!"feature_name" %in% names(basins)) {
                        basins$feature_name <- ""
                    }
                    basin_idx <- match(
                        as.character(basins$feature_name),
                        as.character(dat$location_code)
                    )
                    basins$basin_type <- ifelse(
                        !is.na(basin_idx),
                        dat$station_type[basin_idx],
                        "Other"
                    )
                    basins$basin_color <- unname(basin_colors[
                        basins$basin_type
                    ])
                    basins$basin_color[is.na(
                        basins$basin_color
                    )] <- basin_colors[["Other"]]

                    map <- leaflet::addPolygons(
                        map,
                        data = basins,
                        color = "#374151",
                        weight = 2,
                        fill = TRUE,
                        fillColor = "#374151",
                        fillOpacity = 0.2,
                        opacity = 0.95,
                        options = leaflet::pathOptions(interactive = FALSE),
                        popup = ~ paste0(
                            "<strong>",
                            htmltools::htmlEscape(tr(
                                "flood_popup_basin",
                                lang
                            )),
                            ":</strong> ",
                            htmltools::htmlEscape(as.character(feature_name)),
                            "<br/><strong>",
                            htmltools::htmlEscape(tr("type", lang)),
                            ":</strong> ",
                            htmltools::htmlEscape(unname(
                                station_type_labels[as.character(basin_type)]
                            ))
                        )
                    )
                }

                dat$station_name <- ifelse(
                    !is.na(dat$name) & nzchar(dat$name),
                    as.character(dat$name),
                    tr("flood_unknown_station", lang)
                )
                dat$station_code <- ifelse(
                    !is.na(dat$location_code) & nzchar(dat$location_code),
                    as.character(dat$location_code),
                    ""
                )
                dat$station_color <- unname(basin_colors[dat$station_type])
                dat$station_type_display <- unname(
                    station_type_labels[dat$station_type]
                )
                dat$station_color[is.na(dat$station_color)] <- basin_colors[[
                    "Other"
                ]]
                upstream_mask <- !is.na(dat$encoding) &
                    suppressWarnings(as.integer(dat$encoding)) == 2L
                dat$station_color[upstream_mask] <- "#9ca3af"
                dat$parameter_links_html <- vapply(
                    seq_len(nrow(dat)),
                    function(i) {
                        build_popup_parameter_links(
                            station_code = dat$station_code[[i]],
                            station_location_id = as.integer(
                                dat$location_id[[i]]
                            ),
                            parameter_location_id_map = parameter_location_id_map
                        )
                    },
                    character(1)
                )
                dat$popup_html <- sprintf(
                    paste0(
                        "<strong>%s:</strong> %s",
                        "<br/><strong>%s:</strong> %s",
                        "<br/><strong>%s:</strong> %s",
                        "<br/><strong>%s:</strong><br/>%s"
                    ),
                    htmltools::htmlEscape(tr("flood_popup_station_name", lang)),
                    htmltools::htmlEscape(dat$station_name),
                    htmltools::htmlEscape(tr(
                        "location_code_label",
                        lang
                    )),
                    htmltools::htmlEscape(dat$station_code),
                    htmltools::htmlEscape(tr("type", lang)),
                    htmltools::htmlEscape(dat$station_type_display),
                    htmltools::htmlEscape(tr("parameters", lang)),
                    dat$parameter_links_html
                )

                map <- leaflet::addCircleMarkers(
                    map,
                    data = dat,
                    lng = ~longitude,
                    lat = ~latitude,
                    radius = 5,
                    stroke = TRUE,
                    weight = 1,
                    color = ~station_color,
                    fillColor = ~station_color,
                    fillOpacity = 0.85,
                    popup = ~popup_html
                )
            }

            if (
                !is.null(image_series_sf) &&
                    inherits(image_series_sf, "sf") &&
                    nrow(image_series_sf) > 0
            ) {
                image_series_markers <- tryCatch(
                    sf::st_drop_geometry(image_series_sf),
                    error = function(e) as.data.frame(image_series_sf)
                )

                if (!"longitude" %in% names(image_series_markers)) {
                    image_series_markers$longitude <- rep(
                        NA_real_,
                        nrow(image_series_markers)
                    )
                }
                if (!"latitude" %in% names(image_series_markers)) {
                    image_series_markers$latitude <- rep(
                        NA_real_,
                        nrow(image_series_markers)
                    )
                }
                if (!"name" %in% names(image_series_markers)) {
                    image_series_markers$name <- rep(
                        tr("flood_unknown_station", lang),
                        nrow(image_series_markers)
                    )
                }
                if (!"location_code" %in% names(image_series_markers)) {
                    image_series_markers$location_code <- rep(
                        "",
                        nrow(image_series_markers)
                    )
                }
                if (!"img_series_id" %in% names(image_series_markers)) {
                    image_series_markers$img_series_id <- rep(
                        NA_integer_,
                        nrow(image_series_markers)
                    )
                }

                image_series_markers$longitude <- suppressWarnings(as.numeric(
                    image_series_markers$longitude
                ))
                image_series_markers$latitude <- suppressWarnings(as.numeric(
                    image_series_markers$latitude
                ))
                image_series_markers <- image_series_markers[
                    !is.na(image_series_markers$longitude) &
                        !is.na(image_series_markers$latitude),
                    ,
                    drop = FALSE
                ]

                if (nrow(image_series_markers) > 0) {
                    image_series_markers$image_popup_html <- sprintf(
                        paste0(
                            "<strong>%s:</strong> %s",
                            "<br/><strong>%s:</strong> %s",
                            "<br/><strong>%s:</strong> %s"
                        ),
                        htmltools::htmlEscape(tr(
                            "flood_popup_image_station",
                            lang
                        )),
                        htmltools::htmlEscape(as.character(
                            image_series_markers$name
                        )),
                        htmltools::htmlEscape(tr(
                            "location_code_label",
                            lang
                        )),
                        htmltools::htmlEscape(as.character(
                            image_series_markers$location_code
                        )),
                        htmltools::htmlEscape(tr(
                            "flood_popup_image_series_id",
                            lang
                        )),
                        htmltools::htmlEscape(as.character(
                            image_series_markers$img_series_id
                        ))
                    )

                    square_labels <- lapply(
                        seq_len(nrow(image_series_markers)),
                        function(i) {
                            htmltools::HTML(
                                "<span style='color:#0f172a; font-size:20px; line-height:1; font-weight:700;'>&#9633;</span>"
                            )
                        }
                    )

                    map <- leaflet::addLabelOnlyMarkers(
                        map,
                        data = image_series_markers,
                        lng = ~longitude,
                        lat = ~latitude,
                        label = square_labels,
                        labelOptions = leaflet::labelOptions(
                            noHide = TRUE,
                            direction = "center",
                            textOnly = TRUE
                        )
                    )

                    map <- leaflet::addCircleMarkers(
                        map,
                        data = image_series_markers,
                        lng = ~longitude,
                        lat = ~latitude,
                        radius = 10,
                        stroke = FALSE,
                        fillOpacity = 0,
                        opacity = 0,
                        popup = ~image_popup_html
                    )
                }
            }

            if (
                !is.null(roads) &&
                    inherits(roads, "sf") &&
                    nrow(roads) > 0
            ) {
                map <- leaflet::addPolylines(
                    map,
                    data = roads,
                    color = "#64748b",
                    weight = 1.5,
                    opacity = 0.85,
                    options = leaflet::pathOptions(interactive = FALSE)
                )
            }

            if (
                !is.null(communities) &&
                    inherits(communities, "sf") &&
                    nrow(communities) > 0
            ) {
                communities <- tryCatch(
                    sf::st_transform(communities, 4326),
                    error = function(e) communities
                )
                community_coords <- tryCatch(
                    sf::st_coordinates(sf::st_centroid(sf::st_geometry(
                        communities
                    ))),
                    error = function(e) matrix(numeric(0), ncol = 2)
                )
                if (
                    nrow(community_coords) == nrow(communities) &&
                        ncol(community_coords) >= 2
                ) {
                    communities$longitude <- community_coords[, 1]
                    communities$latitude <- community_coords[, 2]
                    communities$feature_name <- if (
                        "feature_name" %in% names(communities)
                    ) {
                        as.character(communities$feature_name)
                    } else {
                        ""
                    }

                    map <- leaflet::addCircleMarkers(
                        map,
                        data = communities,
                        lng = ~longitude,
                        lat = ~latitude,
                        radius = 3,
                        stroke = TRUE,
                        weight = 1,
                        color = "#111827",
                        fillColor = "#111827",
                        fillOpacity = 0.95,
                        popup = ~feature_name
                    )
                }
            }

            legend_html <- paste0(
                "<div style='background:rgba(255,255,255,0.95); padding:8px 10px; border-radius:6px; border:1px solid #d1d5db; font-size:12px; line-height:1.35;'>",
                "<div style='font-weight:600; margin-bottom:6px;'>",
                tr("flood_map_legend", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border-radius:50%; background:#9ca3af; border:1px solid #6b7280; margin-right:6px;'></span>",
                tr("flood_upstream_gauge", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border-radius:50%; background:#2563eb; border:1px solid #1e3a8a; margin-right:6px;'></span>",
                tr("hydrometric", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border-radius:50%; background:#16a34a; border:1px solid #166534; margin-right:6px;'></span>",
                tr("meteorological", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border-radius:50%; background:#d97706; border:1px solid #92400e; margin-right:6px;'></span>",
                tr("snow_survey", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border:2px solid #475569; background:transparent; box-sizing:border-box; margin-right:6px;'></span>",
                tr("flood_gauge_images", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:10px; height:10px; border-radius:50%; background:#111827; border:1px solid #111827; margin-right:6px;'></span>",
                tr("community", lang),
                "</div>",
                "<div style='display:flex; align-items:center; margin-bottom:4px;'><span style='display:inline-block; width:14px; height:0; border-top:2px solid #64748b; margin-right:6px;'></span>",
                tr("roads", lang),
                "</div>",
                "</div>"
            )
            map <- leaflet::addControl(
                map,
                html = legend_html,
                position = "bottomright"
            )

            if (
                !is.null(basins) && inherits(basins, "sf") && nrow(basins) > 0
            ) {
                basin_bbox <- tryCatch(
                    sf::st_bbox(sf::st_transform(basins, 4326)),
                    error = function(e) NULL
                )
                if (!is.null(basin_bbox)) {
                    map <- leaflet::fitBounds(
                        map,
                        lng1 = basin_bbox[["xmin"]],
                        lat1 = basin_bbox[["ymin"]],
                        lng2 = basin_bbox[["xmax"]],
                        lat2 = basin_bbox[["ymax"]]
                    )
                    return(map)
                }
            }

            if (nrow(dat) > 0) {
                map <- leaflet::fitBounds(
                    map,
                    lng1 = min(dat$longitude, na.rm = TRUE),
                    lat1 = min(dat$latitude, na.rm = TRUE),
                    lng2 = max(dat$longitude, na.rm = TRUE),
                    lat2 = max(dat$latitude, na.rm = TRUE)
                )
            } else {
                map <- leaflet::setView(map, lng = -135, lat = 64, zoom = 5)
            }

            map
        })
        shiny::outputOptions(
            output,
            "stations_map",
            suspendWhenHidden = FALSE
        )

        # When a map click changes both parameter and station, the parameter
        # update can rebuild the station choices asynchronously. Store the station
        # temporarily and apply it only after the new parameter-specific choices
        # are available. This avoids parameter/station update races and flashing.
        pending_map_station <- shiny::reactiveVal(NULL)

        shiny::observeEvent(
            input$map_primary_selection,
            {
                selection <- input$map_primary_selection

                if (
                    is.null(selection) ||
                        is.null(selection$station) ||
                        is.null(selection$parameter)
                ) {
                    return()
                }

                selected_station <- as.character(selection$station %||% "")
                selected_parameter <- as.character(selection$parameter %||% "")

                if (!nzchar(selected_station) || !nzchar(selected_parameter)) {
                    return()
                }

                current_parameter <- shiny::isolate(input$parameter %||% "")
                current_station <- shiny::isolate(input$station %||% "")

                if (!identical(current_parameter, selected_parameter)) {
                    pending_map_station(selected_station)
                    shiny::updateSelectizeInput(
                        session,
                        inputId = "parameter",
                        selected = selected_parameter
                    )
                } else if (!identical(current_station, selected_station)) {
                    shiny::updateSelectizeInput(
                        session,
                        inputId = "station",
                        selected = selected_station
                    )
                }
            },
            ignoreInit = TRUE
        )

        # Complete a deferred map station selection once the station is present
        # in the choices generated for the newly selected parameter.
        shiny::observe({
            selected_station <- pending_map_station()
            if (is.null(selected_station) || !nzchar(selected_station)) {
                return()
            }

            dat <- available_primary_stations()
            if (
                is.null(dat) ||
                    nrow(dat) == 0 ||
                    !selected_station %in% dat$location_code
            ) {
                return()
            }

            current_station <- shiny::isolate(input$station %||% "")
            if (!identical(current_station, selected_station)) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "station",
                    selected = selected_station
                )
            }

            pending_map_station(NULL)
        })

        summary_mode_choices_for_parameter <- function(parameter, lang) {
            selected_parameter <- as.character(parameter %||% "")
            if (identical(selected_parameter, "snow water eq (survey)")) {
                stats::setNames(
                    c("surveys", "compared_historical"),
                    c(
                        tr("flood_summary_surveys", lang),
                        tr("flood_summary_historical", lang)
                    )
                )
            } else {
                stats::setNames(
                    c("recent", "compared_recent", "compared_historical"),
                    c(
                        tr("flood_summary_relative", lang),
                        tr("flood_summary_changes", lang),
                        tr("flood_summary_historical", lang)
                    )
                )
            }
        }

        localize_summary_columns <- function(
            dat,
            lang = language$language
        ) {
            column_keys <- c(
                "message" = "message",
                "Station" = "station",
                "Last reading (UTC-7)" = "flood_col_last_reading",
                "7-day (mm)" = "flood_col_7_day",
                "1-month (mm)" = "flood_col_1_month",
                "6-month (mm)" = "flood_col_6_month",
                "Data age (h)" = "flood_col_data_age",
                "Historical median" = "flood_col_historical_median",
                "Most recent month" = "flood_col_most_recent_month",
                "Most recent value" = "flood_col_most_recent_value",
                "Mar 1" = "flood_col_mar_1",
                "Apr 1" = "flood_col_apr_1",
                "May 1" = "flood_col_may_1",
                "Latest" = "flood_col_latest",
                "Value" = "value",
                "Percentile" = "flood_col_percentile",
                "Rel. to hist. (%)" = "flood_col_relative_historical",
                "24h change (%)" = "flood_col_24_hour_pct",
                "48h change (%)" = "flood_col_48_hour_pct",
                "1wk change (%)" = "flood_col_1_week_pct",
                "24h change" = "flood_col_24_hour_change",
                "48h change" = "flood_col_48_hour_change",
                "1wk change" = "flood_col_1_week_change"
            )
            keys <- unname(column_keys[names(dat)])
            mapped <- !is.na(keys)
            if (any(mapped)) {
                names(dat)[mapped] <- vapply(
                    keys[mapped],
                    tr,
                    character(1),
                    lang = lang
                )
            }
            dat
        }

        shiny::observeEvent(
            list(input$parameter, language$language),
            {
                choices <- summary_mode_choices_for_parameter(
                    input$parameter,
                    language$language
                )
                current <- as.character(shiny::isolate(
                    input$summary_mode %||% ""
                ))
                selected <- if (current %in% unname(choices)) {
                    current
                } else {
                    unname(choices)[[1]]
                }
                shiny::updateSelectizeInput(
                    session,
                    inputId = "summary_mode",
                    choices = choices,
                    selected = selected
                )
            },
            ignoreInit = FALSE
        )

        historical_norm_range <- shiny::reactive({
            historical_norm_years(input$historical_norms)
        })

        output$summary_table <- DT::renderDT({
            dat <- filtered_summary_data()
            summary_mode <- as.character(input$summary_mode %||% "recent")
            selected_parameter <- as.character(input$parameter %||% "")
            is_swe_parameter <- identical(
                selected_parameter,
                "snow water eq (survey)"
            )

            if (is_swe_parameter) {
                if (!summary_mode %in% c("surveys", "compared_historical")) {
                    summary_mode <- "surveys"
                }
            } else if (identical(summary_mode, "surveys")) {
                summary_mode <- "recent"
            }

            if (
                !summary_mode %in%
                    c(
                        "surveys",
                        "recent",
                        "compared_recent",
                        "compared_historical"
                    )
            ) {
                summary_mode <- "recent"
            }

            if (is.null(dat) || nrow(dat) == 0) {
                empty <- data.frame(
                    message = tr(
                        "flood_no_stations_for_filters",
                        language$language
                    )
                )
                names(empty) <- tr("message", language$language)
                return(DT::datatable(
                    empty,
                    rownames = FALSE,
                    selection = "single"
                ))
            }

            dt_options <- list(
                pageLength = 8,
                scrollX = TRUE,
                dom = "tip",
                searching = FALSE,
                lengthChange = FALSE
            )

            station_col <- ifelse(
                !is.na(dat$name) & nzchar(dat$name),
                dat$name,
                dat$location_code
            )

            summary_type <- dat$summary_type[[1]] %||% "standard"

            if (summary_type == "precipitation") {
                view <- data.frame(
                    Station = station_col,
                    `Last reading (UTC-7)` = format(
                        dat$latest_time,
                        "%Y-%m-%d %H:%M",
                        tz = "Etc/GMT+7"
                    ),
                    `7-day (mm)` = round(as.numeric(dat$precip_1w), 1),
                    `1-month (mm)` = round(as.numeric(dat$precip_1m), 1),
                    `6-month (mm)` = round(as.numeric(dat$precip_6m), 1),
                    `Data age (h)` = round(
                        as.numeric(dat$last_data_age_hours),
                        1
                    ),
                    check.names = FALSE,
                    stringsAsFactors = FALSE
                )
                return(DT::datatable(
                    localize_summary_columns(view),
                    rownames = FALSE,
                    selection = "single",
                    options = dt_options
                ))
            }

            if (summary_type == "snow_survey") {
                selected_parameter <- as.character(
                    input$parameter %||% "snow water eq (survey)"
                )
                is_swe_survey <- identical(
                    selected_parameter,
                    "snow water eq (survey)"
                )

                march_value <- as.numeric(dat$march_1_value)
                april_value <- as.numeric(dat$april_1_value)
                may_value <- as.numeric(dat$may_1_value)
                latest_value <- as.numeric(dat$current_value)

                most_recent_month <- ifelse(
                    !is.na(may_value),
                    paste(tr("may", language$language), "1"),
                    ifelse(
                        !is.na(april_value),
                        paste(tr("apr", language$language), "1"),
                        ifelse(
                            !is.na(march_value),
                            paste(tr("mar", language$language), "1"),
                            tr("flood_latest_sample", language$language)
                        )
                    )
                )
                most_recent_value <- ifelse(
                    !is.na(may_value),
                    may_value,
                    ifelse(
                        !is.na(april_value),
                        april_value,
                        ifelse(!is.na(march_value), march_value, latest_value)
                    )
                )

                if (identical(summary_mode, "compared_historical")) {
                    latest_time <- suppressWarnings(as.POSIXct(
                        dat$latest_time,
                        tz = "Etc/GMT+7"
                    ))
                    doy <- as.integer(format(latest_time, "%j"))
                    month <- as.integer(format(latest_time, "%m"))
                    year <- as.integer(format(latest_time, "%Y"))
                    is_leap <- (!is.na(year)) &
                        ((year %% 4 == 0 & year %% 100 != 0) |
                            (year %% 400 == 0))
                    doy_adj <- ifelse(
                        !is.na(doy) & !is.na(month) & month > 2 & is_leap,
                        doy - 1L,
                        doy
                    )

                    norm_years <- historical_norm_range()
                    pct <- tryCatch(
                        get_daily_percentiles(
                            location_codes = unique(stats::na.omit(
                                as.character(dat$location_code)
                            )),
                            parameter = selected_parameter,
                            con = con,
                            historical_start_year = norm_years$start,
                            historical_end_year = norm_years$end,
                            precip_accumulation = normalize_precip_accumulation(
                                input$precip_accumulation
                            )
                        ),
                        error = function(e) data.frame()
                    )

                    hist_median <- rep(NA_real_, nrow(dat))
                    percentile_rank <- rep(NA_real_, nrow(dat))

                    if (!is.null(pct) && nrow(pct) > 0) {
                        pct_key <- paste(pct$location_code, pct$doy)
                        row_key <- paste(dat$location_code, doy_adj)
                        match_idx <- match(row_key, pct_key)
                        hist_median <- suppressWarnings(as.numeric(pct$p50[
                            match_idx
                        ]))

                        calc_percentile_rank <- function(
                            value,
                            p0,
                            p10,
                            p25,
                            p50,
                            p75,
                            p90,
                            p100
                        ) {
                            anchors_val <- c(p0, p10, p25, p50, p75, p90, p100)
                            anchors_pct <- c(0, 10, 25, 50, 75, 90, 100)
                            if (
                                !is.finite(value) ||
                                    any(!is.finite(anchors_val))
                            ) {
                                return(NA_real_)
                            }
                            if (value <= anchors_val[[1]]) {
                                return(0)
                            }
                            if (value >= anchors_val[[7]]) {
                                return(100)
                            }
                            for (i in seq_len(length(anchors_val) - 1L)) {
                                lo <- anchors_val[[i]]
                                hi <- anchors_val[[i + 1L]]
                                if (value >= lo && value <= hi) {
                                    lo_pct <- anchors_pct[[i]]
                                    hi_pct <- anchors_pct[[i + 1L]]
                                    if (
                                        !is.finite(lo) ||
                                            !is.finite(hi) ||
                                            hi <= lo
                                    ) {
                                        return(lo_pct)
                                    }
                                    return(
                                        lo_pct +
                                            (value - lo) *
                                                (hi_pct - lo_pct) /
                                                (hi - lo)
                                    )
                                }
                            }
                            NA_real_
                        }

                        percentile_rank <- vapply(
                            seq_len(nrow(dat)),
                            function(i) {
                                j <- match_idx[[i]]
                                if (is.na(j)) {
                                    return(NA_real_)
                                }
                                calc_percentile_rank(
                                    most_recent_value[[i]],
                                    suppressWarnings(as.numeric(pct$p0[[j]])),
                                    suppressWarnings(as.numeric(pct$p10[[j]])),
                                    suppressWarnings(as.numeric(pct$p25[[j]])),
                                    suppressWarnings(as.numeric(pct$p50[[j]])),
                                    suppressWarnings(as.numeric(pct$p75[[j]])),
                                    suppressWarnings(as.numeric(pct$p90[[j]])),
                                    suppressWarnings(as.numeric(pct$p100[[j]]))
                                )
                            },
                            numeric(1)
                        )
                    }

                    median_denom <- ifelse(
                        !is.na(hist_median) & hist_median != 0,
                        hist_median,
                        NA_real_
                    )
                    rel_to_med_pct <- (most_recent_value /
                        median_denom) *
                        100

                    view <- data.frame(
                        Station = station_col,
                        month_label = most_recent_month,
                        month_value = round(most_recent_value, 1),
                        `Historical median` = round(hist_median, 1),
                        rel_to_med_pct = round(rel_to_med_pct, 1),
                        Percentile = round(percentile_rank, 1),
                        check.names = FALSE,
                        stringsAsFactors = FALSE
                    )
                    names(view)[names(view) == "month_label"] <-
                        "Most recent month"
                    names(view)[names(view) == "month_value"] <-
                        "Most recent value"
                    names(view)[names(view) == "rel_to_med_pct"] <-
                        "Rel. to hist. (%)"
                    view <- localize_summary_columns(view)

                    result_table <- DT::datatable(
                        view,
                        rownames = FALSE,
                        selection = "single",
                        options = dt_options
                    )

                    change_positions <- grep("^Rel\\. to hist\\.", names(view))
                    if (length(change_positions) > 0) {
                        result_table <- DT::formatStyle(
                            result_table,
                            columns = change_positions,
                            backgroundColor = DT::styleInterval(
                                c(-0.5, 0.5),
                                c("#86efac", "#fef08a", "#fca5a5")
                            )
                        )
                    }

                    return(result_table)
                }

                if (is_swe_survey) {
                    view <- data.frame(
                        Station = station_col,
                        `Mar 1` = round(march_value, 1),
                        `Apr 1` = round(april_value, 1),
                        `May 1` = round(may_value, 1),
                        check.names = FALSE,
                        stringsAsFactors = FALSE
                    )
                } else {
                    view <- data.frame(
                        Station = station_col,
                        `Last reading (UTC-7)` = format(
                            dat$latest_time,
                            "%Y-%m-%d %H:%M",
                            tz = "Etc/GMT+7"
                        ),
                        `Latest` = round(latest_value, 1),
                        `Mar 1` = round(march_value, 1),
                        `Apr 1` = round(april_value, 1),
                        `May 1` = round(may_value, 1),
                        `Data age (h)` = round(
                            as.numeric(dat$last_data_age_hours),
                            1
                        ),
                        check.names = FALSE,
                        stringsAsFactors = FALSE
                    )
                }

                return(DT::datatable(
                    localize_summary_columns(view),
                    rownames = FALSE,
                    selection = "single",
                    options = dt_options
                ))
            }

            # Standard: water level, water flow, temperature, FDD, DDT, snow pillows
            current_value <- as.numeric(dat$current_value)
            delta_24h <- as.numeric(dat$change_24h)
            delta_48h <- as.numeric(dat$change_48h)
            delta_1wk <- as.numeric(dat$change_1w)

            # Relative to recent: deltas as a percentage of current value.
            if (identical(summary_mode, "recent")) {
                denom <- ifelse(
                    !is.na(current_value) & current_value != 0,
                    current_value,
                    NA_real_
                )
                delta_24h <- (delta_24h / denom) * 100
                delta_48h <- (delta_48h / denom) * 100
                delta_1wk <- (delta_1wk / denom) * 100

                view <- data.frame(
                    Station = station_col,
                    `Last reading (UTC-7)` = format(
                        dat$latest_time,
                        "%Y-%m-%d %H:%M",
                        tz = "Etc/GMT+7"
                    ),
                    Value = round(current_value, 3),
                    change_24h_pct = round(delta_24h, 3),
                    change_48h_pct = round(delta_48h, 3),
                    change_1wk_pct = round(delta_1wk, 3),
                    `Data age (h)` = round(
                        as.numeric(dat$last_data_age_hours),
                        2
                    ),
                    check.names = FALSE,
                    stringsAsFactors = FALSE
                )
                names(view)[names(view) == "change_24h_pct"] <-
                    "24h change (%)"
                names(view)[names(view) == "change_48h_pct"] <-
                    "48h change (%)"
                names(view)[names(view) == "change_1wk_pct"] <-
                    "1wk change (%)"
            } else if (identical(summary_mode, "compared_recent")) {
                view <- data.frame(
                    Station = station_col,
                    `Last reading (UTC-7)` = format(
                        dat$latest_time,
                        "%Y-%m-%d %H:%M",
                        tz = "Etc/GMT+7"
                    ),
                    Value = round(current_value, 3),
                    change_24h_abs = round(delta_24h, 3),
                    change_48h_abs = round(delta_48h, 3),
                    change_1wk_abs = round(delta_1wk, 3),
                    `Data age (h)` = round(
                        as.numeric(dat$last_data_age_hours),
                        2
                    ),
                    check.names = FALSE,
                    stringsAsFactors = FALSE
                )
                names(view)[names(view) == "change_24h_abs"] <-
                    "24h change"
                names(view)[names(view) == "change_48h_abs"] <-
                    "48h change"
                names(view)[names(view) == "change_1wk_abs"] <-
                    "1wk change"
            } else {
                selected_parameter <- input$parameter
                if (
                    is.null(selected_parameter) || !nzchar(selected_parameter)
                ) {
                    selected_parameter <- "water level"
                }

                latest_time <- suppressWarnings(as.POSIXct(
                    dat$latest_time,
                    tz = "Etc/GMT+7"
                ))
                doy <- as.integer(format(latest_time, "%j"))
                month <- as.integer(format(latest_time, "%m"))
                year <- as.integer(format(latest_time, "%Y"))
                is_leap <- (!is.na(year)) &
                    ((year %% 4 == 0 & year %% 100 != 0) | (year %% 400 == 0))
                doy_adj <- ifelse(
                    !is.na(doy) & !is.na(month) & month > 2 & is_leap,
                    doy - 1L,
                    doy
                )

                norm_years <- historical_norm_range()
                pct <- tryCatch(
                    get_daily_percentiles(
                        location_codes = unique(stats::na.omit(as.character(
                            dat$location_code
                        ))),
                        parameter = selected_parameter,
                        con = con,
                        historical_start_year = norm_years$start,
                        historical_end_year = norm_years$end,
                        precip_accumulation = normalize_precip_accumulation(
                            input$precip_accumulation
                        )
                    ),
                    error = function(e) data.frame()
                )

                hist_median <- rep(NA_real_, nrow(dat))
                percentile_rank <- rep(NA_real_, nrow(dat))

                if (!is.null(pct) && nrow(pct) > 0) {
                    pct_key <- paste(pct$location_code, pct$doy)
                    row_key <- paste(dat$location_code, doy_adj)
                    match_idx <- match(row_key, pct_key)
                    hist_median <- suppressWarnings(as.numeric(pct$p50[
                        match_idx
                    ]))

                    calc_percentile_rank <- function(
                        value,
                        p0,
                        p10,
                        p25,
                        p50,
                        p75,
                        p90,
                        p100
                    ) {
                        anchors_val <- c(p0, p10, p25, p50, p75, p90, p100)
                        anchors_pct <- c(0, 10, 25, 50, 75, 90, 100)
                        if (!is.finite(value) || any(!is.finite(anchors_val))) {
                            return(NA_real_)
                        }
                        if (value <= anchors_val[[1]]) {
                            return(0)
                        }
                        if (value >= anchors_val[[7]]) {
                            return(100)
                        }
                        for (i in seq_len(length(anchors_val) - 1L)) {
                            lo <- anchors_val[[i]]
                            hi <- anchors_val[[i + 1L]]
                            if (value >= lo && value <= hi) {
                                lo_pct <- anchors_pct[[i]]
                                hi_pct <- anchors_pct[[i + 1L]]
                                if (
                                    !is.finite(lo) || !is.finite(hi) || hi <= lo
                                ) {
                                    return(lo_pct)
                                }
                                return(
                                    lo_pct +
                                        (value - lo) *
                                            (hi_pct - lo_pct) /
                                            (hi - lo)
                                )
                            }
                        }
                        NA_real_
                    }

                    percentile_rank <- vapply(
                        seq_len(nrow(dat)),
                        function(i) {
                            j <- match_idx[[i]]
                            if (is.na(j)) {
                                return(NA_real_)
                            }
                            calc_percentile_rank(
                                current_value[[i]],
                                suppressWarnings(as.numeric(pct$p0[[j]])),
                                suppressWarnings(as.numeric(pct$p10[[j]])),
                                suppressWarnings(as.numeric(pct$p25[[j]])),
                                suppressWarnings(as.numeric(pct$p50[[j]])),
                                suppressWarnings(as.numeric(pct$p75[[j]])),
                                suppressWarnings(as.numeric(pct$p90[[j]])),
                                suppressWarnings(as.numeric(pct$p100[[j]]))
                            )
                        },
                        numeric(1)
                    )
                }

                if (identical(summary_mode, "compared_historical")) {
                    median_denom <- ifelse(
                        !is.na(hist_median) & hist_median != 0,
                        hist_median,
                        NA_real_
                    )
                    rel_to_med_pct <- ((current_value - hist_median) /
                        median_denom) *
                        100
                    view <- data.frame(
                        Station = station_col,
                        `Last reading (UTC-7)` = format(
                            dat$latest_time,
                            "%Y-%m-%d %H:%M",
                            tz = "Etc/GMT+7"
                        ),
                        Value = round(current_value, 3),
                        `Historical median` = round(hist_median, 3),
                        rel_to_med_pct = round(
                            rel_to_med_pct,
                            3
                        ),
                        Percentile = round(percentile_rank, 1),
                        `Data age (h)` = round(
                            as.numeric(dat$last_data_age_hours),
                            2
                        ),
                        check.names = FALSE,
                        stringsAsFactors = FALSE
                    )
                    names(view)[names(view) == "rel_to_med_pct"] <-
                        "Rel. to hist. (%)"
                } else {
                    view <- data.frame(
                        Station = station_col,
                        `Last reading (UTC-7)` = format(
                            dat$latest_time,
                            "%Y-%m-%d %H:%M",
                            tz = "Etc/GMT+7"
                        ),
                        Value = round(current_value, 3),
                        `Historical median` = round(hist_median, 3),
                        Percentile = round(percentile_rank, 1),
                        `Data age (h)` = round(
                            as.numeric(dat$last_data_age_hours),
                            2
                        ),
                        check.names = FALSE,
                        stringsAsFactors = FALSE
                    )
                }
            }

            result_table <- DT::datatable(
                localize_summary_columns(view),
                rownames = FALSE,
                selection = "single",
                options = dt_options
            )

            change_positions <- grep("^Delta", names(view))
            if (length(change_positions) > 0) {
                result_table <- DT::formatStyle(
                    result_table,
                    columns = change_positions,
                    backgroundColor = DT::styleInterval(
                        c(-0.5, 0.5),
                        c("#86efac", "#fef08a", "#fca5a5")
                    )
                )
            }

            result_table
            # Client-side processing: the table only holds one community's
            # stations, and its columns change with the parameter/summary mode.
            # With server-side processing, a draw request from the previous
            # table could hit the newly registered data (different columns),
            # producing DataTables Ajax/"column not found" errors.
        }, server = FALSE)

        # -----------------------------------------------------------------------
        # Synchronize summary-table selection and station Selectize.
        #
        # These two controls update one another, so every programmatic update is
        # guarded by an equality check. Without these guards the cycle can be:
        # table -> station -> table -> station -> ..., which presents as a rapidly
        # flashing Selectize input in the browser.
        # -----------------------------------------------------------------------

        # Table row selection -> station Selectize
        shiny::observeEvent(
            input$summary_table_rows_selected,
            {
                row_idx <- input$summary_table_rows_selected
                dat <- filtered_summary_data()

                if (
                    is.null(dat) ||
                        nrow(dat) == 0 ||
                        is.null(row_idx) ||
                        length(row_idx) != 1L ||
                        row_idx < 1L ||
                        row_idx > nrow(dat)
                ) {
                    return()
                }

                selected_code <- as.character(
                    dat$location_code[[row_idx]] %||% ""
                )
                current_code <- shiny::isolate(input$station %||% "")

                if (
                    nzchar(selected_code) &&
                        !identical(current_code, selected_code)
                ) {
                    shiny::updateSelectizeInput(
                        session,
                        inputId = "station",
                        selected = selected_code
                    )
                }
            },
            ignoreInit = TRUE
        )

        # Station Selectize -> highlight matching table row
        shiny::observeEvent(
            input$station,
            {
                code <- as.character(input$station %||% "")
                dat <- filtered_summary_data()
                proxy <- DT::dataTableProxy("summary_table", session = session)

                if (is.null(dat) || nrow(dat) == 0 || !nzchar(code)) {
                    current_row <- shiny::isolate(
                        input$summary_table_rows_selected
                    )
                    if (!is.null(current_row) && length(current_row) > 0L) {
                        DT::selectRows(proxy, NULL)
                    }
                    return()
                }

                row_idx <- which(dat$location_code == code)
                if (length(row_idx) == 0L) {
                    row_idx <- integer(0)
                } else {
                    # The table is configured for single selection.
                    row_idx <- row_idx[[1]]
                }

                current_row <- shiny::isolate(input$summary_table_rows_selected)
                current_row <- if (is.null(current_row)) {
                    integer(0)
                } else {
                    as.integer(current_row)
                }

                target_row <- as.integer(row_idx)

                if (!identical(current_row, target_row)) {
                    DT::selectRows(
                        proxy,
                        if (length(target_row) == 0L) NULL else target_row
                    )
                }
            },
            ignoreInit = TRUE
        )

        # -----------------------------------------------------------------------
        # Plot server
        # -----------------------------------------------------------------------

        shiny::observe({
            dat <- available_primary_stations()
            if (is.null(dat) || nrow(dat) == 0) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "primary_historical_years",
                    choices = character(0),
                    selected = character(0),
                    server = TRUE
                )
                return()
            }

            station_code <- input$station
            if (
                is.null(station_code) ||
                    !nzchar(station_code) ||
                    !station_code %in% dat$location_code
            ) {
                station_code <- dat$location_code[[1]]
            }

            selected_parameter <- input$parameter
            if (is.null(selected_parameter) || !nzchar(selected_parameter)) {
                selected_parameter <- "water level"
            }

            available_years <- get_available_historical_trace_years(
                location_code = station_code,
                parameter = selected_parameter,
                con = con
            )

            reference_year <- suppressWarnings(as.integer(format(
                time_zero(),
                "%Y"
            )))
            if (length(reference_year) == 1 && !is.na(reference_year)) {
                available_years <- available_years[
                    available_years < reference_year
                ]
            }

            current_selected <- normalize_selected_historical_years(
                shiny::isolate(input$primary_historical_years)
            )
            selected <- as.character(
                current_selected[current_selected %in% available_years]
            )

            shiny::updateSelectizeInput(
                session,
                inputId = "primary_historical_years",
                choices = as.character(available_years),
                selected = selected,
                server = TRUE
            )
        })

        shiny::observe({
            selected_parameter <- input$secondary_parameter
            selected_station <- input$secondary_station
            primary_station <- input$station

            if (
                is.null(selected_parameter) ||
                    !nzchar(selected_parameter) ||
                    identical(selected_parameter, none_select_value) ||
                    is.null(selected_station) ||
                    !nzchar(selected_station) ||
                    identical(selected_station, none_select_value)
            ) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_historical_years",
                    choices = character(0),
                    selected = character(0),
                    server = TRUE
                )
                return()
            }

            all_locations <- community_locations()
            if (is.null(all_locations) || nrow(all_locations) == 0) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_historical_years",
                    choices = character(0),
                    selected = character(0),
                    server = TRUE
                )
                return()
            }

            eligible_secondary <- eligible_secondary_locations(
                sec_param = selected_parameter,
                all_locs = all_locations,
                primary_station_code = primary_station
            )

            if (
                is.null(eligible_secondary) ||
                    nrow(eligible_secondary) == 0 ||
                    !selected_station %in% eligible_secondary$location_code
            ) {
                shiny::updateSelectizeInput(
                    session,
                    inputId = "secondary_historical_years",
                    choices = character(0),
                    selected = character(0),
                    server = TRUE
                )
                return()
            }

            available_years <- get_available_historical_trace_years(
                location_code = selected_station,
                parameter = selected_parameter,
                con = con
            )

            reference_year <- suppressWarnings(as.integer(format(
                time_zero(),
                "%Y"
            )))
            if (length(reference_year) == 1 && !is.na(reference_year)) {
                available_years <- available_years[
                    available_years < reference_year
                ]
            }

            current_selected <- normalize_selected_historical_years(
                shiny::isolate(input$secondary_historical_years)
            )
            selected <- as.character(
                current_selected[current_selected %in% available_years]
            )

            shiny::updateSelectizeInput(
                session,
                inputId = "secondary_historical_years",
                choices = as.character(available_years),
                selected = selected,
                server = TRUE
            )
        })

        time_zero <- shiny::reactive({
            if (!is.null(input$time0) && nzchar(input$time0)) {
                suppressWarnings(as.POSIXct(
                    input$time0,
                    format = "%Y-%m-%dT%H:%M",
                    tz = "Etc/GMT+7"
                ))
            } else {
                suppressWarnings(as.POSIXct(
                    format(Sys.time(), tz = "Etc/GMT+7"),
                    tz = "Etc/GMT+7"
                ))
            }
        })

        #' Resolve display label for a station code
        #'
        #' @param code Character location code.
        #' @return Preferred station name, falling back to code.
        #' @keywords internal
        #' @noRd
        station_label_for_code <- function(code) {
            if (is.null(code) || !nzchar(code %||% "")) {
                return("")
            }
            dat <- community_locations()
            if (is.null(dat) || nrow(dat) == 0) {
                return(code)
            }
            idx <- match(code, dat$location_code)
            if (is.na(idx)) {
                return(code)
            }
            nm <- dat$name[[idx]]
            if (!is.na(nm) && nzchar(nm)) nm else code
        }

        normalize_relative_view_weeks <- function(value, default_value) {
            parsed <- suppressWarnings(as.integer(value[[1]]))
            if (length(parsed) == 0 || is.na(parsed) || parsed < 0) {
                return(as.integer(default_value))
            }
            parsed
        }

        current_station_plot_request <- shiny::reactive({
            dat <- available_primary_stations()
            if (is.null(dat) || nrow(dat) == 0) {
                return(NULL)
            }

            primary_station_code <- input$station
            if (
                is.null(primary_station_code) ||
                    !nzchar(primary_station_code) ||
                    !primary_station_code %in% dat$location_code
            ) {
                primary_station_code <- dat$location_code[[1]]
            }

            secondary_station_code <- input$secondary_station
            secondary_parameter <- input$secondary_parameter
            if (identical(secondary_station_code, none_select_value)) {
                secondary_station_code <- ""
            }
            if (identical(secondary_parameter, none_select_value)) {
                secondary_parameter <- ""
            }
            all_locations <- community_locations()
            eligible_secondary <- eligible_secondary_locations(
                sec_param = secondary_parameter,
                all_locs = all_locations,
                primary_station_code = primary_station_code
            )
            has_valid_secondary_selection <-
                !is.null(secondary_station_code) &&
                nzchar(secondary_station_code) &&
                !is.null(secondary_parameter) &&
                nzchar(secondary_parameter) &&
                !is.null(eligible_secondary) &&
                nrow(eligible_secondary) > 0 &&
                secondary_station_code %in% eligible_secondary$location_code

            if (!isTRUE(has_valid_secondary_selection)) {
                secondary_station_code <- NULL
                secondary_parameter <- NULL
            }

            selected_parameter <- input$parameter
            if (is.null(selected_parameter) || !nzchar(selected_parameter)) {
                selected_parameter <- "water level"
            }
            norm_years <- historical_norm_range()

            list(
                primary_station_code = primary_station_code,
                secondary_station_code = secondary_station_code,
                secondary_parameter = secondary_parameter,
                parameter = selected_parameter,
                precip_accumulation = normalize_precip_accumulation(
                    input$precip_accumulation
                ),
                primary_historical_years = normalize_selected_historical_years(
                    input$primary_historical_years
                ),
                secondary_historical_years = normalize_selected_historical_years(
                    input$secondary_historical_years
                ),
                show_legend = isTRUE(input$station_plot_show_legend),
                label_traces = isTRUE(input$station_plot_label_traces),
                relative_view_weeks_before = normalize_relative_view_weeks(
                    input$relative_view_weeks_before,
                    4L
                ),
                relative_view_weeks_after = normalize_relative_view_weeks(
                    input$relative_view_weeks_after,
                    4L
                ),
                reference_time = time_zero(),
                historical_start_year = norm_years$start,
                historical_end_year = norm_years$end,
                primary_station_label = station_label_for_code(
                    primary_station_code
                ),
                secondary_station_label = station_label_for_code(
                    secondary_station_code
                ),
                has_valid_secondary_selection = isTRUE(
                    has_valid_secondary_selection
                )
            )
        })

        #' Normalize a plot request for staleness comparison
        #'
        #' @param request List of current plot request fields.
        #' @return Normalized list with non-comparable fields removed.
        #' @keywords internal
        #' @noRd
        normalize_plot_request <- function(request) {
            if (is.null(request)) {
                return(NULL)
            }
            request$primary_historical_years <- normalize_selected_historical_years(
                request$primary_historical_years
            )
            request$secondary_historical_years <- normalize_selected_historical_years(
                request$secondary_historical_years
            )
            request$reference_time <- if (is.null(request$reference_time)) {
                NULL
            } else {
                format(
                    as.POSIXct(
                        request$reference_time,
                        tz = "Etc/GMT+7"
                    ),
                    "%Y-%m-%d %H:%M:%S",
                    tz = "Etc/GMT+7"
                )
            }
            # Exclude display-only fields from staleness comparison so
            # changing them never triggers the "create plot" gate.
            request$show_legend <- NULL
            request$label_traces <- NULL
            request$primary_historical_years <- NULL
            request$secondary_historical_years <- NULL
            # relative_view_weeks_after only shifts the right edge of the
            # x-axis and is applied via plotlyProxy, so it must not cause
            # the plot to be marked stale.
            request$relative_view_weeks_after <- NULL
            request$has_valid_secondary_selection <- NULL
            request
        }

        strip_secondary_selection_from_request <- function(request) {
            if (is.null(request)) {
                return(NULL)
            }
            request$secondary_station_code <- NULL
            request$secondary_parameter <- NULL
            request$secondary_station_label <- NULL
            request$secondary_historical_years <- NULL
            request
        }

        create_plot_pending <- shiny::reactiveVal(FALSE)
        station_plot_request <- shiny::reactiveVal(NULL)
        station_plot_trace_label_annotations <- shiny::reactiveVal(NULL)

        # Default view before "Create plot" is pressed: one trace per station
        # in the selected community for the selected parameter. Only inputs
        # that change the overview are read here, so picking a station in the
        # selector or table does not redraw it.
        community_overview_request <- shiny::reactive({
            dat <- available_primary_stations()
            # Match the summary table: drop upstream gauges (encoding 2)
            # when that filter is on, so large basins stay readable.
            if (
                !is.null(dat) &&
                    nrow(dat) > 0 &&
                    isTRUE(input$filter_upstream_gauges) &&
                    "encoding" %in% names(dat)
            ) {
                upstream <- !is.na(dat$encoding) &
                    suppressWarnings(as.integer(dat$encoding)) == 2L
                dat <- dat[!upstream, , drop = FALSE]
            }
            if (is.null(dat) || nrow(dat) == 0) {
                return(NULL)
            }

            selected_parameter <- input$parameter
            if (is.null(selected_parameter) || !nzchar(selected_parameter)) {
                selected_parameter <- "water level"
            }

            list(
                station_codes = as.character(dat$location_code),
                station_labels = ifelse(
                    !is.na(dat$name) & nzchar(dat$name),
                    paste0(dat$name, " (", dat$location_code, ")"),
                    as.character(dat$location_code)
                ),
                community = input$community %||% "",
                parameter = selected_parameter,
                overview_mode = if (
                    isTRUE(
                        input$overview_mode %in%
                            c("historical_median", "window_median", "observed")
                    )
                ) {
                    input$overview_mode
                } else {
                    "historical_median"
                },
                historical_start_year = historical_norm_range()$start,
                historical_end_year = historical_norm_range()$end,
                precip_accumulation = normalize_precip_accumulation(
                    input$precip_accumulation
                ),
                relative_view_weeks_before = normalize_relative_view_weeks(
                    input$relative_view_weeks_before,
                    4L
                ),
                relative_view_weeks_after = normalize_relative_view_weeks(
                    input$relative_view_weeks_after,
                    4L
                ),
                reference_time = time_zero()
            )
        })

        # A new community returns the plot card to the all-stations overview.
        shiny::observeEvent(
            input$community,
            {
                station_plot_trace_label_annotations(NULL)
                station_plot_request(NULL)
            },
            ignoreInit = TRUE
        )

        build_community_overview_plot <- function(request, fetch_series) {
            param <- request$parameter
            plot_tz <- "Etc/GMT+7"
            ref_ts <- suppressWarnings(as.POSIXct(
                request$reference_time,
                tz = plot_tz
            ))
            if (length(ref_ts) == 0 || is.na(ref_ts)) {
                ref_ts <- as.POSIXct(format(Sys.time(), tz = plot_tz), tz = plot_tz)
            }
            attr(ref_ts, "tzone") <- plot_tz
            view_x_min <- ref_ts -
                as.difftime(request$relative_view_weeks_before * 7, units = "days")
            view_x_max <- ref_ts +
                as.difftime(request$relative_view_weeks_after * 7, units = "days")

            trace_mode <- if (
                param %in% c("snow water eq (survey)", "snow depth (survey)")
            ) {
                "lines+markers"
            } else {
                "lines"
            }

            mode <- request$overview_mode %||% "historical_median"

            # Daily median for the selected norms period, one query for every
            # station. Keyed by the same 365-day day-of-year as the SQL (Feb 29
            # folds into Mar 1 in leap years).
            daily_median <- NULL
            if (identical(mode, "historical_median")) {
                pct <- tryCatch(
                    get_daily_percentiles(
                        location_codes = request$station_codes,
                        parameter = param,
                        con = con,
                        historical_start_year = request$historical_start_year,
                        historical_end_year = request$historical_end_year,
                        precip_accumulation = request$precip_accumulation
                    ),
                    error = function(e) data.frame()
                )
                if (!is.null(pct) && nrow(pct) > 0) {
                    pct <- as.data.frame(pct, stringsAsFactors = FALSE)
                    pct <- pct[!is.na(pct$p50), , drop = FALSE]
                    daily_median <- stats::setNames(
                        as.numeric(pct$p50),
                        paste(pct$location_code, as.integer(pct$doy))
                    )
                }
            }
            day_of_year_365 <- function(datetime) {
                dt <- as.POSIXlt(datetime, tz = plot_tz)
                year <- dt$year + 1900L
                leap <- (year %% 4L == 0L & year %% 100L != 0L) |
                    year %% 400L == 0L
                dt$yday + 1L - as.integer(leap & dt$mon > 1L)
            }

            p <- plotly::plot_ly()
            n_traces <- 0L
            n_without_norms <- 0L
            for (i in seq_along(request$station_codes)) {
                d <- tryCatch(
                    fetch_series(request$station_codes[[i]], param),
                    error = function(e) NULL
                )
                if (is.null(d) || nrow(d) == 0) {
                    next
                }
                d <- as.data.frame(d, stringsAsFactors = FALSE)
                d <- d[
                    !is.na(d$value) &
                        d$datetime >= view_x_min &
                        d$datetime <= ref_ts,
                    ,
                    drop = FALSE
                ]
                if (nrow(d) == 0) {
                    next
                }
                d <- d[order(d$datetime), , drop = FALSE]
                code <- request$station_codes[[i]]
                y <- d$value
                if (identical(mode, "window_median")) {
                    y <- y - stats::median(y, na.rm = TRUE)
                } else if (identical(mode, "historical_median")) {
                    ref <- if (is.null(daily_median)) {
                        rep(NA_real_, length(y))
                    } else {
                        unname(daily_median[
                            paste(code, day_of_year_365(d$datetime))
                        ])
                    }
                    y <- y - ref
                    if (all(is.na(y))) {
                        n_without_norms <- n_without_norms + 1L
                        next
                    }
                }
                label <- request$station_labels[[i]]
                p <- plotly::add_trace(
                    p,
                    x = d$datetime,
                    y = y,
                    type = "scatter",
                    mode = trace_mode,
                    name = label,
                    hovertemplate = paste0(
                        label,
                        "<br>%{x|%Y-%m-%d %H:%M}<br>",
                        if (identical(mode, "observed")) "%{y:.3f}" else "%{y:+.3f}",
                        "<extra></extra>"
                    )
                )
                n_traces <- n_traces + 1L
            }

            if (n_traces == 0L) {
                return(
                    empty_plotly_widget(
                        annotations = list(list(
                            text = tr(
                                "flood_plot_no_selected_data",
                                language$language
                            ),
                            x = 0.5,
                            y = 0.5,
                            xref = "paper",
                            yref = "paper",
                            showarrow = FALSE
                        ))
                    ) %>%
                        plotly::layout(
                            xaxis = list(visible = FALSE),
                            yaxis = list(visible = FALSE)
                        )
                )
            }

            t0 <- format(ref_ts, "%Y-%m-%d %H:%M:%S")
            base_title <- parameter_axis_title(
                param,
                precip_accumulation = request$precip_accumulation
            )
            norms_label <- if (
                is.null(request$historical_start_year) ||
                    is.na(request$historical_start_year)
            ) {
                "entire record"
            } else {
                sprintf(
                    "%s\u2013%s",
                    request$historical_start_year,
                    request$historical_end_year
                )
            }
            y_axis_title <- switch(
                mode,
                historical_median = paste0(
                    base_title,
                    "<br>minus daily median (",
                    norms_label,
                    ")"
                ),
                window_median = paste0(base_title, "<br>minus window median"),
                base_title
            )
            title_text <- as.character(request$community)
            if (n_without_norms > 0L) {
                title_text <- paste0(
                    title_text,
                    sprintf(
                        "<br><span style='font-size:11px;color:#64748b'>%d station%s without a daily median not shown</span>",
                        n_without_norms,
                        if (n_without_norms == 1L) "" else "s"
                    )
                )
            }
            shapes <- list(list(
                type = "line",
                xref = "x",
                yref = "paper",
                x0 = t0,
                x1 = t0,
                y0 = 0,
                y1 = 1,
                line = list(color = "#b91c1c", width = 1.5, dash = "dash")
            ))
            if (!identical(mode, "observed")) {
                shapes[[2]] <- list(
                    type = "line",
                    xref = "paper",
                    yref = "y",
                    x0 = 0,
                    x1 = 1,
                    y0 = 0,
                    y1 = 0,
                    line = list(color = "#475569", width = 1)
                )
            }
            p %>%
                plotly::layout(
                    title = list(
                        text = title_text,
                        x = 0.01,
                        xanchor = "left"
                    ),
                    xaxis = list(
                        title = "",
                        range = list(
                            format(view_x_min, "%Y-%m-%d %H:%M:%S"),
                            format(view_x_max, "%Y-%m-%d %H:%M:%S")
                        )
                    ),
                    yaxis = list(
                        title = y_axis_title,
                        zeroline = FALSE
                    ),
                    showlegend = TRUE,
                    legend = list(
                        orientation = "h",
                        y = -0.1,
                        font = list(size = 10)
                    ),
                    shapes = shapes,
                    margin = list(l = 60, r = 30, t = 60, b = 40)
                )
        }

        shiny::observeEvent(
            input$create_plot,
            {
                station_plot_trace_label_annotations(NULL)
                create_plot_pending(TRUE)
            },
            ignoreInit = TRUE
        )

        shiny::observe({
            if (!isTRUE(create_plot_pending())) {
                return()
            }

            safe_summary_data()

            request <- current_station_plot_request()

            if (
                is.null(request) ||
                    !nzchar(request$primary_station_code %||% "")
            ) {
                create_plot_pending(FALSE)
                return()
            }

            station_plot_request(request)
            create_plot_pending(FALSE)
        })

        # Auto-refresh the stored request when soft inputs change (no need
        # to hit Create Plot again for these).
        # NOTE: show_legend is intentionally excluded here, it is handled
        # via plotlyProxy (relayout) so the plot is never re-rendered just
        # because the legend is toggled.
        shiny::observe({
            # Take a reactive dependency on each soft input.
            prim_yrs <- input$primary_historical_years
            sec_yrs <- input$secondary_historical_years
            norm_years <- historical_norm_range()

            stored <- station_plot_request()
            if (is.null(stored)) {
                return()
            }

            updated <- stored
            updated$primary_historical_years <-
                normalize_selected_historical_years(prim_yrs)
            updated$historical_start_year <- norm_years$start
            updated$historical_end_year <- norm_years$end

            # Only carry secondary historical years when a full,
            # eligible secondary selection exists.
            if (isTRUE(stored$has_valid_secondary_selection)) {
                updated$secondary_historical_years <-
                    normalize_selected_historical_years(sec_yrs)
            } else {
                updated$secondary_historical_years <- NULL
            }

            if (isTRUE(identical(updated, stored))) {
                return()
            }

            station_plot_request(updated)
        })

        # Toggle trace labels in-place without rebuilding the plot.
        shiny::observeEvent(
            input$station_plot_label_traces,
            {
                shiny::req(!is.null(station_plot_request()))
                show_labels <- isTRUE(input$station_plot_label_traces)
                annotations <- station_plot_trace_label_annotations()
                payload <- if (show_labels && !is.null(annotations)) {
                    annotations
                } else {
                    list()
                }

                plotly::plotlyProxy("station_plot", session) %>%
                    plotly::plotlyProxyInvoke(
                        "relayout",
                        list(annotations = payload)
                    )
            },
            ignoreInit = TRUE
        )

        station_plot_is_stale <- shiny::reactive({
            raw_current_request <- current_station_plot_request()
            raw_stored_request <- station_plot_request()
            current_request <- normalize_plot_request(raw_current_request)
            stored_request <- normalize_plot_request(raw_stored_request)

            # Secondary choices only make the plot stale once a complete,
            # eligible parameter-station pair has been selected.
            if (!isTRUE(raw_current_request$has_valid_secondary_selection)) {
                current_request <- strip_secondary_selection_from_request(
                    current_request
                )
                stored_request <- strip_secondary_selection_from_request(
                    stored_request
                )
            }

            !is.null(current_request) &&
                !is.null(stored_request) &&
                !isTRUE(identical(current_request, stored_request))
        })

        output$station_plot_title <- shiny::renderText({
            tr("flood_station_plot_title", language$language)
        })

        # Push showlegend into the live Plotly widget without re-rendering.
        shiny::observe({
            shiny::req(!is.null(station_plot_request()))
            show <- isTRUE(input$station_plot_show_legend)
            plotly::plotlyProxy("station_plot", session) %>%
                plotly::plotlyProxyInvoke(
                    "relayout",
                    list(showlegend = show)
                )
        })

        # Push x-axis right limit dynamically when relative_view_weeks_after
        # changes, without triggering a full plot re-render.
        shiny::observe({
            request <- station_plot_request()
            shiny::req(!is.null(request))
            after_weeks <- normalize_relative_view_weeks(
                input$relative_view_weeks_after,
                4L
            )
            plot_tz_label <- "Etc/GMT+7"
            plot_ref_ts <- suppressWarnings(as.POSIXct(
                request$reference_time,
                tz = plot_tz_label
            ))
            if (is.null(plot_ref_ts) || is.na(plot_ref_ts)) {
                plot_ref_ts <- as.POSIXct(
                    format(Sys.time(), tz = plot_tz_label),
                    tz = plot_tz_label
                )
            }
            attr(plot_ref_ts, "tzone") <- plot_tz_label
            before_weeks <- normalize_relative_view_weeks(
                request$relative_view_weeks_before,
                4L
            )
            new_x_min <- format(
                plot_ref_ts - as.difftime(before_weeks * 7, units = "days"),
                "%Y-%m-%d %H:%M:%S"
            )
            new_x_max <- format(
                plot_ref_ts + as.difftime(after_weeks * 7, units = "days"),
                "%Y-%m-%d %H:%M:%S"
            )
            plotly::plotlyProxy("station_plot", session) %>%
                plotly::plotlyProxyInvoke(
                    "relayout",
                    list(xaxis = list(range = list(new_x_min, new_x_max)))
                )
        })

        output$station_plot_stale_banner <- shiny::renderUI({
            if (!isTRUE(station_plot_is_stale())) {
                return(NULL)
            }

            shiny::tags$div(
                class = "station-plot-stale-banner",
                tr("flood_plot_stale", language$language)
            )
        })

        output$station_plot <- plotly::renderPlotly({
            request <- station_plot_request()
            overview_mode <- is.null(request)
            if (overview_mode) {
                request <- community_overview_request()
            }
            if (is.null(request)) {
                return(
                    empty_plotly_widget(
                        annotations = list(list(
                            text = tr("flood_plot_choose", language$language),
                            x = 0.5,
                            y = 0.5,
                            xref = "paper",
                            yref = "paper",
                            showarrow = FALSE
                        ))
                    ) %>%
                        plotly::layout(
                            xaxis = list(visible = FALSE),
                            yaxis = list(visible = FALSE)
                        )
                )
            }

            code <- request$primary_station_code
            param <- request$parameter
            sec_code <- request$secondary_station_code
            sec_param <- request$secondary_parameter

            derived_parameters <- c(
                "FDD",
                "DDT",
                "precipitation (1wk)"
            )

            snow_survey_params_local <- c(
                "snow water eq (survey)",
                "snow depth (survey)"
            )

            # Compute before the fetch so fetch_plot_series can use it as a
            # closure variable.  The later assignment (used for view_x_min)
            # will produce the same value.
            rel_weeks_before <- normalize_relative_view_weeks(
                request$relative_view_weeks_before,
                4L
            )

            fetch_plot_series <- function(
                location_code,
                parameter_name,
                history_days_override = NULL
            ) {
                if (parameter_name %in% derived_parameters) {
                    derived_series <- if (parameter_name %in% c("FDD", "DDT")) {
                        NULL
                    } else {
                        tryCatch(
                            get_station_timeseries(
                                location_code = location_code,
                                parameter = parameter_name,
                                reference_time = request$reference_time,
                                load_entire_record = FALSE,
                                con = con,
                                precip_accumulation = request$precip_accumulation
                            ),
                            error = function(e) NULL
                        )
                    }
                    if (
                        !(parameter_name %in% c("FDD", "DDT")) ||
                            (!is.null(derived_series) &&
                                nrow(derived_series) > 0)
                    ) {
                        return(derived_series)
                    }

                    # Some meteorological stations only expose a daily
                    # temperature aggregation that the derived-series query
                    # cannot resolve. Calculate the degree-day trace from the
                    # already-supported temperature loader in that case.
                    temperature_series <- fetch_plot_series(
                        location_code,
                        "temperature, air",
                        history_days_override = 370L
                    )
                    if (
                        is.null(temperature_series) ||
                            nrow(temperature_series) == 0
                    ) {
                        return(temperature_series)
                    }

                    temperature_series$date <- as.Date(
                        temperature_series$datetime,
                        tz = "Etc/GMT+7"
                    )
                    daily_temperature <- stats::aggregate(
                        value ~ date,
                        data = temperature_series,
                        FUN = mean,
                        na.rm = TRUE
                    )
                    daily_temperature <- daily_temperature[
                        order(daily_temperature$date),
                        ,
                        drop = FALSE
                    ]
                    month <- as.integer(format(daily_temperature$date, "%m"))
                    year <- as.integer(format(daily_temperature$date, "%Y"))
                    season_start_month <- if (
                        identical(parameter_name, "FDD")
                    ) {
                        10L
                    } else {
                        4L
                    }
                    daily_temperature$season <- ifelse(
                        month >= season_start_month,
                        year,
                        year - 1L
                    )
                    contribution <- if (identical(parameter_name, "FDD")) {
                        pmax(-daily_temperature$value, 0)
                    } else {
                        pmax(daily_temperature$value, 0)
                    }
                    daily_temperature$value <- ave(
                        contribution,
                        daily_temperature$season,
                        FUN = cumsum
                    )
                    daily_temperature$datetime <- as.POSIXct(
                        daily_temperature$date,
                        tz = "Etc/GMT+7"
                    )
                    daily_temperature$trace_source <- "observed"
                    return(daily_temperature[, c(
                        "datetime",
                        "value",
                        "trace_source"
                    )])
                }

                if (identical(parameter_name, "temperature, air")) {
                    code_sql <- DBI::dbQuoteString(con, location_code)
                    aggregation_sql <- DBI::dbQuoteString(
                        con,
                        daily_temperature_aggregation_name()
                    )
                    history_days <- max(
                        suppressWarnings(as.integer(
                            history_days_override %||%
                                (rel_weeks_before * 7L)
                        )),
                        1L
                    )
                    reference_date_sql <- paste0(
                        "'",
                        format(
                            as.POSIXct(request$reference_time),
                            "%Y-%m-%d"
                        ),
                        "'::date"
                    )

                    d <- tryCatch(
                        YGwater::dbGetQueryDT(
                            sprintf(
                                paste(
                                    "WITH candidates AS (",
                                    "    SELECT ts.timeseries_id,",
                                    "        CASE WHEN a.aggregation_type = %s THEN 1",
                                    "             WHEN LOWER(a.aggregation_type) IN ('average', 'mean') THEN 2",
                                    "             ELSE 3 END AS aggregation_priority,",
                                    "        latest.date AS latest_date",
                                    "    FROM timeseries ts",
                                    "    JOIN parameters p ON p.parameter_id = ts.parameter_id",
                                    "    JOIN aggregation_types a ON a.aggregation_type_id = ts.aggregation_type_id",
                                    "    JOIN locations l ON l.location_id = ts.location_id",
                                    "    JOIN LATERAL (",
                                    "        SELECT date FROM measurements_calculated_daily",
                                    "        WHERE timeseries_id = ts.timeseries_id AND value IS NOT NULL",
                                    paste0(
                                        "          AND date <= ",
                                        reference_date_sql
                                    ),
                                    "        ORDER BY date DESC LIMIT 1",
                                    "    ) latest ON TRUE",
                                    "    WHERE l.location_code = %s AND p.param_name = 'temperature, air'",
                                    "), best AS (",
                                    "    SELECT timeseries_id, latest_date FROM candidates",
                                    "    ORDER BY latest_date DESC, aggregation_priority, timeseries_id LIMIT 1",
                                    ")",
                                    "SELECT mcd.date::timestamp AS datetime, mcd.value AS value",
                                    "FROM best b",
                                    "JOIN measurements_calculated_daily mcd ON mcd.timeseries_id = b.timeseries_id",
                                    "WHERE mcd.date >= b.latest_date - %s",
                                    "  AND mcd.date <= b.latest_date AND mcd.value IS NOT NULL",
                                    "ORDER BY 1"
                                ),
                                aggregation_sql,
                                code_sql,
                                history_days
                            ),
                            con = con
                        ),
                        error = function(e) NULL
                    )

                    if (!is.null(d) && nrow(d) > 0) {
                        d <- interpret_loaded_times_as_local(
                            d,
                            time_columns = "datetime"
                        )
                    }

                    return(d)
                }

                # Discrete snow survey data: query samples/discrete.results.
                if (parameter_name %in% snow_survey_params_local) {
                    code_sql <- DBI::dbQuoteString(con, location_code)
                    param_sql <- DBI::dbQuoteString(
                        con,
                        parameter_query_name(parameter_name)
                    )
                    return(tryCatch(
                        interpret_loaded_times_as_local(
                            YGwater::dbGetQueryDT(
                                sprintf(
                                    paste(
                                        "SELECT s.target_datetime AS datetime,",
                                        "  dr.result AS value",
                                        "FROM samples s",
                                        "JOIN discrete.results dr",
                                        "  ON dr.sample_id = s.sample_id",
                                        "JOIN parameters p",
                                        "  ON p.parameter_id = dr.parameter_id",
                                        "JOIN locations l",
                                        "  ON l.location_id = s.location_id",
                                        "WHERE l.location_code = %s",
                                        "  AND p.param_name = %s",
                                        "  AND dr.result IS NOT NULL",
                                        "  AND s.target_datetime IS NOT NULL",
                                        "  AND s.target_datetime >= NOW() - INTERVAL '1 year'",
                                        "ORDER BY s.target_datetime"
                                    ),
                                    code_sql,
                                    param_sql
                                ),
                                con = con
                            ),
                            time_columns = "datetime"
                        ),
                        error = function(e) NULL
                    ))
                }

                code_sql <- DBI::dbQuoteString(con, location_code)
                param_sql <- DBI::dbQuoteString(
                    con,
                    parameter_query_name(parameter_name)
                )

                history_interval <- if (
                    identical(parameter_name, "water flow")
                ) {
                    "6 months"
                } else {
                    "30 days"
                }
                history_days <- if (identical(parameter_name, "water flow")) {
                    183L
                } else {
                    30L
                }
                # Override with the user-selected lookback window.
                history_days_load <- rel_weeks_before * 7L
                if (history_days_load > 0L) {
                    history_interval <- paste(history_days_load, "days")
                    history_days <- history_days_load
                }

                d <- tryCatch(
                    YGwater::dbGetQueryDT(
                        sprintf(
                            paste(
                                "SELECT",
                                "  DATE_TRUNC('hour', mc.datetime) +",
                                "    (FLOOR(EXTRACT(MINUTE FROM mc.datetime) / 15) * 15 || ' minutes')::interval AS datetime,",
                                "  AVG(mc.value) AS value",
                                "FROM measurements_continuous mc",
                                "JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                                "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                                "JOIN locations l ON l.location_id = ts.location_id",
                                "WHERE l.location_code = %s",
                                "  AND p.param_name = %s",
                                "  AND mc.datetime >= NOW() - INTERVAL '%s'",
                                "  AND mc.datetime <= NOW()",
                                "  AND mc.value IS NOT NULL",
                                "GROUP BY 1",
                                "ORDER BY 1"
                            ),
                            code_sql,
                            param_sql,
                            history_interval
                        ),
                        con = con
                    ),
                    error = function(e) NULL
                )

                if (is.null(d) || nrow(d) == 0) {
                    d <- tryCatch(
                        YGwater::dbGetQueryDT(
                            sprintf(
                                paste(
                                    "SELECT mcd.date::timestamp AS datetime, mcd.value",
                                    "FROM measurements_calculated_daily mcd",
                                    "JOIN timeseries ts ON ts.timeseries_id = mcd.timeseries_id",
                                    "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                                    "JOIN locations l ON l.location_id = ts.location_id",
                                    "WHERE l.location_code = %s",
                                    "  AND p.param_name = %s",
                                    "  AND mcd.date >= CURRENT_DATE - %s",
                                    "  AND mcd.value IS NOT NULL",
                                    "ORDER BY 1"
                                ),
                                code_sql,
                                param_sql,
                                history_days
                            ),
                            con = con
                        ),
                        error = function(e) NULL
                    )
                }

                if (!is.null(d) && nrow(d) > 0) {
                    d <- interpret_loaded_times_as_local(
                        d,
                        time_columns = "datetime"
                    )
                }
                d
            }

            fetch_temperature_instantaneous_series <- function(location_code) {
                code_sql <- DBI::dbQuoteString(con, location_code)
                history_days <- max(rel_weeks_before * 7L, 1L)

                d <- tryCatch(
                    YGwater::dbGetQueryDT(
                        sprintf(
                            paste(
                                "SELECT mc.datetime AS datetime, mc.value AS value",
                                "FROM measurements_continuous mc",
                                "JOIN timeseries ts ON ts.timeseries_id = mc.timeseries_id",
                                "JOIN parameters p ON p.parameter_id = ts.parameter_id",
                                "JOIN locations l ON l.location_id = ts.location_id",
                                "WHERE l.location_code = %s",
                                "  AND p.param_name = 'temperature, air'",
                                "  AND mc.datetime >= NOW() - INTERVAL '%s days'",
                                "  AND mc.datetime <= NOW()",
                                "  AND mc.value IS NOT NULL",
                                "ORDER BY 1"
                            ),
                            code_sql,
                            history_days
                        ),
                        con = con
                    ),
                    error = function(e) NULL
                )

                if (!is.null(d) && nrow(d) > 0) {
                    d <- interpret_loaded_times_as_local(
                        d,
                        time_columns = "datetime"
                    )
                }

                d
            }

            if (overview_mode) {
                return(build_community_overview_plot(request, fetch_plot_series))
            }

            dat <- fetch_plot_series(code, param)
            temp_inst_dat <- NULL
            if (identical(param, "temperature, air")) {
                temp_inst_dat <- fetch_temperature_instantaneous_series(code)
            }

            if (is.null(dat) || nrow(dat) == 0) {
                return(
                    empty_plotly_widget(
                        annotations = list(list(
                            text = tr(
                                "flood_plot_no_selected_data",
                                language$language
                            ),
                            x = 0.5,
                            y = 0.5,
                            xref = "paper",
                            yref = "paper",
                            showarrow = FALSE
                        ))
                    ) %>%
                        plotly::layout(
                            xaxis = list(visible = FALSE),
                            yaxis = list(visible = FALSE)
                        )
                )
            }

            y_title <- parameter_axis_title(
                param,
                precip_accumulation = request$precip_accumulation
            )

            is_survey_param <- param %in%
                c(
                    "snow water eq (survey)",
                    "snow depth (survey)"
                )

            include_percentiles <- param %in%
                c(
                    "water flow",
                    "water level",
                    "precipitation (1wk)",
                    "temperature, air",
                    "FDD",
                    "DDT",
                    "snow water equivalent",
                    "snow depth",
                    "snow water eq (pillow)",
                    "snow depth (pillow)",
                    "snow water eq (survey)",
                    "snow depth (survey)"
                )

            p <- plotly::plot_ly(type = "scatter", mode = "lines")
            primary_pct_plot <- data.frame()

            if (isTRUE(include_percentiles)) {
                pct <- tryCatch(
                    get_daily_percentiles(
                        location_codes = c(code),
                        parameter = param,
                        con = con,
                        historical_start_year = request$historical_start_year %||%
                            1990L,
                        historical_end_year = request$historical_end_year %||%
                            2020L,
                        precip_accumulation = request$precip_accumulation
                    ),
                    error = function(e) data.frame()
                )

                if (!is.null(pct) && nrow(pct) > 0) {
                    pct <- pct[pct$location_code == code, , drop = FALSE]
                }

                if (!is.null(pct) && nrow(pct) > 0) {
                    pct <- as.data.frame(pct, stringsAsFactors = FALSE)
                    dat <- as.data.frame(dat, stringsAsFactors = FALSE)

                    plot_timezone <- attr(dat$datetime, "tzone")
                    if (
                        length(plot_timezone) == 0 ||
                            is.na(plot_timezone[[1]]) ||
                            !nzchar(plot_timezone[[1]])
                    ) {
                        plot_timezone <- "Etc/GMT+7"
                    } else {
                        plot_timezone <- plot_timezone[[1]]
                    }

                    reference_ts <- suppressWarnings(as.POSIXct(
                        request$reference_time,
                        tz = plot_timezone
                    ))
                    if (is.na(reference_ts)) {
                        reference_ts <- as.POSIXct(
                            Sys.time(),
                            tz = plot_timezone
                        )
                    }

                    latest_observation <- suppressWarnings(max(
                        dat$datetime,
                        na.rm = TRUE
                    ))
                    if (
                        is.finite(latest_observation) &&
                            latest_observation <
                                reference_ts - as.difftime(1, units = "days")
                    ) {
                        # Keep climatology bands in the same calendar year as
                        # a stale station's trace.
                        reference_ts <- structure(
                            latest_observation,
                            tzone = plot_timezone
                        )
                    }

                    ref_year <- suppressWarnings(as.integer(format(
                        reference_ts,
                        "%Y",
                        tz = plot_timezone
                    )))
                    if (is.na(ref_year)) {
                        ref_year <- as.integer(format(
                            Sys.time(),
                            "%Y",
                            tz = plot_timezone
                        ))
                    }

                    pct_bands <- c(
                        "p0",
                        "p10",
                        "p25",
                        "p50",
                        "p75",
                        "p90",
                        "p100"
                    )

                    pct_lookup <- pct[, c(
                        "location_code",
                        "doy",
                        "n_values",
                        pct_bands
                    )]
                    pct_lookup <- as.data.frame(
                        pct_lookup,
                        stringsAsFactors = FALSE
                    )
                    pct_lookup <- pct_lookup[
                        !is.na(pct_lookup$doy) &
                            !is.na(pct_lookup$n_values) &
                            pct_lookup$n_values > 0,
                        ,
                        drop = FALSE
                    ]

                    pct_plot <- data.frame()

                    if (is_survey_param) {
                        survey_anchor_dates <- as.POSIXct(
                            sprintf(
                                "%04d-%02d-01",
                                ref_year,
                                c(3L, 4L, 5L)
                            ),
                            tz = plot_timezone
                        )

                        survey_points <- dat[
                            !is.na(dat$datetime),
                            c("datetime"),
                            drop = FALSE
                        ]
                        survey_points$datetime <- as.POSIXct(
                            as.Date(survey_points$datetime, tz = plot_timezone),
                            tz = plot_timezone
                        )
                        survey_points <- rbind(
                            survey_points,
                            data.frame(
                                datetime = survey_anchor_dates,
                                stringsAsFactors = FALSE
                            )
                        )
                        survey_points <- as.data.frame(
                            survey_points,
                            stringsAsFactors = FALSE
                        )
                        survey_points <- survey_points[
                            order(survey_points$datetime),
                            ,
                            drop = FALSE
                        ]
                        survey_points <- survey_points[
                            !duplicated(as.Date(
                                survey_points$datetime,
                                tz = plot_timezone
                            )),
                            ,
                            drop = FALSE
                        ]

                        if (nrow(survey_points) > 0 && nrow(pct_lookup) > 0) {
                            sp_years <- as.integer(format(
                                survey_points$datetime,
                                "%Y",
                                tz = plot_timezone
                            ))
                            sp_months <- as.integer(format(
                                survey_points$datetime,
                                "%m",
                                tz = plot_timezone
                            ))
                            sp_days <- as.integer(format(
                                survey_points$datetime,
                                "%d",
                                tz = plot_timezone
                            ))
                            sp_doys <- as.integer(format(
                                survey_points$datetime,
                                "%j",
                                tz = plot_timezone
                            ))
                            sp_is_leap <- (sp_years %% 4 == 0 &
                                sp_years %% 100 != 0) |
                                (sp_years %% 400 == 0)

                            survey_points$doy <- ifelse(
                                sp_months > 2 & sp_is_leap,
                                sp_doys - 1L,
                                sp_doys
                            )
                            survey_points$doy[
                                sp_months == 2 & sp_days == 29
                            ] <- NA_integer_

                            pct_key <- paste(
                                pct_lookup$location_code,
                                pct_lookup$doy
                            )
                            sample_key <- paste(
                                rep(code, nrow(survey_points)),
                                survey_points$doy
                            )
                            match_idx <- match(sample_key, pct_key)

                            sample_pct <- data.frame(
                                location_code = rep(code, nrow(survey_points)),
                                datetime = survey_points$datetime,
                                doy = survey_points$doy,
                                stringsAsFactors = FALSE
                            )
                            for (col in pct_bands) {
                                sample_pct[[col]] <- pct_lookup[[col]][
                                    match_idx
                                ]
                            }
                            sample_pct <- sample_pct[
                                stats::complete.cases(sample_pct[, c(
                                    "datetime",
                                    pct_bands
                                )]),
                                ,
                                drop = FALSE
                            ]

                            if (nrow(sample_pct) > 0) {
                                pct_plot <- sample_pct
                            }
                        }
                    } else {
                        pct_dates <- seq(
                            as.Date(sprintf("%d-01-01", ref_year - 1L)),
                            as.Date(sprintf("%d-12-31", ref_year + 1L)),
                            by = "day"
                        )

                        pct_years <- as.integer(format(pct_dates, "%Y"))
                        pct_months <- as.integer(format(pct_dates, "%m"))
                        pct_days <- as.integer(format(pct_dates, "%d"))
                        pct_doys <- as.integer(format(pct_dates, "%j"))
                        pct_is_leap <- (pct_years %% 4 == 0 &
                            pct_years %% 100 != 0) |
                            (pct_years %% 400 == 0)

                        # A daily percentile represents the full local day.
                        # Anchor it at noon so it aligns with the sub-daily
                        # flow trace instead of appearing half a day early.
                        pct_plot <- data.frame(
                            location_code = code,
                            datetime = as.POSIXct(
                                pct_dates,
                                tz = plot_timezone
                            ) +
                                as.difftime(12, units = "hours"),
                            doy = ifelse(
                                pct_months > 2 & pct_is_leap,
                                pct_doys - 1L,
                                pct_doys
                            ),
                            stringsAsFactors = FALSE
                        )
                        pct_plot$is_feb29 <-
                            pct_months == 2 & pct_days == 29

                        pct_key <- paste(
                            pct_lookup$location_code,
                            pct_lookup$doy
                        )
                        plot_key <- paste(pct_plot$location_code, pct_plot$doy)
                        match_idx <- match(plot_key, pct_key)
                        for (col in pct_bands) {
                            pct_plot[[col]] <- pct_lookup[[col]][match_idx]
                        }

                        # Percentile queries exclude Feb 29 from DB; for leap
                        # years, synthesize Feb 29 from Feb 28 and Mar 1 bands.
                        feb29_rows <- which(pct_plot$is_feb29)
                        if (length(feb29_rows) > 0) {
                            feb28_key <- paste(code, 59L)
                            mar01_key <- paste(code, 60L)
                            feb28_idx <- match(feb28_key, pct_key)
                            mar01_idx <- match(mar01_key, pct_key)

                            for (col in pct_bands) {
                                v0 <- pct_lookup[[col]][feb28_idx]
                                v1 <- pct_lookup[[col]][mar01_idx]
                                if (is.finite(v0) && is.finite(v1)) {
                                    pct_plot[feb29_rows, col] <- (v0 + v1) / 2
                                }
                            }
                        }

                        pct_plot$is_feb29 <- NULL
                    }

                    pct_plot <- pct_plot[
                        stats::complete.cases(pct_plot[, c(
                            "datetime",
                            pct_bands
                        )]),
                        ,
                        drop = FALSE
                    ]
                    pct_plot <- pct_plot[
                        order(pct_plot$datetime),
                        ,
                        drop = FALSE
                    ]
                    if (nrow(pct_plot) > 0) {
                        primary_pct_plot <- pct_plot
                    }
                    if (nrow(pct_plot) > 0) {
                        if (is_survey_param) {
                            band_specs <- list(
                                list(
                                    ymin = "p0",
                                    ymax = "p10",
                                    name = "P0-P10",
                                    rank = 80,
                                    color = "rgba(127, 29, 29, 0.3)"
                                ),
                                list(
                                    ymin = "p10",
                                    ymax = "p25",
                                    name = "P10-P25",
                                    rank = 70,
                                    color = "rgba(180, 83, 9, 0.3)"
                                ),
                                list(
                                    ymin = "p25",
                                    ymax = "p50",
                                    name = "P25-P50",
                                    rank = 60,
                                    color = "rgba(245, 158, 11, 0.3)"
                                ),
                                list(
                                    ymin = "p50",
                                    ymax = "p75",
                                    name = "P50-P75",
                                    rank = 50,
                                    color = "rgba(163, 230, 53, 0.3)"
                                ),
                                list(
                                    ymin = "p75",
                                    ymax = "p90",
                                    name = "P75-P90",
                                    rank = 40,
                                    color = "rgba(34, 197, 94, 0.3)"
                                ),
                                list(
                                    ymin = "p90",
                                    ymax = "p100",
                                    name = "P90-P100",
                                    rank = 30,
                                    color = "rgba(15, 118, 110, 0.3)"
                                )
                            )

                            for (.i in seq_len(nrow(pct_plot))) {
                                box_start <- pct_plot$datetime[[.i]]
                                box_end <- box_start +
                                    as.difftime(28, units = "days")
                                for (.band in band_specs) {
                                    y0 <- pct_plot[[.band$ymin]][[.i]]
                                    y1 <- pct_plot[[.band$ymax]][[.i]]
                                    if (!is.finite(y0) || !is.finite(y1)) {
                                        next
                                    }
                                    ribbon_box <- data.frame(
                                        datetime = c(box_start, box_end),
                                        ymin = c(y0, y0),
                                        ymax = c(y1, y1),
                                        band_low = c(y0, y0),
                                        band_high = c(y1, y1),
                                        stringsAsFactors = FALSE
                                    )
                                    p <- p %>%
                                        plotly::add_ribbons(
                                            data = ribbon_box,
                                            x = ~datetime,
                                            ymin = ~ymin,
                                            ymax = ~ymax,
                                            yaxis = "y",
                                            name = .band$name,
                                            legendrank = .band$rank,
                                            customdata = ~ paste0(
                                                paste0(
                                                    tr(
                                                        "flood_low_label",
                                                        language$language
                                                    ),
                                                    ": "
                                                ),
                                                formatC(
                                                    band_low,
                                                    format = "f",
                                                    digits = 3
                                                ),
                                                paste0(
                                                    "<br>",
                                                    tr(
                                                        "flood_high_label",
                                                        language$language
                                                    ),
                                                    ": "
                                                ),
                                                formatC(
                                                    band_high,
                                                    format = "f",
                                                    digits = 3
                                                )
                                            ),
                                            hovertemplate = paste0(
                                                .band$name,
                                                "<br>%{customdata}<extra></extra>"
                                            ),
                                            fillcolor = .band$color,
                                            line = list(color = "transparent"),
                                            connectgaps = FALSE,
                                            showlegend = FALSE,
                                            inherit = FALSE
                                        )
                                }
                            }
                        } else {
                            p <- p %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p0,
                                    ymax = ~p10,
                                    yaxis = "y",
                                    name = "P0-P10",
                                    legendrank = 80,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p0, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p10, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P0-P10<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(127, 29, 29, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                ) %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p10,
                                    ymax = ~p25,
                                    yaxis = "y",
                                    name = "P10-P25",
                                    legendrank = 70,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p10, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p25, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P10-P25<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(180, 83, 9, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                ) %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p25,
                                    ymax = ~p50,
                                    yaxis = "y",
                                    name = "P25-P50",
                                    legendrank = 60,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p25, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p50, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P25-P50<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(245, 158, 11, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                ) %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p50,
                                    ymax = ~p75,
                                    yaxis = "y",
                                    name = "P50-P75",
                                    legendrank = 50,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p50, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p75, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P50-P75<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(163, 230, 53, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                ) %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p75,
                                    ymax = ~p90,
                                    yaxis = "y",
                                    name = "P75-P90",
                                    legendrank = 40,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p75, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p90, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P75-P90<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(34, 197, 94, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                ) %>%
                                plotly::add_ribbons(
                                    data = pct_plot,
                                    x = ~datetime,
                                    ymin = ~p90,
                                    ymax = ~p100,
                                    yaxis = "y",
                                    name = "P90-P100",
                                    legendrank = 30,
                                    customdata = ~ paste0(
                                        paste0(
                                            tr(
                                                "flood_low_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p90, format = "f", digits = 3),
                                        paste0(
                                            "<br>",
                                            tr(
                                                "flood_high_label",
                                                language$language
                                            ),
                                            ": "
                                        ),
                                        formatC(p100, format = "f", digits = 3)
                                    ),
                                    hovertemplate = "P90-P100<br>%{customdata}<extra></extra>",
                                    fillcolor = "rgba(15, 118, 110, 0.3)",
                                    line = list(color = "transparent"),
                                    connectgaps = FALSE,
                                    inherit = FALSE
                                )
                        }
                    }
                }
            }

            p <- if (is_survey_param) {
                dat$datetime_end <- dat$datetime +
                    as.difftime(28, units = "days")
                p %>%
                    plotly::add_segments(
                        data = dat,
                        x = ~datetime,
                        xend = ~datetime_end,
                        y = ~value,
                        yend = ~value,
                        yaxis = "y",
                        name = param,
                        line = list(color = "#2563eb", width = 3),
                        hovertemplate = paste0(
                            param,
                            " (",
                            code,
                            "): %{y:.3f}<extra></extra>"
                        ),
                        inherit = FALSE
                    )
            } else {
                p %>%
                    plotly::add_lines(
                        data = dat,
                        x = ~datetime,
                        y = ~value,
                        yaxis = "y",
                        name = if (identical(param, "temperature, air")) {
                            sprintf("%s (daily mean)", param)
                        } else {
                            param
                        },
                        line = list(color = "#2563eb", width = 2),
                        hovertemplate = paste0(
                            if (identical(param, "temperature, air")) {
                                paste0(param, " (daily mean)")
                            } else {
                                param
                            },
                            " (",
                            code,
                            "): %{y:.3f}<extra></extra>"
                        ),
                        inherit = FALSE
                    )
            }

            if (
                identical(param, "temperature, air") &&
                    !is.null(temp_inst_dat) &&
                    nrow(temp_inst_dat) > 0
            ) {
                p <- p %>%
                    plotly::add_lines(
                        data = temp_inst_dat,
                        x = ~datetime,
                        y = ~value,
                        yaxis = "y",
                        name = sprintf("%s (instantaneous)", param),
                        line = list(color = "#1d4ed8", width = 1, dash = "dot"),
                        hovertemplate = paste0(
                            param,
                            " (instantaneous) (",
                            code,
                            "): %{y:.3f}<extra></extra>"
                        ),
                        inherit = FALSE
                    )
            }

            has_secondary_trace <- FALSE
            sec_dat <- NULL
            sec_temp_inst_dat <- NULL

            if (
                !is.null(sec_code) &&
                    nzchar(sec_code) &&
                    !identical(sec_code, code) &&
                    !is.null(sec_param) &&
                    nzchar(sec_param)
            ) {
                sec_dat <- fetch_plot_series(sec_code, sec_param)
                if (!is.null(sec_dat) && nrow(sec_dat) > 0) {
                    has_secondary_trace <- TRUE
                    if (identical(sec_param, "temperature, air")) {
                        sec_temp_inst_dat <- fetch_temperature_instantaneous_series(
                            sec_code
                        )
                    }
                    sec_is_survey_param <- sec_param %in%
                        c(
                            "snow water eq (survey)",
                            "snow depth (survey)"
                        )
                    p <- if (sec_is_survey_param) {
                        sec_dat$datetime_end <- sec_dat$datetime +
                            as.difftime(28, units = "days")
                        p %>%
                            plotly::add_segments(
                                data = sec_dat,
                                x = ~datetime,
                                xend = ~datetime_end,
                                y = ~value,
                                yend = ~value,
                                yaxis = "y2",
                                name = sec_param,
                                line = list(color = "#f97316", width = 3),
                                hovertemplate = paste0(
                                    sec_param,
                                    " (",
                                    sec_code,
                                    "): %{y:.3f}<extra></extra>"
                                ),
                                inherit = FALSE
                            )
                    } else {
                        p %>%
                            plotly::add_lines(
                                data = sec_dat,
                                x = ~datetime,
                                y = ~value,
                                yaxis = "y2",
                                name = if (
                                    identical(sec_param, "temperature, air")
                                ) {
                                    sprintf("%s (daily mean)", sec_param)
                                } else {
                                    sec_param
                                },
                                line = list(color = "#f97316", width = 2),
                                hovertemplate = paste0(
                                    if (
                                        identical(sec_param, "temperature, air")
                                    ) {
                                        paste0(sec_param, " (daily mean)")
                                    } else {
                                        sec_param
                                    },
                                    " (",
                                    sec_code,
                                    "): %{y:.3f}<extra></extra>"
                                ),
                                inherit = FALSE
                            )
                    }

                    if (
                        identical(sec_param, "temperature, air") &&
                            !is.null(sec_temp_inst_dat) &&
                            nrow(sec_temp_inst_dat) > 0
                    ) {
                        p <- p %>%
                            plotly::add_lines(
                                data = sec_temp_inst_dat,
                                x = ~datetime,
                                y = ~value,
                                yaxis = "y2",
                                name = sprintf("%s (instantaneous)", sec_param),
                                line = list(
                                    color = "#9a3412",
                                    width = 1,
                                    dash = "dot"
                                ),
                                hovertemplate = paste0(
                                    sec_param,
                                    " (instantaneous) (",
                                    sec_code,
                                    "): %{y:.3f}<extra></extra>"
                                ),
                                inherit = FALSE
                            )
                    }
                }
            }

            # ------------------------------------------------------------------
            # Historical overlay traces (primary station, selected years)
            # ------------------------------------------------------------------
            primary_overlays <- tryCatch(
                get_historical_overlay_timeseries(
                    location_code = code,
                    parameter = param,
                    years = request$primary_historical_years,
                    con = con,
                    reference_time = request$reference_time,
                    precip_accumulation = request$precip_accumulation
                ),
                error = function(e) list()
            )

            show_legend <- FALSE
            trace_label_annotations <- list()

            # Compute view bounds now so label positions can be clamped.
            # Must use "Etc/GMT+7" to match the tzone stamped by
            # get_historical_overlay_timeseries; mixing with "America/Whitehorse"
            # (same offset, different string) triggers the tzone warning.
            plot_tz_label <- "Etc/GMT+7"
            plot_ref_ts <- suppressWarnings(as.POSIXct(
                request$reference_time,
                tz = plot_tz_label
            ))
            if (is.null(plot_ref_ts) || is.na(plot_ref_ts)) {
                plot_ref_ts <- as.POSIXct(
                    format(Sys.time(), tz = plot_tz_label),
                    tz = plot_tz_label
                )
            }
            attr(plot_ref_ts, "tzone") <- plot_tz_label
            t0_ts <- plot_ref_ts

            rel_weeks_before <- normalize_relative_view_weeks(
                request$relative_view_weeks_before,
                4L
            )
            rel_weeks_after <- normalize_relative_view_weeks(
                request$relative_view_weeks_after,
                4L
            )

            latest_data_ts <- suppressWarnings(max(
                dat$datetime,
                na.rm = TRUE
            ))
            if (
                is.finite(latest_data_ts) &&
                    !isTRUE(is_survey_param) &&
                    latest_data_ts <
                        plot_ref_ts -
                            as.difftime(
                                rel_weeks_before * 7,
                                units = "days"
                            )
            ) {
                # For an inactive station, centre the selected record around
                # its latest observation instead of leaving its trace offscreen.
                plot_ref_ts <- structure(latest_data_ts, tzone = plot_tz_label)
            }

            view_x_min <- structure(
                plot_ref_ts - as.difftime(rel_weeks_before * 7, units = "days"),
                tzone = plot_tz_label
            )
            view_x_max <- structure(
                plot_ref_ts + as.difftime(rel_weeks_after * 7, units = "days"),
                tzone = plot_tz_label
            )

            # Dark, visually distinct colours readable against white/light bg.
            dark_overlay_palette <- c(
                "#1b4f9e", # dark blue
                "#a33000", # dark red-orange
                "#1a7a1a", # dark green
                "#7b2fa8", # dark purple
                "#8a6800", # dark gold
                "#0a7a7a", # dark teal
                "#8b1a4a", # dark rose
                "#2c5f2e", # forest green
                "#4b3000", # dark brown
                "#003d6b" # navy
            )

            if (length(primary_overlays) > 0) {
                overlay_years <- names(primary_overlays)
                n_ov <- length(overlay_years)
                overlay_colors <- dark_overlay_palette[
                    ((seq_len(n_ov) - 1L) %% length(dark_overlay_palette)) + 1L
                ]
                for (index in seq_along(overlay_years)) {
                    overlay_series <- primary_overlays[[index]]
                    if (is.null(overlay_series) || nrow(overlay_series) == 0) {
                        next
                    }
                    overlay_year <- overlay_years[[index]]
                    if (is_survey_param) {
                        overlay_series$datetime_end <-
                            overlay_series$datetime +
                            as.difftime(28, units = "days")
                    }
                    p <- if (is_survey_param) {
                        p %>%
                            plotly::add_segments(
                                data = overlay_series,
                                x = ~datetime,
                                xend = ~datetime_end,
                                y = ~value,
                                yend = ~value,
                                yaxis = "y",
                                name = sprintf("%s (%s)", overlay_year, param),
                                legendrank = 15L + index,
                                hovertemplate = paste0(
                                    overlay_year,
                                    ": %{y:.3f}<extra></extra>"
                                ),
                                line = list(
                                    color = overlay_colors[[index]],
                                    width = 2,
                                    dash = "dot"
                                ),
                                inherit = FALSE
                            )
                    } else {
                        p %>%
                            plotly::add_lines(
                                data = overlay_series,
                                x = overlay_series$datetime,
                                y = overlay_series$value,
                                yaxis = "y",
                                name = sprintf("%s (%s)", overlay_year, param),
                                legendrank = 15L + index,
                                hovertemplate = paste0(
                                    overlay_year,
                                    ": %{y:.3f}<extra></extra>"
                                ),
                                line = list(
                                    color = overlay_colors[[index]],
                                    width = 1.5,
                                    dash = "dot"
                                ),
                                inherit = FALSE
                            )
                    }
                    # Use the last point that falls within the visible
                    # window; fall back to the last point in the series.
                    in_view <- overlay_series$datetime >= view_x_min &
                        overlay_series$datetime <= view_x_max
                    cand_series <- if (any(in_view)) {
                        overlay_series[in_view, , drop = FALSE]
                    } else {
                        overlay_series
                    }
                    latest_idx <- which.max(cand_series$datetime)
                    label_x <- cand_series$datetime[[latest_idx]]
                    label_y <- cand_series$value[[latest_idx]]
                    # Clamp x to just inside the right edge of the window.
                    label_x <- min(label_x, view_x_max)
                    if (
                        length(label_x) == 1 &&
                            is.finite(label_x) &&
                            is.finite(label_y)
                    ) {
                        trace_label_annotations <- c(
                            trace_label_annotations,
                            list(list(
                                x = format(
                                    label_x,
                                    "%Y-%m-%d %H:%M:%S"
                                ),
                                y = label_y,
                                xref = "x",
                                yref = "y",
                                text = as.character(overlay_year),
                                showarrow = FALSE,
                                xanchor = "right",
                                yanchor = "middle",
                                font = list(
                                    size = 11,
                                    color = overlay_colors[[index]]
                                ),
                                bgcolor = "rgba(255,255,255,0.7)",
                                bordercolor = overlay_colors[[index]],
                                borderwidth = 1,
                                borderpad = 3
                            ))
                        )
                    }
                }
            }

            if (length(trace_label_annotations) > 1) {
                ann_y <- vapply(
                    trace_label_annotations,
                    function(x) suppressWarnings(as.numeric(x$y)),
                    numeric(1)
                )
                valid_idx <- which(is.finite(ann_y))

                if (length(valid_idx) > 1) {
                    ann_y_valid <- ann_y[valid_idx]
                    y_min_bound <- suppressWarnings(min(
                        c(
                            dat$value,
                            ann_y_valid
                        ),
                        na.rm = TRUE
                    ))
                    y_max_bound <- suppressWarnings(max(
                        c(
                            dat$value,
                            ann_y_valid
                        ),
                        na.rm = TRUE
                    ))

                    if (
                        !is.finite(y_min_bound) ||
                            !is.finite(y_max_bound) ||
                            y_max_bound <= y_min_bound
                    ) {
                        y_min_bound <- min(ann_y_valid, na.rm = TRUE)
                        y_max_bound <- max(ann_y_valid, na.rm = TRUE)
                    }

                    y_span <- y_max_bound - y_min_bound
                    min_sep <- if (is.finite(y_span) && y_span > 0) {
                        0.02 * y_span
                    } else {
                        0.1
                    }

                    ord <- order(ann_y_valid)
                    ann_y_adj <- ann_y_valid

                    for (i in 2:length(ord)) {
                        cur <- ord[[i]]
                        prev <- ord[[i - 1]]
                        if ((ann_y_adj[[cur]] - ann_y_adj[[prev]]) < min_sep) {
                            ann_y_adj[[cur]] <- ann_y_adj[[prev]] + min_sep
                        }
                    }

                    overflow <- max(ann_y_adj, na.rm = TRUE) - y_max_bound
                    if (is.finite(overflow) && overflow > 0) {
                        ann_y_adj <- ann_y_adj - overflow
                    }

                    underflow <- y_min_bound - min(ann_y_adj, na.rm = TRUE)
                    if (is.finite(underflow) && underflow > 0) {
                        ann_y_adj <- ann_y_adj + underflow
                    }

                    for (i in 2:length(ord)) {
                        cur <- ord[[i]]
                        prev <- ord[[i - 1]]
                        if ((ann_y_adj[[cur]] - ann_y_adj[[prev]]) < min_sep) {
                            ann_y_adj[[cur]] <- ann_y_adj[[prev]] + min_sep
                        }
                    }

                    for (i in seq_along(valid_idx)) {
                        trace_label_annotations[[valid_idx[[i]]]]$y <-
                            ann_y_adj[[i]]
                    }
                }
            }

            # ------------------------------------------------------------------
            # Historical overlay traces (secondary station, selected years)
            # ------------------------------------------------------------------
            secondary_years <- normalize_selected_historical_years(
                request$secondary_historical_years
            )
            secondary_overlays <- if (
                isTRUE(request$has_valid_secondary_selection) &&
                    !is.null(sec_code) &&
                    nzchar(sec_code) &&
                    !identical(sec_code, code) &&
                    !is.null(sec_param) &&
                    nzchar(sec_param) &&
                    length(secondary_years) > 0
            ) {
                tryCatch(
                    get_historical_overlay_timeseries(
                        location_code = sec_code,
                        parameter = sec_param,
                        years = secondary_years,
                        con = con,
                        reference_time = request$reference_time,
                        precip_accumulation = request$precip_accumulation
                    ),
                    error = function(e) list()
                )
            } else {
                list()
            }

            if (length(secondary_overlays) > 0) {
                sec_overlay_years <- names(secondary_overlays)
                n_sec_ov <- length(sec_overlay_years)
                sec_overlay_colors <- dark_overlay_palette[
                    ((seq_len(n_sec_ov) - 1L) %% length(dark_overlay_palette)) +
                        1L
                ]
                sec_is_survey_param_ov <- !is.null(sec_param) &&
                    sec_param %in%
                        c(
                            "snow water eq (survey)",
                            "snow depth (survey)"
                        )
                for (index in seq_along(sec_overlay_years)) {
                    sec_ov_series <- secondary_overlays[[index]]
                    if (is.null(sec_ov_series) || nrow(sec_ov_series) == 0) {
                        next
                    }
                    sec_ov_year <- sec_overlay_years[[index]]
                    if (sec_is_survey_param_ov) {
                        sec_ov_series$datetime_end <-
                            sec_ov_series$datetime +
                            as.difftime(28, units = "days")
                    }
                    p <- if (sec_is_survey_param_ov) {
                        p %>%
                            plotly::add_segments(
                                data = sec_ov_series,
                                x = ~datetime,
                                xend = ~datetime_end,
                                y = ~value,
                                yend = ~value,
                                yaxis = "y2",
                                name = sprintf(
                                    "%s (%s)",
                                    sec_ov_year,
                                    sec_param
                                ),
                                legendrank = 100L + index,
                                hovertemplate = paste0(
                                    sec_ov_year,
                                    ": %{y:.3f}<extra></extra>"
                                ),
                                line = list(
                                    color = sec_overlay_colors[[index]],
                                    width = 2,
                                    dash = "dot"
                                ),
                                inherit = FALSE
                            )
                    } else {
                        p %>%
                            plotly::add_lines(
                                data = sec_ov_series,
                                x = sec_ov_series$datetime,
                                y = sec_ov_series$value,
                                yaxis = "y2",
                                name = sprintf(
                                    "%s (%s)",
                                    sec_ov_year,
                                    sec_param
                                ),
                                legendrank = 100L + index,
                                hovertemplate = paste0(
                                    sec_ov_year,
                                    ": %{y:.3f}<extra></extra>"
                                ),
                                line = list(
                                    color = sec_overlay_colors[[index]],
                                    width = 1.5,
                                    dash = "dot"
                                ),
                                inherit = FALSE
                            )
                    }
                }
            }

            # ------------------------------------------------------------------
            # X-axis: relative window around Time 0 from user-selected weeks
            # before/after. Percentile ribbons are clipped to this window.
            # ------------------------------------------------------------------
            ref_ts <- plot_ref_ts

            x_min <- min(dat$datetime, na.rm = TRUE)
            if (
                !is.null(sec_dat) &&
                    nrow(sec_dat) > 0 &&
                    "datetime" %in% names(sec_dat)
            ) {
                x_min <- min(x_min, min(sec_dat$datetime, na.rm = TRUE))
            }
            x_range <- if (is.finite(x_min)) {
                list(
                    format(
                        ref_ts -
                            as.difftime(rel_weeks_before * 7, units = "days"),
                        "%Y-%m-%d %H:%M:%S"
                    ),
                    format(
                        ref_ts +
                            as.difftime(rel_weeks_after * 7, units = "days"),
                        "%Y-%m-%d %H:%M:%S"
                    )
                )
            } else {
                NULL
            }

            t0_line <- list(
                type = "line",
                xref = "x",
                yref = "paper",
                x0 = format(t0_ts, "%Y-%m-%d %H:%M:%S"),
                x1 = format(t0_ts, "%Y-%m-%d %H:%M:%S"),
                y0 = 0,
                y1 = 1,
                line = list(
                    color = "#b91c1c",
                    width = 1.5,
                    dash = "dash"
                )
            )

            view_x_min <- ref_ts -
                as.difftime(rel_weeks_before * 7, units = "days")
            view_x_max <- ref_ts +
                as.difftime(rel_weeks_after * 7, units = "days")

            visible_values_in_window <- function(
                series,
                is_survey_trace = FALSE
            ) {
                if (
                    is.null(series) ||
                        !is.data.frame(series) ||
                        nrow(series) == 0 ||
                        !all(c("datetime", "value") %in% names(series))
                ) {
                    return(numeric(0))
                }

                if (isTRUE(is_survey_trace)) {
                    series_end <- series$datetime +
                        as.difftime(28, units = "days")
                    in_view <- series$datetime <= view_x_max &
                        series_end >= view_x_min
                } else {
                    in_view <- series$datetime >= view_x_min &
                        series$datetime <= view_x_max
                }

                values <- suppressWarnings(as.numeric(series$value[in_view]))
                values[is.finite(values)]
            }

            visible_y <- visible_values_in_window(
                dat,
                is_survey_trace = isTRUE(is_survey_param)
            )
            if (!is.null(temp_inst_dat) && nrow(temp_inst_dat) > 0) {
                visible_y <- c(
                    visible_y,
                    visible_values_in_window(temp_inst_dat, FALSE)
                )
            }
            if (length(primary_overlays) > 0) {
                for (ov_series in primary_overlays) {
                    if (is.null(ov_series) || nrow(ov_series) == 0) {
                        next
                    }
                    visible_y <- c(
                        visible_y,
                        visible_values_in_window(
                            ov_series,
                            is_survey_trace = isTRUE(is_survey_param)
                        )
                    )
                }
            }
            if (
                is.data.frame(primary_pct_plot) &&
                    nrow(primary_pct_plot) > 0
            ) {
                pct_view <- if (isTRUE(is_survey_param)) {
                    primary_pct_plot[
                        primary_pct_plot$datetime <= view_x_max &
                            (primary_pct_plot$datetime +
                                as.difftime(28, units = "days")) >=
                                view_x_min,
                        ,
                        drop = FALSE
                    ]
                } else {
                    primary_pct_plot[
                        primary_pct_plot$datetime >= view_x_min &
                            primary_pct_plot$datetime <= view_x_max,
                        ,
                        drop = FALSE
                    ]
                }
                if (nrow(pct_view) > 0) {
                    pct_y_cols <- intersect(
                        c("p0", "p10", "p25", "p50", "p75", "p90", "p100"),
                        names(pct_view)
                    )
                    if (length(pct_y_cols) > 0) {
                        visible_y <- c(
                            visible_y,
                            unlist(
                                pct_view[, pct_y_cols, drop = FALSE],
                                use.names = FALSE
                            )
                        )
                    }
                }
            }
            visible_y <- visible_y[is.finite(visible_y)]
            if (length(visible_y) > 0) {
                y_min <- min(visible_y, na.rm = TRUE)
                y_max <- max(visible_y, na.rm = TRUE)
                if (!is.finite(y_min) || !is.finite(y_max)) {
                    y_range <- NULL
                } else if (y_max <= y_min) {
                    y_pad <- if (is.finite(y_min) && y_min != 0) {
                        abs(y_min) * 0.05
                    } else {
                        0.5
                    }
                    y_range <- c(y_min - y_pad, y_max + y_pad)
                } else {
                    y_pad <- max((y_max - y_min) * 0.05, 0.1)
                    y_range <- c(y_min - y_pad, y_max + y_pad)
                }
            } else {
                y_range <- NULL
            }

            secondary_y_range <- NULL
            if (isTRUE(has_secondary_trace)) {
                sec_visible_y <- numeric(0)
                sec_is_survey_for_range <- !is.null(sec_param) &&
                    sec_param %in%
                        c("snow water eq (survey)", "snow depth (survey)")

                if (!is.null(sec_dat) && nrow(sec_dat) > 0) {
                    sec_visible_y <- c(
                        sec_visible_y,
                        visible_values_in_window(
                            sec_dat,
                            is_survey_trace = isTRUE(sec_is_survey_for_range)
                        )
                    )
                }
                if (
                    !is.null(sec_temp_inst_dat) && nrow(sec_temp_inst_dat) > 0
                ) {
                    sec_visible_y <- c(
                        sec_visible_y,
                        visible_values_in_window(sec_temp_inst_dat, FALSE)
                    )
                }

                if (length(secondary_overlays) > 0) {
                    for (sec_ov_series in secondary_overlays) {
                        if (
                            is.null(sec_ov_series) || nrow(sec_ov_series) == 0
                        ) {
                            next
                        }
                        sec_visible_y <- c(
                            sec_visible_y,
                            visible_values_in_window(
                                sec_ov_series,
                                is_survey_trace = isTRUE(
                                    sec_is_survey_for_range
                                )
                            )
                        )
                    }
                }

                sec_visible_y <- suppressWarnings(as.numeric(sec_visible_y))
                sec_visible_y <- sec_visible_y[is.finite(sec_visible_y)]

                if (length(sec_visible_y) > 0) {
                    sec_min <- min(sec_visible_y, na.rm = TRUE)
                    sec_max <- max(sec_visible_y, na.rm = TRUE)
                    if (is.finite(sec_min) && is.finite(sec_max)) {
                        if (sec_max <= sec_min) {
                            sec_pad <- if (sec_min != 0) {
                                abs(sec_min) * 0.05
                            } else {
                                0.5
                            }
                            secondary_y_range <- c(
                                sec_min - sec_pad,
                                sec_max + sec_pad
                            )
                        } else {
                            sec_pad <- max((sec_max - sec_min) * 0.05, 0.1)
                            secondary_y_range <- c(
                                sec_min - sec_pad,
                                sec_max + sec_pad
                            )
                        }
                    }
                }
            }

            # Keep user zoom/pan state stable across display-only updates.
            uirevision_key <- paste(
                request$primary_station_code %||% "",
                request$parameter %||% "",
                request$precip_accumulation %||% "",
                request$secondary_station_code %||% "",
                request$secondary_parameter %||% "",
                format(
                    as.POSIXct(request$reference_time, tz = "Etc/GMT+7"),
                    "%Y-%m-%d %H:%M:%S",
                    tz = "Etc/GMT+7"
                ),
                paste(
                    normalize_selected_historical_years(
                        request$primary_historical_years
                    ),
                    collapse = ","
                ),
                paste(
                    normalize_selected_historical_years(
                        request$secondary_historical_years
                    ),
                    collapse = ","
                ),
                normalize_relative_view_weeks(
                    request$relative_view_weeks_before,
                    4L
                ),
                normalize_relative_view_weeks(
                    request$relative_view_weeks_after,
                    4L
                ),
                sep = "|"
            )

            station_plot_trace_label_annotations(
                if (length(trace_label_annotations) > 0) {
                    trace_label_annotations
                } else {
                    NULL
                }
            )

            primary_plot_label <- request$primary_station_label %||%
                request$primary_station_code
            secondary_plot_label <- request$secondary_station_label %||%
                request$secondary_station_code

            plot_title_text <- if (
                isTRUE(has_secondary_trace) &&
                    !is.null(secondary_plot_label) &&
                    nzchar(secondary_plot_label)
            ) {
                sprintf("%s<br>vs %s", primary_plot_label, secondary_plot_label)
            } else {
                as.character(primary_plot_label)
            }

            y_axis_title <- if (isTRUE(has_secondary_trace)) {
                paste0(y_title, " [", primary_plot_label, "]")
            } else {
                y_title
            }

            p %>%
                plotly::layout(
                    title = list(
                        text = plot_title_text,
                        x = 0.01,
                        xanchor = "left"
                    ),
                    xaxis = list(
                        title = "",
                        range = x_range
                    ),
                    yaxis = if (!is.null(y_range)) {
                        list(title = y_axis_title, range = y_range)
                    } else {
                        list(title = y_axis_title)
                    },
                    yaxis2 = if (has_secondary_trace) {
                        list(
                            title = paste0(
                                parameter_axis_title(
                                    sec_param,
                                    precip_accumulation = request$precip_accumulation
                                ),
                                " [",
                                secondary_plot_label,
                                "]"
                            ),
                            range = secondary_y_range,
                            overlaying = "y",
                            side = "right",
                            showgrid = FALSE
                        )
                    } else {
                        NULL
                    },
                    uirevision = uirevision_key,
                    showlegend = show_legend,
                    shapes = list(t0_line),
                    annotations = if (
                        isTRUE(request$label_traces) &&
                            length(trace_label_annotations) > 0
                    ) {
                        trace_label_annotations
                    } else {
                        NULL
                    },
                    margin = list(l = 60, r = 60, t = 60, b = 40)
                )
        })

        data_frame_to_html_table <- function(dat, max_rows = 200L) {
            if (is.null(dat) || nrow(dat) == 0) {
                return(shiny::tags$div(
                    style = "color:#6b7280; margin-bottom:0.75rem;",
                    tr("flood_table_no_data", language$language)
                ))
            }

            dat <- as.data.frame(dat, stringsAsFactors = FALSE)
            dat <- dat[
                seq_len(min(nrow(dat), as.integer(max_rows))),
                ,
                drop = FALSE
            ]

            for (col_name in names(dat)) {
                if (inherits(dat[[col_name]], c("POSIXct", "POSIXt"))) {
                    dat[[col_name]] <- format(
                        dat[[col_name]],
                        "%Y-%m-%d %H:%M:%S",
                        tz = "Etc/GMT+7"
                    )
                }
            }

            header <- shiny::tags$tr(
                lapply(names(dat), function(col_name) shiny::tags$th(col_name))
            )
            rows <- lapply(seq_len(nrow(dat)), function(i) {
                values <- lapply(dat[i, , drop = FALSE], function(v) {
                    value <- v[[1]]
                    if (is.na(value)) "" else as.character(value)
                })
                shiny::tags$tr(lapply(values, function(v) shiny::tags$td(v)))
            })

            shiny::tags$table(
                style = paste(
                    "border-collapse:collapse; width:100%; margin-bottom:1rem;",
                    "font-size:0.85rem;"
                ),
                shiny::tags$thead(header),
                shiny::tags$tbody(rows)
            )
        }

        ggplot_to_data_uri <- function(plot_obj, width = 1200, height = 450) {
            tmp_png <- tempfile(fileext = ".png")
            on.exit(unlink(tmp_png), add = TRUE)

            grDevices::png(
                filename = tmp_png,
                width = width,
                height = height,
                res = 120
            )
            print(plot_obj)
            grDevices::dev.off()

            raw_png <- readBin(
                tmp_png,
                what = "raw",
                n = file.info(tmp_png)$size
            )
            base64enc::dataURI(data = raw_png, mime = "image/png")
        }

        output$export_html_report <- shiny::downloadHandler(
            filename = function() {
                community <- input$community %||% "community"
                safe_community <- gsub("[^A-Za-z0-9_-]+", "_", community)
                stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
                sprintf("flood_dashboard_%s_%s.html", safe_community, stamp)
            },
            content = function(file) {
                shiny::req(has_valid_connection())
                shiny::req(!is.null(input$community) && nzchar(input$community))
                lang <- language$language

                reference_time <- time_zero()
                report_generated <- format(
                    Sys.time(),
                    "%Y-%m-%d %H:%M:%S",
                    tz = "Etc/GMT+7"
                )
                ref_str <- format(
                    as.POSIXct(reference_time, tz = "Etc/GMT+7"),
                    "%Y-%m-%d %H:%M:%S",
                    tz = "Etc/GMT+7"
                )

                community_dat <- community_locations()
                if (is.null(community_dat)) {
                    community_dat <- data.frame()
                }

                community_map <- NULL
                if (nrow(community_dat) > 0) {
                    map_dat <- community_dat[
                        !is.na(community_dat$longitude) &
                            !is.na(community_dat$latitude),
                        ,
                        drop = FALSE
                    ]
                    if (nrow(map_dat) > 0) {
                        community_map <- leaflet::leaflet(data = map_dat)
                        community_map <- leaflet::addProviderTiles(
                            community_map,
                            leaflet::providers$Esri.WorldTopoMap
                        )
                        community_map <- leaflet::addCircleMarkers(
                            community_map,
                            lng = ~longitude,
                            lat = ~latitude,
                            radius = 5,
                            stroke = TRUE,
                            weight = 1,
                            color = "#111827",
                            fillColor = "#2563eb",
                            fillOpacity = 0.8,
                            popup = ~ paste0(
                                "<strong>",
                                htmltools::htmlEscape(tr(
                                    "flood_popup_station_name",
                                    lang
                                )),
                                ": ",
                                name,
                                "</strong><br><strong>",
                                htmltools::htmlEscape(tr(
                                    "location_code_label",
                                    lang
                                )),
                                ":</strong> ",
                                location_code
                            )
                        )
                        community_map <- leaflet::fitBounds(
                            community_map,
                            lng1 = min(map_dat$longitude, na.rm = TRUE),
                            lat1 = min(map_dat$latitude, na.rm = TRUE),
                            lng2 = max(map_dat$longitude, na.rm = TRUE),
                            lat2 = max(map_dat$latitude, na.rm = TRUE)
                        )
                    }
                }

                parameter_sections <- lapply(
                    report_parameters,
                    function(param) {
                        station_subset <- community_dat
                        if (
                            is.null(station_subset) || nrow(station_subset) == 0
                        ) {
                            station_subset <- data.frame()
                        }

                        if (nrow(station_subset) > 0) {
                            if (param %in% snow_survey_parameters) {
                                survey_summary <- tryCatch(
                                    get_snow_survey_summary(
                                        location_codes = unique(
                                            station_subset$location_code
                                        ),
                                        parameter = param,
                                        con = con,
                                        reference_time = reference_time
                                    ),
                                    error = function(e) data.frame()
                                )
                                if (
                                    !is.null(survey_summary) &&
                                        nrow(survey_summary) > 0 &&
                                        "location_id" %in% names(survey_summary)
                                ) {
                                    station_subset <- station_subset[
                                        station_subset$location_id %in%
                                            survey_summary$location_id,
                                        ,
                                        drop = FALSE
                                    ]
                                } else {
                                    station_subset <- station_subset[
                                        0,
                                        ,
                                        drop = FALSE
                                    ]
                                }
                            } else {
                                eligible_ids <- tryCatch(
                                    get_location_ids_with_parameter(
                                        location_ids = station_subset$location_id,
                                        parameter = param,
                                        con = con
                                    ),
                                    error = function(e) integer(0)
                                )
                                station_subset <- station_subset[
                                    station_subset$location_id %in%
                                        eligible_ids,
                                    ,
                                    drop = FALSE
                                ]
                            }
                        }

                        location_codes <- unique(as.character(
                            station_subset$location_code
                        ))
                        location_codes <- location_codes[
                            !is.na(location_codes) & nzchar(location_codes)
                        ]

                        summary_table <- if (length(location_codes) == 0) {
                            data.frame()
                        } else if (identical(param, "precipitation (1wk)")) {
                            tryCatch(
                                get_precipitation_timeseries_summary(
                                    location_codes = location_codes,
                                    con = con,
                                    reference_time = reference_time
                                ),
                                error = function(e) data.frame()
                            )
                        } else if (param %in% snow_survey_parameters) {
                            tryCatch(
                                get_snow_survey_summary(
                                    location_codes = location_codes,
                                    parameter = param,
                                    con = con,
                                    reference_time = reference_time
                                ),
                                error = function(e) data.frame()
                            )
                        } else {
                            tryCatch(
                                get_latest_parameter_summary(
                                    location_codes = location_codes,
                                    parameter = param,
                                    con = con,
                                    reference_time = reference_time
                                ),
                                error = function(e) data.frame()
                            )
                        }
                        summary_table <- localize_summary_columns(
                            summary_table,
                            lang = lang
                        )

                        plot_nodes <- lapply(location_codes, function(code) {
                            series <- tryCatch(
                                get_station_timeseries(
                                    location_code = code,
                                    parameter = param,
                                    con = con,
                                    reference_time = reference_time,
                                    load_entire_record = FALSE,
                                    historical_start_year = 1990L,
                                    precip_accumulation = normalize_precip_accumulation(
                                        input$precip_accumulation
                                    )
                                ),
                                error = function(e) data.frame()
                            )

                            if (is.null(series) || nrow(series) == 0) {
                                return(NULL)
                            }

                            series <- series[
                                !is.na(series$datetime) & !is.na(series$value),
                                ,
                                drop = FALSE
                            ]
                            if (nrow(series) == 0) {
                                return(NULL)
                            }

                            plt <- ggplot2::ggplot(
                                series,
                                ggplot2::aes(
                                    x = rlang::.data$datetime,
                                    y = rlang::.data$value
                                )
                            ) +
                                ggplot2::geom_line(
                                    color = "#1d4ed8",
                                    linewidth = 0.45
                                ) +
                                ggplot2::theme_minimal(base_size = 11) +
                                ggplot2::labs(
                                    title = paste0(
                                        code,
                                        " - ",
                                        parameter_display_label(
                                            param,
                                            precip_accumulation = normalize_precip_accumulation(
                                                input$precip_accumulation
                                            )
                                        )
                                    ),
                                    x = NULL,
                                    y = NULL
                                )

                            plot_uri <- tryCatch(
                                ggplot_to_data_uri(plt),
                                error = function(e) NULL
                            )
                            if (is.null(plot_uri)) {
                                return(NULL)
                            }

                            shiny::tags$div(
                                style = "margin-bottom:0.8rem;",
                                shiny::tags$img(
                                    src = plot_uri,
                                    style = "width:100%; border:1px solid #e5e7eb; border-radius:4px;"
                                )
                            )
                        })
                        plot_nodes <- plot_nodes[
                            !vapply(plot_nodes, is.null, logical(1))
                        ]

                        shiny::tags$section(
                            style = "margin-top:1.2rem;",
                            shiny::tags$h2(
                                style = "margin-bottom:0.35rem; border-bottom:1px solid #e5e7eb; padding-bottom:0.25rem;",
                                parameter_display_label(
                                    param,
                                    precip_accumulation = normalize_precip_accumulation(
                                        input$precip_accumulation
                                    )
                                )
                            ),
                            shiny::tags$h3(
                                style = "margin:0.35rem 0; font-size:1rem;",
                                tr("flood_col_table", lang)
                            ),
                            data_frame_to_html_table(
                                summary_table,
                                max_rows = 500L
                            ),
                            shiny::tags$h3(
                                style = "margin:0.35rem 0; font-size:1rem;",
                                tr("plots", lang)
                            ),
                            if (length(plot_nodes) > 0) {
                                plot_nodes
                            } else {
                                shiny::tags$div(
                                    style = "color:#6b7280; margin-bottom:1rem;",
                                    tr("flood_plots_no_data", lang)
                                )
                            }
                        )
                    }
                )

                image_nodes <- {
                    series <- tryCatch(
                        community_image_series(),
                        error = function(e) NULL
                    )
                    if (is.null(series) || nrow(series) == 0) {
                        list(shiny::tags$div(
                            style = "color:#6b7280;",
                            tr("flood_images_no_data", lang)
                        ))
                    } else {
                        lapply(seq_len(nrow(series)), function(i) {
                            series_id <- suppressWarnings(as.integer(series$img_series_id[[
                                i
                            ]]))
                            if (is.na(series_id)) {
                                return(NULL)
                            }

                            img <- tryCatch(
                                DBI::dbGetQuery(
                                    con,
                                    paste0(
                                        "SELECT image_id, datetime, format, file ",
                                        "FROM images ",
                                        "WHERE img_series_id = ",
                                        series_id,
                                        " AND file IS NOT NULL ",
                                        "ORDER BY datetime DESC LIMIT 1"
                                    )
                                ),
                                error = function(e) data.frame()
                            )
                            if (nrow(img) == 0) {
                                return(NULL)
                            }

                            img_src <- tryCatch(
                                image_blob_to_data_uri(
                                    image_blob = img$file[[1]],
                                    image_format = img$format[[1]]
                                ),
                                error = function(e) NULL
                            )
                            if (is.null(img_src)) {
                                return(NULL)
                            }

                            station_name <- as.character(
                                series$name[[i]] %||%
                                    series$location_code[[i]] %||%
                                    series_id
                            )
                            ts_label <- format(
                                as.POSIXct(img$datetime[[1]], tz = "Etc/GMT+7"),
                                "%Y-%m-%d %H:%M:%S",
                                tz = "Etc/GMT+7"
                            )

                            shiny::tags$div(
                                style = "margin-bottom:1rem;",
                                shiny::tags$div(
                                    style = "font-weight:600; margin-bottom:0.2rem;",
                                    station_name
                                ),
                                shiny::tags$div(
                                    style = "color:#6b7280; font-size:0.82rem; margin-bottom:0.3rem;",
                                    paste(
                                        tr("flood_latest_image", lang),
                                        ts_label
                                    )
                                ),
                                shiny::tags$img(
                                    src = img_src,
                                    style = "max-width:100%; border:1px solid #e5e7eb; border-radius:4px;"
                                )
                            )
                        })
                    }
                }
                image_nodes <- image_nodes[
                    !vapply(image_nodes, is.null, logical(1))
                ]

                report_body <- htmltools::tagList(
                    shiny::tags$h1(tr("flood_report_title", lang)),
                    shiny::tags$div(
                        style = "margin-bottom:0.8rem; color:#334155;",
                        shiny::tags$div(paste(
                            tr("community", lang),
                            input$community
                        )),
                        shiny::tags$div(paste(
                            tr("reference_time", lang),
                            ref_str
                        )),
                        shiny::tags$div(paste(
                            tr("flood_col_generated", lang),
                            report_generated
                        ))
                    ),
                    shiny::tags$section(
                        shiny::tags$h2(tr("flood_map", lang)),
                        if (is.null(community_map)) {
                            shiny::tags$div(
                                style = "color:#6b7280; margin-bottom:1rem;",
                                tr("flood_no_map_data", lang)
                            )
                        } else {
                            community_map
                        }
                    ),
                    parameter_sections,
                    shiny::tags$section(
                        style = "margin-top:1.2rem;",
                        shiny::tags$h2(tr("flood_images", lang)),
                        image_nodes
                    )
                )

                report_doc <- htmltools::tagList(
                    shiny::tags$html(
                        shiny::tags$head(
                            shiny::tags$meta(charset = "utf-8"),
                            shiny::tags$title(tr("flood_report_title", lang)),
                            shiny::tags$style(shiny::HTML(paste(
                                "body { font-family: 'Segoe UI', 'Helvetica Neue', Arial, sans-serif; margin: 1rem; color: #111827; }",
                                "h1, h2, h3 { color: #0f172a; }",
                                "table, th, td { border: 1px solid #d1d5db; }",
                                "th, td { padding: 0.25rem 0.4rem; text-align: left; }",
                                "th { background: #f8fafc; }"
                            )))
                        ),
                        shiny::tags$body(report_body)
                    )
                )

                htmltools::save_html(
                    report_doc,
                    file = file,
                    background = "white"
                )
            }
        )
    })
}
