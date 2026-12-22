test_that("continuous review shows each overlay for its matching series and time window", {
  skip_if(Sys.getenv("aquacacheTestName") != "testdb", "requires testdb")
  stopifnot(nzchar(Sys.getenv("aquacacheHostProd")), Sys.getenv("aquacacheTestHost") != Sys.getenv("aquacacheHostProd"))
  con <- test_AquaConnect()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  stopifnot(DBI::dbGetQuery(con, "SELECT current_database()")[[1L]] == "testdb")
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)

  fixture <- basename(tempfile("overlay-"))
  site_codes <- paste0(fixture, c("-A", "-B"))
  locations <- DBI::dbGetQuery(
    con,
    "INSERT INTO public.locations (location_code, name, latitude, longitude)
     VALUES ($1, $1, 60, -135), ($2, $2, 61, -136)
     RETURNING location_id, location_code",
    params = as.list(site_codes)
  )
  sites <- locations$location_id[match(site_codes, locations$location_code)]
  series <- DBI::dbGetQuery(
    con,
    "INSERT INTO continuous.timeseries (
       location_id, parameter_id, media_id, matrix_state_id, aggregation_type_id,
       default_owner, record_rate, sensor_priority
     )
     SELECT site.location_id, ts.parameter_id, ts.media_id, ts.matrix_state_id,
            ts.aggregation_type_id, ts.default_owner, ts.record_rate, site.sensor_priority
     FROM (VALUES ($1::integer, 0), ($2::integer, 0), ($2::integer, 1))
       AS site(location_id, sensor_priority)
     CROSS JOIN (
       SELECT * FROM continuous.timeseries
       WHERE timeseries_type = 'basic' ORDER BY timeseries_id LIMIT 1
     ) AS ts
     RETURNING timeseries_id, location_id, sensor_priority",
    params = as.list(sites)
  )
  direct_a <- series$timeseries_id[series$location_id == sites[1L]]
  direct_b <- series$timeseries_id[
    series$location_id == sites[2L] & series$sensor_priority == 0L
  ]
  connected_b <- series$timeseries_id[series$sensor_priority == 1L]
  DBI::dbExecute(
    con,
    "WITH depth AS (
       INSERT INTO public.locations_z (location_id, z_meters) VALUES ($1, -1.25)
       RETURNING z_id
     )
     UPDATE continuous.timeseries SET z_id = depth.z_id FROM depth WHERE timeseries_id = $2",
    params = list(sites[2L], connected_b)
  )

  serial <- paste0(fixture, "-sonde")
  instruments <- DBI::dbGetQuery(
    con,
    "INSERT INTO instruments.instruments (
       obs_datetime, observer, instrument_make_id, instrument_model_id,
       instrument_type_id, serial_no, owner, takes_measurements, can_be_logger
     )
     SELECT now(), (SELECT min(observer_id) FROM instruments.observers),
            model.make_id, model.model_id, types.type_id, fixture.serial,
            (SELECT min(organization_id) FROM public.organizations),
            types.type = 'Sonde', types.type = 'Logger'
     FROM (VALUES ('Sonde', $1::text), ('Logger', $2::text)) AS fixture(type, serial)
     JOIN instruments.instrument_types AS types USING (type)
     CROSS JOIN (
       SELECT make_id, model_id FROM instruments.instrument_models ORDER BY model_id LIMIT 1
     ) AS model
     RETURNING instrument_id, observer, serial_no",
    params = list(serial, paste0(fixture, "-logger"))
  )
  sonde <- instruments$instrument_id[instruments$serial_no == serial]
  logger <- instruments$instrument_id[instruments$serial_no != serial]

  day <- function(n) as.POSIXct("2025-01-01 12:00:00", tz = "UTC") + n * 86400
  deployments <- DBI::dbGetQuery(
    con,
    "INSERT INTO public.locations_metadata_instruments (
       location_id, instrument_id, start_datetime, end_datetime
     )
     VALUES ($1, $3, $5, $6), ($2, $3, $6, $7), ($2, $4, $6, NULL),
            ($1, $3, $8, $9), ($2, $3, $10, NULL)
     RETURNING metadata_id, instrument_id, start_datetime",
    params = list(
      sites[1L],
      sites[2L],
      sonde,
      logger,
      day(1),
      day(3),
      day(20),
      day(40),
      day(42),
      day(46)
    )
  )
  deployment_a <- deployments$metadata_id[deployments$start_datetime == day(1)]
  deployment_b <- deployments$metadata_id[
    deployments$start_datetime == day(3) & deployments$instrument_id == sonde
  ]
  redeployment_a <- deployments$metadata_id[
    deployments$start_datetime == day(40)
  ]
  redeployment_b <- deployments$metadata_id[
    deployments$start_datetime == day(46)
  ]
  logger_deployment <- deployments$metadata_id[
    deployments$instrument_id == logger
  ]
  DBI::dbExecute(
    con,
    "INSERT INTO public.locations_metadata_instrument_timeseries (metadata_id, timeseries_id)
     VALUES ($1, $2), ($3, $4), ($5, $2), ($6, $4)",
    params = list(
      deployment_a,
      direct_a,
      deployment_b,
      direct_b,
      redeployment_a,
      redeployment_b
    )
  )
  DBI::dbExecute(
    con,
    "WITH connection AS (
       INSERT INTO public.locations_metadata_instrument_connections (
         instrument_metadata_id, logger_metadata_id, protocol_id, start_datetime, end_datetime
       )
       SELECT $1, $2, protocol_id, $3, $4
       FROM instruments.communication_protocols WHERE protocol_code = 'SDI12'
       RETURNING connection_id
     )
     INSERT INTO public.locations_metadata_instrument_connection_signals (
       connection_id, signal_name, timeseries_id
     )
     SELECT connection_id, 'Test signal', $5 FROM connection",
    params = list(
      deployment_b,
      logger_deployment,
      day(11),
      day(12),
      connected_b
    )
  )
  DBI::dbExecute(
    con,
    "WITH events AS (
       INSERT INTO instruments.calibrations (
         observer_id, obs_datetime, sensor_holder_instrument_id,
         handheld_meter_instrument_id, purpose, complete
       )
       SELECT $1, $2::timestamptz + event.offset_days * INTERVAL '1 day',
              CASE WHEN event.purpose = 'Handheld check' THEN $4::integer ELSE $3::integer END,
              CASE WHEN event.purpose = 'Handheld check' THEN $3::integer END,
              event.purpose, event.purpose <> 'Draft'
       FROM (VALUES (-7, 'Early bench'), (-6, 'Week before Site A'),
                    (1, 'Site A start'), (2, 'Site A'), (3, 'Handoff'),
                    (4, 'Week before connection'), (10, 'Before connection'),
                    (11, 'Connection start'), (11.5, 'Handheld check'),
                    (12, 'Connection end'), (13, 'Draft'), (19, 'Week after connection'),
                    (20, 'After connection allowance'), (27, 'Week after Site B'),
                    (27.25, 'Late bench'), (39, 'Before Site A returns'),
                    (44, 'Ambiguous bench'), (45, 'Before Site B returns'),
                    (55, 'Site B still deployed'))
         AS event(offset_days, purpose)
       RETURNING calibration_id, purpose
     )
     INSERT INTO instruments.calibrate_depth (calibration_id, depth_check_ok)
     SELECT calibration_id, TRUE FROM events WHERE purpose = 'Handheld check'",
    params = list(instruments$observer[1L], day(0), sonde, logger)
  )
  DBI::dbExecute(
    con,
    "WITH subsite AS (
       INSERT INTO public.sub_locations (location_id, sub_location_name, latitude, longitude)
       VALUES ($1, 'Other subsite', 61, -136) RETURNING sub_location_id
     ), visit AS (
       INSERT INTO field.field_visits (location_id, start_datetime)
       VALUES ($1, $2) RETURNING field_visit_id
     ), samples AS (
       INSERT INTO discrete.samples (
         location_id, media_id, datetime, collection_method_id, sample_type_id,
         owner, field_visit_id, depth_height_m, sub_location_id, note
       )
       SELECT ts.location_id, ts.media_id,
              $2::timestamptz + fixture.offset_days * INTERVAL '1 day',
              template.collection_method_id, template.sample_type_id,
              template.owner, CASE WHEN fixture.linked THEN visit.field_visit_id END,
              fixture.depth, CASE WHEN fixture.other_subsite THEN subsite.sub_location_id END,
              fixture.note
       FROM continuous.timeseries AS ts
       CROSS JOIN (SELECT * FROM discrete.samples WHERE location_id IS NOT NULL
                   ORDER BY sample_id LIMIT 1) AS template
       CROSS JOIN visit
       CROSS JOIN subsite
       CROSS JOIN (VALUES (0, TRUE, -1.25, FALSE, 'Visit sample'),
                          (1, FALSE, -1.25, FALSE, 'Unlinked sample'),
                          (1.25, FALSE, -1.25, TRUE, 'Wrong subsite'),
                          (1.5, FALSE, -2.25, FALSE, 'Wrong depth'),
                          (1.75, FALSE, NULL, FALSE, 'Unknown depth'),
                          (15, FALSE, -1.25, FALSE, 'Outside window'))
         AS fixture(offset_days, linked, depth, other_subsite, note)
       WHERE ts.timeseries_id = $3
       RETURNING sample_id, note
     )
     INSERT INTO discrete.results (sample_id, result_type_id, parameter_id, matrix_state_id, result)
     SELECT s.sample_id, rt.result_type_id,
            CASE WHEN fixture.value = 90 THEN other_parameter.parameter_id ELSE ts.parameter_id END,
            ts.matrix_state_id, fixture.value
     FROM samples AS s
     INNER JOIN (VALUES ('Visit sample', 'field', 10), ('Visit sample', 'lab', 20),
                        ('Visit sample', 'unknown', 80), ('Visit sample', 'lab', 90),
                        ('Unlinked sample', 'field', 11), ('Unlinked sample', 'lab', 21),
                        ('Wrong subsite', 'field', 93), ('Wrong subsite', 'lab', 94),
                        ('Wrong depth', 'field', 12), ('Wrong depth', 'lab', 22),
                        ('Unknown depth', 'field', 13), ('Unknown depth', 'lab', 23),
                        ('Outside window', 'lab', 92)) AS fixture(note, type, value) USING (note)
     INNER JOIN discrete.result_types AS rt ON rt.result_type = fixture.type
     INNER JOIN continuous.timeseries AS ts ON ts.timeseries_id = $3
     CROSS JOIN LATERAL (
       SELECT parameter_id FROM continuous.timeseries
       WHERE timeseries_type = 'basic' AND media_id = ts.media_id
         AND matrix_state_id = ts.matrix_state_id AND parameter_id <> ts.parameter_id
       ORDER BY timeseries_id LIMIT 1
     ) AS other_parameter",
    params = list(sites[2L], day(4), direct_b)
  )
  DBI::dbExecute(con, "SET CONSTRAINTS ALL IMMEDIATE")

  # Run the actual overlay reactive with controlled series and plot inputs.
  module <- new.env(parent = asNamespace("shiny"))
  module$moduleServer <- function(id, module) module
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/continuousData/continuousDataReview.R",
      package = "YGwater"
    ),
    envir = module
  )
  server_body <- as.list(body(module$continuousDataReview("review", NULL)))[-1L]
  assignments_to <- function(targets) {
    Filter(
      function(expr) {
        is.call(expr) &&
          identical(expr[[1L]], quote(`<-`)) &&
          any(vapply(targets, identical, logical(1L), expr[[2L]]))
      },
      server_body
    )
  }
  overlays <- assignments_to(list(
    quote(context_plot_range),
    quote(instrument_events),
    quote(discrete_readings)
  ))
  plot <- assignments_to(list(quote(output$ts_plot)))
  stopifnot(length(overlays) == 3L, length(plot) == 1L)
  plot_body <- plot[[1L]][[3L]][[2L]]

  shiny::testServer(
    function(input, output, session) {
      session$userData$AquaCache <- con
      selected_ts <- shiny::reactiveVal(direct_a)
      plot_range <- shiny::reactiveVal(list(start = day(-7), end = day(55)))
      safe_query <- identity
      reactive <- shiny::reactive
      req <- shiny::req
      ns <- identity
      selected_range <- shiny::reactiveVal(NULL)
      ts_meta <- function() {
        data.frame(
          timeseries_id = selected_ts(),
          start_datetime = day(4),
          end_datetime = day(5)
        )
      }
      plot_visible_range <- plot_range
      add_plot_area_click_handler <- identity
      plot_dragmode <- function() "zoom"
      field_visits <- ts_data <- historic_range_data <- function() data.frame()
      assignments <- function() list()
      for (overlay in overlays) {
        eval(overlay)
      }
      plot_traces <- function() {
        traces <- plotly::plotly_build(eval(plot_body))$x$data
        stats::setNames(
          traces,
          vapply(traces, function(trace) trace$name, character(1))
        )
      }
    },
    {
      expect_equal(nrow(instrument_events()), 0L)
      session$setInputs(show_instrument_events = TRUE)
      expect_identical(
        instrument_events()$purpose,
        c(
          "Week before Site A",
          "Site A start",
          "Site A",
          "Before Site A returns"
        )
      )

      selected_ts(direct_b)
      expect_identical(
        instrument_events()$purpose,
        c(
          "Handoff",
          "Week before connection",
          "Before connection",
          "Connection start",
          "Handheld check",
          "Connection end",
          "Week after connection",
          "After connection allowance",
          "Week after Site B",
          "Before Site B returns",
          "Site B still deployed"
        )
      )
      selected_ts(connected_b)
      events <- instrument_events()
      expect_identical(
        events$purpose,
        c(
          "Week before connection",
          "Before connection",
          "Connection start",
          "Handheld check",
          "Connection end",
          "Week after connection"
        )
      )
      handheld <- events[events$purpose == "Handheld check", ]
      expect_identical(handheld$event_type, "Instrument check")
      expect_identical(handheld$components, "depth")
      expect_identical(events$instrument, rep(serial, nrow(events)))

      plot_range(list(start = day(2), end = day(4)))
      expect_identical(instrument_events()$purpose, "Week before connection")
      selected_ts(direct_a)
      expect_identical(instrument_events()$purpose, "Site A")
      selected_ts(direct_b)
      expect_identical(
        instrument_events()$purpose,
        c("Handoff", "Week before connection")
      )

      plot_range(list(start = day(2), end = day(6)))
      expect_equal(nrow(discrete_readings()), 0L)
      expect_named(plot_traces(), "Instrument checks / calibrations")
      selected_ts(connected_b)
      session$setInputs(
        show_instrument_events = FALSE,
        show_field_readings = TRUE
      )
      expect_equal(discrete_readings()$value, c(10, 11))
      expect_named(plot_traces(), "Field readings")
      session$setInputs(show_field_readings = FALSE, show_lab_readings = TRUE)
      expect_equal(discrete_readings()$value, c(20, 21))
      expect_named(plot_traces(), "Laboratory readings")
      session$setInputs(
        show_field_readings = TRUE,
        show_instrument_events = TRUE
      )
      traces <- plot_traces()
      expect_named(
        traces,
        c(
          "Field readings",
          "Laboratory readings",
          "Instrument checks / calibrations"
        )
      )
      expect_equal(as.numeric(traces[["Field readings"]]$y), c(10, 11))
      expect_equal(as.numeric(traces[["Laboratory readings"]]$y), c(20, 21))
      selected_ts(direct_b)
      expect_equal(sort(discrete_readings()$value), c(10:13, 20:23))
      selected_ts(direct_a)
      expect_equal(nrow(discrete_readings()), 0L)

      selected_range(list(start = day(2), end = day(6)))
      expect_equal(context_plot_range(), selected_range())
    }
  )
})
