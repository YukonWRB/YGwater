test_that("temporary source credentials override only the requested test", {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/sourceAdapterArguments.R",
      package = "YGwater"
    ),
    envir = env
  )
  capability <- data.frame(source_fx = "downloadAquarius")
  capability$argument_schema <- list(list(
    arguments = list(
      list(name = "login", test_input = "login"),
      list(name = "server", test_input = "server")
    )
  ))
  aq_fields <- env$source_adapter_credential_arguments(capability)
  credentials <- env$source_adapter_temporary_credentials(
    list(
      test_enabled = TRUE,
      test_username = "some-user",
      test_password = " leading and trailing spaces ",
      test_server = "https://catalogue.example:8443/AQUARIUS"
    ),
    "test_",
    aq_fields
  )
  expect_error(
    env$source_adapter_temporary_credentials(
      list(
        test_enabled = TRUE,
        test_server = "https://catalogue.example"
      ),
      "test_",
      aq_fields
    ),
    "Enter both"
  )
  expect_error(
    env$source_adapter_temporary_credentials(
      list(
        test_enabled = TRUE,
        test_username = "some-user",
        test_password = "fixture",
        test_server = "http://catalogue.example"
      ),
      "test_",
      aq_fields
    ),
    "HTTPS"
  )
  expect_identical(
    env$source_adapter_temporary_credentials(
      list(
        test_enabled = FALSE,
        test_password = "browser autofill"
      ),
      "test_",
      aq_fields
    ),
    list()
  )

  saved_args <- '{"location":"SITE","parameter":"Temp.Raw","server":"https://saved.example"}'
  fetcher <- function(
    location,
    parameter,
    login = NULL,
    server,
    start_datetime,
    end_datetime,
    con
  ) {
    list(
      location = location,
      parameter = parameter,
      login = login,
      server = server
    )
  }
  run <- function(temporary_args = list()) {
    env$source_adapter_test(
      "downloadAquarius",
      saved_args,
      "2026-01-01",
      "2026-01-02",
      con = NULL,
      source_function = fetcher,
      temporary_args = temporary_args
    )
  }
  expect_identical(
    run(credentials),
    c(list(location = "SITE", parameter = "Temp.Raw"), credentials)
  )
  expect_identical(run()$server, "https://saved.example")
  expect_null(run()$login)

  capability <- data.frame(source_fx = "downloadCloud")
  capability$argument_schema <- list(list(
    arguments = list(
      list(name = "account", test_input = "username"),
      list(name = "secret", test_input = "password")
    )
  ))
  arguments <- env$source_adapter_credential_arguments(capability)
  expect_identical(
    env$source_adapter_temporary_credentials(
      list(
        test_enabled = TRUE,
        test_username = "cloud-user",
        test_password = "cloud-password"
      ),
      "test_",
      arguments
    ),
    list(account = "cloud-user", secret = "cloud-password")
  )
})

test_that("source testing uses the end of the selected window for a forecast run", {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/admin/sourceAdapterArguments.R",
      package = "YGwater"
    ),
    envir = env
  )
  forecast <- function(model, variable, reference_time) {
    list(model = model, variable = variable, reference_time = reference_time)
  }
  result <- env$source_adapter_test(
    "downloadECCCPrognos",
    '{"model":"GDPS","variable":"AirTemp"}',
    "2026-11-01",
    "2026-11-02",
    con = NULL,
    source_function = forecast
  )
  expect_identical(result$model, "GDPS")
  expect_identical(result$reference_time, as.POSIXct("2026-11-02", tz = "UTC"))
})
