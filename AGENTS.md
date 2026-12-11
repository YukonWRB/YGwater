# YGwater and AquaLink development

Check `git status --short --branch` before editing. Preserve existing changes and local fixtures. Write clear, efficient R with comments for important invariants and side effects. Prefer `data.table` for large tabular operations, reuse existing code, and keep one-off logic near its caller. Profile before adding native code or dependencies. Use literal multiline strings for fixed SQL and messages.

## AquaLink entry points

- The active Shiny app is [inst/apps/aqualink](inst/apps/aqualink). [R/AquaLink.R](R/AquaLink.R) is the installed launcher. The `YGwater()` launcher is a compatibility wrapper. Start with `ui.R` for navigation, `server.R` for session lifecycle and module mounting, and `YGwater_globals.R` for source order and public/internal availability. Use `public = FALSE` to exercise Water Quality Reports, saved presets, and admin features.
- Keep app-only helpers with their module or in a shared app module directory. Source them in `YGwater_globals.R` before their consumers. Reserve `R/` for package functions and shared package infrastructure. Existing examples are `modules/admin/elevation_lookup.R` and `modules/admin/discreteData/guideline_lookup.R`.
- Namespace module inputs and outputs with `NS()` or `session$ns`. For dynamic forms, put `shiny_ui_ready(ns("ui_ready"))` in the same `renderUI()` result or modal as the controls. Observe the fresh token before initializing server-side Selectize choices. `session$onFlushed()` only confirms the server flush. See [R/shiny_ui_ready.R](R/shiny_ui_ready.R) and `tests/testthat/test-selectize-initialization.R`.
- Translate client-side module UI only. Add bilingual client UI labels to [data-raw/translations.csv](data-raw/translations.csv) and use `tr()` with the active language. Run `dev/data_create.R` from the repository root to regenerate `R/sysdata.rda` and include both changes. Use plain English UI text in admin modules.

## AquaCache connections and privileges

- Use `session$userData$AquaCache` for normal module queries, writes, and downloads. Read it inside the reactive, observer, or handler when the operation runs. Pass it explicitly as `con` to helpers. `server.R` manages the handle across login, logout, and session shutdown, so leave connection creation, replacement, and disconnection to the session owner.
- `session$userData$AquaCache_version()` changes when the handle is replaced. Depend on it when loading role- or database-dependent options and state. Discard stale results when a request or connection version has changed. Keep permission-sensitive cached data session-scoped. For data intended to be shared across sessions, use the connection identity and invalidation patterns in `modules/cache_functions.R`.
- A configured account other than `public_reader` is automatically signed in on a non-public launch and starts at the visualization home. Update `modules/modulePrivilegeRequirements.R` when adding or changing an admin module's access requirements. Preserve read-only access where the catalogue defines it. Check write privileges in server handlers and use the current user's PostgreSQL role and row-level security for all operations.
- Local credentials are in `C:/Users/gtdelapl/Documents/.Renviron`. Keep passwords out of logs, fixtures, and commits. `YGwater::AquaConnect()` and `AquaCache::AquaConnect()` have different behavior. Check the owning implementation and explicitly select the host and database for standalone work. Do not connect to production (`199.247.132.26`) unless explicitly requested. Do not write to the development database at `10.250.12.154` without explicit authorization.
- Verify the target AquaCache patch and installed package versions for schema-dependent work. For example, timeseries discovery consumes the AquaCache adapter registry through `getTimeseriesDiscoverySources()` and `discoverTimeseries()`. Keep provider discovery paired with fetch adapters and derive fields from the registry metadata in `findTimeseries.R`. Provider credentials entered there are temporary.

## Background work

- For Shiny background work, use `ExtendedTask` with `mirai::mirai(..., .compute = "YGwater_aqualink")`. `R/AquaLink.R` owns the shared daemon pool. Pass serializable snapshots of inputs and the required connection fields from `session$userData$config` at invocation, so workers use the current database and role, including after switching to `testdb`.
- DBI connections and Shiny session objects belong to their originating process. A worker that needs SQL opens its own connection with `YGwater::AquaConnect()` and disconnects on exit. For app-sourced worker functions, see `mirai_worker_environment()` and `tests/testthat/test-aqualink-workers.R` for passing only the required helpers. Validate late results against the current request and connection before applying them to the session.
- `pkgload::load_all()` loads the checkout in the app process. A worker resolving `YGwater::` or `AquaCache::` uses the package available in its own library. For changes to worker-called package code, verify that the worker resolves the intended build, preferably through an isolated test library and a fresh app process.

## Shiny modal transitions and scroll lock

- Shiny can replace the current modal DOM when `showModal()` is called again. Bootstrap needs to finish hiding the old dialog to restore the body overflow and scrollbar padding. If it cannot, the page can stay locked after the final dialog is dismissed.
- [shiny_modals.js](inst/apps/aqualink/www/js/shiny_modals.js) handles this once for the app. It waits for Bootstrap's `hidden.bs.modal` event before replacing a Shiny dialog. In modules, use `showModal(modalDialog(...))` for both initial and replacement dialogs. Use `removeModal()` when the workflow calls for dismissal without an immediate replacement, such as before starting background work. Keep fades and body/backdrop cleanup under Bootstrap's control.
- Verify in Edge on a page long enough to scroll. Try a single dialog, duplicate or rapid opens (for example, repeated plot validation errors), and a multi-step flow such as Saved Sets → editor → Back → Close or Apply → review → Close. Test Escape and backdrop dismissal where enabled. After the dialog and backdrop disappear, check that no `modal-open` class or modal-induced inline `overflow: hidden` remains on the body. Use the mouse wheel or Page Down to confirm the page actually moves. A small Shiny fixture can exercise the real module with mock data.

## Preserve workflow behavior

- Adaptive continuous plots in `modules/client/plot/continuousPlotAdaptive.R` use viewport resampling. Preserve short spikes, drops, and missing-data gaps, and show finer detail on zoom. Keep optional outlier filtering off by default and keep data downloads at the selected request's resolution, independent of chart downsampling. See `R/viewport_ribbon_resampler.R` and `tests/testthat/test-viewport_ribbon_resampler.R`.
- For discrete imports, follow the preprocessor contract in [preprocess/README.md](inst/apps/aqualink/modules/admin/discreteData/preprocess/README.md). SLT is a reusable workbook format. Use `AquaCache::resolveImportLocationMapping()` for location precedence. The selected project takes priority over project-agnostic fallback, and format-specific mappings take priority over source-wide mappings within each project scope. Preserve existing sample identity and source provenance when field and lab results arrive in either order.

## Local verification on Windows

- Use `C:\Program Files\R\R-4.6.0\bin\Rscript.exe` with PowerShell's call operator. Installed R libraries are typically under `C:/Users/gtdelapl/AppData/Local/R/win-library/4.6`. Run from the repository root and call `pkgload::load_all(".", quiet = TRUE)` first.
- Prefer focused tests and fixtures. `testthat::test_file()` can load the shared `tests/testthat/setup.R`, which uses the `r-reticulate` environment for Plotly and expects an AquaCache test database. To run a self-contained fixture such as Selectize initialization without that setup, load the checkout and run `library(testthat)` followed by `sys.source("tests/testthat/test-selectize-initialization.R", envir = new.env(parent = asNamespace("YGwater")))`. Verify the configured target before running database tests. Use a disposable database for writes, with rollback where appropriate.
- For browser checks on this machine, launch the checkout directly from a temporary R script to bypass exported-launcher preflight such as ExifTool. Use an authorized disposable test database for the example below. `analytics = FALSE` disables the external analytics HTML. AquaLink's server still attempts to write usage records to AquaCache. For read-only verification against dev, use a role that cannot write or use a mock fixture. `test_exists` controls the optional test-database login and does not change the configured startup connection.

```r
pkgload::load_all(".", quiet = TRUE)
stopifnot(readRenviron("C:/Users/gtdelapl/Documents/.Renviron"))
test_host <- Sys.getenv("aquacacheTestHost")
test_db <- Sys.getenv("aquacacheTestName")
stopifnot(nzchar(test_host), nzchar(test_db), test_host != "199.247.132.26")

app_dir <- file.path("inst", "apps", "aqualink")
source(file.path(app_dir, "YGwater_globals.R"))
YGwater_globals(
  dbName = test_db,
  dbHost = test_host,
  dbPort = Sys.getenv("aquacacheTestPort", "5432"),
  dbUser = Sys.getenv("aquacacheTestUser"),
  dbPass = Sys.getenv("aquacacheTestPass"),
  network_check = FALSE,
  accessPaths = NULL,
  logout_timer_min = 10,
  analytics = FALSE,
  public = FALSE,
  brand = "yukon",
  test_exists = FALSE
)

# Direct launch bypasses the launcher's worker setup.
mirai::daemons(n = 1L, .compute = "YGwater_aqualink")
shiny::onStop(function() {
  mirai::daemons(n = 0L, .compute = "YGwater_aqualink")
}, session = NULL)

shiny::runApp(app_dir, host = "127.0.0.1", port = 38497, launch.browser = FALSE)
```

Run the temporary script with `& 'C:\Program Files\R\R-4.6.0\bin\Rscript.exe' 'path\to\script.R'`. Open `http://127.0.0.1:38497/?lang=en` in the in-app browser. Use a different port if occupied, and stop only the test server and workers started for that run. If the sandbox prevents writing the Sass cache, use `options(sass.cache = FALSE, bslib.sass.cache = FALSE)` after `YGwater_globals()` in the temporary script.
