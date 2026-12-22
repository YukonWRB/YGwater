# Tests depend on db connection so can't be run on CRAN or CI
skip_on_ci()
skip_on_cran()

test_that("error if no data", {
  if (file.exists(Sys.getenv("EQWIN_DB", unset = NA_character_))) {
    dir <- tempdir()
    unlink(dir, recursive = TRUE)
    # Delete files in tempdir() on exit
    on.exit(unlink(dir, recursive = TRUE))
    expect_error(EQWinData(
      start = "2024-07-01 00:00",
      end = Sys.Date(),
      stations = c("(CM)CM-u/s"),
      parameters = c("pH-F"),
      format = 'wide',
      stds = c("CCME_LT", "CCME_ST"),
      stnStds = TRUE,
      save_path = dir
    ))
  }
})

test_that("three workbooks are produced", {
  if (file.exists(Sys.getenv("EQWIN_DB", unset = NA_character_))) {
    dir <- tempdir()
    unlink(dir, recursive = TRUE)
    suppressWarnings(dir.create(dir, recursive = TRUE))
    # Delete files in tempdir() on exit
    on.exit(unlink(dir, recursive = TRUE))
    suppressMessages(EQWinData(
      start = "2024-01-01 00:00",
      end = Sys.Date(),
      stations = c("(EG)W23"),
      parameters = c("pH-F"),
      format = 'wide',
      stds = c("CCME_LT", "CCME_ST"),
      stnStds = TRUE,
      save_path = dir,
      dbPath = Sys.getenv("EQWIN_DB", unset = NA_character_)
    ))
    list.files(dir, pattern = ".xlsx") %>% expect_length(3)
  }
})
