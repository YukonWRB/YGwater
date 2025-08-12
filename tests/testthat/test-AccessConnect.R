test_that("Access connection works", {
  skip_on_ci()
  skip_on_cran()
  if (file.exists("REDACTED_PATH")) {
    con <- AccessConnect(path = "REDACTED_PATH", silent = TRUE)
    tbls <- DBI::dbListTables(con)
    expect_gt(length(tbls), 0)
    DBI::dbDisconnect(con)
  } else {
    skip("Access database file not found, skipping test.")
  }
})
