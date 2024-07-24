test_that("Access connection works", {
  if (file.exists("REDACTED_PATH")) {
    con <- AccessConnect(path = "REDACTED_PATH", silent = TRUE)
    tbls <- DBI::dbListTables(con)
    expect_gt(length(tbls), 0)
  }
})
