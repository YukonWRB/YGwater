test_that("EQWin standard calculations work", {
  if (file.exists("REDACTED_PATH")) {
    # Run a calculation for Pb-T at Sa Dena Hes using sampleId 97428
    res <- EQWinStd(41, 97428)
    expect_equal(round(res, 8), 0.0175511)
  }
})
