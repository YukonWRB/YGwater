guideline_lookup_helpers <- new.env(parent = baseenv())
sys.source(
  system.file(
    "apps/aqualink/modules/admin/discreteData/guideline_lookup.R",
    package = "YGwater"
  ),
  envir = guideline_lookup_helpers
)

lookup_axis <- function(method, minimum = "", maximum = "", default = "") {
  list(method = method, minimum = minimum, maximum = maximum, default = default)
}

test_that("pasted grids retain row and column positions", {
  pasted <- guideline_lookup_helpers$parse_guideline_lookup(
    "\t7.2\t7.5\r\n25\u201349\t380\t350\r\n50\u201374\t490\t430",
    "grid"
  )
  expect_equal(
    unname(pasted$cells),
    rbind(
      c("25\u201349", "7.2", "380"),
      c("25\u201349", "7.5", "350"),
      c("50\u201374", "7.2", "490"),
      c("50\u201374", "7.5", "430")
    )
  )
  sql <- guideline_lookup_helpers$guideline_lookup_sql(
    pasted$cells,
    list(
      lookup_axis("floor", maximum = "670", default = "50"),
      lookup_axis("adjacent_min", default = "7.5")
    ),
    c("50::numeric AS axis_1", "7.24::numeric AS axis_2"),
    "0.001"
  )
  expect_match(sql, "(50::numeric, 7.5::numeric, 430::numeric)", fixed = TRUE)
  expect_match(sql, "s.axis_1 <= 670::numeric", fixed = TRUE)
  expect_match(
    sql,
    "s.axis_2 BETWEEN 7.2::numeric AND 7.5::numeric",
    fixed = TRUE
  )
  expect_match(sql, ") * 0.001::numeric AS guideline_value", fixed = TRUE)
  expect_identical(YGwater:::validate_guideline_sql_scalar(sql), sql)
})

test_that("ranges are explicit and cannot overlap", {
  band <- guideline_lookup_helpers$parse_guideline_lookup(
    "Cl\tLimit\n<2\t0.06\n[2,4)\t0.12\n>=4\t0.18",
    "bands"
  )
  sql <- guideline_lookup_helpers$guideline_lookup_sql(
    band$cells,
    list(lookup_axis("range")),
    "2::numeric AS axis_1"
  )
  expect_match(sql, "'[2,4)'::numrange", fixed = TRUE)
  expect_match(sql, "g.key_1 @> s.axis_1", fixed = TRUE)
  band$cells[2L, 1L] <- "[1,4)"
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(
      band$cells,
      list(lookup_axis("range")),
      "2::numeric AS axis_1"
    ),
    "overlapping ranges"
  )
  band$cells[2L, 1L] <- "[4,2)"
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(
      band$cells,
      list(lookup_axis("range")),
      "2::numeric AS axis_1"
    ),
    "empty or reversed"
  )
})

test_that("long form can distinguish multiple axes and rejects ambiguous cells", {
  cells <- guideline_lookup_helpers$parse_guideline_lookup(
    "Salinity\tpH\tTemperature\tLimit\n10\t8\t15\t1.4\n20\t8\t15\t1.5",
    "rows"
  )$cells
  axes <- rep(list(lookup_axis("exact")), 3L)
  inputs <- c(
    "20::numeric AS axis_1",
    "8::numeric AS axis_2",
    "15::numeric AS axis_3"
  )
  sql <- guideline_lookup_helpers$guideline_lookup_sql(cells, axes, inputs)
  expect_match(sql, "g.key_3 = s.axis_3", fixed = TRUE)
  expect_match(
    sql,
    "(20::numeric, 8::numeric, 15::numeric, 1.5::numeric)",
    fixed = TRUE
  )
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(
      rbind(cells, cells[1L, ]),
      axes,
      inputs
    ),
    "more than once"
  )

  cells[2L, 2L] <- "8.2"
  axes[[2L]] <- lookup_axis("adjacent_min")
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(cells, axes, inputs),
    "complete grid"
  )
})

test_that("CSV uploads preserve quoted ranges and numeric text", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("Hardness,Limit", '"[25,50)","1,200"', '">=50",2.30'), path)
  pasted <- guideline_lookup_helpers$read_guideline_lookup_csv(path)
  expect_identical(pasted, "Hardness\tLimit\n[25,50)\t1,200\n>=50\t2.30")
  rows <- guideline_lookup_helpers$parse_guideline_lookup(pasted, "bands")$cells
  expect_equal(rows[1L, ], c("[25,50)", "1,200"))
  writeLines(c("Hardness,Limit", "25"), path)
  expect_error(guideline_lookup_helpers$read_guideline_lookup_csv(path))
})

test_that("invalid pasted data cannot enter the generated SQL", {
  expect_error(
    guideline_lookup_helpers$parse_guideline_lookup(
      "Input\tLimit\n1\t2\t3",
      "bands"
    ),
    "same number"
  )
  axes <- list(lookup_axis("floor"))
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(
      matrix(c("25\u2013oops", "100"), nrow = 1),
      axes,
      "25 AS axis_1"
    ),
    "finite number"
  )
  expect_error(
    guideline_lookup_helpers$guideline_lookup_sql(
      matrix(c("25", "100; SELECT 1"), nrow = 1),
      axes,
      "25 AS axis_1"
    ),
    "finite number"
  )
})
