test_that("WQReport combines location memberships without duplicating sites", {
  env <- new.env(parent = asNamespace("YGwater"))
  sys.source(
    system.file(
      "apps/aqualink/modules/client/reports/WQReport.R",
      package = "YGwater",
      mustWork = TRUE
    ),
    env
  )
  sites <- data.frame(
    location_id = 1:4,
    location_code = LETTERS[1:4],
    name = c("North", "South", "East", "West"),
    name_fr = c("Nord", "Sud", "Est", "Ouest")
  )
  groups <- data.frame(
    location_id = c(1, 1, 2, 1, 2, 3),
    kind = rep(c("network", "project"), each = 3),
    id = c(1, 2, 2, 1, 2, 1)
  )
  choices <- function(network = NULL, project = NULL, lang = "English") {
    env$wq_location_choices(sites, groups, network, project, lang)
  }
  expect_identical(unname(choices()), as.character(1:4))
  expect_identical(unname(choices(c("1", "2"))), c("1", "2"))
  expect_identical(unname(choices(project = "1")), c("1", "3"))
  expect_identical(choices("2", "1", "Français"), c("A (Nord)" = "1"))
  expect_identical(choices("1", "2"), character())
  expect_identical(unname(choices("2", c("1", "2"))), c("1", "2"))
})
