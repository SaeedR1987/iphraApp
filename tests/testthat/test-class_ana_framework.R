# Tests for the ANA framework, its reference resources and loaders.
# These live in iphraApp because ANAFramework, reference_objectives.xlsx,
# reference_indicator_bank.xlsx and ana_framework.svg are owned by this package.

.skip_if_no_ana_resources <- function() {
  skip_if_not(
    nzchar(.ana_resource_path("reference_objectives.xlsx")) &&
      nzchar(.ana_resource_path("reference_indicator_bank.xlsx")),
    "ANA resources not available"
  )
}

test_that("load_objective_schema and load_indicator_bank read iphraApp resources", {
  .skip_if_no_ana_resources()
  obj <- suppressMessages(load_objective_schema())
  ind <- suppressMessages(load_indicator_bank())
  expect_true(is.data.frame(obj))
  expect_gt(nrow(obj), 0)
  expect_true(all(c("objective_code", "sector") %in% names(obj)))
  expect_true(is.data.frame(ind))
  expect_gt(nrow(ind), 0)
  expect_true("indicator_code" %in% names(ind))
})

test_that("ANA reference files are no longer shipped by phr", {
  for (f in c("reference_objectives.xlsx", "reference_indicator_bank.xlsx", "ana_framework.svg")) {
    expect_identical(system.file("resources", f, package = "phr"), "")
  }
})

test_that("restore_framework rebuilds an ANAFramework via framework_constructors", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  exported <- list(class = "ANAFramework", primary_objectives = "1")
  suppressMessages(
    fw <- phr::restore_framework(
      exported,
      framework_constructors = list(ANAFramework = function() ANAFramework$new())
    )
  )
  expect_true(inherits(fw, "ANAFramework"))
  expect_equal(fw$primary_objectives, "1")
})

test_that("ANAFramework initializes with master_objectives_schema from reference_objectives.xlsx", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  expect_true(is.data.frame(af$master_objectives_schema))
  expect_gt(nrow(af$master_objectives_schema), 0)
})

test_that("ANAFramework initializes with master_indicator_bank from reference_indicator_bank.xlsx", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  expect_true(is.data.frame(af$master_indicator_bank))
  expect_gt(nrow(af$master_indicator_bank), 0)
})

test_that("ANAFramework initializes modified_indicator_bank equal to master_indicator_bank", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  expect_equal(nrow(af$modified_indicator_bank), nrow(af$master_indicator_bank))
})

test_that("ANAFramework inherits Framework methods", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  expect_true(inherits(af, "Framework"))
})

test_that("Protocol$new(framework = ANAFramework$new()) stores an ANAFramework", {
  .skip_if_no_ana_resources()
  suppressMessages(p <- phr::Protocol$new(framework = ANAFramework$new()))
  expect_true(inherits(p$framework, "ANAFramework"))
  expect_true(inherits(p$framework, "Framework"))
})

test_that("ANAFramework auto-loads master_svg from ana_framework.svg", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  expect_false(is.null(af$master_svg))
  expect_true(nzchar(af$master_svg))
  expect_true(grepl("<svg", af$master_svg))
})

test_that("ANAFramework inherits modify_adjusted_schema from Framework and filters by objective_code", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  skip_if(is.null(af$master_objectives_schema))
  skip_if(!"objective_code" %in% names(af$master_objectives_schema))

  available_codes <- unique(af$master_objectives_schema$objective_code)
  skip_if(length(available_codes) == 0)

  code <- available_codes[[1]]
  suppressMessages(af$modify_adjusted_schema(code))
  expect_true(is.data.frame(af$modified_objectives_schema))
  expect_true(nrow(af$modified_objectives_schema) > 0)
  expect_true(all(af$modified_objectives_schema$objective_code == code))
})

test_that("ANAFramework inherited modify_adjusted_schema errors without master_objectives_schema", {
  suppressMessages(af <- ANAFramework$new())
  af$master_objectives_schema <- NULL
  expect_error(af$modify_adjusted_schema(101))
})

test_that("ANAFramework$modify_adjusted_svg colours correct sub_pillar blocks", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  skip_if(is.null(af$master_objectives_schema) || is.null(af$master_svg))
  skip_if(!"objective_code" %in% names(af$master_objectives_schema))

  available_codes <- unique(af$master_objectives_schema$objective_code)
  available_codes <- available_codes[!is.na(available_codes)]
  skip_if(length(available_codes) == 0)

  af$primary_objectives <- available_codes[1]
  suppressMessages(af$modify_adjusted_svg())

  expect_false(is.null(af$adjusted_svg))
  expect_true(nzchar(af$adjusted_svg))
})

test_that("ANAFramework$modify_adjusted_svg warns when master_svg is NULL", {
  suppressMessages(af <- ANAFramework$new())
  af$master_svg <- NULL
  schema <- data.frame(
    sector = "Health",
    pillar = "Morbidity",
    sub_pillar = "HealthStatus",
    short_objective = "H1",
    text_objective = "Obj 1",
    objective_code = 1L,
    stringsAsFactors = FALSE
  )
  af$master_objectives_schema <- schema
  af$modified_objectives_schema <- schema
  expect_warning(af$modify_adjusted_svg())
})

test_that("ANAFramework initializes adjusted_svg to match master_svg", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  skip_if(is.null(af$master_svg))
  expect_equal(af$adjusted_svg, af$master_svg)
})

test_that("ANAFramework$modify_adjusted_svg uses objective codes to colour sub-pillars", {
  .skip_if_no_ana_resources()
  suppressMessages(af <- ANAFramework$new())
  skip_if(is.null(af$master_objectives_schema) || is.null(af$master_svg))
  skip_if(!"objective_code" %in% names(af$master_objectives_schema))

  available_codes <- unique(af$master_objectives_schema$objective_code)
  available_codes <- available_codes[!is.na(available_codes)]
  skip_if(length(available_codes) < 2)

  af$primary_objectives <- available_codes[1]
  af$secondary_objectives <- available_codes[2]
  suppressMessages(af$modify_adjusted_svg())

  expect_false(is.null(af$adjusted_svg))
  expect_true(nzchar(af$adjusted_svg))
  # At least one coloured block should appear
  has_colour <- grepl("#90EE90", af$adjusted_svg) ||
    grepl("#ADD8E6", af$adjusted_svg) ||
    grepl("#DDA0DD", af$adjusted_svg)
  expect_true(has_colour)
})


test_that("ANAFramework allows setting secondary_ana_goal through the protocol", {
  .skip_if_no_ana_resources()
  p <- suppressMessages(phr::SurveyProtocol$new(framework = ANAFramework$new()))
  p$set(field = "framework", member = "secondary_ana_goal", value = TRUE)
  expect_true(p$get(field = "framework", member = "secondary_ana_goal"))
})
