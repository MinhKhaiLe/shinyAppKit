test_that("build_dependency_inventory writes supply-chain evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app.",
    "License: Proprietary",
    "Imports: shiny, box, bslib, logger",
    "Suggests: testthat"
  ), file.path(root, "DESCRIPTION"))

  inventory <- build_dependency_inventory(root)
  validation <- validate_dependency_inventory(root)
  yml <- read_dependency_inventory(root)

  expect_s3_class(inventory, "shinyappkit_dependency_inventory")
  expect_s3_class(validation, "shinyappkit_dependency_inventory_validation")
  expect_true(file.exists(file.path(root, "compliance", "shinyappkit-dependencies.yml")))
  expect_true(validation$passed)
  expect_equal(yml$schema_version, "shinyappkit.dependencies.v1")
  expect_equal(yml$project$package, "demoapp")

  packages <- vapply(yml$dependencies, function(dep) dep$package, character(1))
  expect_true(all(c("shiny", "box", "bslib") %in% packages))
  expect_true(any(vapply(yml$dependencies, function(dep) nzchar(dep$status), logical(1))))
})

test_that("use_dependency_inventory is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app.",
    "License: Proprietary",
    "Imports: shiny, box, bslib"
  ), file.path(root, "DESCRIPTION"))

  first <- use_dependency_inventory(root)
  second <- use_dependency_inventory(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_dependency_inventory reports missing or incomplete evidence", {
  root <- withr::local_tempdir()
  missing <- validate_dependency_inventory(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "compliance"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.dependencies.v1",
    "project:",
    "  package: demoapp",
    "dependencies: []"
  ), file.path(root, "compliance", "shinyappkit-dependencies.yml"))

  incomplete <- validate_dependency_inventory(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "project"))
  expect_true(any(incomplete$results$id == "dependencies"))
})
