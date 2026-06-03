test_that("use_operations_slo writes and validates service objectives", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_operations_slo(root, app_name = "Demo App")
  path <- file.path(root, "ops", "shinyappkit-slo.yml")
  slo <- shinyappkit_slo(root)
  objectives <- shinyappkit_slo_objectives(slo)
  validation <- validate_operations_slo(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(slo, "shinyappkit_slo")
  expect_s3_class(validation, "shinyappkit_slo_validation")
  expect_true(validation$passed)
  expect_true(all(c("availability", "latency", "error_rate") %in% objectives$id))
  expect_true(all(nzchar(objectives$target)))
})

test_that("validate_operations_slo reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()
  missing <- validate_operations_slo(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "ops"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.slo.v1",
    "app: Demo",
    "objectives:",
    "  availability:",
    "    target: '>= 99%'"
  ), file.path(root, "ops", "shinyappkit-slo.yml"))

  incomplete <- validate_operations_slo(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "support"))
  expect_true(any(incomplete$results$id == "runbooks"))
})
