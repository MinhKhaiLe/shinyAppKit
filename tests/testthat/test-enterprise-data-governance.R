test_that("use_data_governance writes and validates data controls", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_data_governance(root, app_name = "Demo App")
  path <- file.path(root, "governance", "shinyappkit-data-governance.yml")
  governance <- shinyappkit_data_governance(root)
  sources <- shinyappkit_data_sources(governance)
  validation <- validate_data_governance(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(governance, "shinyappkit_data_governance")
  expect_s3_class(validation, "shinyappkit_data_governance_validation")
  expect_true(validation$passed)
  expect_true(all(c("operational_metrics", "user_context") %in% sources$id))
  expect_true(all(nzchar(sources$owner)))
  expect_true(any(sources$classification == "restricted"))
})

test_that("use_data_governance is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_data_governance(root)
  second <- use_data_governance(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_data_governance reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()
  missing <- validate_data_governance(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "governance"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.data_governance.v1",
    "app: Demo",
    "data_sources:",
    "  sales:",
    "    label: Sales"
  ), file.path(root, "governance", "shinyappkit-data-governance.yml"))

  incomplete <- validate_data_governance(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "data_sources"))
  expect_true(any(incomplete$results$id == "privacy"))
})
