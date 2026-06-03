test_that("use_experience_contract writes and validates UX evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_experience_contract(root, app_name = "Demo App")
  path <- file.path(root, "ux", "shinyappkit-experience.yml")
  contract <- shinyappkit_experience_contract(root)
  workflows <- shinyappkit_experience_workflows(contract)
  validation <- validate_experience_contract(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(contract, "shinyappkit_experience_contract")
  expect_s3_class(validation, "shinyappkit_experience_validation")
  expect_true(validation$passed)
  expect_true(all(c("decision_review", "incident_triage") %in% workflows$id))
  expect_true(all(nzchar(workflows$success_outcome)))
})

test_that("use_experience_contract is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_experience_contract(root)
  second <- use_experience_contract(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_experience_contract reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()
  missing <- validate_experience_contract(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "ux"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.experience.v1",
    "app: Demo",
    "product:",
    "  primary_users:",
    "    - operator"
  ), file.path(root, "ux", "shinyappkit-experience.yml"))

  incomplete <- validate_experience_contract(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "workflows"))
  expect_true(any(incomplete$results$id == "accessibility"))
})
