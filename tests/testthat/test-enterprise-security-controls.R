test_that("use_security_controls writes and validates enterprise security evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: securityapp",
    "Title: Security App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_security_controls(root, app_name = "Security App")
  path <- file.path(root, "security", "shinyappkit-security.yml")
  controls <- shinyappkit_security_controls(root)
  roles <- shinyappkit_security_roles(controls)
  validation <- validate_security_controls(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(controls, "shinyappkit_security_controls")
  expect_s3_class(validation, "shinyappkit_security_validation")
  expect_true(validation$passed)
  expect_true(all(c("viewer", "operator", "maintainer", "admin") %in% roles$role))
  expect_true("authorization_denied" %in% controls$audit$required_events)
  expect_false(controls$secrets$committed_values_allowed)
})

test_that("use_security_controls is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_security_controls(root)
  second <- use_security_controls(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_security_controls reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()

  missing <- validate_security_controls(root)
  expect_false(missing$passed)
  expect_equal(missing$results$id[!missing$results$passed], "file")

  dir.create(file.path(root, "security"), recursive = TRUE)
  yaml::write_yaml(
    list(
      schema_version = "shinyappkit.security.v1",
      app = "Incomplete",
      roles = list(viewer = list(permissions = c("app:read")))
    ),
    file.path(root, "security", "shinyappkit-security.yml")
  )

  incomplete <- validate_security_controls(root)
  expect_false(incomplete$passed)
  expect_true(all(c("identity_provider", "roles", "access_control", "session", "secrets", "audit", "review") %in% incomplete$results$id[!incomplete$results$passed]))
})
