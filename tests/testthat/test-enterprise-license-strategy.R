test_that("use_license_strategy writes and validates a release license strategy", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app.",
    "License: Proprietary"
  ), file.path(root, "DESCRIPTION"))

  action <- use_license_strategy(root, app_name = "Demo App")

  expect_equal(action$action, "written")
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-license-strategy.yml")))

  strategy <- shinyappkit_license_strategy(root)
  expect_s3_class(strategy, "shinyappkit_license_strategy")
  expect_equal(strategy$schema_version, "shinyappkit.license_strategy.v1")
  expect_true(strategy$package$non_standard_license)
  expect_true(strategy$package$r_cmd_check_note_expected)
  expect_equal(strategy$decision$status, "approved_internal")
  expect_true(strategy$release_controls$blocks_external_release)

  obligations <- shinyappkit_license_obligations(strategy)
  expect_true(all(c("license_notice", "dependency_license_review", "r_cmd_check_note_review") %in% obligations$id))
  expect_true(all(obligations$required))

  validation <- validate_license_strategy(root)
  expect_s3_class(validation, "shinyappkit_license_validation")
  expect_true(validation$passed)
  expect_true(all(validation$results$passed))
})

test_that("validate_license_strategy rejects external release without approval", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app.",
    "License: Proprietary"
  ), file.path(root, "DESCRIPTION"))
  use_license_strategy(root)

  file <- file.path(root, "governance", "shinyappkit-license-strategy.yml")
  strategy <- yaml::read_yaml(file)
  strategy$audience$external_distribution <- TRUE
  yaml::write_yaml(strategy, file)

  validation <- validate_license_strategy(root)

  expect_false(validation$passed)
  expect_false(validation$results$passed[validation$results$id == "external_distribution_guard"])
})
