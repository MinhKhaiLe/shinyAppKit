test_that("feature flags enforce environment, role, and rollout metadata", {
  registry <- shinyappkit_feature_flags(list(
    schema_version = "shinyappkit.features.v1",
    features = list(
      operations_route = list(
        enabled = TRUE,
        stage = "stable",
        environments = c("default", "quality"),
        roles = c("operator", "admin"),
        rollout = 100
      ),
      experimental_workflow = list(
        enabled = TRUE,
        stage = "experimental",
        environments = c("quality"),
        roles = c("admin"),
        rollout = 0
      )
    )
  ))

  expect_s3_class(registry, "shinyappkit_feature_flags")
  expect_true(shinyappkit_feature_enabled(registry, "operations_route", role = "operator"))
  expect_false(shinyappkit_feature_enabled(registry, "operations_route", environment = "production", role = "operator"))
  expect_false(shinyappkit_feature_enabled(registry, "operations_route", role = "viewer"))
  expect_false(shinyappkit_feature_enabled(registry, "experimental_workflow", environment = "quality", role = "admin"))
  expect_false(shinyappkit_feature_enabled(registry, "unknown_feature"))
})

test_that("feature gates render enabled content or fallback content", {
  registry <- shinyappkit_feature_flags(list(
    features = list(
      enabled_screen = list(enabled = TRUE, roles = "*", rollout = 100),
      disabled_screen = list(enabled = FALSE, roles = "*", rollout = 100)
    )
  ))

  enabled <- paste(as.character(shinyappkit_feature_gate(
    registry,
    "enabled_screen",
    shiny::tags$span("Enabled"),
    fallback = shiny::tags$span("Fallback")
  )), collapse = "\n")

  disabled <- paste(as.character(shinyappkit_feature_gate(
    registry,
    "disabled_screen",
    shiny::tags$span("Enabled"),
    fallback = shiny::tags$span("Fallback")
  )), collapse = "\n")

  expect_match(enabled, "Enabled", fixed = TRUE)
  expect_false(grepl("Fallback", enabled, fixed = TRUE))
  expect_match(disabled, "Fallback", fixed = TRUE)
})

test_that("use_feature_flags writes and validates rollout YAML", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_feature_flags(root, app_name = "Demo App")
  path <- file.path(root, "config", "feature-flags.yml")
  validation <- validate_feature_flags(root)
  registry <- shinyappkit_feature_flags(path)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(validation, "shinyappkit_feature_flag_validation")
  expect_true(validation$passed)
  expect_true(shinyappkit_feature_enabled(registry, "operations_route", environment = "quality", role = "operator"))
  expect_false(shinyappkit_feature_enabled(registry, "experimental_workflow", environment = "quality", role = "maintainer"))
})

test_that("validate_feature_flags reports missing configuration", {
  root <- withr::local_tempdir()
  validation <- validate_feature_flags(root)

  expect_false(validation$passed)
  expect_equal(validation$results$id[[1]], "file")
})
