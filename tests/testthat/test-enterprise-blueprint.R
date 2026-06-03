test_that("enterprise_blueprint exposes the ShinyAppKit capability model", {
  blueprint <- enterprise_blueprint()

  expect_s3_class(blueprint, "shinyappkit_blueprint")
  expect_named(blueprint$capabilities)
  expect_true("quality" %in% names(blueprint$capabilities))
  expect_true("routing" %in% names(blueprint$capabilities))
  expect_true("internationalization" %in% names(blueprint$capabilities))
  expect_true("feature_flags" %in% names(blueprint$capabilities))
  expect_true("operations_slo" %in% names(blueprint$capabilities))
  expect_true("performance_budget" %in% names(blueprint$capabilities))
  expect_true("dependency_inventory" %in% names(blueprint$capabilities))
  expect_true("data_governance" %in% names(blueprint$capabilities))
  expect_true("security_controls" %in% names(blueprint$capabilities))
  expect_true("workflow_contract" %in% names(blueprint$capabilities))
  expect_true("action_registry" %in% names(blueprint$capabilities))
  expect_true("design_tokens" %in% names(blueprint$capabilities))
  expect_true("experience_contract" %in% names(blueprint$capabilities))
  expect_true("visual_review" %in% names(blueprint$capabilities))
  expect_true("runtime_governance" %in% names(blueprint$capabilities))
  expect_true("single-command enterprise stack scaffolding" %in% blueprint$differentiators)
  expect_true(any(grepl("route registry", blueprint$differentiators, fixed = TRUE)))
})

test_that("validate_enterprise_readiness scores a scaffolded project", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "R", "modules"), recursive = TRUE)
  dir.create(file.path(root, "tests", "testthat"), recursive = TRUE)
  dir.create(file.path(root, ".github", "workflows"), recursive = TRUE)
  dir.create(file.path(root, "config"), recursive = TRUE)

  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app.",
    "Imports: shiny, box, bslib, logger",
    "Suggests: testthat",
    "Config/testthat/edition: 3"
  ), file.path(root, "DESCRIPTION"))

  writeLines("{}", file.path(root, "renv.lock"))
  writeLines("box::use(shiny)\n# Contract.marker: type=reactiveValues", file.path(root, "R", "modules", "demo_mod.R"))
  writeLines("shinyappkit_router(list(shinyappkit_route('overview', 'Overview')))", file.path(root, "R", "routes.R"))
  writeLines("default:\n  app:\n    name: demoapp", file.path(root, "config", "shinyappkit.yml"))
  writeLines("key,en,de\napp.title,Demo App,Demo App", file.path(root, "config", "i18n.csv"))
  use_feature_flags(root, app_name = "Demo App")
  use_operations_slo(root, app_name = "Demo App")
  use_performance_budget(root, app_name = "Demo App")
  build_dependency_inventory(root)
  use_data_governance(root, app_name = "Demo App")
  use_security_controls(root, app_name = "Demo App")
  use_workflow_contract(root, app_name = "Demo App")
  use_design_tokens(root, app_name = "Demo App")
  use_experience_contract(root, app_name = "Demo App")
  use_visual_review(root, app_name = "Demo App")
  writeLines("library(testthat)", file.path(root, "tests", "testthat.R"))
  writeLines("test_that('demo', expect_true(TRUE))", file.path(root, "tests", "testthat", "test-demo.R"))
  writeLines("shinytest2::AppDriver", file.path(root, "tests", "testthat", "test-e2e.R"))
  writeLines("name: ci", file.path(root, ".github", "workflows", "ci.yml"))
  writeLines("FROM rocker/shiny", file.path(root, "Dockerfile"))
  writeLines("lintr::lint_package()", file.path(root, ".lintr"))
  writeLines("# Demo", file.path(root, "README.md"))
  writeLines("theme <- shinyappkit_theme()", file.path(root, "R", "theme.R"))
  writeLines("shinyappkit_audit_event('session_start')", file.path(root, "R", "observability.R"))
  build_deployment_manifest(root)

  readiness <- validate_enterprise_readiness(root, quiet = TRUE)

  expect_s3_class(readiness, "shinyappkit_readiness")
  expect_gte(readiness$score, 90)
  expect_equal(readiness$level, "state_of_the_art_ready")
})
