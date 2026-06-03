test_that("use_performance_budget writes and validates performance evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_performance_budget(root, app_name = "Demo App")
  path <- file.path(root, "ops", "shinyappkit-performance.yml")
  budget <- shinyappkit_performance_budget(root)
  targets <- shinyappkit_performance_targets(budget)
  validation <- validate_performance_budget(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(budget, "shinyappkit_performance_budget")
  expect_s3_class(validation, "shinyappkit_performance_budget_validation")
  expect_true(validation$passed)
  expect_true(all(c("interactive_latency_ms", "startup_time_ms", "memory_mb", "concurrent_sessions") %in% targets$id))
  expect_true(all(nzchar(targets$evidence)))
})

test_that("use_performance_budget is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_performance_budget(root)
  second <- use_performance_budget(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_performance_budget reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()
  missing <- validate_performance_budget(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "ops"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.performance.v1",
    "app: Demo",
    "targets:",
    "  interactive_latency_ms:",
    "    p95: 9000"
  ), file.path(root, "ops", "shinyappkit-performance.yml"))

  incomplete <- validate_performance_budget(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "targets"))
  expect_true(any(incomplete$results$id == "load_test"))
  expect_true(any(incomplete$results$id == "regression_policy"))
})
