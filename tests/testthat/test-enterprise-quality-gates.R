test_that("run_enterprise_quality_gates returns structured passing gate results", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )

  gates <- run_enterprise_quality_gates(
    root,
    gates = c("parse", "readiness", "benchmark", "frontend", "feature_flags", "operations_slo", "performance_budget", "dependency_inventory", "data_governance", "security_controls", "license_strategy", "workflow_contract", "design_tokens", "experience_contract", "visual_review"),
    quiet = TRUE
  )

  expect_s3_class(gates, "shinyappkit_quality_gates")
  expect_true(gates$passed)
  expect_equal(gates$score, 100)
  expect_equal(gates$results$gate, c("parse", "readiness", "benchmark", "frontend", "feature_flags", "operations_slo", "performance_budget", "dependency_inventory", "data_governance", "security_controls", "license_strategy", "workflow_contract", "design_tokens", "experience_contract", "visual_review"))
  expect_true(all(gates$results$passed))
  expect_match(gates$results$evidence[gates$results$gate == "visual_review"], "3 artifacts", fixed = TRUE)
  expect_match(gates$results$evidence[gates$results$gate == "visual_review"], "browser capture pipeline", fixed = TRUE)
  expect_match(gates$results$evidence[gates$results$gate == "visual_review"], "CI artifacts", fixed = TRUE)
})

test_that("run_enterprise_quality_gates reports parse failures", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "R"), recursive = TRUE)
  writeLines("broken <- function(", file.path(root, "R", "broken.R"))

  gates <- run_enterprise_quality_gates(root, gates = "parse", quiet = TRUE)

  expect_s3_class(gates, "shinyappkit_quality_gates")
  expect_false(gates$passed)
  expect_equal(gates$score, 0)
  expect_equal(gates$results$status, "failed")
  expect_match(gates$results$output, "broken.R", fixed = TRUE)
})
