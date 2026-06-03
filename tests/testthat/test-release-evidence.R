test_that("build_release_evidence writes YAML and Markdown release artifacts", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )

  evidence <- build_release_evidence(
    root,
    output_dir = file.path(root, "release"),
    include_session = FALSE
  )

  expect_s3_class(evidence, "shinyappkit_release_evidence")
  expect_true(file.exists(evidence$yaml))
  expect_true(file.exists(evidence$markdown))
  expect_equal(evidence$evidence$readiness$level, "state_of_the_art_ready")
  expect_gte(evidence$evidence$readiness$score, 90)
  expect_true(evidence$evidence$performance_budget$passed)
  expect_true(evidence$evidence$dependency_inventory$passed)
  expect_true(evidence$evidence$data_governance$passed)
  expect_true(evidence$evidence$security_controls$passed)
  expect_true(evidence$evidence$license_strategy$passed)
  expect_true(evidence$evidence$workflow_contract$passed)
  expect_true(evidence$evidence$design_tokens$passed)
  expect_true(evidence$evidence$experience_contract$passed)
  expect_true(evidence$evidence$visual_review$passed)
  expect_equal(evidence$evidence$visual_review$artifact_count, 3)
  expect_true(evidence$evidence$visual_review$capture_pipeline$passed)
  expect_equal(length(evidence$evidence$benchmark$gaps), 0)
  expect_false(evidence$evidence$git$available)

  yml <- yaml::read_yaml(evidence$yaml)
  expect_equal(yml$generator$framework, "ShinyAppKit")
  expect_equal(yml$benchmark$profile, "enterprise")
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "readiness"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "ops_snapshot"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "deployment_manifest"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "feature_flags"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "operations_slo"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "performance_budget"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "dependency_inventory"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "data_governance"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "security_controls"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "license_strategy"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "workflow_contract"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "design_tokens"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "experience_contract"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "visual_review"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "visual_capture"), logical(1))))
  expect_true(any(vapply(yml$quality_gates, function(gate) identical(gate$id, "visual_capture_artifacts"), logical(1))))
  expect_equal(yml$visual_review$artifact_count, 3)
  expect_true(yml$visual_review$capture_pipeline$passed)

  markdown <- paste(readLines(evidence$markdown, warn = FALSE), collapse = "\n")
  expect_match(markdown, "ShinyAppKit Release Evidence", fixed = TRUE)
  expect_match(markdown, "License strategy", fixed = TRUE)
  expect_match(markdown, "Framework Benchmark", fixed = TRUE)
  expect_match(markdown, "Quality Gates", fixed = TRUE)
})
