test_that("build_enterprise_showcase_evidence records generated app proof", {
  root <- withr::local_tempdir()
  output_dir <- file.path(root, "governance")
  app_dir <- file.path(root, "showcase")

  evidence <- build_enterprise_showcase_evidence(
    output_dir = output_dir,
    app_dir = app_dir,
    include_session = FALSE
  )

  expect_s3_class(evidence, "shinyappkit_showcase_evidence")
  expect_true(file.exists(evidence$yaml))
  expect_true(file.exists(evidence$markdown))
  expect_true(file.exists(file.path(app_dir, "app.R")))
  expect_true(file.exists(file.path(app_dir, "renv.lock")))
  expect_false(file.exists(file.path(app_dir, ".Rprofile")))

  expect_equal(evidence$evidence$app$readiness$score, 100)
  expect_equal(evidence$evidence$app$readiness$level, "state_of_the_art_ready")
  expect_equal(evidence$evidence$quality_gates$score, 100)
  expect_true(evidence$evidence$quality_gates$passed)
  expect_true(evidence$evidence$license_strategy$passed)
  expect_equal(evidence$evidence$benchmark$shinyappkit_score, 100)
  expect_equal(length(evidence$evidence$benchmark$gaps), 0)
  expect_true(evidence$evidence$visual_review$passed)
  expect_true(evidence$evidence$visual_review$artifacts_passed)
  expect_true(evidence$evidence$visual_review$capture_pipeline_passed)
  expect_true(evidence$evidence$visual_review$ci_artifacts_passed)
  expect_equal(evidence$evidence$visual_review$artifact_count, 3)
  expect_true(all(c("desktop", "tablet", "mobile") %in% evidence$evidence$visual_review$viewports))
  expect_true(file.exists(file.path(app_dir, "release", "visual", "shinyappkit-visual-artifacts.yml")))

  yml <- yaml::read_yaml(evidence$yaml)
  expect_equal(yml$generator$function_call, "build_enterprise_showcase_evidence()")
  expect_equal(yml$app$readiness$score, 100)
  expect_true(yml$license_strategy$passed)
  expect_true(yml$reproducibility$immediate_runnable)
  expect_equal(yml$visual_review$artifact_count, 3)
  expect_true(yml$visual_review$capture_pipeline_passed)
  expect_true(yml$visual_review$ci_artifacts_passed)

  markdown <- paste(readLines(evidence$markdown, warn = FALSE), collapse = "\n")
  expect_match(markdown, "ShinyAppKit Showcase Evidence", fixed = TRUE)
  expect_match(markdown, "Visual Scenarios", fixed = TRUE)
  expect_match(markdown, "Visual Artifacts", fixed = TRUE)
  expect_match(markdown, "Browser capture pipeline", fixed = TRUE)
  expect_match(markdown, "CI visual artifact upload", fixed = TRUE)
  expect_match(markdown, "License strategy", fixed = TRUE)
  expect_match(markdown, "Quality Gates", fixed = TRUE)
})
