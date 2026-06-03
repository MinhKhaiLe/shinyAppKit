test_that("build_release_candidate_bundle writes release candidate artifacts", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )

  bundle <- build_release_candidate_bundle(
    root,
    output_dir = file.path(root, "governance"),
    target_version = "0.0.0.9000",
    require_pkgdown = FALSE,
    require_demo_app = FALSE,
    require_positioning = FALSE,
    require_prod_release = FALSE,
    include_session = FALSE
  )

  expect_s3_class(bundle, "shinyappkit_release_candidate_bundle")
  expect_true(file.exists(bundle$yaml))
  expect_true(file.exists(bundle$markdown))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-release-evidence.yml")))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-release-evidence.md")))
  expect_true(bundle$passed)
  expect_equal(bundle$status, "release_ready")
  expect_true(bundle$technical_ready)
  expect_equal(length(bundle$blockers), 0)
  expect_gte(bundle$readiness$score, 90)
  expect_equal(bundle$quality_gates$score, 100)
  expect_true(any(bundle$checks$id == "release_evidence"))

  yaml <- yaml::read_yaml(bundle$yaml)
  expect_equal(yaml$schema_version, "shinyappkit.release_candidate.v1")
  expect_equal(yaml$status, "release_ready")
  expect_equal(yaml$release_evidence$readiness_score, bundle$release_evidence$readiness_score)

  markdown <- paste(readLines(bundle$markdown, warn = FALSE), collapse = "\n")
  expect_match(markdown, "ShinyAppKit Release Candidate", fixed = TRUE)
  expect_match(markdown, "Gate Results", fixed = TRUE)
})

test_that("validate_release_candidate_bundle reports version and production blockers", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )
  build_release_candidate_bundle(
    root,
    output_dir = file.path(root, "governance"),
    target_version = "0.0.0.9000",
    require_pkgdown = FALSE,
    require_demo_app = FALSE,
    require_positioning = FALSE,
    require_prod_release = FALSE,
    include_session = FALSE
  )

  validation <- validate_release_candidate_bundle(
    root,
    output_dir = file.path(root, "governance"),
    target_version = "2.0.0",
    require_pkgdown = FALSE,
    require_demo_app = FALSE,
    require_positioning = FALSE,
    require_prod_release = TRUE
  )

  expect_s3_class(validation, "shinyappkit_release_candidate_validation")
  expect_false(validation$passed)
  expect_true(validation$technical_ready)
  expect_equal(validation$status, "technical_ready_with_release_blockers")

  blocker_ids <- vapply(validation$blockers, `[[`, character(1), "id")
  expect_true(all(c("version", "prod_release") %in% blocker_ids))
})

test_that("validate_release_candidate_bundle blocks external release without approval", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )
  build_release_candidate_bundle(
    root,
    output_dir = file.path(root, "governance"),
    target_version = "0.0.0.9000",
    require_pkgdown = FALSE,
    require_demo_app = FALSE,
    require_positioning = FALSE,
    require_prod_release = FALSE,
    include_session = FALSE
  )

  validation <- validate_release_candidate_bundle(
    root,
    output_dir = file.path(root, "governance"),
    target_version = "0.0.0.9000",
    release_channel = "external",
    require_pkgdown = FALSE,
    require_demo_app = FALSE,
    require_positioning = FALSE,
    require_prod_release = FALSE
  )

  expect_false(validation$passed)
  blocker_ids <- vapply(validation$blockers, `[[`, character(1), "id")
  expect_true("license_strategy" %in% blocker_ids)
})
