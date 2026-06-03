test_that("use_visual_review writes and validates responsive UI evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: visualapp",
    "Title: Visual App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_visual_review(root, app_name = "Visual App")
  path <- file.path(root, "ux", "shinyappkit-visual-review.yml")
  review <- shinyappkit_visual_review(root)
  scenarios <- shinyappkit_visual_scenarios(review)
  validation <- validate_visual_review(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(review, "shinyappkit_visual_review")
  expect_s3_class(validation, "shinyappkit_visual_review_validation")
  expect_true(validation$passed)
  expect_true(all(c("desktop", "tablet", "mobile") %in% names(review$viewports)))
  expect_true(all(c("overview_default", "command_palette_search", "operations_health_mobile") %in% scenarios$id))
  expect_true(any(grepl("command palette", scenarios$assertions, fixed = TRUE)))
})

test_that("visual review artifacts are generated and validated", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: visualartifacts",
    "Title: Visual Artifacts",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))
  use_visual_review(root, app_name = "Visual Artifacts")

  missing <- validate_visual_review_artifacts(root)
  expect_false(missing$passed)
  expect_true(all(c("artifact_dir", "manifest", "files", "checksums") %in% missing$results$id[!missing$results$passed]))

  artifacts <- build_visual_review_artifacts(root, overwrite = TRUE)
  validation <- validate_visual_review_artifacts(root)

  expect_s3_class(artifacts, "shinyappkit_visual_artifacts")
  expect_s3_class(validation, "shinyappkit_visual_artifact_validation")
  expect_true(validation$passed)
  expect_true(file.exists(artifacts$manifest))
  expect_equal(nrow(artifacts$artifacts), 3)
  expect_true(all(file.exists(artifacts$artifacts$file)))
  expect_true(all(grepl("\\.png$", artifacts$artifacts$file, ignore.case = TRUE)))
  expect_gt(min(artifacts$artifacts$size), 1000)
  expect_true(all(nzchar(artifacts$artifacts$sha256)))
})

test_that("use_visual_review is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_visual_review(root)
  second <- use_visual_review(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_visual_review reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()

  missing <- validate_visual_review(root)
  expect_false(missing$passed)
  expect_equal(missing$results$id[!missing$results$passed], "file")

  dir.create(file.path(root, "ux"), recursive = TRUE)
  yaml::write_yaml(
    list(
      schema_version = "shinyappkit.visual_review.v1",
      app = "Incomplete",
      viewports = list(desktop = list(width = 1440, height = 900, density = "comfortable"))
    ),
    file.path(root, "ux", "shinyappkit-visual-review.yml")
  )

  incomplete <- validate_visual_review(root)
  expect_false(incomplete$passed)
  expect_true(all(c("viewports", "scenarios", "layout", "accessibility", "regression_policy", "evidence") %in% incomplete$results$id[!incomplete$results$passed]))
})
