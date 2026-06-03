test_that("build_deployment_manifest writes and validates promotion evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: deployapp",
    "Title: Deploy App",
    "Version: 1.2.3",
    "Description: Deployment manifest app."
  ), file.path(root, "DESCRIPTION"))

  manifest <- build_deployment_manifest(
    root,
    image = "registry.example.com/deployapp",
    required_secrets = c("DB_DSN", "API_TOKEN")
  )

  expect_s3_class(manifest, "shinyappkit_deployment_manifest")
  expect_true(file.exists(manifest$file))
  expect_true(manifest$validation$passed)
  expect_equal(manifest$manifest$metadata$app_name, "deployapp")
  expect_equal(manifest$manifest$image$name, "registry.example.com/deployapp")
  expect_equal(length(manifest$manifest$environments), 2)

  validation <- validate_deployment_manifest(root)
  expect_s3_class(validation, "shinyappkit_deployment_validation")
  expect_true(validation$passed)
})

test_that("validate_deployment_manifest reports incomplete manifests", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "deploy"), recursive = TRUE)
  yaml::write_yaml(
    list(
      schema_version = "shinyappkit.deployment.v1",
      metadata = list(app_name = "broken", version = "0.0.1")
    ),
    file.path(root, "deploy", "shinyappkit-deployment.yml")
  )

  validation <- validate_deployment_manifest(root)

  expect_false(validation$passed)
  expect_true(any(validation$results$id == "image" & !validation$results$passed))
  expect_true(any(validation$results$id == "environments" & !validation$results$passed))
})

test_that("use_enterprise_stack writes deployment manifest and gate passes", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: stackdeploy",
    "Title: Stack Deploy",
    "Version: 0.0.1",
    "Description: Stack deployment manifest app.",
    "Imports: shiny, box, bslib, logger",
    "Suggests: testthat",
    "Config/testthat/edition: 3"
  ), file.path(root, "DESCRIPTION"))

  actions <- use_enterprise_stack(root, ci = "github")
  manifest <- file.path(root, "deploy", "shinyappkit-deployment.yml")

  expect_true(file.exists(manifest))
  expect_true(any(actions$path == normalizePath(manifest, winslash = "/", mustWork = FALSE)))
  expect_true(validate_deployment_manifest(root)$passed)

  gates <- run_enterprise_quality_gates(root, gates = "deployment_manifest", quiet = TRUE)
  expect_true(gates$passed)
  expect_equal(gates$score, 100)
})
