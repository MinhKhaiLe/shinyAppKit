test_that("build_enterprise_demo_app creates a validated maintained demo app", {
  root <- file.path(withr::local_tempdir(), "demo")

  build <- build_enterprise_demo_app(
    path = root,
    title = "ShinyAppKit Enterprise Demo",
    desc = "Maintained enterprise demo app for ShinyAppKit.",
    overwrite = TRUE,
    renv = FALSE
  )

  expect_s3_class(build, "shinyappkit_demo_app_build")
  expect_true(file.exists(file.path(root, "app.R")))
  expect_true(file.exists(file.path(root, "Jenkinsfile")))
  expect_true(file.exists(file.path(root, "shinyappkit-demo.yml")))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-license-strategy.yml")))

  manifest <- shinyappkit_demo_app(root)
  expect_s3_class(manifest, "shinyappkit_demo_app")
  expect_equal(manifest$schema_version, "shinyappkit.demo_app.v1")
  expect_true(all(c("overview", "operations") %in% manifest$routes))

  validation <- validate_enterprise_demo_app(root, readiness_threshold = 90)
  expect_s3_class(validation, "shinyappkit_demo_app_validation")
  expect_true(validation$passed)
  expect_true(all(validation$results$passed))

  gates <- run_enterprise_quality_gates(root, gates = "demo_app", quiet = TRUE)
  expect_true(gates$passed)
  expect_equal(gates$results$gate, "demo_app")
})

test_that("validate_enterprise_demo_app reports a missing demo app", {
  root <- file.path(withr::local_tempdir(), "missing-demo")

  validation <- validate_enterprise_demo_app(root)

  expect_false(validation$passed)
  expect_false(validation$results$passed[validation$results$id == "directory"])
})
