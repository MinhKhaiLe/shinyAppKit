test_that("{{APP_NAME}} satisfies the ShinyAppKit enterprise baseline", {
  readiness <- {{FRAMEWORK_PACKAGE}}::validate_enterprise_readiness(
    path = testthat::test_path("..", ".."),
    quiet = TRUE
  )

  expect_s3_class(readiness, "shinyappkit_readiness")
  expect_gte(readiness$score, 75)
})

