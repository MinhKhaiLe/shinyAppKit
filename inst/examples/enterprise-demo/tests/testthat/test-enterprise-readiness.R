test_that("ShinyAppKit Enterprise Demo satisfies the ShinyAppKit enterprise baseline", {
  readiness <- shinyAppKit::validate_enterprise_readiness(
    path = testthat::test_path("..", ".."),
    quiet = TRUE
  )

  expect_s3_class(readiness, "shinyappkit_readiness")
  expect_gte(readiness$score, 75)
})
