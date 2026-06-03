test_that("{{APP_NAME}} launches in a browser smoke test", {
  testthat::skip_if_not(
    identical(tolower(Sys.getenv("SHINYAPPKIT_RUN_E2E", "false")), "true"),
    "Set SHINYAPPKIT_RUN_E2E=true to run browser smoke tests."
  )
  testthat::skip_if_not_installed("shinytest2")

  app <- shinytest2::AppDriver$new(
    app_dir = testthat::test_path("..", ".."),
    name = "{{APP_NAME_LOWER}}-smoke"
  )
  withr::defer(app$stop(), testthat::teardown_env())

  app$expect_no_js_errors()
})
