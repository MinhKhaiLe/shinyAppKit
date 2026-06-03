test_that("use_design_tokens writes and validates UI governance", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_design_tokens(root, app_name = "Demo App")
  path <- file.path(root, "ux", "shinyappkit-design-tokens.yml")
  tokens <- shinyappkit_design_tokens(root)
  css <- shinyappkit_design_token_css(tokens)
  validation <- validate_design_tokens(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(tokens, "shinyappkit_design_tokens")
  expect_s3_class(validation, "shinyappkit_design_token_validation")
  expect_true(validation$passed)
  expect_match(css, "--sak-color-primary: #A9003D", fixed = TRUE)
  expect_match(css, "--sak-component-button-min-height-px: 44", fixed = TRUE)
})

test_that("use_design_tokens is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_design_tokens(root)
  second <- use_design_tokens(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_design_tokens reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()
  missing <- validate_design_tokens(root)

  expect_false(missing$passed)
  expect_equal(missing$results$id[[1]], "file")

  dir.create(file.path(root, "ux"), recursive = TRUE)
  writeLines(c(
    "schema_version: shinyappkit.design_tokens.v1",
    "app: Demo",
    "colors:",
    "  primary: '#EEEEEE'",
    "  surface: '#FFFFFF'"
  ), file.path(root, "ux", "shinyappkit-design-tokens.yml"))

  incomplete <- validate_design_tokens(root)
  expect_false(incomplete$passed)
  expect_true(any(incomplete$results$id == "colors"))
  expect_true(any(incomplete$results$id == "contrast"))
  expect_true(any(incomplete$results$id == "components"))
})
