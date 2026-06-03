test_that("shinyappkit_i18n_catalog translates labels with fallback and interpolation", {
  catalog <- shinyappkit_i18n_catalog(data.frame(
    key = c("greeting", "status", "fallback_only"),
    en = c("Hello {name}", "Ready", "Fallback"),
    de = c("Hallo {name}", "Bereit", ""),
    context = c("Header", "Badge", "Fallback"),
    stringsAsFactors = FALSE
  ))

  expect_s3_class(catalog, "shinyappkit_i18n_catalog")
  expect_equal(shinyappkit_i18n_locales(catalog), c("en", "de"))
  expect_equal(
    shinyappkit_i18n_translate(catalog, "greeting", locale = "de", name = "Team"),
    "Hallo Team"
  )
  expect_equal(
    shinyappkit_i18n_translate(catalog, "fallback_only", locale = "de"),
    "Fallback"
  )
  expect_equal(
    shinyappkit_i18n_translate(catalog, "missing_key"),
    "missing_key"
  )
  expect_error(
    shinyappkit_i18n_translate(catalog, "missing_key", .missing = "error"),
    "Missing translation key"
  )
})

test_that("use_i18n_catalog writes a reviewable starter catalog", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_i18n_catalog(root, app_name = "Demo App")
  path <- file.path(root, "config", "i18n.csv")

  expect_equal(action$action, "written")
  expect_true(file.exists(path))

  catalog <- shinyappkit_i18n_catalog(path)
  expect_equal(shinyappkit_i18n_translate(catalog, "app.title", locale = "en"), "Demo App")
  expect_equal(shinyappkit_i18n_translate(catalog, "nav.overview", locale = "de"), "Uebersicht")
})

test_that("shinyappkit_i18n_ui renders a compact locale selector", {
  catalog <- shinyappkit_i18n_catalog(data.frame(
    key = "app.title",
    en = "App",
    de = "App",
    stringsAsFactors = FALSE
  ))

  html <- paste(as.character(shinyappkit_i18n_ui(catalog, selected = "de")), collapse = "\n")

  expect_match(html, "id=\"locale\"", fixed = TRUE)
  expect_match(html, "Language", fixed = TRUE)
  expect_match(html, "value=\"de\" selected", fixed = TRUE)
})
