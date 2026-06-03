test_that("use_frontend_pipeline scaffolds Node build assets", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo enterprise app."
  ), file.path(root, "DESCRIPTION"))

  actions <- use_frontend_pipeline(root, app_name = "Demo App")

  expect_true(file.exists(file.path(root, "package.json")))
  expect_true(file.exists(file.path(root, "eslint.config.js")))
  expect_true(file.exists(file.path(root, ".prettierrc")))
  expect_true(file.exists(file.path(root, "www", "src", "js", "main.js")))
  expect_true(file.exists(file.path(root, "www", "src", "scss", "main.scss")))
  expect_true(file.exists(file.path(root, "www", "dist", "app.js")))
  expect_true(file.exists(file.path(root, "www", "dist", "app.css")))
  expect_true(file.exists(file.path(root, "playwright.config.js")))
  expect_true(file.exists(file.path(root, "tests", "visual", "shinyappkit-visual-capture.spec.js")))

  package_json <- paste(readLines(file.path(root, "package.json"), warn = FALSE), collapse = "\n")
  expect_match(package_json, "esbuild")
  expect_match(package_json, "sass")
  expect_match(package_json, "eslint")
  expect_match(package_json, "@playwright/test", fixed = TRUE)
  expect_match(package_json, "visual:capture", fixed = TRUE)
  expect_match(package_json, "yaml")
  capture_validation <- validate_visual_capture_pipeline(root)
  expect_s3_class(capture_validation, "shinyappkit_visual_capture_validation")
  expect_true(capture_validation$passed)
  expect_equal(
    capture_validation$results$evidence[capture_validation$results$id == "ci_artifacts"],
    "no CI workflow configured"
  )
  expect_true(all(actions$action == "written"))
})

test_that("use_visual_capture_pipeline patches existing package metadata", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: visualcapture",
    "Title: Visual Capture",
    "Version: 0.0.1",
    "Description: Demo enterprise app."
  ), file.path(root, "DESCRIPTION"))
  writeLines(
    '{"name":"visualcapture","version":"0.0.0","private":true,"type":"module","scripts":{"build":"echo build"},"devDependencies":{}}',
    file.path(root, "package.json")
  )

  actions <- use_visual_capture_pipeline(root, app_name = "Visual Capture")
  validation <- validate_visual_capture_pipeline(root)
  package_json <- paste(readLines(file.path(root, "package.json"), warn = FALSE), collapse = "\n")

  expect_true(file.exists(file.path(root, "playwright.config.js")))
  expect_true(file.exists(file.path(root, "tests", "visual", "shinyappkit-visual-capture.spec.js")))
  expect_true(any(actions$action == "updated"))
  expect_match(package_json, "visual:capture", fixed = TRUE)
  expect_match(package_json, "@playwright/test", fixed = TRUE)
  expect_true(validation$passed)
})

test_that("validate_visual_capture_pipeline requires CI artifact upload when CI exists", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: visualci",
    "Title: Visual CI",
    "Version: 0.0.1",
    "Description: Demo enterprise app."
  ), file.path(root, "DESCRIPTION"))

  use_visual_capture_pipeline(root, app_name = "Visual CI")
  dir.create(file.path(root, ".github", "workflows"), recursive = TRUE)
  writeLines(c(
    "name: ci",
    "jobs:",
    "  quality:",
    "    runs-on: ubuntu-latest",
    "    steps:",
    "      - run: npm run visual:capture"
  ), file.path(root, ".github", "workflows", "quality.yml"))

  validation <- validate_visual_capture_pipeline(root)
  expect_false(validation$passed)
  expect_false(validation$results$passed[validation$results$id == "ci_artifacts"])

  writeLines(c(
    "name: ci",
    "jobs:",
    "  quality:",
    "    runs-on: ubuntu-latest",
    "    steps:",
    "      - run: npm run visual:capture",
    "      - uses: actions/upload-artifact@v4",
    "        with:",
    "          name: shinyappkit-visual-review",
    "          path: |",
    "            release/visual/**/*.png",
    "            release/visual/shinyappkit-visual-artifacts.yml",
    "            release/visual/playwright-report/**"
  ), file.path(root, ".github", "workflows", "quality.yml"))

  validation <- validate_visual_capture_pipeline(root)
  expect_true(validation$passed)
  expect_true(validation$results$passed[validation$results$id == "ci_artifacts"])
  expect_match(
    validation$results$evidence[validation$results$id == "ci_artifacts"],
    "uploads release/visual",
    fixed = TRUE
  )
})
