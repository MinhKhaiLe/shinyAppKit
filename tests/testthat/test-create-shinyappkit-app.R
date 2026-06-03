test_that("create_shinyappkit_app creates an enterprise Shiny project", {
  root <- file.path(withr::local_tempdir(), "quality-dashboard")

  result <- create_shinyappkit_app(
    path = root,
    title = "Quality Dashboard",
    desc = "Generated enterprise test app.",
    renv = FALSE,
    ci = "github"
  )

  expect_true(file.exists(file.path(root, "DESCRIPTION")))
  expect_true(file.exists(file.path(root, "app.R")))
  expect_true(file.exists(file.path(root, "R", "modules", "overview_mod.R")))
  expect_true(file.exists(file.path(root, ".github", "workflows", "shinyappkit-quality.yml")))
  expect_true(file.exists(file.path(root, "package.json")))
  expect_true(file.exists(file.path(root, "playwright.config.js")))
  expect_true(file.exists(file.path(root, "tests", "visual", "shinyappkit-visual-capture.spec.js")))
  expect_true(file.exists(file.path(root, "ux", "shinyappkit-experience.yml")))
  expect_true(file.exists(file.path(root, "ux", "shinyappkit-visual-review.yml")))
  expect_true(file.exists(file.path(root, "release", "visual", "shinyappkit-visual-artifacts.yml")))
  expect_true(file.exists(file.path(root, "release", "visual", "overview-desktop.png")))
  expect_true(file.exists(file.path(root, "release", "visual", "command-palette-tablet.png")))
  expect_true(file.exists(file.path(root, "release", "visual", "operations-mobile.png")))
  expect_true(file.exists(file.path(root, "config", "i18n.csv")))
  expect_true(file.exists(file.path(root, "config", "feature-flags.yml")))
  expect_true(file.exists(file.path(root, "ops", "shinyappkit-slo.yml")))
  expect_true(file.exists(file.path(root, "ops", "shinyappkit-performance.yml")))
  expect_true(file.exists(file.path(root, "compliance", "shinyappkit-dependencies.yml")))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-data-governance.yml")))
  expect_true(file.exists(file.path(root, "security", "shinyappkit-security.yml")))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-license-strategy.yml")))
  expect_true(file.exists(file.path(root, "governance", "shinyappkit-workflows.yml")))
  expect_true(file.exists(file.path(root, "www", "dist", "app.css")))
  expect_true(file.exists(file.path(root, "www", "dist", "app.js")))
  expect_true(file.exists(file.path(root, "deploy", "shinyappkit-deployment.yml")))
  expect_true(file.exists(file.path(root, "docs", "adr", "0001-shinyappkit-enterprise-standard.md")))
  expect_true(file.exists(file.path(root, "ux", "shinyappkit-design-tokens.yml")))
  app <- paste(readLines(file.path(root, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(app, "shinyappkit_screen", fixed = TRUE)
  expect_match(app, "shinyappkit_action", fixed = TRUE)
  expect_match(app, "shinyappkit_actions", fixed = TRUE)
  expect_match(app, "shinyappkit_command_palette", fixed = TRUE)
  expect_match(app, "shinyappkit_feature_flags", fixed = TRUE)
  expect_match(app, "shinyappkit_feature_enabled", fixed = TRUE)
  expect_match(app, "shinyappkit_i18n_catalog", fixed = TRUE)
  expect_match(app, "shinyappkit_i18n_translate", fixed = TRUE)
  expect_match(app, "shinyappkit_router", fixed = TRUE)
  expect_match(app, "shinyappkit_route", fixed = TRUE)
  expect_match(app, "shinyappkit_router_ui", fixed = TRUE)
  expect_match(app, "shinyappkit_metric", fixed = TRUE)
  expect_match(app, "shinyappkit_status_badge", fixed = TRUE)
  expect_s3_class(result$readiness, "shinyappkit_readiness")
  expect_gte(result$readiness$score, 90)
  expect_true(validate_visual_review_artifacts(root)$passed)
  expect_true(validate_visual_capture_pipeline(root)$passed)
  expect_true(validate_license_strategy(root)$passed)
})

test_that("create_shinyappkit_app default path records a reproducible enterprise lockfile", {
  root <- file.path(withr::local_tempdir(), "enterprise-showcase")

  result <- create_shinyappkit_app(
    path = root,
    title = "Enterprise Showcase",
    desc = "Generated enterprise showcase app.",
    ci = "github"
  )

  lockfile <- file.path(root, "renv.lock")
  expect_true(file.exists(lockfile))
  expect_gt(file.info(lockfile)$size, 0)
  expect_false(file.exists(file.path(root, ".Rprofile")))

  lock <- jsonlite::fromJSON(lockfile)
  packages <- names(lock$Packages)
  expect_true(all(c("bslib", "box", "shinyAppKit", "renv", "shiny") %in% packages))
  expect_equal(result$readiness$score, 100)
  expect_equal(result$readiness$level, "state_of_the_art_ready")
})
