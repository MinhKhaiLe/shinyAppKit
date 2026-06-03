test_that("ShinyAppKit UX primitives render accessible enterprise shell markup", {
  screen <- shinyappkit_screen(
    title = "Quality Cockpit",
    eyebrow = "Operations",
    subtitle = "Stable screen with visible state and actions.",
    status = shinyappkit_status_badge("Ready", "success"),
    actions = shinyappkit_action_bar(
      shiny::actionButton("refresh", "Refresh"),
      aria_label = "Quality cockpit actions"
    ),
    metrics = list(
      shinyappkit_metric("Readiness", "Enterprise", "Quality gates active", status = "success"),
      shinyappkit_metric("Operations", "Observable", status = "info")
    ),
    shiny::tags$div("Body")
  )

  html <- paste(as.character(screen), collapse = "\n")

  expect_match(html, "sak-shell-header", fixed = TRUE)
  expect_match(html, "sak-status-badge--success", fixed = TRUE)
  expect_match(html, "role=\"toolbar\"", fixed = TRUE)
  expect_match(html, "aria-label=\"Quality cockpit actions\"", fixed = TRUE)
  expect_match(html, "sak-metric-grid", fixed = TRUE)
  expect_match(html, "sak-screen-body", fixed = TRUE)
})

test_that("shinyappkit_theme contains shell and metric styling hooks", {
  theme <- shinyappkit_theme(density = "compact")
  css <- paste(as.character(theme), collapse = "\n")

  expect_s3_class(theme, "bs_theme")
  expect_match(css, "sak-shell-header", fixed = TRUE)
  expect_match(css, "sak-action-bar", fixed = TRUE)
  expect_match(css, "sak-command-palette", fixed = TRUE)
  expect_match(css, "sak-command-list", fixed = TRUE)
  expect_match(css, "sak-metric", fixed = TRUE)
  expect_match(css, "sak-route-nav", fixed = TRUE)
  expect_match(css, "sak-route-panel", fixed = TRUE)
  expect_match(css, "--sak-control-height: 2.25rem", fixed = TRUE)
})
