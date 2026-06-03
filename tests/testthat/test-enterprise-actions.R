test_that("shinyappkit_actions builds a searchable action registry", {
  registry <- shinyappkit_actions(list(
    shinyappkit_action(
      id = "refresh-evidence",
      label = "Refresh evidence",
      description = "Refresh readiness and release signals.",
      icon = "R",
      group = "Operate",
      input_id = "command_action",
      permission = "app:view",
      keywords = c("reload", "quality")
    ),
    shinyappkit_action(
      id = "go-operations",
      label = "Operations",
      description = "Open operations health.",
      icon = "02",
      group = "Navigate",
      route = "operations",
      permission = "ops:view"
    )
  ))

  table <- shinyappkit_action_table(registry)

  expect_s3_class(registry, "shinyappkit_action_registry")
  expect_equal(table$id, c("go-operations", "refresh-evidence"))
  expect_equal(table$href[table$id == "go-operations"], "#operations")
  expect_equal(table$input_id[table$id == "refresh-evidence"], "command_action")
  expect_equal(table$permission[table$id == "go-operations"], "ops:view")
})

test_that("shinyappkit_command_palette renders accessible action markup", {
  registry <- shinyappkit_actions(list(
    shinyappkit_action(
      id = "go-overview",
      label = "Overview",
      description = "Open the control center.",
      icon = "01",
      group = "Navigate",
      route = "overview",
      permission = "app:view"
    ),
    shinyappkit_action(
      id = "export-report",
      label = "Export report",
      description = "Request a reviewed export.",
      icon = "E",
      group = "Export",
      input_id = "command_action",
      permission = "export:request",
      variant = "primary"
    )
  ))

  palette <- shinyappkit_command_palette(registry, title = "Actions")
  html <- paste(as.character(palette), collapse = "\n")

  expect_match(html, "sak-command-palette", fixed = TRUE)
  expect_match(html, "data-sak-command-search", fixed = TRUE)
  expect_match(html, "data-sak-action=\"go-overview\"", fixed = TRUE)
  expect_match(html, "href=\"#overview\"", fixed = TRUE)
  expect_match(html, "data-sak-action-input=\"command_action\"", fixed = TRUE)
  expect_match(html, "data-sak-action-permission=\"export:request\"", fixed = TRUE)
  expect_match(html, "Shiny.setInputValue", fixed = TRUE)
})

test_that("shinyappkit_actions rejects duplicate action ids", {
  expect_error(
    shinyappkit_actions(list(
      shinyappkit_action("refresh", "Refresh"),
      shinyappkit_action("refresh", "Refresh again")
    )),
    "Action ids must be unique",
    fixed = TRUE
  )
})
