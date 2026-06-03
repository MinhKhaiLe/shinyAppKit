test_that("shinyappkit_route normalizes route metadata", {
  route <- shinyappkit_route(
    id = "Quality Overview",
    title = "Quality Overview",
    description = "Operational screen",
    icon = "01",
    group = "Quality",
    order = 20,
    permission = "quality:view",
    shiny::tags$div("Body")
  )

  expect_s3_class(route, "shinyappkit_route")
  expect_equal(route$id, "quality-overview")
  expect_equal(route$title, "Quality Overview")
  expect_equal(route$icon, "01")
  expect_equal(route$group, "Quality")
  expect_equal(route$permission, "quality:view")
  expect_equal(route$order, 20)
})

test_that("shinyappkit_router sorts routes and resolves default route", {
  router <- shinyappkit_router(list(
    shinyappkit_route("operations", "Operations", order = 30),
    shinyappkit_route("overview", "Overview", default = TRUE, order = 10)
  ))

  expect_s3_class(router, "shinyappkit_router")
  expect_equal(router$default, "overview")
  expect_equal(vapply(router$routes, `[[`, character(1), "id"), c("overview", "operations"))
})

test_that("shinyappkit_router rejects invalid route collections", {
  expect_error(shinyappkit_router(list()), "non-empty")
  expect_error(shinyappkit_route("ops", "Ops", order = Inf), "finite")
  expect_error(
    shinyappkit_router(list(
      shinyappkit_route("ops", "Ops"),
      shinyappkit_route("ops", "Operations")
    )),
    "unique"
  )
})

test_that("shinyappkit_router_ui renders navigation, panels, and hash script", {
  router <- shinyappkit_router(list(
    shinyappkit_route(
      "overview",
      "Overview",
      description = "Business cockpit",
      icon = "01",
      permission = "app:view",
      default = TRUE,
      shiny::tags$p("Overview body")
    ),
    shinyappkit_route(
      "operations",
      "Operations",
      description = "Support health",
      icon = "02",
      permission = "ops:view",
      shiny::tags$p("Operations body")
    )
  ))

  html <- paste(as.character(shinyappkit_router_ui(router)), collapse = "\n")

  expect_match(html, "sak-router", fixed = TRUE)
  expect_match(html, "data-sak-route-link=\"overview\"", fixed = TRUE)
  expect_match(html, "data-sak-route-panel=\"operations\"", fixed = TRUE)
  expect_match(html, "data-sak-route-permission=\"ops:view\"", fixed = TRUE)
  expect_match(html, "aria-current=\"page\"", fixed = TRUE)
  expect_match(html, "window.addEventListener", fixed = TRUE)
})
