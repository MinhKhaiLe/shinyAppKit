box::use(
  bslib [card, card_body],
  shinyAppKit [
    shinyappkit_action,
    shinyappkit_action_bar,
    shinyappkit_actions,
    shinyappkit_command_palette,
    shinyappkit_feature_enabled,
    shinyappkit_feature_flags,
    shinyappkit_i18n_catalog,
    shinyappkit_i18n_translate,
    shinyappkit_metric,
    shinyappkit_ops_panel,
    shinyappkit_ops_snapshot,
    shinyappkit_page,
    shinyappkit_route,
    shinyappkit_router,
    shinyappkit_router_ui,
    shinyappkit_screen,
    shinyappkit_status_badge,
    shinyappkit_theme
  ],
  shiny [actionButton, icon, shinyApp, tags]
)

source("R/modules/overview_mod.R", local = TRUE)

i18n <- shinyappkit_i18n_catalog("config/i18n.csv")
tr <- function(key, ...) shinyappkit_i18n_translate(i18n, key, ...)
features <- shinyappkit_feature_flags("config/feature-flags.yml")
role <- Sys.getenv("SHINYAPPKIT_ROLE", "operator")
operations_enabled <- shinyappkit_feature_enabled(features, "operations_route", role = role)

routes <- list(
  shinyappkit_route(
    id = "overview",
    title = tr("nav.overview"),
    description = "Business-facing control center",
    icon = "01",
    default = TRUE,
    permission = "app:view",
    shinyappkit_screen(
      title = tr("app.title"),
      eyebrow = "ShinyAppKit Enterprise",
      subtitle = tr("app.subtitle"),
      status = shinyappkit_status_badge(tr("status.production_ready"), "success"),
      actions = shinyappkit_action_bar(
        actionButton("refresh", tr("action.refresh"), icon = icon("rotate"), class = "btn btn-outline-primary")
      ),
      metrics = list(
        shinyappkit_metric(
          title = "Readiness",
          value = "Enterprise",
          caption = "CI, tests, deployment, and evidence gates",
          status = "success"
        ),
        shinyappkit_metric(
          title = "Architecture",
          value = "Modular",
          caption = "Box modules with explicit contracts",
          status = "info"
        ),
        shinyappkit_metric(
          title = "Operations",
          value = "Observable",
          caption = "Structured logs and runtime hooks",
          status = "success"
        )
      ),
      card(
        card_body(
          overview_ui("overview")
        )
      )
    )
  )
)

if (operations_enabled) {
  routes <- c(
    routes,
    list(
      shinyappkit_route(
        id = "operations",
        title = tr("nav.operations"),
        description = "Readiness, benchmark, and audit health",
        icon = "02",
        permission = "ops:view",
        shinyappkit_ops_panel(
          shinyappkit_ops_snapshot(
            ".",
            gates = c("readiness", "benchmark", "frontend")
          ),
          title = paste(tr("app.title"), tr("nav.operations"))
        )
      )
    )
  )
}

app_routes <- shinyappkit_router(routes)
app_actions <- shinyappkit_actions(c(
  list(
    shinyappkit_action(
      id = "go-overview",
      label = tr("nav.overview"),
      description = "Open the business control center",
      icon = "01",
      group = "Navigate",
      route = "overview",
      permission = "app:view",
      keywords = c("home", "dashboard")
    ),
    shinyappkit_action(
      id = "refresh-evidence",
      label = tr("action.refresh"),
      description = "Refresh the current evidence view",
      icon = "R",
      group = "Operate",
      input_id = "command_action",
      permission = "app:view",
      keywords = c("reload", "readiness", "quality")
    )
  ),
  if (operations_enabled) list(
    shinyappkit_action(
      id = "go-operations",
      label = tr("nav.operations"),
      description = "Open readiness and audit health",
      icon = "02",
      group = "Navigate",
      route = "operations",
      permission = "ops:view",
      keywords = c("ops", "audit", "benchmark")
    )
  ) else list()
))

ui <- shinyappkit_page(
  title = tr("app.title"),
  theme = shinyappkit_theme(density = "comfortable"),
  tags$head(
    tags$link(rel = "stylesheet", href = "dist/app.css"),
    tags$script(src = "dist/app.js", defer = "defer")
  ),
  shinyappkit_command_palette(app_actions, title = "Actions"),
  shinyappkit_router_ui(app_routes)
)

server <- function(input, output, session) {
  overview_server("overview")
}

shinyApp(ui, server)
