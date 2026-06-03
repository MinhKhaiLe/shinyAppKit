# Enterprise UI primitives for ShinyAppKit.

#' Create the ShinyAppKit Enterprise Theme
#'
#' @description
#' Creates a Bootstrap 5 theme with accessible focus states, stable component
#' spacing, restrained enterprise colors, and defaults for dashboards that are
#' used repeatedly by business users.
#'
#' @param primary Character scalar. Primary brand color.
#' @param accent Character scalar. Secondary action/accent color.
#' @param neutral Character scalar. Neutral text color.
#' @param density Character scalar. One of `"comfortable"` or `"compact"`.
#'
#' @return A `bslib` theme object.
#' @export
#'
#' @examples
#' theme <- shinyappkit_theme()
shinyappkit_theme <- function(
    primary = "#A9003D",
    accent = "#006B5F",
    neutral = "#2B2F33",
    density = c("comfortable", "compact")
) {
  density <- match.arg(density)

  spacing <- if (identical(density, "compact")) "0.65rem" else "0.9rem"
  control_height <- if (identical(density, "compact")) "2.25rem" else "2.65rem"

  theme <- bslib::bs_theme(
    version = 5,
    fg = neutral,
    bg = "#FFFFFF",
    primary = primary,
    secondary = accent,
    success = "#287D3C",
    warning = "#B7791F",
    danger = "#B42318",
    base_font = bslib::font_collection("Inter", "Segoe UI", "Arial", "sans-serif"),
    heading_font = bslib::font_collection("Inter", "Segoe UI", "Arial", "sans-serif")
  )

  css <- paste0(
    ":root {",
    "  --sak-focus: ", accent, ";",
    "  --sak-surface: #FFFFFF;",
    "  --sak-surface-muted: #F7F8FA;",
    "  --sak-border: #D6DADE;",
    "  --sak-radius: 8px;",
    "  --sak-control-height: ", control_height, ";",
    "  --sak-spacing: ", spacing, ";",
    "}",
    "body { letter-spacing: 0; }",
    "a, button, input, select, textarea, [tabindex] { scroll-margin: 1rem; }",
    "a:focus-visible, button:focus-visible, .btn:focus-visible, ",
    ".form-control:focus, .form-select:focus, .nav-link:focus-visible {",
    "  outline: 3px solid color-mix(in srgb, var(--sak-focus) 45%, transparent);",
    "  outline-offset: 2px;",
    "  box-shadow: none;",
    "}",
    ".btn {",
    "  min-height: var(--sak-control-height);",
    "  border-radius: var(--sak-radius);",
    "  font-weight: 650;",
    "}",
    ".btn-primary {",
    "  background: ", primary, ";",
    "  border-color: ", primary, ";",
    "}",
    ".btn-outline-primary {",
    "  color: ", primary, ";",
    "  border-color: ", primary, ";",
    "}",
    ".card, .bslib-card {",
    "  border-radius: var(--sak-radius);",
    "  border-color: var(--sak-border);",
    "  box-shadow: none;",
    "}",
    ".card-header, .bslib-card .card-header {",
    "  background: var(--sak-surface-muted);",
    "  border-bottom-color: var(--sak-border);",
    "  font-weight: 700;",
    "}",
    ".navbar, .bslib-sidebar-layout > .sidebar {",
    "  border-color: var(--sak-border);",
    "}",
    ".nav-link {",
    "  border-radius: var(--sak-radius);",
    "}",
    ".nav-link.active, .navbar-nav .nav-link.active {",
    "  color: ", primary, ";",
    "  font-weight: 750;",
    "}",
    ".form-control, .form-select, .selectize-input {",
    "  min-height: var(--sak-control-height);",
    "  border-radius: var(--sak-radius);",
    "  border-color: var(--sak-border);",
    "}",
    ".table {",
    "  --bs-table-striped-bg: #F4F6F8;",
    "  --bs-table-hover-bg: #EEF5F3;",
    "}",
    ".sak-command-bar {",
    "  display: flex;",
    "  gap: var(--sak-spacing);",
    "  align-items: center;",
    "  flex-wrap: wrap;",
    "}",
    ".sak-kpi-grid {",
    "  display: grid;",
    "  grid-template-columns: repeat(auto-fit, minmax(12rem, 1fr));",
    "  gap: var(--sak-spacing);",
    "}",
    ".sak-screen {",
    "  display: grid;",
    "  gap: calc(var(--sak-spacing) * 1.25);",
    "}",
    ".sak-shell-header {",
    "  display: flex;",
    "  justify-content: space-between;",
    "  align-items: flex-start;",
    "  gap: calc(var(--sak-spacing) * 1.25);",
    "  padding-bottom: var(--sak-spacing);",
    "  border-bottom: 1px solid var(--sak-border);",
    "}",
    ".sak-shell-title {",
    "  display: grid;",
    "  gap: 0.3rem;",
    "  min-width: 0;",
    "}",
    ".sak-shell-eyebrow {",
    "  color: ", primary, ";",
    "  font-size: 0.75rem;",
    "  font-weight: 800;",
    "  text-transform: uppercase;",
    "  letter-spacing: 0;",
    "}",
    ".sak-shell-title h1 {",
    "  margin: 0;",
    "  font-size: 1.55rem;",
    "  line-height: 1.2;",
    "  letter-spacing: 0;",
    "}",
    ".sak-shell-subtitle {",
    "  max-width: 68rem;",
    "  color: #667085;",
    "  margin: 0;",
    "}",
    ".sak-shell-meta {",
    "  display: flex;",
    "  align-items: center;",
    "  justify-content: flex-end;",
    "  gap: 0.5rem;",
    "  flex-wrap: wrap;",
    "}",
    ".sak-action-bar {",
    "  display: flex;",
    "  gap: 0.5rem;",
    "  align-items: center;",
    "  flex-wrap: wrap;",
    "}",
    ".sak-action-bar--start { justify-content: flex-start; }",
    ".sak-action-bar--end { justify-content: flex-end; }",
    ".sak-action-bar--between { justify-content: space-between; }",
    ".sak-command-palette {",
    "  display: grid;",
    "  gap: var(--sak-spacing);",
    "  padding: var(--sak-spacing);",
    "  border: 1px solid var(--sak-border);",
    "  border-radius: var(--sak-radius);",
    "  background: var(--sak-surface-muted);",
    "}",
    ".sak-command-palette__header {",
    "  display: grid;",
    "  grid-template-columns: minmax(10rem, 1fr) minmax(14rem, 24rem);",
    "  gap: var(--sak-spacing);",
    "  align-items: center;",
    "}",
    ".sak-command-palette__header h2 {",
    "  margin: 0;",
    "  font-size: 1rem;",
    "  line-height: 1.3;",
    "}",
    ".sak-command-palette__search {",
    "  width: 100%;",
    "}",
    ".sak-command-list {",
    "  display: grid;",
    "  grid-template-columns: repeat(auto-fit, minmax(16rem, 1fr));",
    "  gap: 0.5rem;",
    "}",
    ".sak-command {",
    "  display: grid;",
    "  grid-template-columns: auto minmax(0, 1fr) auto;",
    "  align-items: center;",
    "  gap: 0.65rem;",
    "  min-height: 4.5rem;",
    "  padding: 0.7rem;",
    "  border: 1px solid var(--sak-border);",
    "  border-radius: var(--sak-radius);",
    "  background: var(--sak-surface);",
    "  color: ", neutral, ";",
    "  text-align: left;",
    "  text-decoration: none;",
    "}",
    ".sak-command:hover {",
    "  border-color: color-mix(in srgb, ", primary, " 30%, var(--sak-border));",
    "  color: ", primary, ";",
    "}",
    ".sak-command:focus-visible {",
    "  outline: 3px solid color-mix(in srgb, var(--sak-focus) 45%, transparent);",
    "  outline-offset: 2px;",
    "}",
    ".sak-command--primary { border-left: 4px solid ", primary, "; }",
    ".sak-command--danger { border-left: 4px solid #B42318; }",
    ".sak-command__icon {",
    "  display: inline-flex;",
    "  align-items: center;",
    "  justify-content: center;",
    "  width: 2rem;",
    "  height: 2rem;",
    "  border-radius: var(--sak-radius);",
    "  background: #EFF8FF;",
    "  color: #175CD3;",
    "  font-weight: 800;",
    "}",
    ".sak-command__body {",
    "  display: grid;",
    "  gap: 0.18rem;",
    "  min-width: 0;",
    "}",
    ".sak-command__label {",
    "  font-weight: 800;",
    "  line-height: 1.2;",
    "  overflow-wrap: anywhere;",
    "}",
    ".sak-command__description {",
    "  color: #667085;",
    "  font-size: 0.84rem;",
    "  line-height: 1.25;",
    "  overflow-wrap: anywhere;",
    "}",
    ".sak-command__group {",
    "  align-self: start;",
    "  color: #667085;",
    "  font-size: 0.75rem;",
    "  font-weight: 750;",
    "  white-space: nowrap;",
    "}",
    ".sak-command-empty {",
    "  margin: 0;",
    "  color: #667085;",
    "}",
    ".sak-status-badge {",
    "  display: inline-flex;",
    "  align-items: center;",
    "  min-height: 1.8rem;",
    "  padding: 0.2rem 0.6rem;",
    "  border-radius: 999px;",
    "  border: 1px solid var(--sak-border);",
    "  background: var(--sak-surface-muted);",
    "  color: #344054;",
    "  font-size: 0.82rem;",
    "  font-weight: 750;",
    "  white-space: nowrap;",
    "}",
    ".sak-status-badge--success { background: #ECFDF3; border-color: #ABDDBD; color: #05603A; }",
    ".sak-status-badge--warning { background: #FFFAEB; border-color: #FEC84B; color: #93370D; }",
    ".sak-status-badge--danger { background: #FEF3F2; border-color: #FDA29B; color: #B42318; }",
    ".sak-status-badge--info { background: #EFF8FF; border-color: #84CAFF; color: #175CD3; }",
    ".sak-metric-grid {",
    "  display: grid;",
    "  grid-template-columns: repeat(auto-fit, minmax(12rem, 1fr));",
    "  gap: var(--sak-spacing);",
    "}",
    ".sak-metric {",
    "  display: grid;",
    "  gap: 0.35rem;",
    "  min-height: 7rem;",
    "  padding: var(--sak-spacing);",
    "  border: 1px solid var(--sak-border);",
    "  border-radius: var(--sak-radius);",
    "  background: var(--sak-surface);",
    "}",
    ".sak-metric__title {",
    "  color: #667085;",
    "  font-size: 0.82rem;",
    "  font-weight: 700;",
    "}",
    ".sak-metric__value {",
    "  color: ", neutral, ";",
    "  font-size: 1.45rem;",
    "  line-height: 1.15;",
    "  font-weight: 800;",
    "}",
    ".sak-metric__caption {",
    "  color: #667085;",
    "  font-size: 0.86rem;",
    "}",
    ".sak-metric--success { border-top: 4px solid #287D3C; }",
    ".sak-metric--warning { border-top: 4px solid #B7791F; }",
    ".sak-metric--danger { border-top: 4px solid #B42318; }",
    ".sak-metric--info { border-top: 4px solid #175CD3; }",
    ".sak-screen-body {",
    "  display: grid;",
    "  gap: var(--sak-spacing);",
    "}",
    ".sak-router {",
    "  display: grid;",
    "  gap: calc(var(--sak-spacing) * 1.15);",
    "}",
    ".sak-route-nav {",
    "  display: flex;",
    "  align-items: stretch;",
    "  gap: 0.5rem;",
    "  flex-wrap: wrap;",
    "  padding: 0.45rem;",
    "  border: 1px solid var(--sak-border);",
    "  border-radius: var(--sak-radius);",
    "  background: var(--sak-surface-muted);",
    "}",
    ".sak-route-link {",
    "  display: grid;",
    "  grid-template-columns: auto minmax(0, 1fr);",
    "  align-items: center;",
    "  column-gap: 0.5rem;",
    "  row-gap: 0.15rem;",
    "  min-height: var(--sak-control-height);",
    "  min-width: 10.5rem;",
    "  max-width: 18rem;",
    "  padding: 0.5rem 0.7rem;",
    "  border: 1px solid transparent;",
    "  border-radius: var(--sak-radius);",
    "  color: #344054;",
    "  text-decoration: none;",
    "}",
    ".sak-route-link:hover {",
    "  color: ", primary, ";",
    "  border-color: color-mix(in srgb, ", primary, " 20%, var(--sak-border));",
    "  background: #FFFFFF;",
    "}",
    ".sak-route-link:focus-visible {",
    "  outline: 3px solid color-mix(in srgb, var(--sak-focus) 45%, transparent);",
    "  outline-offset: 2px;",
    "}",
    ".sak-route-link.is-active {",
    "  color: ", primary, ";",
    "  border-color: color-mix(in srgb, ", primary, " 35%, var(--sak-border));",
    "  background: #FFFFFF;",
    "  font-weight: 750;",
    "}",
    ".sak-route-icon {",
    "  grid-row: 1 / span 2;",
    "  display: inline-flex;",
    "  align-items: center;",
    "  justify-content: center;",
    "  width: 1.5rem;",
    "  height: 1.5rem;",
    "  border-radius: 999px;",
    "  background: #EFF8FF;",
    "  color: #175CD3;",
    "  font-size: 0.75rem;",
    "  font-weight: 800;",
    "}",
    ".sak-route-title, .sak-route-description {",
    "  min-width: 0;",
    "  overflow-wrap: anywhere;",
    "}",
    ".sak-route-title {",
    "  font-size: 0.92rem;",
    "  line-height: 1.15;",
    "}",
    ".sak-route-description {",
    "  color: #667085;",
    "  font-size: 0.78rem;",
    "  line-height: 1.2;",
    "}",
    ".sak-route-view {",
    "  display: block;",
    "  min-width: 0;",
    "}",
    ".sak-route-panel {",
    "  min-width: 0;",
    "}",
    ".sak-route-panel[hidden] {",
    "  display: none !important;",
    "}",
    ".sak-ops-panel {",
    "  display: block;",
    "}",
    ".sak-ops-grid {",
    "  display: grid;",
    "  grid-template-columns: repeat(auto-fit, minmax(18rem, 1fr));",
    "  gap: var(--sak-spacing);",
    "}",
    ".sak-ops-card {",
    "  display: grid;",
    "  gap: 0.75rem;",
    "  padding: var(--sak-spacing);",
    "  border: 1px solid var(--sak-border);",
    "  border-radius: var(--sak-radius);",
    "  background: var(--sak-surface);",
    "}",
    ".sak-ops-card h2 {",
    "  margin: 0;",
    "  font-size: 1rem;",
    "  line-height: 1.3;",
    "}",
    ".sak-ops-table {",
    "  width: 100%;",
    "  border-collapse: collapse;",
    "  font-size: 0.9rem;",
    "}",
    ".sak-ops-table th, .sak-ops-table td {",
    "  padding: 0.45rem 0.35rem;",
    "  border-bottom: 1px solid var(--sak-border);",
    "  vertical-align: top;",
    "  text-align: left;",
    "}",
    ".sak-ops-table th {",
    "  color: #475467;",
    "  font-weight: 800;",
    "}",
    "@media (max-width: 720px) {",
    "  .sak-shell-header { flex-direction: column; }",
    "  .sak-command-palette__header { grid-template-columns: 1fr; }",
    "  .sak-command-list { grid-template-columns: 1fr; }",
    "  .sak-shell-meta, .sak-action-bar { width: 100%; justify-content: flex-start; }",
    "  .sak-route-nav { display: grid; }",
    "  .sak-route-link { max-width: none; width: 100%; }",
    "}",
    ".sak-muted { color: #667085; }"
  )

  bslib::bs_add_rules(theme, css)
}

#' Create a ShinyAppKit Enterprise Page
#'
#' @description
#' A thin wrapper around `bslib::page_sidebar()` that applies the ShinyAppKit
#' enterprise theme and accessible layout defaults.
#'
#' @param title Character scalar. App title.
#' @param ... UI elements passed to `bslib::page_sidebar()`.
#' @param sidebar Sidebar content, usually created with `bslib::sidebar()`.
#' @param theme A bslib theme. Defaults to `shinyappkit_theme()`.
#' @param fillable Logical. Passed to `bslib::page_sidebar()`.
#'
#' @return A Shiny UI object.
#' @export
#'
#' @examples
#' \dontrun{
#' shinyappkit_page("Quality App", bslib::card("Content"))
#' }
shinyappkit_page <- function(
    title,
    ...,
    sidebar = NULL,
    theme = shinyappkit_theme(),
    fillable = TRUE
) {
  bslib::page_sidebar(
    title = title,
    sidebar = sidebar,
    ...,
    theme = theme,
    fillable = fillable
  )
}

#' Create a ShinyAppKit Screen
#'
#' @description
#' Composes a production screen with an accessible shell header, optional
#' status, actions, KPI metrics, and a stable content body.
#'
#' @param title Character scalar. Screen title.
#' @param ... UI elements for the screen body.
#' @param eyebrow Optional short context label above the title.
#' @param subtitle Optional supporting text below the title.
#' @param status Optional status UI, usually from `shinyappkit_status_badge()`.
#' @param actions Optional action UI, usually from `shinyappkit_action_bar()`.
#' @param metrics Optional list of metric UI elements.
#'
#' @return A Shiny UI tag list.
#' @export
shinyappkit_screen <- function(
    title,
    ...,
    eyebrow = NULL,
    subtitle = NULL,
    status = NULL,
    actions = NULL,
    metrics = NULL
) {
  shiny::tagList(
    shinyappkit_shell_header(
      title = title,
      eyebrow = eyebrow,
      subtitle = subtitle,
      status = status,
      actions = actions
    ),
    if (!is.null(metrics)) shiny::tags$section(
      class = "sak-metric-grid",
      `aria-label` = "Key metrics",
      metrics
    ),
    shiny::tags$section(
      class = "sak-screen-body",
      ...
    )
  )
}

#' Create a ShinyAppKit Shell Header
#'
#' @param title Character scalar. Header title.
#' @param eyebrow Optional short context label above the title.
#' @param subtitle Optional supporting text below the title.
#' @param status Optional status UI.
#' @param actions Optional action UI.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_shell_header <- function(
    title,
    eyebrow = NULL,
    subtitle = NULL,
    status = NULL,
    actions = NULL
) {
  shiny::tags$header(
    class = "sak-shell-header",
    shiny::tags$div(
      class = "sak-shell-title",
      if (!is.null(eyebrow)) shiny::tags$div(class = "sak-shell-eyebrow", eyebrow),
      shiny::tags$h1(title),
      if (!is.null(subtitle)) shiny::tags$p(class = "sak-shell-subtitle", subtitle)
    ),
    if (!is.null(status) || !is.null(actions)) shiny::tags$div(
      class = "sak-shell-meta",
      status,
      actions
    )
  )
}

#' Create a ShinyAppKit Action Bar
#'
#' @param ... Button or link UI elements.
#' @param align Character scalar. One of `"end"`, `"start"`, or `"between"`.
#' @param aria_label Character scalar. Accessible toolbar label.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_action_bar <- function(
    ...,
    align = c("end", "start", "between"),
    aria_label = "Screen actions"
) {
  align <- match.arg(align)
  shiny::tags$div(
    class = paste("sak-action-bar", paste0("sak-action-bar--", align)),
    role = "toolbar",
    `aria-label` = aria_label,
    ...
  )
}

#' Create a ShinyAppKit Status Badge
#'
#' @param label Character scalar. Badge text.
#' @param status Character scalar. One of `"neutral"`, `"success"`,
#'   `"warning"`, `"danger"`, or `"info"`.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_status_badge <- function(
    label,
    status = c("neutral", "success", "warning", "danger", "info")
) {
  status <- match.arg(status)
  shiny::tags$span(
    class = paste("sak-status-badge", paste0("sak-status-badge--", status)),
    role = "status",
    label
  )
}

#' Create a ShinyAppKit Metric
#'
#' @param title Character scalar. Metric label.
#' @param value Character scalar. Metric value.
#' @param caption Optional supporting text.
#' @param status Character scalar. One of `"neutral"`, `"success"`,
#'   `"warning"`, `"danger"`, or `"info"`.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_metric <- function(
    title,
    value,
    caption = NULL,
    status = c("neutral", "success", "warning", "danger", "info")
) {
  status <- match.arg(status)
  shiny::tags$article(
    class = paste("sak-metric", paste0("sak-metric--", status)),
    `aria-label` = paste(title, value),
    shiny::tags$div(class = "sak-metric__title", title),
    shiny::tags$div(class = "sak-metric__value", value),
    if (!is.null(caption)) shiny::tags$div(class = "sak-metric__caption", caption)
  )
}
