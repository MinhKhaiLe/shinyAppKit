# Enterprise design token governance for ShinyAppKit applications.

#' Read ShinyAppKit Design Tokens
#'
#' @description
#' Reads a YAML design-token artifact for a ShinyAppKit app. The artifact turns
#' the visual system into reviewable production evidence: semantic colors,
#' typography, spacing, radius, component sizing, state treatments, and
#' accessibility constraints.
#'
#' @param path Character scalar. Project root or design-token YAML path.
#'
#' @return A list with class `shinyappkit_design_tokens`.
#' @export
shinyappkit_design_tokens <- function(path = getwd()) {
  file <- .sak_tokens_path(path)
  if (!file.exists(file)) {
    stop("Design token file not found: ", file, call. = FALSE)
  }

  data <- yaml::read_yaml(file)
  if (!is.list(data)) {
    stop("Design token file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE)
      ),
      data
    ),
    class = "shinyappkit_design_tokens"
  )
}

#' @export
print.shinyappkit_design_tokens <- function(x, ...) {
  cat("ShinyAppKit Design Tokens\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_token_value(x$app, "unknown"), "\n", sep = "")
  cat("Schema: ", .sak_token_value(x$schema_version, "unknown"), "\n", sep = "")
  invisible(x)
}

#' Create CSS Variables From ShinyAppKit Design Tokens
#'
#' @param tokens A design-token object from `shinyappkit_design_tokens()` or a
#'   path accepted by that function.
#'
#' @return Character scalar containing CSS custom properties.
#' @export
shinyappkit_design_token_css <- function(tokens) {
  tokens <- .sak_as_design_tokens(tokens)
  colors <- if (is.list(tokens$colors)) tokens$colors else list()
  typography <- if (is.list(tokens$typography)) tokens$typography else list()
  spacing <- if (is.list(tokens$spacing)) tokens$spacing else list()
  radius <- if (is.list(tokens$radius)) tokens$radius else list()
  component <- if (is.list(tokens$components)) tokens$components else list()

  lines <- c(":root {")
  lines <- c(lines, .sak_token_css_vars("sak-color", colors))
  lines <- c(lines, .sak_token_css_vars("sak-type", typography))
  lines <- c(lines, .sak_token_css_vars("sak-space", spacing))
  lines <- c(lines, .sak_token_css_vars("sak-radius", radius))
  lines <- c(lines, .sak_token_css_vars("sak-component", component))
  lines <- c(lines, "}")

  paste(lines, collapse = "\n")
}

#' Validate ShinyAppKit Design Tokens
#'
#' @param path Character scalar. Project root or design-token YAML path.
#'
#' @return A list with class `shinyappkit_design_token_validation`.
#' @export
validate_design_tokens <- function(path = getwd()) {
  file <- .sak_tokens_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_token_check(
    "file",
    "Design token YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate ux/shinyappkit-design-tokens.yml with use_design_tokens()."
  )))

  tokens <- NULL
  parse_error <- NULL
  if (exists) {
    tokens <- tryCatch(shinyappkit_design_tokens(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_token_check(
    "parse",
    "Design token YAML is readable",
    !exists || !is.null(tokens),
    if (!is.null(tokens)) .sak_token_value(tokens$schema_version, "") else "",
    .sak_token_value(parse_error, "Fix ux/shinyappkit-design-tokens.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(tokens) && identical(.sak_token_value(tokens$schema_version, ""), "shinyappkit.design_tokens.v1")
  checks <- c(checks, list(.sak_token_check(
    "schema",
    "Design token schema is current",
    !exists || schema_ok,
    if (!is.null(tokens)) .sak_token_value(tokens$schema_version, "") else "",
    "Use schema_version shinyappkit.design_tokens.v1."
  )))

  colors <- if (!is.null(tokens) && is.list(tokens$colors)) tokens$colors else list()
  required_colors <- c(
    "primary",
    "accent",
    "neutral",
    "surface",
    "surface_muted",
    "border",
    "success",
    "warning",
    "danger",
    "info"
  )
  color_values <- vapply(required_colors, function(id) .sak_token_value(colors[[id]], ""), character(1))
  colors_ok <- length(colors) > 0 && all(.sak_token_is_hex(color_values))
  checks <- c(checks, list(.sak_token_check(
    "colors",
    "Semantic colors are complete hex tokens",
    !exists || colors_ok,
    paste(required_colors[.sak_token_is_hex(color_values)], collapse = ", "),
    "Define primary, accent, neutral, surface, surface_muted, border, success, warning, danger, and info as hex colors."
  )))

  contrast_ok <- colors_ok &&
    .sak_token_contrast(colors$neutral, colors$surface) >= 4.5 &&
    .sak_token_contrast(colors$primary, colors$surface) >= 4.5 &&
    .sak_token_contrast(colors$accent, colors$surface) >= 4.5
  checks <- c(checks, list(.sak_token_check(
    "contrast",
    "Core text and action colors meet WCAG AA contrast on surface",
    !exists || contrast_ok,
    if (contrast_ok) "neutral/primary/accent on surface >= 4.5" else "",
    "Choose neutral, primary, and accent colors with contrast ratio >= 4.5 on the surface color."
  )))

  status <- if (!is.null(tokens) && is.list(tokens$status)) tokens$status else list()
  status_ok <- length(status) >= 4 && all(vapply(c("success", "warning", "danger", "info"), function(id) {
    pair <- status[[id]]
    is.list(pair) &&
      .sak_token_is_hex(.sak_token_value(pair$foreground, "")) &&
      .sak_token_is_hex(.sak_token_value(pair$background, "")) &&
      .sak_token_contrast(pair$foreground, pair$background) >= 4.5
  }, logical(1)))
  checks <- c(checks, list(.sak_token_check(
    "status_contrast",
    "Status foreground/background pairs meet WCAG AA contrast",
    !exists || status_ok,
    if (status_ok) "success, warning, danger, info" else "",
    "Define success, warning, danger, and info status foreground/background pairs with contrast >= 4.5."
  )))

  typography <- if (!is.null(tokens) && is.list(tokens$typography)) tokens$typography else list()
  typography_ok <- identical(.sak_token_value(typography$letter_spacing, ""), "0") &&
    !isTRUE(.sak_token_bool(typography$viewport_scaled, default = FALSE, missing = FALSE)) &&
    suppressWarnings(as.numeric(.sak_token_value(typography$body_min_px, NA))) >= 14 &&
    suppressWarnings(as.numeric(.sak_token_value(typography$line_height, NA))) >= 1.4
  checks <- c(checks, list(.sak_token_check(
    "typography",
    "Typography forbids viewport scaling and negative spacing",
    !exists || typography_ok,
    if (typography_ok) "body >= 14px, line-height >= 1.4, letter-spacing 0" else "",
    "Set typography.body_min_px >= 14, line_height >= 1.4, letter_spacing to 0, and viewport_scaled to false."
  )))

  radius <- if (!is.null(tokens) && is.list(tokens$radius)) tokens$radius else list()
  radius_values <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", .sak_token_vector(radius))))
  radius_ok <- length(radius) >= 2 && length(radius_values) >= 1 && all(is.finite(radius_values)) && max(radius_values) <= 8
  checks <- c(checks, list(.sak_token_check(
    "radius",
    "Radius tokens stay within enterprise UI constraints",
    !exists || radius_ok,
    if (radius_ok) paste0("max ", max(radius_values), "px") else "",
    "Keep reusable radius tokens at or below 8px."
  )))

  components <- if (!is.null(tokens) && is.list(tokens$components)) tokens$components else list()
  button <- if (is.list(components$button)) components$button else list()
  input <- if (is.list(components$input)) components$input else list()
  target_min <- suppressWarnings(as.numeric(.sak_token_value(components$target_min_px, NA)))
  component_ok <- is.finite(target_min) && target_min >= 44 &&
    suppressWarnings(as.numeric(.sak_token_value(button$min_height_px, NA))) >= 44 &&
    suppressWarnings(as.numeric(.sak_token_value(input$min_height_px, NA))) >= 44 &&
    isTRUE(.sak_token_bool(button$icon_tooltips, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_token_bool(components$stable_layout, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_token_check(
    "components",
    "Components define stable sizing, tooltips, and touch targets",
    !exists || component_ok,
    if (component_ok) paste0("target >= ", target_min, "px") else "",
    "Define components.target_min_px >= 44, button/input min heights >= 44, button.icon_tooltips true, and stable_layout true."
  )))

  states <- if (!is.null(tokens) && is.list(tokens$states)) tokens$states else list()
  required_states <- c("focus", "hover", "disabled", "loading", "empty", "error")
  states_ok <- all(required_states %in% names(states)) && all(vapply(required_states, function(id) {
    nzchar(.sak_token_value(states[[id]], ""))
  }, logical(1)))
  checks <- c(checks, list(.sak_token_check(
    "states",
    "Interactive and content states are explicitly designed",
    !exists || states_ok,
    if (states_ok) paste(required_states, collapse = ", ") else "",
    "Define focus, hover, disabled, loading, empty, and error states."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      tokens = tokens
    ),
    class = "shinyappkit_design_token_validation"
  )
}

#' @export
print.shinyappkit_design_token_validation <- function(x, ...) {
  cat("ShinyAppKit Design Token Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold ShinyAppKit Design Tokens
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing design-token artifact.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_design_tokens <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "ux", "shinyappkit-design-tokens.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  tokens <- list(
    schema_version = "shinyappkit.design_tokens.v1",
    app = app_name,
    colors = list(
      primary = "#A9003D",
      accent = "#006B5F",
      neutral = "#2B2F33",
      surface = "#FFFFFF",
      surface_muted = "#F7F8FA",
      border = "#D6DADE",
      success = "#287D3C",
      warning = "#B7791F",
      danger = "#B42318",
      info = "#175CD3"
    ),
    status = list(
      success = list(foreground = "#05603A", background = "#ECFDF3"),
      warning = list(foreground = "#93370D", background = "#FFFAEB"),
      danger = list(foreground = "#B42318", background = "#FEF3F2"),
      info = list(foreground = "#175CD3", background = "#EFF8FF")
    ),
    typography = list(
      family = "Inter, Segoe UI, Arial, sans-serif",
      body_min_px = 14,
      line_height = 1.45,
      letter_spacing = "0",
      viewport_scaled = FALSE
    ),
    spacing = list(
      compact = "0.65rem",
      comfortable = "0.9rem",
      section = "1.25rem"
    ),
    radius = list(
      control = "8px",
      card = "8px",
      badge = "8px"
    ),
    components = list(
      target_min_px = 44,
      stable_layout = TRUE,
      button = list(min_height_px = 44, icon_tooltips = TRUE),
      input = list(min_height_px = 44),
      card = list(max_radius_px = 8, nested_cards = FALSE)
    ),
    states = list(
      focus = "3px visible outline with 2px offset",
      hover = "border and color change without layout shift",
      disabled = "reduced emphasis while keeping text readable",
      loading = "stable skeleton or progress indicator within the existing layout",
      empty = "actionable empty state with expected source and owner",
      error = "recoverable message with remediation and escalation context"
    )
  )

  yaml::write_yaml(tokens, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_design_tokens <- function(tokens) {
  if (inherits(tokens, "shinyappkit_design_tokens")) return(tokens)
  if (is.character(tokens) && length(tokens) == 1L) return(shinyappkit_design_tokens(tokens))
  stop("`tokens` must be created with shinyappkit_design_tokens().", call. = FALSE)
}

.sak_tokens_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "ux", "shinyappkit-design-tokens.yml"))
  path
}

.sak_token_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_token_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_token_css_vars <- function(prefix, values) {
  if (!is.list(values) || length(values) == 0) return(character(0))
  names <- names(values)
  names <- names[nzchar(names)]
  unlist(lapply(names, function(name) {
    value <- values[[name]]
    if (is.list(value)) {
      return(.sak_token_css_vars(paste(prefix, gsub("_", "-", name), sep = "-"), value))
    }
    paste0("  --", prefix, "-", gsub("_", "-", name), ": ", .sak_token_value(value, ""), ";")
  }), use.names = FALSE)
}

.sak_token_is_hex <- function(value) {
  value <- as.character(value)
  grepl("^#[0-9A-Fa-f]{6}$", value)
}

.sak_token_contrast <- function(foreground, background) {
  fg <- .sak_token_rgb(foreground)
  bg <- .sak_token_rgb(background)
  if (any(is.na(c(fg, bg)))) return(0)
  l1 <- .sak_token_luminance(fg)
  l2 <- .sak_token_luminance(bg)
  lighter <- max(l1, l2)
  darker <- min(l1, l2)
  (lighter + 0.05) / (darker + 0.05)
}

.sak_token_rgb <- function(value) {
  value <- .sak_token_value(value, "")
  if (!.sak_token_is_hex(value)) return(c(NA_real_, NA_real_, NA_real_))
  c(
    strtoi(substr(value, 2, 3), 16L) / 255,
    strtoi(substr(value, 4, 5), 16L) / 255,
    strtoi(substr(value, 6, 7), 16L) / 255
  )
}

.sak_token_luminance <- function(rgb) {
  adjusted <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * adjusted)
}

.sak_token_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_token_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_token_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
