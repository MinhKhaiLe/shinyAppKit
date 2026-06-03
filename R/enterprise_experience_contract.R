# Enterprise UX experience contracts for ShinyAppKit applications.

#' Read a ShinyAppKit Experience Contract
#'
#' @description
#' Reads a YAML experience contract for a ShinyAppKit app. The contract turns
#' enterprise UX expectations into a reviewable artifact: primary users,
#' governed screens, critical workflows, accessibility expectations,
#' interaction states, and usability signals.
#'
#' @param path Character scalar. Project root or experience contract YAML path.
#'
#' @return A list with class `shinyappkit_experience_contract`.
#' @export
shinyappkit_experience_contract <- function(path = getwd()) {
  file <- .sak_experience_path(path)
  if (!file.exists(file)) {
    stop("Experience contract file not found: ", file, call. = FALSE)
  }

  data <- yaml::read_yaml(file)
  if (!is.list(data)) {
    stop("Experience contract must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE)
      ),
      data
    ),
    class = "shinyappkit_experience_contract"
  )
}

#' @export
print.shinyappkit_experience_contract <- function(x, ...) {
  cat("ShinyAppKit Experience Contract\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_experience_value(x$app, "unknown"), "\n", sep = "")
  cat("Users: ", length(.sak_experience_vector(x$product$primary_users)), "\n", sep = "")
  cat("Workflows: ", length(x$workflows), "\n", sep = "")
  invisible(x)
}

#' Summarize Experience Contract Workflows
#'
#' @param contract A contract object from `shinyappkit_experience_contract()`.
#'
#' @return A data frame with one row per workflow.
#' @export
shinyappkit_experience_workflows <- function(contract) {
  contract <- .sak_as_experience_contract(contract)
  workflows <- contract$workflows
  if (!is.list(workflows) || length(workflows) == 0) {
    return(data.frame(
      id = character(0),
      label = character(0),
      persona = character(0),
      entry_point = character(0),
      success_outcome = character(0),
      criticality = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(names(workflows), function(id) {
    workflow <- workflows[[id]]
    data.frame(
      id = id,
      label = .sak_experience_value(workflow$label, id),
      persona = .sak_experience_value(workflow$persona, ""),
      entry_point = .sak_experience_value(workflow$entry_point, ""),
      success_outcome = .sak_experience_value(workflow$success_outcome, ""),
      criticality = .sak_experience_value(workflow$criticality, ""),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit Experience Contract
#'
#' @param path Character scalar. Project root or experience contract YAML path.
#'
#' @return A list with class `shinyappkit_experience_validation`.
#' @export
validate_experience_contract <- function(path = getwd()) {
  file <- .sak_experience_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_experience_check(
    "file",
    "Experience contract YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate ux/shinyappkit-experience.yml with use_experience_contract()."
  )))

  contract <- NULL
  parse_error <- NULL
  if (exists) {
    contract <- tryCatch(shinyappkit_experience_contract(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_experience_check(
    "parse",
    "Experience contract YAML is readable",
    !exists || !is.null(contract),
    if (!is.null(contract)) .sak_experience_value(contract$schema_version, "") else "",
    .sak_experience_value(parse_error, "Fix ux/shinyappkit-experience.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(contract) && identical(.sak_experience_value(contract$schema_version, ""), "shinyappkit.experience.v1")
  checks <- c(checks, list(.sak_experience_check(
    "schema",
    "Experience contract schema is current",
    !exists || schema_ok,
    if (!is.null(contract)) .sak_experience_value(contract$schema_version, "") else "",
    "Use schema_version shinyappkit.experience.v1."
  )))

  product <- if (!is.null(contract) && is.list(contract$product)) contract$product else list()
  users <- .sak_experience_vector(product$primary_users)
  decisions <- .sak_experience_vector(product$decisions)
  product_ok <- length(users) >= 2 && length(decisions) >= 1
  checks <- c(checks, list(.sak_experience_check(
    "product_context",
    "Primary users and decisions are explicit",
    !exists || product_ok,
    if (product_ok) paste(users, collapse = ", ") else "",
    "Define product.primary_users and product.decisions so UX reviews start from real users and decisions."
  )))

  screens <- if (!is.null(contract) && is.list(contract$navigation$screens)) contract$navigation$screens else list()
  navigation_ok <- length(screens) >= 1 && all(vapply(screens, function(screen) {
    all(nzchar(c(
      .sak_experience_value(screen$route, ""),
      .sak_experience_value(screen$label, ""),
      .sak_experience_value(screen$purpose, "")
    ))) && length(.sak_experience_vector(screen$roles)) > 0
  }, logical(1)))
  checks <- c(checks, list(.sak_experience_check(
    "navigation",
    "Governed screen registry is described",
    !exists || navigation_ok,
    if (length(screens) > 0) paste(vapply(screens, function(screen) .sak_experience_value(screen$route, ""), character(1)), collapse = ", ") else "",
    "Add navigation.screens with route, label, purpose, and roles."
  )))

  workflows <- if (!is.null(contract) && is.list(contract$workflows)) contract$workflows else list()
  workflow_detail_ok <- length(workflows) >= 2 && all(vapply(workflows, function(workflow) {
    all(nzchar(c(
      .sak_experience_value(workflow$label, ""),
      .sak_experience_value(workflow$persona, ""),
      .sak_experience_value(workflow$entry_point, ""),
      .sak_experience_value(workflow$success_outcome, ""),
      .sak_experience_value(workflow$criticality, "")
    )))
  }, logical(1)))
  checks <- c(checks, list(.sak_experience_check(
    "workflows",
    "Critical workflows define persona, entry, and success",
    !exists || workflow_detail_ok,
    if (length(workflows) > 0) paste(names(workflows), collapse = ", ") else "",
    "Define at least two workflows with label, persona, entry_point, success_outcome, and criticality."
  )))

  state_names <- c("empty", "loading", "error", "success")
  workflow_states_ok <- length(workflows) >= 1 && all(vapply(workflows, function(workflow) {
    states <- if (is.list(workflow$states)) workflow$states else list()
    all(state_names %in% names(states)) &&
      all(nzchar(vapply(state_names, function(state) .sak_experience_value(states[[state]], ""), character(1))))
  }, logical(1)))
  checks <- c(checks, list(.sak_experience_check(
    "states",
    "Empty, loading, error, and success states are designed",
    !exists || workflow_states_ok,
    if (workflow_states_ok) paste(state_names, collapse = ", ") else "",
    "Document empty, loading, error, and success states for each workflow."
  )))

  accessibility <- if (!is.null(contract) && is.list(contract$accessibility)) contract$accessibility else list()
  accessibility_ok <- grepl("AA", .sak_experience_value(accessibility$wcag, ""), fixed = TRUE) &&
    isTRUE(.sak_experience_bool(accessibility$keyboard_navigation)) &&
    isTRUE(.sak_experience_bool(accessibility$focus_visible)) &&
    isTRUE(.sak_experience_bool(accessibility$screen_reader_labels)) &&
    nzchar(.sak_experience_value(accessibility$color_contrast, ""))
  checks <- c(checks, list(.sak_experience_check(
    "accessibility",
    "Accessibility contract targets keyboard, focus, contrast, and labels",
    !exists || accessibility_ok,
    if (accessibility_ok) .sak_experience_value(accessibility$wcag, "") else "",
    "Set accessibility.wcag, keyboard_navigation, focus_visible, color_contrast, and screen_reader_labels."
  )))

  interaction <- if (!is.null(contract) && is.list(contract$interaction)) contract$interaction else list()
  latency <- suppressWarnings(as.numeric(.sak_experience_value(interaction$latency_feedback_ms, NA)))
  interaction_ok <- is.finite(latency) && latency <= 500 &&
    nzchar(.sak_experience_value(interaction$density, "")) &&
    nzchar(.sak_experience_value(interaction$destructive_actions, "")) &&
    nzchar(.sak_experience_value(interaction$recovery_pattern, ""))
  checks <- c(checks, list(.sak_experience_check(
    "interaction",
    "Interaction defaults cover density, feedback, destructive actions, and recovery",
    !exists || interaction_ok,
    if (interaction_ok) paste0("feedback <= ", latency, "ms") else "",
    "Define interaction density, latency_feedback_ms <= 500, destructive_actions, and recovery_pattern."
  )))

  measurement <- if (!is.null(contract) && is.list(contract$measurement)) contract$measurement else list()
  signals <- .sak_experience_vector(measurement$usability_signals)
  measurement_ok <- length(signals) >= 3 && nzchar(.sak_experience_value(measurement$review_cadence, ""))
  checks <- c(checks, list(.sak_experience_check(
    "measurement",
    "Usability signals and review cadence are defined",
    !exists || measurement_ok,
    if (measurement_ok) paste(signals, collapse = ", ") else "",
    "Define at least three measurement.usability_signals and measurement.review_cadence."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      contract = contract
    ),
    class = "shinyappkit_experience_validation"
  )
}

#' @export
print.shinyappkit_experience_validation <- function(x, ...) {
  cat("ShinyAppKit Experience Contract Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit Experience Contract
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing experience contract.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_experience_contract <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "ux", "shinyappkit-experience.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  contract <- list(
    schema_version = "shinyappkit.experience.v1",
    app = app_name,
    product = list(
      primary_users = c("business_user", "operator", "maintainer"),
      decisions = c(
        "Understand current operational state",
        "Move from signal to responsible action"
      )
    ),
    navigation = list(
      screens = list(
        list(
          route = "overview",
          label = "Overview",
          purpose = "Give users an immediate view of current status, priority metrics, and next actions.",
          roles = c("business_user", "operator", "maintainer")
        ),
        list(
          route = "operations",
          label = "Operations",
          purpose = "Expose readiness, quality gates, audit tail, and release health to support users.",
          roles = c("operator", "maintainer", "admin")
        )
      )
    ),
    workflows = list(
      decision_review = list(
        label = "Review status and choose next action",
        persona = "business_user",
        entry_point = "overview route",
        success_outcome = "The user can identify state, risk, and the next accountable action without leaving the screen.",
        criticality = "high",
        states = list(
          empty = "Show a calm empty state with the expected data source and owner.",
          loading = "Show progress within 250ms and keep the layout stable.",
          error = "Show a recoverable error with support context and no lost navigation state.",
          success = "Show status, trend, and action affordances in the primary scan path."
        )
      ),
      incident_triage = list(
        label = "Triage production health",
        persona = "operator",
        entry_point = "operations route",
        success_outcome = "The operator can classify impact, find evidence, and start rollback or escalation.",
        criticality = "business-critical",
        states = list(
          empty = "Explain which health evidence is missing and how to generate it.",
          loading = "Keep quality, readiness, and audit regions visually anchored while data refreshes.",
          error = "Show failed evidence source, remediation, and escalation owner.",
          success = "Group readiness, gates, incidents, and release evidence by urgency."
        )
      )
    ),
    accessibility = list(
      wcag = "2.2 AA",
      keyboard_navigation = TRUE,
      focus_visible = TRUE,
      color_contrast = ">= 4.5:1",
      screen_reader_labels = TRUE
    ),
    interaction = list(
      density = "comfortable",
      latency_feedback_ms = 250,
      destructive_actions = "Require confirmation, role permission, and audit event.",
      recovery_pattern = "Prefer undo, rollback, or clear remediation over dead-end errors."
    ),
    measurement = list(
      usability_signals = c("task_completion", "time_to_decision", "error_recovery"),
      review_cadence = "quarterly"
    )
  )

  yaml::write_yaml(contract, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_experience_contract <- function(contract) {
  if (inherits(contract, "shinyappkit_experience_contract")) return(contract)
  if (is.character(contract) && length(contract) == 1L) return(shinyappkit_experience_contract(contract))
  stop("`contract` must be created with shinyappkit_experience_contract().", call. = FALSE)
}

.sak_experience_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "ux", "shinyappkit-experience.yml"))
  path
}

.sak_experience_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_experience_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_experience_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_experience_bool <- function(value) {
  if (is.logical(value) && length(value) > 0) return(isTRUE(value[[1]]))
  value <- tolower(.sak_experience_value(value, "false"))
  value %in% c("true", "yes", "1", "y")
}

.sak_experience_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
