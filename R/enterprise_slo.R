# Enterprise service-level objectives and incident runbooks for ShinyAppKit.

#' Read a ShinyAppKit Operations SLO
#'
#' @description
#' Reads a YAML service-level objective artifact for a ShinyAppKit app. The SLO
#' captures production ownership, targets, escalation, and incident runbooks so
#' operational expectations are reviewable before release.
#'
#' @param path Character scalar. Project root or SLO YAML path.
#'
#' @return A list with class `shinyappkit_slo`.
#' @export
shinyappkit_slo <- function(path = getwd()) {
  file <- .sak_slo_path(path)
  if (!file.exists(file)) {
    stop("SLO file not found: ", file, call. = FALSE)
  }

  data <- yaml::read_yaml(file)
  if (!is.list(data)) {
    stop("SLO file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE)
      ),
      data
    ),
    class = "shinyappkit_slo"
  )
}

#' @export
print.shinyappkit_slo <- function(x, ...) {
  cat("ShinyAppKit Operations SLO\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_slo_value(x$app, "unknown"), "\n", sep = "")
  cat("Tier: ", .sak_slo_value(x$service_tier, "unknown"), "\n", sep = "")
  cat("Objectives: ", length(x$objectives), "\n", sep = "")
  invisible(x)
}

#' Summarize SLO Objectives
#'
#' @param slo A SLO object from `shinyappkit_slo()`.
#'
#' @return A data frame with one row per objective.
#' @export
shinyappkit_slo_objectives <- function(slo) {
  slo <- .sak_as_slo(slo)
  objectives <- slo$objectives
  if (!is.list(objectives) || length(objectives) == 0) {
    return(data.frame(
      id = character(0),
      label = character(0),
      target = character(0),
      window = character(0),
      evidence = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(names(objectives), function(id) {
    objective <- objectives[[id]]
    data.frame(
      id = id,
      label = .sak_slo_value(objective$label, id),
      target = .sak_slo_value(objective$target, ""),
      window = .sak_slo_value(objective$window, ""),
      evidence = .sak_slo_value(objective$evidence, ""),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate an Operations SLO
#'
#' @param path Character scalar. Project root or SLO YAML path.
#'
#' @return A list with class `shinyappkit_slo_validation`.
#' @export
validate_operations_slo <- function(path = getwd()) {
  file <- .sak_slo_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_slo_check(
    "file",
    "Operations SLO YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate ops/shinyappkit-slo.yml with use_operations_slo()."
  )))

  slo <- NULL
  parse_error <- NULL
  if (exists) {
    slo <- tryCatch(shinyappkit_slo(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_slo_check(
    "parse",
    "Operations SLO YAML is readable",
    !exists || !is.null(slo),
    if (!is.null(slo)) .sak_slo_value(slo$schema_version, "") else "",
    .sak_slo_value(parse_error, "Fix ops/shinyappkit-slo.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(slo) && identical(.sak_slo_value(slo$schema_version, ""), "shinyappkit.slo.v1")
  checks <- c(checks, list(.sak_slo_check(
    "schema",
    "Operations SLO schema is current",
    !exists || schema_ok,
    if (!is.null(slo)) .sak_slo_value(slo$schema_version, "") else "",
    "Use schema_version shinyappkit.slo.v1."
  )))

  objectives <- if (!is.null(slo) && is.list(slo$objectives)) slo$objectives else list()
  has_objectives <- length(objectives) >= 3
  objective_names <- names(objectives)
  checks <- c(checks, list(.sak_slo_check(
    "objectives",
    "Availability, latency, and error objectives are defined",
    !exists || (has_objectives && all(c("availability", "latency", "error_rate") %in% objective_names)),
    if (length(objectives) > 0) paste(objective_names, collapse = ", ") else "",
    "Define availability, latency, and error_rate objectives with target, window, and evidence."
  )))

  objective_detail_ok <- length(objectives) > 0 && all(vapply(objectives, function(objective) {
    all(nzchar(c(
      .sak_slo_value(objective$target, ""),
      .sak_slo_value(objective$window, ""),
      .sak_slo_value(objective$evidence, "")
    )))
  }, logical(1)))
  checks <- c(checks, list(.sak_slo_check(
    "objective_detail",
    "Each objective has target, window, and evidence",
    !exists || objective_detail_ok,
    if (objective_detail_ok) "targets, windows, evidence" else "",
    "Add target, window, and evidence fields to every SLO objective."
  )))

  support <- if (!is.null(slo) && is.list(slo$support)) slo$support else list()
  support_ok <- all(nzchar(c(
    .sak_slo_value(support$owner, ""),
    .sak_slo_value(support$contact, ""),
    .sak_slo_value(support$escalation, "")
  )))
  checks <- c(checks, list(.sak_slo_check(
    "support",
    "Support owner, contact, and escalation are defined",
    !exists || support_ok,
    if (support_ok) paste(support$owner, support$contact, sep = " / ") else "",
    "Add support.owner, support.contact, and support.escalation."
  )))

  runbooks <- if (!is.null(slo) && is.list(slo$runbooks)) slo$runbooks else list()
  runbook_ok <- length(runbooks) >= 2 && all(vapply(runbooks, function(runbook) {
    nzchar(.sak_slo_value(runbook$title, "")) &&
      length(runbook$steps) > 0 &&
      all(nzchar(as.character(unlist(runbook$steps, use.names = FALSE))))
  }, logical(1)))
  checks <- c(checks, list(.sak_slo_check(
    "runbooks",
    "Incident triage and rollback runbooks are defined",
    !exists || runbook_ok,
    if (length(runbooks) > 0) paste(names(runbooks), collapse = ", ") else "",
    "Add at least incident_triage and rollback runbooks with actionable steps."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      slo = slo
    ),
    class = "shinyappkit_slo_validation"
  )
}

#' @export
print.shinyappkit_slo_validation <- function(x, ...) {
  cat("ShinyAppKit Operations SLO Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold an Operations SLO
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in the SLO artifact.
#' @param overwrite Logical. Overwrite an existing SLO artifact.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_operations_slo <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "ops", "shinyappkit-slo.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  slo <- list(
    schema_version = "shinyappkit.slo.v1",
    app = app_name,
    service_tier = "business-critical",
    support = list(
      owner = "Application Owner",
      contact = "owner@example.com",
      escalation = "on-call-primary -> product-owner -> platform-team"
    ),
    objectives = list(
      availability = list(
        label = "Monthly app availability",
        target = ">= 99.5%",
        window = "30d",
        evidence = "deployment healthcheck and operations snapshot"
      ),
      latency = list(
        label = "Interactive response time",
        target = "p95 <= 2s",
        window = "7d",
        evidence = "frontend telemetry or Shiny server access logs"
      ),
      error_rate = list(
        label = "User-visible server errors",
        target = "<= 1%",
        window = "7d",
        evidence = "audit log failures and incident review"
      )
    ),
    runbooks = list(
      incident_triage = list(
        title = "Incident triage",
        trigger = "SLO breach, failed healthcheck, or operator escalation",
        steps = c(
          "Open the operations panel and review readiness, gates, and audit tail.",
          "Check the deployment manifest healthcheck URL and latest release evidence.",
          "Classify impact, assign owner, and record audit event incident:triage.",
          "Escalate according to support.escalation if impact is production-critical."
        )
      ),
      rollback = list(
        title = "Rollback",
        trigger = "Release causes critical workflow or availability regression",
        steps = c(
          "Freeze new rollout flags in config/feature-flags.yml.",
          "Promote the previous approved image from deploy/shinyappkit-deployment.yml.",
          "Re-run run_enterprise_quality_gates() and validate_deployment_manifest().",
          "Document the rollback and corrective action in release evidence."
        )
      )
    )
  )

  yaml::write_yaml(slo, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_slo <- function(slo) {
  if (inherits(slo, "shinyappkit_slo")) return(slo)
  if (is.character(slo) && length(slo) == 1L) return(shinyappkit_slo(slo))
  stop("`slo` must be created with shinyappkit_slo().", call. = FALSE)
}

.sak_slo_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "ops", "shinyappkit-slo.yml"))
  path
}

.sak_slo_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_slo_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_slo_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
