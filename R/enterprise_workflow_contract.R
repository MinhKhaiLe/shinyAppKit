# Enterprise workflow contracts for ShinyAppKit applications.

#' Read a ShinyAppKit Workflow Contract
#'
#' @description
#' Reads a YAML workflow contract for a ShinyAppKit app. The contract connects
#' business workflows with route ids, command actions, permissions, data
#' sources, audit events, SLO expectations, approvals, and rollback policy.
#'
#' @param path Character scalar. Project root or workflow contract YAML path.
#'
#' @return A list with class `shinyappkit_workflow_contract`.
#' @export
shinyappkit_workflow_contract <- function(path = getwd()) {
  file <- .sak_workflow_path(path)
  if (!file.exists(file)) {
    stop("Workflow contract file not found: ", file, call. = FALSE)
  }

  contract <- yaml::read_yaml(file)
  if (!is.list(contract)) {
    stop("Workflow contract file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(file = normalizePath(file, winslash = "/", mustWork = TRUE)),
      contract
    ),
    class = "shinyappkit_workflow_contract"
  )
}

#' @export
print.shinyappkit_workflow_contract <- function(x, ...) {
  cat("ShinyAppKit Workflow Contract\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_workflow_value(x$app, "unknown"), "\n", sep = "")
  cat("Workflows: ", length(x$workflows), "\n", sep = "")
  cat("Actors: ", length(x$actors), "\n", sep = "")
  invisible(x)
}

#' Summarize Governed Workflows
#'
#' @param contract A contract object from `shinyappkit_workflow_contract()`.
#'
#' @return A data frame with one row per workflow.
#' @export
shinyappkit_workflows <- function(contract) {
  contract <- .sak_as_workflow_contract(contract)
  workflows <- contract$workflows
  if (!is.list(workflows) || length(workflows) == 0) {
    return(data.frame(
      id = character(0),
      label = character(0),
      route = character(0),
      action_id = character(0),
      permission = character(0),
      owner = character(0),
      criticality = character(0),
      audit_events = character(0),
      stringsAsFactors = FALSE
    ))
  }

  workflow_names <- .sak_workflow_names(workflows, "workflow")
  rows <- lapply(workflow_names, function(id) {
    workflow <- workflows[[id]]
    data.frame(
      id = id,
      label = .sak_workflow_value(workflow$label, id),
      route = .sak_workflow_value(workflow$route, ""),
      action_id = .sak_workflow_value(workflow$action_id, ""),
      permission = .sak_workflow_value(workflow$permission, ""),
      owner = .sak_workflow_value(workflow$owner, ""),
      criticality = .sak_workflow_value(workflow$criticality, ""),
      audit_events = paste(.sak_workflow_vector(workflow$audit_events), collapse = ","),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit Workflow Contract
#'
#' @param path Character scalar. Project root or workflow contract YAML path.
#'
#' @return A list with class `shinyappkit_workflow_validation`.
#' @export
validate_workflow_contract <- function(path = getwd()) {
  file <- .sak_workflow_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_workflow_check(
    "file",
    "Workflow contract YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate governance/shinyappkit-workflows.yml with use_workflow_contract()."
  )))

  contract <- NULL
  parse_error <- NULL
  if (exists) {
    contract <- tryCatch(shinyappkit_workflow_contract(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_workflow_check(
    "parse",
    "Workflow contract YAML is readable",
    !exists || !is.null(contract),
    if (!is.null(contract)) .sak_workflow_value(contract$schema_version, "") else "",
    .sak_workflow_value(parse_error, "Fix governance/shinyappkit-workflows.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(contract) && identical(.sak_workflow_value(contract$schema_version, ""), "shinyappkit.workflow.v1")
  checks <- c(checks, list(.sak_workflow_check(
    "schema",
    "Workflow schema is current",
    !exists || schema_ok,
    if (!is.null(contract)) .sak_workflow_value(contract$schema_version, "") else "",
    "Use schema_version shinyappkit.workflow.v1."
  )))

  actors <- if (!is.null(contract) && is.list(contract$actors)) contract$actors else list()
  actor_names <- .sak_workflow_names(actors, "actor")
  actors_ok <- length(actors) >= 3 &&
    all(c("business_user", "operator", "maintainer") %in% actor_names) &&
    all(vapply(actor_names, function(id) {
      actor <- actors[[id]]
      all(nzchar(c(
        .sak_workflow_value(actor$label, ""),
        .sak_workflow_value(actor$role, ""),
        .sak_workflow_value(actor$responsibility, "")
      )))
    }, logical(1)))
  checks <- c(checks, list(.sak_workflow_check(
    "actors",
    "Actors map business personas to runtime roles and responsibilities",
    !exists || actors_ok,
    if (length(actor_names) > 0) paste(actor_names, collapse = ", ") else "",
    "Define at least business_user, operator, and maintainer actors with label, role, and responsibility."
  )))

  workflows <- if (!is.null(contract) && is.list(contract$workflows)) contract$workflows else list()
  workflow_names <- .sak_workflow_names(workflows, "workflow")
  allowed_criticality <- c("low", "medium", "high", "regulated")
  workflow_ok <- length(workflows) >= 3 &&
    all(vapply(workflow_names, function(id) {
      workflow <- workflows[[id]]
      audit_events <- .sak_workflow_vector(workflow$audit_events)
      data_sources <- .sak_workflow_vector(workflow$data_sources)
      actor_refs <- .sak_workflow_vector(workflow$actors)
      all(nzchar(c(
        .sak_workflow_value(workflow$label, ""),
        .sak_workflow_value(workflow$route, ""),
        .sak_workflow_value(workflow$action_id, ""),
        .sak_workflow_value(workflow$permission, ""),
        .sak_workflow_value(workflow$owner, ""),
        .sak_workflow_value(workflow$trigger, ""),
        .sak_workflow_value(workflow$success_outcome, ""),
        .sak_workflow_value(workflow$failure_outcome, "")
      ))) &&
        .sak_workflow_value(workflow$criticality, "") %in% allowed_criticality &&
        length(audit_events) >= 2 &&
        length(data_sources) >= 1 &&
        length(actor_refs) >= 1 &&
        all(actor_refs %in% actor_names)
    }, logical(1)))
  checks <- c(checks, list(.sak_workflow_check(
    "workflows",
    "Workflows define route, action, permission, actors, data, audit, owner, outcomes, and criticality",
    !exists || workflow_ok,
    if (length(workflow_names) > 0) paste(workflow_names, collapse = ", ") else "",
    "Define at least three workflows with route, action_id, permission, actors, data_sources, audit_events, owner, trigger, success/failure outcomes, and criticality."
  )))

  state_ok <- length(workflows) >= 1 &&
    all(vapply(workflow_names, function(id) {
      states <- if (is.list(workflows[[id]]$states)) workflows[[id]]$states else list()
      state_names <- .sak_workflow_names(states, "state")
      all(c("ready", "running", "blocked", "completed") %in% state_names) &&
        all(vapply(state_names, function(state_id) {
          state <- states[[state_id]]
          nzchar(.sak_workflow_value(state$label, "")) &&
            nzchar(.sak_workflow_value(state$user_message, ""))
        }, logical(1)))
    }, logical(1)))
  checks <- c(checks, list(.sak_workflow_check(
    "states",
    "Workflow states document ready, running, blocked, and completed user-visible behavior",
    !exists || state_ok,
    if (state_ok) "ready, running, blocked, completed" else "",
    "Define ready, running, blocked, and completed states with label and user_message for every workflow."
  )))

  slo_ok <- length(workflows) >= 1 &&
    all(vapply(workflow_names, function(id) {
      slo <- if (is.list(workflows[[id]]$slo)) workflows[[id]]$slo else list()
      .sak_workflow_number(slo$target_minutes, 0) > 0 &&
        nzchar(.sak_workflow_value(slo$escalation, "")) &&
        nzchar(.sak_workflow_value(slo$evidence, ""))
    }, logical(1)))
  checks <- c(checks, list(.sak_workflow_check(
    "slo",
    "Workflow SLOs define target time, escalation, and evidence",
    !exists || slo_ok,
    if (slo_ok) "workflow SLOs defined" else "",
    "Define slo.target_minutes, slo.escalation, and slo.evidence for every workflow."
  )))

  approvals <- if (!is.null(contract) && is.list(contract$approvals)) contract$approvals else list()
  approval_paths <- .sak_workflow_vector(approvals$required_for)
  approvals_ok <- length(approval_paths) >= 2 &&
    all(approval_paths %in% workflow_names) &&
    all(nzchar(c(
      .sak_workflow_value(approvals$approver_role, ""),
      .sak_workflow_value(approvals$evidence, "")
    ))) &&
    isTRUE(.sak_workflow_bool(approvals$segregation_of_duties, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_workflow_check(
    "approvals",
    "Approval policy covers critical workflows with role and segregation-of-duties evidence",
    !exists || approvals_ok,
    if (length(approval_paths) > 0) paste(approval_paths, collapse = ", ") else "",
    "Define approvals.required_for, approver_role, evidence, and segregation_of_duties: true."
  )))

  rollback <- if (!is.null(contract) && is.list(contract$rollback)) contract$rollback else list()
  rollback_ok <- all(nzchar(c(
    .sak_workflow_value(rollback$owner, ""),
    .sak_workflow_value(rollback$trigger, ""),
    .sak_workflow_value(rollback$runbook, ""),
    .sak_workflow_value(rollback$communication, "")
  ))) &&
    isTRUE(.sak_workflow_bool(rollback$tested, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_workflow_check(
    "rollback",
    "Rollback policy defines owner, trigger, runbook, communication, and test evidence",
    !exists || rollback_ok,
    if (rollback_ok) .sak_workflow_value(rollback$runbook, "") else "",
    "Define rollback.owner, trigger, runbook, communication, and tested: true."
  )))

  observability <- if (!is.null(contract) && is.list(contract$observability)) contract$observability else list()
  metrics <- .sak_workflow_vector(observability$metrics)
  observability_ok <- length(metrics) >= 3 &&
    all(c("workflow_started", "workflow_completed", "workflow_failed") %in% .sak_workflow_vector(observability$audit_events)) &&
    nzchar(.sak_workflow_value(observability$dashboard, ""))
  checks <- c(checks, list(.sak_workflow_check(
    "observability",
    "Workflow observability defines metrics, audit events, and dashboard evidence",
    !exists || observability_ok,
    if (length(metrics) > 0) paste(metrics, collapse = ", ") else "",
    "Define observability.metrics, dashboard, and audit_events including workflow_started, workflow_completed, and workflow_failed."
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
    class = "shinyappkit_workflow_validation"
  )
}

#' @export
print.shinyappkit_workflow_validation <- function(x, ...) {
  cat("ShinyAppKit Workflow Contract Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit Workflow Contract
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing workflow contract.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_workflow_contract <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "governance", "shinyappkit-workflows.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  contract <- list(
    schema_version = "shinyappkit.workflow.v1",
    app = app_name,
    intent = list(
      scope = "governed enterprise workflows that connect UI actions, permissions, data, audit, and operations evidence",
      source_of_truth = "route registry, action registry, data governance, security controls, SLOs, and release evidence"
    ),
    actors = list(
      business_user = list(
        label = "Business user",
        role = "viewer",
        responsibility = "Review governed information and request approved outputs."
      ),
      operator = list(
        label = "Operations user",
        role = "operator",
        responsibility = "Execute governed workflows and acknowledge operational exceptions."
      ),
      maintainer = list(
        label = "Application maintainer",
        role = "maintainer",
        responsibility = "Maintain runbooks, releases, configuration, and workflow evidence."
      )
    ),
    workflows = list(
      decision_review = .sak_workflow_template(
        label = "Review decision dashboard",
        route = "overview",
        action_id = "go-overview",
        permission = "app:view",
        actors = c("business_user", "operator"),
        owner = "Business Owner",
        trigger = "User opens the control center to review current operational evidence.",
        data_sources = c("operational_metrics"),
        audit_events = c("workflow_started", "data_access", "workflow_completed"),
        criticality = "high",
        success_outcome = "User can assess readiness, status, and next action without support escalation.",
        failure_outcome = "User sees a blocked state with incident contact and evidence link.",
        target_minutes = 5
      ),
      incident_triage = .sak_workflow_template(
        label = "Triage operations health",
        route = "operations",
        action_id = "go-operations",
        permission = "ops:view",
        actors = c("operator", "maintainer"),
        owner = "Operations Owner",
        trigger = "Quality gate, readiness, audit, or SLO signal requires investigation.",
        data_sources = c("operational_metrics", "runtime_audit_log"),
        audit_events = c("workflow_started", "incident_acknowledge", "workflow_completed"),
        criticality = "regulated",
        success_outcome = "Operator identifies failed gate, accountable owner, and remediation evidence.",
        failure_outcome = "Incident is escalated to maintainer with release evidence attached.",
        target_minutes = 15
      ),
      release_promotion = .sak_workflow_template(
        label = "Promote release evidence",
        route = "operations",
        action_id = "refresh-evidence",
        permission = "release:review",
        actors = c("maintainer"),
        owner = "Release Owner",
        trigger = "Release candidate is ready for quality or production promotion.",
        data_sources = c("release_evidence", "dependency_inventory", "visual_review"),
        audit_events = c("workflow_started", "release_review", "workflow_completed"),
        criticality = "regulated",
        success_outcome = "Release reviewer sees required gates, rollback policy, and evidence status.",
        failure_outcome = "Release is blocked with failed gate, owner, and remediation trail.",
        target_minutes = 30
      )
    ),
    approvals = list(
      required_for = c("incident_triage", "release_promotion"),
      approver_role = "maintainer",
      segregation_of_duties = TRUE,
      evidence = "Approval decision must be captured in release evidence or audit JSONL."
    ),
    rollback = list(
      owner = "Release Owner",
      trigger = "Workflow failure affects release-blocking gate, regulated data, or operational availability.",
      runbook = "deploy/shinyappkit-deployment.yml rollback_policy plus ops/shinyappkit-slo.yml rollback_runbook",
      communication = "Notify business owner, operations owner, and security owner with evidence link.",
      tested = TRUE
    ),
    observability = list(
      metrics = c("workflow_duration_minutes", "workflow_success_rate", "workflow_blocked_count"),
      audit_events = c("workflow_started", "workflow_completed", "workflow_failed"),
      dashboard = "shinyappkit_ops_panel()"
    )
  )

  yaml::write_yaml(contract, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_workflow_template <- function(
    label,
    route,
    action_id,
    permission,
    actors,
    owner,
    trigger,
    data_sources,
    audit_events,
    criticality,
    success_outcome,
    failure_outcome,
    target_minutes
) {
  list(
    label = label,
    route = route,
    action_id = action_id,
    permission = permission,
    actors = actors,
    owner = owner,
    trigger = trigger,
    data_sources = data_sources,
    audit_events = audit_events,
    criticality = criticality,
    success_outcome = success_outcome,
    failure_outcome = failure_outcome,
    states = list(
      ready = list(label = "Ready", user_message = "Workflow can be started with visible owner, route, and permission context."),
      running = list(label = "Running", user_message = "Workflow is executing and preserves screen position plus audit context."),
      blocked = list(label = "Blocked", user_message = "Workflow is blocked with owner, escalation, and remediation evidence."),
      completed = list(label = "Completed", user_message = "Workflow completed and produced reviewable audit evidence.")
    ),
    slo = list(
      target_minutes = target_minutes,
      escalation = "Escalate to workflow owner when target is exceeded.",
      evidence = "workflow_duration_minutes metric and audit JSONL event trail"
    )
  )
}

.sak_as_workflow_contract <- function(contract) {
  if (inherits(contract, "shinyappkit_workflow_contract")) return(contract)
  if (is.character(contract) && length(contract) == 1L) return(shinyappkit_workflow_contract(contract))
  stop("`contract` must be created with shinyappkit_workflow_contract().", call. = FALSE)
}

.sak_workflow_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "governance", "shinyappkit-workflows.yml"))
  path
}

.sak_workflow_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_workflow_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_workflow_names <- function(items, prefix) {
  if (!is.list(items) || length(items) == 0) return(character(0))
  item_names <- names(items)
  if (is.null(item_names) || any(!nzchar(item_names))) {
    item_names <- paste0(prefix, "_", seq_along(items))
  }
  item_names
}

.sak_workflow_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_workflow_number <- function(...) {
  values <- list(...)
  for (value in values) {
    if (is.null(value) || length(value) == 0) next
    out <- suppressWarnings(as.numeric(value[[1]]))
    if (!is.na(out)) return(out)
  }
  NA_real_
}

.sak_workflow_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_workflow_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
