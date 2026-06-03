# Enterprise operations health snapshots for ShinyAppKit projects.

#' Build a ShinyAppKit Operations Snapshot
#'
#' @description
#' Collects production health signals for a ShinyAppKit project: readiness
#' score, quality-gate status, audit log summary, and runtime metadata. The
#' snapshot is intentionally lightweight so it can be rendered in an app,
#' written into release evidence, or evaluated in CI.
#'
#' @param path Character scalar. Project root.
#' @param audit_path Optional JSONL audit log path. Defaults to
#'   `SHINYAPPKIT_AUDIT_LOG` or `<path>/logs/audit.jsonl`.
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#' @param gates Character vector passed to `run_enterprise_quality_gates()`.
#' @param audit_tail Integer. Number of audit events to read from the end of the
#'   audit log.
#'
#' @return A list with class `shinyappkit_ops_snapshot`.
#' @export
#'
#' @examples
#' \dontrun{
#' shinyappkit_ops_snapshot(".")
#' }
shinyappkit_ops_snapshot <- function(
    path = getwd(),
    audit_path = NULL,
    profile = c("enterprise", "regulated", "starter"),
    gates = c("readiness", "benchmark", "frontend"),
    audit_tail = 100
) {
  profile <- match.arg(profile)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  audit_path <- .sak_ops_audit_path(root, audit_path)

  readiness <- .sak_ops_readiness(root, profile)
  quality_gates <- .sak_ops_gates(root, profile, gates)
  audit <- .sak_ops_audit(audit_path, audit_tail)
  slo <- .sak_ops_slo(root)
  health <- .sak_ops_health(readiness, quality_gates, audit, slo)

  out <- structure(
    list(
      generated_at = .sak_ops_timestamp(),
      path = root,
      profile = profile,
      health = health,
      project = .sak_ops_project(root),
      runtime = .sak_ops_runtime(),
      readiness = readiness,
      quality_gates = quality_gates,
      slo = slo,
      audit = audit
    ),
    class = "shinyappkit_ops_snapshot"
  )

  out
}

#' @export
print.shinyappkit_ops_snapshot <- function(x, ...) {
  cat("ShinyAppKit Operations Snapshot\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Generated: ", x$generated_at, "\n", sep = "")
  cat("Health: ", x$health$status, " (", x$health$label, ")\n", sep = "")
  cat("Readiness: ", x$readiness$score, "% (", x$readiness$level, ")\n", sep = "")
  cat("Quality gates: ", x$quality_gates$score, "%, passed=", x$quality_gates$passed, "\n", sep = "")
  cat("SLO: ", if (isTRUE(x$slo$passed)) "passed" else "review", "\n", sep = "")
  cat("Audit events: ", x$audit$total_events, ", failures=", x$audit$failure_events, "\n", sep = "")
  invisible(x)
}

#' Create a ShinyAppKit Operations Panel
#'
#' @description
#' Renders an operations health panel from `shinyappkit_ops_snapshot()` using
#' ShinyAppKit UX primitives. It is designed for internal admin tabs,
#' deployment smoke apps, and support dashboards.
#'
#' @param snapshot A snapshot from `shinyappkit_ops_snapshot()`.
#' @param title Character scalar. Screen title.
#' @param subtitle Optional supporting text.
#'
#' @return A Shiny UI tag list.
#' @export
#'
#' @examples
#' \dontrun{
#' shinyappkit_ops_panel(shinyappkit_ops_snapshot("."))
#' }
shinyappkit_ops_panel <- function(
    snapshot = shinyappkit_ops_snapshot(),
    title = "Operations Health",
    subtitle = NULL
) {
  status <- switch(
    snapshot$health$status,
    healthy = "success",
    warning = "warning",
    critical = "danger",
    "info"
  )

  shiny::tags$section(
    class = "sak-ops-panel",
    shinyappkit_screen(
      title = title,
      eyebrow = "ShinyAppKit Operations",
      subtitle = .sak_ops_or(subtitle, snapshot$health$message),
      status = shinyappkit_status_badge(snapshot$health$label, status),
      metrics = list(
        shinyappkit_metric(
          title = "Readiness",
          value = paste0(snapshot$readiness$score, "%"),
          caption = snapshot$readiness$level,
          status = .sak_ops_metric_status(snapshot$readiness$score, higher_is_better = TRUE)
        ),
        shinyappkit_metric(
          title = "Quality Gates",
          value = paste0(snapshot$quality_gates$score, "%"),
          caption = if (isTRUE(snapshot$quality_gates$passed)) "All required gates passed" else "Gate action required",
          status = if (isTRUE(snapshot$quality_gates$passed)) "success" else "danger"
        ),
        shinyappkit_metric(
          title = "Audit Events",
          value = as.character(snapshot$audit$total_events),
          caption = paste(snapshot$audit$failure_events, "failures in tail"),
          status = if (snapshot$audit$failure_events > 0) "warning" else "success"
        ),
        shinyappkit_metric(
          title = "Last Event",
          value = .sak_ops_or(snapshot$audit$last_event, "None"),
          caption = .sak_ops_or(snapshot$audit$last_timestamp, "No audit log events"),
          status = "info"
        ),
        shinyappkit_metric(
          title = "SLO",
          value = if (isTRUE(snapshot$slo$passed)) "Ready" else "Review",
          caption = snapshot$slo$evidence,
          status = if (isTRUE(snapshot$slo$passed)) "success" else "warning"
        )
      ),
      shiny::tags$div(
        class = "sak-ops-grid",
        .sak_ops_gate_table(snapshot$quality_gates$results),
        .sak_ops_slo_table(snapshot$slo),
        .sak_ops_audit_table(snapshot$audit$events)
      )
    )
  )
}

.sak_ops_readiness <- function(root, profile) {
  tryCatch(
    {
      readiness <- validate_enterprise_readiness(root, profile = profile, quiet = TRUE)
      list(
        available = TRUE,
        score = readiness$score,
        level = readiness$level,
        failed = readiness$results[!readiness$results$passed, , drop = FALSE],
        results = readiness$results
      )
    },
    error = function(e) {
      list(
        available = FALSE,
        score = 0,
        level = "unavailable",
        failed = data.frame(),
        results = data.frame(),
        error = conditionMessage(e)
      )
    }
  )
}

.sak_ops_gates <- function(root, profile, gates) {
  tryCatch(
    {
      gate_result <- run_enterprise_quality_gates(root, profile = profile, gates = gates, quiet = TRUE)
      list(
        available = TRUE,
        score = gate_result$score,
        passed = gate_result$passed,
        results = gate_result$results
      )
    },
    error = function(e) {
      list(
        available = FALSE,
        score = 0,
        passed = FALSE,
        results = data.frame(
          gate = "operations",
          status = "failed",
          passed = FALSE,
          required = TRUE,
          evidence = "",
          remediation = "Fix quality-gate execution errors.",
          output = conditionMessage(e),
          stringsAsFactors = FALSE
        ),
        error = conditionMessage(e)
      )
    }
  )
}

.sak_ops_audit <- function(audit_path, audit_tail) {
  events <- shinyappkit_read_audit_log(audit_path, n = audit_tail)
  total <- nrow(events)
  failures <- if (total == 0) 0L else sum(events$outcome %in% c("failure", "error"), na.rm = TRUE)
  warnings <- if (total == 0) 0L else sum(events$outcome == "warning", na.rm = TRUE)

  list(
    path = audit_path,
    exists = file.exists(audit_path),
    total_events = total,
    failure_events = failures,
    warning_events = warnings,
    last_event = if (total == 0) "" else events$event[[total]],
    last_timestamp = if (total == 0) "" else events$timestamp[[total]],
    events = events
  )
}

.sak_ops_slo <- function(root) {
  if (!exists("validate_operations_slo", mode = "function")) {
    return(list(available = FALSE, passed = FALSE, evidence = "SLO validator unavailable", results = data.frame()))
  }

  validation <- tryCatch(validate_operations_slo(root), error = function(e) NULL)
  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, evidence = "SLO unavailable", results = data.frame()))
  }

  list(
    available = TRUE,
    passed = validation$passed,
    evidence = if (isTRUE(validation$passed)) "SLO and runbooks valid" else basename(validation$file),
    results = validation$results
  )
}

.sak_ops_health <- function(readiness, quality_gates, audit, slo) {
  if (!isTRUE(quality_gates$passed) || readiness$score < 75) {
    return(list(
      status = "critical",
      label = "Action required",
      message = "Required quality gates or readiness checks are failing."
    ))
  }

  if (readiness$score < 90 || audit$failure_events > 0 || audit$warning_events > 0 || !isTRUE(slo$passed)) {
    return(list(
      status = "warning",
      label = "Watch",
      message = "The app is deployable, but operations evidence needs review."
    ))
  }

  list(
    status = "healthy",
    label = "Healthy",
    message = "Readiness, quality gates, and current audit evidence are healthy."
  )
}

.sak_ops_project <- function(root) {
  list(
    package = .sak_desc_field(root, "Package"),
    title = .sak_desc_field(root, "Title"),
    version = .sak_desc_field(root, "Version")
  )
}

.sak_ops_runtime <- function() {
  list(
    r_version = as.character(getRversion()),
    platform = R.version$platform,
    app_env = Sys.getenv("APP_ENV", "default")
  )
}

.sak_ops_audit_path <- function(root, audit_path) {
  if (!is.null(audit_path) && length(audit_path) == 1L && nzchar(audit_path)) {
    path <- audit_path
  } else {
    path <- Sys.getenv("SHINYAPPKIT_AUDIT_LOG", file.path("logs", "audit.jsonl"))
  }

  if (.sak_ops_is_absolute(path)) {
    normalizePath(path, winslash = "/", mustWork = FALSE)
  } else {
    normalizePath(file.path(root, path), winslash = "/", mustWork = FALSE)
  }
}

.sak_ops_is_absolute <- function(path) {
  grepl("^([A-Za-z]:)?[/\\\\]", path)
}

.sak_ops_timestamp <- function() {
  paste0(format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3"), "Z")
}

.sak_ops_metric_status <- function(value, higher_is_better = TRUE) {
  if (isTRUE(higher_is_better)) {
    if (value >= 90) return("success")
    if (value >= 75) return("warning")
    return("danger")
  }

  if (value == 0) "success" else "warning"
}

.sak_ops_or <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]]) || !nzchar(as.character(value[[1]]))) {
    return(fallback)
  }
  value
}

.sak_ops_gate_table <- function(results) {
  if (nrow(results) == 0) {
    return(shiny::tags$section(
      class = "sak-ops-card",
      shiny::tags$h2("Quality Gates"),
      shiny::tags$p(class = "sak-muted", "No quality-gate data available.")
    ))
  }

  rows <- lapply(seq_len(nrow(results)), function(i) {
    shiny::tags$tr(
      shiny::tags$td(results$gate[[i]]),
      shiny::tags$td(if (isTRUE(results$passed[[i]])) "passed" else "failed"),
      shiny::tags$td(results$evidence[[i]])
    )
  })

  shiny::tags$section(
    class = "sak-ops-card",
    shiny::tags$h2("Quality Gates"),
    shiny::tags$table(
      class = "sak-ops-table",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Gate"),
          shiny::tags$th("Status"),
          shiny::tags$th("Evidence")
        )
      ),
      shiny::tags$tbody(rows)
    )
  )
}

.sak_ops_slo_table <- function(slo) {
  results <- slo$results
  if (!is.data.frame(results) || nrow(results) == 0) {
    return(shiny::tags$section(
      class = "sak-ops-card",
      shiny::tags$h2("Operations SLO"),
      shiny::tags$p(class = "sak-muted", "No SLO validation data available.")
    ))
  }

  rows <- lapply(seq_len(nrow(results)), function(i) {
    shiny::tags$tr(
      shiny::tags$td(results$label[[i]]),
      shiny::tags$td(if (isTRUE(results$passed[[i]])) "passed" else "review"),
      shiny::tags$td(results$evidence[[i]])
    )
  })

  shiny::tags$section(
    class = "sak-ops-card",
    shiny::tags$h2("Operations SLO"),
    shiny::tags$table(
      class = "sak-ops-table",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Check"),
          shiny::tags$th("Status"),
          shiny::tags$th("Evidence")
        )
      ),
      shiny::tags$tbody(rows)
    )
  )
}

.sak_ops_audit_table <- function(events) {
  if (nrow(events) == 0) {
    return(shiny::tags$section(
      class = "sak-ops-card",
      shiny::tags$h2("Audit Tail"),
      shiny::tags$p(class = "sak-muted", "No audit events recorded yet.")
    ))
  }

  events <- utils::tail(events, 6)
  rows <- lapply(seq_len(nrow(events)), function(i) {
    shiny::tags$tr(
      shiny::tags$td(events$timestamp[[i]]),
      shiny::tags$td(events$event[[i]]),
      shiny::tags$td(events$actor[[i]]),
      shiny::tags$td(events$outcome[[i]])
    )
  })

  shiny::tags$section(
    class = "sak-ops-card",
    shiny::tags$h2("Audit Tail"),
    shiny::tags$table(
      class = "sak-ops-table",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Time"),
          shiny::tags$th("Event"),
          shiny::tags$th("Actor"),
          shiny::tags$th("Outcome")
        )
      ),
      shiny::tags$tbody(rows)
    )
  )
}
