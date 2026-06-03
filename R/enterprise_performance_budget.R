# Enterprise performance budgets for ShinyAppKit applications.

#' Read a ShinyAppKit Performance Budget
#'
#' @description
#' Reads a YAML performance-budget artifact for a ShinyAppKit app. The budget
#' makes latency, startup, memory, concurrency, capacity, load-test evidence,
#' and regression policy explicit before a Shiny app is released.
#'
#' @param path Character scalar. Project root or performance budget YAML path.
#'
#' @return A list with class `shinyappkit_performance_budget`.
#' @export
shinyappkit_performance_budget <- function(path = getwd()) {
  file <- .sak_perf_path(path)
  if (!file.exists(file)) {
    stop("Performance budget file not found: ", file, call. = FALSE)
  }

  data <- yaml::read_yaml(file)
  if (!is.list(data)) {
    stop("Performance budget file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE)
      ),
      data
    ),
    class = "shinyappkit_performance_budget"
  )
}

#' @export
print.shinyappkit_performance_budget <- function(x, ...) {
  cat("ShinyAppKit Performance Budget\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_perf_value(x$app, "unknown"), "\n", sep = "")
  cat("Profile: ", .sak_perf_value(x$profile, "unknown"), "\n", sep = "")
  cat("Critical flows: ", length(x$critical_flows), "\n", sep = "")
  invisible(x)
}

#' Summarize Performance Targets
#'
#' @param budget A budget object from `shinyappkit_performance_budget()`.
#'
#' @return A data frame with one row per top-level performance target.
#' @export
shinyappkit_performance_targets <- function(budget) {
  budget <- .sak_as_perf_budget(budget)
  targets <- budget$targets
  if (!is.list(targets) || length(targets) == 0) {
    return(data.frame(
      id = character(0),
      p95 = numeric(0),
      p99 = numeric(0),
      budget = numeric(0),
      evidence = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(names(targets), function(id) {
    target <- targets[[id]]
    data.frame(
      id = id,
      p95 = .sak_perf_number(target$p95, NA_real_),
      p99 = .sak_perf_number(target$p99, NA_real_),
      budget = .sak_perf_number(target$budget, target$per_session, target$baseline, NA_real_),
      evidence = .sak_perf_value(target$evidence, ""),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit Performance Budget
#'
#' @param path Character scalar. Project root or performance budget YAML path.
#'
#' @return A list with class `shinyappkit_performance_budget_validation`.
#' @export
validate_performance_budget <- function(path = getwd()) {
  file <- .sak_perf_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_perf_check(
    "file",
    "Performance budget YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate ops/shinyappkit-performance.yml with use_performance_budget()."
  )))

  budget <- NULL
  parse_error <- NULL
  if (exists) {
    budget <- tryCatch(shinyappkit_performance_budget(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_perf_check(
    "parse",
    "Performance budget YAML is readable",
    !exists || !is.null(budget),
    if (!is.null(budget)) .sak_perf_value(budget$schema_version, "") else "",
    .sak_perf_value(parse_error, "Fix ops/shinyappkit-performance.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(budget) && identical(.sak_perf_value(budget$schema_version, ""), "shinyappkit.performance.v1")
  checks <- c(checks, list(.sak_perf_check(
    "schema",
    "Performance budget schema is current",
    !exists || schema_ok,
    if (!is.null(budget)) .sak_perf_value(budget$schema_version, "") else "",
    "Use schema_version shinyappkit.performance.v1."
  )))

  targets <- if (!is.null(budget) && is.list(budget$targets)) budget$targets else list()
  required_targets <- c("interactive_latency_ms", "startup_time_ms", "memory_mb", "concurrent_sessions")
  has_targets <- all(required_targets %in% names(targets))
  target_detail_ok <- has_targets &&
    .sak_perf_number(targets$interactive_latency_ms$p95, Inf) > 0 &&
    .sak_perf_number(targets$interactive_latency_ms$p95, Inf) <= 2000 &&
    .sak_perf_number(targets$startup_time_ms$p95, Inf) > 0 &&
    .sak_perf_number(targets$startup_time_ms$p95, Inf) <= 5000 &&
    .sak_perf_number(targets$memory_mb$per_session, 0) > 0 &&
    .sak_perf_number(targets$memory_mb$process_limit, 0) >= .sak_perf_number(targets$memory_mb$per_session, Inf) &&
    .sak_perf_number(targets$concurrent_sessions$baseline, 0) >= 1 &&
    .sak_perf_number(targets$concurrent_sessions$peak, 0) >= .sak_perf_number(targets$concurrent_sessions$baseline, Inf) &&
    all(nzchar(vapply(required_targets, function(id) .sak_perf_value(targets[[id]]$evidence, ""), character(1))))
  checks <- c(checks, list(.sak_perf_check(
    "targets",
    "Latency, startup, memory, and concurrency targets are release-ready",
    !exists || target_detail_ok,
    if (target_detail_ok) paste(required_targets, collapse = ", ") else "",
    "Define interactive_latency_ms p95 <= 2000, startup_time_ms p95 <= 5000, memory_mb, concurrent_sessions, and evidence fields."
  )))

  flows <- if (!is.null(budget) && is.list(budget$critical_flows)) budget$critical_flows else list()
  flow_names <- names(flows)
  flow_detail_ok <- length(flows) >= 2 && all(vapply(flow_names, function(id) {
    flow <- flows[[id]]
    budget_ms <- .sak_perf_number(flow$budget_ms, Inf)
    all(nzchar(c(
      .sak_perf_value(flow$route, ""),
      .sak_perf_value(flow$evidence, "")
    ))) &&
      is.finite(budget_ms) &&
      budget_ms > 0 &&
      budget_ms <= 5000 &&
      length(.sak_perf_vector(flow$steps)) > 0
  }, logical(1)))
  checks <- c(checks, list(.sak_perf_check(
    "critical_flows",
    "Critical flows have route, budget, steps, and evidence",
    !exists || flow_detail_ok,
    if (length(flow_names) > 0) paste(flow_names, collapse = ", ") else "",
    "Define at least two critical flows with route, budget_ms <= 5000, steps, and evidence."
  )))

  load_test <- if (!is.null(budget) && is.list(budget$load_test)) budget$load_test else list()
  load_test_ok <- all(nzchar(c(
    .sak_perf_value(load_test$tool, ""),
    .sak_perf_value(load_test$command, ""),
    .sak_perf_value(load_test$artifact, ""),
    .sak_perf_value(load_test$cadence, "")
  )))
  checks <- c(checks, list(.sak_perf_check(
    "load_test",
    "Load-test tool, command, cadence, and artifact are defined",
    !exists || load_test_ok,
    if (load_test_ok) paste(load_test$tool, load_test$cadence, sep = " / ") else "",
    "Define load_test.tool, command, cadence, and artifact."
  )))

  capacity <- if (!is.null(budget) && is.list(budget$capacity)) budget$capacity else list()
  capacity_ok <- .sak_perf_number(capacity$max_sessions_per_process, 0) >= 1 &&
    nzchar(.sak_perf_value(capacity$deployment_tier, "")) &&
    nzchar(.sak_perf_value(capacity$scale_out_trigger, "")) &&
    nzchar(.sak_perf_value(capacity$cache_policy, ""))
  checks <- c(checks, list(.sak_perf_check(
    "capacity",
    "Capacity plan defines tier, session density, scale-out, and cache policy",
    !exists || capacity_ok,
    if (capacity_ok) paste0(capacity$max_sessions_per_process, " sessions/process") else "",
    "Define capacity.deployment_tier, max_sessions_per_process, scale_out_trigger, and cache_policy."
  )))

  regression <- if (!is.null(budget) && is.list(budget$regression_policy)) budget$regression_policy else list()
  threshold <- .sak_perf_number(regression$threshold_percent, Inf)
  regression_ok <- is.finite(threshold) &&
    threshold > 0 &&
    threshold <= 10 &&
    isTRUE(.sak_perf_bool(regression$block_release, default = FALSE, missing = FALSE)) &&
    nzchar(.sak_perf_value(regression$owner, ""))
  checks <- c(checks, list(.sak_perf_check(
    "regression_policy",
    "Regression policy blocks releases above tolerated degradation",
    !exists || regression_ok,
    if (regression_ok) paste0("threshold <= ", threshold, "%") else "",
    "Define regression_policy.threshold_percent <= 10, block_release true, and owner."
  )))

  observability <- if (!is.null(budget) && is.list(budget$observability)) budget$observability else list()
  metrics <- .sak_perf_vector(observability$metrics)
  observability_ok <- length(metrics) >= 3 && nzchar(.sak_perf_value(observability$dashboard, ""))
  checks <- c(checks, list(.sak_perf_check(
    "observability",
    "Runtime performance metrics and dashboard are defined",
    !exists || observability_ok,
    if (observability_ok) paste(metrics, collapse = ", ") else "",
    "Define at least three observability.metrics and an observability.dashboard."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      budget = budget
    ),
    class = "shinyappkit_performance_budget_validation"
  )
}

#' @export
print.shinyappkit_performance_budget_validation <- function(x, ...) {
  cat("ShinyAppKit Performance Budget Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit Performance Budget
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing performance budget.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_performance_budget <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "ops", "shinyappkit-performance.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  budget <- list(
    schema_version = "shinyappkit.performance.v1",
    app = app_name,
    profile = "business-critical",
    targets = list(
      interactive_latency_ms = list(
        p95 = 2000,
        p99 = 4000,
        evidence = "load-test summary or frontend telemetry p95"
      ),
      startup_time_ms = list(
        p95 = 5000,
        p99 = 8000,
        evidence = "cold-start smoke trace"
      ),
      memory_mb = list(
        per_session = 256,
        process_limit = 2048,
        evidence = "session memory profile and deployment metrics"
      ),
      concurrent_sessions = list(
        baseline = 25,
        peak = 75,
        evidence = "load-test concurrency trace"
      )
    ),
    critical_flows = list(
      overview_load = list(
        route = "overview",
        budget_ms = 2000,
        steps = c(
          "Open the overview route.",
          "Wait for primary metrics and status badges.",
          "Confirm no layout shift after data resolves."
        ),
        evidence = "shinytest2 or Playwright trace plus timing summary"
      ),
      operations_health = list(
        route = "operations",
        budget_ms = 2500,
        steps = c(
          "Open the operations route.",
          "Render readiness, quality gates, audit tail, and release evidence.",
          "Confirm failed-state remediation text remains visible."
        ),
        evidence = "operations smoke test and quality-gate output"
      )
    ),
    load_test = list(
      tool = "shinyloadtest or equivalent internal load harness",
      command = "Rscript tests/performance/run-load-smoke.R",
      cadence = "before_release",
      artifact = "performance/shinyappkit-load-summary.md"
    ),
    capacity = list(
      deployment_tier = "business-critical",
      max_sessions_per_process = 25,
      scale_out_trigger = "p95 latency > 2000ms or memory > 75% for 10 minutes",
      cache_policy = "cache shared reference data; never cache user-specific restricted data"
    ),
    regression_policy = list(
      threshold_percent = 10,
      block_release = TRUE,
      owner = "Performance Owner"
    ),
    observability = list(
      metrics = c("p95_latency_ms", "session_count", "memory_mb", "error_rate"),
      dashboard = "shinyappkit_ops_panel"
    )
  )

  yaml::write_yaml(budget, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_perf_budget <- function(budget) {
  if (inherits(budget, "shinyappkit_performance_budget")) return(budget)
  if (is.character(budget) && length(budget) == 1L) return(shinyappkit_performance_budget(budget))
  stop("`budget` must be created with shinyappkit_performance_budget().", call. = FALSE)
}

.sak_perf_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "ops", "shinyappkit-performance.yml"))
  path
}

.sak_perf_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_perf_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_perf_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_perf_number <- function(...) {
  values <- list(...)
  for (value in values) {
    if (is.null(value) || length(value) == 0 || is.na(value[[1]])) next
    out <- suppressWarnings(as.numeric(value[[1]]))
    if (is.finite(out) || is.infinite(out)) return(out)
  }
  NA_real_
}

.sak_perf_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_perf_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
