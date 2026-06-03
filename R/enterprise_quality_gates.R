# Enterprise quality gates for ShinyAppKit projects.

#' Run ShinyAppKit Enterprise Quality Gates
#'
#' @description
#' Executes a structured set of quality gates for a ShinyAppKit project. The
#' result is machine-readable and suitable for CI, release evidence, and local
#' developer checks.
#'
#' @param path Character scalar. Project root.
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#' @param gates Character vector of gates to run. Supported gates are
#'   `"parse"`, `"tests"`, `"readiness"`, `"benchmark"`, `"frontend"`,
#'   `"release_evidence"`, `"ops_snapshot"`, `"deployment_manifest"`, and
#'   `"feature_flags"`, `"operations_slo"`, `"performance_budget"`,
#'   `"dependency_inventory"`, `"data_governance"`, `"security_controls"`,
#'   `"license_strategy"`, `"workflow_contract"`, `"demo_app"`,
#'   `"design_tokens"`, `"experience_contract"`, and `"visual_review"`.
#' @param readiness_threshold Numeric readiness score required by the readiness
#'   gate.
#' @param quiet Logical. If `FALSE`, prints a compact report.
#'
#' @return A list with class `shinyappkit_quality_gates`.
#' @export
#'
#' @examples
#' \dontrun{
#' run_enterprise_quality_gates(".")
#' }
run_enterprise_quality_gates <- function(
    path = getwd(),
    profile = c("enterprise", "regulated", "starter"),
    gates = c("parse", "tests", "readiness", "benchmark", "frontend"),
    readiness_threshold = 90,
    quiet = FALSE
) {
  profile <- match.arg(profile)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  gates <- unique(as.character(gates))
  supported <- c("parse", "tests", "readiness", "benchmark", "frontend", "release_evidence", "ops_snapshot", "deployment_manifest", "feature_flags", "operations_slo", "performance_budget", "dependency_inventory", "data_governance", "security_controls", "license_strategy", "workflow_contract", "demo_app", "design_tokens", "experience_contract", "visual_review")
  unknown <- setdiff(gates, supported)
  if (length(unknown) > 0) {
    stop("Unsupported quality gate(s): ", paste(unknown, collapse = ", "), call. = FALSE)
  }

  results <- lapply(gates, function(gate) {
    switch(
      gate,
      parse = .sak_gate_parse(root),
      tests = .sak_gate_tests(root),
      readiness = .sak_gate_readiness(root, profile, readiness_threshold),
      benchmark = .sak_gate_benchmark(profile),
      frontend = .sak_gate_frontend(root),
      release_evidence = .sak_gate_release_evidence(root),
      ops_snapshot = .sak_gate_ops_snapshot(root, profile),
      deployment_manifest = .sak_gate_deployment_manifest(root),
      feature_flags = .sak_gate_feature_flags(root),
      operations_slo = .sak_gate_operations_slo(root),
      performance_budget = .sak_gate_performance_budget(root),
      dependency_inventory = .sak_gate_dependency_inventory(root),
      data_governance = .sak_gate_data_governance(root),
      security_controls = .sak_gate_security_controls(root),
      license_strategy = .sak_gate_license_strategy(root),
      workflow_contract = .sak_gate_workflow_contract(root),
      demo_app = .sak_gate_demo_app(root),
      design_tokens = .sak_gate_design_tokens(root),
      experience_contract = .sak_gate_experience_contract(root),
      visual_review = .sak_gate_visual_review(root)
    )
  })

  results <- do.call(rbind, results)
  results$passed <- as.logical(results$passed)
  required <- results$required
  score <- if (!any(required)) 100 else round(sum(results$passed[required], na.rm = TRUE) / sum(required) * 100)

  out <- structure(
    list(
      path = root,
      profile = profile,
      score = score,
      passed = all(results$passed[required], na.rm = TRUE) && !any(!results$passed[required], na.rm = TRUE),
      results = results
    ),
    class = "shinyappkit_quality_gates"
  )

  if (!isTRUE(quiet)) print(out)
  invisible(out)
}

#' @export
print.shinyappkit_quality_gates <- function(x, ...) {
  cat("ShinyAppKit Enterprise Quality Gates\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Profile: ", x$profile, "\n", sep = "")
  cat("Score: ", x$score, "%\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n\n", sep = "")

  for (i in seq_len(nrow(x$results))) {
    cat(
      " - ",
      x$results$gate[[i]],
      ": ",
      x$results$status[[i]],
      " (",
      x$results$evidence[[i]],
      ")\n",
      sep = ""
    )
  }

  invisible(x)
}

.sak_gate <- function(gate, status, passed, evidence, remediation, output = "", required = TRUE) {
  data.frame(
    gate = gate,
    status = status,
    passed = isTRUE(passed),
    required = isTRUE(required),
    evidence = if (length(evidence) == 0 || !nzchar(evidence[[1]])) "" else evidence[[1]],
    remediation = remediation,
    output = paste(output, collapse = "\n"),
    stringsAsFactors = FALSE
  )
}

.sak_gate_parse <- function(root) {
  files <- .sak_gate_r_files(root)
  if (length(files) == 0) {
    return(.sak_gate(
      "parse",
      "failed",
      FALSE,
      "0 R files",
      "Add app.R, server.R, ui.R, or R/*.R sources."
    ))
  }

  failed <- character(0)
  output <- character(0)
  for (file in files) {
    err <- tryCatch(
      {
        parse(file)
        NULL
      },
      error = function(e) e
    )
    if (!is.null(err)) {
      failed <- c(failed, file)
      output <- c(output, paste(basename(file), conditionMessage(err)))
    }
  }

  passed <- length(failed) == 0
  .sak_gate(
    "parse",
    if (passed) "passed" else "failed",
    passed,
    paste(length(files), "R files parsed"),
    "Fix syntax errors before release.",
    output
  )
}

.sak_gate_tests <- function(root) {
  test_dir <- file.path(root, "tests", "testthat")
  test_files <- list.files(test_dir, pattern = "^test.*\\.R$", full.names = TRUE)
  if (!dir.exists(test_dir) || length(test_files) == 0) {
    return(.sak_gate(
      "tests",
      "failed",
      FALSE,
      "no testthat tests",
      "Add tests/testthat.R and tests/testthat/test-*.R files."
    ))
  }
  if (!requireNamespace("testthat", quietly = TRUE)) {
    return(.sak_gate(
      "tests",
      "failed",
      FALSE,
      "testthat unavailable",
      "Install testthat to execute unit and module tests."
    ))
  }

  output <- character(0)
  err <- NULL
  output <- utils::capture.output(
    err <- tryCatch(
      {
        testthat::test_dir(test_dir, reporter = "summary")
        NULL
      },
      error = function(e) e
    )
  )

  passed <- is.null(err)
  .sak_gate(
    "tests",
    if (passed) "passed" else "failed",
    passed,
    paste(length(test_files), "test files"),
    "Fix failing unit, module, or browser smoke tests.",
    if (passed) output else c(output, conditionMessage(err))
  )
}

.sak_gate_readiness <- function(root, profile, threshold) {
  readiness <- validate_enterprise_readiness(root, profile = profile, quiet = TRUE)
  passed <- readiness$score >= threshold
  .sak_gate(
    "readiness",
    if (passed) "passed" else "failed",
    passed,
    paste0(readiness$score, "% ", readiness$level),
    paste("Reach at least", threshold, "readiness points before release.")
  )
}

.sak_gate_benchmark <- function(profile) {
  benchmark <- benchmark_enterprise_frameworks(profile = profile)
  shinyappkit_score <- benchmark$score$score[benchmark$score$framework == "shinyappkit"]
  competitor_best <- max(benchmark$score$score[benchmark$score$framework %in% c("golem", "rhino")])
  passed <- shinyappkit_score >= competitor_best && nrow(benchmark$gaps) == 0
  .sak_gate(
    "benchmark",
    if (passed) "passed" else "failed",
    passed,
    paste0("ShinyAppKit ", shinyappkit_score, "%, benchmark best ", competitor_best, "%"),
    "Close open benchmark gaps before claiming framework parity."
  )
}

.sak_gate_frontend <- function(root) {
  check <- .sak_check_frontend_pipeline(root)
  .sak_gate(
    "frontend",
    if (isTRUE(check$passed)) "passed" else "failed",
    isTRUE(check$passed),
    check$evidence,
    check$remediation
  )
}

.sak_gate_release_evidence <- function(root) {
  files <- c(
    file.path(root, "release", "shinyappkit-release-evidence.yml"),
    file.path(root, "release", "shinyappkit-release-evidence.md")
  )
  passed <- all(file.exists(files))
  .sak_gate(
    "release_evidence",
    if (passed) "passed" else "failed",
    passed,
    paste(basename(files[file.exists(files)]), collapse = ", "),
    "Run build_release_evidence() and commit or archive the generated evidence for regulated releases."
  )
}

.sak_gate_deployment_manifest <- function(root) {
  validation <- validate_deployment_manifest(root)
  .sak_gate(
    "deployment_manifest",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix deploy/shinyappkit-deployment.yml with build_deployment_manifest().",
    paste(validation$results$remediation[!validation$results$passed], collapse = "\n")
  )
}

.sak_gate_ops_snapshot <- function(root, profile) {
  snapshot <- shinyappkit_ops_snapshot(
    root,
    profile = profile,
    gates = c("readiness", "benchmark", "frontend")
  )
  passed <- !identical(snapshot$health$status, "critical")
  .sak_gate(
    "ops_snapshot",
    if (passed) "passed" else "failed",
    passed,
    paste(snapshot$health$status, snapshot$health$label),
    "Review operations health, readiness, quality gates, and audit evidence."
  )
}

.sak_gate_feature_flags <- function(root) {
  validation <- validate_feature_flags(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "feature_flags",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix config/feature-flags.yml with use_feature_flags().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_operations_slo <- function(root) {
  validation <- validate_operations_slo(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "operations_slo",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix ops/shinyappkit-slo.yml with use_operations_slo().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_performance_budget <- function(root) {
  validation <- validate_performance_budget(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "performance_budget",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix ops/shinyappkit-performance.yml with use_performance_budget().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_dependency_inventory <- function(root) {
  validation <- validate_dependency_inventory(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "dependency_inventory",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix compliance/shinyappkit-dependencies.yml with build_dependency_inventory().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_data_governance <- function(root) {
  validation <- validate_data_governance(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "data_governance",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix governance/shinyappkit-data-governance.yml with use_data_governance().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_security_controls <- function(root) {
  validation <- validate_security_controls(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "security_controls",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix security/shinyappkit-security.yml with use_security_controls().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_license_strategy <- function(root) {
  validation <- validate_license_strategy(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "license_strategy",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix governance/shinyappkit-license-strategy.yml with use_license_strategy().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_workflow_contract <- function(root) {
  validation <- validate_workflow_contract(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "workflow_contract",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix governance/shinyappkit-workflows.yml with use_workflow_contract().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_demo_app <- function(root) {
  demo_path <- if (file.exists(file.path(root, "shinyappkit-demo.yml"))) {
    root
  } else {
    file.path(root, "inst", "examples", "enterprise-demo")
  }
  validation <- validate_enterprise_demo_app(demo_path)
  failed <- validation$results$remediation[!validation$results$passed]
  readiness <- if (!is.null(validation$readiness)) paste0(validation$readiness$score, "%") else basename(demo_path)
  .sak_gate(
    "demo_app",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    paste(basename(demo_path), readiness),
    "Create and fix the maintained enterprise demo app with build_enterprise_demo_app().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_design_tokens <- function(root) {
  validation <- validate_design_tokens(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "design_tokens",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix ux/shinyappkit-design-tokens.yml with use_design_tokens().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_experience_contract <- function(root) {
  validation <- validate_experience_contract(root)
  failed <- validation$results$remediation[!validation$results$passed]
  .sak_gate(
    "experience_contract",
    if (isTRUE(validation$passed)) "passed" else "failed",
    validation$passed,
    basename(validation$file),
    "Create and fix ux/shinyappkit-experience.yml with use_experience_contract().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_visual_review <- function(root) {
  validation <- validate_visual_review(root)
  artifact_validation <- validate_visual_review_artifacts(root)
  capture_validation <- if (file.exists(file.path(root, "package.json")) || file.exists(file.path(root, "playwright.config.js"))) {
    validate_visual_capture_pipeline(root)
  } else {
    NULL
  }
  failed <- c(
    validation$results$remediation[!validation$results$passed],
    artifact_validation$results$remediation[!artifact_validation$results$passed],
    if (!is.null(capture_validation)) capture_validation$results$remediation[!capture_validation$results$passed] else character(0)
  )
  passed <- isTRUE(validation$passed) &&
    isTRUE(artifact_validation$passed) &&
    (is.null(capture_validation) || isTRUE(capture_validation$passed))
  artifact_count <- if (is.data.frame(artifact_validation$artifacts)) {
    sum(artifact_validation$artifacts$exists)
  } else {
    0L
  }
  capture_evidence <- if (!is.null(capture_validation) && isTRUE(capture_validation$passed)) {
    ci_artifacts <- capture_validation$results[
      capture_validation$results$id == "ci_artifacts" &
        capture_validation$results$passed &
        capture_validation$results$evidence != "no CI workflow configured",
      ,
      drop = FALSE
    ]
    if (nrow(ci_artifacts) > 0) ", browser capture pipeline + CI artifacts" else ", browser capture pipeline"
  } else {
    ""
  }
  .sak_gate(
    "visual_review",
    if (passed) "passed" else "failed",
    passed,
    paste0(basename(validation$file), ", ", artifact_count, " artifacts", capture_evidence),
    "Create ux/shinyappkit-visual-review.yml and run build_visual_review_artifacts().",
    paste(failed, collapse = "\n")
  )
}

.sak_gate_r_files <- function(root) {
  dirs <- c(file.path(root, "R"), file.path(root, "app"))
  files <- character(0)
  for (dir in dirs) {
    if (dir.exists(dir)) {
      files <- c(files, list.files(dir, pattern = "\\.R$", recursive = TRUE, full.names = TRUE))
    }
  }
  files <- c(files, file.path(root, c("app.R", "server.R", "ui.R", "global.R")))
  unique(normalizePath(files[file.exists(files)], winslash = "/", mustWork = FALSE))
}
