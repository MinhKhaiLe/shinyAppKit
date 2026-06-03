# Maintained enterprise demo app for ShinyAppKit.

#' Read a ShinyAppKit Enterprise Demo App Manifest
#'
#' @description
#' Reads the manifest for a maintained ShinyAppKit enterprise demo app. The
#' manifest records the demo entrypoint, expected routes, quality gates, and
#' release evidence files so the example app can be validated as a framework
#' artifact.
#'
#' @param path Character scalar. Demo app root or manifest YAML path.
#'
#' @return A list with class `shinyappkit_demo_app`.
#' @export
shinyappkit_demo_app <- function(path = file.path(getwd(), "inst", "examples", "enterprise-demo")) {
  file <- .sak_demo_manifest_path(path)
  if (!file.exists(file)) {
    stop("Demo app manifest not found: ", file, call. = FALSE)
  }

  manifest <- yaml::read_yaml(file)
  if (!is.list(manifest)) {
    stop("Demo app manifest must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE),
        path = normalizePath(dirname(file), winslash = "/", mustWork = TRUE)
      ),
      manifest
    ),
    class = "shinyappkit_demo_app"
  )
}

#' @export
print.shinyappkit_demo_app <- function(x, ...) {
  cat("ShinyAppKit Enterprise Demo App\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("App: ", .sak_demo_value(x$app$title, "unknown"), "\n", sep = "")
  cat("Entrypoint: ", .sak_demo_value(x$entrypoint, "app.R"), "\n", sep = "")
  invisible(x)
}

#' Build the Maintained ShinyAppKit Enterprise Demo App
#'
#' @description
#' Creates a runnable enterprise demo app under `inst/examples` by default. The
#' app is generated with ShinyAppKit conventions, a Jenkins-compatible quality
#' and visual evidence pipeline, a demo manifest, and durable visual artifacts.
#'
#' @param path Character scalar. Target demo app directory.
#' @param title Character scalar. Demo app title.
#' @param desc Character scalar. Demo app description.
#' @param overwrite Logical. Overwrite existing generated files.
#' @param renv Logical. Write `renv.lock` for reproducible demo runs.
#'
#' @return A list with class `shinyappkit_demo_app_build`.
#' @export
build_enterprise_demo_app <- function(
    path = file.path(getwd(), "inst", "examples", "enterprise-demo"),
    title = "ShinyAppKit Enterprise Demo",
    desc = "Maintained enterprise demo app for ShinyAppKit.",
    overwrite = TRUE,
    renv = TRUE
) {
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) {
    stop("`path` must be a non-empty character scalar.", call. = FALSE)
  }

  result <- create_shinyappkit_app(
    path = path,
    title = title,
    desc = desc,
    overwrite = overwrite,
    renv = renv,
    ci = "none"
  )
  root <- normalizePath(result$path, winslash = "/", mustWork = TRUE)

  pruned <- .sak_prune_demo_hidden_files(root)
  jenkins <- .sak_write_demo_jenkinsfile(root, overwrite = overwrite)
  manifest <- .sak_write_demo_manifest(root, title = title, desc = desc, overwrite = overwrite)
  trimmed <- .sak_trim_demo_trailing_blank_lines(root)
  validation <- validate_enterprise_demo_app(root, readiness_threshold = 90)

  out <- structure(
    list(
      path = root,
      manifest = manifest$path,
      app = result,
      pruned = pruned,
      jenkins = jenkins,
      trimmed = trimmed,
      validation = validation
    ),
    class = "shinyappkit_demo_app_build"
  )

  print(out)
  invisible(out)
}

#' @export
print.shinyappkit_demo_app_build <- function(x, ...) {
  cat("ShinyAppKit Enterprise Demo App Build\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Manifest: ", x$manifest, "\n", sep = "")
  cat("Validation: ", if (isTRUE(x$validation$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Validate the Maintained ShinyAppKit Enterprise Demo App
#'
#' @param path Character scalar. Demo app root.
#' @param readiness_threshold Numeric readiness score required for the demo.
#'
#' @return A list with class `shinyappkit_demo_app_validation`.
#' @export
validate_enterprise_demo_app <- function(path = file.path(getwd(), "inst", "examples", "enterprise-demo"), readiness_threshold = 90) {
  root <- normalizePath(path, winslash = "/", mustWork = FALSE)
  checks <- list()

  exists <- dir.exists(root)
  checks <- c(checks, list(.sak_demo_check(
    "directory",
    "Demo app directory exists",
    exists,
    if (exists) basename(root) else "",
    "Run build_enterprise_demo_app() to create inst/examples/enterprise-demo."
  )))

  manifest <- NULL
  manifest_error <- NULL
  manifest_file <- .sak_demo_manifest_path(root)
  manifest_exists <- file.exists(manifest_file)
  if (manifest_exists) {
    manifest <- tryCatch(shinyappkit_demo_app(manifest_file), error = function(e) {
      manifest_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_demo_check(
    "manifest",
    "Demo app manifest exists and is readable",
    manifest_exists && !is.null(manifest),
    if (!is.null(manifest)) basename(manifest$file) else "",
    .sak_demo_value(manifest_error, "Write shinyappkit-demo.yml with build_enterprise_demo_app().")
  )))

  schema_ok <- !is.null(manifest) && identical(.sak_demo_value(manifest$schema_version, ""), "shinyappkit.demo_app.v1")
  checks <- c(checks, list(.sak_demo_check(
    "schema",
    "Demo app manifest schema is current",
    !manifest_exists || schema_ok,
    if (!is.null(manifest)) .sak_demo_value(manifest$schema_version, "") else "",
    "Use schema_version shinyappkit.demo_app.v1."
  )))

  required_files <- c(
    "DESCRIPTION",
    "app.R",
    "README.md",
    "Jenkinsfile",
    "config/feature-flags.yml",
    "governance/shinyappkit-data-governance.yml",
    "governance/shinyappkit-license-strategy.yml",
    "governance/shinyappkit-workflows.yml",
    "security/shinyappkit-security.yml",
    "ux/shinyappkit-visual-review.yml",
    "release/visual/shinyappkit-visual-artifacts.yml"
  )
  file_status <- file.exists(file.path(root, required_files))
  checks <- c(checks, list(.sak_demo_check(
    "required_files",
    "Demo app includes entrypoint, governance, security, workflow, visual, and CI evidence files",
    exists && all(file_status),
    paste(required_files[file_status], collapse = ", "),
    paste("Add missing demo files:", paste(required_files[!file_status], collapse = ", "))
  )))

  manifest_routes <- if (!is.null(manifest)) .sak_demo_vector(manifest$routes) else character(0)
  route_ok <- all(c("overview", "operations") %in% manifest_routes) &&
    .sak_demo_file_contains(file.path(root, "app.R"), "id = \"overview\"") &&
    .sak_demo_file_contains(file.path(root, "app.R"), "id = \"operations\"")
  checks <- c(checks, list(.sak_demo_check(
    "routes",
    "Demo app exposes overview and operations enterprise routes",
    exists && route_ok,
    paste(intersect(c("overview", "operations"), manifest_routes), collapse = ", "),
    "Keep overview and operations routes in app.R and shinyappkit-demo.yml."
  )))

  readiness <- NULL
  if (exists && exists("validate_enterprise_readiness", mode = "function")) {
    readiness <- tryCatch(validate_enterprise_readiness(root, quiet = TRUE), error = function(e) NULL)
  }
  readiness_ok <- !is.null(readiness) && readiness$score >= readiness_threshold && identical(readiness$level, "state_of_the_art_ready")
  checks <- c(checks, list(.sak_demo_check(
    "readiness",
    "Demo app reaches state_of_the_art_ready readiness",
    readiness_ok,
    if (!is.null(readiness)) paste0(readiness$score, "% ", readiness$level) else "",
    paste("Reach at least", readiness_threshold, "readiness points and state_of_the_art_ready.")
  )))

  gates <- NULL
  gate_ids <- c(
    "parse",
    "readiness",
    "benchmark",
    "frontend",
    "feature_flags",
    "operations_slo",
    "performance_budget",
    "dependency_inventory",
    "data_governance",
    "security_controls",
    "license_strategy",
    "workflow_contract",
    "design_tokens",
    "experience_contract",
    "visual_review"
  )
  if (exists && exists("run_enterprise_quality_gates", mode = "function")) {
    gates <- tryCatch(run_enterprise_quality_gates(root, gates = gate_ids, quiet = TRUE), error = function(e) NULL)
  }
  gates_ok <- !is.null(gates) && isTRUE(gates$passed) && gates$score == 100
  checks <- c(checks, list(.sak_demo_check(
    "quality_gates",
    "Demo app enterprise quality gates pass",
    gates_ok,
    if (!is.null(gates)) paste0(gates$score, "%") else "",
    "Fix demo app quality gates before release."
  )))

  visual <- if (exists && exists("validate_visual_review_artifacts", mode = "function")) {
    tryCatch(validate_visual_review_artifacts(root), error = function(e) NULL)
  } else {
    NULL
  }
  checks <- c(checks, list(.sak_demo_check(
    "visual_artifacts",
    "Demo app has manifest-backed visual artifacts",
    !is.null(visual) && isTRUE(visual$passed),
    if (!is.null(visual)) basename(visual$file) else "",
    "Run build_visual_review_artifacts() for the demo app."
  )))

  capture <- if (exists && exists("validate_visual_capture_pipeline", mode = "function")) {
    tryCatch(validate_visual_capture_pipeline(root), error = function(e) NULL)
  } else {
    NULL
  }
  ci_upload <- !is.null(capture) && any(
    capture$results$id == "ci_artifacts" &
      capture$results$passed &
      capture$results$evidence != "no CI workflow configured"
  )
  checks <- c(checks, list(.sak_demo_check(
    "visual_capture_ci",
    "Demo app visual capture pipeline includes CI artifact publishing",
    !is.null(capture) && isTRUE(capture$passed) && ci_upload,
    if (ci_upload) capture$results$evidence[capture$results$id == "ci_artifacts"][[1]] else "",
    "Keep Jenkinsfile or CI workflow publishing release/visual screenshots, manifest, and Playwright report."
  )))

  license <- if (exists && exists("validate_license_strategy", mode = "function")) {
    tryCatch(validate_license_strategy(root), error = function(e) NULL)
  } else {
    NULL
  }
  checks <- c(checks, list(.sak_demo_check(
    "license_strategy",
    "Demo app license strategy validates",
    !is.null(license) && isTRUE(license$passed),
    if (!is.null(license)) basename(license$file) else "",
    "Generate and fix governance/shinyappkit-license-strategy.yml."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      path = root,
      file = manifest_file,
      passed = all(results$passed),
      results = results,
      manifest = manifest,
      readiness = readiness,
      quality_gates = gates
    ),
    class = "shinyappkit_demo_app_validation"
  )
}

#' @export
print.shinyappkit_demo_app_validation <- function(x, ...) {
  cat("ShinyAppKit Enterprise Demo App Validation\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

.sak_demo_manifest_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path) || !grepl("\\.ya?ml$", path, ignore.case = TRUE)) {
    return(file.path(path, "shinyappkit-demo.yml"))
  }
  path
}

.sak_write_demo_manifest <- function(root, title, desc, overwrite = FALSE) {
  target <- normalizePath(file.path(root, "shinyappkit-demo.yml"), winslash = "/", mustWork = FALSE)
  if (file.exists(target) && !isTRUE(overwrite)) {
    return(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE))
  }

  manifest <- list(
    schema_version = "shinyappkit.demo_app.v1",
    app = list(
      title = title,
      description = desc,
      package = .sak_demo_desc_field(root, "Package", "shinyappkitenterprisedemo"),
      version = .sak_demo_desc_field(root, "Version", "0.0.0.9000")
    ),
    entrypoint = "app.R",
    run = list(
      local = "shiny::runApp('.')",
      installed = "shiny::runApp(system.file('examples', 'enterprise-demo', package = 'shinyAppKit'))"
    ),
    routes = c("overview", "operations"),
    required_quality_gates = c(
      "parse",
      "readiness",
      "benchmark",
      "frontend",
      "feature_flags",
      "operations_slo",
      "performance_budget",
      "dependency_inventory",
      "data_governance",
      "security_controls",
      "license_strategy",
      "workflow_contract",
      "design_tokens",
      "experience_contract",
      "visual_review"
    ),
    evidence_files = c(
      "governance/shinyappkit-data-governance.yml",
      "governance/shinyappkit-license-strategy.yml",
      "governance/shinyappkit-workflows.yml",
      "security/shinyappkit-security.yml",
      "release/visual/shinyappkit-visual-artifacts.yml",
      "Jenkinsfile"
    )
  )

  yaml::write_yaml(manifest, target)
  data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE)
}

.sak_prune_demo_hidden_files <- function(root) {
  files <- file.path(root, c(".Rbuildignore", ".prettierrc"))
  existing <- files[file.exists(files)]
  if (length(existing) > 0) {
    unlink(existing, force = TRUE)
  }
  data.frame(
    path = normalizePath(files, winslash = "/", mustWork = FALSE),
    action = ifelse(file.exists(files), "kept", "removed"),
    stringsAsFactors = FALSE
  )
}

.sak_trim_demo_trailing_blank_lines <- function(root) {
  files <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = FALSE, no.. = TRUE)
  files <- files[file.exists(files) & !dir.exists(files)]
  keep <- grepl("\\.(R|md|ya?ml|json|js|scss|css|lock|txt)$", files, ignore.case = TRUE) |
    basename(files) %in% c("DESCRIPTION", "Dockerfile", "Jenkinsfile")
  files <- files[keep]
  changed <- logical(length(files))

  for (i in seq_along(files)) {
    lines <- tryCatch(readLines(files[[i]], warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
    if (is.null(lines) || length(lines) == 0) next
    trimmed <- lines
    while (length(trimmed) > 0 && identical(trimmed[[length(trimmed)]], "")) {
      trimmed <- trimmed[-length(trimmed)]
    }
    if (!identical(lines, trimmed)) {
      writeLines(trimmed, files[[i]], useBytes = TRUE)
      changed[[i]] <- TRUE
    }
  }

  data.frame(
    path = normalizePath(files, winslash = "/", mustWork = FALSE),
    action = ifelse(changed, "trimmed", "unchanged"),
    stringsAsFactors = FALSE
  )
}

.sak_write_demo_jenkinsfile <- function(root, overwrite = FALSE) {
  target <- normalizePath(file.path(root, "Jenkinsfile"), winslash = "/", mustWork = FALSE)
  if (file.exists(target) && !isTRUE(overwrite)) {
    return(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE))
  }

  lines <- c(
    "pipeline {",
    "  agent any",
    "",
    "  stages {",
    "    stage('Enterprise Gates') {",
    "      steps {",
    "        sh \"Rscript -e \\\"shinyAppKit::validate_enterprise_readiness('.', quiet = TRUE); shinyAppKit::run_enterprise_quality_gates('.', gates = c('parse', 'readiness', 'benchmark', 'frontend'), quiet = TRUE)\\\"\"",
    "      }",
    "    }",
    "",
    "    stage('Visual Evidence') {",
    "      steps {",
    "        sh 'npm ci'",
    "        sh 'npm run lint'",
    "        sh 'npm run visual:capture'",
    "      }",
    "      post {",
    "        always {",
    "          archiveArtifacts artifacts: 'release/visual/**/*.png, release/visual/shinyappkit-visual-artifacts.yml, release/visual/playwright-report/**', fingerprint: true, allowEmptyArchive: false",
    "        }",
    "      }",
    "    }",
    "  }",
    "}"
  )

  writeLines(lines, target, useBytes = TRUE)
  data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE)
}

.sak_demo_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_demo_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_demo_desc_field <- function(root, field, fallback = "") {
  file <- file.path(root, "DESCRIPTION")
  if (!file.exists(file)) return(as.character(fallback[[1]]))
  desc <- tryCatch(read.dcf(file), error = function(e) NULL)
  if (is.null(desc) || !field %in% colnames(desc) || is.na(desc[1, field])) {
    return(as.character(fallback[[1]]))
  }
  value <- trimws(desc[1, field])
  if (!nzchar(value)) as.character(fallback[[1]]) else value
}

.sak_demo_file_contains <- function(file, pattern) {
  if (!file.exists(file)) return(FALSE)
  any(grepl(pattern, readLines(file, warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
}

.sak_demo_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_demo_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
