# Deployment manifest tooling for ShinyAppKit applications.

#' Build a ShinyAppKit Deployment Manifest
#'
#' @description
#' Writes a machine-readable deployment manifest for a ShinyAppKit application.
#' The manifest captures environment promotion assumptions, image coordinates,
#' health checks, secret names, rollback policy, and quality evidence hooks.
#'
#' @param path Character scalar. Project root.
#' @param output Character scalar. Manifest file path.
#' @param app_name Optional app name. Defaults to DESCRIPTION Package or
#'   `basename(path)`.
#' @param version Optional app version. Defaults to DESCRIPTION Version.
#' @param image Optional container image name.
#' @param environments Character vector of deployment environments.
#' @param port Integer Shiny port exposed by the app.
#' @param health_path Character scalar. HTTP path used for a deployment smoke
#'   health check.
#' @param required_secrets Character vector of secret names required at runtime.
#' @param overwrite Logical. Overwrite an existing manifest.
#'
#' @return A list with class `shinyappkit_deployment_manifest`.
#' @export
#'
#' @examples
#' \dontrun{
#' build_deployment_manifest(".")
#' }
build_deployment_manifest <- function(
    path = getwd(),
    output = file.path(path, "deploy", "shinyappkit-deployment.yml"),
    app_name = NULL,
    version = NULL,
    image = NULL,
    environments = c("quality", "production"),
    port = 3838L,
    health_path = "/",
    required_secrets = character(0),
    overwrite = TRUE
) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_deploy_app_name(root, app_name)
  version <- .sak_deploy_version(root, version)
  image <- .sak_deploy_image(app_name, image)
  output <- normalizePath(output, winslash = "/", mustWork = FALSE)

  if (file.exists(output) && !isTRUE(overwrite)) {
    stop("Deployment manifest already exists: ", output, call. = FALSE)
  }

  manifest <- .sak_deploy_manifest(
    root = root,
    app_name = app_name,
    version = version,
    image = image,
    environments = environments,
    port = port,
    health_path = health_path,
    required_secrets = required_secrets
  )

  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(manifest, output)

  out <- structure(
    list(
      path = root,
      file = normalizePath(output, winslash = "/", mustWork = TRUE),
      manifest = manifest,
      validation = validate_deployment_manifest(output)
    ),
    class = "shinyappkit_deployment_manifest"
  )

  print(out)
  invisible(out)
}

#' @export
print.shinyappkit_deployment_manifest <- function(x, ...) {
  cat("ShinyAppKit Deployment Manifest\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", x$manifest$metadata$app_name, " ", x$manifest$metadata$version, "\n", sep = "")
  cat("Validation: ", if (isTRUE(x$validation$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Validate a ShinyAppKit Deployment Manifest
#'
#' @description
#' Validates a deployment manifest created by `build_deployment_manifest()`.
#' Validation is file-based so it can run in local development, CI, and release
#' evidence workflows.
#'
#' @param path Character scalar. Manifest path or project root containing
#'   `deploy/shinyappkit-deployment.yml`.
#'
#' @return A list with class `shinyappkit_deployment_validation`.
#' @export
#'
#' @examples
#' \dontrun{
#' validate_deployment_manifest(".")
#' }
validate_deployment_manifest <- function(path = getwd()) {
  manifest_file <- .sak_manifest_path(path)
  manifest <- tryCatch(
    yaml::read_yaml(manifest_file),
    error = function(e) NULL
  )

  checks <- list()
  if (is.null(manifest)) {
    checks <- list(.sak_deploy_check(
      "manifest_readable",
      "Manifest",
      FALSE,
      manifest_file,
      "Create a readable deployment manifest with build_deployment_manifest()."
    ))
  } else {
    checks <- .sak_deploy_checks(manifest, manifest_file)
  }

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  out <- structure(
    list(
      file = manifest_file,
      passed = all(results$passed),
      results = results,
      manifest = manifest
    ),
    class = "shinyappkit_deployment_validation"
  )

  out
}

#' @export
print.shinyappkit_deployment_validation <- function(x, ...) {
  cat("ShinyAppKit Deployment Manifest Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")

  failed <- x$results[!x$results$passed, , drop = FALSE]
  if (nrow(failed) > 0) {
    cat("\nNext actions:\n")
    for (i in seq_len(nrow(failed))) {
      cat(" - ", failed$check[[i]], ": ", failed$remediation[[i]], "\n", sep = "")
    }
  }

  invisible(x)
}

.sak_deploy_manifest <- function(root, app_name, version, image, environments, port, health_path, required_secrets) {
  environments <- unique(as.character(environments))
  environments <- environments[nzchar(environments)]
  if (length(environments) == 0) environments <- c("quality", "production")

  list(
    schema_version = "shinyappkit.deployment.v1",
    metadata = list(
      app_name = app_name,
      version = version,
      generated_at = .sak_deploy_timestamp(),
      source = basename(root)
    ),
    image = list(
      name = image,
      tag = version,
      pull_policy = "if_not_present"
    ),
    runtime = list(
      app_env_variable = "APP_ENV",
      port = as.integer(port),
      healthcheck = list(
        path = health_path,
        expected_status = 200,
        timeout_seconds = 10
      ),
      audit_log_env = "SHINYAPPKIT_AUDIT_LOG"
    ),
    environments = lapply(environments, function(env) .sak_deploy_environment(env, app_name, image, version)),
    secrets = list(
      provider = "environment",
      required = as.list(unique(as.character(required_secrets))),
      policy = "names_only_no_values"
    ),
    quality_evidence = list(
      readiness = "validate_enterprise_readiness('.')",
      gates = "run_enterprise_quality_gates('.')",
      operations = "shinyappkit_ops_snapshot('.')",
      release = "build_release_evidence('.')"
    ),
    rollback = list(
      strategy = "redeploy_previous_image",
      required_artifacts = list("previous image tag", "release evidence", "deployment manifest"),
      decision_owner = "app owner"
    )
  )
}

.sak_deploy_environment <- function(env, app_name, image, version) {
  env_key <- tolower(gsub("[^A-Za-z0-9]+", "-", env))
  list(
    name = env_key,
    app_env = if (identical(env_key, "production")) "production" else env_key,
    url_path = paste0("/apps/", app_name),
    image = paste0(image, ":", version),
    replicas = if (identical(env_key, "production")) 2L else 1L,
    promotion_gate = if (identical(env_key, "production")) "quality evidence approved" else "quality gates passed"
  )
}

.sak_deploy_checks <- function(manifest, manifest_file) {
  environments <- manifest$environments
  if (is.null(environments)) environments <- list()

  list(
    .sak_deploy_check("schema", "Manifest", identical(manifest$schema_version, "shinyappkit.deployment.v1"), manifest_file, "Use build_deployment_manifest() to write schema_version shinyappkit.deployment.v1."),
    .sak_deploy_check("metadata", "Manifest", .sak_has_chr(manifest$metadata$app_name) && .sak_has_chr(manifest$metadata$version), "metadata.app_name/version", "Set metadata app_name and version."),
    .sak_deploy_check("image", "Deployment", .sak_has_chr(manifest$image$name) && .sak_has_chr(manifest$image$tag), "image.name/tag", "Set a deployable container image name and tag."),
    .sak_deploy_check("runtime_port", "Runtime", .sak_valid_port(manifest$runtime$port), paste0("port ", manifest$runtime$port), "Set runtime.port to a valid TCP port."),
    .sak_deploy_check("healthcheck", "Runtime", .sak_has_chr(manifest$runtime$healthcheck$path) && !is.null(manifest$runtime$healthcheck$expected_status), "healthcheck", "Set runtime.healthcheck path and expected status."),
    .sak_deploy_check("environments", "Promotion", length(environments) >= 2 && all(vapply(environments, .sak_valid_environment, logical(1))), paste(length(environments), "environment(s)"), "Define at least quality and production environments with app_env, image, and url_path."),
    .sak_deploy_check("secret_policy", "Security", identical(manifest$secrets$provider, "environment") && identical(manifest$secrets$policy, "names_only_no_values") && !.sak_manifest_contains_secret_values(manifest$secrets), "secrets names only", "Declare secret names only; never commit secret values."),
    .sak_deploy_check("quality_evidence", "Governance", .sak_has_chr(manifest$quality_evidence$readiness) && .sak_has_chr(manifest$quality_evidence$gates) && .sak_has_chr(manifest$quality_evidence$operations), "readiness/gates/operations", "Link readiness, quality gates, and operations evidence commands."),
    .sak_deploy_check("rollback", "Operations", .sak_has_chr(manifest$rollback$strategy) && length(manifest$rollback$required_artifacts) > 0, manifest$rollback$strategy, "Define rollback strategy and required artifacts.")
  )
}

.sak_deploy_check <- function(id, area, passed, evidence, remediation) {
  data.frame(
    id = id,
    area = area,
    check = id,
    passed = isTRUE(passed),
    evidence = if (length(evidence) == 0 || is.null(evidence) || is.na(evidence[[1]])) "" else as.character(evidence[[1]]),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_manifest_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (file.exists(path) && !dir.exists(path)) return(path)
  file.path(path, "deploy", "shinyappkit-deployment.yml")
}

.sak_deploy_app_name <- function(root, app_name) {
  if (!is.null(app_name) && length(app_name) == 1L && nzchar(app_name)) return(unname(as.character(app_name)))
  pkg <- .sak_desc_field(root, "Package")
  if (nzchar(pkg)) return(unname(as.character(pkg)))
  basename(root)
}

.sak_deploy_version <- function(root, version) {
  if (!is.null(version) && length(version) == 1L && nzchar(version)) return(as.character(version))
  desc_version <- .sak_desc_field(root, "Version")
  if (nzchar(desc_version)) return(unname(as.character(desc_version)))
  "0.0.0"
}

.sak_deploy_image <- function(app_name, image) {
  if (!is.null(image) && length(image) == 1L && nzchar(image)) return(unname(as.character(image)))
  paste0("docker.local/", tolower(gsub("[^A-Za-z0-9]+", "-", app_name)))
}

.sak_deploy_timestamp <- function() {
  paste0(format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3"), "Z")
}

.sak_valid_port <- function(port) {
  port <- suppressWarnings(as.integer(port))
  length(port) == 1 && !is.na(port) && port > 0 && port <= 65535
}

.sak_has_chr <- function(value) {
  !is.null(value) && length(value) == 1L && !is.na(value) && nzchar(as.character(value))
}

.sak_valid_environment <- function(env) {
  .sak_has_chr(env$name) &&
    .sak_has_chr(env$app_env) &&
    .sak_has_chr(env$url_path) &&
    .sak_has_chr(env$image)
}

.sak_manifest_contains_secret_values <- function(secrets) {
  txt <- paste(capture.output(utils::str(secrets, max.level = 4)), collapse = "\n")
  grepl("(password|passwd|secret|token|api_key)\\s*[:=]\\s*['\"]?[A-Za-z0-9_./+@-]{6,}", txt, ignore.case = TRUE, perl = TRUE)
}
