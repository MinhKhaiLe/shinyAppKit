# Enterprise stack scaffolding for ShinyAppKit projects.

#' Scaffold the ShinyAppKit Enterprise Stack
#'
#' @description
#' Adds production-oriented project files: CI quality gates, testthat bootstrap,
#' environment config, observability helpers, a bslib theme entrypoint, and an
#' architecture decision record. The function is idempotent by default and does
#' not overwrite files unless `overwrite = TRUE`.
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated files. Defaults
#'   to the DESCRIPTION Package field or `basename(path)`.
#' @param overwrite Logical. Overwrite existing generated files.
#' @param ci Character scalar. One of `"github"` or `"none"`.
#' @param tests Logical. Generate testthat bootstrap and readiness test.
#' @param e2e Logical. Generate a browser smoke-test hook using shinytest2 when
#'   available.
#' @param config Logical. Generate config/shinyappkit.yml.
#' @param observability Logical. Generate R/observability.R.
#' @param theme Logical. Generate R/theme.R.
#' @param design_tokens Logical. Generate ux/shinyappkit-design-tokens.yml.
#' @param experience_contract Logical. Generate
#'   ux/shinyappkit-experience.yml.
#' @param visual_review Logical. Generate ux/shinyappkit-visual-review.yml.
#' @param i18n Logical. Generate config/i18n.csv.
#' @param feature_flags Logical. Generate config/feature-flags.yml.
#' @param operations_slo Logical. Generate ops/shinyappkit-slo.yml.
#' @param performance_budget Logical. Generate
#'   ops/shinyappkit-performance.yml.
#' @param dependency_inventory Logical. Generate
#'   compliance/shinyappkit-dependencies.yml.
#' @param data_governance Logical. Generate
#'   governance/shinyappkit-data-governance.yml.
#' @param security_controls Logical. Generate
#'   security/shinyappkit-security.yml.
#' @param license_strategy Logical. Generate
#'   governance/shinyappkit-license-strategy.yml.
#' @param workflow_contract Logical. Generate
#'   governance/shinyappkit-workflows.yml.
#' @param deployment Logical. Generate a generic Dockerfile.
#' @param deployment_manifest Logical. Generate a deployment promotion manifest.
#' @param frontend Logical. Generate a JavaScript/Sass frontend pipeline.
#'
#' @return Invisibly returns a data frame with file paths and actions.
#' @export
#'
#' @examples
#' \dontrun{
#' use_enterprise_stack(".")
#' }
use_enterprise_stack <- function(
    path = getwd(),
    app_name = NULL,
    overwrite = FALSE,
    ci = c("github", "none"),
    tests = TRUE,
    e2e = TRUE,
    config = TRUE,
    observability = TRUE,
    theme = TRUE,
    design_tokens = TRUE,
    experience_contract = TRUE,
    visual_review = TRUE,
    i18n = TRUE,
    feature_flags = TRUE,
    operations_slo = TRUE,
    performance_budget = TRUE,
    dependency_inventory = TRUE,
    data_governance = TRUE,
    security_controls = TRUE,
    license_strategy = TRUE,
    workflow_contract = TRUE,
    deployment = TRUE,
    deployment_manifest = TRUE,
    frontend = TRUE
) {
  ci <- match.arg(ci)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)

  actions <- list()
  data <- list(
    APP_NAME = app_name,
    APP_NAME_LOWER = tolower(gsub("[^A-Za-z0-9]+", "-", app_name)),
    FRAMEWORK_PACKAGE = "shinyAppKit"
  )

  if (identical(ci, "github")) {
    actions <- c(actions, list(.sak_write_template(
      "github-actions-shinyappkit-quality.yml",
      file.path(root, ".github", "workflows", "shinyappkit-quality.yml"),
      data = data,
      overwrite = overwrite
    )))
  }

  if (isTRUE(tests)) {
    actions <- c(actions, list(.sak_write_template(
      "testthat-runner.R",
      file.path(root, "tests", "testthat.R"),
      data = data,
      overwrite = overwrite
    )))
    actions <- c(actions, list(.sak_write_template(
      "test-enterprise-readiness.R",
      file.path(root, "tests", "testthat", "test-enterprise-readiness.R"),
      data = data,
      overwrite = overwrite
    )))

    if (isTRUE(e2e)) {
      actions <- c(actions, list(.sak_write_template(
        "test-e2e-smoke.R",
        file.path(root, "tests", "testthat", "test-e2e-smoke.R"),
        data = data,
        overwrite = overwrite
      )))
    }
  }

  if (isTRUE(config)) {
    actions <- c(actions, list(.sak_write_template(
      "enterprise_config.yml",
      file.path(root, "config", "shinyappkit.yml"),
      data = data,
      overwrite = overwrite
    )))
  }

  if (isTRUE(observability)) {
    actions <- c(actions, list(.sak_write_template(
      "observability.R",
      file.path(root, "R", "observability.R"),
      data = data,
      overwrite = overwrite
    )))
  }

  if (isTRUE(theme)) {
    actions <- c(actions, list(.sak_write_template(
      "theme.R",
      file.path(root, "R", "theme.R"),
      data = data,
      overwrite = overwrite
    )))
  }

  if (isTRUE(design_tokens)) {
    actions <- c(actions, list(use_design_tokens(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(experience_contract)) {
    actions <- c(actions, list(use_experience_contract(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(visual_review)) {
    actions <- c(actions, list(use_visual_review(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(i18n)) {
    actions <- c(actions, list(use_i18n_catalog(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(feature_flags)) {
    actions <- c(actions, list(use_feature_flags(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(operations_slo)) {
    actions <- c(actions, list(use_operations_slo(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(performance_budget)) {
    actions <- c(actions, list(use_performance_budget(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(dependency_inventory)) {
    actions <- c(actions, list(use_dependency_inventory(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(data_governance)) {
    actions <- c(actions, list(use_data_governance(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(security_controls)) {
    actions <- c(actions, list(use_security_controls(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(license_strategy)) {
    actions <- c(actions, list(use_license_strategy(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(workflow_contract)) {
    actions <- c(actions, list(use_workflow_contract(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(deployment)) {
    actions <- c(actions, list(.sak_write_template(
      "shinyappkit-dockerfile",
      file.path(root, "Dockerfile"),
      data = data,
      overwrite = overwrite
    )))
  }

  if (isTRUE(deployment_manifest)) {
    actions <- c(actions, list(.sak_write_deployment_manifest(
      root = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  if (isTRUE(frontend)) {
    actions <- c(actions, list(use_frontend_pipeline(
      path = root,
      app_name = app_name,
      overwrite = overwrite
    )))
  }

  actions <- c(actions, list(.sak_write_template(
    "adr-0001-shinyappkit-enterprise-standard.md",
    file.path(root, "docs", "adr", "0001-shinyappkit-enterprise-standard.md"),
    data = data,
    overwrite = overwrite
  )))

  out <- do.call(rbind, actions)
  rownames(out) <- NULL
  message("ShinyAppKit enterprise stack scaffolded for: ", app_name)

  invisible(out)
}

.sak_app_name <- function(root, app_name = NULL) {
  if (is.character(app_name) && length(app_name) == 1L && nzchar(app_name)) return(app_name)
  pkg <- .sak_desc_field(root, "Package")
  if (nzchar(pkg)) return(pkg)
  basename(root)
}

.sak_template_path <- function(template) {
  source_path <- .sak_source_template_path(template)
  if (nzchar(source_path)) return(source_path)

  pkg_path <- system.file("templates", template, package = "shinyAppKit")
  if (nzchar(pkg_path) && file.exists(pkg_path)) return(pkg_path)

  candidates <- c(
    file.path(getwd(), "inst", "templates", template),
    file.path(dirname(getwd()), "inst", "templates", template),
    .sak_find_up(getwd(), file.path("inst", "templates", template))
  )

  for (candidate in candidates) {
    if (is.character(candidate) && length(candidate) == 1L && nzchar(candidate) && file.exists(candidate)) {
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }
  }

  stop("Template not found: ", template, call. = FALSE)
}

.sak_source_template_path <- function(template) {
  current <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

  repeat {
    desc_file <- file.path(current, "DESCRIPTION")
    candidate <- file.path(current, "inst", "templates", template)
    if (file.exists(desc_file) && file.exists(candidate)) {
      lines <- tryCatch(readLines(desc_file, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
      is_framework_root <- any(grepl("^Package:\\s*shinyAppKit\\s*$", lines))
      if (is_framework_root) return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }

    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }

  ""
}

.sak_find_up <- function(start, relative_path) {
  current <- normalizePath(start, winslash = "/", mustWork = TRUE)

  repeat {
    candidate <- file.path(current, relative_path)
    if (file.exists(candidate)) return(candidate)

    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }

  ""
}

.sak_write_template <- function(template, target, data, overwrite = FALSE) {
  target <- normalizePath(target, winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE))
  }

  lines <- readLines(.sak_template_path(template), warn = FALSE, encoding = "UTF-8")
  for (key in names(data)) {
    lines <- gsub(paste0("\\{\\{", key, "\\}\\}"), data[[key]], lines, fixed = FALSE)
  }
  writeLines(lines, target, useBytes = TRUE)

  data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE)
}

.sak_write_deployment_manifest <- function(root, app_name, overwrite = FALSE) {
  target <- normalizePath(file.path(root, "deploy", "shinyappkit-deployment.yml"), winslash = "/", mustWork = FALSE)
  if (file.exists(target) && !isTRUE(overwrite)) {
    return(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE))
  }

  manifest <- build_deployment_manifest(
    path = root,
    output = target,
    app_name = app_name,
    overwrite = TRUE
  )

  data.frame(path = manifest$file, action = if (file.exists(manifest$file)) "written" else "missing", stringsAsFactors = FALSE)
}
