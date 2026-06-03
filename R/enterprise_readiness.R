# Enterprise readiness validation for ShinyAppKit projects.

#' Validate Enterprise Readiness
#'
#' @description
#' Scores a Shiny project against the ShinyAppKit enterprise blueprint. The
#' validator is intentionally file-system based so it can be used in CI before
#' an app is deployed.
#'
#' @param path Character scalar. Project root.
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#' @param quiet Logical. If `FALSE`, prints a compact report.
#'
#' @return A list with class `shinyappkit_readiness`.
#' @export
#'
#' @examples
#' \dontrun{
#' validate_enterprise_readiness(".")
#' }
validate_enterprise_readiness <- function(
    path = getwd(),
    profile = c("enterprise", "regulated", "starter"),
    quiet = FALSE
) {
  profile <- match.arg(profile)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  blueprint <- enterprise_blueprint(profile = profile)

  checks <- list(
    .sak_check_description(root),
    .sak_check_dependency_policy(root),
    .sak_check_dependency_inventory(root),
    .sak_check_data_governance(root),
    .sak_check_security_controls(root),
    .sak_check_license_strategy(root),
    .sak_check_workflow_contract(root),
    .sak_check_renv(root),
    .sak_check_modularity(root),
    .sak_check_routing(root),
    .sak_check_module_contracts(root),
    .sak_check_config(root),
    .sak_check_tests(root),
    .sak_check_e2e(root),
    .sak_check_ci(root),
    .sak_check_deployment(root),
    .sak_check_deployment_manifest(root),
    .sak_check_observability(root),
    .sak_check_feature_flags(root),
    .sak_check_operations_slo(root),
    .sak_check_performance_budget(root),
    .sak_check_runtime_governance(root),
    .sak_check_linting(root),
    .sak_check_frontend_pipeline(root),
    .sak_check_documentation(root),
    .sak_check_security(root),
    .sak_check_i18n(root),
    .sak_check_action_registry(root),
    .sak_check_design_tokens(root),
    .sak_check_experience_contract(root),
    .sak_check_visual_review(root),
    .sak_check_ux(root)
  )

  results <- do.call(rbind, lapply(checks, as.data.frame, stringsAsFactors = FALSE))
  results$passed <- as.logical(results$passed)
  results$weight <- as.numeric(results$weight)

  total_weight <- sum(results$weight)
  score <- if (total_weight == 0) 0 else round(sum(results$weight[results$passed]) / total_weight * 100)

  level <- if (score >= 90) {
    "state_of_the_art_ready"
  } else if (score >= 75) {
    "enterprise_ready"
  } else if (score >= 55) {
    "foundation_ready"
  } else {
    "needs_hardening"
  }

  out <- structure(
    list(
      path = root,
      profile = profile,
      score = score,
      level = level,
      results = results,
      blueprint = blueprint
    ),
    class = "shinyappkit_readiness"
  )

  if (!isTRUE(quiet)) print(out)
  invisible(out)
}

#' @export
print.shinyappkit_readiness <- function(x, ...) {
  cat("ShinyAppKit Enterprise Readiness\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Profile: ", x$profile, "\n", sep = "")
  cat("Score: ", x$score, "% (", x$level, ")\n\n", sep = "")

  failed <- x$results[!x$results$passed, , drop = FALSE]
  passed <- x$results[x$results$passed, , drop = FALSE]

  cat("Passed checks: ", nrow(passed), "/", nrow(x$results), "\n", sep = "")
  if (nrow(failed) > 0) {
    cat("\nNext hardening actions:\n")
    for (i in seq_len(nrow(failed))) {
      cat(" - ", failed$area[[i]], ": ", failed$remediation[[i]], "\n", sep = "")
    }
  }

  invisible(x)
}

.sak_check <- function(id, area, label, passed, weight, evidence, remediation) {
  data.frame(
    id = id,
    area = area,
    label = label,
    passed = isTRUE(passed),
    weight = weight,
    evidence = if (length(evidence) == 0 || !nzchar(evidence[[1]])) "" else evidence[[1]],
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_rel <- function(root, path) {
  normalizePath(file.path(root, path), winslash = "/", mustWork = FALSE)
}

.sak_list_files <- function(root, pattern = NULL, dirs = c("R", "app", "tests", "config", ".github", ".")) {
  files <- character(0)
  for (dir in dirs) {
    full <- file.path(root, dir)
    if (!dir.exists(full)) next
    found <- list.files(
      full,
      recursive = !identical(dir, "."),
      full.names = TRUE,
      all.files = TRUE,
      no.. = TRUE
    )
    files <- c(files, found[file.exists(found) & !dir.exists(found)])
  }
  files <- unique(normalizePath(files, winslash = "/", mustWork = FALSE))
  keep <- grepl("\\.(R|r|Rmd|rmd|md|ya?ml|toml|json|env|txt)$", files, ignore.case = TRUE) |
    basename(files) %in% c("DESCRIPTION", "NAMESPACE", "Dockerfile", "Jenkinsfile", ".lintr", ".gitlab-ci.yml")
  files <- files[keep]
  if (!is.null(pattern)) files <- files[grepl(pattern, basename(files), ignore.case = TRUE)]
  files
}

.sak_any_pattern <- function(root, pattern, dirs = c("R", "app", "tests", "config", ".github", ".")) {
  files <- .sak_list_files(root, dirs = dirs)
  if (length(files) == 0) return(FALSE)

  for (file in files) {
    txt <- tryCatch(readLines(file, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
    if (length(txt) && any(grepl(pattern, txt, ignore.case = TRUE, perl = TRUE))) return(TRUE)
  }

  FALSE
}

.sak_desc_field <- function(root, field) {
  file <- file.path(root, "DESCRIPTION")
  if (!file.exists(file) || !requireNamespace("desc", quietly = TRUE)) return("")
  d <- desc::description$new(file = file)
  val <- tryCatch(d$get(field), error = function(e) "")
  if (is.na(val)) "" else val
}

.sak_desc_packages <- function(root, fields = c("Imports", "Depends", "Suggests")) {
  file <- file.path(root, "DESCRIPTION")
  if (!file.exists(file) || !requireNamespace("desc", quietly = TRUE)) return(character(0))
  d <- desc::description$new(file = file)
  out <- character(0)
  for (field in fields) {
    vals <- tryCatch(d$get_deps(), error = function(e) NULL)
    if (is.null(vals)) next
    out <- c(out, vals$package[vals$type == field])
  }
  unique(out)
}

.sak_check_description <- function(root) {
  file <- file.path(root, "DESCRIPTION")
  has_file <- file.exists(file)
  required <- c("Package", "Title", "Version", "Description")
  fields <- vapply(required, function(field) nzchar(.sak_desc_field(root, field)), logical(1))
  .sak_check(
    "description",
    "Architecture",
    "DESCRIPTION has production metadata",
    has_file && all(fields),
    8,
    if (has_file) "DESCRIPTION" else "",
    "Create a complete DESCRIPTION with Package, Title, Version, and Description."
  )
}

.sak_check_dependency_policy <- function(root) {
  pkgs <- .sak_desc_packages(root, fields = c("Imports", "Depends"))
  required <- c("shiny", "box", "bslib")
  missing <- setdiff(required, pkgs)
  .sak_check(
    "dependency_policy",
    "Architecture",
    "Shiny, box, and bslib are explicit dependencies",
    length(missing) == 0,
    7,
    paste(intersect(required, pkgs), collapse = ", "),
    paste("Add explicit dependencies:", paste(missing, collapse = ", "))
  )
}

.sak_check_dependency_inventory <- function(root) {
  inventory <- file.path(root, "compliance", "shinyappkit-dependencies.yml")
  has_inventory <- file.exists(inventory)
  has_api <- .sak_any_pattern(
    root,
    "build_dependency_inventory|validate_dependency_inventory|use_dependency_inventory|shinyappkit-dependencies\\.yml",
    dirs = c("R", "app", "compliance", "inst", ".")
  )
  valid <- FALSE
  if (has_inventory && exists("validate_dependency_inventory", mode = "function")) {
    validation <- tryCatch(validate_dependency_inventory(inventory), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "dependency_inventory",
    "Governance",
    "Dependency inventory captures supply-chain metadata",
    valid || (!has_inventory && has_api),
    5,
    if (valid) "compliance/shinyappkit-dependencies.yml" else if (has_api) "dependency inventory API" else "",
    "Generate compliance/shinyappkit-dependencies.yml with build_dependency_inventory() and validate it in CI."
  )
}

.sak_check_data_governance <- function(root) {
  register <- file.path(root, "governance", "shinyappkit-data-governance.yml")
  has_register <- file.exists(register)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_data_governance|validate_data_governance|use_data_governance|shinyappkit-data-governance\\.yml",
    dirs = c("R", "app", "governance", "inst", ".")
  )
  valid <- FALSE
  if (has_register && exists("validate_data_governance", mode = "function")) {
    validation <- tryCatch(validate_data_governance(register), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "data_governance",
    "Governance",
    "Data governance register captures classification, access, retention, export, and privacy controls",
    valid || (!has_register && has_api),
    6,
    if (valid) "governance/shinyappkit-data-governance.yml" else if (has_api) "data governance API" else "",
    "Generate governance/shinyappkit-data-governance.yml with use_data_governance() and validate it in CI."
  )
}

.sak_check_security_controls <- function(root) {
  controls <- file.path(root, "security", "shinyappkit-security.yml")
  has_controls <- file.exists(controls)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_security_controls|validate_security_controls|use_security_controls|shinyappkit-security\\.yml",
    dirs = c("R", "app", "security", "inst", ".")
  )
  valid <- FALSE
  if (has_controls && exists("validate_security_controls", mode = "function")) {
    validation <- tryCatch(validate_security_controls(controls), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "security_controls",
    "Governance",
    "Security controls capture identity, roles, access, session, secrets, audit, and review ownership",
    valid || (!has_controls && has_api),
    7,
    if (valid) "security/shinyappkit-security.yml" else if (has_api) "security controls API" else "",
    "Generate security/shinyappkit-security.yml with use_security_controls() and validate it in CI."
  )
}

.sak_check_license_strategy <- function(root) {
  strategy <- file.path(root, "governance", "shinyappkit-license-strategy.yml")
  has_strategy <- file.exists(strategy)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_license_strategy|validate_license_strategy|use_license_strategy|shinyappkit-license-strategy\\.yml",
    dirs = c("R", "app", "governance", "inst", ".")
  )
  valid <- FALSE
  if (has_strategy && exists("validate_license_strategy", mode = "function")) {
    validation <- tryCatch(validate_license_strategy(strategy), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "license_strategy",
    "Governance",
    "License strategy captures distribution audience, obligations, and R CMD check NOTE policy",
    valid || (!has_strategy && has_api),
    5,
    if (valid) "governance/shinyappkit-license-strategy.yml" else if (has_api) "license strategy API" else "",
    "Generate governance/shinyappkit-license-strategy.yml with use_license_strategy() and validate it in CI."
  )
}

.sak_check_workflow_contract <- function(root) {
  contract <- file.path(root, "governance", "shinyappkit-workflows.yml")
  has_contract <- file.exists(contract)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_workflow_contract|shinyappkit_workflows|validate_workflow_contract|use_workflow_contract|shinyappkit-workflows\\.yml",
    dirs = c("R", "app", "governance", "inst", ".")
  )
  valid <- FALSE
  if (has_contract && exists("validate_workflow_contract", mode = "function")) {
    validation <- tryCatch(validate_workflow_contract(contract), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "workflow_contract",
    "Governance",
    "Workflow contract connects routes, actions, permissions, actors, data, audit, SLOs, approvals, and rollback",
    valid || (!has_contract && has_api),
    7,
    if (valid) "governance/shinyappkit-workflows.yml" else if (has_api) "workflow contract API" else "",
    "Generate governance/shinyappkit-workflows.yml with use_workflow_contract() and validate it in CI."
  )
}

.sak_check_renv <- function(root) {
  .sak_check(
    "renv",
    "Reproducibility",
    "renv lockfile exists",
    file.exists(file.path(root, "renv.lock")),
    8,
    "renv.lock",
    "Initialize and snapshot renv so production builds are reproducible."
  )
}

.sak_check_modularity <- function(root) {
  has_modules <- dir.exists(file.path(root, "R", "modules")) || file.exists(file.path(root, "app", "main.R"))
  has_box <- .sak_any_pattern(root, "box::use\\s*\\(", dirs = c("R", "app"))
  .sak_check(
    "modularity",
    "Architecture",
    "Project uses modular code organization",
    has_box || has_modules,
    10,
    if (has_modules) "R/modules or app/main.R" else if (has_box) "box::use" else "",
    "Use box modules and R/modules or app/main.R to keep app code scalable."
  )
}

.sak_check_routing <- function(root) {
  has_routes <- .sak_any_pattern(
    root,
    "shinyappkit_router\\s*\\(|shinyappkit_route\\s*\\(|data-sak-route",
    dirs = c("R", "app", "inst", ".")
  )

  .sak_check(
    "routing",
    "Architecture",
    "Route registry and deep-link navigation exist",
    has_routes,
    6,
    if (has_routes) "router registry" else "",
    "Use shinyappkit_router() and shinyappkit_route() to define screens, deep links, and permission metadata."
  )
}

.sak_check_module_contracts <- function(root) {
  has_contracts <- .sak_any_pattern(root, "Contract\\.marker|return_contract|module contract", dirs = c("R", "app"))
  .sak_check(
    "module_contracts",
    "Architecture",
    "Modules expose explicit contracts",
    has_contracts,
    8,
    if (has_contracts) "module contract markers" else "",
    "Generate modules with add_shiny_mod() or document return contracts explicitly."
  )
}

.sak_check_config <- function(root) {
  config_files <- c(
    file.path(root, "config.yml"),
    list.files(file.path(root, "config"), pattern = "\\.ya?ml$", full.names = TRUE),
    file.path(root, "inst", "templates", "enterprise_config.yml")
  )
  .sak_check(
    "config",
    "Configuration",
    "Environment-specific configuration exists",
    any(file.exists(config_files)),
    7,
    paste(basename(config_files[file.exists(config_files)]), collapse = ", "),
    "Add config/shinyappkit.yml or config.yml with default, quality, and production sections."
  )
}

.sak_check_tests <- function(root) {
  test_files <- list.files(file.path(root, "tests", "testthat"), pattern = "^test.*\\.R$", full.names = TRUE)
  has_runner <- file.exists(file.path(root, "tests", "testthat.R"))
  .sak_check(
    "tests",
    "Quality",
    "testthat runner and tests exist",
    has_runner && length(test_files) > 0,
    10,
    paste(length(test_files), "test files"),
    "Add tests/testthat.R and at least one tests/testthat/test-*.R file."
  )
}

.sak_check_e2e <- function(root) {
  has_e2e <- .sak_any_pattern(root, "shinytest2|AppDriver|cypress|playwright", dirs = c("tests", ".github", "."))
  .sak_check(
    "e2e",
    "Quality",
    "E2E or browser-test hook exists",
    has_e2e,
    6,
    if (has_e2e) "E2E hook" else "",
    "Add shinytest2, Cypress, or Playwright smoke tests for critical user flows."
  )
}

.sak_check_ci <- function(root) {
  workflow_dir <- file.path(root, ".github", "workflows")
  has_ci <- length(list.files(workflow_dir, pattern = "\\.ya?ml$", full.names = TRUE)) > 0 ||
    file.exists(file.path(root, "Jenkinsfile")) ||
    file.exists(file.path(root, ".gitlab-ci.yml"))
  .sak_check(
    "ci",
    "Automation",
    "Continuous integration is configured",
    has_ci,
    9,
    if (has_ci) "CI configuration" else "",
    "Generate a CI workflow with use_enterprise_stack(ci = 'github') or add Jenkins/GitLab gates."
  )
}

.sak_check_deployment <- function(root) {
  deploy_files <- c(
    file.path(root, c("Dockerfile", "quality.yml", "productive.yml", "docker-compose.yml")),
    file.path(root, "inst", "templates", c("Dockerfile_template", "quality_template.yml", "productive_template.yml", "Jenkinsfile_template"))
  )
  has_deploy <- any(file.exists(deploy_files))
  .sak_check(
    "deployment",
    "Deployment",
    "Deployment artifacts exist",
    has_deploy,
    8,
    if (has_deploy) "Docker/compose artifacts" else "",
    "Add Dockerfile plus quality/productive deployment descriptors."
  )
}

.sak_check_deployment_manifest <- function(root) {
  manifest <- file.path(root, "deploy", "shinyappkit-deployment.yml")
  has_manifest <- file.exists(manifest)
  has_framework_api <- .sak_any_pattern(root, "build_deployment_manifest|validate_deployment_manifest", dirs = c("R", "inst"))
  valid <- FALSE
  if (has_manifest && exists("validate_deployment_manifest", mode = "function")) {
    validation <- tryCatch(validate_deployment_manifest(manifest), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  passed <- valid || (!has_manifest && has_framework_api)
  .sak_check(
    "deployment_manifest",
    "Deployment",
    "Deployment manifest captures promotion assumptions",
    passed,
    7,
    if (valid) "deploy/shinyappkit-deployment.yml" else if (has_framework_api) "deployment manifest API" else "",
    "Run build_deployment_manifest() and commit deploy/shinyappkit-deployment.yml."
  )
}

.sak_check_observability <- function(root) {
  pkgs <- .sak_desc_packages(root, fields = c("Imports", "Depends", "Suggests"))
  has_logger_dep <- "logger" %in% pkgs
  has_logging <- has_logger_dep || .sak_any_pattern(root, "logger::|log_info|log_warn|log_error|shiny\\.telemetry|shinyappkit_audit_event", dirs = c("R", "app"))
  .sak_check(
    "observability",
    "Operations",
    "Structured logging or telemetry hooks exist",
    has_logging,
    7,
    if (has_logging) "logger/telemetry" else "",
    "Add logger-based session and event logging hooks."
  )
}

.sak_check_feature_flags <- function(root) {
  config <- file.path(root, "config", "feature-flags.yml")
  has_config <- file.exists(config)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_feature_flags|shinyappkit_feature_enabled|use_feature_flags|validate_feature_flags|feature-flags\\.yml",
    dirs = c("R", "app", "config", "inst", ".")
  )
  valid <- FALSE
  if (has_config && exists("validate_feature_flags", mode = "function")) {
    validation <- tryCatch(validate_feature_flags(config), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "feature_flags",
    "Governance",
    "Feature flags and rollout controls exist",
    valid || (!has_config && has_api),
    5,
    if (valid) "config/feature-flags.yml" else if (has_api) "feature flag API" else "",
    "Add config/feature-flags.yml with use_feature_flags() and gate risky screens through shinyappkit_feature_enabled()."
  )
}

.sak_check_operations_slo <- function(root) {
  slo_file <- file.path(root, "ops", "shinyappkit-slo.yml")
  has_slo <- file.exists(slo_file)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_slo|validate_operations_slo|use_operations_slo|shinyappkit-slo\\.yml",
    dirs = c("R", "app", "ops", "inst", ".")
  )
  valid <- FALSE
  if (has_slo && exists("validate_operations_slo", mode = "function")) {
    validation <- tryCatch(validate_operations_slo(slo_file), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "operations_slo",
    "Operations",
    "SLO and incident runbooks exist",
    valid || (!has_slo && has_api),
    5,
    if (valid) "ops/shinyappkit-slo.yml" else if (has_api) "SLO API" else "",
    "Add ops/shinyappkit-slo.yml with use_operations_slo() and validate incident triage plus rollback runbooks."
  )
}

.sak_check_performance_budget <- function(root) {
  budget <- file.path(root, "ops", "shinyappkit-performance.yml")
  has_budget <- file.exists(budget)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_performance_budget|validate_performance_budget|use_performance_budget|shinyappkit-performance\\.yml",
    dirs = c("R", "app", "ops", "inst", ".")
  )
  valid <- FALSE
  if (has_budget && exists("validate_performance_budget", mode = "function")) {
    validation <- tryCatch(validate_performance_budget(budget), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "performance_budget",
    "Operations",
    "Performance budgets capture latency, capacity, load-test, and regression policy",
    valid || (!has_budget && has_api),
    6,
    if (valid) "ops/shinyappkit-performance.yml" else if (has_api) "performance budget API" else "",
    "Generate ops/shinyappkit-performance.yml with use_performance_budget() and validate it in CI."
  )
}

.sak_check_runtime_governance <- function(root) {
  has_governance <- .sak_any_pattern(
    root,
    "shinyappkit_policy|shinyappkit_can|shinyappkit_assert_can|shinyappkit_audit_event|authorization_denied|audit\\.jsonl",
    dirs = c("R", "app", "config", "inst")
  )

  .sak_check(
    "runtime_governance",
    "Governance",
    "Runtime policy and audit hooks exist",
    has_governance,
    7,
    if (has_governance) "policy/audit hooks" else "",
    "Add runtime policy checks and JSONL audit events for production actions."
  )
}

.sak_check_linting <- function(root) {
  has_lintr <- file.exists(file.path(root, ".lintr")) ||
    .sak_any_pattern(root, "lintr::|r-lib/actions/setup-r-dependencies|rcmdcheck|npm run lint|eslint", dirs = c(".github", "."))
  .sak_check(
    "linting",
    "Quality",
    "Lint or static analysis gate exists",
    has_lintr,
    5,
    if (has_lintr) "lint gate" else "",
    "Add .lintr or a CI lint step for static analysis."
  )
}

.sak_check_frontend_pipeline <- function(root) {
  package_json <- file.path(root, "package.json")
  has_package_pipeline <- FALSE
  if (file.exists(package_json)) {
    txt <- tryCatch(readLines(package_json, warn = FALSE), error = function(e) character(0))
    has_package_pipeline <- length(txt) > 0 &&
      any(grepl("\"build:js\"|esbuild", txt)) &&
      any(grepl("\"build:css\"|sass", txt)) &&
      any(grepl("\"lint\"|eslint", txt))
  }

  has_sources <- file.exists(file.path(root, "www", "src", "js", "main.js")) &&
    file.exists(file.path(root, "www", "src", "scss", "main.scss")) &&
    file.exists(file.path(root, "www", "dist", "app.js")) &&
    file.exists(file.path(root, "www", "dist", "app.css"))

  has_framework_templates <- all(file.exists(file.path(
    root,
    "inst",
    "templates",
    c(
      "shinyappkit-package.json",
      "shinyappkit-main.js",
      "shinyappkit-main.scss",
      "shinyappkit-dist-app.js",
      "shinyappkit-dist-app.css"
    )
  )))

  passed <- (has_package_pipeline && has_sources) || has_framework_templates

  .sak_check(
    "frontend_pipeline",
    "Frontend",
    "JavaScript/Sass build pipeline exists",
    passed,
    6,
    if (passed) "Node/esbuild/Sass pipeline" else "",
    "Add use_frontend_pipeline() to generate JS/Sass build, lint, and dist assets."
  )
}

.sak_check_documentation <- function(root) {
  has_docs <- file.exists(file.path(root, "README.md")) ||
    file.exists(file.path(root, "README.Rmd")) ||
    dir.exists(file.path(root, "vignettes")) ||
    dir.exists(file.path(root, "docs"))
  .sak_check(
    "documentation",
    "Enablement",
    "Developer and user documentation exists",
    has_docs,
    6,
    if (has_docs) "README/vignettes/docs" else "",
    "Add README, pkgdown, vignettes, and ADRs for delivery context."
  )
}

.sak_check_security <- function(root) {
  secret_files <- c(
    list.files(file.path(root, "config"), pattern = "\\.ya?ml$|\\.env$", full.names = TRUE),
    file.path(root, ".Renviron"),
    file.path(root, ".env")
  )
  secret_files <- secret_files[file.exists(secret_files)]
  has_secret <- FALSE
  if (length(secret_files) > 0) {
    patterns <- "(password|passwd|secret|token|api_key)\\s*[:=]\\s*['\"]?[A-Za-z0-9_./+@-]{6,}"
    for (file in secret_files) {
      txt <- tryCatch(readLines(file, warn = FALSE), error = function(e) character(0))
      if (length(txt) && any(grepl(patterns, txt, ignore.case = TRUE, perl = TRUE))) {
        has_secret <- TRUE
        break
      }
    }
  }
  .sak_check(
    "security",
    "Governance",
    "No obvious committed secrets in config files",
    !has_secret,
    7,
    if (!has_secret) "no obvious config secrets" else "possible secret found",
    "Move secrets to environment variables, keyring, vault, or deployment secrets."
  )
}

.sak_check_i18n <- function(root) {
  catalog_files <- c(
    file.path(root, "config", "i18n.csv"),
    file.path(root, "inst", "i18n", "translations.csv")
  )
  has_catalog <- any(file.exists(catalog_files))
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_i18n_catalog|shinyappkit_i18n_translate|use_i18n_catalog|shiny\\.i18n",
    dirs = c("R", "app", "config", "inst", ".")
  )

  .sak_check(
    "internationalization",
    "UX",
    "Translation catalog and i18n hooks exist",
    has_catalog || has_api,
    5,
    if (has_catalog) "config/i18n.csv" else if (has_api) "i18n API usage" else "",
    "Add config/i18n.csv with use_i18n_catalog() and translate labels through shinyappkit_i18n_translate()."
  )
}

.sak_check_action_registry <- function(root) {
  has_actions <- .sak_any_pattern(
    root,
    "shinyappkit_action\\s*\\(|shinyappkit_actions\\s*\\(|shinyappkit_command_palette\\s*\\(|data-sak-command-palette",
    dirs = c("R", "app", "inst", ".")
  )

  .sak_check(
    "action_registry",
    "UX",
    "Action registry and command palette make governed workflows discoverable",
    has_actions,
    6,
    if (has_actions) "action registry or command palette" else "",
    "Use shinyappkit_action(), shinyappkit_actions(), and shinyappkit_command_palette() for discoverable governed workflows."
  )
}

.sak_check_design_tokens <- function(root) {
  tokens <- file.path(root, "ux", "shinyappkit-design-tokens.yml")
  has_tokens <- file.exists(tokens)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_design_tokens|validate_design_tokens|use_design_tokens|shinyappkit-design-tokens\\.yml",
    dirs = c("R", "app", "ux", "inst", ".")
  )
  valid <- FALSE
  if (has_tokens && exists("validate_design_tokens", mode = "function")) {
    validation <- tryCatch(validate_design_tokens(tokens), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "design_tokens",
    "UX",
    "Design tokens capture color, typography, spacing, radius, states, and accessibility constraints",
    valid || (!has_tokens && has_api),
    5,
    if (valid) "ux/shinyappkit-design-tokens.yml" else if (has_api) "design token API" else "",
    "Generate ux/shinyappkit-design-tokens.yml with use_design_tokens() and validate it in CI."
  )
}

.sak_check_experience_contract <- function(root) {
  contract <- file.path(root, "ux", "shinyappkit-experience.yml")
  has_contract <- file.exists(contract)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_experience_contract|validate_experience_contract|use_experience_contract|shinyappkit-experience\\.yml",
    dirs = c("R", "app", "ux", "inst", ".")
  )
  valid <- FALSE
  if (has_contract && exists("validate_experience_contract", mode = "function")) {
    validation <- tryCatch(validate_experience_contract(contract), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "experience_contract",
    "UX",
    "Experience contract captures users, workflows, accessibility, and states",
    valid || (!has_contract && has_api),
    5,
    if (valid) "ux/shinyappkit-experience.yml" else if (has_api) "experience contract API" else "",
    "Generate ux/shinyappkit-experience.yml with use_experience_contract() and validate it in CI."
  )
}

.sak_check_visual_review <- function(root) {
  review <- file.path(root, "ux", "shinyappkit-visual-review.yml")
  has_review <- file.exists(review)
  has_api <- .sak_any_pattern(
    root,
    "shinyappkit_visual_review|validate_visual_review|use_visual_review|shinyappkit-visual-review\\.yml",
    dirs = c("R", "app", "ux", "inst", ".")
  )
  valid <- FALSE
  if (has_review && exists("validate_visual_review", mode = "function")) {
    validation <- tryCatch(validate_visual_review(review), error = function(e) NULL)
    valid <- !is.null(validation) && isTRUE(validation$passed)
  }

  .sak_check(
    "visual_review",
    "UX",
    "Visual review contract captures responsive screenshots, layout assertions, accessibility-visible behavior, and regression policy",
    valid || (!has_review && has_api),
    6,
    if (valid) "ux/shinyappkit-visual-review.yml" else if (has_api) "visual review API" else "",
    "Generate ux/shinyappkit-visual-review.yml with use_visual_review() and validate it in CI."
  )
}

.sak_check_ux <- function(root) {
  has_theme <- .sak_any_pattern(root, "shinyappkit_theme|bs_theme|aria-|role\\s*=", dirs = c("R", "app", "inst"))
  .sak_check(
    "ux",
    "UX",
    "Accessible bslib-based UX foundation exists",
    has_theme,
    6,
    if (has_theme) "theme/accessibility markers" else "",
    "Use shinyappkit_theme() and accessible controls as the default UI foundation."
  )
}
