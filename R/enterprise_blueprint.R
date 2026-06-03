# Enterprise blueprint and readiness tooling for ShinyAppKit.

#' ShinyAppKit Enterprise Blueprint
#'
#' @description
#' Returns the capability model ShinyAppKit uses to scaffold and validate
#' production-grade Shiny applications. The blueprint is intentionally aligned
#' with the strengths of golem and Rhino, then adds ShinyAppKit-specific
#' enterprise evidence: module contracts, release evidence, operational
#' readiness, and UX consistency.
#'
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#'
#' @return A list with class `shinyappkit_blueprint`.
#' @export
#'
#' @examples
#' enterprise_blueprint()
enterprise_blueprint <- function(profile = c("enterprise", "regulated", "starter")) {
  profile <- match.arg(profile)

  capabilities <- list(
    structure = list(
      area = "Architecture",
      label = "Clear app/package structure",
      benchmark = c("golem", "Rhino"),
      standard = c("DESCRIPTION", "R/modules", "box::use", "config", "renv.lock")
    ),
    modules = list(
      area = "Architecture",
      label = "Contract-driven Shiny modules",
      benchmark = c("Rhino", "Shiny modules"),
      standard = c("module UI/server split", "return contracts", "module-local assets", "generated tests")
    ),
    routing = list(
      area = "Architecture",
      label = "Route-driven screen registry",
      benchmark = c("Rhino", "Enterprise Shiny practice"),
      standard = c("route registry", "deep links", "active screen state", "permission metadata")
    ),
    quality = list(
      area = "Quality",
      label = "Automated quality gates",
      benchmark = c("golem", "Rhino"),
      standard = c("testthat", "roxygen2", "R CMD check", "linting", "readiness score")
    ),
    ci = list(
      area = "Automation",
      label = "CI-ready from day one",
      benchmark = c("golem", "Rhino"),
      standard = c("GitHub Actions", "Jenkins-compatible templates", "artifact evidence")
    ),
    deployment = list(
      area = "Deployment",
      label = "Container and environment promotion",
      benchmark = c("golem", "golemverse"),
      standard = c("Dockerfile", "deployment manifest", "quality.yml", "productive.yml", "APP_ENV")
    ),
    observability = list(
      area = "Operations",
      label = "Logging and runtime telemetry hooks",
      benchmark = c("Rhino"),
      standard = c("logger", "session context", "request id", "structured events", "operations snapshot")
    ),
    operations_slo = list(
      area = "Operations",
      label = "SLOs and incident runbooks",
      benchmark = c("Enterprise Shiny practice", "Rhino operations guidance"),
      standard = c("availability target", "latency target", "error-rate target", "support owner", "incident triage", "rollback runbook")
    ),
    performance_budget = list(
      area = "Operations",
      label = "Performance budgets and capacity policy",
      benchmark = c("Enterprise Shiny practice", "Load testing"),
      standard = c("p95 latency", "startup budget", "session capacity", "memory budget", "load-test evidence", "regression policy")
    ),
    runtime_governance = list(
      area = "Governance",
      label = "Runtime policy and audit trail",
      benchmark = c("Enterprise Shiny practice"),
      standard = c("role policy", "permission checks", "authorization audit", "JSONL event trail")
    ),
    feature_flags = list(
      area = "Governance",
      label = "Controlled feature rollout",
      benchmark = c("Enterprise Shiny practice"),
      standard = c("YAML flags", "environment gates", "role gates", "rollout percentage", "CI validation")
    ),
    dependency_inventory = list(
      area = "Governance",
      label = "Dependency inventory and supply-chain evidence",
      benchmark = c("renv", "Enterprise package governance"),
      standard = c("DESCRIPTION dependencies", "installed versions", "license metadata", "lockfile evidence", "CI validation")
    ),
    data_governance = list(
      area = "Governance",
      label = "Data classification and privacy governance register",
      benchmark = c("Enterprise data governance", "Privacy review"),
      standard = c("data source ownership", "classification", "role access", "retention", "export review", "privacy owner")
    ),
    security_controls = list(
      area = "Governance",
      label = "Security controls and access-control baseline",
      benchmark = c("Enterprise security practice", "Regulated Shiny delivery"),
      standard = c("identity provider", "MFA", "role catalog", "deny-by-default access", "session hardening", "secret rotation", "audit retention", "security review owner")
    ),
    workflow_contract = list(
      area = "Governance",
      label = "Governed workflow contract",
      benchmark = c("Enterprise workflow governance", "Regulated Shiny delivery"),
      standard = c("actors", "routes", "command actions", "permissions", "data sources", "audit events", "workflow SLOs", "approvals", "rollback")
    ),
    security = list(
      area = "Governance",
      label = "Secret hygiene and regulated defaults",
      benchmark = c("Enterprise Shiny practice"),
      standard = c("no committed secrets", "environment-specific config", "least-privilege defaults")
    ),
    ux = list(
      area = "UX",
      label = "Accessible enterprise app shell",
      benchmark = c("bslib", "Bootstrap 5"),
      standard = c("accessible focus", "responsive density", "screen shell", "status badges", "metric grid")
    ),
    action_registry = list(
      area = "UX",
      label = "Action registry and command palette",
      benchmark = c("Enterprise product UX", "Workflow tooling"),
      standard = c("searchable commands", "route actions", "Shiny input actions", "permission metadata", "keyboard metadata")
    ),
    design_tokens = list(
      area = "UX",
      label = "Design-token governance",
      benchmark = c("Enterprise design systems", "WCAG"),
      standard = c("semantic color tokens", "contrast ratios", "typography rules", "radius limits", "component sizing", "interaction states")
    ),
    experience_contract = list(
      area = "UX",
      label = "Experience contract for workflows and accessibility",
      benchmark = c("Enterprise UX practice", "WCAG"),
      standard = c("primary users", "critical workflows", "empty/loading/error/success states", "keyboard navigation", "usability signals")
    ),
    visual_review = list(
      area = "UX",
      label = "Visual review and regression evidence",
      benchmark = c("Enterprise UX practice", "Visual regression testing"),
      standard = c("desktop/tablet/mobile screenshots", "layout assertions", "focus visibility", "no overlap", "visual diff threshold", "release-blocking review")
    ),
    internationalization = list(
      area = "UX",
      label = "Translation-ready product interface",
      benchmark = c("Enterprise Shiny practice"),
      standard = c("CSV catalog", "locale fallback", "label interpolation", "business-reviewable copy")
    ),
    documentation = list(
      area = "Enablement",
      label = "Self-documenting delivery",
      benchmark = c("golem", "pkgdown"),
      standard = c("README", "pkgdown", "ADR", "module docs", "decision log")
    )
  )

  differentiators <- c(
    "single-command enterprise stack scaffolding",
    "readiness scoring that turns production quality into visible evidence",
    "structured quality gates that collapse local and CI checks into one result",
    "runtime policy and audit hooks for governed production actions",
    "feature flags that make staged rollout a framework-level workflow",
    "dependency inventory artifacts that make supply-chain review testable",
    "data governance registers that make classification, retention, export, and privacy review testable",
    "security controls that make identity, RBAC, sessions, secrets, audit, and review ownership CI-gated",
    "workflow contracts that connect routes, commands, permissions, data, audit, SLOs, approvals, and rollback into reviewable business flows",
    "SLO and incident runbook artifacts that make production support explicit",
    "performance budgets that make responsiveness and capacity release-blocking evidence",
    "operations health snapshots and panels for support-ready Shiny apps",
    "route registry and deep-link navigation that make screens governable artifacts",
    "deployment manifests that make promotion and rollback assumptions testable",
    "translation catalogs that keep enterprise copy reviewable outside R source",
    "design tokens that make UI quality versioned and CI-gated",
    "action registries and command palettes that make enterprise workflows discoverable without custom navigation work",
    "experience contracts that make UX quality reviewable and CI-gated",
    "visual review contracts that make responsive UI quality screenshot-driven and release-blocking",
    "module contracts as first-class framework artifacts",
    "UX shell primitives that make Shiny apps feel coherent before custom UI work starts",
    "internal enterprise deployment templates without losing open Shiny idioms"
  )

  maturity <- switch(
    profile,
    starter = c(
      "Scaffold project structure",
      "Create modules with contracts",
      "Run local tests"
    ),
    enterprise = c(
      "Scaffold project structure",
      "Create modules with contracts",
      "Run local tests and CI gates",
      "Ship with config, Docker, logging, and documentation evidence"
    ),
    regulated = c(
      "Scaffold project structure",
      "Create modules with contracts",
      "Run local tests and CI gates",
      "Ship with config, Docker, logging, and documentation evidence",
      "Keep ADRs, release evidence, and secret hygiene checks mandatory"
    )
  )

  structure(
    list(
      name = "ShinyAppKit Enterprise Blueprint",
      profile = profile,
      capabilities = capabilities,
      differentiators = differentiators,
      maturity = maturity
    ),
    class = "shinyappkit_blueprint"
  )
}

#' @export
print.shinyappkit_blueprint <- function(x, ...) {
  cat(x$name, "\n", sep = "")
  cat("Profile: ", x$profile, "\n\n", sep = "")

  cat("Capabilities:\n")
  for (capability in x$capabilities) {
    cat(
      " - ", capability$area, ": ", capability$label,
      " [", paste(capability$benchmark, collapse = ", "), "]\n",
      sep = ""
    )
  }

  cat("\nDifferentiators:\n")
  for (item in x$differentiators) cat(" - ", item, "\n", sep = "")

  invisible(x)
}
