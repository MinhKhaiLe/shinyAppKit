# Enterprise framework benchmark for ShinyAppKit.

#' Benchmark ShinyAppKit Against golem and Rhino
#'
#' @description
#' Returns a weighted benchmark matrix comparing ShinyAppKit with golem and
#' Rhino across enterprise Shiny framework capabilities. The benchmark is a
#' product-management artifact: it makes strengths, parity areas, and remaining
#' gaps explicit instead of relying on a vague "enterprise-ready" claim.
#'
#' Scores use a 0-3 scale:
#' \describe{
#'   \item{0}{Not a visible framework capability.}
#'   \item{1}{Partial support or possible through custom work.}
#'   \item{2}{Supported, but not a primary differentiator.}
#'   \item{3}{First-class capability in the framework workflow.}
#' }
#'
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`. The profile adjusts weights, not the underlying capability
#'   evidence.
#'
#' @return A list with class `shinyappkit_framework_benchmark`.
#' @export
#'
#' @examples
#' benchmark_enterprise_frameworks()
benchmark_enterprise_frameworks <- function(profile = c("enterprise", "regulated", "starter")) {
  profile <- match.arg(profile)
  matrix <- .sak_benchmark_matrix(profile)

  score <- .sak_benchmark_scores(matrix)
  gaps <- .sak_benchmark_gaps(matrix)

  structure(
    list(
      profile = profile,
      matrix = matrix,
      score = score,
      gaps = gaps,
      sources = .sak_benchmark_sources()
    ),
    class = "shinyappkit_framework_benchmark"
  )
}

#' @export
print.shinyappkit_framework_benchmark <- function(x, ...) {
  cat("ShinyAppKit Enterprise Framework Benchmark\n")
  cat("Profile: ", x$profile, "\n\n", sep = "")

  cat("Weighted score:\n")
  score <- x$score[order(x$score$score, decreasing = TRUE), , drop = FALSE]
  for (i in seq_len(nrow(score))) {
    cat(" - ", score$framework[[i]], ": ", score$score[[i]], "%\n", sep = "")
  }

  if (nrow(x$gaps) > 0) {
    cat("\nOpen ShinyAppKit gaps against the current benchmark:\n")
    for (i in seq_len(nrow(x$gaps))) {
      cat(" - ", x$gaps$capability[[i]], ": ", x$gaps$next_action[[i]], "\n", sep = "")
    }
  } else {
    cat("\nNo benchmark gaps detected for this profile.\n")
  }

  invisible(x)
}

.sak_benchmark_matrix <- function(profile) {
  weights <- .sak_benchmark_weights(profile)

  rows <- list(
    .sak_benchmark_row(
      "project_scaffold",
      "Bootstrap",
      "One-command app/project creation",
      weights[["project_scaffold"]],
      golem = 3,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "create_golem() and RStudio template",
      rhino_note = "rhino::init() app bootstrap",
      shinyappkit_note = "create_shinyappkit_app() with enterprise stack"
    ),
    .sak_benchmark_row(
      "package_structure",
      "Architecture",
      "Production app as package or package-like product",
      weights[["package_structure"]],
      golem = 3,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "package-first Shiny application model",
      rhino_note = "application framework with package-like engineering conventions",
      shinyappkit_note = "DESCRIPTION-first app plus package tooling"
    ),
    .sak_benchmark_row(
      "box_modules",
      "Architecture",
      "Box/Shiny module architecture",
      weights[["box_modules"]],
      golem = 1,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "Shiny modules; box is not the central convention",
      rhino_note = "Box modules are a core architecture convention",
      shinyappkit_note = "box::use scaffolding and module contracts"
    ),
    .sak_benchmark_row(
      "module_contracts",
      "Architecture",
      "Explicit module interface contracts",
      weights[["module_contracts"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "module tests available, contracts are project-defined",
      rhino_note = "strong module structure; explicit return contracts are project-defined",
      shinyappkit_note = "Contract.marker and generated contract tests"
    ),
    .sak_benchmark_row(
      "routing",
      "Architecture",
      "Route registry and deep-link navigation",
      weights[["routing"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "navbar and routing patterns are project-defined",
      rhino_note = "application structure supports routing, but route metadata is project-defined",
      shinyappkit_note = "shinyappkit_router(), route registry, hash navigation, and permission metadata"
    ),
    .sak_benchmark_row(
      "renv",
      "Reproducibility",
      "Dependency lockfile workflow",
      weights[["renv"]],
      golem = 2,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "renv deployment helpers",
      rhino_note = "renv configuration is a documented core area",
      shinyappkit_note = "readiness gate and generator support"
    ),
    .sak_benchmark_row(
      "ci",
      "Automation",
      "CI quality gates",
      weights[["ci"]],
      golem = 2,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "CI helpers and dev scripts",
      rhino_note = "GitHub Actions automation out of the box",
      shinyappkit_note = "generated GitHub Actions readiness/test/lint/check gates"
    ),
    .sak_benchmark_row(
      "unit_tests",
      "Quality",
      "Unit and module tests",
      weights[["unit_tests"]],
      golem = 2,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "recommended tests and module test helpers",
      rhino_note = "testthat workflow through rhino::test_r()",
      shinyappkit_note = "testthat bootstrap plus contract-oriented test generation"
    ),
    .sak_benchmark_row(
      "e2e",
      "Quality",
      "Browser/E2E tests",
      weights[["e2e"]],
      golem = 1,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "possible with external shinytest2 setup",
      rhino_note = "Cypress E2E workflow and shinytest2 guidance",
      shinyappkit_note = "generated shinytest2 smoke hook plus readiness gate"
    ),
    .sak_benchmark_row(
      "linting",
      "Quality",
      "Static analysis and linting",
      weights[["linting"]],
      golem = 1,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "style guidance and package checks",
      rhino_note = "R, Sass, and JavaScript lint commands",
      shinyappkit_note = ".lintr, CI lint gate, readiness gate"
    ),
    .sak_benchmark_row(
      "deployment",
      "Deployment",
      "Deployment artifacts and Docker path",
      weights[["deployment"]],
      golem = 3,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "deployment script and Docker helpers",
      rhino_note = "deployment guidance and app run parameters",
      shinyappkit_note = "Dockerfile, quality/productive templates, deployment manifest, healthcheck and rollback evidence"
    ),
    .sak_benchmark_row(
      "configuration",
      "Operations",
      "Environment configuration",
      weights[["configuration"]],
      golem = 3,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "golem configuration workflow",
      rhino_note = "rhino.yml and config management guidance",
      shinyappkit_note = "config helpers, generated config, readiness gate"
    ),
    .sak_benchmark_row(
      "observability",
      "Operations",
      "Logging, monitoring, and runtime evidence",
      weights[["observability"]],
      golem = 1,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "project-defined logging",
      rhino_note = "logging and monitoring are named quality capabilities",
      shinyappkit_note = "logger dependency, JSONL audit events, runtime policy hooks, operations snapshot/panel, observability template, readiness gate"
    ),
    .sak_benchmark_row(
      "operations_slo",
      "Operations",
      "Service-level objectives and incident runbooks",
      weights[["operations_slo"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "operational runbooks are project-defined",
      rhino_note = "monitoring guidance exists; SLO/runbook artifacts are project-defined",
      shinyappkit_note = "use_operations_slo(), validate_operations_slo(), objectives, support ownership, incident triage, and rollback runbooks"
    ),
    .sak_benchmark_row(
      "performance_budget",
      "Operations",
      "Performance budgets and capacity policy",
      weights[["performance_budget"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "performance and load testing are project-defined",
      rhino_note = "quality automation exists; performance budget artifacts are project-defined",
      shinyappkit_note = "use_performance_budget(), validate_performance_budget(), latency, startup, memory, concurrency, load-test evidence, and regression policy"
    ),
    .sak_benchmark_row(
      "feature_flags",
      "Governance",
      "Feature flags and controlled rollout metadata",
      weights[["feature_flags"]],
      golem = 1,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "rollout controls are app-defined",
      rhino_note = "rollout controls can be built from config, but are app-defined",
      shinyappkit_note = "use_feature_flags(), validate_feature_flags(), environment/role gates, and deterministic rollout percentage"
    ),
    .sak_benchmark_row(
      "dependency_inventory",
      "Governance",
      "Dependency inventory and supply-chain evidence",
      weights[["dependency_inventory"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "dependency metadata is available through package tooling but no first-class app inventory",
      rhino_note = "renv and dependency hygiene are documented; inventory artifacts are project-defined",
      shinyappkit_note = "build_dependency_inventory(), validate_dependency_inventory(), CI gate, release evidence, installed version and license metadata"
    ),
    .sak_benchmark_row(
      "data_governance",
      "Governance",
      "Data classification, retention, export, and privacy register",
      weights[["data_governance"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "data governance is project-defined",
      rhino_note = "architecture and config can support governance, but register artifacts are project-defined",
      shinyappkit_note = "use_data_governance(), validate_data_governance(), data classifications, owners, access roles, retention, export review, privacy review, and CI gate"
    ),
    .sak_benchmark_row(
      "security_controls",
      "Governance",
      "Security controls, identity, RBAC, sessions, secrets, and audit baseline",
      weights[["security_controls"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "secret and access-control governance are project-defined",
      rhino_note = "configuration and architecture can support security controls, but baseline artifacts are project-defined",
      shinyappkit_note = "use_security_controls(), validate_security_controls(), identity provider, role catalog, session hardening, secret handling, audit requirements, and review ownership"
    ),
    .sak_benchmark_row(
      "workflow_contract",
      "Governance",
      "Governed workflow contracts across routes, actions, permissions, data, audit, and rollback",
      weights[["workflow_contract"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "workflow governance is project-defined",
      rhino_note = "application architecture can support workflows, but workflow contracts are project-defined",
      shinyappkit_note = "use_workflow_contract(), validate_workflow_contract(), actors, route/action links, permissions, data sources, audit events, workflow SLOs, approvals, and rollback policy"
    ),
    .sak_benchmark_row(
      "js_sass",
      "Frontend",
      "JavaScript/Sass build pipeline",
      weights[["js_sass"]],
      golem = 2,
      rhino = 3,
      shinyappkit = 3,
      golem_note = "JS/CSS/Sass helpers",
      rhino_note = "Node.js tooling with Sass and ES6 support",
      shinyappkit_note = "use_frontend_pipeline() generates esbuild, Sass, ESLint, Prettier, source and dist assets"
    ),
    .sak_benchmark_row(
      "ux_system",
      "UX",
      "Opinionated enterprise UX foundation",
      weights[["ux_system"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "UI structure is app-defined",
      rhino_note = "UI quality guidance and bslib/shiny.fluent guides",
      shinyappkit_note = "shinyappkit_theme(), screen shell, action bars, status badges, metric grid, density and accessibility defaults"
    ),
    .sak_benchmark_row(
      "action_registry",
      "UX",
      "Action registry and searchable command palette",
      weights[["action_registry"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "app commands and palettes are project-defined",
      rhino_note = "frontend architecture can support command surfaces, but registry and palette are project-defined",
      shinyappkit_note = "shinyappkit_action(), shinyappkit_actions(), shinyappkit_command_palette(), route/input actions, permissions, search, and Shiny event hooks"
    ),
    .sak_benchmark_row(
      "design_tokens",
      "UX",
      "Machine-readable design tokens and UI governance",
      weights[["design_tokens"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "theme and UI styling are project-defined",
      rhino_note = "Sass and UI guidance exist; token governance artifacts are project-defined",
      shinyappkit_note = "use_design_tokens(), validate_design_tokens(), WCAG contrast, component sizing, radius, typography, and interaction-state tokens"
    ),
    .sak_benchmark_row(
      "experience_contract",
      "UX",
      "Machine-readable UX workflow and accessibility contract",
      weights[["experience_contract"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "UX workflow contracts are project-defined",
      rhino_note = "UI quality guidance exists; machine-readable UX review artifacts are project-defined",
      shinyappkit_note = "use_experience_contract(), validate_experience_contract(), critical workflows, states, accessibility, and usability signals"
    ),
    .sak_benchmark_row(
      "visual_review",
      "UX",
      "Visual review and screenshot regression evidence",
      weights[["visual_review"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "visual review and screenshot evidence are project-defined",
      rhino_note = "E2E tooling can support screenshots, but visual review contracts are project-defined",
      shinyappkit_note = "use_visual_review(), build_visual_review_artifacts(), use_visual_capture_pipeline(), validate_visual_review_artifacts(), validate_visual_capture_pipeline(), responsive viewports, browser screenshots, screenshot assertions, accessibility-visible behavior, and visual regression policy"
    ),
    .sak_benchmark_row(
      "internationalization",
      "UX",
      "Translation catalog and locale-aware labels",
      weights[["internationalization"]],
      golem = 1,
      rhino = 2,
      shinyappkit = 3,
      golem_note = "possible through app-defined translation tooling",
      rhino_note = "can be integrated through app architecture, but not a primary generated artifact",
      shinyappkit_note = "use_i18n_catalog(), shinyappkit_i18n_catalog(), and translate/fallback helpers"
    ),
    .sak_benchmark_row(
      "readiness_scoring",
      "Governance",
      "Machine-readable production readiness scoring",
      weights[["readiness_scoring"]],
      golem = 0,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "package checks but no single readiness score",
      rhino_note = "diagnostics exist; production readiness score is project-defined",
      shinyappkit_note = "validate_enterprise_readiness()"
    ),
    .sak_benchmark_row(
      "release_evidence",
      "Governance",
      "ADR and release evidence trail",
      weights[["release_evidence"]],
      golem = 1,
      rhino = 1,
      shinyappkit = 3,
      golem_note = "project documentation conventions",
      rhino_note = "project documentation conventions",
      shinyappkit_note = "build_release_evidence() generates ADR, readiness, benchmark, Git, and quality-gate evidence"
    )
  )

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.sak_benchmark_weights <- function(profile) {
  base <- c(
    project_scaffold = 8,
    package_structure = 7,
    box_modules = 8,
    module_contracts = 8,
    routing = 6,
    renv = 8,
    ci = 8,
    unit_tests = 8,
    e2e = 7,
    linting = 6,
    deployment = 8,
    configuration = 7,
    observability = 7,
    operations_slo = 5,
    performance_budget = 6,
    feature_flags = 5,
    dependency_inventory = 5,
    data_governance = 6,
    security_controls = 7,
    workflow_contract = 7,
    js_sass = 5,
    ux_system = 7,
    action_registry = 6,
    design_tokens = 6,
    experience_contract = 6,
    visual_review = 6,
    internationalization = 5,
    readiness_scoring = 9,
    release_evidence = 7
  )

  if (identical(profile, "regulated")) {
    base[c("module_contracts", "renv", "unit_tests", "e2e", "feature_flags", "dependency_inventory", "data_governance", "security_controls", "workflow_contract", "experience_contract", "visual_review", "readiness_scoring", "release_evidence")] <-
      base[c("module_contracts", "renv", "unit_tests", "e2e", "feature_flags", "dependency_inventory", "data_governance", "security_controls", "workflow_contract", "experience_contract", "visual_review", "readiness_scoring", "release_evidence")] + 3
  }

  if (identical(profile, "starter")) {
    base[c("project_scaffold", "box_modules", "ux_system", "action_registry", "design_tokens", "experience_contract", "visual_review")] <- base[c("project_scaffold", "box_modules", "ux_system", "action_registry", "design_tokens", "experience_contract", "visual_review")] + 2
    base[c("e2e", "release_evidence", "observability", "operations_slo", "performance_budget")] <- pmax(base[c("e2e", "release_evidence", "observability", "operations_slo", "performance_budget")] - 3, 1)
  }

  base
}

.sak_benchmark_row <- function(
    id,
    area,
    capability,
    weight,
    golem,
    rhino,
    shinyappkit,
    golem_note,
    rhino_note,
    shinyappkit_note
) {
  data.frame(
    id = id,
    area = area,
    capability = capability,
    weight = weight,
    golem = golem,
    rhino = rhino,
    shinyappkit = shinyappkit,
    golem_note = golem_note,
    rhino_note = rhino_note,
    shinyappkit_note = shinyappkit_note,
    stringsAsFactors = FALSE
  )
}

.sak_benchmark_scores <- function(matrix) {
  frameworks <- c("golem", "rhino", "shinyappkit")
  scores <- vapply(frameworks, function(framework) {
    round(sum(matrix[[framework]] * matrix$weight) / (3 * sum(matrix$weight)) * 100)
  }, numeric(1))

  data.frame(
    framework = names(scores),
    score = as.integer(scores),
    stringsAsFactors = FALSE
  )
}

.sak_benchmark_gaps <- function(matrix) {
  benchmark_best <- pmax(matrix$golem, matrix$rhino)
  gaps <- matrix[matrix$shinyappkit < benchmark_best, , drop = FALSE]
  if (nrow(gaps) == 0) {
    return(data.frame(
      id = character(0),
      capability = character(0),
      shinyappkit = numeric(0),
      benchmark_best = numeric(0),
      next_action = character(0),
      stringsAsFactors = FALSE
    ))
  }

  data.frame(
    id = gaps$id,
    capability = gaps$capability,
    shinyappkit = gaps$shinyappkit,
    benchmark_best = benchmark_best[matrix$shinyappkit < benchmark_best],
    next_action = vapply(gaps$id, .sak_benchmark_next_action, character(1)),
    stringsAsFactors = FALSE
  )
}

.sak_benchmark_next_action <- function(id) {
  actions <- c(
    js_sass = "Add a first-class JavaScript/Sass build, lint, and bundle pipeline.",
    routing = "Add routing helpers and readiness checks.",
    internationalization = "Add translation catalog scaffolding and checks.",
    feature_flags = "Add feature-flag rollout controls and validation.",
    operations_slo = "Add SLO and runbook scaffolding with validation.",
    performance_budget = "Add performance budget and capacity validation.",
    dependency_inventory = "Add dependency inventory and supply-chain validation.",
    data_governance = "Add a data governance register with classification, retention, export, and privacy validation.",
    security_controls = "Add security controls for identity, RBAC, sessions, secrets, audit, and review ownership.",
    workflow_contract = "Add workflow contracts that connect routes, actions, permissions, data, audit, SLOs, approvals, and rollback.",
    action_registry = "Add a searchable action registry and command palette for governed workflows.",
    design_tokens = "Add design tokens with contrast, radius, typography, component sizing, and state validation.",
    experience_contract = "Add machine-readable UX workflow, state, accessibility, and usability validation.",
    visual_review = "Add visual review contracts with screenshot scenarios and regression policy."
  )

  if (id %in% names(actions)) actions[[id]] else "Close this capability gap with a generated workflow and test."
}

.sak_benchmark_sources <- function() {
  data.frame(
    framework = c("Rhino", "golem", "golem", "shinytest2"),
    url = c(
      "https://appsilon.github.io/rhino/",
      "https://thinkr-open.github.io/golem/",
      "https://thinkr-open.r-universe.dev/golem",
      "https://rstudio.github.io/shinytest2/articles/shinytest2.html"
    ),
    evidence = c(
      "Rhino documents clear code, quality, automation, Box modules, renv, CI, config, Sass/JS, E2E, logging and monitoring.",
      "golem documents production-grade Shiny apps from creation to deployment.",
      "golem exports deployment, Docker, renv, JS/CSS and recommended-test helpers.",
      "shinytest2 documents automated browser testing integrated with testthat."
    ),
    stringsAsFactors = FALSE
  )
}
