# Release evidence artifacts for ShinyAppKit projects.

#' Build Release Evidence
#'
#' @description
#' Creates a machine-readable YAML file and a Markdown release report for a
#' ShinyAppKit project. The report combines package metadata, Git state,
#' enterprise readiness, the golem/Rhino benchmark, recommended quality gates,
#' and optional session information into a repeatable release artifact.
#'
#' @param path Character scalar. Project root.
#' @param output_dir Character scalar. Directory for generated evidence files.
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#' @param include_session Logical. Include `sessionInfo()` output.
#' @param overwrite Logical. Overwrite existing evidence files.
#'
#' @return A list with class `shinyappkit_release_evidence`.
#' @export
#'
#' @examples
#' \dontrun{
#' build_release_evidence(".")
#' }
build_release_evidence <- function(
    path = getwd(),
    output_dir = file.path(path, "release"),
    profile = c("enterprise", "regulated", "starter"),
    include_session = TRUE,
    overwrite = TRUE
) {
  profile <- match.arg(profile)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  yaml_file <- file.path(output_dir, "shinyappkit-release-evidence.yml")
  markdown_file <- file.path(output_dir, "shinyappkit-release-evidence.md")
  if (!isTRUE(overwrite)) {
    existing <- c(yaml_file, markdown_file)[file.exists(c(yaml_file, markdown_file))]
    if (length(existing) > 0) {
      stop("Release evidence already exists: ", paste(existing, collapse = ", "), call. = FALSE)
    }
  }

  readiness <- validate_enterprise_readiness(root, profile = profile, quiet = TRUE)
  benchmark <- benchmark_enterprise_frameworks(profile = profile)
  performance_budget <- .sak_release_performance_budget(root)
  dependency_inventory <- .sak_release_dependency_inventory(root)
  data_governance <- .sak_release_data_governance(root)
  security_controls <- .sak_release_security_controls(root)
  license_strategy <- .sak_release_license_strategy(root)
  workflow_contract <- .sak_release_workflow_contract(root)
  design_tokens <- .sak_release_design_tokens(root)
  experience_contract <- .sak_release_experience_contract(root)
  visual_review <- .sak_release_visual_review(root)

  evidence <- list(
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    generator = list(
      framework = "ShinyAppKit",
      package = "shinyAppKit",
      function_call = "build_release_evidence()"
    ),
    project = .sak_release_project_metadata(root),
    git = .sak_release_git_state(root),
    readiness = list(
      profile = readiness$profile,
      score = readiness$score,
      level = readiness$level,
      checks = .sak_records(readiness$results)
    ),
    benchmark = list(
      profile = benchmark$profile,
      score = .sak_records(benchmark$score),
      gaps = .sak_records(benchmark$gaps),
      matrix = .sak_records(benchmark$matrix),
      sources = .sak_records(benchmark$sources)
    ),
    performance_budget = performance_budget,
    dependency_inventory = dependency_inventory,
    data_governance = data_governance,
    security_controls = security_controls,
    license_strategy = license_strategy,
    workflow_contract = workflow_contract,
    design_tokens = design_tokens,
    experience_contract = experience_contract,
    visual_review = visual_review,
    quality_gates = .sak_release_quality_gates(root),
    session = if (isTRUE(include_session)) utils::capture.output(utils::sessionInfo()) else character(0)
  )

  yaml::write_yaml(evidence, yaml_file)
  writeLines(.sak_release_markdown(evidence), markdown_file, useBytes = TRUE)

  out <- structure(
    list(
      path = root,
      yaml = normalizePath(yaml_file, winslash = "/", mustWork = TRUE),
      markdown = normalizePath(markdown_file, winslash = "/", mustWork = TRUE),
      evidence = evidence
    ),
    class = "shinyappkit_release_evidence"
  )

  print(out)
  invisible(out)
}

#' @export
print.shinyappkit_release_evidence <- function(x, ...) {
  cat("ShinyAppKit Release Evidence\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("YAML: ", x$yaml, "\n", sep = "")
  cat("Markdown: ", x$markdown, "\n", sep = "")
  cat("Readiness: ", x$evidence$readiness$score, "% (", x$evidence$readiness$level, ")\n", sep = "")
  invisible(x)
}

.sak_release_project_metadata <- function(root) {
  desc_file <- file.path(root, "DESCRIPTION")
  fields <- c(
    "Package",
    "Title",
    "Version",
    "Description",
    "License",
    "URL",
    "BugReports",
    "isProdRelease",
    "BuildDate"
  )

  metadata <- list(root = root)
  for (field in fields) {
    metadata[[field]] <- if (file.exists(desc_file)) .sak_desc_field(root, field) else ""
  }

  metadata
}

.sak_release_git_state <- function(root) {
  if (!nzchar(Sys.which("git"))) {
    return(list(available = FALSE, clean = NA, branch = "", commit = "", status = character(0)))
  }

  inside <- .sak_git(root, c("rev-parse", "--is-inside-work-tree"))
  if (!identical(inside, "true")) {
    return(list(available = FALSE, clean = NA, branch = "", commit = "", remote = "", status = character(0)))
  }

  branch <- .sak_git(root, c("rev-parse", "--abbrev-ref", "HEAD"))
  commit <- .sak_git(root, c("rev-parse", "HEAD"))
  status <- .sak_git(root, c("status", "--short"), collapse = FALSE)
  remote <- .sak_git(root, c("config", "--get", "remote.origin.url"))

  list(
    available = TRUE,
    clean = length(status) == 0,
    branch = branch,
    commit = commit,
    remote = remote,
    status = status
  )
}

.sak_git <- function(root, args, collapse = TRUE) {
  out <- tryCatch(
    system2("git", c("-C", root, args), stdout = TRUE, stderr = TRUE),
    error = function(e) character(0),
    warning = function(w) character(0)
  )
  out <- out[nzchar(out)]
  if (isTRUE(collapse)) paste(out, collapse = "\n") else out
}

.sak_release_quality_gates <- function(root) {
  package_json <- file.exists(file.path(root, "package.json"))
  ci <- length(list.files(file.path(root, ".github", "workflows"), pattern = "\\.ya?ml$", full.names = TRUE)) > 0 ||
    file.exists(file.path(root, "Jenkinsfile")) ||
    file.exists(file.path(root, ".gitlab-ci.yml"))

  gates <- list(
    list(id = "enterprise_gates", command = "run_enterprise_quality_gates('.')", required = TRUE),
    list(id = "ops_snapshot", command = "shinyappkit_ops_snapshot('.')", required = TRUE),
    list(id = "deployment_manifest", command = "validate_deployment_manifest('.')", required = TRUE),
    list(id = "feature_flags", command = "validate_feature_flags('.')", required = TRUE),
    list(id = "operations_slo", command = "validate_operations_slo('.')", required = TRUE),
    list(id = "performance_budget", command = "validate_performance_budget('.')", required = TRUE),
    list(id = "dependency_inventory", command = "validate_dependency_inventory('.')", required = TRUE),
    list(id = "data_governance", command = "validate_data_governance('.')", required = TRUE),
    list(id = "security_controls", command = "validate_security_controls('.')", required = TRUE),
    list(id = "license_strategy", command = "validate_license_strategy('.')", required = TRUE),
    list(id = "workflow_contract", command = "validate_workflow_contract('.')", required = TRUE),
    list(id = "design_tokens", command = "validate_design_tokens('.')", required = TRUE),
    list(id = "experience_contract", command = "validate_experience_contract('.')", required = TRUE),
    list(id = "visual_review", command = "validate_visual_review_artifacts('.')", required = TRUE),
    list(id = "install", command = "R CMD INSTALL --no-multiarch --with-keep.source .", required = TRUE),
    list(id = "check", command = "R CMD check --no-manual --ignore-vignettes .", required = TRUE),
    list(id = "tests", command = "testthat::test_dir('tests/testthat')", required = TRUE),
    list(id = "readiness", command = "validate_enterprise_readiness('.', quiet = TRUE)", required = TRUE)
  )

  if (isTRUE(package_json)) {
    gates <- c(gates, list(
      list(id = "frontend_build", command = "npm run build", required = TRUE),
      list(id = "frontend_lint", command = "npm run lint", required = TRUE)
    ))
  }

  if (dir.exists(file.path(root, "inst", "examples", "enterprise-demo"))) {
    gates <- c(gates, list(list(
      id = "demo_app",
      command = "validate_enterprise_demo_app('inst/examples/enterprise-demo')",
      required = TRUE
    )))
  }

  if (file.exists(file.path(root, "playwright.config.js"))) {
    gates <- c(gates, list(
      list(id = "visual_capture", command = "npm run visual:capture", required = TRUE),
      list(id = "visual_capture_artifacts", command = "CI uploads release/visual screenshots, manifest, and Playwright report", required = TRUE)
    ))
  }

  if (isTRUE(ci)) {
    gates <- c(gates, list(list(id = "ci", command = "Run configured CI workflow", required = TRUE)))
  }

  gates
}

.sak_release_performance_budget <- function(root) {
  validation <- if (exists("validate_performance_budget", mode = "function")) {
    tryCatch(validate_performance_budget(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_dependency_inventory <- function(root) {
  validation <- if (exists("validate_dependency_inventory", mode = "function")) {
    tryCatch(validate_dependency_inventory(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_data_governance <- function(root) {
  validation <- if (exists("validate_data_governance", mode = "function")) {
    tryCatch(validate_data_governance(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_security_controls <- function(root) {
  validation <- if (exists("validate_security_controls", mode = "function")) {
    tryCatch(validate_security_controls(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_license_strategy <- function(root) {
  validation <- if (exists("validate_license_strategy", mode = "function")) {
    tryCatch(validate_license_strategy(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_workflow_contract <- function(root) {
  validation <- if (exists("validate_workflow_contract", mode = "function")) {
    tryCatch(validate_workflow_contract(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_design_tokens <- function(root) {
  validation <- if (exists("validate_design_tokens", mode = "function")) {
    tryCatch(validate_design_tokens(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_experience_contract <- function(root) {
  validation <- if (exists("validate_experience_contract", mode = "function")) {
    tryCatch(validate_experience_contract(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed,
    file = validation$file,
    checks = .sak_records(validation$results)
  )
}

.sak_release_visual_review <- function(root) {
  validation <- if (exists("validate_visual_review", mode = "function")) {
    tryCatch(validate_visual_review(root), error = function(e) NULL)
  } else {
    NULL
  }
  artifact_validation <- if (exists("validate_visual_review_artifacts", mode = "function")) {
    tryCatch(validate_visual_review_artifacts(root), error = function(e) NULL)
  } else {
    NULL
  }
  capture_required <- file.exists(file.path(root, "package.json")) || file.exists(file.path(root, "playwright.config.js"))
  capture_validation <- if (capture_required && exists("validate_visual_capture_pipeline", mode = "function")) {
    tryCatch(validate_visual_capture_pipeline(root), error = function(e) NULL)
  } else {
    NULL
  }

  if (is.null(validation)) {
    return(list(available = FALSE, passed = FALSE, file = "", checks = list()))
  }

  list(
    available = file.exists(validation$file),
    passed = validation$passed &&
      !is.null(artifact_validation) &&
      artifact_validation$passed &&
      (is.null(capture_validation) || capture_validation$passed),
    file = validation$file,
    artifact_manifest = if (!is.null(artifact_validation)) artifact_validation$file else "",
    artifact_count = if (!is.null(artifact_validation) && is.data.frame(artifact_validation$artifacts)) sum(artifact_validation$artifacts$exists) else 0L,
    capture_pipeline = list(
      available = !is.null(capture_validation),
      passed = !is.null(capture_validation) && capture_validation$passed,
      checks = if (!is.null(capture_validation)) .sak_records(capture_validation$results) else list()
    ),
    checks = .sak_records(validation$results),
    artifact_checks = if (!is.null(artifact_validation)) .sak_records(artifact_validation$results) else list(),
    artifacts = if (!is.null(artifact_validation) && is.data.frame(artifact_validation$artifacts)) .sak_records(artifact_validation$artifacts) else list()
  )
}

.sak_release_markdown <- function(evidence) {
  readiness <- evidence$readiness
  score <- .sak_find_record(evidence$benchmark$score, "framework", "shinyappkit")
  gaps <- evidence$benchmark$gaps
  failed <- Filter(function(check) !isTRUE(check$passed), readiness$checks)

  lines <- c(
    "# ShinyAppKit Release Evidence",
    "",
    paste0("Generated: ", evidence$generated_at),
    paste0("Project: ", .sak_value(evidence$project$Package, basename(evidence$project$root))),
    paste0("Version: ", .sak_value(evidence$project$Version, "unknown")),
    paste0("Profile: ", readiness$profile),
    "",
    "## Executive Summary",
    "",
    paste0("- Readiness: ", readiness$score, "% (", readiness$level, ")"),
    paste0("- Benchmark score: ", .sak_value(score$score, "unknown"), "% for ShinyAppKit"),
    paste0("- Git branch: ", .sak_value(evidence$git$branch, "not available")),
    paste0("- Git commit: ", .sak_value(substr(evidence$git$commit, 1, 12), "not available")),
    paste0("- Git clean: ", if (isTRUE(evidence$git$clean)) "yes" else "no"),
    paste0("- Performance budget: ", if (isTRUE(evidence$performance_budget$passed)) "passed" else "review"),
    paste0("- Dependency inventory: ", if (isTRUE(evidence$dependency_inventory$passed)) "passed" else "review"),
    paste0("- Data governance: ", if (isTRUE(evidence$data_governance$passed)) "passed" else "review"),
    paste0("- Security controls: ", if (isTRUE(evidence$security_controls$passed)) "passed" else "review"),
    paste0("- License strategy: ", if (isTRUE(evidence$license_strategy$passed)) "passed" else "review"),
    paste0("- Workflow contract: ", if (isTRUE(evidence$workflow_contract$passed)) "passed" else "review"),
    paste0("- Design tokens: ", if (isTRUE(evidence$design_tokens$passed)) "passed" else "review"),
    paste0("- Experience contract: ", if (isTRUE(evidence$experience_contract$passed)) "passed" else "review"),
    paste0("- Visual review: ", if (isTRUE(evidence$visual_review$passed)) "passed" else "review"),
    paste0("- Open benchmark gaps: ", length(gaps)),
    paste0("- Failed readiness checks: ", length(failed)),
    "",
    "## Quality Gates",
    "",
    "| Gate | Command | Required |",
    "| --- | --- | --- |"
  )

  for (gate in evidence$quality_gates) {
    lines <- c(lines, paste0(
      "| ",
      gate$id,
      " | `",
      gsub("\\|", "\\\\|", gate$command),
      "` | ",
      if (isTRUE(gate$required)) "yes" else "no",
      " |"
    ))
  }

  lines <- c(
    lines,
    "",
    "## Readiness Checks",
    "",
    "| Area | Check | Passed | Evidence |",
    "| --- | --- | --- | --- |"
  )

  for (check in readiness$checks) {
    lines <- c(lines, paste0(
      "| ",
      .sak_md_cell(check$area),
      " | ",
      .sak_md_cell(check$label),
      " | ",
      if (isTRUE(check$passed)) "yes" else "no",
      " | ",
      .sak_md_cell(check$evidence),
      " |"
    ))
  }

  lines <- c(
    lines,
    "",
    "## Framework Benchmark",
    "",
    "| Framework | Weighted Score |",
    "| --- | ---: |"
  )

  for (row in evidence$benchmark$score) {
    lines <- c(lines, paste0("| ", row$framework, " | ", row$score, "% |"))
  }

  if (length(gaps) == 0) {
    lines <- c(lines, "", "No benchmark gaps detected for this profile.")
  } else {
    lines <- c(lines, "", "### Open Benchmark Gaps", "")
    for (gap in gaps) {
      lines <- c(lines, paste0("- ", gap$capability, ": ", gap$next_action))
    }
  }

  lines <- c(
    lines,
    "",
    "## Evidence Sources",
    "",
    "| Framework | URL | Evidence |",
    "| --- | --- | --- |"
  )

  for (source in evidence$benchmark$sources) {
    lines <- c(lines, paste0(
      "| ",
      .sak_md_cell(source$framework),
      " | ",
      .sak_md_cell(source$url),
      " | ",
      .sak_md_cell(source$evidence),
      " |"
    ))
  }

  lines
}

.sak_records <- function(x) {
  if (is.null(x)) return(list())
  if (!is.data.frame(x)) return(x)
  if (nrow(x) == 0) return(list())

  rows <- vector("list", nrow(x))
  for (i in seq_len(nrow(x))) {
    row <- as.list(x[i, , drop = FALSE])
    rows[[i]] <- lapply(row, function(value) {
      if (length(value) == 0 || is.na(value[[1]])) "" else value[[1]]
    })
  }

  rows
}

.sak_find_record <- function(records, field, value) {
  for (record in records) {
    if (identical(record[[field]], value)) return(record)
  }
  list()
}

.sak_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]]) || !nzchar(as.character(value[[1]]))) {
    return(fallback)
  }
  as.character(value[[1]])
}

.sak_md_cell <- function(value) {
  value <- .sak_value(value, "")
  value <- gsub("\\|", "\\\\|", value)
  gsub("[\r\n]+", " ", value)
}
