# Release candidate bundle and final release gate for ShinyAppKit.

#' Build a ShinyAppKit Release Candidate Bundle
#'
#' @description
#' Creates a reviewable release-candidate bundle with machine-readable YAML,
#' Markdown summary, and embedded release evidence. The bundle aggregates
#' package metadata, readiness, quality gates, benchmark scores, pkgdown output,
#' visual evidence, the packaged demo app, and license-release blockers.
#'
#' @param path Character scalar. Project root.
#' @param output_dir Character scalar. Directory for release-candidate files.
#' @param profile Character scalar. One of `"enterprise"`, `"regulated"`, or
#'   `"starter"`.
#' @param target_version Character scalar or `NULL`. Minimum version expected
#'   for the release candidate.
#' @param release_channel Character scalar. One of `"internal"` or `"external"`.
#' @param readiness_threshold Numeric readiness score required by the candidate.
#' @param require_pkgdown Logical. Require built pkgdown pages under `docs/`.
#' @param require_demo_app Logical or `NULL`. Require a packaged demo app. When
#'   `NULL`, the demo is required only when `inst/examples/enterprise-demo`
#'   exists.
#' @param require_positioning Logical. Require ShinyAppKit enterprise
#'   positioning files.
#' @param require_prod_release Logical. Require `isProdRelease: TRUE` in
#'   `DESCRIPTION`.
#' @param require_clean_git Logical. Require a clean Git worktree.
#' @param include_session Logical. Include `sessionInfo()` in the embedded
#'   release evidence.
#' @param overwrite Logical. Overwrite existing bundle files.
#'
#' @return A list with class `shinyappkit_release_candidate_bundle`.
#' @export
#'
#' @examples
#' \dontrun{
#' build_release_candidate_bundle(".")
#' }
build_release_candidate_bundle <- function(
    path = getwd(),
    output_dir = file.path(path, "governance"),
    profile = c("enterprise", "regulated", "starter"),
    target_version = "2.0.0",
    release_channel = c("internal", "external"),
    readiness_threshold = 90,
    require_pkgdown = TRUE,
    require_demo_app = NULL,
    require_positioning = TRUE,
    require_prod_release = TRUE,
    require_clean_git = FALSE,
    include_session = FALSE,
    overwrite = TRUE
) {
  profile <- match.arg(profile)
  release_channel <- match.arg(release_channel)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  evidence <- build_release_evidence(
    path = root,
    output_dir = output_dir,
    profile = profile,
    include_session = include_session,
    overwrite = overwrite
  )

  bundle <- .sak_release_candidate_snapshot(
    root = root,
    output_dir = output_dir,
    profile = profile,
    target_version = target_version,
    release_channel = release_channel,
    readiness_threshold = readiness_threshold,
    require_pkgdown = require_pkgdown,
    require_demo_app = require_demo_app,
    require_positioning = require_positioning,
    require_prod_release = require_prod_release,
    require_clean_git = require_clean_git,
    evidence = evidence
  )

  yaml_file <- file.path(output_dir, "shinyappkit-release-candidate.yml")
  markdown_file <- file.path(output_dir, "shinyappkit-release-candidate.md")
  if (!isTRUE(overwrite)) {
    existing <- c(yaml_file, markdown_file)[file.exists(c(yaml_file, markdown_file))]
    if (length(existing) > 0) {
      stop("Release candidate bundle already exists: ", paste(existing, collapse = ", "), call. = FALSE)
    }
  }

  yaml::write_yaml(.sak_release_candidate_yaml(bundle), yaml_file)
  writeLines(.sak_release_candidate_markdown(bundle), markdown_file, useBytes = TRUE)

  out <- structure(
    c(
      bundle,
      list(
        yaml = normalizePath(yaml_file, winslash = "/", mustWork = TRUE),
        markdown = normalizePath(markdown_file, winslash = "/", mustWork = TRUE)
      )
    ),
    class = "shinyappkit_release_candidate_bundle"
  )

  print(out)
  invisible(out)
}

#' Validate a ShinyAppKit Release Candidate Bundle
#'
#' @description
#' Recomputes the release-candidate checks without writing artifacts. Use this
#' as the final local gate before promoting a candidate to a production or
#' external release.
#'
#' @inheritParams build_release_candidate_bundle
#'
#' @return A list with class `shinyappkit_release_candidate_validation`.
#' @export
validate_release_candidate_bundle <- function(
    path = getwd(),
    output_dir = file.path(path, "governance"),
    profile = c("enterprise", "regulated", "starter"),
    target_version = "2.0.0",
    release_channel = c("internal", "external"),
    readiness_threshold = 90,
    require_pkgdown = TRUE,
    require_demo_app = NULL,
    require_positioning = TRUE,
    require_prod_release = TRUE,
    require_clean_git = FALSE
) {
  profile <- match.arg(profile)
  release_channel <- match.arg(release_channel)
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)

  out <- structure(
    .sak_release_candidate_snapshot(
      root = root,
      output_dir = output_dir,
      profile = profile,
      target_version = target_version,
      release_channel = release_channel,
      readiness_threshold = readiness_threshold,
      require_pkgdown = require_pkgdown,
      require_demo_app = require_demo_app,
      require_positioning = require_positioning,
      require_prod_release = require_prod_release,
      require_clean_git = require_clean_git,
      evidence = NULL
    ),
    class = "shinyappkit_release_candidate_validation"
  )

  print(out)
  invisible(out)
}

#' @export
print.shinyappkit_release_candidate_bundle <- function(x, ...) {
  cat("ShinyAppKit Release Candidate Bundle\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("YAML: ", x$yaml, "\n", sep = "")
  cat("Markdown: ", x$markdown, "\n", sep = "")
  cat("Status: ", x$status, "\n", sep = "")
  cat("Passed: ", if (isTRUE(x$passed)) "yes" else "no", "\n", sep = "")
  invisible(x)
}

#' @export
print.shinyappkit_release_candidate_validation <- function(x, ...) {
  cat("ShinyAppKit Release Candidate Validation\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Status: ", x$status, "\n", sep = "")
  cat("Passed: ", if (isTRUE(x$passed)) "yes" else "no", "\n", sep = "")
  if (length(x$blockers) > 0) {
    cat("Blockers: ", paste(vapply(x$blockers, `[[`, character(1), "id"), collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}

.sak_release_candidate_snapshot <- function(
    root,
    output_dir,
    profile,
    target_version,
    release_channel,
    readiness_threshold,
    require_pkgdown,
    require_demo_app,
    require_positioning,
    require_prod_release,
    require_clean_git,
    evidence
) {
  metadata <- .sak_release_project_metadata(root)
  git <- .sak_release_git_state(root)
  readiness <- validate_enterprise_readiness(root, profile = profile, quiet = TRUE)
  benchmark <- benchmark_enterprise_frameworks(profile = profile)
  gate_ids <- .sak_candidate_quality_gate_ids(root)
  gates <- run_enterprise_quality_gates(root, profile = profile, gates = gate_ids, readiness_threshold = readiness_threshold, quiet = TRUE)
  license <- if (exists("validate_license_strategy", mode = "function")) {
    tryCatch(validate_license_strategy(root), error = function(e) NULL)
  } else {
    NULL
  }
  visual <- if (exists("validate_visual_review_artifacts", mode = "function")) {
    tryCatch(validate_visual_review_artifacts(root), error = function(e) NULL)
  } else {
    NULL
  }

  demo_required <- if (is.null(require_demo_app)) {
    dir.exists(file.path(root, "inst", "examples", "enterprise-demo"))
  } else {
    isTRUE(require_demo_app)
  }
  demo <- if (demo_required && exists("validate_enterprise_demo_app", mode = "function")) {
    tryCatch(validate_enterprise_demo_app(file.path(root, "inst", "examples", "enterprise-demo")), error = function(e) NULL)
  } else {
    NULL
  }

  pkgdown <- .sak_candidate_pkgdown(root)
  positioning <- .sak_candidate_positioning(root)
  release_evidence <- .sak_candidate_release_evidence(output_dir, evidence)
  version <- .sak_candidate_value(metadata$Version, "")
  prod_release <- .sak_candidate_bool(metadata$isProdRelease, default = FALSE)
  scores <- stats::setNames(benchmark$score$score, benchmark$score$framework)
  competitor_best <- max(scores[c("golem", "rhino")], na.rm = TRUE)
  external_allowed <- .sak_candidate_external_release_allowed(license)

  checks <- list(
    .sak_candidate_check(
      "version",
      "Package version meets the release target",
      .sak_candidate_version_ready(version, target_version),
      TRUE,
      if (is.null(target_version)) version else paste0(version, " >= ", target_version),
      "Set DESCRIPTION Version to the target release version before promotion."
    ),
    .sak_candidate_check(
      "prod_release",
      "Production release flag is set when required",
      !isTRUE(require_prod_release) || isTRUE(prod_release),
      isTRUE(require_prod_release),
      paste0("isProdRelease=", .sak_candidate_value(metadata$isProdRelease, "")),
      "Set DESCRIPTION isProdRelease to TRUE for a production release candidate."
    ),
    .sak_candidate_check(
      "readiness",
      "Enterprise readiness reaches the required threshold",
      readiness$score >= readiness_threshold && identical(readiness$level, "state_of_the_art_ready"),
      TRUE,
      paste0(readiness$score, "% ", readiness$level),
      paste("Reach at least", readiness_threshold, "readiness points and state_of_the_art_ready.")
    ),
    .sak_candidate_check(
      "quality_gates",
      "Enterprise quality gates pass",
      isTRUE(gates$passed) && gates$score >= 100,
      TRUE,
      paste0(gates$score, "% across ", nrow(gates$results), " gates"),
      "Run run_enterprise_quality_gates() and fix failing required gates."
    ),
    .sak_candidate_check(
      "benchmark",
      "ShinyAppKit remains ahead of Golem and Rhino with no open gaps",
      !is.null(scores[["shinyappkit"]]) &&
        scores[["shinyappkit"]] >= competitor_best &&
        nrow(benchmark$gaps) == 0,
      TRUE,
      paste0("ShinyAppKit ", scores[["shinyappkit"]], "%, Rhino ", scores[["rhino"]], "%, Golem ", scores[["golem"]], "%"),
      "Close benchmark gaps before making a framework superiority claim."
    ),
    .sak_candidate_check(
      "release_evidence",
      "Release evidence YAML and Markdown are present in the bundle",
      isTRUE(release_evidence$passed),
      TRUE,
      paste(basename(release_evidence$yaml), basename(release_evidence$markdown), sep = ", "),
      "Run build_release_candidate_bundle() so embedded release evidence is generated."
    ),
    .sak_candidate_check(
      "pkgdown_site",
      "pkgdown documentation site includes enterprise release pages",
      !isTRUE(require_pkgdown) || isTRUE(pkgdown$passed),
      isTRUE(require_pkgdown),
      paste(pkgdown$present, collapse = ", "),
      "Build pkgdown and include enterprise quickstart, positioning, and reference pages in docs/."
    ),
    .sak_candidate_check(
      "positioning",
      "Release positioning and enterprise summary are documented",
      !isTRUE(require_positioning) || isTRUE(positioning$passed),
      isTRUE(require_positioning),
      paste(positioning$present, collapse = ", "),
      "Update governance positioning, enterprise summary, and positioning vignette before release."
    ),
    .sak_candidate_check(
      "visual_artifacts",
      "Visual review artifacts are manifest-backed and checksum-validated",
      !is.null(visual) && isTRUE(visual$passed),
      TRUE,
      if (!is.null(visual)) paste0(nrow(visual$artifacts), " visual artifacts") else "",
      "Run build_visual_review_artifacts() and validate_visual_review_artifacts()."
    ),
    .sak_candidate_check(
      "demo_app",
      "Packaged enterprise demo app is present and valid when required",
      !demo_required || (!is.null(demo) && isTRUE(demo$passed)),
      demo_required,
      if (!is.null(demo)) paste0("readiness ", demo$readiness$score, "%, gates ", demo$quality_gates$score, "%") else "",
      "Run build_enterprise_demo_app() and validate_enterprise_demo_app()."
    ),
    .sak_candidate_check(
      "license_strategy",
      "License strategy validates for the selected release channel",
      !is.null(license) &&
        isTRUE(license$passed) &&
        (!identical(release_channel, "external") || isTRUE(external_allowed)),
      TRUE,
      .sak_candidate_license_evidence(license, release_channel, external_allowed),
      "Resolve legal approval or standardize DESCRIPTION License before external release."
    ),
    .sak_candidate_check(
      "git_state",
      "Git state is available and clean when required",
      isTRUE(git$available) && (!isTRUE(require_clean_git) || isTRUE(git$clean)),
      isTRUE(require_clean_git),
      paste0(.sak_candidate_value(git$branch, ""), " / clean=", if (isTRUE(git$clean)) "yes" else "no"),
      "Commit or intentionally exclude pending changes before the final release gate."
    )
  )

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)
  results$required <- as.logical(results$required)
  blockers <- .sak_candidate_blockers(results)
  technical_ids <- c(
    "readiness",
    "quality_gates",
    "benchmark",
    "release_evidence",
    "pkgdown_site",
    "positioning",
    "visual_artifacts",
    "demo_app"
  )
  technical <- results[results$id %in% technical_ids & results$required, , drop = FALSE]
  technical_ready <- nrow(technical) == 0 || all(technical$passed)
  passed <- length(blockers) == 0
  status <- if (isTRUE(passed)) {
    "release_ready"
  } else if (isTRUE(technical_ready)) {
    "technical_ready_with_release_blockers"
  } else {
    "blocked"
  }

  list(
    path = root,
    output_dir = output_dir,
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    profile = profile,
    release_channel = release_channel,
    target_version = if (is.null(target_version)) "" else target_version,
    status = status,
    passed = passed,
    technical_ready = technical_ready,
    blockers = blockers,
    project = metadata,
    git = git,
    readiness = list(score = readiness$score, level = readiness$level, profile = readiness$profile),
    quality_gates = list(score = gates$score, passed = gates$passed, gates = .sak_candidate_records(gates$results)),
    benchmark = list(score = .sak_candidate_records(benchmark$score), gaps = .sak_candidate_records(benchmark$gaps)),
    release_evidence = release_evidence,
    pkgdown = pkgdown,
    positioning = positioning,
    visual_artifacts = if (is.null(visual)) list(passed = FALSE, file = "", artifacts = list()) else list(
      passed = visual$passed,
      file = visual$file,
      artifacts = .sak_candidate_records(visual$artifacts)
    ),
    demo_app = if (is.null(demo)) list(required = demo_required, passed = !demo_required) else list(
      required = demo_required,
      passed = demo$passed,
      manifest = demo$manifest$file,
      readiness = demo$readiness$score,
      quality_gates = demo$quality_gates$score
    ),
    license_strategy = if (is.null(license)) list(passed = FALSE, file = "") else list(
      passed = license$passed,
      file = license$file,
      external_release_allowed = external_allowed,
      checks = .sak_candidate_records(license$results)
    ),
    checks = results
  )
}

.sak_candidate_quality_gate_ids <- function(root) {
  gates <- c(
    "parse",
    "readiness",
    "benchmark",
    "ops_snapshot",
    "deployment_manifest",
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

  if (dir.exists(file.path(root, "inst", "examples", "enterprise-demo"))) {
    gates <- c(gates, "demo_app")
  }

  gates
}

.sak_candidate_release_evidence <- function(output_dir, evidence = NULL) {
  yaml_file <- if (!is.null(evidence)) evidence$yaml else file.path(output_dir, "shinyappkit-release-evidence.yml")
  markdown_file <- if (!is.null(evidence)) evidence$markdown else file.path(output_dir, "shinyappkit-release-evidence.md")
  parsed <- NULL
  if (file.exists(yaml_file)) {
    parsed <- tryCatch(yaml::read_yaml(yaml_file), error = function(e) NULL)
  }
  readiness_score <- if (!is.null(evidence)) {
    evidence$evidence$readiness$score
  } else if (is.list(parsed) && is.list(parsed$readiness)) {
    parsed$readiness$score
  } else {
    NA_real_
  }

  list(
    passed = file.exists(yaml_file) && file.exists(markdown_file) && is.list(parsed) && !is.na(readiness_score),
    yaml = normalizePath(yaml_file, winslash = "/", mustWork = FALSE),
    markdown = normalizePath(markdown_file, winslash = "/", mustWork = FALSE),
    readiness_score = readiness_score
  )
}

.sak_candidate_pkgdown <- function(root) {
  required <- c(
    "docs/index.html",
    "docs/reference/index.html",
    "docs/articles/articles__enterprise_quickstart.html",
    "docs/articles/articles__enterprise_positioning.html",
    "docs/reference/build_release_evidence.html",
    "docs/reference/run_enterprise_quality_gates.html",
    "docs/reference/build_enterprise_demo_app.html"
  )
  exists <- file.exists(file.path(root, required))
  list(
    passed = all(exists),
    present = required[exists],
    missing = required[!exists]
  )
}

.sak_candidate_positioning <- function(root) {
  required <- c(
    "governance/shinyappkit-enterprise-positioning.md",
    "governance/shinyappkit-enterprise-zwischenfazit.md",
    "vignettes/articles/enterprise_positioning.Rmd",
    "vignettes/articles/enterprise_quickstart.Rmd"
  )
  exists <- file.exists(file.path(root, required))
  list(
    passed = all(exists),
    present = required[exists],
    missing = required[!exists]
  )
}

.sak_candidate_external_release_allowed <- function(license) {
  if (is.null(license) || is.null(license$strategy)) return(FALSE)
  strategy <- license$strategy
  decision <- if (is.list(strategy$decision)) strategy$decision else list()
  controls <- if (is.list(strategy$release_controls)) strategy$release_controls else list()
  blocks <- .sak_candidate_bool(controls$blocks_external_release, default = FALSE)
  identical(.sak_candidate_value(decision$status, ""), "approved_external") || !isTRUE(blocks)
}

.sak_candidate_license_evidence <- function(license, release_channel, external_allowed) {
  if (is.null(license)) return("license strategy unavailable")
  strategy <- license$strategy
  decision <- if (is.list(strategy$decision)) strategy$decision else list()
  paste0(
    .sak_candidate_value(decision$status, "unknown"),
    " / channel=",
    release_channel,
    " / external_allowed=",
    if (isTRUE(external_allowed)) "yes" else "no"
  )
}

.sak_candidate_version_ready <- function(version, target_version) {
  if (is.null(target_version) || !nzchar(target_version)) return(nzchar(version))
  if (!nzchar(version)) return(FALSE)
  tryCatch(utils::compareVersion(version, target_version) >= 0, error = function(e) FALSE)
}

.sak_candidate_check <- function(id, label, passed, required, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    required = isTRUE(required),
    evidence = .sak_candidate_value(evidence, ""),
    remediation = .sak_candidate_value(remediation, ""),
    stringsAsFactors = FALSE
  )
}

.sak_candidate_blockers <- function(results) {
  failed <- results[results$required & !results$passed, , drop = FALSE]
  .sak_candidate_records(failed)
}

.sak_release_candidate_yaml <- function(bundle) {
  out <- bundle
  out$schema_version <- "shinyappkit.release_candidate.v1"
  out$checks <- .sak_candidate_records(bundle$checks)
  out
}

.sak_release_candidate_markdown <- function(bundle) {
  lines <- c(
    "# ShinyAppKit Release Candidate",
    "",
    paste0("Generated: ", bundle$generated_at),
    paste0("Project: ", .sak_candidate_value(bundle$project$Package, basename(bundle$path))),
    paste0("Version: ", .sak_candidate_value(bundle$project$Version, "unknown")),
    paste0("Target version: ", .sak_candidate_value(bundle$target_version, "not specified")),
    paste0("Release channel: ", bundle$release_channel),
    paste0("Status: ", bundle$status),
    paste0("Passed: ", if (isTRUE(bundle$passed)) "yes" else "no"),
    paste0("Technical ready: ", if (isTRUE(bundle$technical_ready)) "yes" else "no"),
    "",
    "## Evidence Summary",
    "",
    paste0("- Readiness: ", bundle$readiness$score, "% (", bundle$readiness$level, ")"),
    paste0("- Quality gates: ", bundle$quality_gates$score, "%"),
    paste0("- Benchmark: ", .sak_candidate_benchmark_line(bundle$benchmark$score)),
    paste0("- Release evidence: ", basename(bundle$release_evidence$yaml), ", ", basename(bundle$release_evidence$markdown)),
    paste0("- Demo app: ", if (isTRUE(bundle$demo_app$passed)) "passed" else "review"),
    paste0("- Visual artifacts: ", if (isTRUE(bundle$visual_artifacts$passed)) "passed" else "review"),
    paste0("- License strategy: ", if (isTRUE(bundle$license_strategy$passed)) "passed" else "review"),
    "",
    "## Gate Results",
    "",
    "| Gate | Required | Passed | Evidence | Remediation |",
    "| --- | --- | --- | --- | --- |"
  )

  for (i in seq_len(nrow(bundle$checks))) {
    check <- bundle$checks[i, , drop = FALSE]
    lines <- c(lines, paste0(
      "| ",
      .sak_candidate_md_cell(check$id),
      " | ",
      if (isTRUE(check$required)) "yes" else "no",
      " | ",
      if (isTRUE(check$passed)) "yes" else "no",
      " | ",
      .sak_candidate_md_cell(check$evidence),
      " | ",
      .sak_candidate_md_cell(check$remediation),
      " |"
    ))
  }

  if (length(bundle$blockers) > 0) {
    lines <- c(lines, "", "## Blockers", "")
    for (blocker in bundle$blockers) {
      lines <- c(lines, paste0("- ", blocker$id, ": ", blocker$remediation))
    }
  } else {
    lines <- c(lines, "", "No required release-candidate blockers detected.")
  }

  lines
}

.sak_candidate_benchmark_line <- function(score) {
  if (!is.list(score) || length(score) == 0) return("not available")
  values <- vapply(score, function(row) {
    paste0(row$framework, " ", row$score, "%")
  }, character(1))
  paste(values, collapse = ", ")
}

.sak_candidate_records <- function(x) {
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

.sak_candidate_md_cell <- function(x) {
  x <- .sak_candidate_value(x, "")
  x <- gsub("\\|", "\\\\|", x)
  gsub("\n", "<br>", x, fixed = TRUE)
}

.sak_candidate_value <- function(x, default = "") {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  as.character(x[[1]])
}

.sak_candidate_bool <- function(x, default = FALSE) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  if (is.logical(x)) return(isTRUE(x[[1]]))
  tolower(as.character(x[[1]])) %in% c("true", "yes", "y", "1")
}
