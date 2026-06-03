# Enterprise license strategy for ShinyAppKit applications.

#' Read a ShinyAppKit License Strategy
#'
#' @description
#' Reads a YAML license strategy for a ShinyAppKit app. The strategy captures
#' package license metadata, intended distribution audience, legal ownership,
#' release obligations, and the policy for expected `R CMD check` license
#' notes.
#'
#' @param path Character scalar. Project root or license strategy YAML path.
#'
#' @return A list with class `shinyappkit_license_strategy`.
#' @export
shinyappkit_license_strategy <- function(path = getwd()) {
  file <- .sak_license_path(path)
  if (!file.exists(file)) {
    stop("License strategy file not found: ", file, call. = FALSE)
  }

  strategy <- yaml::read_yaml(file)
  if (!is.list(strategy)) {
    stop("License strategy file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(file = normalizePath(file, winslash = "/", mustWork = TRUE)),
      strategy
    ),
    class = "shinyappkit_license_strategy"
  )
}

#' @export
print.shinyappkit_license_strategy <- function(x, ...) {
  cat("ShinyAppKit License Strategy\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_license_value(x$app, "unknown"), "\n", sep = "")
  cat("License: ", .sak_license_value(x$package$license, "unknown"), "\n", sep = "")
  cat("Decision: ", .sak_license_value(x$decision$status, "unknown"), "\n", sep = "")
  invisible(x)
}

#' Summarize License Obligations
#'
#' @param strategy A strategy object from `shinyappkit_license_strategy()`.
#'
#' @return A data frame with one row per release obligation.
#' @export
shinyappkit_license_obligations <- function(strategy) {
  strategy <- .sak_as_license_strategy(strategy)
  obligations <- strategy$obligations
  if (!is.list(obligations) || length(obligations) == 0) {
    return(data.frame(
      id = character(0),
      label = character(0),
      required = logical(0),
      evidence = character(0),
      stringsAsFactors = FALSE
    ))
  }

  obligation_names <- .sak_license_names(obligations, "obligation")
  rows <- lapply(obligation_names, function(id) {
    obligation <- obligations[[id]]
    data.frame(
      id = .sak_license_value(obligation$id, id),
      label = .sak_license_value(obligation$label, ""),
      required = .sak_license_bool(obligation$required, default = TRUE, missing = NA),
      evidence = .sak_license_value(obligation$evidence, ""),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit License Strategy
#'
#' @param path Character scalar. Project root or license strategy YAML path.
#'
#' @return A list with class `shinyappkit_license_validation`.
#' @export
validate_license_strategy <- function(path = getwd()) {
  file <- .sak_license_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_license_check(
    "file",
    "License strategy YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate governance/shinyappkit-license-strategy.yml with use_license_strategy()."
  )))

  strategy <- NULL
  parse_error <- NULL
  if (exists) {
    strategy <- tryCatch(shinyappkit_license_strategy(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_license_check(
    "parse",
    "License strategy YAML is readable",
    !exists || !is.null(strategy),
    if (!is.null(strategy)) .sak_license_value(strategy$schema_version, "") else "",
    .sak_license_value(parse_error, "Fix governance/shinyappkit-license-strategy.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(strategy) && identical(.sak_license_value(strategy$schema_version, ""), "shinyappkit.license_strategy.v1")
  checks <- c(checks, list(.sak_license_check(
    "schema",
    "License strategy schema is current",
    !exists || schema_ok,
    if (!is.null(strategy)) .sak_license_value(strategy$schema_version, "") else "",
    "Use schema_version shinyappkit.license_strategy.v1."
  )))

  package <- if (!is.null(strategy) && is.list(strategy$package)) strategy$package else list()
  non_standard <- .sak_license_bool(package$non_standard_license, default = FALSE, missing = NA)
  note_expected <- .sak_license_bool(package$r_cmd_check_note_expected, default = FALSE, missing = NA)
  package_ok <- all(nzchar(c(
    .sak_license_value(package$name, ""),
    .sak_license_value(package$version, ""),
    .sak_license_value(package$license, "")
  ))) &&
    !is.na(non_standard) &&
    !is.na(note_expected) &&
    (!isTRUE(non_standard) || isTRUE(note_expected))
  checks <- c(checks, list(.sak_license_check(
    "package",
    "Package license metadata and expected R CMD check NOTE policy are captured",
    !exists || package_ok,
    if (package_ok) paste(.sak_license_value(package$name, ""), .sak_license_value(package$license, ""), sep = " / ") else "",
    "Define package.name, package.version, package.license, package.non_standard_license, and package.r_cmd_check_note_expected."
  )))

  audience <- if (!is.null(strategy) && is.list(strategy$audience)) strategy$audience else list()
  internal_use <- .sak_license_bool(audience$internal_use, default = FALSE, missing = NA)
  external_distribution <- .sak_license_bool(audience$external_distribution, default = FALSE, missing = NA)
  commercial_distribution <- .sak_license_bool(audience$commercial_distribution, default = FALSE, missing = NA)
  audience_ok <- !is.na(internal_use) &&
    !is.na(external_distribution) &&
    !is.na(commercial_distribution) &&
    isTRUE(internal_use) &&
    all(nzchar(c(
      .sak_license_value(audience$owner, ""),
      .sak_license_value(audience$review_cadence, "")
    )))
  checks <- c(checks, list(.sak_license_check(
    "audience",
    "Distribution audience, owner, and review cadence are explicit",
    !exists || audience_ok,
    if (audience_ok) paste(.sak_license_value(audience$owner, ""), .sak_license_value(audience$review_cadence, ""), sep = " / ") else "",
    "Define audience.internal_use, audience.external_distribution, audience.commercial_distribution, audience.owner, and audience.review_cadence."
  )))

  decision <- if (!is.null(strategy) && is.list(strategy$decision)) strategy$decision else list()
  allowed_status <- c("approved_internal", "standard_license", "external_review_required", "approved_external", "blocked")
  decision_ok <- .sak_license_value(decision$status, "") %in% allowed_status &&
    all(nzchar(c(
      .sak_license_value(decision$approver_role, ""),
      .sak_license_value(decision$evidence, "")
    ))) &&
    (!isTRUE(non_standard) || nzchar(.sak_license_value(decision$external_release_blocked_until, "")))
  checks <- c(checks, list(.sak_license_check(
    "decision",
    "Release license decision and approver role are recorded",
    !exists || decision_ok,
    if (decision_ok) paste(.sak_license_value(decision$status, ""), .sak_license_value(decision$approver_role, ""), sep = " / ") else "",
    "Define decision.status, decision.approver_role, decision.evidence, and external_release_blocked_until for non-standard licenses."
  )))

  obligations <- if (!is.null(strategy) && is.list(strategy$obligations)) strategy$obligations else list()
  obligation_names <- .sak_license_names(obligations, "obligation")
  obligation_rows <- if (!is.null(strategy)) shinyappkit_license_obligations(strategy) else data.frame()
  required_obligations <- c("license_notice", "dependency_license_review", "r_cmd_check_note_review")
  obligations_ok <- length(obligations) >= 3 &&
    all(required_obligations %in% obligation_names) &&
    is.data.frame(obligation_rows) &&
    nrow(obligation_rows) >= 3 &&
    all(nzchar(obligation_rows$id)) &&
    all(nzchar(obligation_rows$label)) &&
    all(nzchar(obligation_rows$evidence)) &&
    all(!is.na(obligation_rows$required)) &&
    any(obligation_rows$required)
  checks <- c(checks, list(.sak_license_check(
    "obligations",
    "License notice, dependency review, and R CMD check NOTE obligations are defined",
    !exists || obligations_ok,
    if (length(obligation_names) > 0) paste(obligation_names, collapse = ", ") else "",
    "Define license_notice, dependency_license_review, and r_cmd_check_note_review obligations with labels, required flags, and evidence."
  )))

  release_controls <- if (!is.null(strategy) && is.list(strategy$release_controls)) strategy$release_controls else list()
  required_checks <- .sak_license_vector(release_controls$required_checks)
  blocks_external_release <- .sak_license_bool(release_controls$blocks_external_release, default = FALSE, missing = NA)
  required_patterns <- c("R CMD check", "dependency", "legal")
  checks_cover_policy <- all(vapply(required_patterns, function(pattern) {
    any(grepl(pattern, required_checks, ignore.case = TRUE, fixed = FALSE))
  }, logical(1)))
  note_policy <- .sak_license_value(release_controls$note_policy, "")
  release_controls_ok <- length(required_checks) >= 3 &&
    checks_cover_policy &&
    !is.na(blocks_external_release) &&
    note_policy %in% c("known_internal_note", "standard_license", "legal_review_required") &&
    (!isTRUE(non_standard) || isTRUE(blocks_external_release))
  checks <- c(checks, list(.sak_license_check(
    "release_controls",
    "Release controls cover license NOTE review, dependency licenses, and legal approval",
    !exists || release_controls_ok,
    if (release_controls_ok) paste(required_checks, collapse = ", ") else "",
    "Define release_controls.required_checks with R CMD check NOTE, dependency, and legal review; block external release for non-standard licenses."
  )))

  external_guard_ok <- !isTRUE(non_standard) ||
    !isTRUE(external_distribution) ||
    identical(.sak_license_value(decision$status, ""), "approved_external")
  checks <- c(checks, list(.sak_license_check(
    "external_distribution_guard",
    "Non-standard licenses cannot be externally distributed without explicit approval",
    !exists || external_guard_ok,
    if (external_guard_ok) .sak_license_value(decision$status, "") else "",
    "Set audience.external_distribution to false or decision.status to approved_external after legal approval."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      strategy = strategy
    ),
    class = "shinyappkit_license_validation"
  )
}

#' @export
print.shinyappkit_license_validation <- function(x, ...) {
  cat("ShinyAppKit License Strategy Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit License Strategy
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing license strategy.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_license_strategy <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_license_app_name(root, app_name)
  package_name <- .sak_license_desc_field(root, "Package", app_name)
  package_version <- .sak_license_desc_field(root, "Version", "unknown")
  package_license <- .sak_license_desc_field(root, "License", "NOASSERTION")
  non_standard <- !.sak_license_is_standard(package_license)
  target <- normalizePath(file.path(root, "governance", "shinyappkit-license-strategy.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  strategy <- list(
    schema_version = "shinyappkit.license_strategy.v1",
    app = app_name,
    package = list(
      name = package_name,
      version = package_version,
      license = package_license,
      non_standard_license = non_standard,
      r_cmd_check_note_expected = non_standard
    ),
    audience = list(
      internal_use = TRUE,
      external_distribution = FALSE,
      commercial_distribution = FALSE,
      owner = "Legal Owner",
      review_cadence = "per release"
    ),
    decision = list(
      status = if (non_standard) "approved_internal" else "standard_license",
      approver_role = "Legal Owner",
      evidence = if (non_standard) {
        "DESCRIPTION uses a non-standard internal license; the R CMD check license NOTE is expected and accepted for internal distribution."
      } else {
        "DESCRIPTION uses a standard R package license; no internal license NOTE exception is expected."
      },
      external_release_blocked_until = if (non_standard) {
        "Legal approves an external distribution license or DESCRIPTION is standardized before publication."
      } else {
        "not_applicable"
      }
    ),
    obligations = list(
      license_notice = list(
        label = "Keep license notice and ownership visible in DESCRIPTION and release evidence.",
        required = TRUE,
        evidence = "DESCRIPTION License field and release/shinyappkit-release-evidence.yml"
      ),
      dependency_license_review = list(
        label = "Review dependency licenses before release and archive the dependency inventory.",
        required = TRUE,
        evidence = "compliance/shinyappkit-dependencies.yml"
      ),
      r_cmd_check_note_review = list(
        label = "Review the R CMD check license NOTE during every release candidate.",
        required = TRUE,
        evidence = "R CMD check log and release evidence summary"
      ),
      external_distribution_review = list(
        label = "Require legal approval before publishing outside the internal audience.",
        required = TRUE,
        evidence = "Release PR legal approval or standardized DESCRIPTION License"
      )
    ),
    release_controls = list(
      required_checks = c(
        "R CMD check license NOTE reviewed",
        "dependency inventory license review",
        "legal approval before external release"
      ),
      blocks_external_release = non_standard,
      note_policy = if (non_standard) "known_internal_note" else "standard_license",
      evidence_files = c(
        "DESCRIPTION",
        "compliance/shinyappkit-dependencies.yml",
        "release/shinyappkit-release-evidence.yml"
      )
    )
  )

  yaml::write_yaml(strategy, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_license_strategy <- function(strategy) {
  if (inherits(strategy, "shinyappkit_license_strategy")) return(strategy)
  if (is.character(strategy) && length(strategy) == 1L) return(shinyappkit_license_strategy(strategy))
  stop("`strategy` must be created with shinyappkit_license_strategy().", call. = FALSE)
}

.sak_license_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "governance", "shinyappkit-license-strategy.yml"))
  path
}

.sak_license_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_license_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_license_app_name <- function(root, app_name = NULL) {
  if (is.character(app_name) && length(app_name) == 1L && nzchar(app_name)) return(app_name)
  pkg <- .sak_license_desc_field(root, "Package", "")
  if (nzchar(pkg)) return(pkg)
  basename(root)
}

.sak_license_desc_field <- function(root, field, fallback = "") {
  file <- file.path(root, "DESCRIPTION")
  if (!file.exists(file)) return(as.character(fallback[[1]]))
  desc <- tryCatch(read.dcf(file), error = function(e) NULL)
  if (is.null(desc) || !field %in% colnames(desc) || is.na(desc[1, field])) {
    return(as.character(fallback[[1]]))
  }
  value <- trimws(desc[1, field])
  if (!nzchar(value)) as.character(fallback[[1]]) else value
}

.sak_license_is_standard <- function(license) {
  license <- tolower(trimws(.sak_license_value(license, "")))
  if (!nzchar(license)) return(FALSE)
  if (license %in% c("proprietary", "file license", "license file", "noassertion")) return(FALSE)
  grepl("^(mit|apache|gpl|agpl|lgpl|bsd|mpl|cc0|isc|artistic)(\\b|\\s|\\+|\\()", license)
}

.sak_license_names <- function(x, prefix) {
  if (!is.list(x) || length(x) == 0) return(character(0))
  out <- names(x)
  if (is.null(out) || any(!nzchar(out))) {
    out <- paste0(prefix, "_", seq_along(x))
  }
  out
}

.sak_license_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_license_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_license_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
