# Enterprise data governance register for ShinyAppKit applications.

#' Read a ShinyAppKit Data Governance Register
#'
#' @description
#' Reads a YAML data governance register for a ShinyAppKit app. The register
#' makes data sources, classifications, ownership, access roles, retention,
#' export controls, privacy review, and audit signals explicit before release.
#'
#' @param path Character scalar. Project root or data governance YAML path.
#'
#' @return A list with class `shinyappkit_data_governance`.
#' @export
shinyappkit_data_governance <- function(path = getwd()) {
  file <- .sak_data_governance_path(path)
  if (!file.exists(file)) {
    stop("Data governance file not found: ", file, call. = FALSE)
  }

  data <- yaml::read_yaml(file)
  if (!is.list(data)) {
    stop("Data governance file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(
        file = normalizePath(file, winslash = "/", mustWork = TRUE)
      ),
      data
    ),
    class = "shinyappkit_data_governance"
  )
}

#' @export
print.shinyappkit_data_governance <- function(x, ...) {
  cat("ShinyAppKit Data Governance Register\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_data_value(x$app, "unknown"), "\n", sep = "")
  cat("Sources: ", length(x$data_sources), "\n", sep = "")
  cat("Privacy review: ", .sak_data_value(x$privacy$dpi_review, "unknown"), "\n", sep = "")
  invisible(x)
}

#' Summarize Governed Data Sources
#'
#' @param governance A register object from `shinyappkit_data_governance()`.
#'
#' @return A data frame with one row per data source.
#' @export
shinyappkit_data_sources <- function(governance) {
  governance <- .sak_as_data_governance(governance)
  sources <- governance$data_sources
  if (!is.list(sources) || length(sources) == 0) {
    return(data.frame(
      id = character(0),
      label = character(0),
      classification = character(0),
      owner = character(0),
      purpose = character(0),
      access_roles = character(0),
      retention = character(0),
      export_allowed = logical(0),
      stringsAsFactors = FALSE
    ))
  }

  source_names <- .sak_data_source_names(sources)
  rows <- lapply(source_names, function(id) {
    source <- sources[[id]]
    export <- if (is.list(source$export)) source$export else list()
    data.frame(
      id = id,
      label = .sak_data_value(source$label, id),
      classification = .sak_data_value(source$classification, ""),
      owner = .sak_data_value(source$owner, ""),
      purpose = .sak_data_value(source$purpose, ""),
      access_roles = paste(.sak_data_vector(source$access_roles), collapse = ","),
      retention = .sak_data_value(source$retention, ""),
      export_allowed = .sak_data_bool(export$allowed, default = FALSE, missing = FALSE),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit Data Governance Register
#'
#' @param path Character scalar. Project root or data governance YAML path.
#'
#' @return A list with class `shinyappkit_data_governance_validation`.
#' @export
validate_data_governance <- function(path = getwd()) {
  file <- .sak_data_governance_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_data_check(
    "file",
    "Data governance YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate governance/shinyappkit-data-governance.yml with use_data_governance()."
  )))

  governance <- NULL
  parse_error <- NULL
  if (exists) {
    governance <- tryCatch(shinyappkit_data_governance(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_data_check(
    "parse",
    "Data governance YAML is readable",
    !exists || !is.null(governance),
    if (!is.null(governance)) .sak_data_value(governance$schema_version, "") else "",
    .sak_data_value(parse_error, "Fix governance/shinyappkit-data-governance.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(governance) && identical(.sak_data_value(governance$schema_version, ""), "shinyappkit.data_governance.v1")
  checks <- c(checks, list(.sak_data_check(
    "schema",
    "Data governance schema is current",
    !exists || schema_ok,
    if (!is.null(governance)) .sak_data_value(governance$schema_version, "") else "",
    "Use schema_version shinyappkit.data_governance.v1."
  )))

  allowed_classifications <- c("public", "internal", "confidential", "restricted", "personal", "sensitive")
  model <- .sak_data_vector(governance$classification_model)
  model_ok <- !is.null(governance) && length(model) >= 4 && all(c("public", "internal", "confidential", "restricted") %in% tolower(model))
  checks <- c(checks, list(.sak_data_check(
    "classification_model",
    "Classification model defines enterprise data levels",
    !exists || model_ok,
    if (length(model) > 0) paste(model, collapse = ", ") else "",
    "Define classification_model with public, internal, confidential, and restricted levels."
  )))

  sources <- if (!is.null(governance) && is.list(governance$data_sources)) governance$data_sources else list()
  source_names <- .sak_data_source_names(sources)
  source_detail_ok <- length(sources) >= 1 && all(vapply(source_names, function(id) {
    source <- sources[[id]]
    classification <- tolower(.sak_data_value(source$classification, ""))
    all(nzchar(c(
      .sak_data_value(source$label, ""),
      .sak_data_value(source$owner, ""),
      .sak_data_value(source$purpose, ""),
      .sak_data_value(source$retention, ""),
      .sak_data_value(source$lineage, "")
    ))) &&
      classification %in% allowed_classifications &&
      length(.sak_data_vector(source$access_roles)) > 0 &&
      !is.na(.sak_data_bool(source$pii, default = FALSE, missing = NA))
  }, logical(1)))
  checks <- c(checks, list(.sak_data_check(
    "data_sources",
    "Data sources define owner, purpose, classification, access, retention, and lineage",
    !exists || source_detail_ok,
    if (length(source_names) > 0) paste(source_names, collapse = ", ") else "",
    "Define at least one data source with label, owner, purpose, classification, access_roles, retention, lineage, and pii."
  )))

  export_ok <- length(sources) >= 1 && all(vapply(source_names, function(id) {
    source <- sources[[id]]
    export <- if (is.list(source$export)) source$export else list()
    allowed <- .sak_data_bool(export$allowed, default = FALSE, missing = NA)
    review <- .sak_data_bool(export$review_required, default = TRUE, missing = NA)
    classification <- tolower(.sak_data_value(source$classification, ""))
    !is.na(allowed) &&
      !is.na(review) &&
      (!isTRUE(allowed) || isTRUE(review)) &&
      (!classification %in% c("restricted", "personal", "sensitive") || isTRUE(review))
  }, logical(1)))
  checks <- c(checks, list(.sak_data_check(
    "export_controls",
    "Export controls are explicit and reviewed for sensitive classes",
    !exists || export_ok,
    if (export_ok) "exports reviewed" else "",
    "Define export.allowed and export.review_required for each data source; require review for restricted, personal, or sensitive data."
  )))

  controls <- if (!is.null(governance) && is.list(governance$controls)) governance$controls else list()
  audit_events <- .sak_data_vector(controls$audit_events)
  controls_ok <- all(nzchar(c(
    .sak_data_value(controls$masking, ""),
    .sak_data_value(controls$row_level_access, ""),
    .sak_data_value(controls$secret_handling, "")
  ))) && length(audit_events) >= 2
  checks <- c(checks, list(.sak_data_check(
    "controls",
    "Masking, row-level access, secret handling, and audit events are defined",
    !exists || controls_ok,
    if (controls_ok) paste(audit_events, collapse = ", ") else "",
    "Define controls.masking, controls.row_level_access, controls.secret_handling, and at least two controls.audit_events."
  )))

  privacy <- if (!is.null(governance) && is.list(governance$privacy)) governance$privacy else list()
  personal_data <- .sak_data_bool(privacy$personal_data, default = FALSE, missing = NA)
  dpi_review <- .sak_data_value(privacy$dpi_review, "")
  privacy_ok <- !is.na(personal_data) &&
    dpi_review %in% c("not_required", "required", "completed") &&
    nzchar(.sak_data_value(privacy$privacy_owner, "")) &&
    nzchar(.sak_data_value(privacy$review_cadence, ""))
  checks <- c(checks, list(.sak_data_check(
    "privacy",
    "Privacy owner, personal-data decision, DPI review, and cadence are defined",
    !exists || privacy_ok,
    if (privacy_ok) paste(.sak_data_value(privacy$privacy_owner, ""), dpi_review, sep = " / ") else "",
    "Define privacy.personal_data, privacy.privacy_owner, privacy.dpi_review, and privacy.review_cadence."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      governance = governance
    ),
    class = "shinyappkit_data_governance_validation"
  )
}

#' @export
print.shinyappkit_data_governance_validation <- function(x, ...) {
  cat("ShinyAppKit Data Governance Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit Data Governance Register
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing data governance register.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_data_governance <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "governance", "shinyappkit-data-governance.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  register <- list(
    schema_version = "shinyappkit.data_governance.v1",
    app = app_name,
    classification_model = c("public", "internal", "confidential", "restricted"),
    data_sources = list(
      operational_metrics = list(
        label = "Operational metrics",
        classification = "internal",
        owner = "Application Owner",
        purpose = "Display app health, readiness, quality gates, and support signals.",
        access_roles = c("operator", "maintainer", "admin"),
        pii = FALSE,
        retention = "P90D",
        refresh = "on_demand",
        lineage = "operations snapshot, release evidence, and runtime audit log",
        export = list(
          allowed = FALSE,
          review_required = TRUE,
          channel = "support ticket attachment after owner approval"
        )
      ),
      user_context = list(
        label = "Runtime user context",
        classification = "restricted",
        owner = "Platform Owner",
        purpose = "Authorize governed screens and write audit events for production actions.",
        access_roles = c("operator", "maintainer", "admin"),
        pii = TRUE,
        retention = "P30D",
        refresh = "per_session",
        lineage = "authentication provider and session metadata",
        export = list(
          allowed = FALSE,
          review_required = TRUE,
          channel = "privacy-approved incident evidence only"
        )
      )
    ),
    controls = list(
      masking = "Mask direct identifiers in UI logs and support exports unless an incident owner approves disclosure.",
      row_level_access = "Apply shinyappkit_policy() roles before rendering governed routes or data extracts.",
      secret_handling = "Reference deployment secret names only; never commit values in config, manifests, logs, or evidence.",
      audit_events = c("data_access", "export_request", "policy_denied")
    ),
    privacy = list(
      personal_data = TRUE,
      privacy_owner = "Data Protection Owner",
      dpi_review = "required",
      review_cadence = "quarterly"
    )
  )

  yaml::write_yaml(register, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_data_governance <- function(governance) {
  if (inherits(governance, "shinyappkit_data_governance")) return(governance)
  if (is.character(governance) && length(governance) == 1L) return(shinyappkit_data_governance(governance))
  stop("`governance` must be created with shinyappkit_data_governance().", call. = FALSE)
}

.sak_data_governance_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "governance", "shinyappkit-data-governance.yml"))
  path
}

.sak_data_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_data_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_data_source_names <- function(sources) {
  if (!is.list(sources) || length(sources) == 0) return(character(0))
  source_names <- names(sources)
  if (is.null(source_names) || any(!nzchar(source_names))) {
    source_names <- paste0("source_", seq_along(sources))
  }
  source_names
}

.sak_data_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_data_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_data_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
