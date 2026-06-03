# Enterprise security controls for ShinyAppKit applications.

#' Read ShinyAppKit Security Controls
#'
#' @description
#' Reads a YAML security baseline for a ShinyAppKit app. The baseline captures
#' identity provider assumptions, role permissions, access-control defaults,
#' session hardening, secret handling, audit expectations, and security review
#' ownership as release evidence.
#'
#' @param path Character scalar. Project root or security controls YAML path.
#'
#' @return A list with class `shinyappkit_security_controls`.
#' @export
shinyappkit_security_controls <- function(path = getwd()) {
  file <- .sak_security_path(path)
  if (!file.exists(file)) {
    stop("Security controls file not found: ", file, call. = FALSE)
  }

  controls <- yaml::read_yaml(file)
  if (!is.list(controls)) {
    stop("Security controls file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(file = normalizePath(file, winslash = "/", mustWork = TRUE)),
      controls
    ),
    class = "shinyappkit_security_controls"
  )
}

#' @export
print.shinyappkit_security_controls <- function(x, ...) {
  cat("ShinyAppKit Security Controls\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_security_value(x$app, "unknown"), "\n", sep = "")
  cat("Identity provider: ", .sak_security_value(x$identity_provider$type, "unknown"), "\n", sep = "")
  cat("Roles: ", paste(names(x$roles), collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' Summarize Security Roles
#'
#' @param controls A controls object from `shinyappkit_security_controls()`.
#'
#' @return A data frame with one row per role.
#' @export
shinyappkit_security_roles <- function(controls) {
  controls <- .sak_as_security_controls(controls)
  roles <- controls$roles
  if (!is.list(roles) || length(roles) == 0) {
    return(data.frame(
      role = character(0),
      description = character(0),
      permissions = character(0),
      review_owner = character(0),
      stringsAsFactors = FALSE
    ))
  }

  role_names <- .sak_security_role_names(roles)
  rows <- lapply(role_names, function(role) {
    definition <- roles[[role]]
    data.frame(
      role = role,
      description = .sak_security_value(definition$description, ""),
      permissions = paste(.sak_security_vector(definition$permissions), collapse = ","),
      review_owner = .sak_security_value(definition$review_owner, ""),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate ShinyAppKit Security Controls
#'
#' @param path Character scalar. Project root or security controls YAML path.
#'
#' @return A list with class `shinyappkit_security_validation`.
#' @export
validate_security_controls <- function(path = getwd()) {
  file <- .sak_security_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_security_check(
    "file",
    "Security controls YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate security/shinyappkit-security.yml with use_security_controls()."
  )))

  controls <- NULL
  parse_error <- NULL
  if (exists) {
    controls <- tryCatch(shinyappkit_security_controls(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_security_check(
    "parse",
    "Security controls YAML is readable",
    !exists || !is.null(controls),
    if (!is.null(controls)) .sak_security_value(controls$schema_version, "") else "",
    .sak_security_value(parse_error, "Fix security/shinyappkit-security.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(controls) && identical(.sak_security_value(controls$schema_version, ""), "shinyappkit.security.v1")
  checks <- c(checks, list(.sak_security_check(
    "schema",
    "Security schema is current",
    !exists || schema_ok,
    if (!is.null(controls)) .sak_security_value(controls$schema_version, "") else "",
    "Use schema_version shinyappkit.security.v1."
  )))

  identity <- if (!is.null(controls) && is.list(controls$identity_provider)) controls$identity_provider else list()
  claims <- .sak_security_vector(identity$session_claims)
  identity_ok <- isTRUE(.sak_security_bool(identity$required, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_security_bool(identity$mfa, default = FALSE, missing = FALSE)) &&
    all(nzchar(c(
      .sak_security_value(identity$type, ""),
      .sak_security_value(identity$provider, "")
    ))) &&
    length(intersect(c("user_id", "email", "roles"), claims)) >= 3
  checks <- c(checks, list(.sak_security_check(
    "identity_provider",
    "Identity provider requires authenticated users, MFA, and role claims",
    !exists || identity_ok,
    if (identity_ok) paste(.sak_security_value(identity$type, ""), .sak_security_value(identity$provider, ""), sep = " / ") else "",
    "Define identity_provider with required authentication, MFA, provider, type, and user_id/email/roles claims."
  )))

  roles <- if (!is.null(controls) && is.list(controls$roles)) controls$roles else list()
  role_names <- .sak_security_role_names(roles)
  required_roles <- c("viewer", "operator", "maintainer", "admin")
  roles_ok <- length(role_names) >= length(required_roles) &&
    all(required_roles %in% role_names) &&
    all(vapply(role_names, function(role) {
      definition <- roles[[role]]
      length(.sak_security_vector(definition$permissions)) > 0 &&
        nzchar(.sak_security_value(definition$description, "")) &&
        nzchar(.sak_security_value(definition$review_owner, ""))
    }, logical(1)))
  checks <- c(checks, list(.sak_security_check(
    "roles",
    "Role catalog defines least-privilege permissions and review ownership",
    !exists || roles_ok,
    if (length(role_names) > 0) paste(role_names, collapse = ", ") else "",
    "Define viewer, operator, maintainer, and admin roles with permissions, descriptions, and review_owner."
  )))

  access <- if (!is.null(controls) && is.list(controls$access_control)) controls$access_control else list()
  default_role <- .sak_security_value(access$default_role, "")
  access_ok <- default_role %in% role_names &&
    isTRUE(.sak_security_bool(access$deny_by_default, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_security_bool(access$least_privilege, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_security_bool(access$production_requires_authentication, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_security_bool(access$route_permission_metadata, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_security_check(
    "access_control",
    "Access control is deny-by-default and tied to route permission metadata",
    !exists || access_ok,
    if (access_ok) default_role else "",
    "Set access_control.default_role to a known role and enable deny_by_default, least_privilege, production_requires_authentication, and route_permission_metadata."
  )))

  session <- if (!is.null(controls) && is.list(controls$session)) controls$session else list()
  idle_timeout <- .sak_security_number(session$idle_timeout_minutes, 0)
  absolute_timeout <- .sak_security_number(session$absolute_timeout_hours, 0)
  session_events <- .sak_security_vector(session$audit_session_events)
  session_ok <- idle_timeout >= 5 && idle_timeout <= 60 &&
    absolute_timeout >= 1 &&
    absolute_timeout * 60 >= idle_timeout &&
    isTRUE(.sak_security_bool(session$secure_cookies, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_security_bool(session$csrf_protection, default = FALSE, missing = FALSE)) &&
    length(session_events) >= 2
  checks <- c(checks, list(.sak_security_check(
    "session",
    "Session hardening defines timeouts, secure cookies, CSRF, and audit events",
    !exists || session_ok,
    if (session_ok) paste0(idle_timeout, "m idle / ", absolute_timeout, "h absolute") else "",
    "Define session idle and absolute timeouts, secure_cookies, csrf_protection, and at least two audit_session_events."
  )))

  secrets <- if (!is.null(controls) && is.list(controls$secrets)) controls$secrets else list()
  required_env <- .sak_security_vector(secrets$required_env)
  secrets_ok <- all(nzchar(c(
    .sak_security_value(secrets$storage, ""),
    .sak_security_value(secrets$rotation_cadence, ""),
    .sak_security_value(secrets$scanning, "")
  ))) &&
    !isTRUE(.sak_security_bool(secrets$committed_values_allowed, default = TRUE, missing = TRUE)) &&
    length(required_env) >= 2
  checks <- c(checks, list(.sak_security_check(
    "secrets",
    "Secret handling forbids committed values and defines rotation plus scanning",
    !exists || secrets_ok,
    if (secrets_ok) .sak_security_value(secrets$rotation_cadence, "") else "",
    "Define secrets.storage, rotation_cadence, scanning, at least two required_env entries, and committed_values_allowed: false."
  )))

  audit <- if (!is.null(controls) && is.list(controls$audit)) controls$audit else list()
  audit_events <- .sak_security_vector(audit$required_events)
  audit_ok <- all(nzchar(c(
    .sak_security_value(audit$path, ""),
    .sak_security_value(audit$retention, ""),
    .sak_security_value(audit$tamper_evidence, "")
  ))) &&
    length(audit_events) >= 3 &&
    "authorization_denied" %in% audit_events
  checks <- c(checks, list(.sak_security_check(
    "audit",
    "Audit trail defines required events, retention, and tamper-evidence handling",
    !exists || audit_ok,
    if (audit_ok) paste(audit_events, collapse = ", ") else "",
    "Define audit.path, retention, tamper_evidence, and at least three required_events including authorization_denied."
  )))

  review <- if (!is.null(controls) && is.list(controls$review)) controls$review else list()
  threat_model <- .sak_security_value(review$threat_model, "")
  review_ok <- all(nzchar(c(
    .sak_security_value(review$owner, ""),
    .sak_security_value(review$cadence, ""),
    .sak_security_value(review$incident_contact, "")
  ))) &&
    threat_model %in% c("required", "completed")
  checks <- c(checks, list(.sak_security_check(
    "review",
    "Security owner, review cadence, incident contact, and threat-model decision are defined",
    !exists || review_ok,
    if (review_ok) paste(.sak_security_value(review$owner, ""), threat_model, sep = " / ") else "",
    "Define review.owner, cadence, incident_contact, and threat_model as required or completed."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      controls = controls
    ),
    class = "shinyappkit_security_validation"
  )
}

#' @export
print.shinyappkit_security_validation <- function(x, ...) {
  cat("ShinyAppKit Security Controls Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold ShinyAppKit Security Controls
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing security controls file.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_security_controls <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "security", "shinyappkit-security.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  controls <- list(
    schema_version = "shinyappkit.security.v1",
    app = app_name,
    identity_provider = list(
      type = "enterprise_sso",
      provider = "Azure AD, Okta, Keycloak, or SAML/OIDC gateway",
      required = TRUE,
      mfa = TRUE,
      session_claims = c("user_id", "email", "display_name", "roles")
    ),
    roles = list(
      viewer = list(
        description = "Can view approved app screens and non-sensitive operational status.",
        permissions = c("app:read", "data:read", "export:read"),
        review_owner = "Application Owner"
      ),
      operator = list(
        description = "Can run governed workflows and acknowledge incidents.",
        permissions = c("app:read", "data:read", "workflow:execute", "incident:acknowledge"),
        review_owner = "Operations Owner"
      ),
      maintainer = list(
        description = "Can maintain app configuration, release evidence, and operational runbooks.",
        permissions = c("app:*", "workflow:*", "incident:*", "release:*"),
        review_owner = "Platform Owner"
      ),
      admin = list(
        description = "Can administer roles, regulated settings, and emergency access.",
        permissions = c("*"),
        review_owner = "Security Owner"
      )
    ),
    access_control = list(
      default_role = "viewer",
      deny_by_default = TRUE,
      least_privilege = TRUE,
      production_requires_authentication = TRUE,
      route_permission_metadata = TRUE
    ),
    session = list(
      idle_timeout_minutes = 30,
      absolute_timeout_hours = 8,
      secure_cookies = TRUE,
      csrf_protection = TRUE,
      audit_session_events = c("session_start", "session_end", "role_switch")
    ),
    secrets = list(
      storage = "deployment secret store or enterprise vault",
      committed_values_allowed = FALSE,
      rotation_cadence = "quarterly",
      required_env = c("APP_ENV", "SHINYAPPKIT_AUDIT_LOG", "SHINYAPPKIT_AUTH_PROVIDER"),
      scanning = "CI secret scan before merge and release"
    ),
    audit = list(
      path = "logs/audit.jsonl",
      required_events = c("authorization_denied", "data_access", "export_request", "admin_action"),
      retention = "P90D",
      tamper_evidence = "archive audit JSONL to immutable storage during release evidence collection"
    ),
    review = list(
      owner = "Security Owner",
      cadence = "quarterly",
      incident_contact = "Security Operations",
      threat_model = "required"
    )
  )

  yaml::write_yaml(controls, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_security_controls <- function(controls) {
  if (inherits(controls, "shinyappkit_security_controls")) return(controls)
  if (is.character(controls) && length(controls) == 1L) return(shinyappkit_security_controls(controls))
  stop("`controls` must be created with shinyappkit_security_controls().", call. = FALSE)
}

.sak_security_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "security", "shinyappkit-security.yml"))
  path
}

.sak_security_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_security_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_security_role_names <- function(roles) {
  if (!is.list(roles) || length(roles) == 0) return(character(0))
  role_names <- names(roles)
  if (is.null(role_names) || any(!nzchar(role_names))) {
    role_names <- paste0("role_", seq_along(roles))
  }
  role_names
}

.sak_security_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_security_number <- function(...) {
  values <- list(...)
  for (value in values) {
    if (is.null(value) || length(value) == 0) next
    out <- suppressWarnings(as.numeric(value[[1]]))
    if (!is.na(out)) return(out)
  }
  NA_real_
}

.sak_security_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_security_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
