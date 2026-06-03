# Runtime governance helpers for ShinyAppKit applications.

#' Create a ShinyAppKit Runtime Policy
#'
#' @description
#' Defines role-based permissions for a production Shiny application. Policies
#' are intentionally small R objects so they can be stored in app config, tested
#' in unit tests, and used in server logic without a dedicated authorization
#' service.
#'
#' @param roles Named list. Each name is a role and each value is a character
#'   vector of permissions such as `"app:read"`, `"data:*"`, or `"*"`.
#' @param default_role Character scalar. Role used when no user role is known.
#' @param require_authenticated_user Logical. Whether production flows require
#'   an authenticated user.
#'
#' @return A list with class `shinyappkit_runtime_policy`.
#' @export
#'
#' @examples
#' policy <- shinyappkit_policy()
#' shinyappkit_can(policy, "operator", "read", "app")
shinyappkit_policy <- function(
    roles = NULL,
    default_role = "viewer",
    require_authenticated_user = TRUE
) {
  if (is.null(roles)) {
    roles <- list(
      viewer = c("app:read", "data:read", "export:read"),
      operator = c("app:read", "data:read", "export:read", "workflow:execute", "incident:acknowledge"),
      maintainer = c("app:*", "data:*", "workflow:*", "incident:*", "release:*"),
      admin = "*"
    )
  }

  if (!is.list(roles) || is.null(names(roles)) || any(!nzchar(names(roles)))) {
    stop("`roles` must be a named list of role permissions.", call. = FALSE)
  }

  roles <- lapply(roles, function(permissions) {
    permissions <- unique(as.character(permissions))
    permissions[nzchar(permissions)]
  })

  structure(
    list(
      roles = roles,
      default_role = as.character(default_role[[1]]),
      require_authenticated_user = isTRUE(require_authenticated_user)
    ),
    class = "shinyappkit_runtime_policy"
  )
}

#' @export
print.shinyappkit_runtime_policy <- function(x, ...) {
  cat("ShinyAppKit Runtime Policy\n")
  cat("Default role: ", x$default_role, "\n", sep = "")
  cat("Authenticated user required: ", if (isTRUE(x$require_authenticated_user)) "yes" else "no", "\n", sep = "")
  cat("Roles: ", paste(names(x$roles), collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' Check a ShinyAppKit Runtime Permission
#'
#' @param policy A policy from `shinyappkit_policy()`.
#' @param role Character vector of user roles.
#' @param action Character scalar. Permission action, for example `"read"` or
#'   `"execute"`.
#' @param resource Character scalar. Permission resource, for example `"app"` or
#'   `"data"`.
#'
#' @return Logical scalar.
#' @export
shinyappkit_can <- function(policy, role = NULL, action, resource = "app") {
  policy <- .sak_as_policy(policy)
  role <- .sak_policy_roles(policy, role)
  requested <- paste0(resource, ":", action)
  resource_wildcard <- paste0(resource, ":*")

  any(vapply(role, function(single_role) {
    permissions <- policy$roles[[single_role]]
    if (is.null(permissions)) return(FALSE)
    any(permissions %in% c("*", requested, resource_wildcard, action))
  }, logical(1)))
}

#' Assert a ShinyAppKit Runtime Permission
#'
#' @description
#' Fails fast when a role cannot perform an action. Optionally writes a failed
#' authorization event to a ShinyAppKit audit log.
#'
#' @param policy A policy from `shinyappkit_policy()`.
#' @param role Character vector of user roles.
#' @param action Character scalar. Permission action.
#' @param resource Character scalar. Permission resource.
#' @param actor Optional user identifier for audit events.
#' @param audit_path Optional JSONL audit log path.
#'
#' @return Invisibly returns `TRUE` when the permission is allowed.
#' @export
shinyappkit_assert_can <- function(
    policy,
    role = NULL,
    action,
    resource = "app",
    actor = NULL,
    audit_path = NULL
) {
  allowed <- shinyappkit_can(policy, role = role, action = action, resource = resource)
  if (isTRUE(allowed)) return(invisible(TRUE))

  shinyappkit_audit_event(
    event = "authorization_denied",
    actor = actor,
    role = role,
    action = action,
    resource = resource,
    outcome = "failure",
    metadata = list(reason = "permission_denied"),
    path = audit_path
  )

  stop(
    "Role is not allowed to perform `",
    resource,
    ":",
    action,
    "`.",
    call. = FALSE
  )
}

#' Create a ShinyAppKit Audit Event
#'
#' @description
#' Creates a structured audit event and optionally appends it as JSON Lines.
#' JSONL works well for Shiny apps because events can be streamed, tailed, and
#' archived without needing a database during early production adoption.
#'
#' @param event Character scalar. Event name.
#' @param actor Optional user identifier.
#' @param role Optional role or roles.
#' @param action Optional audited action. Defaults to `event`.
#' @param resource Optional audited resource. Defaults to `"application"`.
#' @param outcome Character scalar. One of `"success"`, `"failure"`,
#'   `"warning"`, or `"info"`.
#' @param metadata Named list with event details.
#' @param path Optional JSONL path. When provided, the event is appended.
#' @param session Optional Shiny session object.
#' @param emit_logger Logical. Also emit the JSON event through `logger`.
#'
#' @return A list with class `shinyappkit_audit_event`.
#' @export
shinyappkit_audit_event <- function(
    event,
    actor = NULL,
    role = NULL,
    action = NULL,
    resource = NULL,
    outcome = c("success", "failure", "warning", "info"),
    metadata = list(),
    path = NULL,
    session = NULL,
    emit_logger = FALSE
) {
  outcome <- match.arg(outcome)
  session_context <- .sak_session_context(session)

  record <- structure(
    list(
      schema_version = "shinyappkit.audit.v1",
      event_id = .sak_event_id(),
      timestamp = .sak_timestamp(),
      event = as.character(event[[1]]),
      actor = .sak_actor(actor, session_context),
      role = paste(.sak_role(role), collapse = ","),
      action = .sak_value_or(action, event),
      resource = .sak_value_or(resource, "application"),
      outcome = outcome,
      metadata = .sak_audit_clean(metadata),
      session = session_context
    ),
    class = "shinyappkit_audit_event"
  )

  if (!is.null(path) && length(path) == 1L && nzchar(path)) {
    .sak_append_audit_event(record, path)
  }

  if (isTRUE(emit_logger) && requireNamespace("logger", quietly = TRUE)) {
    logger::log_info(.sak_audit_json(record))
  }

  invisible(record)
}

#' @export
print.shinyappkit_audit_event <- function(x, ...) {
  cat("ShinyAppKit Audit Event\n")
  cat("Event: ", x$event, "\n", sep = "")
  cat("Actor: ", x$actor, "\n", sep = "")
  cat("Action: ", x$resource, ":", x$action, "\n", sep = "")
  cat("Outcome: ", x$outcome, "\n", sep = "")
  invisible(x)
}

#' Read a ShinyAppKit Audit Log
#'
#' @param path Character scalar. JSONL audit log path.
#' @param n Integer. Maximum number of events to return from the end of the log.
#'
#' @return A data frame with one row per audit event.
#' @export
shinyappkit_read_audit_log <- function(path, n = Inf) {
  if (!file.exists(path)) return(.sak_empty_audit_log())

  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(lines)]
  if (is.finite(n)) lines <- utils::tail(lines, n)
  if (length(lines) == 0) return(.sak_empty_audit_log())

  records <- lapply(lines, function(line) {
    tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  })
  records <- records[!vapply(records, is.null, logical(1))]
  if (length(records) == 0) return(.sak_empty_audit_log())

  out <- data.frame(
    timestamp = vapply(records, .sak_record_chr, character(1), "timestamp"),
    event_id = vapply(records, .sak_record_chr, character(1), "event_id"),
    event = vapply(records, .sak_record_chr, character(1), "event"),
    actor = vapply(records, .sak_record_chr, character(1), "actor"),
    role = vapply(records, .sak_record_chr, character(1), "role"),
    action = vapply(records, .sak_record_chr, character(1), "action"),
    resource = vapply(records, .sak_record_chr, character(1), "resource"),
    outcome = vapply(records, .sak_record_chr, character(1), "outcome"),
    metadata = vapply(records, function(record) .sak_record_json(record, "metadata"), character(1)),
    session = vapply(records, function(record) .sak_record_json(record, "session"), character(1)),
    stringsAsFactors = FALSE
  )

  out
}

.sak_as_policy <- function(policy) {
  if (inherits(policy, "shinyappkit_runtime_policy")) return(policy)
  if (is.list(policy)) return(shinyappkit_policy(roles = policy))
  stop("`policy` must be a shinyappkit_runtime_policy or named roles list.", call. = FALSE)
}

.sak_policy_roles <- function(policy, role) {
  if (is.null(role) || length(role) == 0 || all(!nzchar(as.character(role)))) {
    return(policy$default_role)
  }
  unique(as.character(role))
}

.sak_timestamp <- function(time = Sys.time()) {
  paste0(format(as.POSIXct(time, tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3"), "Z")
}

.sak_event_id <- function() {
  paste0(
    format(Sys.time(), "%Y%m%d%H%M%OS3"),
    "-",
    paste(sample(c(0:9, letters), 8, replace = TRUE), collapse = "")
  )
}

.sak_session_context <- function(session) {
  if (is.null(session)) return(list())
  list(
    token = .sak_session_field(session, "token"),
    user = .sak_session_field(session, "user"),
    client_data_url = .sak_session_client_url(session)
  )
}

.sak_session_field <- function(session, field) {
  value <- tryCatch(session[[field]], error = function(e) NULL)
  .sak_value_or(value, "")
}

.sak_session_client_url <- function(session) {
  client_data <- tryCatch(session$clientData, error = function(e) NULL)
  if (is.null(client_data)) return("")
  .sak_value_or(client_data$url_pathname, "")
}

.sak_actor <- function(actor, session_context) {
  actor <- .sak_value_or(actor, "")
  if (nzchar(actor)) return(actor)
  user <- .sak_value_or(session_context$user, "")
  if (nzchar(user)) return(user)
  .sak_value_or(Sys.info()[["user"]], "unknown")
}

.sak_role <- function(role) {
  role <- as.character(role)
  role <- role[nzchar(role)]
  if (length(role) == 0) return("unknown")
  unique(role)
}

.sak_value_or <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]]) || !nzchar(as.character(value[[1]]))) {
    return(as.character(fallback[[1]]))
  }
  as.character(value[[1]])
}

.sak_audit_clean <- function(value) {
  if (is.null(value)) return(list())
  if (inherits(value, "POSIXt")) return(.sak_timestamp(value))
  if (is.list(value)) return(lapply(value, .sak_audit_clean))
  if (is.atomic(value)) {
    if (length(value) == 0) return("")
    if (length(value) == 1) return(value[[1]])
    return(as.vector(value))
  }
  as.character(value)
}

.sak_audit_json <- function(record) {
  jsonlite::toJSON(unclass(record), auto_unbox = TRUE, null = "null", POSIXt = "ISO8601")
}

.sak_append_audit_event <- function(record, path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write(.sak_audit_json(record), file = path, append = TRUE)
}

.sak_empty_audit_log <- function() {
  data.frame(
    timestamp = character(0),
    event_id = character(0),
    event = character(0),
    actor = character(0),
    role = character(0),
    action = character(0),
    resource = character(0),
    outcome = character(0),
    metadata = character(0),
    session = character(0),
    stringsAsFactors = FALSE
  )
}

.sak_record_chr <- function(record, field) {
  .sak_value_or(record[[field]], "")
}

.sak_record_json <- function(record, field) {
  value <- record[[field]]
  if (is.null(value)) return("{}")
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null"))
}
