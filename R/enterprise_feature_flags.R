# Enterprise feature-flag and rollout helpers for ShinyAppKit applications.

#' Create a ShinyAppKit Feature-Flag Registry
#'
#' @description
#' Creates a feature-flag registry from a YAML file or named list. Feature flags
#' can be scoped by environment, role, and deterministic rollout percentage so
#' production screens can be released gradually without code edits.
#'
#' @param flags Path to a YAML file, a named list of feature definitions, or
#'   `NULL` to read `config/feature-flags.yml` from the working directory.
#' @param environment Character scalar. Current runtime environment.
#' @param default_enabled Logical. Default enabled state for features that omit
#'   an explicit `enabled` value.
#'
#' @return A list with class `shinyappkit_feature_flags`.
#' @export
shinyappkit_feature_flags <- function(
    flags = NULL,
    environment = Sys.getenv("APP_ENV", "default"),
    default_enabled = FALSE
) {
  source <- ""
  raw <- flags

  if (is.null(flags)) {
    source <- normalizePath(file.path(getwd(), "config", "feature-flags.yml"), winslash = "/", mustWork = FALSE)
    if (file.exists(source)) {
      raw <- yaml::read_yaml(source)
    } else {
      raw <- list(schema_version = "shinyappkit.features.v1", features = list())
    }
  } else if (is.character(flags) && length(flags) == 1L && nzchar(flags) && file.exists(flags)) {
    source <- normalizePath(flags, winslash = "/", mustWork = TRUE)
    raw <- yaml::read_yaml(source)
  }

  if (!is.list(raw)) {
    stop("`flags` must be NULL, a YAML file path, or a named list.", call. = FALSE)
  }

  schema_version <- .sak_feature_value(raw$schema_version, "shinyappkit.features.v1")
  features <- if (!is.null(raw$features)) raw$features else raw
  if (!is.list(features)) {
    stop("Feature definitions must be a named list.", call. = FALSE)
  }

  feature_names <- names(features)
  if (length(features) > 0 && (is.null(feature_names) || any(!nzchar(feature_names)))) {
    stop("Feature definitions must be named.", call. = FALSE)
  }

  records <- lapply(feature_names, function(name) {
    .sak_feature_record(name, features[[name]], default_enabled = default_enabled)
  })

  summary <- if (length(records) == 0) {
    .sak_feature_empty_summary()
  } else {
    do.call(rbind, records)
  }
  rownames(summary) <- NULL

  structure(
    list(
      schema_version = schema_version,
      source = source,
      environment = .sak_feature_env(environment),
      features = features,
      summary = summary
    ),
    class = "shinyappkit_feature_flags"
  )
}

#' @export
print.shinyappkit_feature_flags <- function(x, ...) {
  cat("ShinyAppKit Feature Flags\n")
  cat("Environment: ", x$environment, "\n", sep = "")
  cat("Features: ", nrow(x$summary), "\n", sep = "")
  if (nrow(x$summary) > 0) {
    enabled <- x$summary$name[x$summary$enabled]
    cat("Enabled by default: ", paste(enabled, collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}

#' Check Whether a Feature Is Enabled
#'
#' @param registry A registry from `shinyappkit_feature_flags()`.
#' @param feature Character scalar. Feature name.
#' @param environment Optional current environment. Defaults to the registry
#'   environment.
#' @param role Optional user role or roles.
#' @param actor Optional user identifier for deterministic percentage rollouts.
#' @param default Logical value returned for unknown features.
#'
#' @return Logical scalar.
#' @export
shinyappkit_feature_enabled <- function(
    registry,
    feature,
    environment = NULL,
    role = NULL,
    actor = NULL,
    default = FALSE
) {
  registry <- .sak_as_feature_registry(registry)
  feature <- .sak_feature_name(feature)
  row <- match(feature, registry$summary$name)
  if (is.na(row)) return(isTRUE(default))

  record <- registry$summary[row, , drop = FALSE]
  if (!isTRUE(record$enabled[[1]])) return(FALSE)

  env <- .sak_feature_env(if (is.null(environment)) registry$environment else environment)
  environments <- .sak_feature_split(record$environments[[1]])
  if (length(environments) > 0 && !"*" %in% environments && !env %in% environments) return(FALSE)

  roles <- .sak_feature_split(record$roles[[1]])
  if (length(roles) > 0 && !"*" %in% roles) {
    role <- unique(as.character(role))
    role <- role[nzchar(role)]
    if (length(role) == 0 || !any(role %in% roles)) return(FALSE)
  }

  rollout <- record$rollout[[1]]
  if (rollout >= 100) return(TRUE)
  if (rollout <= 0) return(FALSE)

  actor <- .sak_feature_actor(actor)
  if (!nzchar(actor)) return(FALSE)
  .sak_feature_bucket(paste(feature, actor, sep = ":")) <= rollout
}

#' Gate Shiny UI by Feature Flag
#'
#' @param registry A registry from `shinyappkit_feature_flags()`.
#' @param feature Character scalar. Feature name.
#' @param ... Shiny UI content rendered when the feature is enabled.
#' @param fallback Optional Shiny UI content rendered when disabled.
#' @param environment Optional current environment.
#' @param role Optional user role or roles.
#' @param actor Optional actor identifier for deterministic rollout.
#'
#' @return A Shiny tag list.
#' @export
shinyappkit_feature_gate <- function(
    registry,
    feature,
    ...,
    fallback = NULL,
    environment = NULL,
    role = NULL,
    actor = NULL
) {
  if (shinyappkit_feature_enabled(registry, feature, environment = environment, role = role, actor = actor)) {
    return(shiny::tagList(...))
  }

  shiny::tagList(fallback)
}

#' Validate Feature-Flag Configuration
#'
#' @param path Character scalar. Project root or feature-flag YAML file.
#'
#' @return A list with class `shinyappkit_feature_flag_validation`.
#' @export
validate_feature_flags <- function(path = getwd()) {
  file <- .sak_feature_config_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_feature_check(
    "file",
    "Feature flag YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate config/feature-flags.yml with use_feature_flags()."
  )))

  registry <- NULL
  parse_error <- NULL
  if (exists) {
    registry <- tryCatch(shinyappkit_feature_flags(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_feature_check(
    "parse",
    "Feature flag YAML is readable",
    !exists || !is.null(registry),
    if (!is.null(registry)) registry$schema_version else "",
    .sak_feature_value(parse_error, "Fix config/feature-flags.yml so it can be parsed.")
  )))

  has_schema <- !is.null(registry) && identical(registry$schema_version, "shinyappkit.features.v1")
  checks <- c(checks, list(.sak_feature_check(
    "schema",
    "Feature flag schema is current",
    !exists || has_schema,
    if (!is.null(registry)) registry$schema_version else "",
    "Use schema_version shinyappkit.features.v1."
  )))

  has_features <- !is.null(registry) && nrow(registry$summary) > 0
  checks <- c(checks, list(.sak_feature_check(
    "features",
    "At least one feature is defined",
    !exists || has_features,
    if (has_features) paste(registry$summary$name, collapse = ", ") else "",
    "Define at least one feature flag with enabled, stage, and rollout metadata."
  )))

  valid_rollouts <- !is.null(registry) && all(registry$summary$rollout >= 0 & registry$summary$rollout <= 100)
  checks <- c(checks, list(.sak_feature_check(
    "rollout",
    "Rollout percentages are between 0 and 100",
    !exists || valid_rollouts,
    if (!is.null(registry)) paste(registry$summary$rollout, collapse = ", ") else "",
    "Keep rollout values in the inclusive range 0..100."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      registry = registry
    ),
    class = "shinyappkit_feature_flag_validation"
  )
}

#' @export
print.shinyappkit_feature_flag_validation <- function(x, ...) {
  cat("ShinyAppKit Feature Flag Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold Feature Flags
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing feature-flag file.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_feature_flags <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "config", "feature-flags.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  config <- list(
    schema_version = "shinyappkit.features.v1",
    app = app_name,
    features = list(
      operations_route = list(
        enabled = TRUE,
        description = "Expose the operations health screen in generated ShinyAppKit apps.",
        stage = "stable",
        environments = c("default", "quality", "production"),
        roles = c("operator", "maintainer", "admin"),
        rollout = 100
      ),
      experimental_workflow = list(
        enabled = FALSE,
        description = "Reserved rollout lane for upcoming workflow screens.",
        stage = "experimental",
        environments = c("quality"),
        roles = c("maintainer", "admin"),
        rollout = 0
      )
    )
  )

  yaml::write_yaml(config, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_feature_record <- function(name, definition, default_enabled) {
  if (!is.list(definition)) definition <- list(enabled = definition)

  stage <- .sak_feature_value(definition$stage, "stable")
  allowed_stages <- c("stable", "beta", "experimental", "internal", "deprecated")
  if (!stage %in% allowed_stages) {
    stop("Invalid stage for feature `", name, "`: ", stage, call. = FALSE)
  }

  rollout <- .sak_feature_number(definition$rollout, definition$rollout_percent, default = 100)
  if (!is.finite(rollout) || rollout < 0 || rollout > 100) {
    stop("Rollout for feature `", name, "` must be between 0 and 100.", call. = FALSE)
  }

  data.frame(
    name = .sak_feature_name(name),
    enabled = .sak_feature_bool(definition$enabled, default = default_enabled),
    description = .sak_feature_value(definition$description, ""),
    stage = stage,
    environments = paste(.sak_feature_vector(definition$environments), collapse = ","),
    roles = paste(.sak_feature_vector(definition$roles), collapse = ","),
    rollout = rollout,
    owner = .sak_feature_value(definition$owner, ""),
    expires = .sak_feature_value(definition$expires, ""),
    stringsAsFactors = FALSE
  )
}

.sak_feature_empty_summary <- function() {
  data.frame(
    name = character(0),
    enabled = logical(0),
    description = character(0),
    stage = character(0),
    environments = character(0),
    roles = character(0),
    rollout = numeric(0),
    owner = character(0),
    expires = character(0),
    stringsAsFactors = FALSE
  )
}

.sak_as_feature_registry <- function(registry) {
  if (inherits(registry, "shinyappkit_feature_flags")) return(registry)
  shinyappkit_feature_flags(registry)
}

.sak_feature_config_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "config", "feature-flags.yml"))
  path
}

.sak_feature_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_feature_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_feature_name <- function(feature) {
  feature <- trimws(as.character(feature[[1]]))
  feature <- gsub("[^A-Za-z0-9_.:-]+", "_", feature)
  feature <- gsub("^_+|_+$", "", feature)
  if (!nzchar(feature)) stop("Feature name must be non-empty.", call. = FALSE)
  feature
}

.sak_feature_env <- function(environment) {
  environment <- .sak_feature_value(environment, "default")
  if (!nzchar(environment)) "default" else environment
}

.sak_feature_actor <- function(actor) {
  .sak_feature_value(actor, "")
}

.sak_feature_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}

.sak_feature_bool <- function(value, default = FALSE) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(isTRUE(default))
  if (is.logical(value)) return(isTRUE(value[[1]]))
  tolower(as.character(value[[1]])) %in% c("true", "yes", "1", "enabled", "on")
}

.sak_feature_number <- function(value, alternate = NULL, default = 0) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) value <- alternate
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(default)
  as.numeric(value[[1]])
}

.sak_feature_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  value <- unlist(value, use.names = FALSE)
  value <- trimws(as.character(value))
  unique(value[nzchar(value)])
}

.sak_feature_split <- function(value) {
  if (is.null(value) || length(value) == 0 || !nzchar(value[[1]])) return(character(0))
  parts <- unlist(strsplit(value[[1]], ",", fixed = TRUE), use.names = FALSE)
  parts <- trimws(parts)
  unique(parts[nzchar(parts)])
}

.sak_feature_bucket <- function(value) {
  bytes <- as.integer(charToRaw(enc2utf8(value)))
  (sum(bytes) %% 100) + 1
}
