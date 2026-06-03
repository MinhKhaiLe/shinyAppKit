# Enterprise dependency inventory and supply-chain evidence for ShinyAppKit.

#' Build a ShinyAppKit Dependency Inventory
#'
#' @description
#' Creates a YAML dependency inventory from DESCRIPTION metadata. The inventory
#' is intentionally lightweight and offline-friendly: it records dependency
#' type, declared version requirement, installed version, license metadata, and
#' whether a lockfile is present.
#'
#' @param path Character scalar. Project root.
#' @param output Character scalar. Target YAML path.
#' @param include_suggests Logical. Include Suggests dependencies.
#' @param overwrite Logical. Overwrite an existing inventory file.
#'
#' @return A list with class `shinyappkit_dependency_inventory`.
#' @export
build_dependency_inventory <- function(
    path = getwd(),
    output = file.path(path, "compliance", "shinyappkit-dependencies.yml"),
    include_suggests = TRUE,
    overwrite = TRUE
) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  desc_file <- file.path(root, "DESCRIPTION")
  if (!file.exists(desc_file)) {
    stop("DESCRIPTION not found: ", desc_file, call. = FALSE)
  }

  output <- normalizePath(output, winslash = "/", mustWork = FALSE)
  if (file.exists(output) && !isTRUE(overwrite)) {
    stop("Dependency inventory already exists: ", output, call. = FALSE)
  }
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)

  d <- desc::description$new(file = desc_file)
  deps <- .sak_dep_description_deps(d, include_suggests = include_suggests)
  inventory <- list(
    schema_version = "shinyappkit.dependencies.v1",
    generated_at = .sak_dep_timestamp(),
    project = list(
      package = .sak_dep_desc_get(d, "Package"),
      title = .sak_dep_desc_get(d, "Title"),
      version = .sak_dep_desc_get(d, "Version"),
      license = .sak_dep_desc_get(d, "License")
    ),
    source = list(
      description = "DESCRIPTION",
      lockfile = if (file.exists(file.path(root, "renv.lock"))) "renv.lock" else "",
      lockfile_present = file.exists(file.path(root, "renv.lock"))
    ),
    dependencies = .sak_dep_records(deps)
  )

  yaml::write_yaml(inventory, output)

  out <- structure(
    list(
      path = root,
      file = normalizePath(output, winslash = "/", mustWork = TRUE),
      inventory = inventory,
      dependencies = deps,
      validation = validate_dependency_inventory(output)
    ),
    class = "shinyappkit_dependency_inventory"
  )

  invisible(out)
}

#' @export
print.shinyappkit_dependency_inventory <- function(x, ...) {
  cat("ShinyAppKit Dependency Inventory\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("File: ", x$file, "\n", sep = "")
  cat("Dependencies: ", nrow(x$dependencies), "\n", sep = "")
  cat("Validation: ", if (isTRUE(x$validation$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Read a Dependency Inventory
#'
#' @param path Character scalar. Project root or dependency inventory YAML path.
#'
#' @return A list parsed from YAML.
#' @export
read_dependency_inventory <- function(path = getwd()) {
  file <- .sak_dep_inventory_path(path)
  if (!file.exists(file)) {
    stop("Dependency inventory not found: ", file, call. = FALSE)
  }
  yaml::read_yaml(file)
}

#' Validate a Dependency Inventory
#'
#' @param path Character scalar. Project root or dependency inventory YAML path.
#'
#' @return A list with class `shinyappkit_dependency_inventory_validation`.
#' @export
validate_dependency_inventory <- function(path = getwd()) {
  file <- .sak_dep_inventory_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_dep_check(
    "file",
    "Dependency inventory YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate compliance/shinyappkit-dependencies.yml with build_dependency_inventory()."
  )))

  inventory <- NULL
  parse_error <- NULL
  if (exists) {
    inventory <- tryCatch(read_dependency_inventory(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_dep_check(
    "parse",
    "Dependency inventory YAML is readable",
    !exists || !is.null(inventory),
    if (!is.null(inventory)) .sak_dep_value(inventory$schema_version, "") else "",
    .sak_dep_value(parse_error, "Fix compliance/shinyappkit-dependencies.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(inventory) && identical(.sak_dep_value(inventory$schema_version, ""), "shinyappkit.dependencies.v1")
  checks <- c(checks, list(.sak_dep_check(
    "schema",
    "Dependency inventory schema is current",
    !exists || schema_ok,
    if (!is.null(inventory)) .sak_dep_value(inventory$schema_version, "") else "",
    "Use schema_version shinyappkit.dependencies.v1."
  )))

  project <- if (!is.null(inventory) && is.list(inventory$project)) inventory$project else list()
  project_ok <- all(nzchar(c(
    .sak_dep_value(project$package, ""),
    .sak_dep_value(project$version, ""),
    .sak_dep_value(project$license, "")
  )))
  checks <- c(checks, list(.sak_dep_check(
    "project",
    "Project package, version, and license are captured",
    !exists || project_ok,
    if (project_ok) paste(project$package, project$version, sep = " ") else "",
    "Capture project package, version, and license in the dependency inventory."
  )))

  deps <- if (!is.null(inventory) && is.list(inventory$dependencies)) inventory$dependencies else list()
  dep_names <- vapply(deps, function(dep) .sak_dep_value(dep$package, ""), character(1))
  has_deps <- length(deps) > 0 && all(nzchar(dep_names))
  checks <- c(checks, list(.sak_dep_check(
    "dependencies",
    "Dependency entries are present",
    !exists || has_deps,
    if (has_deps) paste(dep_names, collapse = ", ") else "",
    "Record DESCRIPTION dependencies with package, type, and version metadata."
  )))

  required <- c("shiny", "box", "bslib")
  has_required <- all(required %in% dep_names)
  checks <- c(checks, list(.sak_dep_check(
    "required_framework_deps",
    "Shiny, box, and bslib dependencies are inventoried",
    !exists || has_required,
    paste(intersect(required, dep_names), collapse = ", "),
    "Ensure shiny, box, and bslib are explicit dependencies and rebuild the inventory."
  )))

  metadata_ok <- length(deps) > 0 && all(vapply(deps, function(dep) {
    nzchar(.sak_dep_value(dep$type, "")) &&
      nzchar(.sak_dep_value(dep$status, ""))
  }, logical(1)))
  checks <- c(checks, list(.sak_dep_check(
    "metadata",
    "Dependency type and install status are captured",
    !exists || metadata_ok,
    if (metadata_ok) "type/status metadata" else "",
    "Rebuild the inventory so each dependency includes type and status."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      inventory = inventory
    ),
    class = "shinyappkit_dependency_inventory_validation"
  )
}

#' @export
print.shinyappkit_dependency_inventory_validation <- function(x, ...) {
  cat("ShinyAppKit Dependency Inventory Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a Dependency Inventory
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. Reserved for consistency with other stack
#'   scaffold helpers.
#' @param overwrite Logical. Overwrite an existing inventory.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_dependency_inventory <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  target <- normalizePath(file.path(root, "compliance", "shinyappkit-dependencies.yml"), winslash = "/", mustWork = FALSE)
  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  inventory <- build_dependency_inventory(root, output = target, overwrite = TRUE)
  invisible(data.frame(path = inventory$file, action = if (file.exists(inventory$file)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_dep_description_deps <- function(description, include_suggests = TRUE) {
  deps <- tryCatch(description$get_deps(), error = function(e) data.frame())
  if (!is.data.frame(deps) || nrow(deps) == 0) {
    return(.sak_dep_empty())
  }

  deps <- deps[deps$package != "R", , drop = FALSE]
  types <- c("Depends", "Imports")
  if (isTRUE(include_suggests)) types <- c(types, "Suggests")
  deps <- deps[deps$type %in% types, , drop = FALSE]
  if (nrow(deps) == 0) return(.sak_dep_empty())

  rows <- lapply(seq_len(nrow(deps)), function(i) {
    package <- as.character(deps$package[[i]])
    metadata <- .sak_dep_package_metadata(package)
    data.frame(
      package = package,
      type = as.character(deps$type[[i]]),
      requirement = .sak_dep_requirement(deps[i, , drop = FALSE]),
      installed_version = metadata$version,
      license = metadata$license,
      status = if (nzchar(metadata$version)) "installed" else "missing",
      source = if (nzchar(metadata$version)) "installed package metadata" else "DESCRIPTION only",
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  out <- out[order(out$type, out$package), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.sak_dep_empty <- function() {
  data.frame(
    package = character(0),
    type = character(0),
    requirement = character(0),
    installed_version = character(0),
    license = character(0),
    status = character(0),
    source = character(0),
    stringsAsFactors = FALSE
  )
}

.sak_dep_package_metadata <- function(package) {
  desc <- tryCatch(
    utils::packageDescription(package, fields = c("Version", "License")),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(desc) || identical(desc, NA)) {
    return(list(version = "", license = ""))
  }

  list(
    version = .sak_dep_value(desc[["Version"]], ""),
    license = .sak_dep_value(desc[["License"]], "")
  )
}

.sak_dep_requirement <- function(row) {
  version <- if ("version" %in% names(row)) .sak_dep_value(row$version, "") else ""
  compare <- if ("compare" %in% names(row)) .sak_dep_value(row$compare, "") else ""
  if (nzchar(version) && nzchar(compare)) return(paste(compare, version))
  if (nzchar(version)) return(version)
  ""
}

.sak_dep_records <- function(data) {
  if (!is.data.frame(data) || nrow(data) == 0) return(list())
  rows <- vector("list", nrow(data))
  for (i in seq_len(nrow(data))) {
    rows[[i]] <- as.list(data[i, , drop = FALSE])
    rows[[i]] <- lapply(rows[[i]], function(value) {
      if (length(value) == 0 || is.na(value[[1]])) "" else value[[1]]
    })
  }
  rows
}

.sak_dep_inventory_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "compliance", "shinyappkit-dependencies.yml"))
  path
}

.sak_dep_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_dep_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_dep_desc_get <- function(description, field) {
  value <- tryCatch(description$get(field), error = function(e) "")
  .sak_dep_value(value, "")
}

.sak_dep_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}

.sak_dep_timestamp <- function() {
  paste0(format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3"), "Z")
}
