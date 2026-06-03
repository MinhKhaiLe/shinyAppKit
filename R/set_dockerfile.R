#' Generate Dockerfile and copy Oracle configuration
#'
#' Copies a Dockerfile template into the project and replaces placeholders with
#' values derived from `DESCRIPTION` and the local Git remote configuration.
#' Optionally copies `tnsnames.ora` into the project root for Oracle connectivity
#' inside the container.
#'
#' Placeholders resolved in the template:
#' - `{{APP_NAME}}`
#' - `{{APP_NAME_LOWER_CASE}}`
#' - `{{APP_DESCRIPTION}}`
#' - `{{DATA_RIGHTS}}`
#' - `{{APP_REPO}}` (derived from `git remote origin` when available)
#'
#' @param path Character scalar. Project root directory containing `DESCRIPTION`.
#' @param data_rights Integer. UNIX permission value for container data directories.
#'
#' @return No return value. Writes `Dockerfile` and copies `tnsnames.ora` if available.
#' @keywords internal
#' @noRd
set_dockerfile <- function(path = getwd(), data_rights = 755) {
  box::use(
    desc[description]
  )

  stopifnot(is.character(path), length(path) == 1L, nzchar(path))
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)

  # ..................................................................................
  # 1) Read application metadata from DESCRIPTION (source of truth)
  # ..................................................................................
  description_file <- file.path(path, "DESCRIPTION")
  if (!file.exists(description_file)) {
    stop("Create a DESCRIPTION file first using 'set_description()'.", call. = FALSE)
  }

  d <- desc::description$new(file = description_file)
  app_name <- d$get("Package")
  if (!nzchar(app_name)) stop("DESCRIPTION has no Package field.", call. = FALSE)

  app_description <- d$get("Description")
  if (!nzchar(app_description)) app_description <- ""

  # ..................................................................................
  # 2) Read Dockerfile template (package-owned)
  # ..................................................................................
  template_file <- system.file("templates", "Dockerfile_template", package = "shinyAppKit")
  if (!file.exists(template_file)) {
    stop("Dockerfile template not found in the shinyAppKit package.", call. = FALSE)
  }

  dockerfile_content <- readLines(template_file, warn = FALSE)

  # ..................................................................................
  # 3) Resolve APP_REPO from Git (best-effort)
  # ..................................................................................
  app_repo <- .normalize_repo_url(.resolve_git_remote())

  if (is.na(app_repo)) {
    message(
      "Dockerfile generation notice: Could not resolve Git remote origin URL.\n",
      "Please replace '{{APP_REPO}}' manually in the Dockerfile."
    )
    # Keep placeholder visible so the missing value is obvious.
    app_repo <- "{{APP_REPO}}"
  }

  # ..................................................................................
  # 4) Replace placeholders
  # ..................................................................................
  dockerfile_content <- gsub("\\{\\{APP_NAME\\}\\}", app_name, dockerfile_content)
  dockerfile_content <- gsub("\\{\\{APP_NAME_LOWER_CASE\\}\\}", tolower(app_name), dockerfile_content)
  dockerfile_content <- gsub("\\{\\{APP_DESCRIPTION\\}\\}", app_description, dockerfile_content)
  dockerfile_content <- gsub("\\{\\{DATA_RIGHTS\\}\\}", as.character(as.integer(data_rights)), dockerfile_content)
  dockerfile_content <- gsub("\\{\\{APP_REPO\\}\\}", app_repo, dockerfile_content)

  # ..................................................................................
  # 5) Write Dockerfile
  # ..................................................................................
  output_file <- file.path(path, "Dockerfile")
  writeLines(dockerfile_content, output_file, useBytes = TRUE)
  message("[OK] Dockerfile created at: ", output_file)

  # ..................................................................................
  # 6) Copy Oracle `tnsnames.ora` (optional)
  # ..................................................................................
  tns_source <- system.file("www", "tnsnames.ora", package = "shinyAppKit")
  if (!file.exists(tns_source)) {
    warning("Warning: Could not find 'tnsnames.ora' in package under inst/www/. Skipped copying.", call. = FALSE)
    return(invisible(NULL))
  }

  ok <- file.copy(from = tns_source, to = file.path(path, "tnsnames.ora"), overwrite = TRUE)
  if (isTRUE(ok)) {
    message("Folder: tnsnames.ora copied to: ", file.path(path, "tnsnames.ora"))
  } else {
    warning("Warning: Failed to copy tnsnames.ora to project root.", call. = FALSE)
  }

  invisible(NULL)
}
