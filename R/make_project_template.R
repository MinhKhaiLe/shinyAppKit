#' @title Create a Project Template
#'
#' @description
#' Generates a new RStudio project with a standardized structure for Shiny apps
#' or R packages. This function creates essential directories, scripts, and
#' configuration files to streamline initial setup. It will also copy the
#' package's RStudio snippets into the user's RStudio-1.3+ snippet file.
#'
#' @param path Character. Path to the new project (must be non-empty).
#' @param title Character. Title of the project (used in DESCRIPTION).
#' @param desc Character. Brief description of the project (used in DESCRIPTION).
#' @param renv Logical. Whether to initialize renv for dependency management.
#'   Defaults to \code{TRUE}.
#' @param snippets Logical. Whether to copy the package's snippet definitions
#'   into the user's RStudio snippets file. Defaults to \code{TRUE}.
#' @return NULL. Side effect: creates directories and files under \code{path},
#'   and (optionally) updates \code{~/.config/rstudio/snippets/r.snippets}.
#'
#' @examples
#' \dontrun{
#' make_project_template(
#'   path  = "~/projects/MyNewApp",
#'   title = "MyNewApp",
#'   desc  = "An example Shiny application using shinyAppKit.",
#'   renv  = TRUE,
#'   snippets = TRUE
#' )
#' }
#'
#' @noRd
make_project_template <- function(
  path,
  title,
  desc,
  renv             = TRUE,
  snippets         = TRUE
) {
  # ----------------------------------------------------------
  # 1. Ensure a valid project path is provided; terminate if missing
  # ----------------------------------------------------------
  if (!nzchar(path)) {
    stop("You must provide a valid, non-empty 'path' for the new project.")
  }

  # ----------------------------------------------------------
  # 2. Create the base project directory using usethis::create_project
  # ----------------------------------------------------------
  if (!dir.exists(path)) {
    usethis::create_project(path, open = FALSE)
  } else {
    message("Directory ", path, " already exists; skipping create_project.")
  }

  # ----------------------------------------------------------
  # 3. Create essential subdirectories
  #    - www/: static resources (CSS, JS)
  #    - R/modules/, R/functions/, R/data/: code organization
  #    - man/: documentation files
  #    - config/: configuration files
  # ----------------------------------------------------------
  dirs <- c("www", "R/modules", "R/functions", "R/data", "man", "config")
  for (d in dirs) {
    dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  }

  # ----------------------------------------------------------
  # 4. Initialize key scripts using shinyAppKit helpers:
  #    - global.R
  #    - ui.R (bslib layout by default)
  #    - server.R (placeholder)
  #    - bug report module if applicable
  # ----------------------------------------------------------
  init_global(path = path)         # Create global.R for global settings
  add_ui_module(path = path)       # Create ui.R template
  if (exists("add_server_module", mode = "function")) {
    add_server_module(path = path)
  }
  if (exists("add_bug_module", mode = "function")) {
    add_bug_module(path = path)
  }

  # ----------------------------------------------------------
  # 5. Write DESCRIPTION file with metadata
  #    - Clean up Authors@R from usethis defaults
  #    - Use set_description() to fill fields
  # ----------------------------------------------------------
  patterns <- list(
    '\n' = '', '\\s{2,}' = ' ', '\\s*,\\s*' = ', ',
    '\\s*\\(\\s*' = '(', '\\s*\\)\\s*' = ')',
    '\\s*=\\s*' = ' = '
  )
  init_authors <- usethis::use_description_defaults()$`Authors@R`
  clean_authors <- Reduce(
    function(x, key) gsub(key, patterns[[key]], x),
    names(patterns), init = init_authors
  )

  set_description(
    repo_name   = basename(path),
    title       = title,
    description = desc,
    app         = FALSE,
    path        = path,
    authors     = clean_authors
  )

  # Add ByteCompile=no to DESCRIPTION
  desc_obj <- desc::desc(file = file.path(path, "DESCRIPTION"))
  desc_obj$set("ByteCompile", "no")
  desc_obj$write(file = file.path(path, "DESCRIPTION"))

  # ----------------------------------------------------------
  # 7. Initialize renv if requested
  # ----------------------------------------------------------
  if (renv) {
    renv::init(
      path,
      settings = renv::settings$snapshot.type("explicit"),
      bare     = TRUE
    )
  }

  # ----------------------------------------------------------
  # 8. Copy RStudio snippets if requested (RStudio >= 1.3 on Linux/macOS)
  # ----------------------------------------------------------
  if (isTRUE(snippets)) {
    # add_rstudio_snippets() is assumed to be exported or available
    add_rstudio_snippets()
  }

  invisible(NULL)
}
