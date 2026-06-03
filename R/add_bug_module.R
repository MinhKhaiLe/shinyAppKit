#' Add Bug Report Module and Copy Static Resources
#'
#' Copies the pre-defined bug report module into \code{R/modules} of the current
#' project and mirrors all static resources from \code{shinyAppKit}'s
#' \code{inst/www/icon} into the project's \code{www/icon}.
#'
#' @param path Project root directory. Defaults to \code{getwd()}.
#' @return Invisibly returns a list with \code{module_file}, \code{icon_dir}.
#' @examples
#' if (interactive()) {
#'   add_bug_module()
#' }
#' @export
add_bug_module <- function(path = getwd()) {
  # Define the source file location inside the package
  template_file <- system.file("templates", "bug_report_module_template.R", package = "shinyAppKit")
  target_dir <- file.path(path,"R","modules")

  # Ensure the target directory exists, create if not
  if (!dir.exists(target_dir)) {
    dir.create(target_dir, recursive = TRUE)
    message("Directory created: ", target_dir)
  }

  # Define the target file path for the module
  target_file <- file.path(target_dir, "bugReportModule.R")

  # Copy the bug report module template file to the target directory
  if (file.exists(template_file)) {
    file.copy(template_file, target_file, overwrite = TRUE)
    message("Bug report module copied to: ", target_file)
  } else {
    stop("Template file not found in the shinyAppKit package.")
  }

  # Define the source www directory inside the package
  icon_template_dir <- system.file("www", "icon", package = "shinyAppKit")

  # Define the target www directory in the current project
  target_icon_dir <- file.path(path, "www","icon")

  # Ensure the target www directory exists, create if not
  if (!dir.exists(target_icon_dir)) {
    dir.create(target_icon_dir, recursive = TRUE)
    message("Directory created: ", target_icon_dir)
  }

  # Copy all files from inst/www/icon to www/icon in the project directory
  if (dir.exists(icon_template_dir)) {
    file.copy(list.files(icon_template_dir, full.names = TRUE), target_icon_dir, overwrite = TRUE, recursive = TRUE)
    message("Static resources copied to: ", target_icon_dir)
  } else {
    stop("Static resources not found in the shinyAppKit package.")
  }
}
