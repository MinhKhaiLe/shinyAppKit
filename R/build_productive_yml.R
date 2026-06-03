#' Generate productive.yml from Template
#'
#' This function copies a pre-defined `productive.yml` template from the package,
#' replaces placeholders with actual project-specific information based on the
#' `DESCRIPTION` file, and saves the final file in the specified directory.
#'
#' @param path The root path of the Shiny project. Default is the current working directory.
#'
#' @return None. The function creates or updates the `productive.yml` file.
#' @noRd
build_productive_yml <- function(path = getwd()) {
  box:: use(
    desc [description]
  )
  # Read information from DESCRIPTION
  description_file <- file.path(path, "DESCRIPTION")
  if (!file.exists(description_file)) {
    stop("Create a DESCRIPTION file with 'set_description'")
  }

  DESCRIPTION <- description$new(file = description_file)
  app_name <- DESCRIPTION$get("Package")

  # Define the path for the productive.yml file
  productive_yml_path <- file.path(path, "productive.yml")

  # Define the source template file location inside the package
  template_file <- system.file("templates", "productive_template.yml", package = "shinyAppKit")

  # Ensure the template file exists
  if (!file.exists(template_file)) {
    stop("Template file not found in the package.")
  }

  # Read the template content
  template_content <- readLines(template_file)

  # Replace placeholders in the template
  template_content <- gsub("\\{\\{APP_NAME\\}\\}", app_name, template_content)
  template_content <- gsub("\\{\\{APP_NAME_LOWER_CASE\\}\\}", tolower(app_name), template_content)

  # Write the modified content to the destination file
  writeLines(template_content, con = productive_yml_path)

  message("productive.yml file created at: ", productive_yml_path)
}
