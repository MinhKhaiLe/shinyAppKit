#' Generate Jenkinsfile from Template
#'
#' This function copies a pre-defined `Jenkinsfile` template from the package,
#' replaces placeholders with actual project-specific information based on the
#' `DESCRIPTION` file, and saves the final file in the specified directory.
#'
#' @param path The root path of the Shiny project. Default is the current working directory.
#'
#' @return None. The function creates or updates the `Jenkinsfile`.
#' @noRd
build_jenkinsfile <- function(path = getwd()) {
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
  user_email <- DESCRIPTION$get_author()$email

  # Convert the app name to lowercase
  app_name_lower <- tolower(app_name)

  # Define the path for the Jenkinsfile
  jenkinsfile_path <- file.path(path, "Jenkinsfile")


  # Define the source template file location inside the package
  template_file <- system.file("templates", "Jenkinsfile_template", package = "shinyAppKit")

  # Ensure the template file exists
  if (!file.exists(template_file)) {
    stop("Template file not found in the package.")
  }

  # Read the template content
  template_content <- readLines(template_file)

  # Replace placeholders in the template
  template_content <- gsub("\\{\\{USER_EMAIL\\}\\}",user_email , template_content)
  template_content <- gsub("\\{\\{APP_NAME\\}\\}", app_name, template_content)
  template_content <- gsub("\\{\\{APP_NAME_LOWER_CASE\\}\\}", app_name_lower, template_content)

  # Write the modified content to the destination file
  writeLines(template_content, con = jenkinsfile_path)

  message("Jenkinsfile created at: ", jenkinsfile_path)
}
