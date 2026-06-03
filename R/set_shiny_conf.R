#' Generate shiny-server.conf from Template
#'
#' This function generates a `shiny-server.conf` for a Shiny application by copying a template
#' and replacing placeholders with actual values from the DESCRIPTION file or parameters.
#'
#' @param path The path to the root of the Shiny project. Default is the current working directory.
#' @param app_port The port on which the Shiny app should run. Default is 3838.
#'
#' @return None. The function writes the shiny-server.conf to the specified directory.
#' @noRd
set_shiny_conf <- function(path = getwd(), app_port = 3838) {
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

  # Path to the shiny-server.conf template
  template_file <- system.file("templates", "shiny-server_template.conf", package = "shinyAppKit")
  if (!file.exists(template_file)) {
    stop("shiny-server.conf template not found in the package.")
  }

  # Read the shiny-server.conf template
  conf_content <- readLines(template_file)

  # Replace placeholders in the shiny-server.conf template
  conf_content <- gsub("\\{\\{APP_NAME\\}\\}", app_name, conf_content)
  conf_content <- gsub("\\{\\{APP_PORT\\}\\}", app_port, conf_content)

  # Write the final shiny-server.conf to the project directory
  output_file <- file.path(path, "shiny-server.conf")
  writeLines(conf_content, output_file)

  message("shiny-server.conf created at: ", output_file)
}
