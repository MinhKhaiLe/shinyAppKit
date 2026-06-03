#' Create a Server Script for a Shiny Application
#'
#' This function generates a `server.R` file containing the server logic for a Shiny application.
#' The server file includes basic imports, versioning checks, access control, and optionally,
#' example content based on the `example` argument.
#'
#' @param path The directory where the server file should be created. Default is the current working directory.
#' @param overwrite Logical. If TRUE, overwrites an existing server.R file. If FALSE, appends a number to create a new file if it already exists. Default is TRUE.
#'
#' @return None. The function writes the `server.R` file to the specified directory.
#' @examples
#' if (interactive()) {
#' add_server_module(path = "my_shiny_app", example = TRUE, overwrite = TRUE)
#' }
#' @noRd
add_server_module <- function(path = getwd(), overwrite = TRUE) {

  # Define the file path for the server.R file
  file_path <- file.path(path, "server.R")

  # Check if the file exists and handle overwriting or renaming
  if (file.exists(file_path) && !overwrite) {
    # Append a number to the filename if the file exists and overwrite is FALSE
    file_name <- "server_1.R"
    counter <- 1
    while (file.exists(file.path(path, file_name))) {
      counter <- counter + 1
      file_name <- paste0("server_", counter, ".R")
    }
    file_path <- file.path(path, file_name)
  }
  server_template <- system.file("templates", "server_template.R", package = "shinyAppKit")

  # Read the appropriate UI template and write it to ui.R
  server_content <- readLines(server_template)
  writeLines(server_content, file_path)

  # Notify the user of successful creation
  message("server.R file created at ", file_path)
}
