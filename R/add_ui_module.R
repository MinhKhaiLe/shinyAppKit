#' Add UI Module
#'
#' This function creates the `ui.R` file for a Shiny application based on the
#' selected UI framework (`bslib` or `shinydashboard`). If `bslib` is selected,
#' it copies the relevant files to the `R/layout` folder. If `shinydashboard`
#' is selected, it reads the `shinydashboard` template and writes it to the
#' specified path. The function can also handle file overwriting.
#'
#' @param path Character. The directory where the `ui.R` file will be saved.
#' @param bslib Logical. If `TRUE`, use `bslib` for the UI. If `FALSE`, use `shinydashboard`.
#' @param overwrite Logical. If `TRUE`, the existing `ui.R` file will be overwritten.
#' If `FALSE`, a new file with a unique name will be created if `ui.R` already exists.
#'
#' @return No return value. This function writes the `ui.R` file and copies necessary layout files.
#' @noRd
add_ui_module <- function(path = getwd(), bslib = TRUE, overwrite = TRUE) {
  # Define paths to the template files based on the bslib argument
  if (bslib) {
    template_dir <- system.file("bslib_template/layout", package = "shinyAppKit")
    ui_template <- system.file("bslib_template", "ui_bslib_template.R", package = "shinyAppKit")
    layout_dir <- file.path(path, "R", "layout")
  } else {
    ui_template <- system.file("shinydashboard_template", "ui_shinydashboard_template.R", package = "shinyAppKit")
  }

  # Define the file path for the ui.R file
  file_path <- file.path(path, "ui.R")

  # Check if the file exists and handle overwriting or renaming
  if (file.exists(file_path) && !overwrite) {
    # Append a number to the filename if the file exists and overwrite is FALSE
    file_name <- "ui_1.R"
    counter <- 1
    while (file.exists(file.path(path, file_name))) {
      counter <- counter + 1
      file_name <- paste0("ui_", counter, ".R")
    }
    file_path <- file.path(path, file_name)
  }

  # If bslib = TRUE, copy layout files and create R/layout if it doesn't exist
  if (bslib) {
    if (!dir.exists(layout_dir)) {
      dir.create(layout_dir, recursive = TRUE)
    }

    # Copy all files from the bslib_template/layout to R/layout
    layout_files <- list.files(template_dir, full.names = TRUE)
    file.copy(layout_files, layout_dir, overwrite = TRUE)
  }

  # Read the appropriate UI template and write it to ui.R
  ui_content <- readLines(ui_template)
  writeLines(ui_content, file_path)

  # Notify the user of successful creation
  message("ui.R file created at ", file_path)
}
