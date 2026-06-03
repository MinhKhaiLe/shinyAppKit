#' Create Global Settings File for Shiny Application
#'
#' This function generates a global settings script (`global.R`) for a Shiny application,
#' including the loading of necessary libraries, initializing the logger, and loading the
#' `DESCRIPTION` file for app metadata. It also sets Oracle database options and ensures proper
#' environment variables are set.
#'
#' @param path The directory where the global settings file should be saved. Default is the current working directory.
#' @param overwrite Logical. If TRUE, overwrites an existing global.R file. If FALSE, appends a number to create a new file if it already exists. Default is TRUE.
#' @return None. The function creates a `global.R` file in the specified directory.
#' @examples
#' if (interactive()) {
#' init_global("my_shiny_app")
#' }
#' @noRd
init_global <- function(path = getwd(), overwrite = TRUE) {
  # Define the file path for the global.R file
  file_path <- file.path(path, "global.R")

  # Check if the file exists and handle overwriting or renaming
  if (file.exists(file_path) && !overwrite) {
    # Append a number to the filename if the file exists and overwrite is FALSE
    file_name <- "global_1.R"
    counter <- 1
    while (file.exists(file.path(path, file_name))) {
      counter <- counter + 1
      file_name <- paste0("global_", counter, ".R")
    }
    file_path <- file.path(path, file_name)
  }

  # Define the content of the global settings file
  global_content <- "box::use(
  desc    [description],
  keyring [keyring_unlock],
  logger  [DEBUG, layout_glue_generator, log_debug, log_layout, log_threshold],
  shiny   [addResourcePath]
)

# This is a global app settings file
# Its the first file that is sourced by the app
# Please read loadSupport() help page to get introduction about sourcing files
#  while starting Shiny app

library(shiny)

# Init logger ####
# Load logger first and set log level
myLogLayout <- layout_glue_generator(format = '{level}: {msg}')
log_layout(myLogLayout)
log_threshold(logger::DEBUG)
log_debug('Sourcing global.R...')

if (requireNamespace('shiny4internal', quietly = TRUE)) {
  library(shiny4internal)
} else {
  log_debug('Package shiny4internal is not installed; continuing without Internal-specific Shiny integration.')
}

# Load DESCRIPTION file ####
# Need the lib 'desc' to parse DESCRIPTION file
# There are required libs and sources defined
# Get DESCRIPTION
DESCRIPTION <- description$new(file = 'DESCRIPTION')

# Load revision &Co. ####
Title <- DESCRIPTION$get('Title')
Version <- DESCRIPTION$get('Version')
Author <- DESCRIPTION$get_author()
db <- DESCRIPTION$get('DB')
isProdRelease <- as.logical(DESCRIPTION$get('isProdRelease'))

# Oracle settings ####
options(keyring_backend = 'file')
keyring::keyring_unlock('system', '')
internalOracle::settings(useKeyring = TRUE, defaultKeyring = 'system', defaultUser = Sys.info()[['user']]) # or zUser

masterDataDB <- 'ta01copy'

# OCI settings ####
mytz <- Sys.timezone(location = TRUE)
Sys.setenv(TZ = mytz, ORA_SDTZ = mytz)

# Load modules ####
box::purge_cache()

# Set the path for the resources (icons)
if (is.null(getOption('box.path'))) {
  options(box.path = getwd())
}
options(sass.cache=F)
"

# Ensure the directory exists
if (!dir.exists(path)) {
  dir.create(path, recursive = TRUE)
}

# Define the file path for the global settings file
file_path <- file.path(path, "global.R")

# Write the global settings content to the file
writeLines(global_content, con = file_path)

# Notify the user that the global settings file was created
message("Global settings file 'global.R' created at ", file_path)
}
