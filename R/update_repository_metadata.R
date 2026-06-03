#' Update Internal Package Information in renv.lock
#'
#' This function processes the `renv.lock` file to identify internal Internal packages
#' and ensures their metadata (`Source`, `RemoteType`,`Repository`, `RemoteUrl`) adheres to the
#' specified structure. Internal packages are identified by their name, which contains
#' "internal", and their metadata is updated accordingly.
#'
#' @param lockfile_path A string specifying the path to the `renv.lock` file.
#'   The default is the `renv.lock` file in the current working directory.
#'
#' @return This function does not return a value. It modifies the `renv.lock` file
#'   in place by updating the Internal package metadata.
#'
#' @examples
#' # Update Internal package information in the default renv.lock file located in the working directory
#' if (interactive()) {
#'    update_repository_metadata()
#'
#'    # Update Internal package information in a specific renv.lock file
#'    update_repository_metadata("path/to/renv.lock")
#' }
#' @export
update_repository_metadata <- function(lockfile_path = file.path(getwd(), "renv.lock")) {

  # Check if the renv.lock file exists
  if (!file.exists(lockfile_path)) {
    stop(sprintf("The specified lockfile '%s' does not exist!", lockfile_path))
  }

  # Step 1: Read the renv.lock file into a list using jsonlite with error handling
  lock_data <- tryCatch({
    jsonlite::fromJSON(lockfile_path, simplifyDataFrame = FALSE)
  }, error = function(e) {
    stop("Error reading JSON from renv.lock: ", e$message)
  })

  # Validate that the JSON contains a 'Packages' section
  if (!("Packages" %in% names(lock_data)) || !is.list(lock_data$Packages)) {
    stop("The renv.lock file does not contain a valid 'Packages' section.")
  }

  # Step 2: Iterate over the packages in the "Packages" section
  for (pkg_name in names(lock_data$Packages)) {

    # Retrieve package information
    pkg_info <- lock_data$Packages[[pkg_name]]

    # Step 3: Check if the package is an Internal package (name contains "internal", case-insensitive)
    if (grepl("internal", pkg_name, ignore.case = TRUE)) {

      # Skip updating metadata for shiny4internal
      if (tolower(pkg_name) == "shiny4internal") {
        message(sprintf("Skipping metadata update for package: %s", pkg_name))
        next
      }

      # Step 4: Ensure "Source" is "Git"
      lock_data$Packages[[pkg_name]]$Source <- "Repository"

      # Step 5: Ensure "RemoteType" is "git2r"
      lock_data$Packages[[pkg_name]]$RemoteType <- "Git2r"
      lock_data$Packages[[pkg_name]]$Repository <- "INTERNAL"

      # Step 6: Ensure "RemoteUrl" follows the structure "https://git.example.invalid/pi_pkgs/{{PACKAGENAME}}.git"
      new_remote_url <- sprintf("https://git.example.invalid/pi_pkgs/%s.git", pkg_name)
      lock_data$Packages[[pkg_name]]$RemoteUrl <- new_remote_url

      # Provide feedback to the user
      message(sprintf(
        "Updated metadata for package: %s\n  - Source: Repository\n  - RemoteType: Git2r\n    - Repository: INTERNAL\n  - RemoteUrl: %s",
        pkg_name,
        new_remote_url
      ))
    }
  }

  # Step 7: Write the modified data back to the renv.lock file
  tryCatch({
    jsonlite::write_json(lock_data, lockfile_path, pretty = TRUE, auto_unbox = TRUE)
  }, error = function(e) {
    stop("Error writing updated JSON to renv.lock: ", e$message)
  })

  message("Updated renv.lock file successfully.")
}
