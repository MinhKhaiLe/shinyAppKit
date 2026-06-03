#' Update a Gitea-Hosted Package If a Newer Tagged Release Exists
#'
#' Compares the locally installed version of a package (default: \pkg{shinyAppKit})
#' to the highest available semantic version tag in a private Gitea repository.
#' If a newer release is found, installs it via SSH using \code{renv::install()}.
#'
#' @param pkg_name Character. Name of the package to update (default: \code{"shinyAppKit"}).
#' @return Invisibly returns \code{TRUE} if no update was required (local version is up-to-date),
#'   or \code{FALSE} if an update was installed.
#'
#' @details
#' \enumerate{
#'   \item Retrieves the locally installed version using \code{utils::packageVersion()}.
#'         If the package is not installed, assumes version \code{"0.0.0"}.
#'   \item Lists remote Git tags using \code{git ls-remote --tags}.
#'   \item Filters for valid semantic version tags (optionally prefixed with "v").
#'   \item Compares the highest available remote version to the local one.
#'   \item If the remote version is newer, installs it using \code{renv::install()}.
#' }
#'
#' @note Requires SSH access to the private Gitea repository and the \pkg{renv} package.
#'
#' @examples
#' \dontrun{
#' install()
#' install(pkg_name = "customPackage")
#' }
#'
#' @importFrom renv install
#' @export
install <- function(pkg_name = "shinyAppKit") {
  ssh_repository_url <- paste0("git@git.example.invalid:pi_pkgs/", pkg_name, ".git")

  # Step 1: Get local version (or fallback to "0.0.0")
  local_version_str <- tryCatch(
    as.character(utils::packageVersion(pkg_name)),
    error = function(e) "0.0.0"
  )
  local_version_obj <- package_version(local_version_str)

  # Step 2: Retrieve remote tags
  git_ls_cmd <- paste("git ls-remote --tags", shQuote(ssh_repository_url))
  remote_output <- tryCatch(
    system(git_ls_cmd, intern = TRUE),
    error = function(e) {
      stop("Failed to list remote tags. Check SSH access and repository URL.")
    }
  )

  if (length(remote_output) == 0L) {
    stop("No tags found at: ", ssh_repository_url)
  }

  # Step 3: Extract and filter version tags
  raw_tags <- sub("^.*refs/tags/", "", remote_output)
  raw_tags <- sub("\\^\\{\\}$", "", raw_tags)
  semver_pattern <- "^v?[0-9]+(\\.[0-9]+)+$"
  valid_tags <- unique(raw_tags[grepl(semver_pattern, raw_tags)])

  if (length(valid_tags) == 0L) {
    stop("No semantic version tags found in ", ssh_repository_url)
  }

  normalized_tags <- sub("^v", "", valid_tags)
  remote_versions_obj <- package_version(normalized_tags)

  # Step 4: Determine latest version
  highest_remote_obj <- max(remote_versions_obj)
  highest_remote_str <- as.character(highest_remote_obj)

  # Step 5: Compare and update if necessary
  if (local_version_obj < highest_remote_obj) {
    message(
      "Newer version detected: local = ", local_version_str,
      ", remote = ", highest_remote_str, ". Installing..."
    )

    # Preserve v-prefix if needed
    if (paste0("v", highest_remote_str) %in% valid_tags) {
      chosen_tag <- paste0("v", highest_remote_str)
    } else {
      chosen_tag <- highest_remote_str
    }

    install_target <- paste0(ssh_repository_url, "@", chosen_tag)

    if (!requireNamespace("renv", quietly = TRUE)) {
      stop("The 'renv' package is required. Please install it via install.packages('renv').")
    }
    # workaround because curl 7.0.0 cant be installed at internal right now
    renv::install(c("curl@6.4.0", install_target),prompt = F)
    message("Installation complete: ", pkg_name, " v", highest_remote_str)
    return(invisible(FALSE))
  }

  message(pkg_name, " is already at the newest version (v", local_version_str, "). No action taken.")
  return(invisible(TRUE))
}
