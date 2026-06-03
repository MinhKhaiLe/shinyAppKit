#' Resolve the Git remote origin URL
#'
#' Retrieves the repository URL from the local Git configuration using
#' `git config --get remote.origin.url`.
#'
#' Mental model
#' - Git is the source of truth for repository identity.
#' - The remote `origin` defines where the project is hosted.
#' - Build and scaffolding tools should derive repository URLs from Git
#'   instead of requiring manual configuration.
#'
#' Design rules
#' - Fail silently if the project is not a Git repository.
#' - Return `NA_character_` when no remote origin exists.
#' - Never throw errors for missing Git configuration.
#'
#' Typical use cases
#' - generating README badge links
#' - inserting repository URLs into Dockerfiles
#' - deriving documentation links
#'
#' @return
#' Character scalar containing the Git remote origin URL,
#' or `NA_character_` if the remote cannot be resolved.
#'
#' @examples
#' \dontrun{
#' .resolve_git_remote()
#' }
#'
#' @keywords internal
#' @noRd
.resolve_git_remote <- function() {

  repo <- tryCatch(
    system("git config --get remote.origin.url", intern = TRUE),
    error = function(e) character(0)
  )

  if (length(repo) == 0 || !nzchar(repo)) {
    return(NA_character_)
  }

  repo[[1]]
}

#' Normalize repository URLs for browser usage
#'
#' Converts repository URLs returned by Git into a browser-friendly format.
#' This primarily affects SSH-style URLs which are commonly used for cloning
#' repositories but cannot be opened directly in a browser.
#'
#' Mental model
#' - Git URLs are optimized for cloning.
#' - Documentation and badges require browser-compatible URLs.
#' - This function bridges that gap.
#'
#' Transformations
#' - SSH URLs (`git@host:org/repo.git`) are converted to HTTPS URLs.
#' - `.git` suffixes are removed.
#'
#' Example
#'
#' ```
#' git@git.example.invalid:pi_apps/yieldtracker.git
#' -> https://git.example.invalid/pi_apps/yieldtracker
#' ```
#'
#' Design rules
#' - Input must be a single URL.
#' - Empty or missing URLs return `NA_character_`.
#' - No validation of repository existence is performed.
#'
#' @param url Character scalar containing a Git repository URL.
#'
#' @return
#' Character scalar containing a normalized repository URL suitable for
#' browser links.
#'
#' @examples
#' \dontrun{
#'
#' .normalize_repo_url(
#'   "git@git.example.invalid:pi_apps/yieldtracker.git"
#' )
#'
#' }
#'
#' @keywords internal
#' @noRd
.normalize_repo_url <- function(url) {

  if (!is.character(url) || length(url) != 1 || !nzchar(url)) {
    return(NA_character_)
  }

  # Convert SSH URL -> HTTPS
  if (grepl("^git@", url)) {

    url <- sub("^git@", "", url)
    url <- sub(":", "/", url)
    url <- paste0("https://", url)

  }

  # Remove .git suffix
  url <- sub("\\.git$", "", url)

  url
}
