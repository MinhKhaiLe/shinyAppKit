#' Reset repository to an old commit and delete higher version tags
#'
#' This function resets the local repository to a specified commit (old_commit) and then:
#'   1. Retrieves the version from the DESCRIPTION file at that commit.
#'   2. Deletes all local and remote tags with version numbers higher than that target version.
#'   3. Force pushes the specified branch so that the remote reflects the rollback.
#'
#' @param old_commit A character string specifying the commit hash to which the repository should be reset.
#' @param branch A character string specifying the branch to force push (default is "develop").
#' @param remote A character string specifying the remote name (default is "origin").
#' @param verbose Logical indicating whether to print detailed output (default is FALSE).
#'
#' @export
git_delete_commit <- function(old_commit, branch = "develop", remote = "origin", verbose = FALSE) {
  # Validate input
  if (missing(old_commit) || !is.character(old_commit) || nchar(old_commit) == 0) {
    stop("You must provide a valid old_commit hash.")
  }

  # Retrieve the DESCRIPTION file content at old_commit using git show
  desc_content <- tryCatch({
    system(sprintf("git show %s:DESCRIPTION", shQuote(old_commit)), intern = TRUE)
  }, error = function(e) {
    stop("Failed to retrieve DESCRIPTION file at commit ", old_commit, ": ", e$message)
  })

  if (length(desc_content) == 0) {
    stop("DESCRIPTION file not found in commit ", old_commit)
  }

  # Parse the version from the DESCRIPTION content.
  # We expect a line starting with "Version:".
  version_line <- grep("^Version:", desc_content, value = TRUE)
  if (length(version_line) == 0) {
    stop("No Version field found in the DESCRIPTION file at commit ", old_commit)
  }
  # Remove "Version:" and any surrounding whitespace to extract the version string.
  target_version_str <- sub("^Version:\\s*", "", version_line[1])
  target_version <- tryCatch(as.numeric_version(target_version_str),
                             error = function(e) {
                               stop("Error converting target version to numeric_version: ", e$message)
                             })

  if (verbose) {
    message("Target version from commit ", old_commit, ": ", target_version_str)
  }

  # Retrieve all local tags
  all_tags <- system("git tag", intern = TRUE)
  if (length(all_tags) == 0) {
    if (verbose) message("No tags found in repository.")
  } else {
    numeric_tags <- tryCatch(as.numeric_version(all_tags),
                             error = function(e) {
                               stop("Error converting tags to numeric_version: ", e$message)
                             })

    # Identify tags with versions higher than the target version
    higher_tags <- all_tags[numeric_tags > target_version]

    if (verbose) {
      if (length(higher_tags) > 0) {
        message("Tags to be deleted (higher than target version): ", paste(higher_tags, collapse = ", "))
      } else {
        message("No tags higher than the target version found.")
      }
    }

    # Delete each higher tag locally and remotely
    for (tag in higher_tags) {
      # Delete local tag
      del_local_cmd <- sprintf("git tag -d %s", shQuote(tag))
      if (verbose) message("Deleting local tag: ", del_local_cmd)
      local_del_status <- system(del_local_cmd)
      if (local_del_status != 0) {
        warning("Failed to delete local tag: ", tag)
      }

      # Delete remote tag
      del_remote_cmd <- sprintf("git push %s --delete %s", remote, shQuote(tag))
      if (verbose) message("Deleting remote tag: ", del_remote_cmd)
      remote_del_status <- system(del_remote_cmd)
      if (remote_del_status != 0) {
        warning("Failed to delete remote tag: ", tag)
      }
    }
  }

  # Reset the repository to the old_commit
  reset_cmd <- sprintf("git reset --hard %s", shQuote(old_commit))
  if (verbose) message("Resetting repository with: ", reset_cmd)
  reset_status <- system(reset_cmd)
  if (reset_status != 0) {
    stop("Error resetting repository to commit: ", old_commit)
  }

  # Force push the specified branch to the remote
  push_cmd <- sprintf("git push %s %s --force", remote, branch)
  if (verbose) message("Force pushing branch with: ", push_cmd)
  push_status <- system(push_cmd)
  if (push_status != 0) {
    stop("Error force pushing branch: ", branch)
  }

  message("Repository reset to commit ", old_commit, " (target version ", target_version_str,
          ") and all higher tags deleted. Branch '", branch, "' force pushed to ", remote, ".")
}
