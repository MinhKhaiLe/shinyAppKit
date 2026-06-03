# Build helper for optional renv lockfile synchronization.

#' Synchronize renv.lock inside a build sandbox
#'
#' @param pkg_root Character scalar. Project root.
#' @param explicit Logical. Passed through as the snapshot type when possible.
#'
#' @return Invisibly returns TRUE when synchronization was attempted, FALSE when
#'   renv is unavailable or the project has no lockfile context.
#' @keywords internal
#' @noRd
.build_renv_lock_sync <- function(pkg_root = getwd(), explicit = TRUE) {
  if (!requireNamespace("renv", quietly = TRUE)) return(invisible(FALSE))

  pkg_root <- normalizePath(pkg_root, winslash = "/", mustWork = TRUE)
  lockfile <- file.path(pkg_root, "renv.lock")

  if (!file.exists(lockfile) && !file.exists(file.path(pkg_root, "renv", "settings.json"))) {
    return(invisible(FALSE))
  }

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(pkg_root)

  snapshot_type <- if (isTRUE(explicit)) "explicit" else NULL

  tryCatch(
    {
      if (is.null(snapshot_type)) {
        renv::snapshot(prompt = FALSE)
      } else {
        renv::snapshot(prompt = FALSE, type = snapshot_type)
      }
      invisible(TRUE)
    },
    error = function(e) {
      warning("renv lock synchronization skipped: ", conditionMessage(e), call. = FALSE)
      invisible(FALSE)
    }
  )
}

