#' Set unix permissions recursively (chmod)
#'
#' @param path Character scalar. Directory to chmod.
#' @param mode Character scalar. Chmod mode, e.g. "777".
#' @keywords internal
#' @noRd
.build_chmod_recursive <- function(path, mode = "777") {
  stopifnot(is.character(path), length(path) == 1L, nzchar(path))
  stopifnot(is.character(mode), length(mode) == 1L, nzchar(mode))

  path <- normalizePath(path, winslash = "/", mustWork = FALSE)

  if (!dir.exists(path)) {
    stop("chmod target directory does not exist: ", path, call. = FALSE)
  }

  # Only meaningful on unix-like systems.
  if (.Platform$OS.type != "unix") {
    warning("chmod skipped: non-unix platform (", .Platform$OS.type, ").", call. = FALSE)
    return(invisible(FALSE))
  }

  cmd <- sprintf("chmod -R %s %s", shQuote(mode), shQuote(path))
  status <- system(cmd)

  if (!identical(status, 0L)) {
    stop("Failed to chmod directory. Command: ", cmd, call. = FALSE)
  }

  invisible(TRUE)
}
