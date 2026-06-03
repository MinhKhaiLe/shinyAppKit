# deploy.R
#
# Mirror the built site to an intranet target.

#' Deploy docs by mirroring sandbox `docs/` to a target directory
#'
#' Mental model
#' - `docs_dir` is the rendered site root (contains `index.html`, `assets/`, ...).
#' - Deploy must preserve the directory tree, not flatten it.
#'
#' Design rules
#' - Create all required target subfolders.
#' - Copy files by relative path.
#' - Never rely on `file.copy()` to recreate directories.
#'
#' @param docs_dir Character scalar. Path to sandbox docs directory (site root).
#' @param target Character scalar. Target directory where the site should live.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_deploy_mirror <- function(docs_dir, target) {
  stopifnot(
    is.character(docs_dir), length(docs_dir) == 1L, nzchar(docs_dir),
    is.character(target),  length(target)  == 1L, nzchar(target)
  )
  if (!dir.exists(docs_dir)) stop("docs_dir does not exist: ", docs_dir, call. = FALSE)

  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (dir.exists(target)) unlink(target, recursive = TRUE, force = TRUE)
  dir.create(target, recursive = TRUE, showWarnings = FALSE)

  docs_dir <- normalizePath(docs_dir, winslash = "/", mustWork = TRUE)
  target   <- normalizePath(target,   winslash = "/", mustWork = FALSE)

  dirs <- list.dirs(docs_dir, recursive = TRUE, full.names = TRUE)
  if (length(dirs)) {
    rel_dirs <- sub(paste0("^", docs_dir, "/?"), "", normalizePath(dirs, winslash = "/"))
    rel_dirs <- rel_dirs[nzchar(rel_dirs)]
    for (d in rel_dirs) {
      dir.create(file.path(target, d), recursive = TRUE, showWarnings = FALSE)
    }
  }

  files <- list.files(docs_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  files <- files[file.info(files)$isdir %in% FALSE]

  if (!length(files)) stop("docs_dir contains no files: ", docs_dir, call. = FALSE)

  rel_files <- sub(paste0("^", docs_dir, "/?"), "", normalizePath(files, winslash = "/"))
  to <- file.path(target, rel_files)

  ok <- file.copy(from = files, to = to, overwrite = TRUE)
  if (any(!ok)) {
    bad <- rel_files[!ok]
    stop(
      "Deployment failed: some files could not be copied:\n- ",
      paste(bad[seq_len(min(20, length(bad)))], collapse = "\n- "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}
