# flatten_r.R
#
#' Flatten R/ subfolders into R/ root (sandbox-only shadow copies)
#'
#' Mental model.
#' - Flattening creates shadow copies for tooling that expects `R/*.R`.
#' - Module assets are path-sensitive and must not be flattened.
#'
#' Hard rules.
#' - Keep `R/modules/<module>/*.R` flattenable.
#' - Never flatten anything below `R/modules/<module>/<subdir>/...` (e.g. `assets/`).
#' - Shadow copies are prefixed with `build__` for deterministic cleanup.
#'
#' @param r_dir Character scalar. Path to `R/`.
#' @return Character vector of created shadow file paths (absolute, normalized).
#' @keywords internal
#' @noRd
#' @export
.build_flatten_R_subdirs <- function(r_dir) {
  if (!dir.exists(r_dir)) return(invisible(character(0)))

  stopifnot(is.character(r_dir), length(r_dir) == 1L, nzchar(r_dir))

  r_dir <- normalizePath(r_dir, mustWork = TRUE)
  r_dir_slash <- normalizePath(r_dir, winslash = "/", mustWork = TRUE)

  root_files <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE, recursive = FALSE)
  all_files  <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE, recursive = TRUE)
  sub_files  <- setdiff(all_files, root_files)

  if (!length(sub_files)) return(invisible(character(0)))

  sub_files_slash <- normalizePath(sub_files, winslash = "/", mustWork = TRUE)
  rel <- sub(paste0("^", r_dir_slash, "/"), "", sub_files_slash)

  # Exclude anything below R/modules/<module>/<subdir>/...
  # Keep direct R/modules/<module>/*.R files.
  ex <- "^modules/[^/]+/[^/]+/"
  keep <- !grepl(ex, rel)

  sub_files <- sub_files[keep]
  rel <- rel[keep]

  if (!length(sub_files)) return(invisible(character(0)))

  flat_name <- paste0("build__", gsub("[/\\\\]", "__", rel))
  flat_path <- file.path(r_dir, flat_name)

  ok <- file.copy(sub_files, flat_path, overwrite = TRUE)
  if (any(!ok)) stop("Flatten failed: could not copy some R files into R/ root.", call. = FALSE)

  invisible(normalizePath(flat_path, winslash = "/", mustWork = TRUE))
}
