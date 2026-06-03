# vignettes_flatten.R
#
# Flatten-only vignettes pipeline.
#
# Source of truth: vignettes/<area>/...
# Pkgdown input:    vignettes/<area>__...

#' Discover vignette areas (top-level folders under `vignettes/`)
#'
#' Policy
#' - An area is a top-level folder under `vignettes/`.
#' - Hidden folders starting with "_" are ignored.
#' - Only folders containing at least one `.Rmd` or `.md` are considered.
#'
#' @param vignettes_dir Character scalar.
#' @return Character vector of area folder names.
#' @keywords internal
#' @noRd
#' @export
.build_vignettes_areas <- function(vignettes_dir = "vignettes") {
  if (!dir.exists(vignettes_dir)) return(character(0))

  areas <- list.dirs(vignettes_dir, full.names = FALSE, recursive = FALSE)
  areas <- areas[nzchar(areas)]
  areas <- areas[!grepl("^_", areas)]
  areas <- areas[areas != "."]

  has_docs <- function(area) {
    files <- list.files(
      file.path(vignettes_dir, area),
      pattern = "\\.(Rmd|md)$",
      recursive = TRUE,
      full.names = FALSE
    )
    length(files) > 0
  }

  areas <- areas[vapply(areas, has_docs, logical(1))]
  sort(unique(areas))
}

#' Materialize per-area landing vignettes as `<area>__index.*` (sandbox only)
#'
#' Landing selection
#' - Prefer `vignettes/<area>/index.Rmd|md`.
#' - Else prefer `vignettes/<area>/<area>.Rmd|md`.
#' - Else pick the first `.Rmd|md` (deterministic sort).
#'
#' @param vignettes_dir Character scalar.
#' @param areas Character vector of area folder names.
#' @return Invisibly character vector of created landing files.
#' @keywords internal
#' @noRd
#' @export
.build_materialize_area_landings <- function(vignettes_dir = "vignettes", areas) {
  stopifnot(
    is.character(vignettes_dir), length(vignettes_dir) == 1L, nzchar(vignettes_dir),
    is.character(areas)
  )
  if (!dir.exists(vignettes_dir)) return(invisible(character(0)))

  areas <- unique(areas[nzchar(areas)])
  areas <- sort(areas)
  if (!length(areas)) return(invisible(character(0)))

  pick_source <- function(area) {
    area_dir <- file.path(vignettes_dir, area)
    if (!dir.exists(area_dir)) return(NA_character_)

    candidates <- c(
      file.path(area_dir, "index.Rmd"),
      file.path(area_dir, "index.md"),
      file.path(area_dir, paste0(area, ".Rmd")),
      file.path(area_dir, paste0(area, ".md"))
    )
    hit <- candidates[file.exists(candidates)]
    if (length(hit)) return(hit[[1]])

    files <- list.files(area_dir, pattern = "\\.(Rmd|md)$", full.names = TRUE, recursive = TRUE)
    files <- files[!grepl("(^|/)_", normalizePath(files, winslash = "/"))]
    if (!length(files)) return(NA_character_)

    files <- sort(normalizePath(files, winslash = "/"))
    files[[1]]
  }

  created <- character(0)

  for (area in areas) {
    src <- pick_source(area)
    if (is.na(src)) next

    ext <- tools::file_ext(src)
    target <- file.path(vignettes_dir, paste0(area, "__index.", ext))

    if (file.exists(target)) next

    ok <- file.copy(src, target, overwrite = FALSE)
    if (!isTRUE(ok)) stop("Failed to materialize landing for area: ", area, call. = FALSE)

    created <- c(created, target)
  }

  invisible(created)
}

#' Flatten vignette area subfolders into `vignettes/` root (sandbox only)
#'
#' Naming
#' - `vignettes/<area>/<path>/foo.Rmd` -> `vignettes/<area>__<path>__foo.Rmd`
#'
#' @param vignettes_dir Character scalar.
#' @param areas Character vector of area folder names.
#' @return Invisibly character vector of created flat file paths.
#' @keywords internal
#' @noRd
#' @export
.build_flatten_vignettes_areas <- function(vignettes_dir = "vignettes", areas) {
  stopifnot(
    is.character(vignettes_dir), length(vignettes_dir) == 1L, nzchar(vignettes_dir),
    is.character(areas)
  )
  if (!dir.exists(vignettes_dir)) return(invisible(character(0)))

  areas <- unique(areas[nzchar(areas)])
  if (!length(areas)) return(invisible(character(0)))

  created <- character(0)

  for (area in areas) {
    area_dir <- file.path(vignettes_dir, area)
    if (!dir.exists(area_dir)) next

    files <- list.files(
      area_dir,
      pattern = "\\.(Rmd|md)$",
      recursive = TRUE,
      full.names = TRUE
    )
    if (!length(files)) next

    area_norm  <- normalizePath(area_dir, winslash = "/", mustWork = TRUE)
    files_norm <- normalizePath(files, winslash = "/", mustWork = TRUE)
    rel <- sub(paste0("^", area_norm, "/"), "", files_norm)

    keep <- !grepl("(^|/)_", rel)
    files <- files[keep]
    rel   <- rel[keep]
    if (!length(files)) next

    rel_slug <- tools::file_path_sans_ext(rel)
    ext <- tools::file_ext(files)

    flat_base <- paste0(area, "__", gsub("[/\\\\]", "__", rel_slug))
    flat_path <- file.path(vignettes_dir, paste0(flat_base, ".", ext))

    ok <- file.copy(files, flat_path, overwrite = TRUE)
    if (any(!ok)) stop("Vignette flatten failed for area: ", area, call. = FALSE)

    created <- c(created, flat_path[ok])
  }

  invisible(created)
}

#' Hide vignette area folders from pkgdown (sandbox only)
#'
#' Policy
#' - In flatten-only mode, pkgdown must not see `vignettes/<area>/...` sources.
#' - We rename each area folder to `_area_<name>` inside the sandbox.
#'
#' @param vignettes_dir Character scalar.
#' @param areas Character vector of area folder names.
#' @return Invisibly TRUE.
#' @keywords internal
#' @noRd
#' @export
.build_hide_vignettes_area_dirs <- function(vignettes_dir = "vignettes", areas) {
  stopifnot(
    is.character(vignettes_dir), length(vignettes_dir) == 1L, nzchar(vignettes_dir),
    is.character(areas)
  )
  if (!dir.exists(vignettes_dir)) return(invisible(TRUE))

  areas <- unique(areas[nzchar(areas)])
  areas <- sort(areas)
  if (!length(areas)) return(invisible(TRUE))

  for (area in areas) {
    from <- file.path(vignettes_dir, area)
    if (!dir.exists(from)) next

    to <- file.path(vignettes_dir, paste0("_area_", area))

    if (dir.exists(to)) unlink(to, recursive = TRUE, force = TRUE)

    ok <- file.rename(from, to)
    if (!isTRUE(ok)) stop("Failed to hide vignette area folder: ", from, call. = FALSE)
  }

  invisible(TRUE)
}

#' Disable vignette sources in hidden area folders (sandbox only)
#'
#' Policy
#' - Renaming folders is not enough: tooling may still scan them.
#' - Therefore, neutralize `.Rmd|md` under `_area_*` by renaming to `.off`.
#'
#' @param vignettes_dir Character scalar.
#' @return Invisibly integer count of renamed files.
#' @keywords internal
#' @noRd
#' @export
.build_disable_vignettes_in_hidden_areas <- function(vignettes_dir = "vignettes") {
  stopifnot(is.character(vignettes_dir), length(vignettes_dir) == 1L, nzchar(vignettes_dir))
  if (!dir.exists(vignettes_dir)) return(invisible(0L))

  hidden <- list.dirs(vignettes_dir, full.names = TRUE, recursive = FALSE)
  hidden <- hidden[grepl("^_area_", basename(hidden))]
  if (!length(hidden)) return(invisible(0L))

  n_renamed <- 0L

  for (d in hidden) {
    files <- list.files(d, pattern = "\\.(Rmd|md)$", recursive = TRUE, full.names = TRUE)
    if (!length(files)) next

    for (f in files) {
      to <- paste0(f, ".off")
      if (file.exists(to)) unlink(to, force = TRUE)
      ok <- file.rename(f, to)
      if (!isTRUE(ok)) stop("Failed to disable vignette source: ", f, call. = FALSE)
      n_renamed <- n_renamed + 1L
    }
  }

  invisible(n_renamed)
}

#' Rewrite portal links in flattened vignettes (optional)
#'
#' Use this only if your markdown contains hardcoded `vignettes/<area>/...` links.
#' In flatten-only mode, those pages move to `articles/<area>__...`.
#'
#' @param vignettes_dir Character scalar.
#' @param areas Character vector.
#' @return Invisibly integer count of rewritten files.
#' @keywords internal
#' @noRd
#' @export
.build_rewrite_portal_links_flatten <- function(vignettes_dir = "vignettes", areas) {
  stopifnot(is.character(vignettes_dir), is.character(areas))
  if (!dir.exists(vignettes_dir)) return(invisible(0L))

  areas <- unique(areas[nzchar(areas)])
  if (!length(areas)) return(invisible(0L))

  flat_files <- list.files(vignettes_dir, pattern = "\\.(Rmd|md)$", full.names = TRUE, recursive = FALSE)
  flat_files <- flat_files[grepl("__", basename(flat_files))]
  if (!length(flat_files)) return(invisible(0L))

  n <- 0L
  for (f in flat_files) {
    txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
    before <- paste(txt, collapse = "\n")

    after <- before
    for (a in areas) {
      after <- gsub(
        pattern     = paste0("vignettes/", a, "/"),
        replacement = paste0("articles/", a, "__"),
        x           = after,
        fixed       = TRUE
      )
    }

    if (!identical(before, after)) {
      writeLines(strsplit(after, "\n", fixed = TRUE)[[1]], f, useBytes = TRUE)
      n <- n + 1L
    }
  }

  invisible(n)
}
