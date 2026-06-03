#' Push changes to Git and bump version (MAJOR.MINOR.PATCH.DEV)
#'
#' Mental model:
#' - `DESCRIPTION` owns the version.
#' - The project uses a 4-part numeric scheme: MAJOR.MINOR.PATCH.DEV
#' - DEV is a monotonically increasing development iteration.
#' - Default bump increments DEV only.
#'
#' Bump rules:
#' - dev   : MAJOR.MINOR.PATCH.(DEV+1)
#' - patch : MAJOR.MINOR.(PATCH+1).DEV_BASE
#' - minor : MAJOR.(MINOR+1).0.DEV_BASE
#' - major : (MAJOR+1).0.0.DEV_BASE
#'
#' Profile A propagation:
#' - replaces the old version string with the new version string in `.md` and `.Rmd` only
#' - ignores generated output (docs/, pkgdown/)
#'
#' @param commit_msg Character scalar. Commit message prefix.
#' @param branch Character scalar. Branch to push to. Default: `"develop"`.
#' @param tag_commit Logical. If `TRUE`, creates and pushes a tag. Default: `TRUE`.
#' @param remote Character scalar. Remote name. Default: `"origin"`.
#' @param bump One of `"dev"`, `"patch"`, `"minor"`, `"major"`. Default: `"dev"`.
#' @param dev_base Integer. DEV value used after major/minor/patch bumps. Default: `9000L`.
#' @param dry_run Logical. If `TRUE`, do not modify files nor run git commands. Default: `FALSE`.
#' @param verbose Logical. If `TRUE`, prints details. Default: `FALSE`.
#'
#' @return Invisibly returns list(old_version, new_version, changed_files).
#' @export
#'
#' @examples
#' \dontrun{
#' # Typical hotfix/commit cadence:
#' git_push_version("hotfix template")              # dev bump (default)
#'
#' # Start a new patch cycle:
#' git_push_version("bugfix release", bump = "patch")
#'
#' # Feature cycle:
#' git_push_version("feature start", bump = "minor")
#'
#' # Breaking change cycle:
#' git_push_version("breaking change", bump = "major")
#'
#' # Dry run first:
#' git_push_version("hotfix template", dry_run = TRUE, verbose = TRUE)
#' }
git_push_version <- function(commit_msg,
                                   branch     = "develop",
                                   tag_commit = TRUE,
                                   remote     = "origin",
                                   bump       = c("dev", "patch", "minor", "major"),
                                   dev_base   = 9000L,
                                   dry_run    = FALSE,
                                   verbose    = FALSE) {

  bump <- match.arg(bump)

  # ---------------------------------------------------------------------------
  # Preconditions
  # ---------------------------------------------------------------------------
  if (!requireNamespace("desc", quietly = TRUE)) {
    stop("Package 'desc' is required but not installed.")
  }
  if (!file.exists("DESCRIPTION")) stop("No DESCRIPTION file found in the current directory.")
  if (!dir.exists(".git")) stop("Not a Git repository (missing .git folder).")

  # ---------------------------------------------------------------------------
  # Version helpers
  # ---------------------------------------------------------------------------
  parse_version <- function(x) {
    parts <- strsplit(x, "\\.")[[1]]
    if (length(parts) < 3) {
      stop("Version must be at least MAJOR.MINOR.PATCH (numeric).")
    }
    if (!all(grepl("^[0-9]+$", parts))) {
      stop("Version must be numeric dot-separated parts only (e.g., 0.1.6.9080).")
    }

    parts <- as.integer(parts)

    # Enforce 4-part scheme: if DEV missing, assume dev_base.
    if (length(parts) == 3) parts <- c(parts, as.integer(dev_base))

    # Ignore extra segments (if they exist) to keep scheme strict.
    if (length(parts) > 4) {
      stop("Version must have exactly 4 numeric parts: MAJOR.MINOR.PATCH.DEV.")
    }

    parts
  }

  format_version <- function(parts) paste(parts, collapse = ".")

  bump_version <- function(old_version, bump, dev_base) {
    parts <- parse_version(old_version)

    major <- parts[1]; minor <- parts[2]; patch <- parts[3]; dev <- parts[4]

    if (bump == "dev") {
      dev <- dev + 1L
      return(format_version(c(major, minor, patch, dev)))
    }

    if (bump == "patch") {
      patch <- patch + 1L
      dev   <- as.integer(dev_base)
      return(format_version(c(major, minor, patch, dev)))
    }

    if (bump == "minor") {
      minor <- minor + 1L
      patch <- 0L
      dev   <- as.integer(dev_base)
      return(format_version(c(major, minor, patch, dev)))
    }

    # bump == "major"
    major <- major + 1L
    minor <- 0L
    patch <- 0L
    dev   <- as.integer(dev_base)
    format_version(c(major, minor, patch, dev))
  }

  # ---------------------------------------------------------------------------
  # 1) Bump DESCRIPTION (source of truth)
  # ---------------------------------------------------------------------------
  d <- desc::desc(file = "DESCRIPTION")
  old_version <- d$get("Version")
  new_version <- bump_version(old_version, bump = bump, dev_base = dev_base)

  if (verbose) message("Version: ", old_version, " -> ", new_version)

  if (!dry_run) {
    d$set("Version", new_version)
    d$write(file = "DESCRIPTION")
  }

  # ---------------------------------------------------------------------------
  # 2) Propagate to docs sources only (.md, .Rmd) - Profile A
  # ---------------------------------------------------------------------------
  escape_regex <- function(x) gsub("([][{}()+*^$\\\\.|?])", "\\\\\\1", x)
  version_pattern <- paste0("(?<![0-9])", escape_regex(old_version), "(?![0-9])")

  target_files <- list.files(
    path = ".",
    pattern = "\\.(md|Rmd)$",
    recursive = TRUE,
    full.names = TRUE
  )

  exclude_dirs <- c("^\\./docs/", "^\\./pkgdown/", "^\\./renv/", "^\\./\\.git/")
  target_files <- target_files[!grepl(paste(exclude_dirs, collapse = "|"), target_files)]

  changed_files <- character(0)

  for (f in target_files) {
    txt <- readLines(f, warn = FALSE)
    joined <- paste(txt, collapse = "\n")

    if (!grepl(version_pattern, joined, perl = TRUE)) next

    updated <- gsub(version_pattern, new_version, joined, perl = TRUE)
    if (identical(updated, joined)) next

    changed_files <- c(changed_files, f)
    if (!dry_run) {
      writeLines(strsplit(updated, "\n", fixed = TRUE)[[1]], con = f, useBytes = TRUE)
    }
  }

  if (verbose) {
    message("Docs updated (.md/.Rmd): ", length(changed_files))
    if (length(changed_files)) message(paste0(" - ", changed_files, collapse = "\n"))
  }

  if (dry_run) {
    message("dry_run=TRUE: skipping git operations.")
    return(invisible(list(old_version = old_version, new_version = new_version, changed_files = changed_files)))
  }

  # ---------------------------------------------------------------------------
  # 3) Git: add/commit/tag/push
  # ---------------------------------------------------------------------------
  if (system("git add --all") != 0) stop("Error staging changes (git add --all).")

  commit_msg_full <- paste(commit_msg, "- Version", new_version)
  commit_cmd <- sprintf("git commit -m %s", shQuote(commit_msg_full))
  if (system(commit_cmd) != 0) stop("Error committing changes. Command: ", commit_cmd)

  if (tag_commit) {
    if (system(sprintf("git tag %s", shQuote(new_version))) != 0) {
      stop("Error creating tag for version: ", new_version)
    }
    if (system(sprintf("git push %s %s", remote, shQuote(new_version))) != 0) {
      stop("Error pushing tag: ", new_version)
    }
  }

  if (system(sprintf("git push %s %s", remote, branch)) != 0) {
    stop("Error pushing branch: ", branch)
  }

  message("Successfully pushed version ", new_version, " to branch: ", branch)

  invisible(list(old_version = old_version, new_version = new_version, changed_files = changed_files))
}
