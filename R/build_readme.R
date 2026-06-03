#' Build README from package template and render to GitHub Markdown
#'
#' Generates `README.Rmd` from an internal template and renders it to `README.md`.
#' The function is designed to be **idempotent**: running it multiple times
#' should keep outputs consistent.
#'
#' Mental model
#' - `DESCRIPTION` is the single source of truth for package identity.
#' - The README is a *rendered artifact* derived from the template + metadata.
#' - Badge assets are copied from the package into the repo (`man/figures/`).
#'
#' What this function automates
#' - Reads `DESCRIPTION` (Package/Title/Description + maintainer email).
#' - Derives common URLs from `URL` / `BugReports` when possible.
#' - Copies badge icon assets into `man/figures/` (overwrite controlled).
#' - Writes `README.Rmd` with placeholders resolved.
#' - Renders to `README.md` using `rmarkdown::render()`.
#'
#' Placeholder contract
#' The template may use the following placeholders:
#' - `{{package_name}}`, `{{title}}`, `{{description}}`
#' - `{{repo_url}}`, `{{confluence_url}}`, `{{jira_url}}`, `{{framework_docs}}`
#' - `{{team_name}}`, `{{email}}`
#'
#' @param path Character scalar. Project root (must contain `DESCRIPTION`).
#'   Defaults to the current working directory.
#' @param template_file Character scalar. Template path inside the package.
#'   Defaults to `templates/README_template.Rmd`.
#' @param assets_dir Character scalar. Destination for badge assets relative to `path`.
#'   Defaults to `man/figures`.
#' @param overwrite_assets Logical. If `TRUE`, overwrites existing badge files.
#'   Defaults to `FALSE`.
#' @param render Logical. If `TRUE`, renders `README.Rmd` to `README.md`.
#'   Defaults to `TRUE`.
#' @param quiet Logical. If `TRUE`, suppresses most render output.
#'   Defaults to `TRUE`.
#' @param repo_url Optional character scalar. Repository URL for the badge link.
#'   If `NULL`, derived from `DESCRIPTION` (`URL` first entry, then `BugReports`).
#' @param confluence_url Optional character scalar. Confluence page URL. If `NULL`,
#'   keeps the placeholder empty (link still present but points to `#`).
#' @param jira_url Optional character scalar. Jira ticket/project URL. If `NULL`,
#'   keeps the placeholder empty (link still present but points to `#`).
#' @param framework_docs Character scalar. Link to shinyAppKit docs. Defaults to
#'   the intranet docs URL.
#' @param team_name Character scalar. Team label for the Support section.
#' @param email Optional character scalar. Contact email. If `NULL`, derived from
#'   `DESCRIPTION` maintainer/author email when available.
#'
#' @return
#' Invisibly returns a list with `readme_rmd`, `readme_md`, `assets_copied`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' build_readme(".")
#'
#' build_readme(
#'   path = ".",
#'   confluence_url = "https://confluence.example.invalid/...",
#'   jira_url = "https://jira.example.invalid/browse/ABC-123",
#'   overwrite_assets = TRUE
#' )
#' }
build_readme <- function(
    path = getwd(),
    template_file = system.file("templates", "README_template.Rmd", package = "shinyAppKit"),
    assets_dir = file.path("man", "figures"),
    overwrite_assets = FALSE,
    render = TRUE,
    quiet = TRUE,
    repo_url = NULL,
    confluence_url = NULL,
    jira_url = NULL,
    framework_docs = "https://intranet.example.invalid/leitstand/pi/rdocs/shinyAppKit/index.html",
    team_name = "AIDI TEAM",
    email = NULL
) {
  box::use(
    desc      [description],
    rmarkdown [render]
  )

  # ---------------------------------------------------------------------------
  # Preconditions
  # ---------------------------------------------------------------------------
  stopifnot(is.character(path), length(path) == 1L, nzchar(path))
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)

  desc_path <- file.path(path, "DESCRIPTION")
  if (!file.exists(desc_path)) {
    stop("No DESCRIPTION found at: ", desc_path, call. = FALSE)
  }
  if (!file.exists(template_file)) {
    stop("README template not found in package: ", template_file, call. = FALSE)
  }

  # ---------------------------------------------------------------------------
  # Read DESCRIPTION (source of truth)
  # ---------------------------------------------------------------------------
  d <- desc::description$new(file = desc_path)

  pkg_title <- d$get("Title")
  pkg_name  <- d$get("Package")
  pkg_desc  <- d$get("Description")

  # ------------------------------------------
  # Resolve repository URL
  # ------------------------------------------

  if (is.null(repo_url) || !nzchar(repo_url)) {

    repo <- .resolve_git_remote()
    repo <- .normalize_repo_url(repo)

    if (is.na(repo)) {

      message(
        "README generation notice: Could not resolve Git remote origin URL.\n",
        "Please replace '{{repo_url}}' manually in README."
      )

      repo_url <- "#"

    } else {

      repo_url <- repo

    }
  }
  # ---------------------------------------------------------------------------
  # Derive URLs (best-effort, deterministic)
  # ---------------------------------------------------------------------------
  .first_url <- function(x) {
    if (!is.character(x) || !length(x)) return(NA_character_)
    # URL fields can contain comma-separated entries
    x <- trimws(unlist(strsplit(x, ",", fixed = TRUE)))
    x <- x[nzchar(x)]
    if (!length(x)) return(NA_character_)
    x[[1]]
  }

  url_field <- suppressWarnings(d$get("URL"))
  bug_field <- suppressWarnings(d$get("BugReports"))

  derived_repo <- .first_url(url_field)
  if (is.na(derived_repo) || !nzchar(derived_repo)) derived_repo <- .first_url(bug_field)

  if (is.null(repo_url) || !nzchar(repo_url)) {
    repo_url <- if (!is.na(derived_repo)) derived_repo else "#"
  }
  if (is.null(confluence_url) || !nzchar(confluence_url)) confluence_url <- "#"
  if (is.null(jira_url) || !nzchar(jira_url)) jira_url <- "#"

  # Email: try maintainer/author email via desc helpers (best-effort)
  if (is.null(email) || !nzchar(email)) {
    email <- NA_character_
    # desc::description has helpers; guard because formats vary.
    email <- tryCatch({
      a <- d$get_author()
      if (is.list(a) && !is.null(a$email) && nzchar(a$email)) a$email else NA_character_
    }, error = function(e) NA_character_)

    if (is.na(email) || !nzchar(email)) {
      # Fallback: Maintainer field can include email in angle brackets
      maint <- tryCatch(d$get("Maintainer"), error = function(e) "")
      m <- regmatches(maint, regexpr("<[^>]+>", maint))
      if (length(m) && nzchar(m)) {
        email <- gsub("^<|>$", "", m)
      } else {
        email <- "#"
      }
    }
  }

  # ---------------------------------------------------------------------------
  # Copy badge assets (package -> repo)
  # ---------------------------------------------------------------------------
  assets_target <- file.path(path, assets_dir)
  if (!dir.exists(assets_target)) dir.create(assets_target, recursive = TRUE, showWarnings = FALSE)

  # Opinionated list: keep stable filenames used by templates.
  # Put your assets under inst/templates/badges/ in the package.
  assets_source_dir <- system.file("templates", "badges", package = "shinyAppKit")
  if (!dir.exists(assets_source_dir)) {
    # If you keep them directly under inst/templates/, adjust here.
    assets_source_dir <- system.file("templates", package = "shinyAppKit")
  }

  required_assets <- c(
    "icon_gitea.svg",
    "icon_confluence.svg",
    "icon_jira.svg",
    "shinyAppKit_badges_transparent.png"
  )

  assets_copied <- character(0)
  for (f in required_assets) {
    src <- file.path(assets_source_dir, f)
    dst <- file.path(assets_target, f)

    if (!file.exists(src)) {
      warning("Missing badge asset in package: ", src, call. = FALSE)
      next
    }
    if (file.exists(dst) && !isTRUE(overwrite_assets)) next

    ok <- file.copy(src, dst, overwrite = TRUE)
    if (isTRUE(ok)) assets_copied <- c(assets_copied, dst)
  }

  # ---------------------------------------------------------------------------
  # Render template -> README.Rmd
  # ---------------------------------------------------------------------------
  template_lines <- readLines(template_file, warn = FALSE, encoding = "UTF-8")
  template_text <- paste(template_lines, collapse = "\n")

  replacements <- list(
    "{{package_name}}"  = pkg_name,
    "{{title}}"         = pkg_title,
    "{{description}}"   = pkg_desc,
    "{{repo_url}}"      = repo_url,
    "{{confluence_url}}"= confluence_url,
    "{{jira_url}}"      = jira_url,
    "{{framework_docs}}"= framework_docs,
    "{{team_name}}"     = team_name,
    "{{email}}"         = email
  )

  # Deterministic replace: fixed = TRUE avoids regex pitfalls.
  for (k in names(replacements)) {
    template_text <- gsub(k, replacements[[k]], template_text, fixed = TRUE)
  }

  readme_rmd <- file.path(path, "README.Rmd")
  writeLines(strsplit(template_text, "\n", fixed = TRUE)[[1]], readme_rmd, useBytes = TRUE)

  # ---------------------------------------------------------------------------
  # Render README.md (controlled working directory for relative assets)
  # ---------------------------------------------------------------------------
  readme_md <- file.path(path, "README.md")

  if (isTRUE(render)) {
    old_wd <- getwd()
    on.exit(setwd(old_wd), add = TRUE)
    setwd(path)

    rmarkdown::render(
      input = "README.Rmd",
      output_format = "github_document",
      output_file = "README.md",
      quiet = isTRUE(quiet),
      clean = TRUE,
      envir = new.env(parent = globalenv())
    )
  }

  invisible(list(
    readme_rmd = readme_rmd,
    readme_md = readme_md,
    assets_copied = assets_copied
  ))
}
