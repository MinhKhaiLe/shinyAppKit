# build.R
#
# Public build orchestrator.

#' Build documentation and publish a pkgdown site (sandboxed, offline)
#'
#' Orchestrates a full documentation build for the project:
#'
#' - generates Rd and NAMESPACE via \pkg{roxygen2}
#' - builds a pkgdown site via \pkg{pkgdown}
#' - deploys the generated site to an intranet destination
#'
#' The repository is never modified. All operations run inside a
#' temporary **sandbox copy** of the project.
#'
#' # Mental model
#'
#' The build system operates on three layers:
#'
#' * **Repository** - source of truth edited by humans
#' * **Sandbox** - temporary workspace where all build mutations occur
#' * **Intranet** - published mirror of the generated documentation
#'
#' Build inputs come from the repository.
#' Build artifacts are produced in the sandbox and mirrored to the intranet.
#'
#' # Pipeline overview
#'
#' The build executes a deterministic sequence:
#'
#' 1. reconcile `DESCRIPTION` Imports from code usage
#' 2. optionally synchronize `renv.lock`
#' 3. optionally rewrite intranet package URLs
#' 4. verify Imports/Depends are installed
#' 5. flatten `R/` subfolders (sandbox-only)
#' 6. generate Rd and NAMESPACE via \pkg{roxygen2}
#' 7. materialize vignette area landing pages
#' 8. flatten vignette area folders
#' 9. hide original vignette folders
#' 10. disable hidden vignette sources
#' 11. generate `_pkgdown.yml`
#' 12. build pkgdown site (offline)
#' 13. deploy site to intranet
#'
#' Earlier stages establish build contracts. Later stages consume them.
#'
#' # Design rules
#'
#' The build pipeline enforces several constraints:
#'
#' * The repository must never be modified.
#' * `_pkgdown.yml` is generated dynamically in the sandbox.
#' * Internet access is disabled during the pkgdown build.
#' * Missing Imports or Depends fail early.
#' * `box` is temporarily removed from Imports during roxygenise
#'   to avoid namespace attach errors.
#'
#' # Vignettes policy
#'
#' Vignettes follow a **flatten-only** structure.
#'
#' Source files are organized by area:
#'
#' ```
#' vignettes/<area>/...
#' ```
#'
#' During build, shadow copies are generated:
#'
#' ```
#' vignettes/<area>__*.Rmd
#' ```
#'
#' pkgdown consumes only the flattened files.
#' Original area folders are hidden in the sandbox to avoid duplicate slugs.
#'
#' # Reference navigation
#'
#' Reference sections are derived from actual Rd topics in `man/`.
#' The `preferred` argument influences group ordering only.
#'
#' @param path Character scalar. Project root directory containing `DESCRIPTION`.
#'
#' @param destination_root Character scalar. Root directory where the built
#' documentation site will be deployed.
#'
#' @param base_url Character scalar. Base URL used when generating pkgdown links.
#'
#' @param mode Character scalar. Build mode:
#' \describe{
#'   \item{"release"}{Deploy documentation to `<pkg>/`.}
#'   \item{"dev"}{Deploy documentation to `<pkg>/dev/`.}
#' }
#'
#' @param clean Logical. If `TRUE`, removes the sandbox `docs/` directory before
#' building.
#'
#' @param verbose Character scalar controlling console output:
#' \describe{
#'   \item{"stage"}{Print stage headers.}
#'   \item{"full"}{Print detailed logs.}
#'   \item{"quiet"}{Minimal output.}
#' }
#'
#' @param preferred Character vector. Preferred ordering of reference groups
#' derived from `R/` topics. Only affects display order, not grouping logic.
#'
#' @return
#' Invisibly returns a list containing:
#'
#' \describe{
#'   \item{sandbox_path}{Temporary sandbox directory used for the build.}
#'   \item{docs_dir}{Location of the generated pkgdown site inside the sandbox.}
#'   \item{deploy_path}{Final intranet deployment directory.}
#' }
#'
#' @examples
#' \dontrun{
#'
#' build(
#'   path = ".",
#'   destination_root = "/common/department/pi/intranet/leitstand/pi/rdocs",
#'   base_url = "https://intranet.example.invalid/leitstand/pi/rdocs/",
#'   mode = "dev",
#'   verbose = "stage"
#' )
#'
#' }
#'
#' @export
build <- function(
    path = getwd(),
    destination_root = "/common/department/pi/intranet/leitstand/pi/rdocs",
    base_url = "https://intranet.example.invalid/leitstand/pi/rdocs/",
    mode = c("release", "dev"),
    clean = TRUE,
    verbose = c("stage", "full", "quiet"),
    preferred = c("modules", "pages", "layout", "functions", "sql", "data", "Other")
) {
  mode    <- match.arg(mode)
  verbose <- match.arg(verbose)

  # .............................................................................................
  # Build-time deps (fail early, fail loud)                                                  ----
  # .............................................................................................
  .build_require("desc")
  .build_require("roxygen2")
  .build_require("pkgdown")
  .build_require("yaml")

  path <- normalizePath(path, mustWork = TRUE)

  .build_assert_file(file.path(path, "DESCRIPTION"), "No DESCRIPTION found.")
  d <- desc::description$new(file = file.path(path, "DESCRIPTION"))
  pkg <- d$get("Package")
  title <- d$get("Title")
  if (!nzchar(pkg)) stop("DESCRIPTION has no Package field.", call. = FALSE)
  if (!nzchar(title)) title <- pkg

  .build_assert_dir(destination_root, "destination_root does not exist and cannot be created.")

  # .............................................................................................
  # Sandbox (build workspace)                                                               ----
  # .............................................................................................
  sandbox <- .build_create_sandbox(path = path, pkg = pkg)

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)

  setwd(sandbox)

  old_box_path <- getOption("box.path")
  on.exit(options(box.path = old_box_path), add = TRUE)

  options(box.path = normalizePath(".", winslash = "/", mustWork = TRUE))

  if (verbose != "quiet") message("SANDBOX: ", sandbox)

  .build_offline_guard()
  .build_no_internet_guards()

  # .............................................................................................
  # Cleanup stack (LIFO, always runs)                                                        ----
  # .............................................................................................
  cleanup <- .build_cleanup_stack()
  on.exit(.build_cleanup_run(cleanup), add = TRUE)

  # Capture vignette areas once (must happen BEFORE hiding/renaming).
  areas <- .build_vignettes_areas(vignettes_dir = "vignettes")

  # Deterministic UX.
  n <- 14L
  i <- 0L

  # .............................................................................................
  # 1) Reconcile Imports (DESCRIPTION)                                                       ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Reconcile Imports (DESCRIPTION)", function() {
    if (!exists("reconcile_imports_from_code", mode = "function")) {
      stop("Missing function `reconcile_imports_from_code()` in build environment.", call. = FALSE)
    }

    ignore_packages <- .build_reconcile_ignore_packages(
      desc_file = "DESCRIPTION",
      pkg = pkg
    )

    reconcile_imports_from_code(
      pkg_root     = ".",
      clean_unused = TRUE,
      scan_paths   = c("R", "global.R", "server.R", "ui.R", "app.R", "inst"),
      ignore       = ignore_packages,
      add_versions = TRUE,
      verbose      = (verbose != "quiet")
    )

    invisible(TRUE)
  }, verbose = verbose)

  # .............................................................................................
  # 2) Optional: renv.lock sync                                                              ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Sync renv.lock (optional)", function() {
    if (requireNamespace("renv", quietly = TRUE) &&
        !is.null(tryCatch(renv::project(), error = function(e) NULL))) {
      .build_renv_lock_sync(pkg_root = getwd(), explicit = TRUE)
    }
    invisible(TRUE)
  }, verbose = verbose)

  # .............................................................................................
  # 3) Optional: rewrite renv.lock URLs for intranet                                         ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Update renv.lock (Internal URLs, optional)", function() {
    lock_path <- file.path(getwd(), "renv.lock")
    if (!file.exists(lock_path)) return(invisible(TRUE))

    if (!exists("update_repository_metadata", mode = "function")) return(invisible(TRUE))

    tryCatch(
      {
        update_repository_metadata(lock_path)
        invisible(TRUE)
      },
      error = function(e) {
        warning("Failed to update Internal URLs in renv.lock: ", conditionMessage(e), call. = FALSE)
        invisible(TRUE)
      }
    )
  }, verbose = verbose)

  # .............................................................................................
  # 4) Fail fast if Imports/Depends are not installed                                        ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Verify Imports/Depends installed", function() {
    .build_fail_if_missing_imports(desc_file = "DESCRIPTION")
    invisible(TRUE)
  }, verbose = verbose)

  # .............................................................................................
  # 5) Flatten R/ subfolders (sandbox-only)                                                  ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Flatten R/ subfolders", function() {
    flat_files <- .build_flatten_R_subdirs("R")

    # Cleanup: remove shadow files even if later steps fail.
    if (length(flat_files)) {
      .build_cleanup_add(cleanup, function() {
        unlink(flat_files, force = TRUE)
        invisible(TRUE)
      })
    }

    invisible(TRUE)
  }, verbose = verbose)

  # .............................................................................................
  # 6) Roxygenise (Rd + NAMESPACE)                                                           ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Roxygenise (Rd + NAMESPACE)", function() {
    .build_desc_drop_import(desc_file = "DESCRIPTION", pkg = "box")

    # Always restore Imports even if roxygenise fails.
    .build_cleanup_add(cleanup, function() {
      .build_desc_ensure_import(desc_file = "DESCRIPTION", pkg = "box", pin_installed = TRUE)
      invisible(TRUE)
    })

    roxygen2::roxygenise(
      load    = "source",
      roclets = c("rd", "namespace"),
      clean   = TRUE
    )

    # Restoration is also executed by cleanup, but do it now for clarity.
    .build_desc_ensure_import(desc_file = "DESCRIPTION", pkg = "box", pin_installed = TRUE)

    invisible(TRUE)
  }, verbose = verbose)

  # .............................................................................................
  # 7) Vignettes flatten-only pipeline                                                       ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Materialize area landings (vignettes/<area>__index.*)", function() {
    .build_materialize_area_landings(vignettes_dir = "vignettes", areas = areas)
    invisible(TRUE)
  }, verbose = verbose)

  .build_step(i <- i + 1L, n, "Flatten vignettes area folders (sandbox)", function() {
    .build_flatten_vignettes_areas(vignettes_dir = "vignettes", areas = areas)
    invisible(TRUE)
  }, verbose = verbose)

  .build_step(i <- i + 1L, n, "Hide vignette area folders (flatten-only)", function() {
    .build_hide_vignettes_area_dirs(vignettes_dir = "vignettes", areas = areas)
    invisible(TRUE)
  }, verbose = verbose)

  .build_step(i <- i + 1L, n, "Disable hidden vignette sources (flatten-only)", function() {
    .build_disable_vignettes_in_hidden_areas(vignettes_dir = "vignettes")
    invisible(TRUE)
  }, verbose = verbose)

  # Optional link rewriting (only if you actually need it).
  # .build_step(i <- i + 1L, n, "Rewrite portal links (flatten-only, optional)", function() {
  #   .build_rewrite_portal_links_flatten(vignettes_dir = "vignettes", areas = areas)
  #   invisible(TRUE)
  # }, verbose = verbose)

  # .............................................................................................
  # 8) Generate _pkgdown.yml (sandbox-owned)                                                 ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Generate _pkgdown.yml", function() {
    groups <- .build_groups_from_man(man_dir = "man", preferred = preferred)

    base_url <- if (grepl("/$", base_url)) base_url else paste0(base_url, "/")
    site_url <- if (identical(mode, "dev")) paste0(base_url, pkg, "/dev") else paste0(base_url, pkg)
    dev_mode <- if (identical(mode, "dev")) "devel" else "release"

    # Ensure framework assets are present in sandbox before discovery.
    .build_pkgdown_assets_sync(destination_dir = file.path("pkgdown", "assets"),
                               verbose = (verbose != "quiet"))

    .build_pkgdown_extra_css_write(pkgdown_dir = "pkgdown")

    spec <- .build_pkgdown_spec_base(
      title    = title,
      site_url = site_url,
      dev_mode = dev_mode
    )

    spec <- .build_pkgdown_spec_articles(spec = spec, areas = areas)
    spec <- .build_pkgdown_spec_reference(spec = spec, groups = groups)
    spec <- .build_pkgdown_spec_extend(spec = spec, context = list(areas = areas))

    .build_pkgdown_yaml_write(spec, path = "_pkgdown.yml")

    invisible(TRUE)
  }, verbose = verbose)

  if (isTRUE(clean) && dir.exists("docs")) unlink("docs", recursive = TRUE, force = TRUE)

  # .............................................................................................
  # 9) pkgdown build (offline)                                                               ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "pkgdown build (offline)", function() {
    .build_pkgdown_build(verbose = verbose)
    invisible(TRUE)
  }, verbose = verbose)

  docs_root <- file.path(sandbox, "docs")
  if (!dir.exists(docs_root)) stop("pkgdown did not create docs/ in sandbox.", call. = FALSE)

  docs_dir <- if (identical(mode, "dev")) {
    dev_dir <- file.path(docs_root, "dev")
    if (!dir.exists(dev_dir)) stop("pkgdown did not create docs/dev/ in sandbox (dev mode).", call. = FALSE)
    dev_dir
  } else {
    docs_root
  }

  target <- file.path(destination_root, pkg)
  if (identical(mode, "dev")) target <- file.path(target, "dev")

  # .............................................................................................
  # 10) Deploy to intranet                                                                   ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Deploy to intranet", function() {
    .build_deploy_mirror(docs_dir = docs_dir, target = target)
    invisible(TRUE)
  }, verbose = verbose)

  if (verbose != "quiet") message("[OK] Deployed to: ", target)
  # .............................................................................................
  # 11) Permissions (intranet)                                                               ----
  # .............................................................................................
  .build_step(i <- i + 1L, n, "Set intranet permissions (chmod 777)", function() {
    .build_chmod_recursive(path = target, mode = "777")
    invisible(TRUE)
  }, verbose = verbose)

  invisible(list(
    sandbox_path = sandbox,
    docs_dir     = docs_dir,
    deploy_path  = target
  ))
}
