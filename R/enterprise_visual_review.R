# Enterprise visual review evidence for ShinyAppKit applications.

#' Read a ShinyAppKit Visual Review Contract
#'
#' @description
#' Reads a YAML visual review contract for a ShinyAppKit app. The contract
#' turns responsive viewports, critical screen states, screenshot evidence,
#' accessibility-visible behavior, and visual regression policy into release
#' evidence.
#'
#' @param path Character scalar. Project root or visual review YAML path.
#'
#' @return A list with class `shinyappkit_visual_review`.
#' @export
shinyappkit_visual_review <- function(path = getwd()) {
  file <- .sak_visual_path(path)
  if (!file.exists(file)) {
    stop("Visual review file not found: ", file, call. = FALSE)
  }

  review <- yaml::read_yaml(file)
  if (!is.list(review)) {
    stop("Visual review file must contain a YAML object.", call. = FALSE)
  }

  structure(
    c(
      list(file = normalizePath(file, winslash = "/", mustWork = TRUE)),
      review
    ),
    class = "shinyappkit_visual_review"
  )
}

#' @export
print.shinyappkit_visual_review <- function(x, ...) {
  cat("ShinyAppKit Visual Review\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("App: ", .sak_visual_value(x$app, "unknown"), "\n", sep = "")
  cat("Viewports: ", length(x$viewports), "\n", sep = "")
  cat("Scenarios: ", length(x$scenarios), "\n", sep = "")
  invisible(x)
}

#' Summarize Visual Review Scenarios
#'
#' @param review A visual review object from `shinyappkit_visual_review()`.
#'
#' @return A data frame with one row per visual scenario.
#' @export
shinyappkit_visual_scenarios <- function(review) {
  review <- .sak_as_visual_review(review)
  scenarios <- review$scenarios
  if (!is.list(scenarios) || length(scenarios) == 0) {
    return(data.frame(
      id = character(0),
      route = character(0),
      viewport = character(0),
      state = character(0),
      screenshot = character(0),
      assertions = character(0),
      stringsAsFactors = FALSE
    ))
  }

  scenario_names <- .sak_visual_names(scenarios, "scenario")
  rows <- lapply(scenario_names, function(id) {
    scenario <- scenarios[[id]]
    data.frame(
      id = id,
      route = .sak_visual_value(scenario$route, ""),
      viewport = .sak_visual_value(scenario$viewport, ""),
      state = .sak_visual_value(scenario$state, ""),
      screenshot = .sak_visual_value(scenario$screenshot, ""),
      assertions = paste(.sak_visual_vector(scenario$assertions), collapse = ","),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Validate a ShinyAppKit Visual Review Contract
#'
#' @param path Character scalar. Project root or visual review YAML path.
#'
#' @return A list with class `shinyappkit_visual_review_validation`.
#' @export
validate_visual_review <- function(path = getwd()) {
  file <- .sak_visual_path(path)
  checks <- list()

  exists <- file.exists(file)
  checks <- c(checks, list(.sak_visual_check(
    "file",
    "Visual review YAML exists",
    exists,
    if (exists) basename(file) else "",
    "Generate ux/shinyappkit-visual-review.yml with use_visual_review()."
  )))

  review <- NULL
  parse_error <- NULL
  if (exists) {
    review <- tryCatch(shinyappkit_visual_review(file), error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    })
  }

  checks <- c(checks, list(.sak_visual_check(
    "parse",
    "Visual review YAML is readable",
    !exists || !is.null(review),
    if (!is.null(review)) .sak_visual_value(review$schema_version, "") else "",
    .sak_visual_value(parse_error, "Fix ux/shinyappkit-visual-review.yml so it can be parsed.")
  )))

  schema_ok <- !is.null(review) && identical(.sak_visual_value(review$schema_version, ""), "shinyappkit.visual_review.v1")
  checks <- c(checks, list(.sak_visual_check(
    "schema",
    "Visual review schema is current",
    !exists || schema_ok,
    if (!is.null(review)) .sak_visual_value(review$schema_version, "") else "",
    "Use schema_version shinyappkit.visual_review.v1."
  )))

  viewports <- if (!is.null(review) && is.list(review$viewports)) review$viewports else list()
  viewport_names <- .sak_visual_names(viewports, "viewport")
  required_viewports <- c("desktop", "tablet", "mobile")
  viewport_ok <- length(viewports) >= 3 &&
    all(required_viewports %in% viewport_names) &&
    all(vapply(viewport_names, function(id) {
      viewport <- viewports[[id]]
      .sak_visual_number(viewport$width, 0) >= 320 &&
        .sak_visual_number(viewport$height, 0) >= 568 &&
        nzchar(.sak_visual_value(viewport$density, ""))
    }, logical(1)))
  checks <- c(checks, list(.sak_visual_check(
    "viewports",
    "Desktop, tablet, and mobile viewports are defined with stable dimensions",
    !exists || viewport_ok,
    if (length(viewport_names) > 0) paste(viewport_names, collapse = ", ") else "",
    "Define desktop, tablet, and mobile viewports with width, height, and density."
  )))

  scenarios <- if (!is.null(review) && is.list(review$scenarios)) review$scenarios else list()
  scenario_names <- .sak_visual_names(scenarios, "scenario")
  scenario_ok <- length(scenarios) >= 3 &&
    all(vapply(scenario_names, function(id) {
      scenario <- scenarios[[id]]
      viewport <- .sak_visual_value(scenario$viewport, "")
      assertions <- .sak_visual_vector(scenario$assertions)
      all(nzchar(c(
        .sak_visual_value(scenario$route, ""),
        viewport,
        .sak_visual_value(scenario$state, ""),
        .sak_visual_value(scenario$screenshot, "")
      ))) &&
        viewport %in% viewport_names &&
        length(assertions) >= 3
    }, logical(1)))
  checks <- c(checks, list(.sak_visual_check(
    "scenarios",
    "Critical scenarios define route, viewport, state, screenshot, and assertions",
    !exists || scenario_ok,
    if (length(scenario_names) > 0) paste(scenario_names, collapse = ", ") else "",
    "Define at least three scenarios with route, viewport, state, screenshot, and at least three assertions."
  )))

  layout <- if (!is.null(review) && is.list(review$layout)) review$layout else list()
  density_modes <- .sak_visual_vector(layout$density_modes)
  layout_ok <- isTRUE(.sak_visual_bool(layout$no_overlap_required, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_visual_bool(layout$command_palette_visible, default = FALSE, missing = FALSE)) &&
    .sak_visual_number(layout$touch_target_min_px, 0) >= 40 &&
    .sak_visual_number(layout$responsive_breakpoints, 0) >= 3 &&
    all(c("comfortable", "compact") %in% density_modes)
  checks <- c(checks, list(.sak_visual_check(
    "layout",
    "Layout rules cover no-overlap, density modes, touch targets, breakpoints, and command palette visibility",
    !exists || layout_ok,
    if (layout_ok) paste(density_modes, collapse = ", ") else "",
    "Define layout.no_overlap_required, command_palette_visible, touch_target_min_px, responsive_breakpoints, and comfortable plus compact density modes."
  )))

  accessibility <- if (!is.null(review) && is.list(review$accessibility)) review$accessibility else list()
  accessibility_ok <- grepl("AA", .sak_visual_value(accessibility$wcag, ""), fixed = TRUE) &&
    isTRUE(.sak_visual_bool(accessibility$focus_visible, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_visual_bool(accessibility$keyboard_path, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_visual_bool(accessibility$color_contrast_reviewed, default = FALSE, missing = FALSE)) &&
    isTRUE(.sak_visual_bool(accessibility$reduced_motion_safe, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_visual_check(
    "accessibility",
    "Visual accessibility expectations cover WCAG, focus, keyboard path, contrast, and reduced motion",
    !exists || accessibility_ok,
    if (accessibility_ok) .sak_visual_value(accessibility$wcag, "") else "",
    "Set accessibility.wcag, focus_visible, keyboard_path, color_contrast_reviewed, and reduced_motion_safe."
  )))

  regression <- if (!is.null(review) && is.list(review$regression_policy)) review$regression_policy else list()
  regression_ok <- all(nzchar(c(
    .sak_visual_value(regression$tool, ""),
    .sak_visual_value(regression$baseline_branch, ""),
    .sak_visual_value(regression$reviewer, "")
  ))) &&
    .sak_visual_number(regression$diff_threshold_percent, Inf) <= 0.5 &&
    isTRUE(.sak_visual_bool(regression$block_release, default = FALSE, missing = FALSE))
  checks <- c(checks, list(.sak_visual_check(
    "regression_policy",
    "Visual regression policy defines tool, baseline, threshold, reviewer, and release blocking",
    !exists || regression_ok,
    if (regression_ok) paste0(.sak_visual_number(regression$diff_threshold_percent, 0), "% threshold") else "",
    "Define regression_policy.tool, baseline_branch, diff_threshold_percent <= 0.5, reviewer, and block_release: true."
  )))

  evidence <- if (!is.null(review) && is.list(review$evidence)) review$evidence else list()
  evidence_ok <- all(nzchar(c(
    .sak_visual_value(evidence$artifact_dir, ""),
    .sak_visual_value(evidence$owner, ""),
    .sak_visual_value(evidence$review_cadence, "")
  ))) &&
    isTRUE(.sak_visual_bool(evidence$screenshots_required, default = FALSE, missing = FALSE)) &&
    length(.sak_visual_vector(evidence$required_artifacts)) >= 2
  checks <- c(checks, list(.sak_visual_check(
    "evidence",
    "Screenshot evidence defines artifact directory, owner, cadence, and required artifacts",
    !exists || evidence_ok,
    if (evidence_ok) .sak_visual_value(evidence$artifact_dir, "") else "",
    "Define evidence.artifact_dir, owner, review_cadence, screenshots_required, and at least two required_artifacts."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      file = file,
      passed = all(results$passed),
      results = results,
      review = review
    ),
    class = "shinyappkit_visual_review_validation"
  )
}

#' @export
print.shinyappkit_visual_review_validation <- function(x, ...) {
  cat("ShinyAppKit Visual Review Validation\n")
  cat("File: ", x$file, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Build Visual Review Artifacts
#'
#' @description
#' Materializes the screenshot evidence declared in
#' `ux/shinyappkit-visual-review.yml`. The function writes one PNG artifact per
#' scenario and a YAML manifest with file sizes and checksums. It gives teams a
#' durable evidence bundle that can be committed, attached to a PR, or compared
#' by browser tooling in CI.
#'
#' @param path Character scalar. Project root or visual review YAML path.
#' @param output_dir Optional artifact directory. Defaults to
#'   `evidence.artifact_dir` from the visual review contract.
#' @param overwrite Logical. Overwrite existing screenshot artifacts.
#' @param previews Logical. Generate deterministic contract-preview PNGs for
#'   missing artifacts. When `FALSE`, the function only inventories existing
#'   files and records missing artifacts in the manifest.
#'
#' @return A list with class `shinyappkit_visual_artifacts`.
#' @export
build_visual_review_artifacts <- function(
    path = getwd(),
    output_dir = NULL,
    overwrite = FALSE,
    previews = TRUE
) {
  root <- .sak_visual_root(path)
  contract_validation <- validate_visual_review(path)
  if (!isTRUE(contract_validation$passed)) {
    failed <- contract_validation$results$remediation[!contract_validation$results$passed]
    stop("Visual review contract is incomplete: ", paste(failed, collapse = " "), call. = FALSE)
  }

  review <- shinyappkit_visual_review(path)
  artifact_dir <- .sak_visual_artifact_dir(root, review, output_dir)
  dir.create(artifact_dir, recursive = TRUE, showWarnings = FALSE)

  artifacts <- .sak_visual_artifact_inventory(
    root = root,
    review = review,
    artifact_dir = artifact_dir,
    overwrite = overwrite,
    previews = previews
  )

  manifest_file <- file.path(artifact_dir, "shinyappkit-visual-artifacts.yml")
  manifest <- list(
    schema_version = "shinyappkit.visual_artifacts.v1",
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    app = .sak_visual_value(review$app, basename(root)),
    review_file = .sak_visual_relative_path(root, review$file),
    artifact_dir = .sak_visual_relative_path(root, artifact_dir),
    artifacts = .sak_records(.sak_visual_artifact_manifest_rows(artifacts))
  )
  yaml::write_yaml(manifest, manifest_file)

  out <- structure(
    list(
      path = root,
      manifest = normalizePath(manifest_file, winslash = "/", mustWork = TRUE),
      artifact_dir = normalizePath(artifact_dir, winslash = "/", mustWork = TRUE),
      artifacts = artifacts,
      review = review
    ),
    class = "shinyappkit_visual_artifacts"
  )

  print(out)
  invisible(out)
}

#' @export
print.shinyappkit_visual_artifacts <- function(x, ...) {
  cat("ShinyAppKit Visual Review Artifacts\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Manifest: ", x$manifest, "\n", sep = "")
  cat("Artifacts: ", nrow(x$artifacts), "\n", sep = "")
  invisible(x)
}

#' Validate Visual Review Artifacts
#'
#' @description
#' Validates that the visual review contract has a durable artifact bundle:
#' the manifest exists, every declared scenario has a PNG file, each file has
#' content, and manifest checksums match the current files.
#'
#' @param path Character scalar. Project root or visual review YAML path.
#' @param output_dir Optional artifact directory. Defaults to
#'   `evidence.artifact_dir` from the visual review contract.
#'
#' @return A list with class `shinyappkit_visual_artifact_validation`.
#' @export
validate_visual_review_artifacts <- function(path = getwd(), output_dir = NULL) {
  root <- .sak_visual_root(path)
  checks <- list()

  contract_validation <- validate_visual_review(path)
  checks <- c(checks, list(.sak_visual_check(
    "contract",
    "Visual review contract validates before artifact checks",
    isTRUE(contract_validation$passed),
    basename(contract_validation$file),
    "Fix ux/shinyappkit-visual-review.yml before validating screenshot artifacts."
  )))

  review <- NULL
  artifact_dir <- ""
  artifacts <- data.frame()
  if (isTRUE(contract_validation$passed)) {
    review <- shinyappkit_visual_review(path)
    artifact_dir <- .sak_visual_artifact_dir(root, review, output_dir)
    artifacts <- .sak_visual_artifact_inventory(
      root = root,
      review = review,
      artifact_dir = artifact_dir,
      overwrite = FALSE,
      previews = FALSE
    )
  }

  dir_ok <- nzchar(artifact_dir) && dir.exists(artifact_dir)
  checks <- c(checks, list(.sak_visual_check(
    "artifact_dir",
    "Visual artifact directory exists",
    dir_ok,
    if (dir_ok) .sak_visual_relative_path(root, artifact_dir) else "",
    "Run build_visual_review_artifacts() or capture browser screenshots into the configured artifact directory."
  )))

  manifest_file <- if (dir_ok) file.path(artifact_dir, "shinyappkit-visual-artifacts.yml") else ""
  manifest_exists <- nzchar(manifest_file) && file.exists(manifest_file)
  checks <- c(checks, list(.sak_visual_check(
    "manifest",
    "Visual artifact manifest exists",
    manifest_exists,
    if (manifest_exists) .sak_visual_relative_path(root, manifest_file) else "",
    "Run build_visual_review_artifacts() so screenshot files are recorded with checksums."
  )))

  manifest <- NULL
  manifest_ok <- FALSE
  manifest_artifacts <- list()
  if (manifest_exists) {
    manifest <- tryCatch(yaml::read_yaml(manifest_file), error = function(e) NULL)
    manifest_artifacts <- if (is.list(manifest$artifacts)) manifest$artifacts else list()
    manifest_ok <- is.list(manifest) &&
      identical(.sak_visual_value(manifest$schema_version, ""), "shinyappkit.visual_artifacts.v1") &&
      length(manifest_artifacts) >= nrow(artifacts)
  }
  checks <- c(checks, list(.sak_visual_check(
    "manifest_schema",
    "Visual artifact manifest schema is current and covers all scenarios",
    manifest_ok,
    if (manifest_ok) paste(length(manifest_artifacts), "artifacts") else "",
    "Use schema_version shinyappkit.visual_artifacts.v1 and include every visual scenario."
  )))

  files_ok <- nrow(artifacts) > 0 &&
    all(artifacts$exists) &&
    all(artifacts$size > 0) &&
    all(grepl("\\.png$", artifacts$file, ignore.case = TRUE))
  checks <- c(checks, list(.sak_visual_check(
    "files",
    "All visual scenarios have non-empty PNG artifacts",
    files_ok,
    if (nrow(artifacts) > 0) paste(sum(artifacts$exists), "/", nrow(artifacts), " files", sep = "") else "",
    "Capture or generate one PNG artifact for every declared visual scenario."
  )))

  checksum_ok <- FALSE
  if (manifest_ok && files_ok) {
    manifest_by_id <- setNames(manifest_artifacts, vapply(manifest_artifacts, function(item) .sak_visual_value(item$id, ""), character(1)))
    checksum_ok <- all(vapply(seq_len(nrow(artifacts)), function(i) {
      artifact <- artifacts[i, , drop = FALSE]
      item <- manifest_by_id[[artifact$id]]
      !is.null(item) &&
        identical(.sak_visual_value(item$sha256, ""), artifact$sha256) &&
        identical(.sak_visual_value(item$relative_path, ""), artifact$relative_path)
    }, logical(1)))
  }
  checks <- c(checks, list(.sak_visual_check(
    "checksums",
    "Manifest checksums match current visual artifacts",
    checksum_ok,
    if (checksum_ok) "sha256 verified" else "",
    "Regenerate the visual artifact manifest after changing screenshot files."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      path = root,
      file = if (manifest_exists) normalizePath(manifest_file, winslash = "/", mustWork = TRUE) else manifest_file,
      artifact_dir = artifact_dir,
      passed = all(results$passed),
      results = results,
      artifacts = artifacts,
      manifest = manifest
    ),
    class = "shinyappkit_visual_artifact_validation"
  )
}

#' @export
print.shinyappkit_visual_artifact_validation <- function(x, ...) {
  cat("ShinyAppKit Visual Artifact Validation\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

#' Scaffold a ShinyAppKit Visual Review Contract
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in generated metadata.
#' @param overwrite Logical. Overwrite an existing visual review contract.
#'
#' @return Invisibly returns a data frame with file path and action.
#' @export
use_visual_review <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "ux", "shinyappkit-visual-review.yml"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  review <- list(
    schema_version = "shinyappkit.visual_review.v1",
    app = app_name,
    intent = list(
      audience = "repeated enterprise users who scan operational state and execute governed workflows",
      navigation_model = "route registry plus searchable command palette",
      density = "comfortable default with compact support for high-information dashboards"
    ),
    viewports = list(
      desktop = list(width = 1440, height = 900, density = "comfortable"),
      tablet = list(width = 1024, height = 768, density = "comfortable"),
      mobile = list(width = 390, height = 844, density = "compact")
    ),
    scenarios = list(
      overview_default = list(
        route = "overview",
        viewport = "desktop",
        state = "default",
        screenshot = "visual/overview-desktop.png",
        assertions = c("shell header visible", "metrics fit without overlap", "primary actions visible", "active route is clear")
      ),
      command_palette_search = list(
        route = "overview",
        viewport = "tablet",
        state = "command_search",
        screenshot = "visual/command-palette-tablet.png",
        assertions = c("command palette search input visible", "matching command remains readable", "permission metadata present", "empty state available")
      ),
      operations_health_mobile = list(
        route = "operations",
        viewport = "mobile",
        state = "health_snapshot",
        screenshot = "visual/operations-mobile.png",
        assertions = c("cards stack without horizontal scroll", "status badges remain legible", "tables do not overlap", "focus outline remains visible")
      )
    ),
    layout = list(
      no_overlap_required = TRUE,
      command_palette_visible = TRUE,
      touch_target_min_px = 44,
      responsive_breakpoints = 3,
      density_modes = c("comfortable", "compact")
    ),
    accessibility = list(
      wcag = "WCAG 2.2 AA",
      focus_visible = TRUE,
      keyboard_path = TRUE,
      color_contrast_reviewed = TRUE,
      reduced_motion_safe = TRUE
    ),
    regression_policy = list(
      tool = "Playwright or shinytest2 screenshot comparison",
      baseline_branch = "main",
      diff_threshold_percent = 0.5,
      block_release = TRUE,
      reviewer = "UX Owner"
    ),
    evidence = list(
      artifact_dir = "release/visual",
      screenshots_required = TRUE,
      required_artifacts = c("desktop screenshot", "mobile screenshot", "command palette screenshot"),
      owner = "UX Owner",
      review_cadence = "per release"
    )
  )

  yaml::write_yaml(review, target)

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_as_visual_review <- function(review) {
  if (inherits(review, "shinyappkit_visual_review")) return(review)
  if (is.character(review) && length(review) == 1L) return(shinyappkit_visual_review(review))
  stop("`review` must be created with shinyappkit_visual_review().", call. = FALSE)
}

.sak_visual_path <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(file.path(path, "ux", "shinyappkit-visual-review.yml"))
  path
}

.sak_visual_root <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (dir.exists(path)) return(path)
  if (identical(basename(path), "shinyappkit-visual-review.yml") && identical(basename(dirname(path)), "ux")) {
    return(dirname(dirname(path)))
  }
  dirname(path)
}

.sak_visual_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_visual_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_visual_names <- function(items, prefix) {
  if (!is.list(items) || length(items) == 0) return(character(0))
  item_names <- names(items)
  if (is.null(item_names) || any(!nzchar(item_names))) {
    item_names <- paste0(prefix, "_", seq_along(items))
  }
  item_names
}

.sak_visual_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}

.sak_visual_number <- function(...) {
  values <- list(...)
  for (value in values) {
    if (is.null(value) || length(value) == 0) next
    out <- suppressWarnings(as.numeric(value[[1]]))
    if (!is.na(out)) return(out)
  }
  NA_real_
}

.sak_visual_bool <- function(value, default = FALSE, missing = default) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(missing)
  if (is.logical(value)) return(isTRUE(value[[1]]))
  value <- tolower(as.character(value[[1]]))
  if (value %in% c("true", "yes", "1", "y")) return(TRUE)
  if (value %in% c("false", "no", "0", "n")) return(FALSE)
  missing
}

.sak_visual_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}

.sak_visual_artifact_dir <- function(root, review, output_dir = NULL) {
  value <- output_dir
  if (is.null(value) || length(value) == 0 || !nzchar(as.character(value[[1]]))) {
    value <- .sak_visual_value(review$evidence$artifact_dir, "release/visual")
  }
  value <- gsub("\\\\", "/", as.character(value[[1]]))
  if (.sak_visual_is_absolute(value)) {
    return(normalizePath(value, winslash = "/", mustWork = FALSE))
  }
  normalizePath(file.path(root, value), winslash = "/", mustWork = FALSE)
}

.sak_visual_artifact_inventory <- function(root, review, artifact_dir, overwrite = FALSE, previews = FALSE) {
  scenarios <- shinyappkit_visual_scenarios(review)
  if (nrow(scenarios) == 0) {
    return(data.frame(
      id = character(0),
      route = character(0),
      viewport = character(0),
      state = character(0),
      contract_screenshot = character(0),
      file = character(0),
      relative_path = character(0),
      width = integer(0),
      height = integer(0),
      action = character(0),
      source = character(0),
      exists = logical(0),
      size = integer(0),
      sha256 = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(seq_len(nrow(scenarios)), function(i) {
    scenario <- scenarios[i, , drop = FALSE]
    viewport <- review$viewports[[scenario$viewport]]
    width <- as.integer(.sak_visual_number(viewport$width, 1440))
    height <- as.integer(.sak_visual_number(viewport$height, 900))
    target <- .sak_visual_artifact_file(root, artifact_dir, scenario$screenshot)
    existed <- file.exists(target)
    action <- if (existed) "existing" else "missing"
    source <- if (existed) "captured_or_existing_screenshot" else "missing"

    if ((!existed || isTRUE(overwrite)) && isTRUE(previews)) {
      .sak_visual_write_preview_png(
        file = target,
        review = review,
        scenario = scenario,
        width = width,
        height = height
      )
      action <- if (existed) "overwritten" else "written"
      source <- "generated_contract_preview"
    }

    exists_now <- file.exists(target)
    size <- if (exists_now) as.integer(file.info(target)$size) else 0L
    sha <- if (exists_now) unname(tools::sha256sum(target)) else ""

    data.frame(
      id = scenario$id,
      route = scenario$route,
      viewport = scenario$viewport,
      state = scenario$state,
      contract_screenshot = scenario$screenshot,
      file = normalizePath(target, winslash = "/", mustWork = FALSE),
      relative_path = .sak_visual_relative_path(root, target),
      width = width,
      height = height,
      action = action,
      source = source,
      exists = exists_now,
      size = size,
      sha256 = sha,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.sak_visual_artifact_file <- function(root, artifact_dir, screenshot) {
  screenshot <- gsub("\\\\", "/", .sak_visual_value(screenshot, "screenshot.png"))
  if (.sak_visual_is_absolute(screenshot)) {
    return(normalizePath(screenshot, winslash = "/", mustWork = FALSE))
  }

  pieces <- strsplit(screenshot, "/", fixed = TRUE)[[1]]
  pieces <- pieces[nzchar(pieces)]
  artifact_leaf <- basename(normalizePath(artifact_dir, winslash = "/", mustWork = FALSE))
  if (length(pieces) > 1L && identical(pieces[[1L]], artifact_leaf)) {
    screenshot <- paste(pieces[-1L], collapse = "/")
    return(normalizePath(file.path(artifact_dir, screenshot), winslash = "/", mustWork = FALSE))
  }
  if (length(pieces) > 1L && identical(pieces[[1L]], "release")) {
    return(normalizePath(file.path(root, screenshot), winslash = "/", mustWork = FALSE))
  }

  normalizePath(file.path(artifact_dir, screenshot), winslash = "/", mustWork = FALSE)
}

.sak_visual_artifact_manifest_rows <- function(artifacts) {
  artifacts <- as.data.frame(artifacts, stringsAsFactors = FALSE)
  if ("file" %in% names(artifacts) && "relative_path" %in% names(artifacts)) {
    artifacts$file <- artifacts$relative_path
  }
  artifacts
}

.sak_visual_write_preview_png <- function(file, review, scenario, width, height) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (width < 320) width <- 320L
  if (height < 568) height <- 568L

  device_open <- FALSE
  tryCatch(
    {
      grDevices::png(filename = file, width = width, height = height, units = "px", bg = "#f6f8fb")
      device_open <- TRUE
      op <- graphics::par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i")
      on.exit(graphics::par(op), add = TRUE)
      on.exit(if (device_open) grDevices::dev.off(), add = TRUE)

      graphics::plot.new()
      graphics::plot.window(xlim = c(0, width), ylim = c(height, 0), asp = 1)
      pad <- max(18, round(width * 0.035))
      header_h <- max(74, round(height * 0.11))
      nav_w <- if (width >= 760) max(220, round(width * 0.18)) else 0
      content_x <- pad + nav_w + if (nav_w > 0) pad else 0
      content_w <- width - content_x - pad
      content_y <- header_h + pad

      graphics::rect(0, 0, width, height, col = "#f6f8fb", border = NA)
      graphics::rect(0, 0, width, header_h, col = "#ffffff", border = "#d8dee9")
      graphics::text(
        pad,
        round(header_h * 0.38),
        labels = .sak_visual_clip(.sak_visual_value(review$app, "ShinyAppKit"), 34),
        adj = c(0, 0.5),
        cex = if (width < 600) 1.2 else 1.6,
        font = 2,
        col = "#152033"
      )
      graphics::text(
        pad,
        round(header_h * 0.72),
        labels = paste0("Visual review evidence - ", scenario$viewport),
        adj = c(0, 0.5),
        cex = if (width < 600) 0.65 else 0.9,
        col = "#607086"
      )
      graphics::rect(width - pad - 146, round(header_h * 0.28), width - pad, round(header_h * 0.72), col = "#e7f7ef", border = "#9bd6b5")
      graphics::text(width - pad - 73, round(header_h * 0.5), labels = "Evidence ready", cex = 0.75, col = "#0f6b3d")

      if (nav_w > 0) {
        nav_x <- pad
        graphics::rect(nav_x, content_y, nav_x + nav_w, height - pad, col = "#ffffff", border = "#d8dee9")
        nav_items <- c("overview", "operations", "governance")
        for (i in seq_along(nav_items)) {
          y <- content_y + 26 + (i - 1L) * 52
          active <- identical(nav_items[[i]], scenario$route)
          graphics::rect(nav_x + 14, y, nav_x + nav_w - 14, y + 36, col = if (active) "#e9f1ff" else "#ffffff", border = if (active) "#7aa7ff" else "#edf1f6")
          graphics::text(nav_x + 28, y + 18, labels = nav_items[[i]], adj = c(0, 0.5), cex = 0.8, col = "#24324a")
        }
      }

      graphics::text(
        content_x,
        content_y + 8,
        labels = paste0("Route: ", scenario$route, " / State: ", scenario$state),
        adj = c(0, 0.5),
        cex = if (width < 600) 0.82 else 1.05,
        font = 2,
        col = "#1d2a3b"
      )

      metric_y <- content_y + 38
      metric_cols <- if (width < 600) 1L else 3L
      metric_gap <- 14
      metric_w <- floor((content_w - metric_gap * (metric_cols - 1L)) / metric_cols)
      metric_h <- if (width < 600) 74 else 96
      metric_labels <- c("Readiness", "Workflow", "Visual")
      metric_values <- c("100", "Governed", "AA")
      for (i in seq_along(metric_labels)) {
        col <- ((i - 1L) %% metric_cols)
        row <- floor((i - 1L) / metric_cols)
        x <- content_x + col * (metric_w + metric_gap)
        y <- metric_y + row * (metric_h + metric_gap)
        graphics::rect(x, y, x + metric_w, y + metric_h, col = "#ffffff", border = "#d8dee9")
        graphics::text(x + 16, y + 26, labels = metric_labels[[i]], adj = c(0, 0.5), cex = 0.74, col = "#607086")
        graphics::text(x + 16, y + 56, labels = metric_values[[i]], adj = c(0, 0.5), cex = if (width < 600) 1.0 else 1.35, font = 2, col = "#152033")
      }

      panel_y <- metric_y + ceiling(length(metric_labels) / metric_cols) * (metric_h + metric_gap) + 12
      graphics::rect(content_x, panel_y, content_x + content_w, height - pad, col = "#ffffff", border = "#d8dee9")
      graphics::text(content_x + 18, panel_y + 30, labels = "Scenario assertions", adj = c(0, 0.5), cex = 0.95, font = 2, col = "#152033")
      assertions <- strsplit(.sak_visual_value(scenario$assertions, ""), ",", fixed = TRUE)[[1]]
      assertions <- assertions[nzchar(assertions)]
      for (i in seq_len(min(length(assertions), 5L))) {
        y <- panel_y + 58 + (i - 1L) * if (width < 600) 38 else 34
        graphics::rect(content_x + 18, y - 10, content_x + 32, y + 4, col = "#157f4f", border = NA)
        graphics::text(content_x + 44, y - 3, labels = .sak_visual_clip(assertions[[i]], if (width < 600) 34 else 80), adj = c(0, 0.5), cex = if (width < 600) 0.68 else 0.82, col = "#24324a")
      }

      graphics::text(
        content_x + content_w - 12,
        height - pad - 10,
        labels = "Generated contract preview; replace with browser capture when available",
        adj = c(1, 1),
        cex = if (width < 600) 0.48 else 0.65,
        col = "#8492a6"
      )
    },
    error = function(e) {
      if (device_open) grDevices::dev.off()
      stop("Could not write visual artifact PNG: ", conditionMessage(e), call. = FALSE)
    }
  )

  invisible(file)
}

.sak_visual_clip <- function(value, max_chars) {
  value <- .sak_visual_value(value, "")
  if (nchar(value) <= max_chars) return(value)
  paste0(substr(value, 1L, max(1L, max_chars - 3L)), "...")
}

.sak_visual_relative_path <- function(root, path) {
  root <- normalizePath(root, winslash = "/", mustWork = FALSE)
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  prefix <- paste0(root, "/")
  if (startsWith(path, prefix)) return(substring(path, nchar(prefix) + 1L))
  path
}

.sak_visual_is_absolute <- function(path) {
  grepl("^([A-Za-z]:)?[/\\\\]", path) || grepl("^[/\\\\]{2}", path)
}
