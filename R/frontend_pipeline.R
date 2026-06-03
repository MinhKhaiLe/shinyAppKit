# Frontend pipeline scaffolding for ShinyAppKit applications.

#' Scaffold a ShinyAppKit Frontend Pipeline
#'
#' @description
#' Adds a lightweight Node-based frontend toolchain for Shiny applications:
#' `esbuild` for JavaScript bundling, `sass` for SCSS compilation, ESLint,
#' Prettier, Playwright visual-capture scaffolding, source folders, and
#' immediately usable `www/dist` assets.
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. Application name used in generated
#'   metadata. Defaults to DESCRIPTION Package or `basename(path)`.
#' @param overwrite Logical. Overwrite existing generated files.
#'
#' @return Invisibly returns a data frame with file paths and actions.
#' @export
#'
#' @examples
#' \dontrun{
#' use_frontend_pipeline(".")
#' }
use_frontend_pipeline <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)

  data <- list(
    APP_NAME = app_name,
    APP_NAME_LOWER = tolower(gsub("[^A-Za-z0-9]+", "-", app_name)),
    FRAMEWORK_PACKAGE = "shinyAppKit"
  )

  actions <- list(
    .sak_write_template(
      "shinyappkit-package.json",
      file.path(root, "package.json"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-eslint.config.js",
      file.path(root, "eslint.config.js"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-prettierrc.json",
      file.path(root, ".prettierrc"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-main.js",
      file.path(root, "www", "src", "js", "main.js"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-main.scss",
      file.path(root, "www", "src", "scss", "main.scss"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-dist-app.js",
      file.path(root, "www", "dist", "app.js"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-dist-app.css",
      file.path(root, "www", "dist", "app.css"),
      data = data,
      overwrite = overwrite
    )
  )
  actions <- c(actions, list(use_visual_capture_pipeline(
    path = root,
    app_name = app_name,
    overwrite = overwrite
  )))

  out <- do.call(rbind, actions)
  rownames(out) <- NULL
  message("ShinyAppKit frontend pipeline scaffolded for: ", app_name)

  invisible(out)
}

#' Scaffold a Browser Visual Capture Pipeline
#'
#' @description
#' Adds a Playwright visual capture pipeline that reads
#' `ux/shinyappkit-visual-review.yml`, opens the Shiny app at each declared
#' route and viewport, captures PNG screenshots into `release/visual`, and
#' rewrites `shinyappkit-visual-artifacts.yml` with browser-capture checksums.
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. Application name used in generated
#'   metadata. Defaults to DESCRIPTION Package or `basename(path)`.
#' @param overwrite Logical. Overwrite existing Playwright files.
#'
#' @return Invisibly returns a data frame with file paths and actions.
#' @export
#'
#' @examples
#' \dontrun{
#' use_visual_capture_pipeline(".")
#' }
use_visual_capture_pipeline <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)

  data <- list(
    APP_NAME = app_name,
    APP_NAME_LOWER = tolower(gsub("[^A-Za-z0-9]+", "-", app_name)),
    FRAMEWORK_PACKAGE = "shinyAppKit"
  )

  actions <- list()
  package_json <- file.path(root, "package.json")
  if (!file.exists(package_json)) {
    actions <- c(actions, list(.sak_write_template(
      "shinyappkit-package.json",
      package_json,
      data = data,
      overwrite = overwrite
    )))
  }

  actions <- c(actions, list(
    .sak_write_template(
      "shinyappkit-playwright.config.js",
      file.path(root, "playwright.config.js"),
      data = data,
      overwrite = overwrite
    ),
    .sak_write_template(
      "shinyappkit-visual-capture.spec.js",
      file.path(root, "tests", "visual", "shinyappkit-visual-capture.spec.js"),
      data = data,
      overwrite = overwrite
    )
  ))

  patch <- .sak_patch_visual_capture_package_json(package_json)
  if (!identical(patch$action, "unchanged")) {
    actions <- c(actions, list(patch))
  }

  out <- do.call(rbind, actions)
  rownames(out) <- NULL

  invisible(out)
}

#' Validate Browser Visual Capture Pipeline
#'
#' @description
#' Checks that a ShinyAppKit app has the Playwright files, npm scripts, dev
#' dependencies, and optional CI artifact publishing required to replace
#' generated visual contract previews with browser-captured screenshot evidence.
#'
#' @param path Character scalar. Project root.
#'
#' @return A list with class `shinyappkit_visual_capture_validation`.
#' @export
validate_visual_capture_pipeline <- function(path = getwd()) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  package_json <- file.path(root, "package.json")
  config_file <- file.path(root, "playwright.config.js")
  spec_file <- file.path(root, "tests", "visual", "shinyappkit-visual-capture.spec.js")
  ci_files <- .sak_capture_ci_files(root)

  checks <- list()
  checks <- c(checks, list(.sak_capture_check(
    "package_json",
    "package.json exists",
    file.exists(package_json),
    if (file.exists(package_json)) "package.json" else "",
    "Run use_frontend_pipeline() or use_visual_capture_pipeline()."
  )))

  package <- if (file.exists(package_json)) {
    tryCatch(jsonlite::read_json(package_json, simplifyVector = FALSE), error = function(e) NULL)
  } else {
    NULL
  }
  scripts <- if (is.list(package$scripts)) package$scripts else list()
  dev_dependencies <- if (is.list(package$devDependencies)) package$devDependencies else list()

  script_ok <- all(c("visual:install", "visual:capture") %in% names(scripts)) &&
    grepl("playwright", .sak_capture_value(scripts[["visual:capture"]], ""), fixed = TRUE)
  checks <- c(checks, list(.sak_capture_check(
    "scripts",
    "npm scripts install browsers and capture visual evidence",
    script_ok,
    paste(intersect(names(scripts), c("visual:install", "visual:capture", "visual:report")), collapse = ", "),
    "Add visual:install and visual:capture scripts to package.json."
  )))

  deps_ok <- all(c("@playwright/test", "yaml") %in% names(dev_dependencies))
  checks <- c(checks, list(.sak_capture_check(
    "dependencies",
    "Playwright and YAML parser are declared as dev dependencies",
    deps_ok,
    paste(intersect(names(dev_dependencies), c("@playwright/test", "yaml")), collapse = ", "),
    "Add @playwright/test and yaml to package.json devDependencies."
  )))

  checks <- c(checks, list(.sak_capture_check(
    "playwright_config",
    "Playwright config starts or targets a Shiny app",
    file.exists(config_file) && .sak_capture_file_contains(config_file, "webServer") && .sak_capture_file_contains(config_file, "SHINYAPPKIT_BASE_URL"),
    if (file.exists(config_file)) "playwright.config.js" else "",
    "Generate playwright.config.js with use_visual_capture_pipeline()."
  )))

  checks <- c(checks, list(.sak_capture_check(
    "visual_spec",
    "Visual capture spec reads the review contract and writes artifact manifest",
    file.exists(spec_file) &&
      .sak_capture_file_contains(spec_file, "shinyappkit-visual-review.yml") &&
      .sak_capture_file_contains(spec_file, "browser_capture_playwright") &&
      .sak_capture_file_contains(spec_file, "shinyappkit-visual-artifacts.yml"),
    if (file.exists(spec_file)) "tests/visual/shinyappkit-visual-capture.spec.js" else "",
    "Generate tests/visual/shinyappkit-visual-capture.spec.js with use_visual_capture_pipeline()."
  )))

  ci_artifacts <- .sak_capture_ci_artifacts(ci_files)
  checks <- c(checks, list(.sak_capture_check(
    "ci_artifacts",
    "CI publishes visual screenshots and manifest as release artifacts",
    ci_artifacts$passed,
    ci_artifacts$evidence,
    "Add a CI artifact upload step for release/visual PNGs, the visual artifact manifest, and the Playwright report."
  )))

  results <- do.call(rbind, checks)
  results$passed <- as.logical(results$passed)

  structure(
    list(
      path = root,
      passed = all(results$passed),
      results = results
    ),
    class = "shinyappkit_visual_capture_validation"
  )
}

#' @export
print.shinyappkit_visual_capture_validation <- function(x, ...) {
  cat("ShinyAppKit Visual Capture Pipeline Validation\n")
  cat("Path: ", x$path, "\n", sep = "")
  cat("Status: ", if (isTRUE(x$passed)) "passed" else "failed", "\n", sep = "")
  invisible(x)
}

.sak_patch_visual_capture_package_json <- function(package_json) {
  package_json <- normalizePath(package_json, winslash = "/", mustWork = FALSE)
  if (!file.exists(package_json)) {
    return(data.frame(path = package_json, action = "missing", stringsAsFactors = FALSE))
  }

  package <- tryCatch(jsonlite::read_json(package_json, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(package)) {
    return(data.frame(path = package_json, action = "invalid", stringsAsFactors = FALSE))
  }

  original <- jsonlite::toJSON(package, auto_unbox = TRUE, pretty = TRUE)
  if (!is.list(package$scripts)) package$scripts <- list()
  if (!is.list(package$devDependencies)) package$devDependencies <- list()

  package$scripts[["visual:install"]] <- "playwright install chromium"
  package$scripts[["visual:capture"]] <- "playwright test --config=playwright.config.js"
  package$scripts[["visual:report"]] <- "playwright show-report release/visual/playwright-report"
  package$devDependencies[["@playwright/test"]] <- .sak_capture_value(package$devDependencies[["@playwright/test"]], "^1.44.0")
  package$devDependencies[["yaml"]] <- .sak_capture_value(package$devDependencies[["yaml"]], "^2.4.0")

  updated <- jsonlite::toJSON(package, auto_unbox = TRUE, pretty = TRUE)
  if (identical(as.character(original), as.character(updated))) {
    return(data.frame(path = package_json, action = "unchanged", stringsAsFactors = FALSE))
  }

  writeLines(as.character(updated), package_json, useBytes = TRUE)
  data.frame(path = package_json, action = "updated", stringsAsFactors = FALSE)
}

.sak_capture_check <- function(id, label, passed, evidence, remediation) {
  data.frame(
    id = id,
    label = label,
    passed = isTRUE(passed),
    evidence = .sak_capture_value(evidence, ""),
    remediation = remediation,
    stringsAsFactors = FALSE
  )
}

.sak_capture_file_contains <- function(file, pattern) {
  if (!file.exists(file)) return(FALSE)
  any(grepl(pattern, readLines(file, warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
}

.sak_capture_ci_files <- function(root) {
  workflow_dir <- file.path(root, ".github", "workflows")
  files <- character(0)
  if (dir.exists(workflow_dir)) {
    files <- c(files, list.files(workflow_dir, pattern = "\\.ya?ml$", full.names = TRUE))
  }
  files <- c(files, file.path(root, c(".gitlab-ci.yml", "Jenkinsfile")))
  normalizePath(files[file.exists(files)], winslash = "/", mustWork = FALSE)
}

.sak_capture_ci_artifacts <- function(files) {
  if (length(files) == 0) {
    return(list(passed = TRUE, evidence = "no CI workflow configured"))
  }

  lines <- unlist(lapply(files, function(file) {
    tryCatch(readLines(file, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
  }), use.names = FALSE)

  upload_method <- any(grepl("actions/upload-artifact", lines, fixed = TRUE)) ||
    any(grepl("artifacts:", lines, fixed = TRUE)) ||
    any(grepl("archiveArtifacts", lines, fixed = TRUE))
  visual_dir <- any(grepl("release/visual", lines, fixed = TRUE))
  manifest <- any(grepl("shinyappkit-visual-artifacts.yml", lines, fixed = TRUE))
  report <- any(grepl("playwright-report", lines, fixed = TRUE))
  passed <- upload_method && visual_dir && manifest && report

  list(
    passed = passed,
    evidence = if (passed) {
      paste(basename(files), "uploads release/visual")
    } else {
      paste(basename(files), collapse = ", ")
    }
  )
}

.sak_capture_value <- function(value, fallback) {
  if (is.null(value) || length(value) == 0) return(as.character(fallback[[1]]))
  if (is.list(value)) return(as.character(fallback[[1]]))
  if (is.na(value[[1]])) return(as.character(fallback[[1]]))
  as.character(value[[1]])
}
