#' Scaffold a standalone module assets API (CSS and/or JS)
#'
#' Generates a self-contained `assets_api.R` for a Shiny module.
#' The generated file is designed as module infrastructure:
#' . no dependency on shinyAppKit
#' . deterministic path resolution (anchored to the file itself)
#' . supports \pkg{box} and `source()`
#' . serves assets via `shiny::addResourcePath()` (URL-based, not WD-based)
#'
#' Placement:
#' . `"module"` creates `<module_dir>/assets_api.R`
#' . `"assets"` creates `<module_dir>/assets/assets_api.R`
#'
#' Runtime contract:
#' . expects an assets folder at `<module_dir>/assets/`
#' . exposes `<module_name>.add_css()` / `<module_name>.add_js()` returning tags
#'
#' @param module_name Character scalar. Valid R identifier, e.g. `"scope_mod"`.
#' @param module_dir Character scalar. Path to module directory, e.g. `"R/modules/scope_mod"`.
#' @param kinds Character vector. Any of `"CSS"`, `"JS"`, or both. Default: `c("CSS","JS")`.
#' @param api_location Character scalar. Where to write `assets_api.R`.
#'   One of `"module"` or `"assets"`. Default: `"assets"`.
#' @param css_file Character scalar. CSS filename inside `assets/`. Default: `"scope.css"`.
#' @param js_file Character scalar. JS filename inside `assets/`. Default: `"scope.js"`.
#' @param file_name Character scalar. Output file name. Default: `"assets_api.R"`.
#' @param overwrite Logical. Overwrite existing file. Default: `FALSE`.
#'
#' @return Invisibly returns the created file path.
#' @export
#'
#' @examples
#' \dontrun{
#' # 1) assets_api.R at module root
#' scaffold_module_assets_api(
#'   module_name   = "scope_mod",
#'   module_dir    = "R/modules/scope_mod",
#'   kinds         = c("CSS", "JS"),
#'   api_location  = "module",
#'   css_file      = "scope.css"
#' )
#'
#' # 2) assets_api.R inside assets/ (allowed)
#' scaffold_module_assets_api(
#'   module_name   = "scope_mod",
#'   module_dir    = "R/modules/scope_mod",
#'   kinds         = "CSS",
#'   api_location  = "assets"
#' )
#' }
scaffold_module_assets_api <- function(module_name,
                                       module_dir,
                                       kinds = c("CSS", "JS"),
                                       api_location = c("assets","module"),
                                       css_file = "scope.css",
                                       js_file = "scope.js",
                                       file_name = "assets_api.R",
                                       overwrite = FALSE) {
  stopifnot(is.character(module_name), length(module_name) == 1, nzchar(module_name))
  stopifnot(is.character(module_dir), length(module_dir) == 1, nzchar(module_dir))
  stopifnot(is.character(file_name), length(file_name) == 1, nzchar(file_name))
  stopifnot(is.logical(overwrite), length(overwrite) == 1)

  if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", module_name)) {
    stop("module_name must be a valid R identifier, e.g. 'scope_mod'.", call. = FALSE)
  }

  api_location <- match.arg(api_location)
  kinds <- unique(toupper(trimws(kinds)))
  allowed <- c("CSS", "JS")
  if (length(kinds) == 0 || any(!kinds %in% allowed)) {
    stop("kinds must be 'CSS', 'JS', or c('CSS','JS').", call. = FALSE)
  }

  module_dir <- normalizePath(module_dir, winslash = "/", mustWork = TRUE)

  out_dir <- switch(
    api_location,
    module = module_dir,
    assets = file.path(module_dir, "assets")
  )

  if (!dir.exists(out_dir)) {
    if (identical(api_location, "assets")) {
      dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    }
  }

  if (!dir.exists(out_dir)) {
    stop("api_location directory does not exist and could not be created: ", out_dir, call. = FALSE)
  }

  out_file <- file.path(out_dir, file_name)
  out_file <- normalizePath(out_file, winslash = "/", mustWork = FALSE)

  # Post-condition target for "assets"
  expected_assets_file <- normalizePath(
    file.path(module_dir, "assets", file_name),
    winslash = "/",
    mustWork = FALSE
  )
  if (file.exists(out_file) && !isTRUE(overwrite)) {
    stop("File already exists. Set overwrite = TRUE to replace it.", call. = FALSE)
  }

  # . naming
  f_add_css <- paste0(module_name, ".add_css")
  f_add_js  <- paste0(module_name, ".add_js")

  f_as_dir        <- paste0(module_name, ".as_dir")
  f_api_dir       <- paste0(module_name, ".api_dir_at_load")
  f_module_dir    <- paste0(module_name, ".module_dir_at_load")
  f_assets_dir    <- paste0(module_name, ".assets_dir")
  f_prefix        <- paste0(module_name, ".resource_prefix")
  f_register      <- paste0(module_name, ".register_assets")
  f_asset_url     <- paste0(module_name, ".asset_url")

  # . core: deterministic resolution anchored to THIS file (works with source + box)
  core_block <- paste0(
    "# Module-local assets API ------------------------------------------------------\n",
    "# This file is intentionally self-contained.\n",
    "# Generated once, then treated as module infrastructure.\n\n",
    "# --- internal helpers ---------------------------------------------------------\n\n",
    "#' Normalize a path to a directory\n",
    "#'\n",
    "#' Invariant:\n",
    "#' . If `path` is a directory, return it.\n",
    "#' . If `path` is a file, return its directory.\n",
    "#'\n",
    "#' @param path Absolute path to a file or directory.\n",
    "#' @return Absolute directory path.\n",
    "#' @keywords internal\n",
    f_as_dir, " <- function(path) {\n",
    "  stopifnot(is.character(path), length(path) == 1, nzchar(path))\n",
    "  if (dir.exists(path)) return(normalizePath(path, winslash = \"/\", mustWork = TRUE))\n",
    "  normalizePath(dirname(path), winslash = \"/\", mustWork = TRUE)\n",
    "}\n\n",
    "#' Resolve this file's directory at load-time\n",
    "#'\n",
    "#' Anchoring rule:\n",
    "#' . Prefer {box} (`box::file()`) when available.\n",
    "#' . Otherwise anchor by the sourced file name via `sys.frames()[[i]]$ofile`.\n",
    "#'\n",
    "#' @param anchor_basename Expected filename of this API file.\n",
    "#' @return Absolute directory path containing this file.\n",
    "#' @keywords internal\n",
    f_api_dir, " <- function(anchor_basename = \"", file_name, "\") {\n",
    "  if (requireNamespace(\"box\", quietly = TRUE)) {\n",
    "    mf <- tryCatch(box::file(), error = function(e) NULL)\n",
    "    if (is.character(mf) && length(mf) == 1 && nzchar(mf) && (file.exists(mf) || dir.exists(mf))) {\n",
    "      return(", f_as_dir, "(mf))\n",
    "    }\n",
    "  }\n\n",
    "  frames <- sys.frames()\n",
    "  for (i in rev(seq_along(frames))) {\n",
    "    ofile <- frames[[i]]$ofile\n",
    "    if (is.null(ofile) || !nzchar(ofile) || !file.exists(ofile)) next\n",
    "    if (identical(basename(ofile), anchor_basename)) {\n",
    "      return(", f_as_dir, "(ofile))\n",
    "    }\n",
    "  }\n\n",
    "  stop(\n",
    "    paste(\n",
    "      \"Cannot resolve assets API location.\",\n",
    "      \"Load this module from disk (box::use() or source()).\",\n",
    "      sep = \"\\n\"\n",
    "    ),\n",
    "    call. = FALSE\n",
    "  )\n",
    "}\n\n",
    "#' Resolve module directory at load-time\n",
    "#'\n",
    "#' Placement rule:\n",
    "#' . If this file is inside `<module_dir>/assets/`, module_dir is parent.\n",
    "#' . If this file is inside `<module_dir>/`, module_dir is api_dir.\n",
    "#'\n",
    "#' @return Absolute module directory path.\n",
    "#' @keywords internal\n",
    f_module_dir, " <- function() {\n",
    "  api_dir <- ", f_api_dir, "(\"", file_name, "\")\n",
    "  if (identical(basename(api_dir), \"assets\")) return(", f_as_dir, "(dirname(api_dir)))\n",
    "  ", f_as_dir, "(api_dir)\n",
    "}\n\n",
    "#' Resolve assets directory\n",
    "#'\n",
    "#' @param assets_subdir Folder name under module directory.\n",
    "#' @return Absolute path to `<module_dir>/assets/`.\n",
    "#' @keywords internal\n",
    f_assets_dir, " <- function(assets_subdir = \"assets\") {\n",
    "  mod_dir <- ", f_module_dir, "()\n",
    "  dir <- file.path(mod_dir, assets_subdir)\n",
    "if (!dir.exists(dir)) return(NULL)\n",
    "  normalizePath(dir, winslash = \"/\", mustWork = TRUE)\n",
    "}\n\n",
    "#' Create a collision-safe resource prefix per module instance\n",
    "#'\n",
    "#' @param id Shiny module id.\n",
    "#' @return URL prefix string.\n",
    "#' @keywords internal\n",
    f_prefix, " <- function(id) {\n",
    "  stopifnot(is.character(id), length(id) == 1, nzchar(id))\n",
    "  paste0(\"", module_name, "--\", id, \"--assets\")\n",
    "}\n\n",
    "#' Register module assets via Shiny resource paths (idempotent)\n",
    "#'\n",
    "#' @param id Shiny module id.\n",
    "#' @return Registered prefix.\n",
    "#' @keywords internal\n",
    f_register, " <- local({\n",
    "  registry <- new.env(parent = emptyenv())\n\n",
    "  function(id) {\n",
    "    prefix <- ", f_prefix, "(id)\n",
    "\n",
    "    if (!exists(prefix, envir = registry, inherits = FALSE)) {\n",
    "      dir <- ", f_assets_dir, "()\n",
    "      if (is.null(dir)) {\n",
    "        stop(\n",
    "          paste(\n",
    "            \"Module assets not available.\",\n",
    "            \"Expected: <module_dir>/assets/\",\n",
    "            \"Do not call ", f_add_css, "()/", f_add_js, "() during package build.\",\n",
    "            sep = \"\\n\"\n",
    "          ),\n",
    "          call. = FALSE\n",
    "        )\n",
    "      }\n",
    "\n",
    "      shiny::addResourcePath(prefix = prefix, directoryPath = dir)\n",
    "      assign(prefix, dir, envir = registry)\n",
    "    }\n",
    "\n",
    "    prefix\n",
    "  }\n",
    "})\n\n",
    "#' Build a module asset URL\n",
    "#'\n",
    "#' @param id Shiny module id.\n",
    "#' @param file Asset filename inside `assets/`.\n",
    "#' @return URL path like `<prefix>/<file>`.\n",
    "#' @keywords internal\n",
    f_asset_url, " <- function(id, file) {\n",
    "  stopifnot(is.character(file), length(file) == 1, nzchar(file))\n",
    "  prefix <- ", f_register, "(id)\n",
    "  dir <- ", f_assets_dir, "()\n",
    "  full <- file.path(dir, file)\n",
    "  if (!file.exists(full)) stop(\"Asset file not found: \", full, call. = FALSE)\n",
    "  paste0(prefix, \"/\", file)\n",
    "}\n\n"
  )

  css_block <- if ("CSS" %in% kinds) {
    paste0(
      "#' Add module-scoped CSS\n",
      "#'\n",
      "#' Uses a Shiny resource URL (served via `addResourcePath()`).\n",
      "#' This is the safe replacement for `includeCSS(\"./assets/...\" )`.\n",
      "#'\n",
      "#' @param id Shiny module id.\n",
      "#' @param file CSS filename inside `assets/`.\n",
      "#' @return A `<link>` tag.\n",
      "#' @export\n",
      "#'\n",
      "#' @examples\n",
      "#' \\dontrun{\n",
      "#' shiny::tagList(\n",
      "#'   ", f_add_css, "(\"scope\")\n",
      "#' )\n",
      "#' }\n",
      f_add_css, " <- function(id, file = \"", css_file, "\") {\n",
      "  href <- ", f_asset_url, "(id = id, file = file)\n",
      "  shiny::tags$link(rel = \"stylesheet\", type = \"text/css\", href = href)\n",
      "}\n\n"
    )
  } else ""

  js_block <- if ("JS" %in% kinds) {
    paste0(
      "#' Add module-scoped JS\n",
      "#'\n",
      "#' Uses a Shiny resource URL (served via `addResourcePath()`).\n",
      "#'\n",
      "#' @param id Shiny module id.\n",
      "#' @param file JS filename inside `assets/`.\n",
      "#' @param defer Logical. Adds the `defer` attribute. Default: `TRUE`.\n",
      "#' @param type Character scalar. Script type. Default: `\"text/javascript\"`.\n",
      "#' @return A `<script>` tag.\n",
      "#' @export\n",
      "#'\n",
      "#' @examples\n",
      "#' \\dontrun{\n",
      "#' shiny::tagList(\n",
      "#'   ", f_add_js, "(\"scope\")\n",
      "#' )\n",
      "#' }\n",
      f_add_js, " <- function(id, file = \"", js_file, "\", defer = TRUE, type = \"text/javascript\") {\n",
      "  href <- ", f_asset_url, "(id = id, file = file)\n",
      "  attrs <- list(src = href, type = type)\n",
      "  if (isTRUE(defer)) attrs$defer <- \"defer\"\n",
      "  do.call(shiny::tags$script, attrs)\n",
      "}\n\n"
    )
  } else ""

  writeLines(paste0(core_block, css_block, js_block), out_file)

  # Guarantee: if api_location == "assets", file is exactly in <module_dir>/assets/
  if (identical(api_location, "assets")) {
    actual <- normalizePath(out_file, winslash = "/", mustWork = TRUE)
    expected <- normalizePath(expected_assets_file, winslash = "/", mustWork = TRUE)
    if (!identical(actual, expected)) {
      stop(
        paste0(
          "Invariant violated: assets_api was not written into <module_dir>/assets/.\n",
          "Expected: ", expected, "\n",
          "Actual:   ", actual
        ),
        call. = FALSE
      )
    }
  }

  invisible(out_file)
}
