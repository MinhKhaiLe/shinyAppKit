# Enterprise internationalization primitives for ShinyAppKit applications.

#' Create a ShinyAppKit i18n Catalog
#'
#' @description
#' Creates a translation catalog from a CSV file or data frame. Catalogs use a
#' mandatory `key` column and one column per locale, for example `en` and `de`.
#'
#' @param translations Data frame or path to a CSV translation catalog.
#' @param default_locale Character scalar. Default locale.
#' @param fallback_locale Character scalar. Locale used when a translation is
#'   missing in the requested locale.
#'
#' @return A list with class `shinyappkit_i18n_catalog`.
#' @export
shinyappkit_i18n_catalog <- function(
    translations,
    default_locale = "en",
    fallback_locale = default_locale
) {
  data <- .sak_i18n_read(translations)
  if (!"key" %in% names(data)) {
    stop("Translation catalog must contain a `key` column.", call. = FALSE)
  }

  data$key <- trimws(as.character(data$key))
  if (any(!nzchar(data$key))) {
    stop("Translation keys must be non-empty.", call. = FALSE)
  }
  if (anyDuplicated(data$key)) {
    stop("Translation keys must be unique: ", paste(data$key[duplicated(data$key)], collapse = ", "), call. = FALSE)
  }

  locales <- setdiff(names(data), c("key", "context"))
  if (length(locales) == 0) {
    stop("Translation catalog must contain at least one locale column.", call. = FALSE)
  }

  default_locale <- .sak_i18n_locale_name(default_locale)
  fallback_locale <- .sak_i18n_locale_name(fallback_locale)
  if (!default_locale %in% locales) {
    stop("Default locale not found in catalog: ", default_locale, call. = FALSE)
  }
  if (!fallback_locale %in% locales) {
    stop("Fallback locale not found in catalog: ", fallback_locale, call. = FALSE)
  }

  for (column in names(data)) data[[column]] <- as.character(data[[column]])

  structure(
    list(
      translations = data,
      locales = locales,
      default_locale = default_locale,
      fallback_locale = fallback_locale
    ),
    class = "shinyappkit_i18n_catalog"
  )
}

#' @export
print.shinyappkit_i18n_catalog <- function(x, ...) {
  cat("ShinyAppKit i18n Catalog\n")
  cat("Keys: ", nrow(x$translations), "\n", sep = "")
  cat("Locales: ", paste(x$locales, collapse = ", "), "\n", sep = "")
  cat("Default: ", x$default_locale, "\n", sep = "")
  invisible(x)
}

#' Translate a ShinyAppKit i18n Key
#'
#' @param catalog A catalog from `shinyappkit_i18n_catalog()`.
#' @param key Character vector of translation keys.
#' @param locale Optional locale. Defaults to `SHINYAPPKIT_LOCALE` or the
#'   catalog default locale.
#' @param ... Values used for glue interpolation in translation strings.
#' @param .missing Character scalar. One of `"key"`, `"fallback"`, or
#'   `"error"` for missing keys or empty translations.
#'
#' @return A character vector of translated labels.
#' @export
shinyappkit_i18n_translate <- function(
    catalog,
    key,
    locale = NULL,
    ...,
    .missing = c("key", "fallback", "error")
) {
  catalog <- .sak_as_i18n_catalog(catalog)
  .missing <- match.arg(.missing)
  locale <- .sak_i18n_locale(catalog, locale)
  values <- list(...)

  vapply(
    as.character(key),
    function(one_key) .sak_i18n_translate_one(catalog, one_key, locale, values, .missing),
    character(1),
    USE.NAMES = FALSE
  )
}

#' List Catalog Locales
#'
#' @param catalog A catalog from `shinyappkit_i18n_catalog()`.
#'
#' @return A character vector of locale names.
#' @export
shinyappkit_i18n_locales <- function(catalog) {
  catalog <- .sak_as_i18n_catalog(catalog)
  catalog$locales
}

#' Render a Locale Selector
#'
#' @param catalog A catalog from `shinyappkit_i18n_catalog()`.
#' @param input_id Character scalar. Shiny input id.
#' @param label Character scalar. Selector label.
#' @param selected Optional selected locale.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_i18n_ui <- function(
    catalog,
    input_id = "locale",
    label = "Language",
    selected = NULL
) {
  catalog <- .sak_as_i18n_catalog(catalog)
  selected <- .sak_i18n_locale(catalog, selected)
  shiny::selectInput(
    inputId = input_id,
    label = label,
    choices = stats::setNames(catalog$locales, toupper(catalog$locales)),
    selected = selected,
    width = "12rem"
  )
}

#' Scaffold an i18n Catalog
#'
#' @description
#' Writes a production-ready starter catalog to `config/i18n.csv`. The catalog
#' is intentionally CSV-based so business owners can review labels without
#' opening R source files.
#'
#' @param path Character scalar. Project root.
#' @param app_name Character scalar. App name used in starter translations.
#' @param overwrite Logical. Overwrite an existing catalog.
#'
#' @return Invisibly returns a data frame with the file path and action.
#' @export
use_i18n_catalog <- function(path = getwd(), app_name = NULL, overwrite = FALSE) {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  app_name <- .sak_app_name(root, app_name)
  target <- normalizePath(file.path(root, "config", "i18n.csv"), winslash = "/", mustWork = FALSE)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(target) && !isTRUE(overwrite)) {
    return(invisible(data.frame(path = target, action = "skipped", stringsAsFactors = FALSE)))
  }

  catalog <- data.frame(
    key = c(
      "app.title",
      "app.subtitle",
      "nav.overview",
      "nav.operations",
      "status.production_ready",
      "action.refresh"
    ),
    en = c(
      app_name,
      "Modular Shiny application with quality gates, release evidence, and production UX defaults.",
      "Overview",
      "Operations",
      "Production-ready",
      "Refresh"
    ),
    de = c(
      app_name,
      "Modulare Shiny-Anwendung mit Quality Gates, Release Evidence und produktionsreifen UX-Standards.",
      "Uebersicht",
      "Betrieb",
      "Produktionsbereit",
      "Aktualisieren"
    ),
    context = c(
      "Application title",
      "Enterprise shell subtitle",
      "Route title",
      "Route title",
      "Status badge",
      "Primary action"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(catalog, target, row.names = FALSE, na = "", fileEncoding = "UTF-8")

  invisible(data.frame(path = target, action = if (file.exists(target)) "written" else "missing", stringsAsFactors = FALSE))
}

.sak_i18n_read <- function(translations) {
  if (is.data.frame(translations)) {
    out <- as.data.frame(translations, stringsAsFactors = FALSE)
    names(out) <- names(translations)
    return(out)
  }

  if (is.character(translations) && length(translations) == 1L && nzchar(translations)) {
    path <- normalizePath(translations, winslash = "/", mustWork = TRUE)
    return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8"))
  }

  stop("`translations` must be a data frame or a path to a CSV file.", call. = FALSE)
}

.sak_as_i18n_catalog <- function(catalog) {
  if (inherits(catalog, "shinyappkit_i18n_catalog")) return(catalog)
  stop("`catalog` must be created with shinyappkit_i18n_catalog().", call. = FALSE)
}

.sak_i18n_locale_name <- function(locale) {
  if (is.null(locale) || length(locale) != 1L || is.na(locale[[1]]) || !nzchar(trimws(as.character(locale[[1]])))) {
    stop("Locale must be a non-empty character scalar.", call. = FALSE)
  }

  trimws(as.character(locale[[1]]))
}

.sak_i18n_locale <- function(catalog, locale = NULL) {
  requested <- if (is.null(locale) || length(locale) == 0 || is.na(locale[[1]]) || !nzchar(trimws(as.character(locale[[1]])))) {
    Sys.getenv("SHINYAPPKIT_LOCALE", catalog$default_locale)
  } else {
    as.character(locale[[1]])
  }

  requested <- trimws(requested)
  if (requested %in% catalog$locales) return(requested)
  catalog$fallback_locale
}

.sak_i18n_translate_one <- function(catalog, key, locale, values, missing) {
  row <- match(key, catalog$translations$key)
  if (is.na(row)) {
    if (identical(missing, "error")) stop("Missing translation key: ", key, call. = FALSE)
    return(key)
  }

  value <- .sak_i18n_value(catalog, row, locale)
  if (!nzchar(value)) value <- .sak_i18n_value(catalog, row, catalog$fallback_locale)
  if (!nzchar(value)) value <- .sak_i18n_value(catalog, row, catalog$default_locale)
  if (!nzchar(value)) {
    if (identical(missing, "error")) stop("Missing translation value for key: ", key, call. = FALSE)
    if (identical(missing, "fallback")) return(catalog$translations$key[[row]])
    return(key)
  }

  if (length(values) == 0) return(value)
  as.character(glue::glue_data(.x = values, value, .envir = parent.frame()))
}

.sak_i18n_value <- function(catalog, row, locale) {
  value <- catalog$translations[[locale]][[row]]
  if (is.null(value) || is.na(value)) "" else as.character(value)
}
