% Please edit documentation in R/enterprise_i18n.R
\name{shinyappkit_i18n_catalog}
\alias{shinyappkit_i18n_catalog}
\alias{shinyappkit_i18n_translate}
\alias{shinyappkit_i18n_locales}
\alias{shinyappkit_i18n_ui}
\alias{use_i18n_catalog}
\title{Create and Use ShinyAppKit i18n Catalogs}
\usage{
shinyappkit_i18n_catalog(
  translations,
  default_locale = "en",
  fallback_locale = default_locale
)

shinyappkit_i18n_translate(
  catalog,
  key,
  locale = NULL,
  ...,
  .missing = c("key", "fallback", "error")
)

shinyappkit_i18n_locales(catalog)

shinyappkit_i18n_ui(
  catalog,
  input_id = "locale",
  label = "Language",
  selected = NULL
)

use_i18n_catalog(path = getwd(), app_name = NULL, overwrite = FALSE)
}
\arguments{
\item{translations}{Data frame or path to a CSV translation catalog. The
catalog must contain a \code{key} column and one column per locale.}

\item{default_locale}{Character scalar. Default locale.}

\item{fallback_locale}{Character scalar. Locale used when a translation is
missing in the requested locale.}

\item{catalog}{A catalog from \code{shinyappkit_i18n_catalog()}.}

\item{key}{Character vector of translation keys.}

\item{locale}{Optional locale. Defaults to \code{SHINYAPPKIT_LOCALE} or the
catalog default locale.}

\item{...}{Values used for glue interpolation in translation strings.}

\item{.missing}{Missing-value behavior. Use \code{"key"} to return the key,
\code{"fallback"} to return the fallback value, or \code{"error"} to fail.}

\item{input_id}{Character scalar. Shiny input id for the locale selector.}

\item{label}{Character scalar. Selector label.}

\item{selected}{Optional selected locale.}

\item{path}{Character scalar. Project root.}

\item{app_name}{Character scalar. App name used in starter translations.}

\item{overwrite}{Logical. Overwrite an existing catalog.}
}
\value{
\code{shinyappkit_i18n_catalog()} returns a \code{shinyappkit_i18n_catalog}
object. \code{shinyappkit_i18n_translate()} returns a character vector.
\code{shinyappkit_i18n_locales()} returns locale names.
\code{shinyappkit_i18n_ui()} returns a Shiny UI tag.
\code{use_i18n_catalog()} invisibly returns a data frame with file actions.
}
\description{
Creates CSV-backed translation catalogs for ShinyAppKit applications, translates
keys with locale fallback, and scaffolds a starter \code{config/i18n.csv} that
can be reviewed outside R source code.
}
\examples{
catalog <- shinyappkit_i18n_catalog(data.frame(
  key = c("greeting", "status"),
  en = c("Hello {name}", "Ready"),
  de = c("Hallo {name}", "Bereit"),
  stringsAsFactors = FALSE
))

shinyappkit_i18n_translate(catalog, "greeting", locale = "de", name = "Team")
shinyappkit_i18n_locales(catalog)
}
