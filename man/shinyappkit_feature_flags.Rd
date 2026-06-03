% Please edit documentation in R/enterprise_feature_flags.R
\name{shinyappkit_feature_flags}
\alias{shinyappkit_feature_flags}
\alias{shinyappkit_feature_enabled}
\alias{shinyappkit_feature_gate}
\alias{validate_feature_flags}
\alias{use_feature_flags}
\title{Create and Validate ShinyAppKit Feature Flags}
\usage{
shinyappkit_feature_flags(
  flags = NULL,
  environment = Sys.getenv("APP_ENV", "default"),
  default_enabled = FALSE
)

shinyappkit_feature_enabled(
  registry,
  feature,
  environment = NULL,
  role = NULL,
  actor = NULL,
  default = FALSE
)

shinyappkit_feature_gate(
  registry,
  feature,
  ...,
  fallback = NULL,
  environment = NULL,
  role = NULL,
  actor = NULL
)

validate_feature_flags(path = getwd())

use_feature_flags(path = getwd(), app_name = NULL, overwrite = FALSE)
}
\arguments{
\item{flags}{Path to a YAML file, named list of feature definitions, or
\code{NULL} to read \code{config/feature-flags.yml}.}

\item{environment}{Character scalar. Current runtime environment.}

\item{default_enabled}{Logical. Default enabled state for definitions that omit
an explicit \code{enabled} value.}

\item{registry}{A registry from \code{shinyappkit_feature_flags()}.}

\item{feature}{Character scalar. Feature name.}

\item{role}{Optional user role or roles.}

\item{actor}{Optional user identifier for deterministic percentage rollouts.}

\item{default}{Logical value returned for unknown features.}

\item{...}{Shiny UI content rendered when the feature is enabled.}

\item{fallback}{Optional Shiny UI content rendered when disabled.}

\item{path}{Character scalar. Project root or feature-flag YAML file.}

\item{app_name}{Character scalar. App name used in generated metadata.}

\item{overwrite}{Logical. Overwrite an existing feature-flag file.}
}
\value{
\code{shinyappkit_feature_flags()} returns a
\code{shinyappkit_feature_flags} registry.
\code{shinyappkit_feature_enabled()} returns a logical scalar.
\code{shinyappkit_feature_gate()} returns Shiny UI tags.
\code{validate_feature_flags()} returns a
\code{shinyappkit_feature_flag_validation} object.
\code{use_feature_flags()} invisibly returns a file-action data frame.
}
\description{
Creates YAML-backed feature flags for ShinyAppKit applications. Flags can be
scoped by environment, role, and rollout percentage so teams can introduce new
screens gradually while keeping the rollout policy visible in CI and release
evidence.
}
\examples{
registry <- shinyappkit_feature_flags(list(
  features = list(
    operations_route = list(
      enabled = TRUE,
      environments = c("default", "quality"),
      roles = c("operator", "admin"),
      rollout = 100
    )
  )
))

shinyappkit_feature_enabled(
  registry,
  "operations_route",
  role = "operator"
)
}
