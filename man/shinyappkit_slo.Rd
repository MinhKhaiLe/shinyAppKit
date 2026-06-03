% Please edit documentation in R/enterprise_slo.R
\name{shinyappkit_slo}
\alias{shinyappkit_slo}
\alias{shinyappkit_slo_objectives}
\alias{validate_operations_slo}
\alias{use_operations_slo}
\title{Create and Validate ShinyAppKit Operations SLOs}
\usage{
shinyappkit_slo(path = getwd())

shinyappkit_slo_objectives(slo)

validate_operations_slo(path = getwd())

use_operations_slo(path = getwd(), app_name = NULL, overwrite = FALSE)
}
\arguments{
\item{path}{Character scalar. Project root or SLO YAML path.}

\item{slo}{A SLO object from \code{shinyappkit_slo()}.}

\item{app_name}{Character scalar. App name used in the SLO artifact.}

\item{overwrite}{Logical. Overwrite an existing SLO artifact.}
}
\value{
\code{shinyappkit_slo()} returns a \code{shinyappkit_slo} object.
\code{shinyappkit_slo_objectives()} returns a data frame.
\code{validate_operations_slo()} returns a
\code{shinyappkit_slo_validation} object.
\code{use_operations_slo()} invisibly returns a file-action data frame.
}
\description{
Reads, scaffolds, and validates YAML-backed service-level objectives for
ShinyAppKit applications. The SLO artifact captures production ownership,
availability, latency, error-rate targets, escalation, and incident runbooks so
operational readiness is visible in CI and release evidence.
}
\examples{
\dontrun{
use_operations_slo(".")
slo <- shinyappkit_slo(".")
shinyappkit_slo_objectives(slo)
validate_operations_slo(".")
}
}
