% Please edit documentation in R/enterprise_dependency_inventory.R
\name{build_dependency_inventory}
\alias{build_dependency_inventory}
\alias{read_dependency_inventory}
\alias{validate_dependency_inventory}
\alias{use_dependency_inventory}
\title{Build and Validate ShinyAppKit Dependency Inventories}
\usage{
build_dependency_inventory(
  path = getwd(),
  output = file.path(path, "compliance", "shinyappkit-dependencies.yml"),
  include_suggests = TRUE,
  overwrite = TRUE
)

read_dependency_inventory(path = getwd())

validate_dependency_inventory(path = getwd())

use_dependency_inventory(path = getwd(), app_name = NULL, overwrite = FALSE)
}
\arguments{
\item{path}{Character scalar. Project root or dependency inventory YAML path.}

\item{output}{Character scalar. Target YAML path.}

\item{include_suggests}{Logical. Include Suggests dependencies.}

\item{overwrite}{Logical. Overwrite an existing inventory.}

\item{app_name}{Character scalar. Reserved for consistency with other stack
scaffold helpers.}
}
\value{
\code{build_dependency_inventory()} returns a
\code{shinyappkit_dependency_inventory} object.
\code{read_dependency_inventory()} returns a parsed YAML list.
\code{validate_dependency_inventory()} returns a
\code{shinyappkit_dependency_inventory_validation} object.
\code{use_dependency_inventory()} invisibly returns a file-action data frame.
}
\description{
Builds a YAML dependency inventory from DESCRIPTION metadata and installed
package metadata. The inventory captures dependency type, declared version
requirements, installed versions, licenses, install status, and lockfile
presence so supply-chain evidence can be reviewed in CI and release evidence.
}
\examples{
\dontrun{
build_dependency_inventory(".")
validate_dependency_inventory(".")
}
}
