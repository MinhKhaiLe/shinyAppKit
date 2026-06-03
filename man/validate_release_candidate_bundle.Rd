\name{validate_release_candidate_bundle}
\alias{validate_release_candidate_bundle}
\title{Validate a ShinyAppKit Release Candidate Bundle}
\usage{
validate_release_candidate_bundle(
  path = getwd(),
  output_dir = file.path(path, "governance"),
  profile = c("enterprise", "regulated", "starter"),
  target_version = "2.0.0",
  release_channel = c("internal", "external"),
  readiness_threshold = 90,
  require_pkgdown = TRUE,
  require_demo_app = NULL,
  require_positioning = TRUE,
  require_prod_release = TRUE,
  require_clean_git = FALSE
)
}
\arguments{
\item{path}{Character scalar. Project root.}
\item{output_dir}{Character scalar. Directory for release-candidate files.}
\item{profile}{Character scalar. One of \code{"enterprise"}, \code{"regulated"}, or \code{"starter"}.}
\item{target_version}{Character scalar or \code{NULL}. Minimum version expected for the release candidate.}
\item{release_channel}{Character scalar. One of \code{"internal"} or \code{"external"}.}
\item{readiness_threshold}{Numeric readiness score required by the candidate.}
\item{require_pkgdown}{Logical. Require built pkgdown pages under \code{docs/}.}
\item{require_demo_app}{Logical or \code{NULL}. Require a packaged demo app. When \code{NULL}, the demo is required only when \code{inst/examples/enterprise-demo} exists.}
\item{require_positioning}{Logical. Require ShinyAppKit enterprise positioning files.}
\item{require_prod_release}{Logical. Require \code{isProdRelease: TRUE} in \code{DESCRIPTION}.}
\item{require_clean_git}{Logical. Require a clean Git worktree.}
}
\value{
A list with class \code{shinyappkit_release_candidate_validation}.
}
\description{
Recomputes the release-candidate checks without writing artifacts. Use this as
the final local gate before promoting a candidate to a production or external
release.
}
\examples{
\dontrun{
validate_release_candidate_bundle(".")
}
}
