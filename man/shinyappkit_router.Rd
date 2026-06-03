% Please edit documentation in R/enterprise_router.R
\name{shinyappkit_router}
\alias{shinyappkit_route}
\alias{shinyappkit_router}
\alias{shinyappkit_router_ui}
\alias{shinyappkit_router_nav}
\alias{shinyappkit_router_view}
\title{Create and Render ShinyAppKit Route Registries}
\usage{
shinyappkit_route(
  id,
  title,
  ...,
  description = NULL,
  icon = NULL,
  group = NULL,
  order = 100,
  default = FALSE,
  permission = NULL
)

shinyappkit_router(routes, default = NULL, title = "Application navigation")

shinyappkit_router_ui(
  router,
  active = NULL,
  id = "shinyappkit-router",
  include_nav = TRUE,
  aria_label = router$title
)

shinyappkit_router_nav(router, active = NULL, aria_label = router$title)

shinyappkit_router_view(router, active = NULL)
}
\arguments{
\item{id}{Character scalar. Stable route identifier used in URL hashes and
DOM metadata.}

\item{title}{Character scalar. Human-readable route title.}

\item{...}{Shiny UI content rendered for the route.}

\item{description}{Optional short route description rendered in navigation.}

\item{icon}{Optional short icon label rendered in route navigation.}

\item{group}{Optional route group label.}

\item{order}{Numeric ordering key.}

\item{default}{Logical. Marks this route as the default route.}

\item{permission}{Optional permission string for governance-aware apps.}

\item{routes}{A non-empty list of routes from \code{shinyappkit_route()}.}

\item{active}{Optional active route id. Unknown values fall back to the
router default.}

\item{include_nav}{Logical. If \code{TRUE}, renders route navigation.}

\item{aria_label}{Character scalar. Accessible navigation label.}

\item{router}{A router from \code{shinyappkit_router()}.}
}
\value{
\code{shinyappkit_route()} returns a \code{shinyappkit_route} object.
\code{shinyappkit_router()} returns a \code{shinyappkit_router} object.
The render helpers return Shiny UI tags.
}
\description{
Defines route metadata and renders a hash-based route navigation layer for
ShinyAppKit applications. The API keeps screens testable as plain R objects
while exposing deep links, active route state, and permission metadata for
enterprise governance.
}
\examples{
router <- shinyappkit_router(list(
  shinyappkit_route(
    id = "overview",
    title = "Overview",
    default = TRUE,
    shiny::tags$p("Overview")
  ),
  shinyappkit_route(
    id = "operations",
    title = "Operations",
    permission = "ops:view",
    shiny::tags$p("Operations")
  )
))

shinyappkit_router_ui(router)
}
