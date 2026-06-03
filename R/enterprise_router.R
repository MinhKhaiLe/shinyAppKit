# Enterprise routing primitives for ShinyAppKit applications.

#' Create a ShinyAppKit Route
#'
#' @description
#' Defines one screen route for a ShinyAppKit application. Routes are plain R
#' objects so application navigation can be tested, documented, and rendered
#' without coupling business modules to a specific navbar implementation.
#'
#' @param id Character scalar. Stable route identifier used in hashes and
#'   `data-route-id` attributes.
#' @param title Character scalar. Human-readable route title.
#' @param ... UI content rendered for the route.
#' @param description Optional short route description.
#' @param icon Optional icon name rendered in route navigation.
#' @param group Optional group label for navigation.
#' @param order Numeric ordering key.
#' @param default Logical. Marks this route as the default route.
#' @param permission Optional permission string for governance-aware apps.
#'
#' @return A list with class `shinyappkit_route`.
#' @export
shinyappkit_route <- function(
    id,
    title,
    ...,
    description = NULL,
    icon = NULL,
    group = NULL,
    order = 100,
    default = FALSE,
    permission = NULL
) {
  id <- .sak_route_id(id)
  order <- as.numeric(order[[1]])
  if (!is.finite(order)) stop("`order` must be a finite number.", call. = FALSE)

  structure(
    list(
      id = id,
      title = .sak_route_label(title, "title"),
      description = .sak_route_optional(description),
      icon = .sak_route_optional(icon),
      group = .sak_route_optional(group),
      order = order,
      default = isTRUE(default),
      permission = .sak_route_optional(permission),
      content = shiny::tagList(...)
    ),
    class = "shinyappkit_route"
  )
}

#' Create a ShinyAppKit Router
#'
#' @param routes A list of routes from `shinyappkit_route()`.
#' @param default Optional default route id.
#' @param title Optional router title.
#'
#' @return A list with class `shinyappkit_router`.
#' @export
shinyappkit_router <- function(routes, default = NULL, title = "Application navigation") {
  if (!is.list(routes) || length(routes) == 0) {
    stop("`routes` must be a non-empty list of shinyappkit_route objects.", call. = FALSE)
  }

  routes <- lapply(routes, .sak_as_route)
  ids <- vapply(routes, function(route) route$id, character(1))
  if (anyDuplicated(ids)) {
    stop("Route ids must be unique: ", paste(ids[duplicated(ids)], collapse = ", "), call. = FALSE)
  }

  order <- vapply(routes, function(route) route$order, numeric(1))
  routes <- routes[order(order, ids)]
  default <- .sak_router_default(routes, default)

  structure(
    list(
      title = as.character(title[[1]]),
      routes = routes,
      default = default
    ),
    class = "shinyappkit_router"
  )
}

#' @export
print.shinyappkit_router <- function(x, ...) {
  cat("ShinyAppKit Router\n")
  cat("Routes: ", length(x$routes), "\n", sep = "")
  cat("Default: ", x$default, "\n", sep = "")
  invisible(x)
}

#' Render ShinyAppKit Router UI
#'
#' @param router A router from `shinyappkit_router()`.
#' @param active Optional active route id.
#' @param id Character scalar. DOM id for the router root.
#' @param include_nav Logical. Render route navigation.
#' @param aria_label Character scalar. Accessible label for route navigation.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_router_ui <- function(
    router,
    active = NULL,
    id = "shinyappkit-router",
    include_nav = TRUE,
    aria_label = router$title
) {
  router <- .sak_as_router(router)
  active <- .sak_route_active(router, active)

  shiny::tags$section(
    id = id,
    class = "sak-router",
    `data-sak-router` = "true",
    `data-sak-default-route` = active,
    if (isTRUE(include_nav)) shinyappkit_router_nav(router, active = active, aria_label = aria_label),
    shinyappkit_router_view(router, active = active),
    .sak_router_script()
  )
}

#' Render ShinyAppKit Router Navigation
#'
#' @param router A router from `shinyappkit_router()`.
#' @param active Optional active route id.
#' @param aria_label Character scalar. Accessible label for navigation.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_router_nav <- function(router, active = NULL, aria_label = router$title) {
  router <- .sak_as_router(router)
  active <- .sak_route_active(router, active)

  shiny::tags$nav(
    class = "sak-route-nav",
    `aria-label` = .sak_route_label(aria_label, "aria_label"),
    lapply(router$routes, function(route) {
      classes <- c("sak-route-link", if (identical(route$id, active)) "is-active" else "")
      shiny::tags$a(
        class = paste(classes[nzchar(classes)], collapse = " "),
        href = paste0("#", route$id),
        `data-sak-route-link` = route$id,
        `data-sak-route-group` = if (nzchar(route$group)) route$group else NULL,
        `data-sak-route-permission` = if (nzchar(route$permission)) route$permission else NULL,
        `aria-current` = if (identical(route$id, active)) "page" else NULL,
        if (nzchar(route$icon)) shiny::tags$span(class = "sak-route-icon", `aria-hidden` = "true", route$icon),
        shiny::tags$span(class = "sak-route-title", route$title),
        if (nzchar(route$description)) shiny::tags$span(class = "sak-route-description", route$description)
      )
    })
  )
}

#' Render ShinyAppKit Router Panels
#'
#' @param router A router from `shinyappkit_router()`.
#' @param active Optional active route id.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_router_view <- function(router, active = NULL) {
  router <- .sak_as_router(router)
  active <- .sak_route_active(router, active)

  shiny::tags$div(
    class = "sak-route-view",
    lapply(router$routes, function(route) {
      shiny::tags$section(
        class = "sak-route-panel",
        `data-sak-route-panel` = route$id,
        `data-route-id` = route$id,
        `data-route-group` = if (nzchar(route$group)) route$group else NULL,
        `data-route-permission` = if (nzchar(route$permission)) route$permission else NULL,
        `aria-label` = route$title,
        hidden = if (identical(route$id, active)) NULL else "hidden",
        route$content
      )
    })
  )
}

.sak_route_id <- function(id) {
  id <- tolower(trimws(as.character(id[[1]])))
  id <- gsub("[^a-z0-9_-]+", "-", id)
  id <- gsub("^-+|-+$", "", id)
  if (!nzchar(id)) stop("Route id must contain at least one letter or number.", call. = FALSE)
  id
}

.sak_route_optional <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return("")
  as.character(value[[1]])
}

.sak_route_label <- function(value, name) {
  if (is.null(value) || length(value) != 1L || is.na(value[[1]]) || !nzchar(trimws(as.character(value[[1]])))) {
    stop("`", name, "` must be a non-empty character scalar.", call. = FALSE)
  }

  as.character(value[[1]])
}

.sak_as_route <- function(route) {
  if (inherits(route, "shinyappkit_route")) return(route)
  stop("All routes must be created with shinyappkit_route().", call. = FALSE)
}

.sak_as_router <- function(router) {
  if (inherits(router, "shinyappkit_router")) return(router)
  stop("`router` must be created with shinyappkit_router().", call. = FALSE)
}

.sak_router_default <- function(routes, default) {
  ids <- vapply(routes, function(route) route$id, character(1))
  if (!is.null(default) && length(default) == 1L && nzchar(default)) {
    default <- .sak_route_id(default)
    if (!default %in% ids) stop("Default route not found: ", default, call. = FALSE)
    return(default)
  }

  marked <- vapply(routes, function(route) isTRUE(route$default), logical(1))
  if (any(marked)) return(ids[which(marked)[[1]]])
  ids[[1]]
}

.sak_route_active <- function(router, active) {
  ids <- vapply(router$routes, function(route) route$id, character(1))
  if (!is.null(active) && length(active) == 1L && nzchar(active)) {
    active <- .sak_route_id(active)
    if (active %in% ids) return(active)
  }
  router$default
}

.sak_router_script <- function() {
  shiny::tags$script(
    "(function(){",
    "function activate(root,id){",
    "var links=root.querySelectorAll('[data-sak-route-link]');",
    "var panels=root.querySelectorAll('[data-sak-route-panel]');",
    "var found=false;",
    "panels.forEach(function(panel){",
    "var active=panel.getAttribute('data-sak-route-panel')===id;",
    "panel.hidden=!active;",
    "if(active){found=true;}",
    "});",
    "if(!found){id=root.getAttribute('data-sak-default-route');activate(root,id);return;}",
    "links.forEach(function(link){",
    "var active=link.getAttribute('data-sak-route-link')===id;",
    "link.classList.toggle('is-active',active);",
    "if(active){link.setAttribute('aria-current','page');}else{link.removeAttribute('aria-current');}",
    "});",
    "}",
    "function setup(root){",
    "var initial=(window.location.hash||'').replace(/^#/,'')||root.getAttribute('data-sak-default-route');",
    "activate(root,initial);",
    "root.querySelectorAll('[data-sak-route-link]').forEach(function(link){",
    "link.addEventListener('click',function(event){",
    "event.preventDefault();",
    "var id=link.getAttribute('data-sak-route-link');",
    "history.replaceState(null,'','#'+id);",
    "activate(root,id);",
    "});",
    "});",
    "window.addEventListener('hashchange',function(){",
    "activate(root,(window.location.hash||'').replace(/^#/,''));",
    "});",
    "}",
    "document.addEventListener('DOMContentLoaded',function(){",
    "document.querySelectorAll('[data-sak-router=\"true\"]').forEach(setup);",
    "});",
    "})();"
  )
}
