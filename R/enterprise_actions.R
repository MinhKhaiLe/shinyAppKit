# Enterprise action registry and command palette for ShinyAppKit.

#' Create a ShinyAppKit Action
#'
#' @description
#' Defines one discoverable application action. Actions can link to a route,
#' emit a Shiny input event, or open an external/internal URL while keeping
#' labels, groups, permissions, and search keywords in one testable object.
#'
#' @param id Character scalar. Stable action identifier.
#' @param label Character scalar. Human-readable action label.
#' @param description Optional short action description.
#' @param icon Optional icon label or short glyph rendered in the palette.
#' @param group Optional action group.
#' @param permission Optional permission string for governed apps.
#' @param route Optional route id. Rendered as a hash link.
#' @param href Optional URL used when `route` is not provided.
#' @param input_id Optional Shiny input id that receives an event on click.
#' @param keywords Optional search keywords.
#' @param shortcut Optional keyboard shortcut metadata stored as
#'   `aria-keyshortcuts`.
#' @param variant Character scalar. One of `"secondary"`, `"primary"`, or
#'   `"danger"`.
#'
#' @return A list with class `shinyappkit_action`.
#' @export
shinyappkit_action <- function(
    id,
    label,
    description = NULL,
    icon = NULL,
    group = NULL,
    permission = NULL,
    route = NULL,
    href = NULL,
    input_id = NULL,
    keywords = NULL,
    shortcut = NULL,
    variant = c("secondary", "primary", "danger")
) {
  variant <- match.arg(variant)
  id <- .sak_action_id(id)
  label <- .sak_action_label(label, "label")
  route <- .sak_action_optional(route)
  href <- .sak_action_optional(href)

  if (nzchar(route)) {
    href <- paste0("#", .sak_action_id(route))
  }

  structure(
    list(
      id = id,
      label = label,
      description = .sak_action_optional(description),
      icon = .sak_action_optional(icon),
      group = .sak_action_optional(group),
      permission = .sak_action_optional(permission),
      route = route,
      href = href,
      input_id = .sak_action_optional(input_id),
      keywords = .sak_action_vector(keywords),
      shortcut = .sak_action_optional(shortcut),
      variant = variant
    ),
    class = "shinyappkit_action"
  )
}

#' Create a ShinyAppKit Action Registry
#'
#' @param actions A list of actions created with `shinyappkit_action()`.
#' @param title Character scalar. Registry title.
#'
#' @return A list with class `shinyappkit_action_registry`.
#' @export
shinyappkit_actions <- function(actions, title = "Application actions") {
  if (!is.list(actions) || length(actions) == 0) {
    stop("`actions` must be a non-empty list of shinyappkit_action objects.", call. = FALSE)
  }

  actions <- lapply(actions, .sak_as_action)
  ids <- vapply(actions, function(action) action$id, character(1))
  if (anyDuplicated(ids)) {
    stop("Action ids must be unique: ", paste(ids[duplicated(ids)], collapse = ", "), call. = FALSE)
  }

  groups <- vapply(actions, function(action) action$group, character(1))
  labels <- vapply(actions, function(action) action$label, character(1))
  actions <- actions[order(groups, labels, ids)]

  structure(
    list(
      title = .sak_action_label(title, "title"),
      actions = actions
    ),
    class = "shinyappkit_action_registry"
  )
}

#' @export
print.shinyappkit_action_registry <- function(x, ...) {
  cat("ShinyAppKit Action Registry\n")
  cat("Title: ", x$title, "\n", sep = "")
  cat("Actions: ", length(x$actions), "\n", sep = "")
  invisible(x)
}

#' Summarize ShinyAppKit Actions
#'
#' @param registry A registry from `shinyappkit_actions()`.
#'
#' @return A data frame with one row per action.
#' @export
shinyappkit_action_table <- function(registry) {
  registry <- .sak_as_action_registry(registry)
  rows <- lapply(registry$actions, function(action) {
    data.frame(
      id = action$id,
      label = action$label,
      group = action$group,
      permission = action$permission,
      route = action$route,
      href = action$href,
      input_id = action$input_id,
      variant = action$variant,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Render a ShinyAppKit Command Palette
#'
#' @description
#' Renders a searchable command surface for a ShinyAppKit action registry. The
#' palette filters actions on the client and can emit Shiny input events for
#' server-side workflows.
#'
#' @param registry A registry from `shinyappkit_actions()`.
#' @param id Character scalar. DOM id for the command palette.
#' @param title Character scalar. Visible section title.
#' @param search_label Character scalar. Accessible label and placeholder for
#'   the search input.
#' @param empty_label Character scalar. Text shown when no action matches.
#'
#' @return A Shiny UI tag.
#' @export
shinyappkit_command_palette <- function(
    registry,
    id = "shinyappkit-command-palette",
    title = registry$title,
    search_label = "Search actions",
    empty_label = "No matching actions"
) {
  registry <- .sak_as_action_registry(registry)
  id <- .sak_action_dom_id(id)

  shiny::tags$section(
    id = id,
    class = "sak-command-palette",
    `data-sak-command-palette` = "true",
    shiny::tags$header(
      class = "sak-command-palette__header",
      shiny::tags$h2(title),
      shiny::tags$input(
        type = "search",
        class = "form-control sak-command-palette__search",
        placeholder = search_label,
        `aria-label` = search_label,
        `data-sak-command-search` = "true",
        autocomplete = "off"
      )
    ),
    shiny::tags$div(
      class = "sak-command-list",
      role = "list",
      lapply(registry$actions, .sak_action_tag)
    ),
    shiny::tags$p(
      class = "sak-command-empty",
      `data-sak-command-empty` = "true",
      hidden = "hidden",
      empty_label
    ),
    .sak_command_palette_script()
  )
}

.sak_action_tag <- function(action) {
  search <- tolower(paste(c(
    action$id,
    action$label,
    action$description,
    action$group,
    action$permission,
    action$route,
    action$keywords
  ), collapse = " "))

  content <- shiny::tagList(
    if (nzchar(action$icon)) shiny::tags$span(class = "sak-command__icon", `aria-hidden` = "true", action$icon),
    shiny::tags$span(
      class = "sak-command__body",
      shiny::tags$span(class = "sak-command__label", action$label),
      if (nzchar(action$description)) shiny::tags$span(class = "sak-command__description", action$description)
    ),
    if (nzchar(action$group)) shiny::tags$span(class = "sak-command__group", action$group)
  )

  attributes <- list(
    class = paste("sak-command", paste0("sak-command--", action$variant)),
    role = "listitem",
    `data-sak-action` = action$id,
    `data-sak-action-search` = search,
    `data-sak-action-input` = if (nzchar(action$input_id)) action$input_id else NULL,
    `data-sak-action-route` = if (nzchar(action$route)) action$route else NULL,
    `data-sak-action-permission` = if (nzchar(action$permission)) action$permission else NULL,
    `aria-keyshortcuts` = if (nzchar(action$shortcut)) action$shortcut else NULL,
    `aria-label` = paste(c(action$label, action$description), collapse = ". ")
  )

  if (nzchar(action$href)) {
    do.call(shiny::tags$a, c(attributes, list(href = action$href), list(content)))
  } else {
    do.call(shiny::tags$button, c(attributes, list(type = "button"), list(content)))
  }
}

.sak_command_palette_script <- function() {
  shiny::tags$script(
    "(function(){",
    "function setup(root){",
    "var search=root.querySelector('[data-sak-command-search]');",
    "var empty=root.querySelector('[data-sak-command-empty]');",
    "var actions=Array.prototype.slice.call(root.querySelectorAll('[data-sak-action]'));",
    "function update(){",
    "var query=(search&&search.value||'').toLowerCase().trim();",
    "var count=0;",
    "actions.forEach(function(action){",
    "var haystack=action.getAttribute('data-sak-action-search')||'';",
    "var show=!query||haystack.indexOf(query)!==-1;",
    "action.hidden=!show;",
    "if(show){count+=1;}",
    "});",
    "if(empty){empty.hidden=count!==0;}",
    "}",
    "if(search){search.addEventListener('input',update);}",
    "actions.forEach(function(action){",
    "action.addEventListener('click',function(){",
    "var input=action.getAttribute('data-sak-action-input');",
    "if(input&&window.Shiny&&window.Shiny.setInputValue){",
    "window.Shiny.setInputValue(input,{id:action.getAttribute('data-sak-action'),route:action.getAttribute('data-sak-action-route')||'',at:new Date().toISOString()},{priority:'event'});",
    "}",
    "});",
    "});",
    "update();",
    "}",
    "document.addEventListener('DOMContentLoaded',function(){",
    "document.querySelectorAll('[data-sak-command-palette=\"true\"]').forEach(setup);",
    "});",
    "})();"
  )
}

.sak_as_action <- function(action) {
  if (inherits(action, "shinyappkit_action")) return(action)
  stop("All actions must be created with shinyappkit_action().", call. = FALSE)
}

.sak_as_action_registry <- function(registry) {
  if (inherits(registry, "shinyappkit_action_registry")) return(registry)
  shinyappkit_actions(registry)
}

.sak_action_id <- function(id) {
  id <- tolower(trimws(as.character(id[[1]])))
  id <- gsub("[^a-z0-9_-]+", "-", id)
  id <- gsub("^-+|-+$", "", id)
  if (!nzchar(id)) stop("Action id must contain at least one letter or number.", call. = FALSE)
  id
}

.sak_action_dom_id <- function(id) {
  id <- trimws(as.character(id[[1]]))
  id <- gsub("[^A-Za-z0-9_-]+", "-", id)
  id <- gsub("^-+|-+$", "", id)
  if (!nzchar(id)) stop("`id` must contain at least one letter or number.", call. = FALSE)
  id
}

.sak_action_optional <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return("")
  as.character(value[[1]])
}

.sak_action_label <- function(value, name) {
  if (is.null(value) || length(value) != 1L || is.na(value[[1]]) || !nzchar(trimws(as.character(value[[1]])))) {
    stop("`", name, "` must be a non-empty character scalar.", call. = FALSE)
  }

  as.character(value[[1]])
}

.sak_action_vector <- function(value) {
  if (is.null(value) || length(value) == 0) return(character(0))
  out <- as.character(unlist(value, use.names = FALSE))
  unique(out[nzchar(out)])
}
