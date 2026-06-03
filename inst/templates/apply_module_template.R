# R/modules/{{MODULE}}_mod/mod_{{MODULE}}_apply.R
# _____________________________________________________________________________
# APPLY. Imperative shell (UI adapter)
#
# Purpose.
# . Translates derived models into Shiny UI updates (side effects).
# . Central place for update*.renderUI labels.freezeReactiveValue.
#
# Contract.
# . Input: session + derived model object(s) + explicit UI ids.
# . Output: invisible(TRUE). UI is updated as a side effect.
#
# Rules (code review).
# . Do not implement business rules here.
# . Do not compute selections here.
# . Only translate models -> UI calls.
# _____________________________________________________________________________

box::use(
  shiny [freezeReactiveValue, updateSelectInput, updateSelectizeInput, tags]
)

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Apply selectize choices model to UI
#'
#' Applies a derived choices model (visible.selected.context) to a selectize input.
#' This function must not compute the model. It only renders it.
#'
#' @param session Shiny session.
#' @param input_id Character. Input id (without namespace).
#' @param model Named list. Expected fields: `visible`, `selected`, `context`.
#' @param render_fn Optional function. Signature: `(visible, context) -> named choices`.
#'
#' @return Invisibly `TRUE`.
#' @export
apply_{{MODULE}}_selectize_choices <- function(session, input_id, model, render_fn = NULL) {

  stopifnot(
    !is.null(session),
    is.character(input_id), length(input_id) == 1L, nzchar(input_id),
    is.list(model)
  )

  visible  <- `%||%`(model$visible, character(0))
  selected <- `%||%`(model$selected, character(0))
  context  <- `%||%`(model$context, list())

  # Render labels.
  # . Keep render_fn deterministic (no I.O).
  # . Return a named vector for selectize labels.
  choices_named <- if (!is.null(render_fn)) {
    render_fn(visible, context)
  } else {
    visible
  }

  if (is.null(names(choices_named))) names(choices_named) <- as.character(choices_named)

  freezeReactiveValue(session$input, input_id)
  updateSelectizeInput(
    session  = session,
    inputId  = input_id,
    choices  = choices_named,
    selected = selected
  )

  invisible(TRUE)
}

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Apply select input choices to UI
#'
#' Thin adapter around `updateSelectInput()`.
#'
#' @param session Shiny session.
#' @param input_id Character. Input id (without namespace).
#' @param choices Vector. Named or unnamed.
#' @param selected Optional selected value.
#' @param label Optional label (character or tag).
#'
#' @return Invisibly `TRUE`.
#' @export
apply_{{MODULE}}_select_choices <- function(session, input_id, choices, selected = NULL, label = NULL) {

  stopifnot(
    !is.null(session),
    is.character(input_id), length(input_id) == 1L, nzchar(input_id)
  )

  freezeReactiveValue(session$input, input_id)
  updateSelectInput(
    session  = session,
    inputId  = input_id,
    choices  = choices,
    selected = selected,
    label    = label
  )

  invisible(TRUE)
}

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Render an info label (tooltip)
#'
#' Creates a UI label with an optional tooltip. Pure UI helper.
#'
#' @param label_text Character. The visible label.
#' @param tooltip_text Optional character. Tooltip content.
#'
#' @return A Shiny tag or character label.
#' @export
apply_{{MODULE}}_label_with_info <- function(label_text, tooltip_text = NULL) {

  if (is.null(tooltip_text) || !nzchar(tooltip_text)) return(label_text)

  tags$div(
    style = "display:flex; align-items:center; justify-content:space-between; gap:8px;",
    tags$span(label_text),
    tags$span("ⓘ", class = "hint-info", title = tooltip_text)
  )
}

# .............................................................................
# Utilities (local)
# .............................................................................
# Note.
# . Duplicated across templates by design.
# . If you want a single implementation, move to a shared utility module.
`%||%` <- function(a, b) if (is.null(a)) b else a
