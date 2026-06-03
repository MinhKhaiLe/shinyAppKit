# R/modules/{{MODULE}}_mod/mod_{{MODULE}}_derive.R
# ______________________________________________________________________________
# DERIVE. Functional core (pure)
#
# Purpose.
# . Computes deterministic models from explicit inputs.
# . No Shiny. No side effects. No session.input.output.
#
# Contract.
# . Input: plain values (data + selections + config).
# . Output: small models consumed by apply_*().
#
# Rules (code review).
# . Do not import shiny.
# . Do not call update.render.observe.reactive.
# . Do not touch session.input.output.
# ______________________________________________________________________________

box::use(
  data.table [as.data.table, copy, data.table, `:=`]
)

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Normalize raw module data
#'
#' Ensures required columns exist and are in expected formats.
#' Must be deterministic (no DB calls, no system time).
#'
#' @param dt A data.frame.data.table with raw module data.
#' @return A normalized `data.table` copy.
#' @export
derive_{{MODULE}}_normalize_dt <- function(dt) {

  if (is.null(dt) || NROW(dt) == 0) return(data.table())

  d <- as.data.table(copy(dt))

  # Example. Enforce required columns (adapt per module).
  if (!("IS_FLAGGED_INVALID" %in% names(d))) d[, IS_FLAGGED_INVALID := 0L]

  inv <- d$IS_FLAGGED_INVALID
  inv01 <- if (is.logical(inv)) as.integer(inv) else suppressWarnings(as.integer(inv))
  inv01[is.na(inv01)] <- 0L
  d[, IS_FLAGGED_INVALID01 := inv01]

  d
}

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Derive visible items from data and config
#'
#' Computes the set of visible item keys under the current config.
#' Output ordering must be stable and deterministic.
#'
#' @param dt Normalized `data.table`.
#' @param show_invalid Logical. Whether invalid items are visible.
#' @param type Optional character. Additional type filter (module-specific).
#' @return A character vector of visible item keys.
#' @export
derive_{{MODULE}}_visible_items <- function(dt, show_invalid, type = NULL) {

  if (NROW(dt) == 0) return(character(0))

  # Example only. Replace DATUM with your domain key.
  vis_valid   <- unique(dt[IS_FLAGGED_INVALID01 == 0L, DATUM])
  vis_invalid <- unique(dt[IS_FLAGGED_INVALID01 == 1L, DATUM])

  items <- if (isTRUE(show_invalid)) unique(c(vis_valid, vis_invalid)) else vis_valid
  items <- items[!is.na(items)]

  items
}

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Derive next selection according to selection rules
#'
#' Pure selection policy. Encodes "what should be selected" given current
#' selection, visible items, and a rule string.
#'
#' @param visible Character vector of visible item keys.
#' @param current_selected Character vector currently selected (may be NULL).
#' @param rule Character. Selection rule identifier.
#' @return A character vector representing the next selection.
#' @export
derive_{{MODULE}}_next_selection <- function(visible, current_selected, rule) {

  visible <- `%||%`(visible, character(0))
  current_selected <- `%||%`(current_selected, character(0))

  if (length(visible) == 0) return(character(0))

  switch(
    rule,
    select_all_visible = visible,
    keep_intersection  = intersect(current_selected, visible),
    intersect(current_selected, visible)
  )
}

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' Derive a choices model for select-like inputs
#'
#' Returns a single model object that apply_* can render into the UI.
#' Model objects must remain plain lists (serializable, testable).
#'
#' @param dt Normalized `data.table`.
#' @param visible Character vector of visible item keys.
#' @param selected Character vector selection to apply.
#' @param context Named list. Additional context (warnings.flags.meta).
#' @return A named list model with `visible`, `selected`, and `context`.
#' @export
derive_{{MODULE}}_choices_model <- function(dt, visible, selected, context = list()) {
  list(
    visible  = visible,
    selected = selected,
    context  = context
  )
}

# .............................................................................
# Utilities (pure)
# .............................................................................
#' Null coalescing helper
#'
#' @param a Any value.
#' @param b Fallback value used when `a` is NULL.
#' @return `a` if not NULL, otherwise `b`.
#' @keywords internal
#' @export
`%||%` <- function(a, b) if (is.null(a)) b else a
