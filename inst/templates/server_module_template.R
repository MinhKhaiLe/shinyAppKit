# R/modules/{{MODULE}}_mod/mod_{{MODULE}}_server.R
# ____________________________________________________________________________
# SERVER. Orchestrator
#
# Purpose.
# . Owns Shiny reactivity (reactive.observe.render).
# . Calls derive_* (pure) to compute models.
# . Calls apply_* (side effects) to update UI.
# . Returns a stable public API (reactives) for composition.
#
# Team rules.
# . No heavy business logic inline (move to derive).
# . Keep observers short. Prefer "derive model -> apply model".
# . Treat the returned API as a contract. Changes are breaking changes.
# ____________________________________________________________________________

box::use(
  shiny [moduleServer, reactive, reactiveVal, observeEvent, req, validate, need]
)

# Import module-local derive/apply helpers.
# . Keep derive pure.
# . Keep apply side-effecting (UI updates, state mutations).
box::use(
  R/modules/{{MODULE}}_mod/mod_{{MODULE}}_derive [
    derive_{{MODULE}}_normalize_dt
    # , derive_{{MODULE}}_choices_model
    # , derive_{{MODULE}}_visible_items
    # , derive_{{MODULE}}_next_selection
  ],
  R/modules/{{MODULE}}_mod/mod_{{MODULE}}_apply [
    apply_{{MODULE}}_selectize_choices
    # , apply_{{MODULE}}_select_choices
    # , apply_{{MODULE}}_label_with_info
  ]
)

# Contract.marker.
# . Parsed by regenerate_module_tests().
# . Keep fields in sync with the returned API list.
# Contract.marker: type=list; object=api; fields=data,state,data_scoped,debug

# .............................................................................
#' @title {{MODULE}} module
#'
#' @description
#' Orchestrates reactive flows and UI updates for `{{MODULE}}_mod`.
#'
#' **Responsibilities**
#' - Owns Shiny reactivity (`reactive`, `observeEvent`, `render*`).
#' - Computes models via `derive_*` helpers (pure).
#' - Applies UI updates via `apply_*` helpers (side effects).
#' - Returns a stable public API for downstream composition.
#'
#' **Non-goals**
#' - No business logic inside observers.
#' - No implicit state changes outside `apply_*`.
#'
#' @section Run interactively:
#' Run `dev_{{MODULE}}_app.R`.
#'
#' @param id Character scalar. Namespace id for this module instance.
#' @param data Reactive expression returning the module's raw data.
#' @param config Optional list or reactive returning a list.
#' @param debug Logical. When `TRUE`, exposes additional debug reactives.
#' @param ... Reserved for forward compatibility. Do not use in new modules.
#'
#' @return
#' A named list of public reactives (module contract):
#' - `data`: normalized raw data (reactive)
#' - `state`: central module state (reactiveVal)
#' - `data_scoped`: scoped view derived from `data` and `state` (reactive)
#' - `debug`: debug payload or `NULL` (reactive)
#'
#' @examples
#' \dontrun{
#' box::use(shiny[reactiveVal])
#'
#' data_r <- reactiveVal(data.frame(x = 1:3))
#'
#' api <- mod_{{MODULE}}_server(
#'   id     = "{{MODULE}}",
#'   data   = function() data_r(),
#'   config = list(),
#'   debug  = TRUE
#' )
#'
#' # Downstream composition reads from the contract.
#' api$data_scoped()
#' api$debug()
#' }
#'
#' @name mod_{{MODULE}}
NULL

#' @rdname mod_{{MODULE}}
#' @export
mod_{{MODULE}}_server <- function(id, data, config = NULL, debug = FALSE, ...) {

  moduleServer(id, function(input, output, session) {

    # .........................................................................
    # 0) Guard rails. Fail early, fail clear.
    # .........................................................................
    req(is.function(data))

    # .........................................................................
    # 1) Config. Normalize once. Treat as read-only thereafter.            ----
    # .........................................................................
    cfg <- reactive({
      if (is.null(config)) return(list())
      if (is.function(config)) return(config())
      if (is.list(config)) return(config)
      validate(need(FALSE, "`config` must be NULL, a list, or a reactive returning a list."))
    })

    # .........................................................................
    # 2) Data pipeline. Normalize once, then build everything from it.     ----
    # .........................................................................
    dt_raw <- reactive({
      dt <- data()

      # Optional. Per-module guard. Keep cheap.
      # validate_{{MODULE}}_data(dt)

      derive_{{MODULE}}_normalize_dt(dt)
    })

    # .........................................................................
    # 3) Central module state. Explicit, minimal, testable.                ----
    # .........................................................................
    # Rule.
    # . Keep this small.
    # . Derived UI state belongs in derive/apply models, not here.
    state <- reactiveVal(list(
      initialized = FALSE
      # , selected = NULL
      # , flags    = list()
    ))

    # .........................................................................
    # 4) Derive -> Apply. The only allowed server pattern.                 ----
    # .........................................................................
    # Pattern.
    # . Observe triggers.
    # . Derive a model (pure).
    # . Apply to UI/state (side effects).
    #
    # observeEvent(list(dt_raw(), cfg()), {
    #   model <- derive_{{MODULE}}_choices_model(
    #     dt      = dt_raw(),
    #     state   = state(),
    #     context = list(cfg = cfg())
    #   )
    #   apply_{{MODULE}}_selectize_choices(
    #     session   = session,
    #     input_id  = "some_input",
    #     model     = model,
    #     render_fn = NULL
    #   )
    # }, ignoreInit = FALSE)

    # .........................................................................
    # 5) Downstream outputs. Provide reactives, not observers.             ----
    # .........................................................................
    data_scoped <- reactive({
      dt <- dt_raw()
      st <- state()

      # TODO. Implement via derive_* helpers (no inline filtering rules).
      dt
    })

    # .........................................................................
    # 6) Debug surface. Explicit, opt-in, safe.                            ----
    # .........................................................................
    debug_info <- reactive({
      if (!isTRUE(debug)) return(NULL)

      list(
        n_rows = nrow(dt_raw()),
        cfg    = cfg(),
        state  = state()
      )
    })

    # .........................................................................
    # 7) Public API. Contract boundary.                                    ----
    # .........................................................................
    # Contract.
    # . Downstream modules depend on this shape.
    # . Renaming/removing fields is a breaking change.
    api <- list(
      data        = dt_raw,
      state       = state,
      data_scoped = data_scoped,
      debug       = debug_info
    )

    return(api)
  })
}
