# R/modules/{{MODULE}}_mod/mod_{{MODULE}}_ui.R
# ____________________________________________________________________________
# UI. Layout only
#
# Purpose.
# . Defines structure and namespaced inputs/outputs.
# . Contains zero business logic and zero data manipulation.
# . Optimizes scanability: "what does the user see?"
#
# Team rules.
# . No reactive.observe.render in UI.
# . Use semantic sections: header.controls.content.footer.
# . Keep CSS minimal here. Prefer module CSS in www/{{MODULE}}.css.
# ____________________________________________________________________________

box::use(
  shiny [NS, tagList, tags, div]
)

# .............................................................................
#' @rdname mod_{{MODULE}}
#'
#' @param id Character. Namespace ID for this module instance.
#' @param title Optional character. Title displayed in the module header.
#' @param class Optional character. Additional CSS class for the outer container.
#'
#' @return A `shiny.tag` object representing the module UI.
#' @export
mod_{{MODULE}}_ui <- function(id, title = NULL, class = NULL) {
  ns <- NS(id)

  # Outer container: consistent structure across modules helps readability/composability.
  tags$section(
    id    = ns("root"),
    class = paste(c("internal-module", paste0("internal-module--{{MODULE}}"), class), collapse = " "),

    tagList(
      # .......................................................................
      # Header (optional title + header actions)                           ----
      # .......................................................................
      if (!is.null(title) && nzchar(title)) {
        div(
          class = "internal-module__header",
          div(class = "internal-module__title", title),
          div(
            class = "internal-module__header-actions"
            # Placeholder.
            # . Header actions are UI only.
            # . Wiring belongs in server (observeEvent -> derive -> apply).
          )
        )
      },

      # .......................................................................
      # Controls. Inputs only (always ns()).                               ----
      # .......................................................................
      div(
        class = "internal-module__controls"

        # Placeholder examples (keep commented).
        # shiny::textInput(ns("search"), "Search term")
        # shiny::selectInput(ns("type"), "Type", choices = c("A", "B"))
        # shiny::actionButton(ns("apply"), "Apply")
      ),

      # .......................................................................
      # Content. Output containers only (always ns()).                     ----
      # .......................................................................
      div(
        class = "internal-module__content"

        # Placeholder examples (keep commented).
        # shiny::uiOutput(ns("results_ui"))
        # shiny::plotOutput(ns("plot"))
        # shiny::tableOutput(ns("table"))
      ),

      # .......................................................................
      # Footer. Status.help (optional).                                    ----
      # .......................................................................
      div(
        class = "internal-module__footer"

        # Placeholder.
        # shiny::textOutput(ns("status"))
      )
    )
  )
}
