# R/modules/{{MODULE}}_mod/dev_{{MODULE}}_app.R
# _____________________________________________________________________________
# DEV HARNESS. {{MODULE}} module
#
# Goals.
# . Run the module in isolation (fast feedback loop).
# . Provide scenario switching to reproduce edge cases deterministically.
# . Offer optional debug views without coupling to internals.
#
# Rules.
# . No DB calls. No system time. No randomness.
# . Must work outside RStudio (no hard dependency on rstudioapi).
# . Dev harness is not part of the public API.
# _____________________________________________________________________________

#' @noRd

# Always reload fresh during development.
box::purge_cache()

# .............................................................................
# box.path. Robust module resolution in RStudio and plain R.
# .............................................................................
# Policy.
# . Prefer explicit box.path.
# . Fall back to the current working directory.
# . Do not require rstudioapi.
if (is.null(getOption("box.path"))) {
  get_project_root <- function() {
    path <- getwd()
    while (path != dirname(path)) {
      if (any(grepl("\\.Rproj$", list.files(path)))) {
        return(normalizePath(path, winslash = "/", mustWork = FALSE))
      }
      path <- dirname(path)
    }
    stop("No .Rproj file found.")
  }
  options(box.path = get_project_root())
}

box::use(
  bslib [bs_theme, page_navbar, nav_panel, sidebar, layout_sidebar],
  shiny [reactive, shinyApp, selectInput, checkboxInput, tagList,
         renderPrint, verbatimTextOutput, req, hr],
  glue  [glue]
)

box::use(
  R/modules/{{MODULE}}_mod/mod_{{MODULE}}_ui     [mod_{{MODULE}}_ui],
  R/modules/{{MODULE}}_mod/mod_{{MODULE}}_server [mod_{{MODULE}}_server]
)

# .............................................................................
# Scenarios. Mock data (deterministic).
# .............................................................................
# Notes.
# . Keep scenarios minimal but meaningful.
# . Add scenarios that reproduce known bugs.
mock_{{MODULE}}_data <- function(scenario = "default") {
  switch(
    scenario,
    default = mtcars,
    empty   = mtcars[0, , drop = FALSE],

    # TODO(module author).
    # edge_case_1 = ...
    # edge_case_2 = ...

    mtcars
  )
}

# .............................................................................
# Theme.
# .............................................................................
.dev_app_theme <- function() {
  theme_name <- Sys.getenv("DEV_APP_THEME", "cosmo")
  bs_theme(bootswatch = theme_name)
}

# .............................................................................
# UI.
# .............................................................................
ui <- page_navbar(
  title = glue("DEV-APP: {{MODULE}} Module"),
  theme = .dev_app_theme(),

  nav_panel(
    title = "Module Demo",

    layout_sidebar(
      sidebar = sidebar(
        selectInput(
          inputId = "scenario",
          label   = "Scenario",
          choices = c("default", "empty")
        ),
        checkboxInput("show_debug", "Show debug panel", value = TRUE),

        hr(),

        verbatimTextOutput("debug_api")
      ),

      tagList(
        mod_{{MODULE}}_ui("dev"),

        hr(),

        # Debug surface is intentionally generic.
        # . Use DT if available, otherwise fall back to print.
        shiny::uiOutput("debug_view")
      )
    )
  )
)

# .............................................................................
# Server.
# .............................................................................
server <- function(input, output, session) {

  data <- reactive({
    mock_{{MODULE}}_data(input$scenario)
  })

  api <- mod_{{MODULE}}_server(
    id   = "dev",
    data = data
    # Add additional module parameters here (with safe defaults).
  )

  # ---- Debug. API overview ..................................................
  output$debug_api <- renderPrint({
    if (!isTRUE(input$show_debug)) return(invisible(NULL))

    if (!is.list(api)) {
      return("Module returned a non-list API.")
    }

    # Print only names to avoid expensive evaluation.
    list(
      api_fields = names(api)
    )
  })

  # ---- Debug. data_scoped() .................................................
  output$debug_view <- shiny::renderUI({
    if (!isTRUE(input$show_debug)) return(tagList())

    # If the module exposes data_scoped(), we show it.
    if (is.list(api) && !is.null(api$data_scoped) && is.function(api$data_scoped)) {

      # Prefer DT if installed.
      if (requireNamespace("DT", quietly = TRUE)) {
        DT <- getNamespace("DT")
        return(DT$DTOutput("debug_table"))
      }

      return(verbatimTextOutput("debug_print"))
    }

    tags$div(
      class = "text-muted",
      "Module returned no data_scoped() reactive."
    )
  })

  if (requireNamespace("DT", quietly = TRUE)) {
    output$debug_table <- DT::renderDT({
      req(isTRUE(input$show_debug))
      api$data_scoped()
    })
  } else {
    output$debug_print <- renderPrint({
      req(isTRUE(input$show_debug))
      api$data_scoped()
    })
  }
}

# .............................................................................
# Launch.
# .............................................................................
shinyApp(ui = ui, server = server)
