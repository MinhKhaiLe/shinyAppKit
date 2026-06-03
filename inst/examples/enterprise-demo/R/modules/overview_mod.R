box::use(
  shiny [moduleServer, NS, reactive, renderText, tagList, tags, textOutput]
)

# ................................................................................
# Contract.marker: type=list; object=interface; fields=status
# ................................................................................

overview_ui <- function(id) {
  ns <- NS(id)

  tagList(
    tags$div(
      class = "sak-command-bar",
      tags$strong("ShinyAppKit Enterprise Demo"),
      tags$span(class = "sak-muted", "ready for enterprise Shiny delivery")
    ),
    tags$hr(),
    textOutput(ns("status"))
  )
}

overview_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    status <- reactive("Architecture, quality, deployment, observability, and UX foundations are scaffolded.")

    output$status <- renderText(status())

    list(status = status)
  })
}
