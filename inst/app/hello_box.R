box::use(
  shiny               [actionButton, fluidPage, moduleServer, NS, renderText, shinyApp, tagList, textInput, textOutput]
)

ui_module <- function(id) {
  ns <- NS(id)
  tagList(
    textInput(ns("txt"), "Gib etwas ein:"),
    actionButton(ns("btn"), "Anzeigen"),
    textOutput(ns("out"))
  )
}

server_module <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$out <- renderText({
      paste("Du hast eingegeben:", input$txt)
    })
  })
}

app <- function() {
  shinyApp(
    ui = fluidPage(ui_module("demo")),
    server = function(input, output, session) {
      server_module("demo")
    }
  )
}
if (interactive()) app()
