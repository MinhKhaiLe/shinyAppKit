box::use(
  graphics            [hist]
  ,shiny               [column, fluidRow, moduleServer, NS, plotOutput, renderPlot, renderTable, tableOutput]
  ,utils               [data, head]
)


# R/modules/dashboard_mod.R
#' Dashboard-Modul UI
#'
#' @param id Modul-ID
#' @export
mod_dashboard_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(6, plotOutput(ns("plot"))),
    column(6, tableOutput(ns("table")))
  )
}

#' Dashboard-Modul Server
#'
#' @param id Modul-ID
#' @param data Reactive-Datenquelle
#' @export
mod_dashboard_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    output$plot <- renderPlot({
      hist(data(), main = "Histogramm", col = "steelblue")
    })
    output$table <- renderTable({
      head(data())
    })
  })
}

if(interactive()){
box::use(
  shiny               [fluidPage, mainPanel, reactive, selectInput, shinyApp, sidebarLayout, sidebarPanel]
)

ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      selectInput("data", "Datenquelle", choices = c("iris", "mtcars"), selected = "iris")
    ),
    mainPanel(
      mod_dashboard_ui("dash1")
    )
  )
)

server <- function(input, output, session) {
  data_reactive <- reactive({
    switch(input$data,
           iris = iris,
           mtcars = mtcars)
  })
  mod_dashboard_server("dash1", data_reactive)
}

shinyApp(ui, server)
}
