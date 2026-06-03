# Import only the specific components needed for UI layout and rendering
box::use(
  bslib [card, card_header, card_body, layout_columns, nav_panel]
  , shiny [plotOutput, tableOutput]
)

#' Page 1 UI Component
#'
#' Defines the UI layout for 'Page 1', including a column-based layout with
#' multiple cards. Each card contains different UI elements, such as plots and tables,
#' to display various data outputs.
#'
#' ## Layout and Components:
#' - **Column Layout**: Organizes content into three columns with specified widths.
#' - **Card 1**: Displays a header and a plot output (`distPlot`).
#' - **Card 2**: Contains a header and a table output (`tabexp`).
#' - **Card 3**: Displays a header and static text in the body.
#'
#' @return A `nav_panel` UI element containing `Page 1` layout.
#' @export
page1 <- nav_panel(
  title = 'Page 1',  # The title displayed on the navigation panel for this page
  # Define a three-column layout with specified column widths for each section
  layout_columns(
    col_widths = c(8, 4, 12),  # Widths for each column in the layout

    # Card 1: Includes a header and a plot output
    card(
      card_header('Header'),  # Header title for the card
      card_body('Body 1', plotOutput('distPlot'))  # Body with plot output (distPlot) for visualizations
    ),

    # Card 2: Includes a header and a table output
    card(
      card_header('Header 2'),  # Header title for the second card
      card_body('Body 2', tableOutput('tabexp'))  # Body with table output (tabexp) for displaying data tables
    ),

    # Card 3: Displays a header and static text in the body
    card(
      card_header('Header 3'),  # Header title for the third card
      card_body('Body 3')  # Static text "Body 3" as a placeholder for additional content
    )
  )
)
