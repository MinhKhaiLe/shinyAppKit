# Import only the specific UI components needed for sidebar layout and inputs
box::use(
  bslib [sidebar],
  shiny [actionButton, sliderInput, selectizeInput, dateRangeInput]
)

#' Sidebar UI Component
#'
#' Creates a sidebar UI with various input controls for user interaction. The sidebar
#' includes an action button, a slider for numeric input, a selectize dropdown, and
#' a date range selector. This sidebar can be toggled open or closed, with a customizable background color.
#'
#' ## Components:
#' - **Action Button**: A clickable button for triggering actions (`action_button`).
#' - **Slider Input**: Allows users to select a number of observations (`obs`).
#' - **Selectize Dropdown**: Provides searchable dropdown options for selection (`sel_test`).
#' - **Date Range Selector**: Lets users pick a range of dates (`date_test`).
#'
#' @return A `sidebar` UI element containing interactive controls.
#' @export
sidebar <- sidebar(
  id = "sidebar",  # Sidebar identifier for reactivity
  'Sidebar',  # Sidebar title or label displayed to the user
  open = FALSE,  # Default open state set to FALSE (closed)
  bg = '#FFFFFF',  # Background color set to white

  # Action Button: Triggers actions when clicked
  actionButton("action_button", "Click Me", class = "btn-primary"),

  # Slider Input: Allows user to select a numeric value
  sliderInput("obs", "Number of Observations:", min = 0, max = 50, value = 25),

  # Selectize Dropdown: Provides a searchable dropdown menu
  selectizeInput("sel_test", 'Look for something', choices =  c("A", "B", "C")),

  # Date Range Input: Lets the user pick a date range
  dateRangeInput('date_test', 'Select range')
)
