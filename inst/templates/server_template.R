# ............................................................................
# Server Logic for Shiny Application
# ............................................................................
# This file defines the server-side logic of the Shiny application.
# It handles reactive expressions, rendering outputs, and initializing modules.
#
# Structure:
# - Imports using `box::use` for modular code organization.
# - Defines the server logic, including authentication, bug reporting,
#   and reactive outputs.
#
# To customize:
# - Modify the server-side logic for additional functionality.
# - Update or add reactive expressions for new input/output elements.
# - Adjust logging and access control mechanisms as needed.
#
# ............................................................................

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Module Imports using `box::use`
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Here, we import all the necessary modules and libraries for the server logic.
# Modify these imports if you add new modules or change the structure.
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

box::use(
  # Shiny components used in the server logic
  shiny          [parseQueryString, a, observe, renderText, renderPlot, tags, insertUI],
  # Logger for debugging purposes
  logger         [log_debug],
  # desc to read out the DESCRIPTION file
  desc           [desc_has_fields, desc_get_field]
)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Import Custom Modules
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# These imports are specific to the app's server logic. Customize them if
# you add new server-side modules or functionality.
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

box::use(
  # Bug report module for reporting issues in the app
  bug = R/modules/bugReportModule
)

# ............................................................................
# Server Function Definition
# ............................................................................
# The `server` function defines the reactive logic of the app. It handles inputs
# and outputs, initializes modules, and performs authentication.
#
# Parameters:
# - `input`: Contains the reactive input data from the UI.
# - `output`: Contains the reactive outputs rendered in the UI.
# - `session`: Represents the current session, including user and client-specific data.
# ............................................................................

server <- function(input, output, session) {

  # Version and Access Control++++++
  #
  # This section handles version management (test or production) and access control.
  # It determines the host and user information and manages access based on the
  # application environment (e.g., test or production).

  # Get host and user information (Session User Data) ++++
  sud <- session$userData  # Store session-specific user data
  host <- Sys.info()["nodename"][[1]]  # Retrieve the host name of the server
  sud$user <- Sys.info()["user"][[1]]  # Retrieve the current system user

  # Usage of shiny4internal ++++++
  #
  # If the application uses shiny4internal (as defined in the DESCRIPTION file),
  # access roles are determined based on the release status (test or production).
  # This ensures that access is controlled and only authorized users can interact
  # with the app in production mode.

  if (isTRUE(desc_has_fields('useShiny4internal')) &&
      desc_get_field('useShiny4internal') == 'TRUE' &&
      requireNamespace('shiny4internal', quietly = TRUE)) {

    # Setting access rights depending on the release status of the DESCRIPTION file
    if (isTRUE(desc_get_field('isProdRelease'))) {
      requiredRoles = c("access")  # Access for production
    } else {
      requiredRoles = c("access_test")  # Access for test environments
    }

    # Initialize shiny4internal for authentication and access control
    if (!grepl("^bigd", host)) {
      # Ensure initShiny4internal is outside reactive blocks to avoid timeout issues
      logindata <- shiny4internal::initShiny4internal(input, requiredRoles = requiredRoles, session = session)

      # Store the authenticated user in session data
      observe(sud$user <- logindata$user)
    }
  }

  # Get URL Query Parameters ++++++
  #
  # This section captures the URL query parameters from the browser's URL.
  # These parameters can be used to customize the app's behavior based on
  # the user's query input (e.g., pre-filling forms or controlling app state).
  observe({
    url_query <- parseQueryString(session$clientData$url_search)
    sud$url_query <- url_query  # Store the parsed query in session user data
  })

  # Bug Report Module Initialization ++++++
  #
  # This initializes the bug report module, allowing users to submit bug reports.
  # The module takes input data and description of the app (e.g., version, author).
  bug$mod_bug_server("bug_api_button", sidebar_data = bug$get_sidebar_data(input, "sidebar"))





  # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # START WITH YOUR CODE HERE
  #
  # Example: Render a Plot
  # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # This section provides an example of rendering a plot based on user input.
  # Customize this to add your own plots, tables, or other outputs.

  output$distPlot <- renderPlot({
    # Example: Generate bins based on input$obs from the UI
    x <- faithful[, 2]  # Old Faithful Geyser data
    # Draw the histogram with the specified number of bins
    hist(x, breaks = input$obs, col = 'darkgray', border = 'white')
  })

  # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++




}

# ............................................................................
# Additional Customization Notes
# ............................................................................
# 1. Extend the server logic as needed by adding more reactive expressions,
#    observers, and outputs.
# 2. Modify the `observe` block to add more fine-grained access control.
# 3. The `renderPlot` example is a placeholder. Replace it with actual
#    reactive outputs based on your app's requirements.
# ............................................................................
