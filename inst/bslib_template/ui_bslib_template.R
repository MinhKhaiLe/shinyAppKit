# ................................................................................
# UI Definition for the Shiny Application
# ................................................................................
# This file defines the user interface (UI) of the Shiny application.
# It uses the `bslib` library for a modern and responsive UI layout.
#
# Structure:
# - Imports using `box::use` for modular code organization.
# - Layout definition using `bslib::page_navbar` to create a navigation bar.
# - Includes placeholders for sidebar, page content, and navigation panels.
#
# To customize:
# - Update the 'App Name' and 'Page 2' titles.
# - Customize the sidebar and page content as needed.
# - Add additional navigation items or panels if required.
#
# ................................................................................

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Module Imports using `box::use`
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Here, we import all the necessary modules and libraries for the UI.
# Modify these imports if you add new modules or change the structure.
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

box::use(
  # Components for the `bslib` layout
  bslib        [page_navbar, nav_panel, nav_item, nav_spacer]
  # Shiny components used in the UI
  , shiny          [div, tagList, tags]
)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Import Custom Modules and Layout Elements
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# These imports are specific to the app's structure. Customize them if
# you add new UI elements or need additional functionality.
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

box::use(
  # Bug report module for reporting issues in the app
  bug          = R / modules / bugReportModule,
  # Custom theme for the application
  aidi_theme   = R / layout / aidi_dashboard_theme[aidi_dashboard_theme],
  # Sidebar layout definition (customize this to fit your app's needs)
  aidi_sidebar = R / layout / sidebar[sidebar],
  # Page 1 content (replace or extend with your own page content)
  nav_page1    = R / layout / page1[page1]
)

# ................................................................................
# UI Layout Definition
# ................................................................................
# This section defines the overall layout of the UI using `bslib::page_navbar`.
# You can adjust the following:
# - The theme used by modifying `aidi_theme$aidi_dashboard_theme`.
# - The navigation bar title and the logos.
# - Sidebar and page content.
# - Additional navigation items or custom elements.
# ................................................................................

ui <- tagList(
  if (requireNamespace("shiny4internal", quietly = TRUE)) shiny4internal::useShiny4internal(),
  page_navbar(
    # Theme for the app: This can be customized in the aidi_dashboard_theme module
    theme = aidi_theme$aidi_dashboard_theme,

    id = 'nav',

    # App Title and Logo in the Navigation Bar
    title = div(
      style = "display: flex; align-items: center; margin-bottom: -2.5rem;",
      tags$img(
        src = 'icon/internal_red.png',
        height = '35px',
        width = 'auto',
        alt = 'internal logo'
      ),

      tags$div(
        style = "margin-left: 25px;margin-right: 20px; display: flex; flex-direction: column; justify-content: center;",
        tags$span(DESCRIPTION$get("Title"), style = "font-size: 18px; font-weight: bold; line-height: 1;"),
        tags$span(paste0("v",DESCRIPTION$get("Version")), style = "font-size: 12px; color: #7a7a7a; font-style: italic; line-height: 1; margin-top: 0px;")
      )
    ),

    # Sidebar Content ++++++
    #
    # The sidebar is defined in the 'aidi_sidebar$sidebar' module.
    # Customize the sidebar by modifying the sidebar module.
    # You can add more components such as input controls, buttons, etc.
    sidebar = aidi_sidebar$sidebar,

    # Main Page Content (Page 1) ++++++
    #
    # This section defines the main content of the first page.
    # Update the content by modifying the 'nav_page1$page1' module or
    # replace it with new page layouts.
    nav_page1$page1,

    # Additional Navigation Panels ++++++
    #
    # Here you can add more navigation tabs for different sections of your app.
    # Example: 'Page 2' is a placeholder for additional content.
    nav_panel('Page 2'),

    # Navbar Custom Items ++++++
    #
    # Custom navigation items can be added to the navbar (usually on the right side).
    # Here, we add a bug report button, an information icon, and a link to Confluence.
    nav_spacer(),

    # Bug Report (This opens the bug report module)
    nav_item(
      bug$mod_bug_ui(
        'bug_api_button',
        href = NULL,
        img_src = 'icon/icon_bug_report.png')
    ),

    # Info icon (Replace the link and icon as needed)
    nav_item(
      bug$create_custom_button(
        id = "info",
        title = "User Manual",
        img_src = "icon/icon_user_manual.png",
        href = 'https://confluence.example.invalid/pages/viewpage.action?pageId=75150006'
      )
    ),
    # Link to external resources (Confluence page or documentation)
    nav_item(
      bug$create_custom_button(
        id = "aidi",
        title = "AI&DI",
        img_src = "icon/aidi_logo_red.png",
        href = 'https://confluence.example.invalid/x/1fFKAw'
      )
    )
  )
)
