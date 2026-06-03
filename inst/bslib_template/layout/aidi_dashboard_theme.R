box::use(
  bslib [bs_add_rules, bs_theme]
)
#' Set custom styles for the navbar in the theme
#'
#' This function modifies the colors and styles of the active and hovered links
#' in the navbar for a given Bootstrap theme.
#'
#' @param theme A Bootstrap theme object created by `bs_theme`.
#'
#' @return The updated Bootstrap theme with custom navbar styles.
#' @noRd
set_navbar_styles <- function(theme) {

  # CSS rules for changing the color and font-weight of active navbar links
  col <- ".navbar-nav .nav-link.active,
          .navbar-nav .nav-tabs>li>a.active,
          .navbar-nav .nav-pills>li>a.active,
          .navbar-nav :where(ul.nav.navbar-nav > li)>a.active,
          .navbar-nav .nav-link.show,
          .navbar-nav .nav-link.in,
          .navbar-nav .nav-tabs>li>a.show,
          .navbar-nav .nav-tabs>li>a.in,
          .navbar-nav .nav-pills>li>a.show,
          .navbar-nav .nav-pills>li>a.in,
          .navbar-nav :where(ul.nav.navbar-nav > li)>a.show,
          .navbar-nav :where(ul.nav.navbar-nav > li)>a.in {
            color: #A9003D;
            font-weight: bold;
          }"

  # CSS rules for changing the color of hovered and focused navbar links
  col_hover <- ".nav-link:hover,
                .nav-tabs>li>a:hover,
                .nav-pills>li>a:hover,
                :where(ul.nav.navbar-nav > li)>a:hover,
                .nav-link:focus,
                .nav-tabs>li>a:focus,
                .nav-pills>li>a:focus,
                :where(ul.nav.navbar-nav > li)>a:focus {
                  color: #A9003D;
                }"

  # Apply the navbar styles to the theme
  theme <-bs_add_rules(theme, col)
  theme <-bs_add_rules(theme, col_hover)

  return(theme)
}

#' Set custom styles for primary buttons in the theme
#'
#' This function modifies the styles of the primary buttons, including
#' their border, background color, and hover behavior.
#'
#' @param theme A Bootstrap theme object created by `bs_theme`.
#'
#' @return The updated Bootstrap theme with custom button styles.
#' @noRd
set_button_styles <- function(theme) {
  # CSS rules for customizing the primary button styles
  theme <-bs_add_rules(theme, "
    .btn-primary {
      border-radius: 20px;
      border: 1px solid #A9003D;
      background-color: #FFFFFF;
      color: #A9003D;
    }

    .btn-primary:hover {
      border-radius: 20px;
      border: 1px solid #A9003D;
      background-color: #A9003D;
      color: #FFFFFF;
    }
  ")

  return(theme)
}

#' Set custom styles for tables in the theme
#'
#' This function modifies the background colors for table rows
#' when they are striped, hovered, or active.
#'
#' @param theme A Bootstrap theme object created by `bs_theme`.
#'
#' @return The updated Bootstrap theme with custom table styles.
#' @noRd
set_table_styles <- function(theme) {
  # CSS rules for customizing table styles (striped, active, hover background)
  theme <-bs_add_rules(theme, "
    .table {
      --bs-table-striped-bg: #EFEFEF;
      --bs-table-active-bg: #C6D5E2;
      --bs-table-hover-bg: #DDE6EE;
    }
  ")

  return(theme)
}

# Define the base theme for the app
# We set up the primary colors and background of the app
basic_theme <- bs_theme(
  version = 5,           # Bootstrap version 5
  fg = '#5F5F5F',        # Foreground color
  bg = '#FFFFFF',        # Background color
  primary = '#A9003D'    # Primary color (used for accents)
)

# Apply modular styles to the base theme
basic_theme <- set_navbar_styles(basic_theme)  # Navbar styles (active/hover colors)
basic_theme <- set_button_styles(basic_theme)  # Button styles (rounded, colors)
basic_theme <- set_table_styles(basic_theme)   # Table styles (striped, hover, active)

# Export the final theme for use in the app
#' @noRd
#' @export
#' @name aidi_dashboard_theme
aidi_dashboard_theme <- basic_theme
