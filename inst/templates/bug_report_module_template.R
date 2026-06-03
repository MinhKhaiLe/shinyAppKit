# ..................................................
# Libraries and Functions: Box Imports
# ..................................................
box::use(
  bslib     [card, card_body, card_header],
  desc      [description],
  shiny     [actionButton, column, dateInput, div, fluidRow, h5, HTML, icon, modalDialog,
             moduleServer, NS, observeEvent, reactive, reactiveVal, selectInput, showModal,
             tagList, tags, textAreaInput, textInput, updateTextAreaInput],
  shinyjqui [jqui_draggable],
  shinyjs   [runjs, useShinyjs],
  utils     [URLencode]
)

# ..................................................
# BUG REPORT UI
# ..................................................
#' Bug Report Module UI
#'
#' Generates a UI element for reporting bugs, including a button to open a
#' modal dialog with bug-report fields.
#'
#' @param id A unique identifier for the module namespace.
#' @param img_src Path to the image displayed on the button.
#' @param title Tooltip text for the button (default: "Report a Bug").
#' @param href Optional link for the button's click action (default: "#").
#' @param img_width Width of the image (default: "35px").
#' @param img_height Height of the image (default: "35px").
#' @param style Additional inline CSS styles for the button.
#'
#' @return A UI element (tagList) containing the bug report button.
#' @name mod_bug_ui
#' @export
mod_bug_ui <- function(
  id,
  img_src,
  title     = "Report a Bug",
  href      = '#',
  img_width  = "35px",
  img_height = "35px",
  style     = NULL
) {
  ns <- NS(id)
  tagList(
    useShinyjs(),
    create_custom_button(
      id         = ns("bug_report_btn"),
      title      = title,
      href       = href,
      img_src    = img_src,
      img_width  = img_width,
      img_height = img_height,
      style      = style
    )
  )
}

# ..................................................
# BUG REPORT SERVER
# ..................................................
#' Bug Report Module Server
#'
#' Implements server-side logic for the bug report module. Handles button clicks to
#' open a modal dialog and collects user inputs for the bug report, generating
#' a mailto link that opens in the user's default email client.
#'
#' @param id A unique identifier for the module namespace.
#' @param sidebar_data A reactive expression providing optional data appended to the bug description.
#' @return A reactive value indicating the state of the bug report toggle (internal use).
#' @name mod_bug_server
#' @export
mod_bug_server <- function(id, sidebar_data = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    toggleVal <- reactiveVal(NULL)

    # Open the bug report modal when button is clicked
    observeEvent(input$bug_report_btn, {
      toggleVal(input$bug_report_btn)
      showModal(create_bug_report_modal(ns))
    })

    # Add sidebar data to the description when "Add Sidebar Data" is clicked
    observeEvent(input$add_sidebar_data, {
      if (!is.null(sidebar_data())) {
        updateTextAreaInput(
          session,
          "bug_description",
          value = paste0(input$bug_description, "\n", sidebar_data())
        )
      }
    })

    # Generate mailto link and open the user's email client
    observeEvent(input$create_issue, {
      mailtoLink <- create_mailto_link(
        application  = input$application,
        version      = input$version,
        issueType    = input$issue_type,
        priority     = input$priority,
        dueDate      = input$due_date,
        reporter     = input$reporter,
        description  = input$bug_description
      )
      runjs(sprintf("window.location.href='%s';", mailtoLink))

      showModal(modalDialog(
        title = "Success",
        "Your bug report has been created inside your Outlook.",
        easyClose = TRUE,
        footer = NULL
      ))
    })

    return(toggleVal)
  })
}

# ..................................................
# CSS STYLES FOR BUTTON
# ..................................................
#' Create CSS Styles for the Bug Report Module
#'
#' Returns a string containing CSS styles used for the custom button and modal dialogs.
#'
#' @return A character string of CSS definitions.
#' @noRd
create_css_styles <- function() {
  "
   .button-custom {
      border-radius: 25%;
      width: 40px;
      height: 40px;
      margin-left:-10px !important;
      padding: 0;
      margin: 2px;
      background-color: transparent;
      border: 1px solid #cbcacd;
      cursor: pointer;
      position: relative;
      transition: border-color 0.5s ease-in-out, box-shadow 0.2s ease-in-out;
      box-shadow: 0 2px 4px rgba(0, 0, 0, 0.15);
    }

    .button-custom:hover {
      border: .1px solid #A9003D;
      box-shadow: 0 0 0 0.25rem rgba(169, 0, 61, 0.25);
    }

    .button-custom::after {
      position: absolute;
      content: attr(data-hovertitle);
      font-size: 14px;
      white-space: nowrap;
      padding: 5px;
      background: rgba(255,255,255,0.95);
      border: 1px solid #cbcacd;
      border-radius: 4px;
      color: #000;
      box-shadow: 0 2px 40px rgba(0,0,0,0.2);
      opacity: 0;
      pointer-events: none;
      transition: opacity .2s ease-in-out;
      z-index: 100;
    }
    /* Tooltip einblenden */
    .button-custom:hover::after {
      opacity: 1;
    }

    .modal.fade .modal-dialog {
      transition: opacity 0.5s ease-out;
      transform: scale(1.05);
    }

    .modal.fade.show .modal-dialog {
      transform: scale(1);
    }
    .modal-body, .modal-footer {
      background-color: #f0f0f0 !important;
      box-shadow: 0 2px 40px rgba(0, 0, 0, 0.2);
    }
    .modal-backdrop {
      display: none !important;
    }

    .modal {
      pointer-events: auto !important;
      z-index: 1050;
      backdrop-filter: none !important;
    }
  "
}

# ..................................................
# CREATE CUSTOM BUTTON
# ..................................................
#' Create a Custom Button for the Bug Report UI
#'
#' Generates a styled button with an image and tooltip, often used
#' to open the bug report dialog or link to another resource.
#'
#' @param id A unique ID for Shiny to track user events.
#' @param title Tooltip text on hover.
#' @param href An optional link for the button's click action.
#' @param img_src Path to the image displayed on the button.
#' @param img_width Width of the image (default: "35px").
#' @param img_height Height of the image (default: "35px").
#' @param style Additional inline CSS styles (optional).
#' @param btn_style  Inline CSS *for the button* (e.g. 'margin:0 .5rem;')
#' @param position  One of 'bottom','top','left','right'
#'
#' @return A UI element (tagList) containing the styled button.
#' @examples
#' \dontrun{
#' create_custom_button(
#'   id = "openBugDialog",
#'   title = "Report a Bug",
#'   img_src = "icon/bug.png"
#' )
#' }
#' @name create_custom_button
#' @export
create_custom_button <- function(
  id,
  title,
  href = NULL,
  img_src,
  img_width  = "35px",
  img_height = "35px",
  style     = NULL,
  btn_style =NULL,
  position   = c("left","top","right","bottom")

) {

  position <- match.arg(position)
  # erzeugt den position-spezifischen CSS-Block
  pos_css <- switch(position,
                    bottom = "top:100%; left:50%; transform:translateX(-50%);",
                    top    = "bottom:100%; left:50%; transform:translateX(-50%);",
                    left   = "top:50%; right:100%; transform:translateY(-50%);",
                    right  = "top:50%; left:100%; transform:translateY(-50%);"
  )
  dynamic_css <- sprintf(
    ".button-custom[data-pos='%s']::after { %s }",
    position, pos_css
  )

  open_cmd <- if (!is.null(href) && nzchar(href) && href != "#")
    sprintf("window.open('%s','_blank');", href) else ""

  js_onclick <- sprintf(
    "Shiny.setInputValue('%s', Date.now(), {priority:'event'}); %s return false;",
    id, open_cmd
  )

  tagList(
    tags$style(HTML(paste(create_css_styles(), dynamic_css, sep = "\n"))),
    # tags$style(HTML(create_css_styles())),
    tags$button(
      id = id,
      type = "button",
      class = "button-custom",
      `data-hovertitle` = title,
      `data-pos`        = position,
      style             = btn_style,    # ← now you can pass margins, etc.
      onclick  = if (!is.null(href))
        sprintf("window.open('%s','_blank')", href)
      else
        sprintf("Shiny.setInputValue('%s', Math.random())", id),
      tags$a(
        href = href,
        tags$img(
          src    = img_src,
          width  = img_width,
          height = img_height,
          style  = paste0(style, "border-radius: 25%;")
        )
      )
    )
  )
}

# ..................................................
# CREATE MODAL DIALOG FOR BUG REPORT
# ..................................................
#' Create the Bug Report Modal Dialog
#'
#' Constructs a draggable modal dialog with fields for application, version,
#' issue type, priority, due date, reporter, and bug description. An optional
#' button can add sidebar data to the bug description.
#'
#' @param ns A namespace function for referencing inputs/outputs inside the modal.
#'
#' @return A modalDialog UI element.
#' @noRd
create_bug_report_modal <- function(ns) {
  desc.obj <- description$new(file = file.path(getwd(), "DESCRIPTION"))
  existing.desc <- list(
    repo_name     = if (!is.null(desc.obj)) desc.obj$get("Package") else "Unknown",
    title         = if (!is.null(desc.obj)) desc.obj$get("Title")   else "Unknown App",
    version       = if (!is.null(desc.obj)) desc.obj$get("Version") else "0.0.0",
    authors       = desc.obj$get("Authors@R"),
    description   = desc.obj$get("Description"),
    license       = desc.obj$get("License"),
    db            = if (!is.null(desc.obj)) (desc.obj$get("DB") %||% "ta01copy") else "ta01copy",
    isProdRelease = if (!is.null(desc.obj)) as.logical(desc.obj$get("isProdRelease") %||% FALSE) else FALSE,
    imports       = if (!is.null(desc.obj)) (desc.obj$get("Imports") %||% "") else ""
  )

  jqui_draggable(
    modalDialog(
      easyClose = FALSE,
      footer = div(
        class = "d-flex justify-content-end",
        actionButton(ns("create_issue"), "Create Issue", icon = icon("paper-plane"), class = "btn btn-primary me-2"),
        tags$button(
          type = "button",
          class = "btn btn-secondary",
          "data-bs-dismiss" = "modal",
          "Cancel"
        )
      ),
      card(
        class = "card shadow-lg",
        style = "resize:both;",
        card_header(
          class = "card-header bg-primary text-white",
          h5("Create Bug Report")
        ),
        card_body(
          fluidRow(
            column(
              6,
              selectInput(
                ns("application"), "Application",
                choices = c(unname(existing.desc$title), "Another application")
              ),
              textInput(ns("version"), "Version", value = paste0("v", existing.desc$version)),
              selectInput(ns("issue_type"), "Issue Type", choices = c("Bug", "Improvement", "Task"))
            ),
            column(
              6,
              selectInput(ns("priority"), "Priority", choices = c("Critical", "Major", "Minor", "Trivial")),
              dateInput(ns("due_date"), "Due Date", format = "dd/MM/yyyy"),
              textInput(ns("reporter"), "Reporter", value = Sys.info()[["user"]])
            )
          ),
          textAreaInput(
            ns("bug_description"),
            "Bug Description",
            placeholder = "Detailed description of the bug",
            rows = 5,
            width = '100%'
          ),
          actionButton(ns("add_sidebar_data"), "Add Sidebar Data", icon = icon("plus"))
        )
      )
    )
  )
}

# ..................................................
# CREATE MAILTO LINK
# ..................................................
#' Create Mailto Link for Bug Report
#'
#' Generates a mailto hyperlink with the specified subject and body,
#' encoding them for valid email formatting.
#'
#' @param application The name of the application.
#' @param version The version string.
#' @param issueType The type of issue (Bug, Task, etc.).
#' @param priority The priority level (Critical, Major, etc.).
#' @param dueDate The expected due date for addressing the bug.
#' @param reporter The name of the bug reporter.
#' @param description The bug description.
#'
#' @return A string containing the fully encoded mailto link.
#' @noRd
create_mailto_link <- function(application, version, issueType, priority, dueDate, reporter, description) {
  emailSubject <- paste("[Bug-Report]", application, "-", issueType)
  subjectEncoded <- URLencode(emailSubject)
  bodyText <- paste0(
    "Application: ", application, "\n",
    "Version: ", version, "\n",
    "Issue Type: ", issueType, "\n",
    "Priority: ", priority, "\n",
    "Due Date: ", dueDate, "\n",
    "Reporter: ", reporter, "\n\n",
    "Description:\n", description
  )
  bodyEncoded <- URLencode(bodyText)
  paste0("mailto:aidi-team@internal.com?subject=", subjectEncoded, "&body=", bodyEncoded)
}

# ..................................................
# DYNAMIC SIDEBAR DATA HELPER
# ..................................................
#' Gather and Format Sidebar Inputs
#'
#' Dynamically collects input IDs from a sidebar, excludes or includes certain IDs,
#' merges selectized inputs, and returns a multiline string of final data.
#'
#' @param input The Shiny input list.
#' @param sidebar_id The ID of the sidebar container.
#' @param allowed_ids A character vector of short names allowed.
#' @param excluded_ids A character vector of short names excluded.
#'
#' @return A reactive expression returning multiline text of final data.
#' @name get_sidebar_data
#' @export
get_sidebar_data <- function(input, sidebar_id,
                             allowed_ids = NULL,
                             excluded_ids = NULL) {

  js <- sprintf(
    'setInterval(function() {
       var inputs = $("#%s input, #%s select").map(function() {
         return $(this).attr("id");
       }).get();
       Shiny.setInputValue("sidebar_input_ids", inputs, {priority: "event"});
     }, 500);',
    sidebar_id, sidebar_id
  )
  runjs(js)

  # Build a multiline string from the collected IDs
  sidebar_data <- reactive({

    if (is.null(input$sidebar_input_ids)) {
      return(NULL)
    }

    all_ids <- input$sidebar_input_ids
    all_ids <- all_ids[!grepl("-selectized$", all_ids)]
    if (!length(all_ids)) {
      return("No non-selectized IDs found in the sidebar.")
    }

    # Map each full ID to a short ID
    all_core_ids <- sapply(all_ids, function(full_id) {
      # remove up to the first hyphen
      sub("^[^-]*-", "", full_id)
    })

    keep_idx <- rep(TRUE, length(all_core_ids))
    if (!is.null(allowed_ids)) {
      keep_idx <- keep_idx & (all_core_ids %in% allowed_ids)
    }
    if (!is.null(excluded_ids)) {
      keep_idx <- keep_idx & !(all_core_ids %in% excluded_ids)
    }

    final_core_ids <- all_core_ids[keep_idx]
    if (!length(final_core_ids)) {
      return("No sidebar inputs match the allowed/excluded criteria.")
    }

    final_values <- lapply(
      names(final_core_ids),
      function(orig_id) {
        short_id <- final_core_ids[[orig_id]]
        val      <- input[[orig_id]]
        if (is.character(val) && length(val) > 1) {
          val <- paste(val, collapse = ", ")
        }
        paste0(short_id, ": ", val)
      }
    )

    paste(unlist(final_values), collapse = "\n")
  })

  return(sidebar_data)
}

# .........................
# Utility Operator
# .........................
#' @name %||%
#' @noRd
`%||%` <- function(a, b) {
  if (!is.null(a) && !is.na(a) && nzchar(a)) a else b
}

# .........................
# If In Interactive Mode: Example Standalone App
# .........................
if (interactive()) {
  box::use(
    bslib [nav_item, page_navbar, sidebar],
    shiny [shinyApp, textInput]
  )

  # Example icon folder: addResourcePath("icon","www/icon")

  ui <- page_navbar(
    title = 'Dynamic Link',
    sidebar = sidebar(
      id = "sidebar",
      textInput("example","Example Input")
    ),
    nav_item(
      '',
      mod_bug_ui(
        id     = "bug_report",
        title  = "AI&DI",
        href   = '#',
        img_src = 'icon/icon_bug_report.png'
      )
    ),
    nav_item(
      '',
      create_custom_button(
        id = 'logo',
        title    = "AI&DI",
        href     = 'https://confluence.example.invalid',
        img_src   = 'icon/aidi_logo_red.png'
      )
    )
  )

  server <- function(input, output, session) {
    mod_bug_server("bug_report", sidebar_data = get_sidebar_data(input, "sidebar"))
  }

  shinyApp(ui, server)
}
