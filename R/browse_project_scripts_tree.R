# ..................................................................................
# Browse Project Scripts in a Shiny Gadget
# ..................................................................................
#' Browse Project Scripts
#'
#' Displays all `.R` files in the current project directory in a tree view with collapsible
#' directories (expanded by default). Uses icons and lines for visual clarity, and places
#' Expand/Collapse All buttons in the top title bar (next to Cancel/Done). Clicking on a
#' file opens it in an RStudio editor tab. This function is intended for interactive use
#' from within RStudio.
#'
#' @return Invisibly returns \code{NULL}. The function is called for its side effects of
#'   launching a Shiny gadget and opening files in the RStudio editor.
#' @export
#' @examples
#' \dontrun{
#'   # Ensure your working directory is set appropriately, then:
#'   browse_project_scripts_tree()
#' }
browse_project_scripts_tree <- function() {
  # Import dependencies
  box::use(
    rstudioapi [navigateToFile],
    miniUI     [
      miniPage, gadgetTitleBar, miniContentPanel,
      miniTitleBarButton
    ],
    shiny      [
      runGadget, uiOutput, renderUI,
      observeEvent, stopApp, tags
    ]
  )

  # ..................................................................................
  # 1) Collect All .R Files in the Current Project Directory
  # ..................................................................................
  r_files <- list.files(
    path       = ".",
    pattern    = "\\.R$",
    recursive  = TRUE,
    full.names = TRUE
  )

  if (length(r_files) == 0) {
    message("No .R files found in the current project directory.")
    return(invisible(NULL))
  }

  # ..................................................................................
  # 2) Helper Function: Insert a File Path into a Tree-Like (Nested List) Structure
  # ..................................................................................
  addPathToTree <- function(tree_list, path_parts, full_path) {
    if (length(path_parts) == 1) {
      # Base case: the last element is a file
      tree_list[[path_parts]] <- full_path
    } else {
      # Still more directory levels to go
      dir_name <- path_parts[1]
      if (is.null(tree_list[[dir_name]])) {
        tree_list[[dir_name]] <- list()
      }
      tree_list[[dir_name]] <- addPathToTree(tree_list[[dir_name]], path_parts[-1], full_path)
    }
    tree_list
  }

  # ..................................................................................
  # 3) Build a Nested Tree Structure from the Paths
  # ..................................................................................
  tree_structure <- list()
  for (filepath in r_files) {
    path_split <- strsplit(filepath, .Platform$file.sep)[[1]]
    # Remove leading "." if present
    if (path_split[1] == ".") {
      path_split <- path_split[-1]
    }
    # Convert to normalized path for cross-platform usage
    normalized_fp <- normalizePath(filepath, winslash = "/")
    tree_structure <- addPathToTree(tree_structure, path_split, normalized_fp)
  }

  # ..................................................................................
  # 4) Recursive Helper: Render the Tree (files first, then directories)
  # ..................................................................................
  renderTreeFilesFirst <- function(subtree) {
    item_names <- names(subtree)
    is_directory <- vapply(subtree, is.list, logical(1))

    # We want to list file names first, then directory names
    file_names <- item_names[!is_directory]
    dir_names  <- item_names[ is_directory]
    order_items <- c(file_names, dir_names)

    lapply(order_items, function(obj_name) {
      value <- subtree[[obj_name]]
      if (is.list(value)) {
        # A directory
        tags$details(
          open = TRUE,  # expanded by default
          tags$summary(
            tags$span(class = "folder-icon folder-name", obj_name)
          ),
          tags$ul(renderTreeFilesFirst(value))
        )
      } else {
        # A file
        tags$li(
          tags$a(
            href    = "#",
            class   = "file-icon file-name",
            obj_name,
            onclick = sprintf(
              "Shiny.setInputValue('open_file', '%s', {priority: 'event'})",
              value
            )
          )
        )
      }
    })
  }

  # ..................................................................................
  # 5) Define Shiny Gadget UI
  # ..................................................................................
  gadget_ui <- miniPage(
    # Title bar with multiple buttons: Cancel, Expand, Collapse on the left, Done on the right
    gadgetTitleBar(
      title = "Browse Project Scripts (Files First)",
      left  = tags$div(
        miniTitleBarButton("cancel",       "Cancel",        primary = FALSE),
        miniTitleBarButton("expand_all",   "Expand All",    primary = FALSE),
        miniTitleBarButton("collapse_all", "Collapse All",  primary = FALSE)
      ),
      right = miniTitleBarButton("done", "Done", primary = TRUE)
    ),
    miniContentPanel(
      tags$div(
        class = "tree-container",
        uiOutput("file_tree")
      )
    ),
    # Additional resources: Font Awesome, JS for expand/collapse, custom CSS
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://maxcdn.bootstrapcdn.com/font-awesome/4.7.0/css/font-awesome.min.css"
      ),
      tags$script("
        Shiny.addCustomMessageHandler('expandAll', function(message) {
          document.querySelectorAll('.tree-container details').forEach(function(d) {
            d.setAttribute('open','true');
          });
        });
        Shiny.addCustomMessageHandler('collapseAll', function(message) {
          document.querySelectorAll('.tree-container details').forEach(function(d) {
            d.removeAttribute('open');
          });
        });
      "),
      tags$style(HTML("
        .tree-container {
          font-family: 'Open Sans', sans-serif;
          font-size: 14px;
          line-height: 1.4;
          margin: 10px 0;
        }
        summary::-webkit-details-marker {
          display: none;
        }
        .tree-container ul {
          list-style-type: none;
          margin: 0 0 0 1em;
          padding: 0 0 0 1em;
          border-left: 1px dotted #ccc;
        }
        .tree-container li {
          margin: 4px 0;
          position: relative;
        }
        .tree-container li::before {
          content: '';
          position: absolute;
          left: -1px;
          top: 0.8em;
          width: 1em;
          border-top: 1px dotted #ccc;
        }
        .folder-icon::before {
          font-family: 'FontAwesome';
          content: '\\f07c'; /* folder icon */
          margin-right: 6px;
        }
        .file-icon::before {
          font-family: 'FontAwesome';
          content: '\\f15b'; /* file icon */
          margin-right: 6px;
        }
        .folder-name {
          color: #0055cc;
          font-weight: bold;
        }
        .file-name {
          color: #555;
        }
        .tree-container a {
          text-decoration: none;
        }
        .tree-container a:hover {
          text-decoration: underline;
        }
        .tree-container details {
          margin-bottom: 6px;
        }
        .tree-container summary {
          cursor: pointer;
          outline: none;
        }
      "))
    )
  )

  # ..................................................................................
  # 6) Shiny Gadget Server Logic
  # ..................................................................................
  gadget_server <- function(input, output, session) {

    # Render the tree in the UI
    output$file_tree <- renderUI({
      tags$ul(renderTreeFilesFirst(tree_structure))
    })

    # Handler: open the requested file in RStudio
    observeEvent(input$open_file, {
      file_to_open <- input$open_file
      if (file.exists(file_to_open)) {
        navigateToFile(file_to_open)
      } else {
        message("File not found: ", file_to_open)
      }
    })

    # Expand All / Collapse All
    observeEvent(input$expand_all, {
      session$sendCustomMessage("expandAll", TRUE)
    })
    observeEvent(input$collapse_all, {
      session$sendCustomMessage("collapseAll", TRUE)
    })

    # Cancel / Done Buttons
    observeEvent(input$cancel, stopApp)
    observeEvent(input$done,   stopApp)
  }

  # ..................................................................................
  # 7) Launch the Gadget
  # ..................................................................................
  runGadget(gadget_ui, gadget_server)
}
