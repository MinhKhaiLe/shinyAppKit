#' Import Module Scripts into Shiny Applications
#'
#' Scans a directory of module scripts (`modules_dir`) and a target scripts directory (`scripts_dir`),
#' detects which functions are exported from each module, and generates appropriate `box::use()` calls
#' that can be inserted into your application scripts.
#'
#' @param modules_dir Character string. Path to the directory containing module subfolders.
#'   Each subfolder is expected to contain one or more `.R` files with `@export` roxygen tags.
#'   Defaults to `"R/modules"`.
#' @param scripts_dir Character string. Path to the directory containing your application scripts
#'   (e.g., server.R, ui.R, or any other `.R` files) where you want the `box::use()` calls inserted.
#'   Defaults to `"."` (current working directory).
#'
#' @return Invisibly returns `NULL`. The primary effect is side-effects:
#'   a Shiny app is launched that guides you through selecting modules and target scripts,
#'   generating combined `box::use()` blocks, and writing them back into the selected files.
#'
#' @details
#' \strong{Execution Flow:}
#' \enumerate{
#'   \item \strong{Static Imports:}
#'     Two `box::use()` calls at the top load helper packages:
#'     \itemize{
#'       \item `fs::dir_ls`, `fs::path_rel`, `fs::dir_exists`, `fs::path_file`, `fs::path_dir`, `fs::file_exists`
#'       \item `shiny::*`, `shinyjs::*`, `stats::na.omit`, `stringr::str_count`, `stringr::str_match`, `jsonlite::toJSON`
#'     }
#'
#'   \item \strong{find_exports(file):}
#'     \itemize{
#'       \item Reads every line of `file`.
#'       \item Locates lines containing `@export`.
#'       \item For each such index, inspects the following line to match `^\\s*([[:alnum:]_.]+)\\s*<-\\s*function`.
#'       \item Returns a unique vector of exported function names (or `character(0)` if none found).
#'     }
#'
#'   \item \strong{make_import(mod_path):}
#'     \itemize{
#'       \item Converts an absolute module file path to a relative import string.
#'       \item Strips the `".R"` extension and makes it relative to `getwd()`.
#'       \item Calls `find_exports(mod_path)` to gather exported symbols.
#'       \item Returns either `"rel[fun1, fun2]"` (if exports exist) or `"rel"` otherwise.
#'     }
#'
#'   \item \strong{build_file_tree(root):}
#'     \itemize{
#'       \item Recursively lists all entries (files + directories) under `root`.
#'       \item If an entry is a directory, calls itself recursively; if it contains any `.R` files, includes it as a sub-list.
#'       \item If an entry is an `.R` file, stores it as a leaf: `name -> absolute path`.
#'       \item Ignores all other file types.
#'     }
#'
#'   \item \strong{renderTreeFilesFirst(subtree, container_class, input_var, preselected):}
#'     \itemize{
#'       \item Given a nested list `subtree` (as returned by `build_file_tree()`), renders HTML `<li>` tags.
#'       \item Lists all `.R` files first (alphabetical by name), then directories.
#'       \item For each file (leaf), builds a clickable `<a>` tag that:
#'         \itemize{
#'           \item Toggles its selection in a JavaScript array `window[input_var]`.
#'           \item Applies CSS class `"selected"` if in `preselected`.
#'           \item Calls `Shiny.setInputValue(input_var, arr)` to notify Shiny of the updated selection.
#'         }
#'       \item Returns a list of `<li>` elements (shiny.tags).
#'     }
#'
#'   \item \strong{UI Rendering:}
#'     The UI is a `fluidPage()` containing a hidden `tabsetPanel(id = "wizard", type = "hidden")` with three nested steps:
#'
#'    \enumerate{
#'      \item \strong{Module selection:}
#'        \itemize{
#'          \item Displays a bullet-free tree (`.tree-root`) of folders under `modules_dir`.
#'          \item Each folder contains `.R` scripts; clicking toggles them into `input$module_paths`.
#'          \item A `verbatimTextOutput("sel_module")` shows selected module paths (relative to `getwd()`).
#'          \item A \strong{"Weiter: Zielskripte waehlen"} button (initially disabled) becomes enabled once >=1 module is chosen.
#'        }
#'      \item \strong{Target scripts selection:}
#'        \itemize{
#'          \item Builds a file-first-sorted tree of all `.R` files under `scripts_dir`.
#'          \item Optionally pre-selects any `_server.R` corresponding to a selected `_logic.R`, plus a top-level `scripts_dir/server.R`.
#'          \item Displays the tree via `renderTreeFilesFirst()`.
#'          \item A `verbatimTextOutput("sel_targets")` shows selected script paths.
#'          \item Enables the \strong{"Weiter: Vorschau & Uebernehmen"} button once >=1 target is chosen.
#'        }
#'      \item \strong{Preview & apply:}
#'        \itemize{
#'          \item Shows selected modules and targets in `verbatimTextOutput`.
#'          \item Generates a preview of the combined `box::use()` blocks for each target script (via the `preview()` reactive).
#'          \item Renders that preview in a `textAreaInput("preview_edit", ...)`.
#'          \item A \strong{"Aenderungen uebernehmen"} button (initially disabled) becomes enabled once the preview is populated.
#'          \item Clicking \strong{"Apply"} splits `input$preview_edit` by `"--- path ---"` headers, then updates each file:
#'            \enumerate{
#'              \item Reads the existing file into `file_lines`.
#'              \item Locates any existing `box::use()` blocks (by matching `"^\\\\s*box::use\\\\("` and counting parentheses).
#'              \item Removes all old `box::use()` code from the file.
#'              \item Inserts the new block lines at the same position (or at the top if no previous block existed).
#'              \item Calls `writeLines(new_file_lines, path)` to save changes.
#'            }
#'        }
#'    }
#'    Uses custom CSS in `tags$head(tags$style(...))` to remove bullet points, style folders/files, and highlight selected items.
#'
#'   \item \strong{Reactive Server Logic:}
#'     \itemize{
#'       \item Maintains `reactiveValues` named `state = list(idx, categories, history, future)`.
#'       \item Listens to `observeEvent(input$module_paths)`, `input$to_step2`, `input$target_files`, etc., to navigate between steps and manage "Weiter"/"Zurueck" buttons.
#'       \item The `preview()` reactive builds the multi-line `box::use()` strings by:
#'         \enumerate{
#'           \item Reading existing `box::use()` blocks from each target script.
#'           \item Extracting existing import entries (`existing_mods`) by stripping commas/spaces.
#'           \item Generating `new_imports <- unlist(lapply(input$module_paths, make_import))`.
#'           \item Merging `existing_mods` and `new_imports`, dropping duplicates, then splitting into `pkg_imports` (no "/" in path) and `path_imports` (contains "/").
#'           \item Formatting two separate `box::use()` blocks:
#'             \item A multi-line `box::use(pkg1, pkg2, ...)` for package namespaces.
#'             \item A multi-line `box::use(rel_path1, rel_path2, ...)` for local modules.
#'           \item Prefixing each block with `--- /full/path/to/target.R ---` so the "Apply" step can locate which file to update.
#'         }
#'     }
#' }
#'
#' @examples
#' \dontrun{
#' # Launch the wizard, selecting modules from "R/modules" and scripts from the project root:
#' import_module(modules_dir = "R/modules", scripts_dir = ".")
#' }
#' @export
import_module <- function(modules_dir = "R/modules", scripts_dir = ".") {
  # +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # Static Imports: Load helper functions from required packages
  # +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  box::use(
    fs       [dir_ls, path_rel, dir_exists, path_file, path_dir, file_exists],
    shiny    [actionButton, fluidPage, fluidRow, icon, observeEvent,
              p, reactive, renderUI, renderText, req, shinyApp,
              tagList, tags, titlePanel, updateTabsetPanel,
              verbatimTextOutput, textAreaInput],
    shinyjs  [useShinyjs, enable, disable, toggleState],
    stats    [na.omit],
    stringr  [str_count, str_match],
    jsonlite [toJSON]
  )

  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # find_exports(file): Return all function names immediately following an "@export" tag
  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  find_exports <- function(file) {
    lines <- readLines(file, warn = FALSE)
    ids   <- grep("@export", lines, fixed = TRUE)
    if (length(ids) == 0) return(character(0))

    funcs <- vapply(ids, function(i) {
      # If the next line exists, match "name <- function"
      if (i + 1 <= length(lines)) {
        m <- str_match(
          lines[i + 1],
          "^\\s*([[:alnum:]_.]+)\\s*<-\\s*function"
        )[, 2]
        if (!is.na(m) && nzchar(m)) m else ""
      } else {
        ""
      }
    }, character(1))

    unique(na.omit(funcs))
  }

  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # make_import(mod_path): Construct a "rel[path][exp1,exp2]" or "rel[path]" string
  #   - `rel` is the module file path without ".R", relative to getwd().
  #   - If `find_exports(mod_path)` returns exported functions, include them inside "[...]".
  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  make_import <- function(mod_path) {
    # Normalize, then get path relative to project root, drop ".R"
    rel  <- tools::file_path_sans_ext(
      path_rel(normalizePath(mod_path), start = getwd())
    )
    exps <- find_exports(mod_path)
    if (length(exps) > 0) {
      sprintf("%s[%s]", rel, paste(exps, collapse = ", "))
    } else {
      rel
    }
  }

  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # build_file_tree(root): Recursively build a nested list of .R files under `root`
  #   - Directories containing .R files become sub-lists.
  #   - .R files become leaves: name -> absolute path.
  #   - Other file types are ignored.
  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  build_file_tree <- function(root) {
    entries <- dir_ls(root, recurse = FALSE, type = c("directory", "file"))
    result  <- list()

    for (entry in entries) {
      name <- path_file(entry)
      if (dir_exists(entry)) {
        subtree <- build_file_tree(entry)
        if (length(subtree) > 0) {
          result[[name]] <- subtree
        }
      } else if (grepl("\\.R$", name, ignore.case = TRUE)) {
        result[[name]] <- normalizePath(entry)
      }
    }

    result
  }

  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # renderTreeFilesFirst(subtree, container_class, input_var, preselected)
  #   - Renders an HTML list (<li> tags) for a nested list `subtree`.
  #   - Files (.R leaves) are listed first (alphabetically), then directories.
  #   - For each file, builds an <a> tag that toggles selection in JS array window[input_var].
  #   - `preselected` is a vector of absolute paths that should start as selected.
  #   - Returns a list of <li> elements (shiny.tags).
  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  renderTreeFilesFirst <- function(subtree, container_class, input_var, preselected) {
    item_names   <- sort(names(subtree))
    is_directory <- vapply(subtree, is.list, logical(1))

    file_names    <- item_names[!is_directory]
    dir_names     <- item_names[ is_directory]
    ordered_names <- c(file_names, dir_names)

    lapply(ordered_names, function(obj_name) {
      value <- subtree[[obj_name]]

      if (is.list(value)) {
        # Directory: wrap children in <details open><summary>...</summary>
        tags$li(
          tags$details(
            open = TRUE,
            tags$summary(
              tags$span(class = "folder-name", obj_name)
            ),
            tags$ul(
              renderTreeFilesFirst(value, container_class, input_var, preselected)
            )
          )
        )
      } else {
        # .R file leaf
        is_selected <- (value %in% preselected)
        js <- sprintf(
          "var arr = window['%s'] || [];\n\
           var p   = '%s';\n\
           if (arr.indexOf(p) > -1) {\n\
             arr = arr.filter(function(x){ return x !== p; });\n\
             $(this).removeClass('selected');\n\
           } else {\n\
             arr.push(p);\n\
             $(this).addClass('selected');\n\
           }\n\
           window['%s'] = arr;\n\
           Shiny.setInputValue('%s', arr, {priority:'event'});\n\
           return false;",
          input_var, value, input_var, input_var
        )

        tags$li(
          tags$a(
            obj_name,
            href = "#",
            class = paste(container_class, if (is_selected) "selected" else ""),
            style = "color:#007bff; text-decoration:none; padding:2px 4px; display:block;",
            onclick = js
          )
        )
      }
    })
  }

  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # Shiny UI: A wizard with three hidden steps ("step1", "step2", "step3").
  #   - Step 1: Module selection from `modules_dir`, displayed as a tree of folders -> .R scripts.
  #   - Step 2: Target script selection under `scripts_dir`, displayed as file-first tree without bullets.
  #   - Step 3: Preview and edit the combined box::use() blocks, then apply changes.
  #   Custom CSS in tags$head(tags$style(...)) removes bullet points and styles selected items.
  #+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  ui <- fluidPage(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        /* Remove bullet points for UL.tree-root and its descendants */
        .tree-root, .tree-root ul {
          list-style-type: none;
          margin-left: 0;
          padding-left: 15px;
        }
        .wizard-step {
          font-size: 18px;
          font-weight: bold;
          margin-bottom: 12px;
        }
        .box-container {
          border: 1px solid #ccc;
          padding: 20px;
          border-radius: 6px;
          margin-bottom: 25px;
          background: #f9f9f9;
        }
        .code-preview {
          font-family: Consolas, monospace;
          font-size: 13px;
        }
        .module-item.selected,
        .script-item.selected {
          background-color: #d0e7ff;
          border-radius: 4px;
        }
        details > summary {
          cursor: pointer;
        }
        li {
          margin: 2px 0;
        }
      "))
    ),
    titlePanel(tagList(icon("cube"), "Module Import Wizard")),
    tabsetPanel(
      id = "wizard",
      type = "hidden",

      #..................................................................................
      # Step 1: Module Selection
      #..................................................................................
      tabPanel(
        "step1",
        div(class = "wizard-step", "Step 1: Modul-Skript(e) auswaehlen"),
        div(
          class = "box-container",
          p("Click to select modules in ", code(modules_dir), ":"),
          # Initialize JS array for selected modules
          tags$script(HTML("window['module_paths'] = [];")),
          tags$ul(
            class = "tree-root",
            lapply(
              dir_ls(modules_dir, type = "directory", recurse = FALSE),
              function(mod_folder) {
                folder_name <- basename(mod_folder)
                tags$li(
                  tags$span(
                    folder_name,
                    style = "font-weight:bold; margin-top:4px; display:block;"
                  ),
                  tags$ul(
                    lapply(
                      dir_ls(mod_folder, glob = "*.R", recurse = FALSE),
                      function(script_file) {
                        file_name <- path_file(script_file)
                        js_select <- sprintf(
                          "var arr = window['module_paths'] || [];\n\
                           var p   = '%s';\n\
                           if (arr.indexOf(p) > -1) {\n\
                             arr = arr.filter(function(x){ return x !== p; });\n\
                             $(this).removeClass('selected');\n\
                           } else {\n\
                             arr.push(p);\n\
                             $(this).addClass('selected');\n\
                           }\n\
                           window['module_paths'] = arr;\n\
                           Shiny.setInputValue('module_paths', arr, {priority:'event'});\n\
                           return false;",
                          script_file
                        )
                        tags$li(
                          tags$a(
                            file_name,
                            href = "#",
                            class = "module-item",
                            style = "color:#007bff; text-decoration:none; padding:2px 4px; display:block;",
                            onclick = js_select
                          )
                        )
                      }
                    )
                  )
                )
              }
            )
          ),
          verbatimTextOutput("sel_module", placeholder = TRUE)
        ),
        actionButton(
          "to_step2",
          "Weiter: Zielskripte waehlen",
          icon = icon("arrow-right"),
          class = "btn-primary",
          disabled = TRUE
        )
      ),

      #..................................................................................
      # Step 2: Target Scripts Selection (files-first, no bullet points)
      #..................................................................................
      tabPanel(
        "step2",
        div(class = "wizard-step", "Step 2: Zielskripte auswaehlen"),
        div(
          class = "box-container",
          p("Browse and select one or more `.R` scripts under ", code(scripts_dir), ":"),
          uiOutput("scriptTreeContainer"),
          verbatimTextOutput("sel_targets", placeholder = TRUE)
        ),
        fluidRow(
          column(
            6,
            actionButton("back_to_step1", "Zurueck", icon = icon("arrow-left"))
          ),
          column(
            6, align = "right",
            actionButton(
              "to_step3",
              "Weiter: Vorschau & Uebernehmen",
              icon = icon("arrow-right"),
              class = "btn-primary",
              disabled = TRUE
            )
          )
        )
      ),

      #..................................................................................
      # Step 3: Preview & Apply
      #..................................................................................
      tabPanel(
        "step3",
        div(class = "wizard-step", "Step 3: Vorschau & Uebernehmen"),
        div(
          class = "box-container",
          h5("Selected Modules:"), verbatimTextOutput("sel_module"),
          h5("Selected Targets:"), verbatimTextOutput("sel_targets"),
          h5("Edit the `box::use()` blocks if needed:"),
          textAreaInput(
            "preview_edit",
            label = NULL,
            value = "",
            width = "100%",
            height = "200px",
            placeholder = "Preview will appear here..."
          )
        ),
        fluidRow(
          column(
            6,
            actionButton("back_to_step2", "Zurueck", icon = icon("arrow-left"))
          ),
          column(
            6, align = "right",
            actionButton(
              "apply",
              "Aenderungen uebernehmen",
              icon = icon("check"),
              class = "btn-success",
              disabled = TRUE
            )
          )
        ),
        tags$div(style = "margin-top:15px;", verbatimTextOutput("status"))
      )
    )  # end tabsetPanel
  )  # end fluidPage

  # +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  # Server Logic: Orchestrates step navigation, builds file-first tree, generates preview,
  # writes updated `box::use()` blocks back into each target file.
  # +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
  server <- function(input, output, session) {
    # Initialize at step1
    updateTabsetPanel(session, "wizard", selected = "step1")

    #+++++++++++++++++++++++++++++++
    # Step 1: Module Selection
    #+++++++++++++++++++++++++++++++
    observeEvent(input$module_paths, {
      req(input$module_paths)
      # Show relative paths of selected modules
      rels <- path_rel(input$module_paths, start = getwd())
      output$sel_module <- renderText(paste(rels, collapse = "\n"))
      toggleState("to_step2", length(input$module_paths) > 0)
    })

    observeEvent(input$to_step2, {
      updateTabsetPanel(session, "wizard", selected = "step2")
    })

    # +++++++++++++++++++++++++++++++
    # Step 2: Build files-first tree (no bullet points), render with preselection
    # +++++++++++++++++++++++++++++++
    output$scriptTreeContainer <- renderUI({
      req(input$module_paths)
      modules_selected <- input$module_paths

      #..................................................................................
      # 1) Preselect:
      #   - For each `_logic.R` module, preselect matching `_server.R` in same folder
      #   - If any `_server.R` modules selected, also preselect top-level `scripts_dir/server.R` if it exists
      #..................................................................................
      preselected <- character()
      logic_scripts <- modules_selected[grepl("_logic\\.R$", modules_selected)]
      for (logic_path in logic_scripts) {
        parent_dir <- path_dir(logic_path)
        base_name  <- sub("_logic\\.R$", "", path_file(logic_path))
        candidate  <- file.path(parent_dir, paste0(base_name, "_server.R"))
        if (file_exists(candidate)) {
          preselected <- c(preselected, normalizePath(candidate))
        }
      }
      server_scripts <- modules_selected[grepl("_server\\.R$", modules_selected)]
      if (length(server_scripts) > 0) {
        top_server <- file.path(scripts_dir, "server.R")
        if (file_exists(top_server)) {
          preselected <- c(preselected, normalizePath(top_server))
        }
      }
      preselected <- unique(preselected)

      #..................................................................................
      # 2) Recursively collect all `.R`-files under `scripts_dir`, then sort so files appear before folders
      #..................................................................................
      raw_tree <- build_file_tree(scripts_dir)
      sort_tree <- function(node) {
        if (!is.list(node)) return(node)
        item_names <- sort(names(node))
        is_dir     <- vapply(node, is.list, logical(1))
        file_names <- item_names[!is_dir]
        dir_names  <- item_names[ is_dir]
        ordered    <- c(file_names, dir_names)
        res <- list()
        for (nm in ordered) {
          if (is.list(node[[nm]])) {
            res[[nm]] <- sort_tree(node[[nm]])
          } else {
            res[[nm]] <- node[[nm]]
          }
        }
        res
      }
      sorted_tree <- sort_tree(raw_tree)

      #..................................................................................
      # 3) Render the tree with files first. Immediately initialize `input$target_files` with preselected paths.
      #..................................................................................
      pre_js_array <- toJSON(preselected, auto_unbox = TRUE)
      tagList(
        tags$ul(
          class = "tree-root",
          renderTreeFilesFirst(
            subtree = sorted_tree,
            container_class = "script-item",
            input_var = "target_files",
            preselected = preselected
          )
        ),
        tags$script(HTML(sprintf(
          "Shiny.setInputValue('target_files', %s, {priority:'event'});",
          pre_js_array
        )))
      )
    })

    # When target files are selected (even by JS), show relative paths and enable Next
    observeEvent(input$target_files, {
      req(input$target_files)
      rels <- path_rel(input$target_files, start = getwd())
      output$sel_targets <- renderText(paste(rels, collapse = "\n"))
      toggleState("to_step3", length(input$target_files) > 0)
    })

    observeEvent(input$back_to_step1, {
      updateTabsetPanel(session, "wizard", selected = "step1")
    })

    observeEvent(input$to_step3, {
      updateTabsetPanel(session, "wizard", selected = "step3")
      preview_text <- preview()
      updateTextAreaInput(session, "preview_edit", value = preview_text)
      enable("apply")
    })

    #+++++++++++++++++++++++++++++++
    # Step 3: Generate Preview (internal helper)
    #+++++++++++++++++++++++++++++++
    preview <- reactive({
      req(input$module_paths)
      sel_targets <- input$target_files
      if (is.null(sel_targets) || length(sel_targets) == 0) {
        return("")
      }

      # For each selected target script, build a preview of combined box::use() blocks
      previews <- lapply(sel_targets, function(tf) {
        lines_all <- readLines(tf, warn = FALSE)

        # 1) Locate existing box::use() blocks and extract their contents
        existing_mods <- character()
        i <- 1
        while (i <= length(lines_all)) {
          if (grepl("^\\s*box::use\\(", lines_all[i])) {
            paren_count <- 0L
            start_idx   <- i
            for (j in i:length(lines_all)) {
              paren_count <- paren_count +
                str_count(lines_all[j], "\\(") - str_count(lines_all[j], "\\)")
              if (paren_count == 0L) {
                end_idx <- j
                break
              }
            }
            block_lines <- lines_all[(start_idx + 1):(end_idx - 1)]
            for (ln in block_lines) {
              txt <- gsub("^[[:space:]]+|[[:space:]]*,?[[:space:]]*$", "", ln)
              if (nzchar(txt)) {
                txt <- sub(",$", "", txt)
                existing_mods <- c(existing_mods, txt)
              }
            }
            i <- end_idx + 1
          } else {
            i <- i + 1
          }
        }

        # 2) Build new imports from selected modules, replacing any duplicates by path
        new_imports    <- unlist(lapply(input$module_paths, make_import))
        existing_paths <- sub("\\[.*$", "", existing_mods)
        new_paths      <- sub("\\[.*$", "", new_imports)
        keep_existing  <- existing_mods[!(existing_paths %in% new_paths)]
        combined       <- unique(c(keep_existing, new_imports))

        # 3) Split into package imports vs. local path imports
        pkg_imports   <- combined[!grepl("/", combined)]
        path_imports  <- combined[grepl("/", combined)]

        # 4) Format two separate box::use() blocks (always multi-line, even if only one entry)
        blocks <- character(0)
        if (length(pkg_imports) > 0) {
          formatted_pkg <- c(
            "box::use(",
            paste0("  ", head(pkg_imports, -1), if (length(pkg_imports) > 1) "," else ""),
            paste0("  ", tail(pkg_imports, 1)),
            ")"
          )
          formatted_pkg <- formatted_pkg[formatted_pkg != ""]
          blocks <- c(blocks, formatted_pkg)
        }
        if (length(path_imports) > 0) {
          formatted_path <- c(
            "box::use(",
            paste0("  ", head(path_imports, -1), if (length(path_imports) > 1) "," else ""),
            paste0("  ", tail(path_imports, 1)),
            ")"
          )
          formatted_path <- formatted_path[formatted_path != ""]
          blocks <- c(blocks, "", formatted_path)
        }

        # 5) Prefix with a header to identify the file: --- /full/path/to/file.R ---
        paste0(
          sprintf("--- %s ---", tf), "\n",
          paste(blocks, collapse = "\n")
        )
      })

      paste(previews, collapse = "\n\n")
    })
    output$preview_txt <- renderText(preview())

    #+++++++++++++++++++++++++++++++
    # Step 3: Apply changes - write edited preview to each file
    #+++++++++++++++++++++++++++++++
    observeEvent(input$apply, {
      req(input$preview_edit)
      preview_text <- input$preview_edit
      lines <- strsplit(preview_text, "\n")[[1]]

      # Find indices where each file preview begins (--- /path/to/file.R ---)
      header_idx <- grep("^--- .* ---$", lines)
      for (h in seq_along(header_idx)) {
        header   <- lines[header_idx[h]]
        # Extract actual file path
        path     <- sub("^---\\s*(.*?)\\s*---$", "\\1", header)
        # Determine range of the block lines until next header or end
        start_line <- header_idx[h] + 1
        end_line   <- if (h < length(header_idx)) header_idx[h + 1] - 1 else length(lines)
        block_lines <- lines[start_line:end_line]
        # Trim leading/trailing whitespace lines
        block_lines <- sub("^[[:space:]]+", "", block_lines)
        block_lines <- sub("[[:space:]]+$", "", block_lines)
        if (length(block_lines) > 0 && block_lines[1] == "") {
          block_lines <- block_lines[-1]
        }
        if (length(block_lines) > 0 && tail(block_lines, 1) == "") {
          block_lines <- block_lines[-length(block_lines)]
        }

        # Read current file, locate and remove existing box::use() blocks
        file_lines <- readLines(path, warn = FALSE)
        block_ranges <- list()
        i <- 1
        while (i <= length(file_lines)) {
          if (grepl("^\\s*box::use\\(", file_lines[i])) {
            paren_count <- 0L
            start_idx   <- i
            for (j in i:length(file_lines)) {
              paren_count <- paren_count +
                str_count(file_lines[j], "\\(") - str_count(file_lines[j], "\\)")
              if (paren_count == 0L) {
                end_idx <- j
                break
              }
            }
            block_ranges[[length(block_ranges) + 1]] <- c(start_idx, end_idx)
            i <- end_idx + 1
          } else {
            i <- i + 1
          }
        }

        # Combine new file lines: before first block, new block, after last block
        if (length(block_ranges) > 0) {
          all_starts  <- sapply(block_ranges, `[`, 1)
          all_ends    <- sapply(block_ranges, `[`, 2)
          first_start <- min(all_starts)
          last_end    <- max(all_ends)
          new_file_lines <- c(
            if (first_start > 1) file_lines[1:(first_start - 1)] else character(0),
            block_lines,
            if (last_end < length(file_lines)) file_lines[(last_end + 1):length(file_lines)] else character(0)
          )
        } else {
          # No existing block found: prepend new block to the top
          new_file_lines <- c(block_lines, "", file_lines)
        }

        writeLines(new_file_lines, path)
      }

      output$status <- renderText("All `box::use()` blocks have been successfully applied.")
    })

    observeEvent(input$back_to_step2, {
      updateTabsetPanel(session, "wizard", selected = "step2")
    })
  }

  shinyApp(ui, server)
}
