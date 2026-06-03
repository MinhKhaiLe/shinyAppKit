#' Add a Module to Multiple Destination Scripts (Manual or via App)
#'
#' This function imports a module via a `box::use()` block in one or several destination R scripts.
#' The function can be run manually (by providing the module pathname, destination(s), and alias)
#' or interactively via a Shiny app. When all of the first three parameters are NULL and app is
#' TRUE (default), an interactive Shiny app is launched that allows the user to select the module,
#' one or more destination scripts (grouped by category, with server.R and ui.R ungrouped), and a
#' suggested alias is generated automatically.
#'
#' @param module_pathname A character string specifying the module's path (e.g., "R/modules/get_data_mod").
#'        If running interactively (i.e. all parameters are NULL), this parameter is ignored.
#' @param destination A character vector specifying the destination scripts (e.g., c("server", "R/layout/sidebar")).
#'        If an element does not end with ".R", the function will append ".R". Ignored in interactive mode.
#' @param alias_name A character string specifying the alias under which the module should be imported.
#'        Ignored in interactive mode.
#' @param app Logical. If TRUE (default) and the first three arguments are NULL, an interactive Shiny app is launched.
#' @param config A list of configuration settings to override default search parameters for available modules.
#'
#' @return Invisibly returns a named logical vector (in manual mode) or the result from the app.
#' @export
box_module_connection <- function(module_pathname = NULL,
                                  destination = NULL,
                                  alias_name = NULL,
                                  app = TRUE,
                                  config = list()) {

  # Default settings from options or fallback
  defaults <- list(
    root_dir = getOption("shinyAppKit.moduleRoot", default = "R"),
    pattern  = getOption("shinyAppKit.modulePattern", default = "_mod\\.R$"),
    group_paths = getOption("shinyAppKit.moduleGroups", default = list(
      Modules = "R/modules/",
      Data    = "R/data/",
      Layout  = "R/layout/"
    )),
    # Einstellungen fuer Destinationen
    dest_root = ".",                    # Basisverzeichnis fuer Destinationen
    dest_pattern = "\\.R$",             # Muster fuer R-Skripte
    dest_exclude = c("global\\.R", "R/layout/aidi_dashboard_theme\\.R", "renv/activate\\.R", "tests/"),
    dest_group_patterns = c(            # Gruppierungsmuster fuer Destinationen
      Data = "^R/data/",
      Layout = "^R/layout/",
      Modules = "^R/modules/"
    ),
    dest_ungrouped = c("server.R", "ui.R")
  )

  # Merge user config with defaults
  final_cfg <- modifyList(defaults, config)

  # Determine mode: if any manual parameters are provided, use manual mode.
  if (!(is.null(module_pathname) && is.null(destination) && is.null(alias_name))) {
    app <- FALSE
  }

  #------------------------------------------------------------------
  # Internal Function: Manual Connection Implementation
  #------------------------------------------------------------------
  manual_connection <- function(module_pathname, destination, alias_name) {
    if (!is.character(destination)) {
      stop("destination must be a character vector of file paths or path components.")
    }
    results <- setNames(logical(length(destination)), destination)
    for (i in seq_along(destination)) {
      dest <- destination[i]
      # Append ".R" extension if not present
      if (!grepl("\\.R$", dest, ignore.case = TRUE)) {
        dest <- paste0(dest, ".R")
      }
      if (!file.exists(dest)) {
        stop("Destination file does not exist: ", dest)
      }
      content <- readLines(dest, warn = FALSE)
      use_start <- grep("^\\s*box::use\\(", content)
      if (length(use_start) == 0) {
        new_block <- c("box::use(",
                       paste0("  ", alias_name, " = ", module_pathname),
                       ")")
        content <- c(content, new_block)
        writeLines(content, dest)
        results[i] <- TRUE
        next
      }
      block_info <- lapply(use_start, function(start_line) {
        end_candidates <- grep("^\\s*\\)\\s*$", content)
        end_line <- end_candidates[end_candidates > start_line][1]
        list(start = start_line, end = end_line)
      })
      block_info <- Filter(function(b) !is.na(b$end), block_info)
      if (length(block_info) == 0) {
        stop("Could not find a complete box::use() block in file: ", dest)
      }
      block_with_eq <- Filter(function(b) {
        any(grepl("=", content[b$start:b$end]))
      }, block_info)
      chosen_block <- if (length(block_with_eq) > 0) {
        block_with_eq[[length(block_with_eq)]]
      } else {
        block_info[[1]]
      }
      start_line <- chosen_block$start
      end_line <- chosen_block$end
      block_lines <- content[start_line:end_line]
      if (any(grepl(paste0("\\b", alias_name, "\\b"), block_lines))) {
        results[i] <- FALSE
        next
      }
      new_entry <- paste0("  , ", alias_name, " = ", module_pathname)
      new_block <- c(block_lines[-length(block_lines)], new_entry, block_lines[length(block_lines)])
      prefix <- if (start_line > 1) content[1:(start_line - 1)] else character(0)
      suffix <- if (end_line < length(content)) content[(end_line + 1):length(content)] else character(0)
      new_content <- c(prefix, new_block, suffix)
      writeLines(new_content, dest)
      results[i] <- TRUE
    }
    invisible(results)
  }

  #------------------------------------------------------------------
  # Manual Mode: Run without Shiny App
  #------------------------------------------------------------------
  if (!app) {
    if (is.null(module_pathname) || is.null(destination) || is.null(alias_name)) {
      stop("In manual mode, module_pathname, destination, and alias_name must be provided.")
    }
    return(manual_connection(module_pathname, destination, alias_name))
  } else {
    #------------------------------------------------------------------
    # Interactive Mode: Launch Shiny App
    #------------------------------------------------------------------
    box::use(
      shiny [fluidPage, h3, br, mainPanel, selectizeInput, updateTextInput, textInput, actionButton, observe, observeEvent, req],
      bslib [bs_theme]
    )

    # Helper function: List available modules using configuration from final_cfg.
    get_available_modules <- function(
      root_dir = final_cfg$root_dir,
      pattern = final_cfg$pattern,
      group_paths = final_cfg$group_paths
    ) {
      files <- list.files(path = root_dir, pattern = pattern, recursive = TRUE, full.names = TRUE)
      groups <- list()
      for (f in files) {
        f_trim <- sub("^\\./", "", f)
        matched <- FALSE
        for (grp in names(group_paths)) {
          if (grepl(paste0("^", group_paths[[grp]]), f_trim)) {
            groups[[grp]] <- c(groups[[grp]], f)
            matched <- TRUE
            break
          }
        }
        if (!matched) {
          groups[["Other"]] <- c(groups[["Other"]], f)
        }
      }
      # Set names for display in UI
      for (grp in names(groups)) {
        groups[[grp]] <- setNames(groups[[grp]], basename(groups[[grp]]))
      }
      return(groups)
    }

    # Flexible Helper function: List available destination R scripts.
    get_available_destinations <- function(
      root_dir = final_cfg$dest_root,
      pattern = final_cfg$dest_pattern,
      exclude = final_cfg$dest_exclude,
      group_patterns = final_cfg$dest_group_patterns,
      ungrouped_files = final_cfg$dest_ungrouped
    ) {
      files <- list.files(path = root_dir, pattern = pattern, recursive = TRUE, full.names = TRUE)
      if (length(exclude) > 0) {
        excl_pattern <- paste0(exclude, collapse = "|")
        files <- files[ !grepl(excl_pattern, files) ]
      }
      files <- sort(files)
      ungrouped <- list()
      groups <- list()
      for (f in files) {
        f_trim <- sub("^\\./", "", f)
        if (basename(f_trim) %in% ungrouped_files) {
          ungrouped[[basename(f_trim)]] <- f
        } else {
          assigned <- FALSE
          for (grp in names(group_patterns)) {
            if (grepl(group_patterns[[grp]], f_trim)) {
              groups[[grp]] <- c(groups[[grp]], f)
              assigned <- TRUE
              break
            }
          }
          if (!assigned) {
            groups[["Other"]] <- c(groups[["Other"]], f)
          }
        }
      }
      for (grp in names(groups)) {
        groups[[grp]] <- setNames(groups[[grp]], basename(groups[[grp]]))
      }
      choices <- c(ungrouped, groups)
      return(choices)
    }

    # Helper function: Suggest an alias based on the module file name.
    suggest_alias <- function(module_name) {
      base <- sub("\\.R$", "", basename(module_name))
      base <- gsub("^(mod_|get_)", "", base)
      base <- gsub("(_mod)$", "", base)
      if (grepl("_", base)) {
        parts <- unlist(strsplit(base, "_"))
        alias <- paste0(tolower(substring(parts, 1, 1)), collapse = "")
      } else {
        alias <- tolower(substr(base, 1, 3))
      }
      alias
    }

    # Define the UI for the Shiny App.
    ui <- fluidPage(
      theme = bs_theme(
        version = 5,
        fg = '#5F5F5F',
        bg = '#FFFFFF',
        primary = '#A9003D'
      ),
      mainPanel(
        h3("Module Connection"), br(),
        selectizeInput(
          "module",
          "Select Module", width = "100%",
          choices = get_available_modules(),
          selected = unlist(get_available_modules())[1]
        ),
        selectizeInput(
          "destination", width = "100%",
          "Select Destination Script(s)",
          choices = get_available_destinations(),
          selected = unlist(get_available_destinations())[1],
          multiple = TRUE,
          options = list(plugins = list("remove_button"))
        ),
        textInput("alias", "Alias (optional)", value = "", width = "100%"),
        actionButton("apply", "Apply", class = "btn btn-primary btn-lg", style = "width:100%")
      )
    )

    # Define the Server Logic for the Shiny App.
    server <- function(input, output, session) {
      observe({
        req(input$module)
        updateTextInput(session, "alias", value = suggest_alias(input$module))
      })

      observeEvent(input$apply, {
        req(input$module, input$destination, input$alias)
        mod_path <- sub("\\.R$", "", input$module)
        res <- manual_connection(mod_path, destination = input$destination, alias_name = input$alias)
        cat("Result of the module connection:\n")
        print(res)
        stopApp(res)
      })
    }

    shinyApp(ui, server)
  }
}
