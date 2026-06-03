# How These Functions Fit into a Workflow..........................................................
# find_package_for_function()
# - Attempts to look up the package exporting a given function, using help.search() (and checking exports in installed packages).
#   If multiple packages match, returns the first that directly exports the function; otherwise, picks the best match by help-search Score.
#
# analyze_external_functions_in_script_extended()
# - Parses a piece of R code to discover which external (non-locally-defined) functions are used.
#   Maps each discovered function to its package, including a second-pass attempt (find_package_for_function()) for functions marked as "unknown."
#   Finally, calls merge_function_mappings_by_score() to resolve duplicates.
#
# create_box_use_statement()
# - Takes a mapping of packages -> functions and creates a nicely aligned box::use(...) statement.
#   Automatically uses backticks for invalid R identifiers and ignores "unknown".
#
# replace_box_use_mappings_in_text()
# - Searches an R script for box::use() statements that do not contain slashes (pure mapping blocks) and replaces them with a given replacement text (e.g., from create_box_use_statement()).
#   If none are found, attempts to insert the replacement near if (interactive()) or at the top.
#
# merge_function_mappings_by_score()
# - If a single function name appears in multiple packages within the mapping, it uses find_package_for_function() as a tie-breaker to decide the best package.
#
# update_box_use_statements_in_script()
# - Main orchestrator: Reads an R script (or active RStudio document), optionally splitting it around if (interactive()).
#   Calls analyze_external_functions_in_script_extended() on each segment, uses create_box_use_statement() to build a new mapping, and applies replace_box_use_mappings_in_text() to update or insert a box::use() block.
#   Writes the updated script back to disk.
#
# app_demo()
# - Launches a simple Shiny demonstration that shows how the update_box_use_statements_in_script() function
#   can be used interactively on a snippet of R code, allowing you to see the changes immediately.

# ..................................................................
# update_box_use_statements_in_script()
# ..................................................................

#' Remove Comment-Only Lines
#'
#' Splits the script text into lines, then returns a version that excludes lines
#' starting with "#" (ignoring leading spaces).
#'
#' @param text A single character string containing R code (possibly multi-line).
#' @return A character string of the script with comment-only lines removed.
#' @noRd
#'
#' @examples
#' \dontrun{
#' code_no_comments <- remove_comments("
#'   # This is a comment
#'   x <- 1
#'   # Another comment
#'   print(x)
#' ")
#' cat(code_no_comments)
#' }
remove_comments <- function(text) {
  # Split the text into lines
  lines <- unlist(strsplit(text, "\n"))
  # Keep only lines that do not start with '#', ignoring leading whitespace
  lines_no_comments <- lines[!grepl("^\\s*#", lines)]
  # Join remaining lines back together
  paste(lines_no_comments, collapse = "\n")
}


#' Analyze External Functions in Script (Enhanced)
#'
#' Parses a string of R code to identify external functions (not locally defined
#' and not "ns"). Then attempts to find their corresponding packages, first via
#' static checks and \code{getAnywhere}, then (if still unknown) calls
#' \code{\link{find_package_for_function}}. Finally, merges duplicates using
#' \code{\link{merge_function_mappings_by_score}}.
#'
#' @param script_text A character string containing valid R code.
#'
#' @return A named list mapping `package -> character vector of functions`.
#' @noRd
#'
#' @examples
#' \dontrun{
#' code_str <- "
#'   myfun <- function(x) x + mean(x)
#'   another <- function(y) base::sum(y)
#'   print(myfun(1:10))
#' "
#' analyze_external_functions_in_script_extended(code_str)
#' }
analyze_external_functions_in_script_extended <- function(script_text) {
  # Remove comment-only lines
  script_text_clean <- remove_comments(script_text)

  # Parse the cleaned code
  parsed_expressions <- parse(text = script_text_clean)

  # 1. Collect all locally defined functions
  defined_functions <- character(0)
  for (expr in parsed_expressions) {
    if (is.call(expr) &&
        (identical(expr[[1]], as.symbol("<-")) ||
         identical(expr[[1]], as.symbol("=")))) {
      lhs <- expr[[2]]
      rhs <- expr[[3]]
      if (is.symbol(lhs) && is.call(rhs) &&
          identical(as.character(rhs[[1]]), "function")) {
        defined_functions <- c(defined_functions, as.character(lhs))
      }
    }
  }
  # Exclude the update function itself
  defined_functions <- c(defined_functions, "update_box_use_statements_in_script")

  # 2. Recursive function to traverse the AST and gather function calls
  collect_function_calls <- function(expr) {
    if (is.null(expr) || is.atomic(expr) || is.name(expr)) {
      return(character(0))
    }
    calls <- character(0)

    # 1) Neuer Block: Erkenne tags$... Aufrufe
    if (is.call(expr) && identical(expr[[1]], as.symbol("$"))) {
      lhs <- expr[[2]]
      if (is.symbol(lhs) && as.character(lhs) == "tags") {
        calls <- c(calls, "tags")
      }
      # Wir wollen trotzdem die Rekursion unten ausfuehren, damit z.B.
      # tags$div(tags$span()) beide Ebenen gefunden werden
    }

    # 2) Dein bestehender Code:
    if (is.call(expr)) {
      if (is.symbol(expr[[1]])) {
        calls <- c(calls, as.character(expr[[1]]))
      }
      for (i in seq_along(expr)) {
        calls <- c(calls, collect_function_calls(expr[[i]]))
      }
      return(calls)
    }
    if (is.recursive(expr)) {
      return(unlist(lapply(as.list(expr), collect_function_calls), use.names = FALSE))
    }

    calls
  }


  used_functions <- unique(unlist(lapply(parsed_expressions, collect_function_calls)))

  # 3. External functions: remove locally defined ones and "ns"
  external_functions <- setdiff(used_functions, defined_functions)
  external_functions <- external_functions[!external_functions %in% "ns"]

  # 4. Assign each external function to a package (static analysis)
  mapping <- list()
  manual_function_map <- c(
    tags        = "shiny",
    config   = "plotly",
    `%>%`      = "magrittr",
    layout  = "plotly"
  )

  for (fn in external_functions) {

    found_packages <- manual_function_map[fn]

    # resolve dynamically if not manually mapped
    if (is.na(found_packages) && exists(fn, mode = "function", inherits = TRUE)) {

      envs <- find(fn)
      pkg_envs <- grep("^package:", envs, value = TRUE)

      if (length(pkg_envs) > 0) {
        found_packages <- sub("^package:", "", pkg_envs[[1]])
      }
    }

    if (length(found_packages) == 0 || is.na(found_packages)) {
      found_packages <- "unknown"
    }

    mapping[[found_packages]] <- unique(c(mapping[[found_packages]], fn))
  }

  # Remove "base" from the mapping if present
  mapping[["base"]] <- NULL
  # 5. For functions under "unknown", try find_package_for_function() as a fallback
  if ("unknown" %in% names(mapping)) {
    unknown_fns <- mapping[["unknown"]]
    resolved <- character(0)

    for (fn in unknown_fns) {
      pkg_candidate <- find_package_for_function(fn)
      if (!is.na(pkg_candidate)) {
        mapping[[pkg_candidate]] <- unique(c(mapping[[pkg_candidate]], fn))
        resolved <- c(resolved, fn)
      }
    }
    mapping[["unknown"]] <- setdiff(unknown_fns, resolved)
    if (length(mapping[["unknown"]]) == 0) {
      mapping[["unknown"]] <- NULL
    }
  }

  merge_function_mappings_by_score(mapping)
}


#' Create a box::use() Statement
#'
#' Given a named list mapping `package -> functions`, produces a nicely formatted
#' `box::use()` statement. Any function names that are not valid R identifiers
#' are wrapped in backticks.
#'
#' @param pkg_function_mapping A named list whose keys are package names and
#'   values are character vectors of function names.
#'
#' @return A character string containing the formatted `box::use(...)` statement.
#' @noRd
#'
#' @examples
#' \dontrun{
#' my_mapping <- list(
#'   pkgA = c("some_func", "anotherFunc"),
#'   pkgB = c("weird-func")
#' )
#' cat(create_box_use_statement(my_mapping))
#' }
create_box_use_statement <- function(pkg_function_mapping) {
  # Remove "unknown"
  pkg_function_mapping <- pkg_function_mapping[!names(pkg_function_mapping) %in% "unknown"]
  if (length(pkg_function_mapping) == 0) {
    return("box::use()")
  }

  # Sort packages alphabetically (case-insensitive)
  package_names <- sort(names(pkg_function_mapping), decreasing = FALSE, method = "radix")
  max_length <- max(nchar(package_names))
  # Ensure alignment at column 20 or greater
  bracket_col <- max(max_length + 2, 10)

  # Helper to wrap invalid identifiers in backticks
  format_fun <- function(fn) {
    if (grepl("^[A-Za-z.][A-Za-z0-9_.]*$", fn)) {
      fn
    } else {
      sprintf("`%s`", fn)
    }
  }

  lines <- c("box::use(")
  for (i in seq_along(package_names)) {
    pkg <- package_names[i]
    functions <- unique(pkg_function_mapping[[pkg]])
    functions <- functions[order(tolower(functions))]
    formatted_functions <- sapply(functions, format_fun)
    functions_str <- paste(formatted_functions, collapse = ", ")
    padded_pkg <- sprintf("%-*s", bracket_col, pkg)
    prefix <- if (i == 1) "  " else "  ,"
    lines <- c(lines, sprintf("%s%s[%s]", prefix, padded_pkg, functions_str))
  }
  lines <- c(lines, ")")

  paste(lines, collapse = "\n")
}


#' Replace box::use() Mappings in Text
#'
#' Locates and replaces `box::use(...)` statements that do not contain any slashes
#' (i.e., "pure mapping blocks") with a given replacement string. If none are found,
#' attempts to insert the replacement at a suitable place in the code (e.g., above
#' an `if (interactive())` block or at the top).
#'
#' @param script_text The original script as a single character string.
#' @param replacement_text The text to replace each matched `box::use(...)` block with.
#'
#' @return A character string containing the updated script.
#' @noRd
#'
#' @examples
#' \dontrun{
#' old_text <- "
#' box::use(
#'   pkgA[some_func],
#'   pkgB[other_func]
#' )
#' print('Hello!')
#' "
#' new_text <- replace_box_use_mappings_in_text(
#'   old_text, "box::use(pkgC[new_func])"
#' )
#' cat(new_text)
#' }
replace_box_use_mappings_in_text <- function(script_text, replacement_text) {
  # Regex capturing from 'box::use(' until the matching ')' (ensuring a newline or EOF after ')')
  pattern <- "(?s)box::use\\s*\\(.*?\\)\\s*"

  replacement_text <- paste0(replacement_text,"\n")
  # Work with the script after removing comments
  script_no_comments <- remove_comments(script_text)

  matches <- regmatches(script_no_comments, gregexpr(pattern, script_no_comments, perl = TRUE))[[1]]
  matches_with_comment <- regmatches(script_text, gregexpr(pattern, script_text, perl = TRUE))[[1]]

  # If no matches found, insert replacement_text in a suitable position
  if (length(matches) == 0) {
    # If an 'if (interactive())' block exists, insert above it
    if (grepl("if\\s*\\(\\s*interactive\\(\\)\\s*\\{", script_text, perl = TRUE)) {
      return(sub("\n", paste0("\n", replacement_text), script_text))
    }
    # Otherwise, prepend
    return(paste(replacement_text, script_text, sep = "\n\n"))
  }
  # For each matched block, check if it is a pure mapping (no "/")
  for (i in seq_along(matches)) {
    # Remove comment lines and whitespace in that block
    cleaned_block <- gsub("^\\s*#.*$", "", matches[i], perl = TRUE)
    cleaned_block <- gsub("\\s+", "", cleaned_block, perl = TRUE)
    # If no "/" is present, treat it as a pure mapping
    if (!grepl("/", cleaned_block, fixed = TRUE)) {
      script_text <- sub(matches_with_comment[i], replacement_text, script_text, fixed = TRUE)
    }
  }

  script_text
}


#' Uses help.search() to Assign Best Package for a Function
#'
#' Uses \code{help.search()} to find possible packages for a given function name.
#' Returns \code{NA_character_} if too many different suggestions are found or
#' if no results are found. If multiple matches exist, picks the first exported
#' or highest-score candidate.
#'
#' @param function_name Character string for which you want to look up its package.
#' @return The name of the package as a character string, or \code{NA_character_}
#'   if not found or if results are ambiguous.
#' @noRd
#'
#' @examples
#' \dontrun{
#' package_for_mean <- find_package_for_function("mean")
#' package_for_unknown <- find_package_for_function("unknownFunc")
#' }
find_package_for_function <- function(function_name) {
  # Only ignore the exact function name "ns" in lowercase
  if (function_name == "ns") {
    return(NA_character_)
  }

  hs <- help.search(function_name, fields = "alias")
  if (is.null(hs$matches) || nrow(hs$matches) == 0) {
    return(NA_character_)
  }

  exact_alias_matches <- hs$matches[hs$matches$Name == function_name, , drop = FALSE]
  candidates <- if (nrow(exact_alias_matches) > 0) exact_alias_matches else hs$matches

  if (length(unique(candidates$Package)) > 10) {
    return(NA_character_)
  }

  candidate_packages <- unique(candidates$Package)
  exported_in_candidates <- candidate_packages[sapply(candidate_packages, function(pkg) {
    if (pkg %in% installed.packages()[, "Package"]) {
      exports <- tryCatch(getNamespaceExports(pkg), error = function(e) NA_character_)
      return(function_name %in% exports)
    } else {
      return(FALSE)
    }
  })]

  if (length(exported_in_candidates) > 0) {
    return(exported_in_candidates[1])
  } else {
    return(NA_character_)
  }
}


#' Merge Duplicate Functions Using Scores
#'
#' If a function appears under multiple packages in the final mapping, this function
#' resolves duplicates by using \code{\link{find_package_for_function}} to determine
#' the best package based on help-search Score. If that fails, it falls back to
#' picking the first alphabetical package.
#'
#' @param package_mapping A named list: packages -> character vectors of function names.
#' @return A new named list mapping each function to a single best package.
#' @noRd
#'
#' @examples
#' \dontrun{
#' mapping <- list(
#'   pkgA = c("some_func", "dup_func"),
#'   pkgB = c("another_func", "dup_func")
#' )
#' merged <- merge_function_mappings_by_score(mapping)
#' merged
#' }
merge_function_mappings_by_score <- function(mapping) {
  # Erstelle eine Umkehrabbildung: Funktion -> Vektor aller Pakete, in denen sie vorkommt
  fn_candidates <- list()
  for (pkg in names(mapping)) {
    for (fn in mapping[[pkg]]) {
      fn_candidates[[fn]] <- unique(c(fn_candidates[[fn]], pkg))
    }
  }

  # Manuelle Regeln fuer bekannte Duplikate
  tie_breaker <- function(fn, candidates) {
    if (fn == "%>%") {
      # Bevorzuge magrittr als Quelle fuer den Pipe-Operator
      if ("magrittr" %in% candidates) {
        return("magrittr")
      }
    }
    if (fn == "layout") {
      # Bevorzuge plotly als Quelle fuer layout, falls vorhanden
      if ("plotly" %in% candidates) {
        return("plotly")
      }
    }
    # Fallback: alphabetisch (case-insensitive)
    return(sort(candidates, decreasing = FALSE)[1])
  }

  resolved <- list()
  for (fn in names(fn_candidates)) {
    resolved[[fn]] <- tie_breaker(fn, fn_candidates[[fn]])
  }

  # Erstelle das neue Mapping: Paket -> Funktionen
  new_mapping <- list()
  for (fn in names(resolved)) {
    pkg <- resolved[[fn]]
    new_mapping[[pkg]] <- unique(c(new_mapping[[pkg]], fn))
  }

  return(new_mapping)
}




#' Launch a Shiny Demo (Optional)
#'
#' Provides a Shiny app to demonstrate how an R script might be updated via
#' \code{update_box_use_statements_in_script}. This is primarily for interactive
#' use, allowing users to paste in code and see the updated version.
#'
#' @param sample_script A character vector representing lines of an R script.
#' @noRd
app_demo <- function(sample_script){
  box::use(
    bslib               [page_fluid, bs_theme, card, card_header, card_body]
    ,shiny               [HTML, p, fluidRow, column, actionButton, icon, br, eventReactive, observeEvent, shinyApp]
    ,shinyAce            [aceEditor, updateAceEditor]
  )

  # Define UI
  ui <- page_fluid(
    theme = bs_theme(bootswatch = "flatly", primary = "#007BFF"),

    tags$style(HTML("
    .row-equal {
      display: flex;
      flex-wrap: wrap;
    }
    .row-equal [class*='col-'] {
      display: flex;
      flex-direction: column;
    }
    .row-equal .card {
      flex: 1 1 auto;
      margin-bottom: 20px;
      box-shadow: 0 0 8px rgba(0,0,0,0.1);
      border-radius: 6px;
      background-color: #fff;
    }
    .editor-header {
      font-weight: 600;
      font-size: 1.1rem;
      border-bottom: 1px solid #ddd;
      padding-bottom: 10px;
      margin-bottom: 10px;
    }
    .editor-body {
      padding: 0;
    }
    .ace_editor {
      border: 1px solid #ddd !important;
      border-radius: 4px;
      min-height: 500px !important;
      width: 100% !important;
    }
    .btn-update {
      width: 100%;
      font-size: 1rem;
      font-weight: 500;
      margin-top: 10px;
    }
    .btn-copy {
      margin-top: 10px;
      float: right;
    }
    .instructions {
      margin-bottom: 0;
      font-size: 0.95rem;
    }
  ")),

    tags$script(HTML("
    Shiny.addCustomMessageHandler('copyToClipboard', function(message) {
      var editor = ace.edit(message.editorId);
      var text = editor.getValue();
      var textarea = document.createElement('textarea');
      textarea.value = text;
      document.body.appendChild(textarea);
      textarea.select();
      try {
        document.execCommand('copy');
        Shiny.setInputValue('copyStatus', 'Copied to clipboard!', {priority: 'event'});
      } catch (err) {
        Shiny.setInputValue('copyStatus', 'Copy failed!', {priority: 'event'});
      }
      document.body.removeChild(textarea);
    });
  ")),

    card(
      class = "p-3",
      card_header(tags$div(class = "editor-header", "Interactive Demo: update_box_use_statements_in_script")),
      card_body(
        p(class = "instructions",
          "Paste or edit your R script on the left, then click 'Update box::use()' below.
           The updated script will appear on the right.
           You can also copy the updated code to your clipboard with one click.")
      )
    ),

    fluidRow(class = "row-equal",
             column(width = 6,
                    card(
                      card_header(tags$div(class = "editor-header", "Original Script")),
                      card_body(
                        aceEditor(
                          outputId = "script",
                          value    = sample_script,
                          mode     = "r",
                          theme    = "textmate",
                          fontSize = 14,
                          height   = "500px"
                        )
                      )
                    )
             ),
             column(width = 6,
                    card(
                      card_header(tags$div(class = "editor-header", "Updated Script")),
                      card_body(
                        aceEditor(
                          outputId = "updatedScript",
                          value    = "",
                          mode     = "r",
                          theme    = "textmate",
                          readOnly = TRUE,
                          fontSize = 14,
                          height   = "500px"
                        ),
                        actionButton("copy", "Copy to Clipboard", icon = icon("clipboard"), class = "btn-copy btn-secondary")
                      )
                    )
             )
    ),

    actionButton("update", "Update box::use()", icon = icon("sync"), class = "btn-update btn-primary"),
    br(),
    textOutput("copyStatus")
  )

  server <- function(input, output, session) {
    updated <- eventReactive(input$update, {
      tmp <- tempfile(fileext = ".R")
      writeLines(input$script, tmp)
      result <- update_box_use_statements_in_script(tmp, output.text = TRUE)
      unlink(tmp)
      result
    })

    observeEvent(updated(), {
      updateAceEditor(session, "updatedScript", value = updated())
    })

    # Copy updated code to clipboard
    observeEvent(input$copy, {
      session$sendCustomMessage("copyToClipboard", list(editorId = "updatedScript"))
    })

    observeEvent(input$copyStatus, {
      output$copyStatus <- renderText(input$copyStatus)
    })
  }

  shinyApp(ui, server)
}


#' Update box::use() Statements in an R Script
#'
#' Reads an R script from a file (or active RStudio document if none is provided),
#' analyzes external functions, and generates a unified `box::use()` statement.
#' Replaces any existing pure mapping blocks or inserts a new one if necessary.
#'
#' @param file_path A character string specifying the path to an R script. If missing,
#'   tries to retrieve from the active RStudio document.
#' @param output.text Logical. If TRUE, return the updated script text; otherwise,
#'   print a success message.
#' @param app Logical. If TRUE, launches a Shiny demonstration using \code{app_demo()}
#'   instead of modifying the file on disk.
#'
#' @return A character string containing the updated script, or a Shiny app if
#'   \code{app=TRUE}.
#' @export
#'
#' @examples
#' \dontrun{
#' # 1) Update a script by file path
#' updated_script <- update_box_use_statements_in_script("R/get_data.R", output.text = TRUE)
#' cat(updated_script)
#'
#' # 2) Use the active RStudio document
#' update_box_use_statements_in_script()
#'
#' # 3) Launch the demo app
#' update_box_use_statements_in_script(app = TRUE)
#' }
update_box_use_statements_in_script <- function(file_path, output.text = FALSE, app = FALSE) {

  # 1. Possibly retrieve file path from RStudio
  if (missing(file_path)) {
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      active_doc <- rstudioapi::getActiveDocumentContext()
      file_path <- active_doc$path
      if (file_path == "") {
        stop("The active editor does not point to a saved file!")
      }
    } else {
      stop("No file path provided and rstudioapi is not available!")
    }
  }

  script_lines <- readLines(file_path, warn = FALSE)
  # 2. If app=TRUE, run the Shiny demonstration
  if (app) {
    return(app_demo(script_lines))
  }

  # Otherwise, proceed with the standard approach

  # 3. Find the line containing 'if (interactive())'
  interactive_line_idx <- grep("^\\s*if\\s*\\(\\s*interactive\\(\\)", script_lines)

  if (length(interactive_line_idx) == 0) {
    # No interactive block found; process entire script
    full_text <- paste(script_lines, collapse = "\n")
    mapping <- analyze_external_functions_in_script_extended(full_text)
    replacement <- create_box_use_statement(mapping)
    updated_text <- replace_box_use_mappings_in_text(full_text, replacement)
  } else {
    # Split the script before/after if (interactive())
    header_lines <- script_lines[1:(interactive_line_idx[1] - 1)]
    header_text <- paste(header_lines, collapse = "\n")

    mapping_header <- analyze_external_functions_in_script_extended(header_text)
    replacement_header <- create_box_use_statement(mapping_header)
    updated_header <- replace_box_use_mappings_in_text(header_text, replacement_header)

    interactive_first_line <- script_lines[interactive_line_idx[1]]
    interactive_remaining <- if (interactive_line_idx[1] < length(script_lines)) {
      script_lines[(interactive_line_idx[1] + 1):length(script_lines)]
    } else {
      character(0)
    }

    interactive_text <- paste(interactive_remaining, collapse = "\n")
    interactive_text <- sub("\\s*\\}\\s*$", "", interactive_text, perl = TRUE)
    if (grepl("box::use\\s*\\(", interactive_text, perl = TRUE)) {
      mapping_interactive <- analyze_external_functions_in_script_extended(interactive_text)
      replacement_interactive <- create_box_use_statement(mapping_interactive)
      updated_interactive <- replace_box_use_mappings_in_text(interactive_text, replacement_interactive)
      updated_interactive <- paste(interactive_first_line, updated_interactive, sep = "\n")
    } else {
      mapping_interactive <- analyze_external_functions_in_script_extended(interactive_text)
      replacement_interactive <- create_box_use_statement(mapping_interactive)
      updated_interactive <- paste(c(interactive_first_line, replacement_interactive, interactive_remaining), collapse = "\n")
    }
    updated_interactive <- paste0(updated_interactive,"\n}\n")
    updated_text <- paste(
      c(strsplit(updated_header, "\n")[[1]],
        strsplit(updated_interactive, "\n")[[1]]),
      collapse = "\n"
    )
  }

  # If no box::use() block is found, place it at the top
  if (!grepl("box::use\\s*\\(", updated_text, perl = TRUE)) {
    top_mapping <- create_box_use_statement(analyze_external_functions_in_script_extended(updated_text))
    updated_text <- paste(top_mapping, updated_text, sep = "\n\n")
  }

  # 4. Write the updated script back to disk
  writeLines(updated_text, file_path)

  # Return updated text or a success message
  if (output.text) {
    updated_text
  } else {
    "Script updated successfully. If you need to revert the changes, please use your editor's undo (Ctrl+Z)."
  }
}


