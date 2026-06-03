#' Print contents of directories in a tree-like format
#'
#' Print the structure of directories in a tree-like format, optionally
#' formatted for RMarkdown or the console.
#'
#' @param root The path to the directory to be scanned.
#' @param app_name The name of the app or project to be displayed at the top of the output.
#' @param output_type_rmd Logical. If TRUE, formats the output for RMarkdown. If FALSE, formats it for the console.
#'
#' @return NULL. The function outputs the directory tree structure.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   show_dir_tree(app_name = "MyApp", output_type_rmd = TRUE)
#' }
show_dir_tree <- function(app_name = "appTemplate", output_type_rmd = FALSE, root = getwd()) {
  # List files recursively, ignoring "renv" and ".Rproj" files
  items <- list.files(root, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  items <- items[!grepl("renv|\\.Rproj$", items)]

  # Remove the root path from listed items to get relative paths
  file_paths <- gsub(root, replacement = "", items)

  # Create a nested structure from the file paths
  nested_file_structure <- create_full_structure(file_paths)

  # Output app/project name and the directory structure
  cat(app_name, "\n\n")
  print_tree_without_last(nested_file_structure, output_type_rmd = output_type_rmd)
}


#' Print the nested list to the console or RMarkdown with colors
#'
#' This function outputs the structure of a nested list in a tree format,
#' with color-coded file types and abbreviated contents for "docs" and "man" directories.
#'
#' @param nested_list A nested list representing the directory structure.
#' @param output_type_rmd Logical. If TRUE, formats the output for RMarkdown. If FALSE, for the console.
#' @param prefix Internal use only, used for tree representation.
#'
#' @return NULL. Outputs the directory structure.
#' @noRd
print_tree_without_last <- function(nested_list, prefix = "", output_type_rmd = FALSE) {
  # Set up color coding for console and RMarkdown
  if (!output_type_rmd) {
    green <- "\033[32m"  # .R files
    red <- "\033[31m"    # .Rd files
    blue <- "\033[34m"   # directories
    reset <- "\033[0m"
    line_break <- "\n"
    space <- "    "
  } else {
    green <- '<span style="color:green;">'
    red <- '<span style="color:red;">'
    blue <- '<span style="color:blue;">'
    reset <- '</span>'
    line_break <- "<br>"
    space <- "&nbsp;&nbsp;&nbsp;&nbsp;"
  }

  elements <- names(nested_list)
  n <- length(elements)

  for (i in seq_along(elements)) {
    element <- elements[i]
    is_last <- (i == n)
    connector <- if (is_last) "+-- " else "+-- "

    if (element == "docs" && is.list(nested_list[[element]])) {
      cat(prefix, connector, blue, element, reset, line_break, sep = "")
      cat(prefix, space, "+-- ...", line_break, sep = "")
    } else if (element == "man" && is.list(nested_list[[element]])) {
      cat(prefix, connector, blue, element, reset, line_break, sep = "")
      cat(prefix, space, "+-- ...", line_break, sep = "")
    } else if (is.list(nested_list[[element]])) {
      cat(prefix, connector, blue, element, reset, line_break, sep = "")
    } else if (grepl("\\.R$", element)) {
      cat(prefix, connector, green, element, reset, line_break, sep = "")
    } else if (grepl("\\.Rd$|\\.png$|\\.svg$", element)) {
      cat(prefix, connector, red, element, reset, line_break, sep = "")
    } else {
      cat(prefix, connector, element, line_break, sep = "")
    }

    if (is.list(nested_list[[element]]) && element != "docs" && element != "man") {
      new_prefix <- if (is_last) paste0(prefix, space) else paste0(prefix, "|", space)
      print_tree_without_last(nested_list[[element]], new_prefix, output_type_rmd)
    }
  }
}

#' Create the full structure from file paths
#'
#' Converts a list of file paths into a nested list representing the directory structure.
#'
#' @param paths A vector of file paths.
#' @return A nested list representing the directory structure.
#' @noRd
create_full_structure <- function(paths) {
  box::use( utils [modifyList])
  nested_list <- list()
  for (path in paths) {
    parts <- unlist(strsplit(path, "/"))[-1]
    nested_list <- modifyList(nested_list, create_nested_list(parts))
  }
  nested_list
}

#' Create a nested list from path components
#'
#' This function takes a list of path components and creates a nested list.
#'
#' @param path_parts A vector of path components.
#' @return A nested list representing the path components.
#' @noRd
create_nested_list <- function(path_parts) {
  if (length(path_parts) == 0) return(NULL)

  current_part <- path_parts[1]
  remaining_parts <- path_parts[-1]

  nested_list <- list()
  if (length(remaining_parts) > 0) {
    nested_list[[current_part]] <- create_nested_list(remaining_parts)
  } else {
    nested_list[[current_part]] <- path_parts[1]
  }

  nested_list
}
