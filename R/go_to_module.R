#' Jump to Module under Cursor
#'
#' This RStudio Addin reads the current line in the active editor,
#' searches for a box::use() reference with a file path like R/modules/xyz,
#' and opens the corresponding .R file in a new tab.
#'
#' Works best when the cursor is on a box::use() line.
#'
#' @return NULL (side-effect only)
#' @noRd
#'
#' @examples
#' # Place cursor on a line like:
#' # box::use(foo = R/modules/my_mod)
#' # Then run:
#' go_to_module()
go_to_module <- function() {
  if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
    stop("RStudio API is not available.")
  }

  context <- rstudioapi::getActiveDocumentContext()
  cursor_row <- context$selection[[1]]$range$start[["row"]]
  line <- context$contents[[cursor_row]]

  # Find the first R/xxx/yyy path
  mod_match <- regmatches(line, regexpr("R/[a-zA-Z0-9_/]+", line))

  if (length(mod_match) == 0 || !nzchar(mod_match)) {
    message("No module path found in current line.")
    return(invisible(NULL))
  }

  path <- paste0(mod_match, ".R")

  if (!file.exists(path)) {
    message("Module file not found: ", path)
    return(invisible(NULL))
  }

  rstudioapi::navigateToFile(path)
  invisible(NULL)
}
