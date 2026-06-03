# R CMD check hygiene for box-based and gadget-oriented code paths.

#' @importFrom stats na.omit setNames
#' @importFrom utils capture.output find flush.console head help.search installed.packages modifyList tail
#' @import glue logger magrittr miniUI shinyAce shinyjqui tibble
#' @noRd
NULL

if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    "aceEditor",
    "bslib",
    "dependency",
    "dir_exists",
    "dir_ls",
    "disable",
    "enable",
    "file_exists",
    "from",
    "fs",
    "gadgetTitleBar",
    "jsonlite",
    "miniContentPanel",
    "miniPage",
    "miniTitleBarButton",
    "miniUI",
    "navigateToFile",
    "path",
    "path_dir",
    "path_file",
    "path_rel",
    "rmarkdown",
    "roxygen2",
    "roxygenise",
    "rstudioapi",
    "shiny",
    "shinyAce",
    "shinyjs",
    "stats",
    "stringr",
    "str_count",
    "str_match",
    "to",
    "toJSON",
    "toggleState",
    "updateAceEditor",
    "useShinyjs",
    "utils"
  ))
}
