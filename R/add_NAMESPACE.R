#' Add Namespace
#'
#' If you have box::use() in your R Scripts, better use add_NAMESPACE instead of
#' roxygen2::roxygenise().
#'
#' @returns Add a NAMESPACE File into your Package
#' @export
#'
#' @examples
#' \dontrun{
#'  add_NAMESPACE()
#' }
add_NAMESPACE <- function() {
  roxygen2::roxygenise(
    load    = "source",
    roclets = c("rd", "namespace"),
    clean   = TRUE
  )
}
