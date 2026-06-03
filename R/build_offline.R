# offline.R
#
# Pkgdown has a global "internet" switch. We set it and restore it.

#' Enforce offline pkgdown build
#'
#' Design rules
#' - Offline is a build contract, not an optimization.
#' - Always restore the previous option on exit.
#'
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_offline_guard <- function() {
  old <- getOption("pkgdown.internet")
  on.exit(options(pkgdown.internet = old), add = TRUE)
  options(pkgdown.internet = FALSE)
  invisible(TRUE)
}

#' Additional "no internet" guards
#'
#' This is a placeholder for stricter environments (CI / intranet build boxes).
#' Keep it minimal and explicit.
#'
#' Suggestions
#' - set `R_LIBS_SITE`/`R_LIBS_USER` restrictions externally
#' - run builds without git credentials
#'
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_no_internet_guards <- function() {
  invisible(TRUE)
}
