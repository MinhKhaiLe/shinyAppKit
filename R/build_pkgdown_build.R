# pkgdown_build.R
#
# Build site with controlled verbosity.

#' Run pkgdown build with controlled verbosity
#'
#' Verbosity policy
#' - `"full"`: show pkgdown output as-is.
#' - `"stage"`: suppress chatter, but print a warning summary at the end.
#' - `"quiet"`: suppress everything (output, messages, warnings).
#'
#' @param verbose Character scalar. `"stage"`, `"full"`, or `"quiet"`.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_pkgdown_build <- function(verbose = c("stage", "full", "quiet")) {
  verbose <- match.arg(verbose)

  if (identical(verbose, "full")) {
    pkgdown::build_site(install = FALSE, examples = FALSE)
    return(invisible(TRUE))
  }

  stdout_lines <- character(0)

  run <- function() {
    pkgdown::build_site(install = FALSE, examples = FALSE)
    invisible(TRUE)
  }

  if (identical(verbose, "quiet")) {
    suppressWarnings(suppressMessages(
      capture.output(run(), type = "output")
    ))
    return(invisible(TRUE))
  }

  warn_msgs <- character(0)

  stdout_lines <- suppressMessages(
    capture.output(
      withCallingHandlers(
        run(),
        warning = function(w) {
          warn_msgs <<- c(warn_msgs, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      type = "output"
    )
  )

  pandoc_warn <- grep("\\[WARNING\\]|^Warning:", stdout_lines, value = TRUE)

  warn_all <- unique(c(warn_msgs, pandoc_warn))
  if (length(warn_all)) {
    message("pkgdown warnings:")
    message(paste0("  ", warn_all, collapse = "\n"))
  }

  invisible(TRUE)
}
