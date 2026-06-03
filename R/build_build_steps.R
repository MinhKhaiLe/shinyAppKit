# build_steps.R
#
# Internal build step runner and small build-time utilities.
#
# This file is intentionally "boring". A deterministic UX beats cleverness.

#' Run a build step with deterministic CLI UX
#'
#' Mental model
#' - A step is a pure unit of work with a label.
#' - The runner owns stdout/stderr policy.
#' - Stages are the only user-visible contract.
#'
#' Verbosity policy
#' - `"full"`  prints everything from the step.
#' - `"stage"` suppresses messages/output, prints a compact summary.
#' - `"quiet"` suppresses everything except errors.
#'
#' @param i Integer scalar. Step index (1-based).
#' @param n Integer scalar. Total number of steps.
#' @param label Character scalar.
#' @param fn Function. No-arg function executing the step.
#' @param verbose Character scalar. `"stage"`, `"full"`, or `"quiet"`.
#' @return Return value of `fn()`.
#' @keywords internal
#' @noRd
#' @export
.build_step <- function(i, n, label, fn, verbose = c("stage", "full", "quiet")) {
  verbose <- match.arg(verbose)
  stopifnot(is.function(fn), length(formals(fn)) == 0L)

  prefix <- sprintf("[%d/%d] ", as.integer(i), as.integer(n))
  start  <- Sys.time()

  if (!identical(verbose, "quiet")) {
    cat(prefix, label, " ... ", sep = "")
    flush.console()
  }

  run_full <- function() {
    tryCatch(
      fn(),
      error = function(e) {
        if (!identical(verbose, "quiet")) cat("x\n", sep = "")
        stop(e)
      }
    )
  }

  if (identical(verbose, "full")) {
    out <- run_full()
    elapsed <- round(as.numeric(difftime(Sys.time(), start, units = "secs")), 2)
    if (!identical(verbose, "quiet")) cat(sprintf("OK (%.2fs)\n", elapsed))
    return(out)
  }

  log_messages <- character(0)
  log_warnings <- character(0)

  out <- tryCatch(
    capture.output(
      withCallingHandlers(
        suppressMessages(fn()),
        message = function(m) {
          log_messages <<- c(log_messages, conditionMessage(m))
          invokeRestart("muffleMessage")
        },
        warning = function(w) {
          log_warnings <<- c(log_warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      type = "output"
    ),
    error = function(e) {
      if (!identical(verbose, "quiet")) {
        cat("x\n", sep = "")
        if (length(log_messages) || length(log_warnings)) {
          cat("- last output -\n", sep = "")
          tail_out <- utils::tail(c(log_messages, paste0("WARNING: ", log_warnings)), 20)
          cat(paste0("  ", tail_out, collapse = "\n"), "\n", sep = "")
        }
      }
      stop(e)
    }
  )

  elapsed <- round(as.numeric(difftime(Sys.time(), start, units = "secs")), 2)

  if (!identical(verbose, "quiet")) {
    suppressed <- length(log_messages)
    if (suppressed > 0L) {
      cat(sprintf("OK (%.2fs, %d messages suppressed)\n", elapsed, suppressed))
    } else {
      cat(sprintf("OK (%.2fs)\n", elapsed))
    }

    if (length(log_warnings)) {
      cat("  warnings:\n", sep = "")
      w <- unique(log_warnings)
      w <- utils::head(w, 10)
      cat(paste0("  - ", w, collapse = "\n"), "\n", sep = "")
    }
  }

  invisible(out)
}

#' Require a namespace (build-time dependency)
#'
#' @param pkg Character scalar. Package name.
#' @return Invisibly `TRUE`. Errors if missing.
#' @keywords internal
#' @noRd
#' @export
.build_require <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Missing package: '", pkg, "'. Install it in your build library.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Assert a file exists
#'
#' @param path Character scalar. File path.
#' @param msg Character scalar. Error message prefix.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_assert_file <- function(path, msg) {
  if (!file.exists(path)) stop(msg, " Path: ", path, call. = FALSE)
  invisible(TRUE)
}

#' Assert a directory exists or can be created
#'
#' @param path Character scalar. Directory path.
#' @param msg Character scalar. Error message prefix.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_assert_dir <- function(path, msg) {
  if (dir.exists(path)) return(invisible(TRUE))
  ok <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!ok) stop(msg, " Path: ", path, call. = FALSE)
  invisible(TRUE)
}
