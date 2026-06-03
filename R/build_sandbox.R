# sandbox.R
#
# Sandbox is a temporary build workspace, never the repo.
# This file owns: sandbox creation + cleanup hooks.

#' Create a sandbox copy of the project
#'
#' Policy
#' - Sandbox is build-owned.
#' - Drop `_pkgdown.yml` so we always generate it inside the sandbox.
#' - Drop `docs/` because it is build output.
#'
#' @param path Character scalar. Project root.
#' @param pkg Character scalar. Package name (used for sandbox folder name).
#' @return Character scalar. Sandbox path.
#' @keywords internal
#' @noRd
#' @export
.build_create_sandbox <- function(path, pkg) {
  sandbox <- file.path(tempdir(), paste0("build-", pkg))
  if (dir.exists(sandbox)) unlink(sandbox, recursive = TRUE, force = TRUE)
  dir.create(sandbox, recursive = TRUE, showWarnings = FALSE)

  all <- list.files(path, all.files = TRUE, no.. = TRUE, full.names = TRUE)

  drop_names <- c(".git", "docs", ".Rproj.user", "_pkgdown.yml")
  all <- all[!basename(all) %in% drop_names]

  ok <- file.copy(all, sandbox, recursive = TRUE)
  if (any(!ok)) stop("Sandbox copy failed for some files.", call. = FALSE)

  sandbox
}

# ------------------------------------------------------------------------------
# Cleanup hooks
# ------------------------------------------------------------------------------

#' Create a cleanup stack
#'
#' Mental model
#' - A cleanup stack is an environment holding LIFO cleanup handlers.
#' - Every build step may register cleanups.
#' - Cleanup runs exactly once (idempotent guard).
#'
#' @return An environment representing the cleanup stack.
#' @keywords internal
#' @noRd
#' @export
.build_cleanup_stack <- function() {
  e <- new.env(parent = emptyenv())
  e$handlers <- list()
  e$ran <- FALSE
  e
}

#' Register a cleanup handler (LIFO)
#'
#' @param stack Cleanup stack from `.build_cleanup_stack()`.
#' @param fn Function with no arguments.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_cleanup_add <- function(stack, fn) {
  stopifnot(is.environment(stack), is.function(fn), length(formals(fn)) == 0L)
  stack$handlers <- c(list(fn), stack$handlers)
  invisible(TRUE)
}

#' Run cleanup handlers (best effort)
#'
#' @param stack Cleanup stack from `.build_cleanup_stack()`.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_cleanup_run <- function(stack) {
  stopifnot(is.environment(stack))
  if (isTRUE(stack$ran)) return(invisible(TRUE))
  stack$ran <- TRUE

  for (fn in stack$handlers) {
    tryCatch(fn(), error = function(e) NULL)
  }
  invisible(TRUE)
}
