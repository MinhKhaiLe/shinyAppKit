# desc.R
#
# DESCRIPTION is the build contract.
# This file owns: dependency verification + temporary dependency rewrites.

#' Fail fast if Imports/Depends are missing
#'
#' @param desc_file Character scalar. DESCRIPTION path.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_fail_if_missing_imports <- function(desc_file) {
  deps <- desc::description$new(desc_file)$get_deps()
  imports <- deps$package[deps$type %in% c("Imports", "Depends")]
  imports <- setdiff(imports, c("R", rownames(utils::installed.packages(priority = "base"))))

  missing <- imports[!vapply(imports, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Missing Imports/Depends (install them first): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

#' Packages ignored by sandbox Import reconciliation
#'
#' @param desc_file Character scalar. DESCRIPTION path.
#' @param pkg Character scalar. Current package name.
#' @return Character vector of package names.
#' @keywords internal
#' @noRd
#' @export
.build_reconcile_ignore_packages <- function(desc_file, pkg) {
  deps <- desc::description$new(desc_file)$get_deps()
  enhances <- deps$package[deps$type == "Enhances"]

  unique(c(
    pkg,
    enhances,
    # Template-only browser smoke tests are generated for apps, not required
    # by the framework package itself during documentation builds.
    "shinytest2"
  ))
}

#' Drop a package from DESCRIPTION Imports (sandbox only)
#'
#' @param desc_file Character scalar. DESCRIPTION path.
#' @param pkg Character scalar. Package name.
#' @return Invisibly `NULL`.
#' @keywords internal
#' @noRd
#' @export
.build_desc_drop_import <- function(desc_file, pkg) {
  d <- desc::desc(file = desc_file)
  deps <- d$get_deps()

  is_import <- deps$type == "Imports"
  has_pkg <- deps$package == pkg

  if (any(is_import & has_pkg)) {
    d$del_dep(pkg, type = "Imports")
    d$write(file = desc_file)
  }

  invisible(NULL)
}

#' Ensure a package is present in DESCRIPTION Imports (sandbox only)
#'
#' @param desc_file Character scalar. DESCRIPTION path.
#' @param pkg Character scalar. Package name.
#' @param pin_installed Logical. If TRUE, pin `>= installed_version` when available.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
#' @export
.build_desc_ensure_import <- function(desc_file, pkg, pin_installed = TRUE) {
  d <- desc::desc(file = desc_file)
  deps <- d$get_deps()

  already <- deps$package[deps$type %in% c("Imports", "Depends", "Suggests", "LinkingTo")]
  if (pkg %in% already) return(invisible(TRUE))

  ver <- NA_character_
  if (isTRUE(pin_installed)) {
    ip <- utils::installed.packages()
    if (pkg %in% rownames(ip)) ver <- ip[pkg, "Version"]
  }

  if (!is.na(ver) && nzchar(ver)) {
    d$set_dep(pkg, type = "Imports", version = paste0(">= ", ver))
  } else {
    d$set_dep(pkg, type = "Imports")
  }

  d$write(file = desc_file)
  invisible(TRUE)
}
