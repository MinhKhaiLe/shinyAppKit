# R/document_module/spec.R
# _____________________________________________________________________________
# Spec engine for module.spec.yml
#
# Mental model.
# . Canonical schema + reconcile.
# . Tool-owned fields: identity.name, since/last_reviewed (rules), ops.dependencies.
# . Author-owned fields: owner/domain/maturity/outcome/contract/permissions.
# _____________________________________________________________________________

box::use(
  yaml = yaml
)
#' Read module spec (normalized)
#' @param module_dir Character scalar.
#' @return Spec list (normalized).
#' @keywords internal
#' @export
read_module_spec <- function(module_dir) {
  assert_scalar_chr(module_dir, "module_dir")
  spec_path <- file.path(normalizePath(module_dir), "module.spec.yml")
  spec <- read_yaml_safe(spec_path) %||% list()
  spec <- spec_normalize_types(spec)
  spec
}

#' Reconcile module.spec.yml (update or overwrite)
#'
#' @param module_dir Character scalar.
#' @param action `"update"` or `"overwrite"`.
#' @param touch_last_reviewed Logical.
#' @param preserve_author_fields Logical (overwrite only).
#' @param verbose Logical.
#' @return Invisibly returns reconciled spec.
#' @keywords internal
#' @export
reconcile_module_spec <- function(module_dir,
                                  action = c("update", "overwrite"),
                                  touch_last_reviewed = TRUE,
                                  preserve_author_fields = TRUE,
                                  verbose = FALSE) {
  assert_scalar_chr(module_dir, "module_dir")
  action <- match.arg(action)

  module_dir_abs <- normalizePath(module_dir, winslash = "/", mustWork = TRUE)
  spec_path <- file.path(module_dir_abs, "module.spec.yml")

  old <- if (file.exists(spec_path)) {
    x <- read_yaml_safe(spec_path)

    # If parsing produced NULL (e.g. empty file), normalize to list().
    if (is.null(x)) list() else x
  } else {
    NULL
  }
  canonical <- spec_canonical_defaults(today = format(Sys.Date(), "%Y-%m-%d"))
  derived <- derive_tool_owned_fields(module_dir_abs)

  if (identical(action, "overwrite")) {
    spec <- apply_tool_owned(canonical, derived, touch_last_reviewed)
    if (isTRUE(preserve_author_fields) && !is.null(old)) {
      spec <- preserve_author_owned(spec, spec_normalize_types(old))
    }
    yaml::write_yaml(spec, spec_path)
    if (isTRUE(verbose)) message("Spec reconciled (overwrite): ", spec_path)
    return(invisible(spec))
  }

  if (is.null(old)) {
    spec <- apply_tool_owned(canonical, derived, touch_last_reviewed)
    yaml::write_yaml(spec, spec_path)
    if (isTRUE(verbose)) message("Spec created (update-as-create): ", spec_path)
    return(invisible(spec))
  }

  spec <- spec_repair_structure(spec_normalize_types(old), canonical)
  spec <- apply_tool_owned(spec, derived, touch_last_reviewed)
  yaml::write_yaml(spec, spec_path)

  if (isTRUE(verbose)) message("Spec reconciled (update): ", spec_path)
  invisible(spec)
}

#' Validate spec (hard gates)
#' @noRd
validate_module_spec_or_fail <- function(spec, module_slug) {
  id <- spec$identity %||% list()
  purpose <- spec$purpose %||% list()

  allowed <- c("experimental", "beta", "stable", "deprecated")
  maturity <- id$maturity %||% ""

  if (!nzchar(id$owner %||% ""))   stop("Spec gate failed: identity.owner must be set (module: ", module_slug, ").", call. = FALSE)
  if (!nzchar(id$domain %||% ""))  stop("Spec gate failed: identity.domain must be set (module: ", module_slug, ").", call. = FALSE)
  if (!nzchar(maturity) || !(maturity %in% allowed)) {
    stop("Spec gate failed: identity.maturity must be one of {", paste(allowed, collapse = ", "), "} (module: ", module_slug, ").", call. = FALSE)
  }
  if (!nzchar(purpose$outcome %||% "")) stop("Spec gate failed: purpose.outcome must be set (module: ", module_slug, ").", call. = FALSE)

  invisible(TRUE)
}

# ---- schema -----------------------------------------------------------------

#' Canonical spec defaults (minimal)
#' @noRd
spec_canonical_defaults <- function(today) {
  list(
    identity = list(
      name          = "",
      owner         = "tbd.team",
      domain        = "tbd.domain",
      maturity      = "experimental",
      since         = today,
      last_reviewed = today
    ),
    purpose = list(
      outcome   = "",
      use_cases = list("")
    ),
    contract = list(
      inputs = list(list(
        # Integration API
        name      = "",
        type      = "",
        required  = TRUE,
        default   = NULL,
        reactive  = TRUE,
        semantics = "",

        # Consumer API (optional)
        consumer_name      = NULL,
        consumer_semantics = NULL,
        allowed            = list(),
        shape              = list(),
        notes              = NULL
      )),
      outputs = list(list(
        # Integration API
        name      = "",
        type      = "",
        stability = "stable",
        timing    = "immediate",
        semantics = "",

        # Consumer API (optional)
        consumer_name      = NULL,
        consumer_semantics = NULL,
        allowed            = list(),
        shape              = list(),
        notes              = NULL
      )),
      side_effects = list(""),
      non_goals    = list("")
    ),
    ops = list(
      dependencies = list(internal = list(), external = list()),
      permissions  = list()
    )
  )
}

#' Normalize common YAML type mistakes
#' @noRd
spec_normalize_types <- function(spec) {
  spec <- spec %||% list()

  as_chr_vec <- function(x) {
    if (is.null(x) || length(x) == 0L) return(character(0))
    if (is.character(x)) return(x[nzchar(x)])
    if (is.list(x)) return(unlist(x, use.names = FALSE))
    character(0)
  }
  as_list_chr <- function(x) as.list(as_chr_vec(x))
  as_bool1 <- function(x, default = NA) {
    if (is.logical(x) && length(x) == 1L) return(x)
    if (is.character(x) && length(x) == 1L) {
      y <- tolower(trimws(x))
      if (y %in% c("true", "yes", "y", "1")) return(TRUE)
      if (y %in% c("false", "no", "n", "0")) return(FALSE)
    }
    default
  }

  spec$identity <- spec$identity %||% list()
  spec$purpose  <- spec$purpose  %||% list()
  spec$contract <- spec$contract %||% list()
  spec$ops      <- spec$ops      %||% list()
  spec$ops$dependencies <- spec$ops$dependencies %||% list()

  spec$purpose$use_cases             <- as_list_chr(spec$purpose$use_cases)
  spec$contract$side_effects         <- as_list_chr(spec$contract$side_effects)
  spec$contract$non_goals            <- as_list_chr(spec$contract$non_goals)
  spec$ops$permissions               <- as_list_chr(spec$ops$permissions)
  spec$ops$dependencies$internal     <- as_list_chr(spec$ops$dependencies$internal)
  spec$ops$dependencies$external     <- as_list_chr(spec$ops$dependencies$external)

  if (!is.list(spec$contract$inputs))  spec$contract$inputs  <- list()
  if (!is.list(spec$contract$outputs)) spec$contract$outputs <- list()

  normalize_contract_item <- function(x) {
    x <- x %||% list()

    # Optional consumer fields
    if (!is.null(x$allowed)) x$allowed <- as_list_chr(x$allowed)
    if (!is.null(x$shape))   x$shape   <- as_list_chr(x$shape)

    # Make empty lists explicit for stable YAML
    if (is.null(x$allowed)) x$allowed <- list()
    if (is.null(x$shape))   x$shape   <- list()

    x
  }

  if (length(spec$contract$inputs)) {
    spec$contract$inputs <- lapply(spec$contract$inputs, function(inp) {
      inp <- inp %||% list()
      inp$required <- as_bool1(inp$required, default = inp$required %||% TRUE)
      inp$reactive <- as_bool1(inp$reactive, default = inp$reactive %||% TRUE)
      normalize_contract_item(inp)
    })
  }

  if (length(spec$contract$outputs)) {
    spec$contract$outputs <- lapply(spec$contract$outputs, function(out) {
      out <- out %||% list()
      normalize_contract_item(out)
    })
  }
  spec
}

#' Repair missing keys using canonical defaults (structure only)
#' @noRd
spec_repair_structure <- function(spec, canonical) {
  merge_lists <- function(x, y) {
    if (!is.list(x)) return(y)
    for (nm in names(y)) {
      if (is.null(x[[nm]])) {
        x[[nm]] <- y[[nm]]
      } else if (is.list(y[[nm]]) && is.list(x[[nm]]) && !identical(nm, "inputs") && !identical(nm, "outputs")) {
        x[[nm]] <- merge_lists(x[[nm]], y[[nm]])
      }
    }
    x
  }
  merge_lists(spec, canonical)
}

# ---- tool-owned derivation ---------------------------------------------------

#' Derive tool-owned fields
#' @noRd
derive_tool_owned_fields <- function(module_dir_abs) {
  pkg_root_abs <- find_pkg_root_from(module_dir_abs)
  base_name <- module_base_name(module_dir_abs)

  # # Dependencies from project scanner.
  # if (!exists("reconcile_imports_from_code", mode = "function")) {
  #   stop("reconcile_imports_from_code() not found in scope.", call. = FALSE)
  # }
  #
  scan_paths <- path_rel_if_within(module_dir_abs, pkg_root_abs = pkg_root_abs)

  inv <- shinyAppKit::reconcile_imports_from_code(
    pkg_root   = pkg_root_abs,
    mode       = "detect_all",
    scan_paths = scan_paths
  )

  external <- sort(unique(as.character(inv$packages %||% character(0))))
  internal <- sort(unique(as.character(inv$internal_modules %||% character(0))))

  external <- setdiff(external, "box")
  internal <- filter_internal_paths(internal, project_root_abs = pkg_root_abs, module_dir_abs = module_dir_abs)

  list(identity_name = base_name, deps_internal = internal, deps_external = external)
}

#' Apply tool-owned fields to spec
#' @noRd
apply_tool_owned <- function(spec, derived, touch_last_reviewed) {
  today <- format(Sys.Date(), "%Y-%m-%d")

  spec$identity <- spec$identity %||% list()
  spec$ops <- spec$ops %||% list()
  spec$ops$dependencies <- spec$ops$dependencies %||% list()

  spec$identity$name <- derived$identity_name %||% (spec$identity$name %||% "")
  if (!nzchar(spec$identity$since %||% "")) spec$identity$since <- today
  if (isTRUE(touch_last_reviewed)) spec$identity$last_reviewed <- today

  spec$ops$dependencies$internal <- as.list(derived$deps_internal %||% character(0))
  spec$ops$dependencies$external <- as.list(derived$deps_external %||% character(0))

  spec
}

#' Preserve author-owned fields on overwrite
#' @noRd
preserve_author_owned <- function(new_spec, old_spec) {
  for (k in c("owner", "domain", "maturity")) {
    v <- old_spec$identity[[k]] %||% ""
    if (nzchar(v)) new_spec$identity[[k]] <- v
  }

  if (nzchar(old_spec$purpose$outcome %||% "")) new_spec$purpose$outcome <- old_spec$purpose$outcome
  uc <- unlist(old_spec$purpose$use_cases %||% list(), use.names = FALSE)
  uc <- uc[nzchar(uc)]
  if (length(uc)) new_spec$purpose$use_cases <- as.list(uc)

  for (k in c("inputs", "outputs", "side_effects", "non_goals")) {
    if (!is.null(old_spec$contract[[k]])) new_spec$contract[[k]] <- old_spec$contract[[k]]
  }
  if (!is.null(old_spec$ops$permissions)) new_spec$ops$permissions <- old_spec$ops$permissions

  new_spec
}

#' Filter internal `R/...` paths to module-external only
#' @noRd
filter_internal_paths <- function(internal_rel, project_root_abs, module_dir_abs) {
  internal_rel <- internal_rel[nzchar(internal_rel)]
  if (!length(internal_rel)) return(character(0))

  to_abs <- function(p) normalizePath(file.path(project_root_abs, p), winslash = "/", mustWork = FALSE)
  internal_abs <- vapply(internal_rel, to_abs, character(1))

  looks_internal <- grepl("^R/", internal_rel)
  exists_any <- file.exists(internal_abs) | dir.exists(internal_abs)
  keep <- looks_internal | exists_any

  internal_rel <- internal_rel[keep]
  internal_abs <- internal_abs[keep]

  in_module <- startsWith(internal_abs, paste0(module_dir_abs, "/")) | identical(internal_abs, module_dir_abs)
  sort(unique(internal_rel[!in_module]))
}
