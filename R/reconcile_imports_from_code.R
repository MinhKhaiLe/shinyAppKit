# reconcile_imports_from_code.R
# ____________________________________________________________________________
# Dependency detection + DESCRIPTION reconciliation
#
# Mental model.
# . One public function.
# . Three modes:
#   - detect:     external packages only (no writes)
#   - detect_all: external packages + internal module imports (no writes)
#   - reconcile:  rewrite DESCRIPTION Imports deterministically (build hygiene)
#
# Hard rules.
# . `box` is infrastructure and always included in detected packages.
# . Imports are written in alphabetical order (stable diffs).
# . Strings and comments are stripped before detection (reduce false positives).
# . Internal `box::use(R/...)` paths are never treated as external packages.
# ____________________________________________________________________________

#' Reconcile DESCRIPTION Imports from code usage
#'
#' Scans project code for package usage.
#'
#' Modes.
#' - `mode = "detect"`: returns detected external packages (no filesystem writes).
#' - `mode = "detect_all"`: returns external packages + internal `R/...` imports (no writes).
#' - `mode = "reconcile"`: rewrites DESCRIPTION `Imports:` deterministically.
#'
#' Documentation usage.
#' - Use `mode = "detect_all"` to populate `module.meta.yml` tooling-owned blocks.
#'
#' @param pkg_root Character scalar. Package root directory.
#' @param mode Character scalar. One of `"reconcile"`, `"detect"`, `"detect_all"`.
#' @param clean_unused Logical. If TRUE, remove Imports not detected in code (reconcile mode only).
#' @param scan_paths Character vector. Relative paths to scan (files or directories).
#' @param ignore Character vector. Package names to ignore (external packages only).
#' @param add_versions Logical. If TRUE, newly added Imports are pinned to installed versions (reconcile mode only).
#' @param verbose Logical. If TRUE, prints a concise change summary (reconcile mode only).
#'
#' @return
#' - `detect`: named list with `packages`.
#' - `detect_all`: named list with `packages`, `internal_modules`.
#' - `reconcile`: named list with `detected`, `added`, `removed`, `imports_after`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # documentation inventory (no writes)
#' deps <- reconcile_imports_from_code(".", mode = "detect_all")
#' deps$packages
#' deps$internal_modules
#'
#' # build hygiene (writes DESCRIPTION Imports)
#' reconcile_imports_from_code(".", mode = "reconcile", add_versions = TRUE)
#' }
reconcile_imports_from_code <- function(
    pkg_root,
    mode         = c("reconcile", "detect", "detect_all"),
    clean_unused = FALSE,
    scan_paths   = c("R", "global.R", "server.R", "ui.R"),
    ignore       = character(0),
    add_versions = TRUE,
    verbose      = TRUE
) {
  stopifnot(is.character(pkg_root), length(pkg_root) == 1L, nzchar(pkg_root))
  mode <- match.arg(mode)

  pkg_root <- normalizePath(pkg_root, mustWork = TRUE)

  # ..... detect (pure) .......................................................-
  inv <- .deps.rec_inventory_from_paths(
    pkg_root   = pkg_root,
    scan_paths = scan_paths,
    ignore     = ignore,
    include_internal = identical(mode, "detect_all")
  )

  if (identical(mode, "detect")) {
    return(list(packages = inv$packages))
  }

  if (identical(mode, "detect_all")) {
    return(list(packages = inv$packages, internal_modules = inv$internal_modules))
  }

  # ..... reconcile (writes DESCRIPTION) ......................................
  .deps.rec_assert_required_packages()
  desc_file <- .deps.rec_desc_path(pkg_root)

  out <- .deps.rec_apply_to_description(
    desc_file    = desc_file,
    detected     = inv$packages,
    clean_unused = clean_unused,
    add_versions = add_versions,
    verbose      = verbose
  )

  invisible(out)
}

# ..............................................................................
# Internal: inventory core (pure)
# ..............................................................................

#' Build dependency inventory from scan paths (pure)
#' @noRd
.deps.rec_inventory_from_paths <- function(pkg_root, scan_paths, ignore, include_internal) {
  stopifnot(is.character(scan_paths), length(scan_paths) >= 1L)
  stopifnot(is.character(ignore))
  stopifnot(is.logical(include_internal), length(include_internal) == 1L)

  r_files <- .deps.rec_collect_r_files(pkg_root = pkg_root, scan_paths = scan_paths)
  if (!length(r_files)) {
    return(list(packages = character(0), internal_modules = character(0), files = character(0)))
  }

  # IMPORTANT: scan all files (not just the first one).
  code <- .deps.rec_read_and_strip(r_files)

  packages <- .deps.rec_detect_packages(code = code, ignore = ignore)
  packages <- sort(unique(packages))

  internal_modules <- character(0)
  if (isTRUE(include_internal)) {
    internal_modules <- .deps.rec_detect_box_use_internal(code)
    internal_modules <- sort(unique(internal_modules))
  }

  list(
    packages = packages,
    internal_modules = internal_modules,
    files = r_files
  )
}

# ..............................................................................
# .deps.rec_assert
# ..............................................................................

#' Assert required packages for dependency reconciliation
#' @noRd
.deps.rec_assert_required_packages <- function() {
  if (!requireNamespace("desc", quietly = TRUE)) {
    stop("Package {desc} is required.", call. = FALSE)
  }
  invisible(NULL)
}

#' Resolve DESCRIPTION path
#' @noRd
.deps.rec_desc_path <- function(pkg_root) {
  desc_file <- file.path(pkg_root, "DESCRIPTION")
  if (!file.exists(desc_file)) stop("No DESCRIPTION found at: ", desc_file, call. = FALSE)
  desc_file
}

# ..............................................................................
# .files.collect
# ..............................................................................

#' Collect R files to scan
#' @noRd
.deps.rec_collect_r_files <- function(pkg_root, scan_paths) {
  stopifnot(is.character(scan_paths), length(scan_paths) >= 1L)

  to_abs <- function(p) normalizePath(file.path(pkg_root, p), mustWork = FALSE)
  scan_abs <- unique(to_abs(scan_paths))
  scan_abs <- scan_abs[file.exists(scan_abs) | dir.exists(scan_abs)]
  if (!length(scan_abs)) stop("No valid scan_paths found under pkg_root.", call. = FALSE)

  r_files <- character(0)
  for (p in scan_abs) {
    if (dir.exists(p)) {
      r_files <- c(r_files, list.files(p, pattern = "\\.[Rr]$", full.names = TRUE, recursive = TRUE))
    } else if (grepl("\\.[Rr]$", p)) {
      r_files <- c(r_files, p)
    }
  }

  unique(r_files)
}

# ..............................................................................
# .read.strip
# ..............................................................................

#' Read and sanitize R files
#' @noRd
.deps.rec_read_and_strip <- function(files) {
  read_file <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  raw <- vapply(files, read_file, FUN.VALUE = character(1))
  vapply(raw, .deps.rec_strip_strings_and_comments, FUN.VALUE = character(1))
}

#' Strip strings and comments from code text
#' @noRd
.deps.rec_strip_strings_and_comments <- function(txt) {
  txt <- gsub('"(?:\\\\.|[^"\\\\])*"', " ", txt, perl = TRUE)
  txt <- gsub("'(?:\\\\.|[^'\\\\])*'", " ", txt, perl = TRUE)
  txt <- gsub("(?m)#'.*$", "", txt, perl = TRUE)
  txt <- gsub("(?m)#.*$", "", txt, perl = TRUE)
  txt
}

# ..............................................................................
# .detect.packages
# ..............................................................................

#' Detect packages referenced in code
#' @noRd
.deps.rec_detect_packages <- function(code, ignore) {
  box_pkgs     <- .deps.rec_detect_box_use_pkgs(code)
  classic_pkgs <- .deps.rec_detect_classic_pkgs(code)

  detected <- unique(c("box", box_pkgs, classic_pkgs))

  base_pkgs <- rownames(utils::installed.packages(priority = "base"))
  detected  <- setdiff(detected, unique(c(ignore, base_pkgs)))
  detected  <- detected[nzchar(detected)]

  unique(detected)
}

#' Detect classic package references (library/require/::)
#' @noRd
.deps.rec_detect_classic_pkgs <- function(code) {
  extract_one <- function(txt) {
    out <- character(0)

    m1 <- gregexpr(
      "\\b(?:library|require|requireNamespace)\\s*\\(\\s*(['\"])([A-Za-z][A-Za-z0-9_.]*)\\1\\s*(?:,|\\))",
      txt, perl = TRUE
    )
    if (m1[[1]][1] != -1) {
      hits <- regmatches(txt, m1)[[1]]
      pkgs <- sub("^.*\\(\\s*(['\"])([A-Za-z][A-Za-z0-9_.]*)\\1.*$", "\\2", hits, perl = TRUE)
      out  <- c(out, pkgs)
    }

    m2 <- gregexpr("(?<![:\\.])([A-Za-z][A-Za-z0-9_.]*):::{0,2}", txt, perl = TRUE)
    if (m2[[1]][1] != -1) {
      hits <- regmatches(txt, m2)[[1]]
      pkgs <- sub(":::{0,2}$", "", hits)
      out  <- c(out, pkgs)
    }

    unique(out)
  }

  unique(unlist(lapply(code, extract_one), use.names = FALSE))
}

#' Detect packages referenced via box::use()
#' @noRd
.deps.rec_detect_box_use_pkgs <- function(code) {
  inners <- unlist(lapply(code, .deps.rec_box_use_inners), use.names = FALSE)
  if (!length(inners)) return(character(0))

  args <- unlist(lapply(inners, .deps.rec_split_top_level_box_args), use.names = FALSE)
  pkgs <- vapply(args, .deps.rec_box_arg_to_pkg, FUN.VALUE = character(1))

  unique(stats::na.omit(pkgs))
}

#' Detect internal module paths referenced via box::use(R/...)
#' @noRd
.deps.rec_detect_box_use_internal <- function(code) {
  inners <- unlist(lapply(code, .deps.rec_box_use_inners), use.names = FALSE)
  if (!length(inners)) return(character(0))

  args <- unlist(lapply(inners, .deps.rec_split_top_level_box_args), use.names = FALSE)
  args <- trimws(args)

  args <- ifelse(grepl("=", args, fixed = TRUE), sub("^[^=]*=\\s*", "", args), args)
  args <- sub("\\s*\\[.*$", "", args)
  args <- trimws(args)

  args <- gsub("\\s*/\\s*", "/", args)

  args <- args[grepl("^R/", args)]
  args[nzchar(args)]
}

# ..............................................................................
# box::use parsing helpers (lightweight)
# ..............................................................................

#' Extract inner text of box::use() calls
#' @noRd
.deps.rec_box_use_inners <- function(txt) {
  starts <- gregexpr("box::use\\s*\\(", txt, perl = TRUE)[[1]]
  if (starts[1] == -1) return(character(0))

  lens <- xfun::attr2(starts, "match.length")
  out  <- character(0)

  for (i in seq_along(starts)) {
    pos   <- starts[i] + lens[i]
    depth <- 1L
    buf   <- character(0)
    n     <- nchar(txt)

    while (pos <= n && depth > 0L) {
      ch  <- substr(txt, pos, pos)
      buf <- c(buf, ch)
      if (ch == "(") depth <- depth + 1L
      if (ch == ")") depth <- depth - 1L
      pos <- pos + 1L
    }

    inner <- paste0(buf, collapse = "")
    inner <- sub("\\)$", "", inner)
    out   <- c(out, inner)
  }

  out
}

#' Split box::use arguments at top level
#' @noRd
.deps.rec_split_top_level_box_args <- function(s) {
  s <- gsub("[\\r\\n\\t]+", " ", s, perl = TRUE)

  pieces   <- character(0)
  buf      <- character(0)
  depth_sq <- 0L
  n        <- nchar(s)

  for (i in seq_len(n)) {
    ch <- substr(s, i, i)
    if (ch == "[") depth_sq <- depth_sq + 1L
    if (ch == "]") depth_sq <- max(0L, depth_sq - 1L)

    if (ch == "," && depth_sq == 0L) {
      pieces <- c(pieces, paste0(buf, collapse = ""))
      buf    <- character(0)
      next
    }
    buf <- c(buf, ch)
  }

  pieces <- c(pieces, paste0(buf, collapse = ""))
  trimws(pieces)
}

#' Convert a box::use argument token to a package name
#' @noRd
.deps.rec_box_arg_to_pkg <- function(arg) {
  if (!nzchar(arg)) return(NA_character_)

  if (grepl("=", arg, fixed = TRUE)) arg <- sub("^[^=]*=\\s*", "", arg)
  arg <- sub("\\s*\\[.*$", "", arg)
  arg <- trimws(arg)

  arg <- gsub("\\s*/\\s*", "/", arg)
  if (grepl("/", arg, fixed = TRUE)) return(NA_character_)
  if (grepl("^\\.", arg)) return(NA_character_)
  if (!grepl("^[A-Za-z][A-Za-z0-9_.]*$", arg)) return(NA_character_)

  arg
}

# ..............................................................................
# .description.apply
# ..............................................................................

#' Apply detected imports to DESCRIPTION
#' @noRd
.deps.rec_apply_to_description <- function(desc_file, detected, clean_unused, add_versions, verbose) {
  box::use(desc = desc)

  d <- desc::desc(file = desc_file)
  deps_all <- d$get_deps()

  deps_non_imports <- deps_all[deps_all$type != "Imports", , drop = FALSE]
  deps_imports     <- deps_all[deps_all$type == "Imports", , drop = FALSE]

  imports_now <- deps_imports$package
  other_deps  <- deps_non_imports$package[deps_non_imports$type %in% c("Depends", "Suggests", "LinkingTo")]
  already_any <- unique(c(imports_now, other_deps))

  versions <- NULL
  if (isTRUE(add_versions)) {
    ip <- as.data.frame(utils::installed.packages(), stringsAsFactors = FALSE)
    versions <- stats::setNames(ip$Version, ip$Package)
  }

  to_add <- setdiff(detected, already_any)

  added_rows <- data.frame(
    type    = rep("Imports", length(to_add)),
    package = to_add,
    version = rep(NA_character_, length(to_add)),
    stringsAsFactors = FALSE
  )

  if (length(to_add) && isTRUE(add_versions) && !is.null(versions)) {
    v <- versions[to_add]
    has_v <- !is.na(v)
    added_rows$version[has_v] <- paste0(">= ", v[has_v])
  }

  added <- to_add

  removed <- character(0)
  imports_keep <- unique(c("box", detected))

  if (isTRUE(clean_unused)) {
    drop <- setdiff(imports_now, imports_keep)
    removed <- drop
    if (length(drop)) {
      deps_imports <- deps_imports[!deps_imports$package %in% drop, , drop = FALSE]
    }
  }

  deps_imports_new <- rbind(deps_imports, added_rows)

  if (!"version" %in% names(deps_imports_new)) deps_imports_new$version <- NA_character_
  deps_imports_new$version[is.na(deps_imports_new$version)] <- ""

  deps_imports_new <- deps_imports_new[order(deps_imports_new$package), , drop = FALSE]

  deps_final <- rbind(deps_non_imports, deps_imports_new)
  d$set_deps(deps_final)
  d$write(file = desc_file)

  imports_after <- deps_imports_new$package

  if (isTRUE(verbose)) {
    if (length(added))   message("Added to Imports: ", paste(added, collapse = ", "))
    if (length(removed)) message("Removed from Imports: ", paste(removed, collapse = ", "))
    if (!length(added) && !length(removed)) message("Imports unchanged.")
  }

  list(
    detected      = detected,
    added         = added,
    removed       = removed,
    imports_after = imports_after
  )
}
