#' Create or Update the pkgdown YAML File with Intranet Settings
#'
#' This function dynamically creates or updates the `_pkgdown.yml` file at the project root.
#' It generates the file based on the functions found in the `R/` directory and categorizes them by subdirectory.
#' It ensures that only subdirectories with exported functions are included in the YAML file.
#'
#' @param path The root path of the Shiny project. Default is the current working directory.
#' @param base_url The base URL for the Intranet server where the documentation will be hosted. Default is "https://intranet.example.invalid/leitstand/pi/rdocs/".
#' @param base_destination The path where the documentation will be deployed on the Intranet. Default is "/common/department/pi/intranet/leitstand/pi/rdocs/".
#'
#' @return None. The function creates or updates the `_pkgdown.yml` file and generates Roxygen documentation.
#' @noRd
set_pkgdown <- function(path = getwd(),
                        base_url = "https://intranet.example.invalid/leitstand/pi/rdocs/",
                        base_destination = "/common/department/pi/intranet/leitstand/pi/rdocs/") {
  box::use(
    desc     [description],
    roxygen2 [roxygenise]
  )

  # Check if a DESCRIPTION file exists to retrieve package name and description
  description_file <- file.path(path, "DESCRIPTION")
  if (!file.exists(description_file)) {
    stop("Create a DESCRIPTION file with 'set_description'")
  }

  DESCRIPTION <- description$new(file = description_file)
  repo_name <- DESCRIPTION$get("Package")
  title <- DESCRIPTION$get("Title")

  # Set the specific URL and destination path for pkgdown
  url <- paste0(base_url, repo_name)
  destination <- paste0(base_destination, repo_name)

  # Create destination directory if it doesn't exist
  if (!dir.exists(destination)) dir.create(destination, recursive = TRUE)

  # Collect all R files from the R directory and its subdirectories
  files <- list.files(file.path(path, "R"), pattern = "\\.R$", full.names = TRUE, recursive = TRUE)

  # Automatically identify subdirectories in R/ folder
  subdirs <- unique(dirname(gsub(file.path(path, "R"), "", files)))
  categorized_files <- categorize_files_by_rel_dir(
    files        = files,
    r_dir        = file.path(path, "R"),
    keep_subdirs = subdirs
  )
  names(categorized_files) <- gsub("^/$", "Other Functions", subdirs)  # Name the list with the subdirectory names

  # Ensure "Other Functions" contains only files that are not in other categories
  categorized_files[["Other Functions"]] <- setdiff(
    categorized_files[["Other Functions"]],
    unlist(categorized_files[names(categorized_files) != "Other Functions"])
  )

  # Helper function to add extracted functions to YAML content
  add_functions_to_yaml <- function(file_list, title) {
    yaml_content <- ""
    if (length(file_list) > 0) {
      # Initialize YAML section for the given title (subdirectory)
      yaml_section <- sprintf("  - title: \"%s\"\n    contents:\n", title)
      exported_functions_exist <- FALSE

      for (file in file_list) {
        fun_names <- extract_exported_functions(file)
        if (length(fun_names) > 0) {
          exported_functions_exist <- TRUE
          yaml_section <- paste0(yaml_section, paste0("      - \"", fun_names, "\"\n", collapse = ""))
        }
      }

      if (exported_functions_exist) {
        yaml_content <- yaml_section
      }
    }
    return(yaml_content)
  }

  # Dynamically create the YAML content
  yaml_content <- sprintf("title: \"%s\"
description: \"A streamlined framework for building Shiny apps.\"
url: \"%s\"
destination: \"%s\"

template:
  bootstrap: 5
  params:
    headroom: false

reference:
", title, url, destination)

  # Iterate through each subdirectory and add its functions to the YAML content
  for (subdir in names(categorized_files)) {
    subdir_title <- ifelse(subdir == "Other Functions", subdir, basename(subdir))  # Use proper subdir names
    subdir_yaml <- add_functions_to_yaml(categorized_files[[subdir]], tools::toTitleCase(subdir_title))

    # Only add the subdirectory to the YAML if it contains exported functions
    if (nchar(subdir_yaml) > 0) {
      yaml_content <- paste0(yaml_content, subdir_yaml)
    }
  }

  # Write the YAML content to the _pkgdown.yml file
  writeLines(yaml_content, file.path(path, "_pkgdown.yml"))
  message("_pkgdown.yml file created or updated at ", file.path(path, "_pkgdown.yml"))

  # Copy R files from the R directory subfolders to the R/ root for documentation
  temp_r_files <- unlist(categorized_files[names(categorized_files) != "Other Functions"])

  if (length(temp_r_files) > 0) {
    message("Copying .R files from subdirectories in R/ to the root of R/...")
    file.copy(temp_r_files, file.path(path, "R"), overwrite = TRUE)
  }

  # Generate Roxygen documentation
  message("Generating Roxygen documentation...")
  tryCatch(
    roxygen2::roxygenise(load = "source", roclets = c("rd","namespace"), clean = TRUE)
    ,
    error = function(cond) {
      message("roxygenise failed in set_pkdown()!")
      message("Error: ", conditionMessage(cond))
      # Clean up copied files
      if (length(temp_r_files) > 0) {
        message("Cleaning up temporary files from the root of R/...")
        file.remove(file.path(path, "R", basename(temp_r_files)))
      }
      NULL
    }
  )
  # Clean up copied files
  if (length(temp_r_files) > 0) {
    message("Cleaning up temporary files from the root of R/...")
    file.remove(file.path(path, "R", basename(temp_r_files)))
  }

  message("Roxygen documentation generated and temporary files cleaned up.")
}

#' Extract Exported Symbols
#'
#' Parses an R file for roxygen blocks (#') and associates each block with the
#' immediately following named assignment (\code{name <- ...}). Symbols are
#' included only if the block contains \code{@export} and does not contain
#' \code{@noRd}. Works for functions (\code{name <- function(...)}) and for
#' exported objects like UI definitions (\code{name <- nav_panel(...)}).
#'
#' .Implementation.notes
#' - A "block" is a contiguous run of lines starting with \code{"#'"}.
#' - The first non-empty, non-comment code line after the block must look like
#'   \code{name <- ...}. The \code{name} is captured as the symbol to export.
#' - Multiple blocks/symbols per file are supported.
#'
#' @param file_path Character. Path to the R script.
#' @return Character vector of exported symbol names without @noRd.
#' @examples
#' \dontrun{
#' extract_exported_functions("R/pages/page1.R")
#' }
#' @noRd
extract_exported_functions <- function(file_path) {
  lines <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
  if (!length(lines)) return(character())

  is_oxy <- grepl("^#'", lines)

  out <- character()
  i <- 1L
  n <- length(lines)

  while (i <= n) {
    # 1) Begin of a roxygen block?
    if (!is_oxy[i]) { i <- i + 1L; next }

    blk_start <- i
    while (i <= n && is_oxy[i]) i <- i + 1L
    blk_end <- i - 1L

    block <- lines[blk_start:blk_end]
    has_export <- any(grepl("^#'\\s*@export(\\s|$)", block))
    has_noRd   <- any(grepl("^#'\\s*@noRd(\\s|$)", block))

    # 2) Skip blank/comment lines to the next code line
    while (i <= n && (grepl("^\\s*$", lines[i]) || grepl("^\\s*#", lines[i]))) i <- i + 1L
    if (i > n) break

    # 3) Match a named assignment: name <- ...
    assign_rx <- "^\\s*([A-Za-z.][A-Za-z0-9_.]*)\\s*<-\\s*.*$"

    if (grepl(assign_rx, lines[i], perl = TRUE)) {
      if (has_export && !has_noRd) {
        sym <- sub(assign_rx, "\\1", lines[i], perl = TRUE)
        out <- c(out, sym)
      }
    }

    i <- i + 1L
  }

  unique(out)
}

#' Categorize R files by relative subdirectory (no duplicates)
#'
#' Computes a stable, non-overlapping mapping from files under `R/` to their
#' exact relative directories. This avoids double counting like putting
#' `functions/plot_mod/*.R` also into `functions`.
#'
#' @param files Character vector of absolute file paths under `R/`.
#' @param r_dir Absolute path to the `R/` directory.
#' @param keep_subdirs Optional character vector of subdirs to keep
#'   (e.g., c("/data","/functions","/functions/plot_mod","/layout","/modules")).
#'   If `NULL`, all discovered dirs are kept. Leading slashes are optional.
#'
#' @return A named list: each element is a character vector of files belonging
#'   to exactly that relative directory. The `"Other"` bucket contains files
#'   that live directly in `R/`.
#'
#' @examples
#' r_dir  <- "/nfs/.../yieldtracker/R"
#' files  <- list.files(r_dir, pattern="\\.R$", full.names=TRUE, recursive=TRUE)
#' keep   <- c("/data","/functions","/functions/plot_mod","/layout","/modules")
#' categorized <- categorize_files_by_rel_dir(files, r_dir, keep_subdirs = keep)
#' names(categorized)
#' @noRd
categorize_files_by_rel_dir <- function(files, r_dir, keep_subdirs = NULL) {
  stopifnot(length(r_dir) == 1L, dir.exists(r_dir))
  if (!length(files)) return(list())

  # normalize to forward slashes for robust pattern ops
  r_root <- normalizePath(r_dir, winslash = "/", mustWork = TRUE)
  f_norm <- normalizePath(files, winslash = "/", mustWork = TRUE)

  # relative path under R/: remove "<r_root>/" prefix
  rel <- sub(paste0("^", r_root, "/?"), "", f_norm)

  # exact relative directory for each file
  rel_dir <- dirname(rel)
  rel_dir[rel_dir %in% c(".", "")] <- "Other"  # files directly in R/

  # optional: filter to a whitelist of subdirs (leading "/" optional)
  if (!is.null(keep_subdirs)) {
    keep <- sub("^/", "", keep_subdirs)           # "/functions" -> "functions"
    keep <- unique(c("Other", keep))              # always keep "Other"
    rel_dir_keep <- rel_dir %in% keep
    f_norm <- f_norm[rel_dir_keep]
    rel_dir <- rel_dir[rel_dir_keep]
  }

  # split by exact dir (no substring matching -> no duplicates)
  out <- split(f_norm, rel_dir)

  # Optional: pretty names (title-case last path segment except "Other")
  new_names <- vapply(names(out), function(d) {
    if (identical(d, "Other")) return(d)
    # show deepest segment only (e.g., "functions/plot_mod" -> "plot_mod")
    tail_seg <- basename(d)
    tools::toTitleCase(tail_seg)
  }, character(1))
  names(out) <- new_names

  out
}


