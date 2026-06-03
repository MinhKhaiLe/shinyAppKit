# reference_groups.R
#
# Reference grouping derived from Rd topics (man/).
#
# This file owns:
# - extracting topic names
# - mapping them to logical groups
# - deterministic ordering
#
# It does NOT generate pkgdown YAML.
# Separation of concerns is intentional.

#' Build pkgdown reference groups from Rd topics
#'
#' Mental model
#' - Rd files are the source of truth.
#' - We group by documented source path.
#' - Internal topics are excluded.
#'
#' Grouping rules
#' - Top-level folder under R/ defines group.
#' - modules/<mod>/... becomes group "modules/<mod>".
#' - Everything else falls back to first path segment.
#' - Missing source defaults to "Other".
#'
#' @param man_dir Character scalar.
#' @param preferred Character vector defining preferred order.
#' @return Named list. Each element is a character vector of topic names.
#' @keywords internal
#' @noRd
#' @export
.build_groups_from_man <- function(man_dir, preferred) {
  if (!dir.exists(man_dir)) return(list())

  rd_files <- list.files(man_dir, pattern = "\\.Rd$", full.names = TRUE)
  if (!length(rd_files)) return(list())

  extract_name <- function(lines) {
    idx <- which(grepl("^\\\\name\\{", lines))
    if (!length(idx)) return(NA_character_)
    sub("^\\\\name\\{([^}]*)\\}.*$", "\\1", lines[idx[1]])
  }

  extract_source <- function(lines) {
    idx <- which(grepl("^%\\s*Please edit documentation in\\s+R/", lines))
    if (!length(idx)) return(NA_character_)
    sub("^%\\s*Please edit documentation in\\s+", "", lines[idx[1]])
  }

  is_internal <- function(lines) {
    any(grepl("\\\\keyword\\{internal\\}", lines))
  }

  topic  <- character(0)
  source <- character(0)

  for (f in rd_files) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    if (is_internal(lines)) next

    t <- extract_name(lines)
    s <- extract_source(lines)

    if (is.na(t) || !nzchar(t)) next
    if (is.na(s) || !nzchar(s)) s <- "R/Other.R"

    topic  <- c(topic, t)
    source <- c(source, s)
  }

  if (!length(topic)) return(list())

  src <- sub("^R/", "", source)
  src <- sub("^build__", "", src)
  src <- gsub("__", "/", src)

  parts <- strsplit(src, "/", fixed = TRUE)

  group_key <- vapply(parts, function(x) {
    if (!length(x) || !nzchar(x[1])) return("Other")

    top <- x[1]

    # modules/<module_name>/...
    if (identical(top, "modules") && length(x) >= 2 && nzchar(x[2])) {
      return(paste0("modules/", x[2]))
    }

    top
  }, character(1))

  groups <- split(topic, group_key)
  groups <- lapply(groups, function(x) unique(sort(x)))

  .build_order_groups(groups, preferred = preferred)
}

#' Order reference groups deterministically
#'
#' @param groups Named list.
#' @param preferred Character vector.
#' @return Named list in deterministic order.
#' @keywords internal
#' @noRd
#' @export
.build_order_groups <- function(groups, preferred) {
  if (!length(groups)) return(groups)

  nms <- names(groups)

  other <- intersect("Other", nms)
  nms_no_other <- setdiff(nms, "Other")

  preferred_present <- intersect(preferred, nms_no_other)
  remaining <- sort(setdiff(nms_no_other, preferred_present))

  ordered <- c(preferred_present, remaining, other)

  groups[ordered]
}
