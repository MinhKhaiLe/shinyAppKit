#' Copy Package-Snippets into User's RStudio Snippet File (Merge-Variante)
#'
#' Diese Variante faehrt immer den "Merge"-Pfad, selbst wenn r.snippets existiert.
#' @return Invisibly, Pfad zu ~/.config/rstudio/snippets/r.snippets
#' @export
add_rstudio_snippets <- function() {
  pkg_snip_path <- system.file("rstudio/snippets/r.snippets", package = "shinyAppKit")
  if (pkg_snip_path == "") {
    stop("Konnte 'inst/rstudio/snippets/r.snippets' im Paket nicht finden.")
  }

  user_snip_dir  <- path.expand("~/.config/rstudio/snippets")
  user_snip_file <- file.path(user_snip_dir, "r.snippets")

  if (!dir.exists(user_snip_dir)) {
    dir.create(user_snip_dir, recursive = TRUE)
  }

  new_snippets <- readLines(pkg_snip_path, encoding = "UTF-8")

  if (!file.exists(user_snip_file)) {
    # Datei existiert noch nicht -> einfach neu anlegen
    writeLines(new_snippets, con = user_snip_file, useBytes = TRUE)
    message("Snippet-Datei erstellt: ", user_snip_file)
    return(invisible(user_snip_file))
  }

  # Datei existiert -> Merge
  existing <- readLines(user_snip_file, encoding = "UTF-8")

  extract_names <- function(lines) {
    idx <- grep("^snippet\\s+", lines)
    sub("^snippet\\s+(\\S+).*", "\\1", lines[idx])
  }
  existing_names <- extract_names(existing)
  new_names      <- extract_names(new_snippets)

  # Entferne aus new_snippets alle Blocks, die schon existieren
  keep     <- rep(TRUE, length(new_snippets))
  for (nm in intersect(existing_names, new_names)) {
    start_line <- grep(paste0("^snippet\\s+", nm, "\\b"), new_snippets)
    next_snip  <- grep("^snippet\\s+", new_snippets)
    next_snip  <- next_snip[next_snip > start_line][1]
    if (is.na(next_snip)) {
      keep[start_line:length(new_snippets)] <- FALSE
    } else {
      keep[start_line:(next_snip - 1)] <- FALSE
    }
  }
  filtered_new <- new_snippets[keep]

  if (length(filtered_new) == 0) {
    message("Alle Paket-Snippets sind bereits in ", user_snip_file, ". Keine Aenderungen.")
    return(invisible(user_snip_file))
  }

  merged <- c(
    existing,
    "",
    "# --- Snippets from shinyAppKit (appended) ---",
    filtered_new
  )
  writeLines(merged, con = user_snip_file, useBytes = TRUE)
  message("Appended ", length(filtered_new), " new snippets to ", user_snip_file)
  invisible(user_snip_file)
}
