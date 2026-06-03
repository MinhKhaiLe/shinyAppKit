box::use(
  stringr             [str_split, str_trim, str_replace, str_detect]
  ,magrittr            [`%>%`]
  ,purrr               [map_chr]
  ,dplyr               [bind_rows, mutate, distinct]
  ,stats               [setNames]
  ,visNetwork          [visNetworkOutput, renderVisNetwork, visNetwork, visEdges, visGroups, visLegend, visOptions, visHierarchicalLayout, visInteraction, visNetworkProxy, visFocus]
  ,xfun                [normalize_path]
  ,bslib               [page_navbar, sidebar, bs_theme, nav_panel]
  ,shiny               [selectizeInput, actionButton, checkboxInput, br, helpText, observe, updateSelectizeInput, observeEvent, showNotification, shinyApp]
)
# ..................................................
#' Parse a Single R File for box::use() Blocks
#'
#' Reads a file line by line, extracting any \code{box::use(...)} blocks and capturing
#' the modules referenced. Returns a data frame with \code{file} and \code{dependency},
#' or \code{NULL} if none were found.
#'
#' @param f A character string specifying the path to the R file.
#' @return A data frame of dependencies (columns: \code{file}, \code{dependency}) or \code{NULL}.
#' @noRd
#'
#' @examples
#' \dontrun{
#' df <- parse_file("R/modules/some_module.R")
#' head(df)
#' }
parse_file <- function(f) {
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")

  blocks <- list()
  in_block <- FALSE
  current_block <- character()

  for (line in lines) {
    if (grepl("box::use\\s*\\(", line)) {
      in_block <- TRUE
      current_block <- c(line)
      next
    }
    if (in_block) {
      current_block <- c(current_block, line)
      if (grepl("^\\s*\\)\\s*$", line)) {
        blocks[[length(blocks) + 1]] <- paste(current_block, collapse = "\n")
        in_block <- FALSE
        current_block <- character()
      }
    }
  }

  if (length(blocks) == 0) return(NULL)

  deps <- character(0)

  for (block in blocks) {
    block_lines <- stringr::str_split(block, "\n")[[1]]
    if (length(block_lines) < 2) next

    content_lines <- block_lines[-c(1, length(block_lines))]
    content <- paste(content_lines, collapse = " ")

    parts <- stringr::str_split(content, ",")[[1]]
    parts <- stringr::str_trim(parts)

    modules <- purrr::map_chr(parts, function(x) {
      x <- stringr::str_replace(x, "#.*", "")
      x <- stringr::str_trim(x)
      if (nchar(x) == 0) return(NA_character_)

      if (stringr::str_detect(x, "=")) {
        x <- stringr::str_split(x, "=")[[1]][2]
        x <- stringr::str_trim(x)
      }

      x <- stringr::str_replace(x, "\\[.*", "")
      x <- stringr::str_trim(x)
      x <- gsub("\\s*/\\s*", "/", x)
      x
    })

    modules <- modules[!is.na(modules) & nzchar(modules)]
    modules <- modules[stringr::str_detect(modules, "^R/")]

    deps <- c(deps, modules)
  }

  if (length(deps) == 0) return(NULL)

  data.frame(
    file = rep(f, length(deps)),
    dependency = deps,
    stringsAsFactors = FALSE
  )
}

# ..................................................
#' Recursively Find box::use() Dependencies in R Files
#'
#' Searches all R files in the specified directory, parses them using
#' \code{\link{parse_file}}, and collates the dependencies discovered.
#'
#' @param path Character string specifying the path to search.
#' @param file_pattern A regex for matching R files. Defaults to "\\.R$".
#'
#' @return A data frame with columns \code{file} and \code{dependency}, or \code{NULL} if none found.
#' @noRd
#'
#' @examples
#' \dontrun{
#' deps_df <- find_box_dependencies(path = ".")
#' head(deps_df)
#' }
find_box_dependencies <- function(path = ".", file_pattern = "\\.R$") {
  r_files <- list.files(
    path       = path,
    pattern    = file_pattern,
    full.names = TRUE,
    recursive  = TRUE
  )

  df_list <- lapply(r_files, parse_file)

  # NOTE: bind_rows must be qualified
  df <- dplyr::bind_rows(df_list[!sapply(df_list, is.null)])

  if (!is.null(df) && nrow(df) > 0) {
    df$file       <- gsub("^\\./", "", df$file)
    df$dependency <- gsub("^\\./", "", df$dependency)
  }
  df
}

# ..................................................
#' Group File Paths by Top-Level Folder
#'
#' Categorizes file or module paths into groups (e.g., "Modules", "Data",
#' "Layout", or "Other") and returns them as a named list (used for UI elements).
#'
#' @param files A character vector of file/module paths.
#' @return A named list grouping the files by type, keyed by their base names.
#' @noRd
#' @examples
#' \dontrun{
#' my_files <- c("R/modules/barplot_mod.R", "R/data/example_data.R")
#' groups <- get_available_modules(my_files)
#' str(groups)
#' }
get_available_modules <- function(files) {
  groups <- list()
  for (f in files) {
    f_trim <- sub("^\\./", "", f)
    if (grepl("^R/modules/", f_trim)) {
      group <- "Modules"
    } else if (grepl("^R/data/", f_trim)) {
      group <- "Data"
    } else if (grepl("^R/layout/", f_trim)) {
      group <- "Layout"
    } else {
      group <- "Other"
    }
    groups[[group]] <- c(groups[[group]], f)
  }
  for (grp in names(groups)) {
    groups[[grp]] <- setNames(groups[[grp]], basename(groups[[grp]]))
  }
  groups
}

# ..................................................
#' Generate a Clustered Flowchart Using DiagrammeR
#'
#' Creates a DOT-based diagram that groups files by directory, draws subgraphs,
#' and connects dependencies (file -> dependency). Produces a \code{grViz} object.
#'
#' @param deps A data frame of dependencies, containing \code{file} and \code{dependency}.
#' @return A \code{grViz} diagram (if \code{deps} is non-empty) or a minimal diagram indicating no results.
#'
#' @noRd
#' @examples
#' \dontrun{
#' library(DiagrammeR)
#' deps <- data.frame(
#'   file = c("ui.R", "server.R"),
#'   dependency = c("R/modules/example_mod", "R/layout/global_view")
#' )
#' grViz_obj <- generate_clustered_flowchart(deps)
#' grViz_obj
#' }
generate_clustered_flowchart <- function(deps) {
  if (is.null(deps) || nrow(deps) == 0) {
    return(DiagrammeR::grViz("digraph G { Empty[label = 'No box::use found'] }"))
  }

  normalize_path <- function(path) {
    path <- sub("\\.R$", "", path)
    path <- sub("^\\./", "", path)
    path <- gsub("\\s*/\\s*", "/", path)
    path
  }

  short_name <- function(path) basename(path)

  deps <- deps |>
    dplyr::mutate(
      file       = normalize_path(file),
      dependency = normalize_path(dependency)
    )

  nodes <- unique(c(deps$file, deps$dependency))

  nodes_df <- data.frame(
    node  = nodes,
    dir   = dirname(nodes),
    label = vapply(nodes, short_name, character(1)),
    stringsAsFactors = FALSE
  )

  nodes_df$dir[nodes_df$dir == "."] <- "(root)"

  dot <- c(
    "digraph dependencies {",
    "  graph [layout=dot, rankdir=TB, pad=\"0.5\", nodesep=\"0.6\", ranksep=\"1.0\", splines=ortho];",
    "  node [shape=box, style=filled, fillcolor=\"#EEF7FF\", fontsize=14];",
    "  edge [color=\"#333333\"];"
  )

  cluster_colors <- c(
    "#FFEBEE", "#E3F2FD", "#E8F5E9", "#FFF3E0", "#F3E5F5",
    "#E0F7FA", "#FBE9E7", "#F9FBE7", "#EDE7F6"
  )

  all_dirs <- unique(nodes_df$dir)
  color_index <- 1

  for (d in all_dirs) {
    cluster_name <- paste0("cluster_", gsub("[^a-zA-Z0-9_]", "_", d))
    sub_nodes    <- nodes_df$node[nodes_df$dir == d]

    subgraph_color <- cluster_colors[color_index]
    color_index <- color_index + 1
    if (color_index > length(cluster_colors)) color_index <- 1

    dot <- c(dot, paste0("  subgraph ", cluster_name, " {"))
    dot <- c(dot, paste0("    style=filled; fillcolor=\"", subgraph_color, "\"; color=\"black\";"))
    dot <- c(dot, paste0("    label = \"", d, "\";"))

    for (sn in sub_nodes) {
      short_lab <- nodes_df$label[nodes_df$node == sn]
      dot <- c(dot, paste0("    \"", sn, "\" [label=\"", short_lab, "\"];"))
    }
    dot <- c(dot, "  }")
  }

  for (i in seq_len(nrow(deps))) {
    f   <- deps$file[i]
    dep <- deps$dependency[i]
    dot <- c(dot, paste0("  \"", f, "\" -> \"", dep, "\";"))
  }

  dot <- c(dot, "}")
  DiagrammeR::grViz(paste(dot, collapse = "\n"))
}

# ..................................................
#' Create a Shiny App Flowchart (Dependency Map)
#'
#' Builds a Shiny app to display box::use() references with either a visNetwork-based
#' or DiagrammeR-based diagram, depending on the \code{app} argument.
#'
#' @param app Logical. If TRUE (default), launches a visNetwork-based Shiny app. If FALSE,
#'   creates a cluster-based DiagrammeR flowchart using \code{generate_clustered_flowchart()}.
#'
#' @return If \code{app=TRUE}, calls \code{shinyApp}. Otherwise returns a DiagrammeR
#'   object from \code{generate_clustered_flowchart()}.
#' @export
#' @examples
#' \dontrun{
#' map_dependency()        # Launches the Shiny app
#' map_dependency(app=FALSE) # Returns a DiagrammeR flowchart
#' }
map_dependency <- function(app = TRUE) {

  deps_df <- find_box_dependencies(path = ".")

  if (app) {

    normalize_path <- function(path) {
      path <- sub("\\.R$", "", path)
      path <- gsub("\\s*/\\s*", "/", path)
      path
    }

    make_vis_data <- function(deps_df) {
      all_nodes <- unique(c(deps_df$file, deps_df$dependency))
      all_nodes_norm <- unique(normalize_path(all_nodes))

      nodes <- data.frame(
        id    = all_nodes_norm,
        label = basename(all_nodes_norm),
        group = dirname(all_nodes_norm),
        title = paste("File:", all_nodes_norm),
        stringsAsFactors = FALSE
      )

      edges <- deps_df |>
        dplyr::mutate(
          from = normalize_path(file),
          to   = normalize_path(dependency)
        ) |>
        dplyr::distinct(from, to)

      list(nodes = nodes, edges = edges)
    }

    vis_data <- make_vis_data(deps_df)

    ui <- bslib::page_navbar(
      title = "Dependency-Map",
      sidebar = bslib::sidebar(
        id = "sidebar",
        "Controls",
        open = FALSE,
        bg = "#FFFFFF",
        shiny::selectizeInput("search_node", "Find Node", choices = NULL),
        shiny::actionButton("btn_search", "Highlight / Zoom"),
        shiny::checkboxInput("hierLayout", "Hierarchical Layout", TRUE),
        shiny::checkboxInput("sortLayout", "Sort Method directly", TRUE),
        shiny::checkboxInput("navButtons", "Navigation-Buttons", TRUE),
        shiny::br(),
        shiny::helpText("Use these options to control the diagram.")
      ),
      theme = bslib::bs_theme(bootswatch = "cosmo"),
      bslib::nav_panel(
        title = "",
        visNetwork::visNetworkOutput("dep_network", width = "100%", height = "800px")
      )
    )

    server <- function(input, output, session) {

      shiny::observe({
        shiny::updateSelectizeInput(
          session, "search_node",
          choices = vis_data$nodes$id,
          server = TRUE
        )
      })

      output$dep_network <- visNetwork::renderVisNetwork({
        g <- visNetwork::visNetwork(vis_data$nodes, vis_data$edges) |>
          visNetwork::visEdges(arrows = "from") |>
          visNetwork::visGroups(groupname = "R/layout",    color = "#F8BBD0") |>
          visNetwork::visGroups(groupname = "R/modules",   color = "#BBDEFB") |>
          visNetwork::visGroups(groupname = "R/functions", color = "#C8E6C9") |>
          visNetwork::visGroups(groupname = ".",          color = "#FFECB3") |>
          visNetwork::visLegend(useGroups = TRUE, position = "right", main = "Directories") |>
          visNetwork::visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE)

        if (isTRUE(input$hierLayout)) {
          g <- g |> visNetwork::visHierarchicalLayout(direction = "UD")
        }
        if (isTRUE(input$sortLayout)) {
          g <- g |> visNetwork::visHierarchicalLayout(direction = "UD", sortMethod = "directed")
        }
        if (isTRUE(input$navButtons)) {
          g <- g |> visNetwork::visInteraction(navigationButtons = TRUE)
        }
        g
      })

      shiny::observeEvent(input$btn_search, {
        node_id <- normalize_path(input$search_node)
        if (node_id %in% vis_data$nodes$id) {
          visNetwork::visNetworkProxy("dep_network") |>
            visNetwork::visFocus(id = node_id, scale = 1.5)
        } else {
          shiny::showNotification("Node not found.", type = "error")
        }
      })
    }

    shiny::shinyApp(ui, server)

  } else {

    if (!requireNamespace("DiagrammeR", quietly = TRUE)) {
      message(
        "Optional dependency missing: 'DiagrammeR'. ",
        "Install it to use map_dependency(app = FALSE)."
      )
      return(invisible(NULL))
    }

    generate_clustered_flowchart(deps_df)
  }
}
