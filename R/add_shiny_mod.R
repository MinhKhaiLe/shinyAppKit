# add_shiny_mod.R
#
# Leak-proof generator for box-based Shiny modules with concept-style roxygen.
# Rule: The generator file must not accidentally contain "#' ..." from templates.

#' Create a box-ready Shiny module scaffold with a concept page and contract tests
#'
#' Generates a single module file `<name>_mod.R` that contains:
#' . A concept documentation page (`@name mod_<name>`)
#' . `mod_<name>_ui()` and `mod_<name>_server()` documented via `@rdname`
#' . An optional standalone app for interactive testing
#' . Optional testthat tests derived from the same return contract
#'
#' Mental model.
#' . The module return value is the public interface.
#' . Tests assert the interface, not the implementation.
#' . The contract is declared once and reused.
#'
#' @param name Character scalar. Module base name, e.g. `"charge"`.
#' @param path Character scalar. Target directory. Default: `"R/modules"`.
#' @param example Logical. If `TRUE`, writes a minimal working module (numericInput).
#' @param overwrite Logical. If `TRUE`, overwrites an existing file.
#'   If `FALSE` and file exists, a suffix is appended (e.g. `_mod_1.R`).
#' @param include_tests Logical. If `TRUE`, creates a `tests/testthat` file.
#' @param return_contract Character scalar. One of:
#'   . `"none"`: module returns `NULL`.
#'   . `"reactiveValues"`: module returns a `reactiveValues` object.
#'   . `"reactive"`: module returns a single reactive.
#'   . `"list"`: module returns a named list.
#'   Defaults to `"reactiveValues"` when `example = TRUE`, else `"none"`.
#' @param return_fields Character vector. Field names for `"reactiveValues"` or `"list"`.
#'
#' @return Invisibly returns the created module file path.
#' @export
#'
#' @examples
#' \dontrun{
#' add_shiny_mod("quality", example = FALSE, return_contract = "none")
#'
#' add_shiny_mod(
#'   name            = "demo",
#'   example         = TRUE,
#'   return_contract = "reactiveValues",
#'   return_fields   = "value"
#' )
#' }
add_shiny_mod <- function(
    name            = "example",
    path            = "R/modules",
    example         = FALSE,
    overwrite       = FALSE,
    include_tests   = TRUE,
    return_contract = c("none", "reactiveValues", "reactive", "list"),
    return_fields   = character(0)
) {
  # ---------------------------------------------------------------------------
  # Local helpers
  # ---------------------------------------------------------------------------
  .validate_module_name <- function(x) {
    if (!is.character(x) || length(x) != 1L || !nzchar(x)) {
      stop("`name` must be a non-empty character scalar.", call. = FALSE)
    }
    if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", x)) {
      stop("Invalid `name`. Use letters, numbers, underscores. Must start with a letter.", call. = FALSE)
    }
    invisible(TRUE)
  }

  .ensure_dir <- function(dir_path) {
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    invisible(TRUE)
  }

  .resolve_output_path <- function(dir_path, base_file, overwrite) {
    fp <- file.path(dir_path, base_file)
    if (!file.exists(fp) || isTRUE(overwrite)) return(fp)

    i <- 1L
    repeat {
      candidate <- file.path(dir_path, sub("\\.R$", paste0("_", i, ".R"), base_file))
      if (!file.exists(candidate)) return(candidate)
      i <- i + 1L
    }
  }

  .to_title <- function(x) tools::toTitleCase(gsub("_", " ", x))

  .validate_module_name(name)
  .ensure_dir(path)

  if (missing(return_contract)) {
    return_contract <- if (isTRUE(example)) "reactiveValues" else "none"
  }
  return_contract <- match.arg(return_contract)

  if (length(return_fields) == 0L &&
      isTRUE(example) &&
      return_contract %in% c("reactiveValues", "list")) {
    return_fields <- "value"
  }

  # ---------------------------------------------------------------------------
  # Contract spec (single source of truth)
  # ---------------------------------------------------------------------------
  contract_object <- switch(
    return_contract,
    reactiveValues = "state",
    reactive       = "result",
    list           = "res",
    none           = "NULL"
  )

  contract_return_text <- switch(
    return_contract,
    reactiveValues = {
      fields_txt <- if (length(return_fields) > 0L) {
        paste0(" Fields: `", paste(return_fields, collapse = "`, `"), "`.")
      } else ""
      paste0("A `reactiveValues` object (`", contract_object, "`) exposing module state.", fields_txt)
    },
    reactive = "A reactive expression (`result()`) exposing the module value.",
    list = {
      fields_txt <- if (length(return_fields) > 0L) {
        paste0(" Names: `", paste(return_fields, collapse = "`, `"), "`.")
      } else ""
      paste0("A named list (`", contract_object, "`) exposing the module interface.", fields_txt)
    },
    none = "Invisibly returns `NULL`."
  )

  contract_marker <- paste0(
    "type=", return_contract,
    "; object=", contract_object,
    "; fields=", if (length(return_fields) > 0L) paste(return_fields, collapse = ",") else ""
  )

  module_title <- .to_title(name)

  # ---------------------------------------------------------------------------
  # UI + server bodies (as line vectors)
  # ---------------------------------------------------------------------------
  if (isTRUE(example)) {
    ui_body <- c(
      "    numericInput(ns(\"value\"), \"Value\", value = NULL)"
    )

    server_body <- switch(
      return_contract,
      reactiveValues = c(
        "    # Reactive state (contract)",
        "    state <- reactiveValues(value = NULL)",
        "",
        "    observe({",
        "      state$value <- input$value",
        "    })",
        "",
        "    return(state)"
      ),
      reactive = c(
        "    # Reactive result (contract)",
        "    result <- reactive(input$value)",
        "",
        "    return(result)"
      ),
      list = c(
        "    # Named interface (contract)",
        "    res <- list(",
        "      value = reactive(input$value)",
        "    )",
        "",
        "    return(res)"
      ),
      none = c(
        "    observe({",
        "      input$value",
        "    })",
        "",
        "    return(NULL)"
      )
    )
  } else {
    ui_body <- c("    # UI elements here")

    server_body <- switch(
      return_contract,
      reactiveValues = c(
        "    # Reactive state (contract)",
        "    state <- reactiveValues()",
        "",
        "    # server logic here",
        "",
        "    return(state)"
      ),
      reactive = c(
        "    # Reactive result (contract)",
        "    result <- reactive(NULL)",
        "",
        "    # server logic here",
        "",
        "    return(result)"
      ),
      list = c(
        "    # Named interface (contract)",
        "    res <- list()",
        "",
        "    # server logic here",
        "",
        "    return(res)"
      ),
      none = c(
        "    # server logic here",
        "",
        "    return(NULL)"
      )
    )
  }

  # ---------------------------------------------------------------------------
  # Module template (leak-proof)
  # ---------------------------------------------------------------------------
  module_lines <- c(
    "box::use(",
    "  shiny [moduleServer, NS, tagList, observe, reactive, reactiveValues, numericInput]",
    ")",
    "",
    "# ................................................................................",
    paste0("# Contract.marker: ", contract_marker),
    "# ................................................................................",
    "",
    paste0("#' ", module_title, " Module"),
    "#'",
    "#' <Short functional description>.",
    "#'",
    "#' Scope.",
    "#' . <Primary responsibility>.",
    "#' . <Public contract>.",
    "#' . <Explicit non-goal>.",
    "#'",
    "#' Mental model.",
    "#' . UI defines structure.",
    "#' . Server defines behavior.",
    "#' . Return value is the public interface.",
    "#'",
    "#' @section Run interactively:",
    "#' Source this file and run the interactive block at the bottom.",
    "#'",
    "#' @param id Character. Namespace ID.",
    paste0("#' @return ", contract_return_text),
    "#'",
    paste0("#' @name mod_", name),
    "NULL",
    "",
    paste0("#' @rdname mod_", name),
    "#' @export",
    paste0("mod_", name, "_ui <- function(id) {"),
    "",
    "  ns <- NS(id)",
    "",
    "  tagList(",
    ui_body,
    "  )",
    "}",
    "",
    paste0("#' @rdname mod_", name),
    "#' @export",
    paste0("mod_", name, "_server <- function(id) {"),
    "",
    "  moduleServer(id, function(input, output, session) {",
    "",
    server_body,
    "  })",
    "}",
    "",
    "# ................................................................................",
    "# OPTIONAL: STANDALONE APP (for testing and running interactively)",
    "# ................................................................................",
    "",
    "if (interactive()) {",
    "",
    "  box::use(",
    "    bslib [bs_theme, nav_panel, page_navbar],",
    "    shiny [shinyApp]",
    "  )",
    "",
    "  ui <- page_navbar(",
    paste0("    title = \"", module_title, " Module\","),
    "    theme = bs_theme(bootswatch = \"cosmo\"),",
    "    nav_panel(",
    "      title = \"Main Panel\",",
    paste0("      mod_", name, "_ui(\"", name, "_module\")"),
    "    )",
    "  )",
    "",
    "  server <- function(input, output, session) {",
    paste0("    mod_", name, "_server(\"", name, "_module\")"),
    "  }",
    "",
    "  shinyApp(ui, server)",
    "}"
  )

  file_base <- paste0(name, "_mod.R")
  file_path <- .resolve_output_path(path, file_base, overwrite = overwrite)
  writeLines(module_lines, file_path, useBytes = TRUE)
  message("Module created at: ", file_path)

  # ---------------------------------------------------------------------------
  # Tests (derived from contract)
  # ---------------------------------------------------------------------------
  if (isTRUE(include_tests)) {
    test_dir <- file.path("tests", "testthat")
    .ensure_dir(test_dir)

    test_file <- file.path(test_dir, paste0("test_mod_", name, ".R"))

    test_header <- c(
      "box::use(",
      "  testthat [test_that, expect_s3_class, expect_true, expect_equal],",
      "  shiny    [testServer]",
      ")",
      ""
    )

    test_ui <- c(
      paste0("test_that(\"mod_", name, "_ui returns a tagList\", {"),
      paste0("  ui <- mod_", name, "_ui(\"test\")"),
      "  expect_s3_class(ui, \"shiny.tag.list\")",
      "})",
      ""
    )

    test_server <- switch(
      return_contract,
      reactiveValues = {
        if (length(return_fields) > 0L) {
          f <- return_fields[[1]]
          c(
            paste0("test_that(\"mod_", name, "_server satisfies the reactiveValues contract\", {"),
            paste0("  testServer(mod_", name, "_server, {"),
            "",
            paste0("    expect_true(exists(\"", contract_object, "\"))"),
            "",
            "    session$setInputs(value = 123)",
            "",
            paste0("    expect_equal(", contract_object, "$", f, ", 123)"),
            "  })",
            "})",
            ""
          )
        } else {
          c(
            paste0("test_that(\"mod_", name, "_server satisfies the reactiveValues contract\", {"),
            paste0("  testServer(mod_", name, "_server, {"),
            paste0("    expect_true(exists(\"", contract_object, "\"))"),
            "  })",
            "})",
            ""
          )
        }
      },
      reactive = c(
        paste0("test_that(\"mod_", name, "_server satisfies the reactive contract\", {"),
        paste0("  testServer(mod_", name, "_server, {"),
        "",
        paste0("    expect_true(exists(\"", contract_object, "\"))"),
        "",
        "    session$setInputs(value = 123)",
        "",
        paste0("    expect_equal(", contract_object, "(), 123)"),
        "  })",
        "})",
        ""
      ),
      list = {
        if (length(return_fields) > 0L) {
          f <- return_fields[[1]]
          c(
            paste0("test_that(\"mod_", name, "_server satisfies the list contract\", {"),
            paste0("  testServer(mod_", name, "_server, {"),
            "",
            paste0("    expect_true(exists(\"", contract_object, "\"))"),
            "",
            "    session$setInputs(value = 123)",
            "",
            paste0("    expect_equal(", contract_object, "$", f, "(), 123)"),
            "  })",
            "})",
            ""
          )
        } else {
          c(
            paste0("test_that(\"mod_", name, "_server satisfies the list contract\", {"),
            paste0("  testServer(mod_", name, "_server, {"),
            paste0("    expect_true(exists(\"", contract_object, "\"))"),
            "  })",
            "})",
            ""
          )
        }
      },
      none = c(
        paste0("test_that(\"mod_", name, "_server initializes\", {"),
        paste0("  testServer(mod_", name, "_server, {"),
        "    expect_true(TRUE)",
        "  })",
        "})",
        ""
      )
    )

    writeLines(c(test_header, test_ui, test_server), test_file, useBytes = TRUE)
    message("Test file created at: ", test_file)
  }

  if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
    rstudioapi::navigateToFile(file_path)
  }

  invisible(file_path)
}
