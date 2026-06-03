#' Regenerate Test Stubs for an Existing Module
#'
#' @description
#' Scans the specified module directory for logic, UI, and server scripts,
#' introspects each function, UI, and server component, and generates or updates
#' Box-based test stubs using testthat and shinytest2.
#'
#' @param name Character. Base name of the module (without "_mod").
#' @param path Character. Project root or module directory (default: ".").
#' @param overwrite Logical. Overwrite existing test files? (default: FALSE).
#' @export
#' @examples
#' \dontrun{
#' regenerate_module_tests("test", overwrite = TRUE)
#' }
regenerate_module_tests <- function(name, path = ".", overwrite = FALSE) {
  # Normalize path and locate module and project root
  base_path <- normalizePath(path, mustWork = TRUE)
  module_dir_name <- paste0(name, "_mod")

  if (basename(base_path) == module_dir_name) {
    # path is the module directory
    mod_dir   <- base_path
    proj_root <- dirname(dirname(dirname(mod_dir)))
  } else {
    # path is the project root
    proj_root <- base_path
    mod_dir   <- file.path(proj_root, "R", "modules", module_dir_name)
  }

  # Always use tests directory at project root
  tests_dir <- file.path(proj_root, "tests", "testthat")
  if (!dir.exists(tests_dir)) dir.create(tests_dir, recursive = TRUE)

  ### 1. Logic Tests ###
  logic_path <- file.path(mod_dir, paste0("mod_", name, "_logic.R"))
  if (file.exists(logic_path)) {
    temp_env <- new.env()
    sys.source(logic_path, envir = temp_env)
    fun_names <- ls(temp_env)

    pkg        <- basename(proj_root)
    logic_funcs <- paste(fun_names, collapse = ", ")
    logic_stubs <- c(
      sprintf("# Auto-generated logic test stubs for module: %s", name),
      "box::use(testthat[test_that, expect_equal, expect_error])",
      ""
    )

    for (fn in fun_names) {
      f      <- temp_env[[fn]]
      params <- names(formals(f))
      args_stub <- paste0(
        sprintf("# result <- %s(
", fn),
        paste0("#   ", params, " = ", ifelse(params == "data", "example_data", "<value>"), collapse = ",
"),
        ",
# )"
      )
      expect_line <- if (grepl("^validate", fn)) {
        "# expect_error(result)"
      } else {
        "# expect_equal(result, expected_value)"
      }

      logic_stubs <- c(
        logic_stubs,
        sprintf("test_that(\"%s: %s works as expected\", {", name, fn),
        "  # TODO: replace with real arguments and expectations",
        args_stub,
        sprintf("  %s", expect_line),
        "})", ""
      )
    }

    logic_test_file <- file.path(tests_dir, paste0("test-", name, "-logic.R"))
    if (!file.exists(logic_test_file) || overwrite) {
      writeLines(logic_stubs, logic_test_file)
      message("Generated logic test stubs: ", logic_test_file)
    }
  }

  ### 2. UI Tests ###
  ui_path <- file.path(mod_dir, paste0("mod_", name, "_ui.R"))
  if (file.exists(ui_path)) {
    pkg <- basename(proj_root)
    ui_stubs <- c(
      sprintf("# Auto-generated UI test stubs for module: %s", name),
      sprintf("box::use(shinytest2[AppDriver], %s[mod_%s_ui])", pkg, name),
      "",
      sprintf("test_that(\"%s UI renders without error\", {", name),
      sprintf("  app <- AppDriver$new(name = \"%s_ui\")", name),
      "  # app$expect_screenshot()",
      "  app$stop()",
      "})", ""
    )

    ui_test_file <- file.path(tests_dir, paste0("test-", name, "-ui.R"))
    if (!file.exists(ui_test_file) || overwrite) {
      writeLines(ui_stubs, ui_test_file)
      message("Generated UI test stubs: ", ui_test_file)
    }
  }

  ### 3. Server Tests ###
  server_path <- file.path(mod_dir, paste0("mod_", name, "_server.R"))
  if (file.exists(server_path)) {
    pkg <- basename(proj_root)
    server_stubs <- c(
      sprintf("# Auto-generated server test stubs for module: %s", name),
      sprintf("box::use(shiny[testServer], testthat[test_that], %s[mod_%s_server])", pkg, name),
      "",
      sprintf("testServer(mod_%s_server, args = list(data = reactive(NULL)), {", name),
      "  # TODO: implement server logic tests, e.g. session$setInputs()",
      "})", ""
    )

    server_test_file <- file.path(tests_dir, paste0("test-", name, "-server.R"))
    if (!file.exists(server_test_file) || overwrite) {
      writeLines(server_stubs, server_test_file)
      message("Generated server test stubs: ", server_test_file)
    }
  }
}
