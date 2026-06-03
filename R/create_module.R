# R/create_module.R
# _____________________________________________________________________________
# Module scaffolding for shinyAppKit
#
# Standard module set (derive/apply):
# - mod_<name>_ui.R
# - mod_<name>_server.R
# - mod_<name>_derive.R
# - mod_<name>_apply.R
# - dev_<name>_app.R
# _____________________________________________________________________________

box::use(
  usethis [use_template, with_project],
  fs      [path, dir_create],
  shiny   [runApp],

  # only needed for interactive wizard
  shiny     [actionButton, checkboxInput, column, div, em, fluidPage, fluidRow, h2, h4, icon,
             observe, observeEvent, reactiveVal, renderUI, shinyApp, strong, tagAppendAttributes,
             tagList, tags, textInput, uiOutput, updateTextInput],
  bslib     [bs_theme],
  shinyjs   [useShinyjs, hidden, disable, show, toggleState]
)

# .............................................................................
#' Scaffold a new Shiny Module (derive/apply standard)
#'
#' @description
#' Creates standardized module files (UI, server, derive, apply, dev app).
#'
#' @param name Character. Module base name (no '_mod').
#' @param path Character. Absolute path to the project root (default: getwd()).
#' @param module_subdir Character. Relative module folder path (default: "R/modules/<name>_mod").
#' @param overwrite Logical. Overwrite existing files? (default: FALSE).
#' @param unittest Logical. Generate test stubs? (default: TRUE).
#' @param interactive Logical. Launch interactive wizard? (default: FALSE).
#'
#' @return Invisibly returns absolute paths of created files.
#' @export
create_module <- function(name,
                          path                 = getwd(),
                          module_subdir        = fs::path("R", "modules", paste0(name, "_mod")),
                          overwrite            = FALSE,
                          unittest             = TRUE,
                          interactive          = FALSE) {

  if (interactive || missing(name) || !nzchar(name)) {
    shiny::runApp(launch_scaffold_app())
    return(invisible(NULL))
  }

  .validate_module_name(name)

  pkg_path <- normalizePath(path, mustWork = TRUE)

  # ...........................................................................
  # Template mapping (package template -> target filename)
  # ...........................................................................
  templates <- list(
    list(template = "ui_module_template.R",     file = paste0("mod_", name, "_ui.R")),
    list(template = "server_module_template.R", file = paste0("mod_", name, "_server.R")),
  list(template = "derive_module_template.R", file = paste0("mod_", name, "_derive.R")),
  list(template = "apply_module_template.R",  file = paste0("mod_", name, "_apply.R")),
  list(template = "dev_module_template.R",    file = paste0("dev_", name, "_app.R"))
  )


created <- character()

usethis::with_project(pkg_path, {
  if (!dir.exists(module_subdir)) fs::dir_create(module_subdir, recurse = TRUE)

  for (tpl in templates) {
    target_rel <- file.path(module_subdir, tpl$file)

    if (file.exists(target_rel) && !isTRUE(overwrite)) {
      message("Skipping existing file: ", target_rel)
      next
    }

    if (file.exists(target_rel)) unlink(target_rel)

    usethis::use_template(
      template = tpl$template,
      save_as  = target_rel,
      package  = "shinyAppKit",
      data     = list(MODULE = name)
    )

    message("Created: ", file.path(pkg_path, target_rel))
    created <- c(created, file.path(pkg_path, target_rel))
  }
})

if (isTRUE(unittest)) {
  tests <- regenerate_module_tests(
    name,
    path      = pkg_path,
    overwrite = overwrite
  )
  created <- c(created, tests)
}

invisible(created)
}

# .............................................................................
# Helpers
# .............................................................................
.validate_module_name <- function(name) {
  if (!is.character(name) || length(name) != 1L) {
    stop("'name' must be a single string.", call. = FALSE)
  }
  if (!nzchar(name)) {
    stop("'name' must be non-empty.", call. = FALSE)
  }
  # conservative: start with letter, then letters/numbers/underscore
  if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", name)) {
    stop(
      "Invalid module name. Use: starts with a letter; then letters, numbers, underscore only. Example: 'scope'.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# _____________________________________________________________________________
# Interactive scaffold wizard
# _____________________________________________________________________________

#' @title Interactive Module Scaffold Wizard
#' @description Guided 3-step wizard to scaffold modules
#' @noRd
launch_scaffold_app <- function() {

  ui <- fluidPage(
    theme = bslib::bs_theme(bootswatch = "flatly", version = 4),
    shinyjs::useShinyjs(),
    tags$head(
      tags$link(rel = "stylesheet",
                href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.4/css/all.min.css"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
    ),
    div(
      class = "container mt-4",
      h2(class = "text-center mb-2", icon("cogs"), "Create your Module Scaffold"),
      tags$p(class = "text-center text-muted mb-4",
             "Step through module creation: name, options, confirm, and generate."),
      wizard_ui(),
      shinyjs::hidden(div(id = "status_area", class = "mt-3", uiOutput("status")))
    )
  )

  server <- function(input, output, session) {
    wizard_server(input, output, session)
  }

  shinyApp(ui = ui, server = server)
}

#' @noRd
wizard_server <- function(input, output, session) {
  current <- reactiveVal(1)

  observe({
    shinyjs::toggleState("next1", condition = nzchar(input$name))
    shinyjs::toggleState("next2", condition = nzchar(input$module_dir))
  })

  observeEvent(input$next1, {
    # validate name early for nicer UX
    tryCatch(.validate_module_name(input$name), error = function(e) NULL)

    current(2)
    shinyjs::hide("step1", anim = TRUE, animType = "slide", time = 0.8)
    shinyjs::show("step2", anim = TRUE, animType = "slide", time = 0.8)

    updateTextInput(
      session, "module_dir",
      value = fs::path("R/modules", paste0(input$name, "_mod"))
    )
  })

  observeEvent(input$back2, {
    current(1)
    shinyjs::hide("step2", anim = TRUE, animType = "slide", time = 0.8)
    shinyjs::show("step1", anim = TRUE, animType = "slide", time = 0.8)
  })

  observeEvent(input$next2, {
    current(3)
    shinyjs::hide("step2", anim = TRUE, animType = "slide", time = 0.8)
    shinyjs::show("step3", anim = TRUE, animType = "slide", time = 0.8)
  })

  observeEvent(input$back3, {
    current(2)
    shinyjs::hide("step3", anim = TRUE, animType = "slide", time = 0.8)
    shinyjs::show("step2", anim = TRUE, animType = "slide", time = 0.8)
  })

  output$name_error <- renderUI({
    if (current() != 1) return(NULL)
    if (!nzchar(input$name)) return(tags$p(class = "text-danger", "Please enter a module name."))

    # show validation message if invalid
    ok <- tryCatch({ .validate_module_name(input$name); TRUE }, error = function(e) e$message)
    if (!isTRUE(ok)) tags$p(class = "text-danger", ok) else NULL
  })

  output$dir_error <- renderUI({
    if (current() == 2 && !nzchar(input$module_dir)) {
      tags$p(class = "text-danger", "Please specify a module directory.")
    }
  })

  # Preview files (step 2)
  output$target_files <- renderUI({
    md <- input$module_dir

    module_files <- c(
      paste0("mod_", input$name, "_ui.R"),
      paste0("mod_", input$name, "_server.R"),
      paste0("mod_", input$name, "_derive.R"),
      paste0("mod_", input$name, "_apply.R"),
      paste0("dev_", input$name, "_app.R")
    )

    items <- tagList(
      tags$p(strong("Module Directory:"), em(md)),
      tags$ul(lapply(module_files, function(f) tags$li(icon("file-alt"), tags$code(f))))
    )

    if (isTRUE(input$unittest)) {
      td <- fs::path("tests/testthat")
      tests <- c(
        paste0("test-", input$name, "-derive.R"),
        paste0("test-", input$name, "-apply.R"),
        paste0("test-", input$name, "-server.R"),
        paste0("test-", input$name, "-ui.R")
      )
      items <- tagList(
        items,
        tags$p(strong("Test Directory:"), em(td)),
        tags$ul(lapply(tests, function(f) tags$li(icon("check-square"), tags$code(f))))
      )
    }

    items
  })

  # Confirmation (step 3)
  output$confirm_text <- renderUI({
    md <- input$module_dir

    mod_paths <- c(
      fs::path(md, paste0("mod_", input$name, "_ui.R")),
      fs::path(md, paste0("mod_", input$name, "_server.R")),
      fs::path(md, paste0("mod_", input$name, "_derive.R")),
      fs::path(md, paste0("mod_", input$name, "_apply.R")),
      fs::path(md, paste0("dev_", input$name, "_app.R"))
    )

    items <- list(
      tags$p(strong("Files under Module Directory:"), em(md)),
      tags$ul(lapply(mod_paths, function(p) tags$li(icon("plus-circle"), tags$code(p))))
    )

    if (isTRUE(input$unittest)) {
      td <- fs::path("tests/testthat")
      test_paths <- c(
        fs::path(td, paste0("test-", input$name, "-derive.R")),
        fs::path(td, paste0("test-", input$name, "-apply.R")),
        fs::path(td, paste0("test-", input$name, "-server.R")),
        fs::path(td, paste0("test-", input$name, "-ui.R"))
      )
      items <- c(
        items,
        list(
          tags$p(strong("Files under Test Directory:"), em(td)),
          tags$ul(lapply(test_paths, function(p) tags$li(icon("plus-circle"), tags$code(p))))
        )
      )
    }

    do.call(tagList, items)
  })

  # Create action
  observeEvent(input$create, {
    shinyjs::disable("create")
    shinyjs::show("status_area", anim = TRUE, animType = "slide", time = 0.8)

    output$status <- renderUI({
      tryCatch({
        create_module(
          name                 = input$name,
          path                 = getwd(),
          module_subdir        = input$module_dir,
          overwrite            = input$overwrite,
          unittest             = input$unittest
        )

        tags$div(class = "alert alert-success",
                 icon("thumbs-up"),
                 "Module '", input$name, "' created successfully!")
      }, error = function(e) {
        tags$div(class = "alert alert-danger",
                 icon("times-circle"), e$message)
      })
    })
  })
}

#' @noRd
wizard_ui <- function() {
  tagList(
    # Step 1
    div(
      id = "step1", class = "card mb-3 p-3",
      h4("1. Module Name"),
      tagAppendAttributes(
        textInput(
          "name",
          label       = tags$span("Module Name", class = "sr-only"),
          placeholder = "e.g. scope"
        ),
        `aria-label` = "Module Name"
      ),
      uiOutput("name_error"),
      actionButton("next1", "Next", icon = icon("arrow-right"),
                   class = "btn btn-primary btn-block mt-2")
    ),

    # Step 2
    shinyjs::hidden(
      div(
        id = "step2", class = "card mb-3 p-3",
        h4("2. Destination & Options"),
        tagAppendAttributes(
          textInput(
            "module_dir",
            label       = tags$span("Module Directory", class = "sr-only"),
            placeholder = "e.g. R/modules/scope_mod"
          ),
          `aria-label` = "Module Directory"
        ),
        uiOutput("dir_error"),

        checkboxInput("overwrite", "Overwrite existing files?"),
        checkboxInput("unittest", "Generate test stubs?", value = TRUE),

        uiOutput("target_files"),

        fluidRow(
          column(
            6,
            actionButton("back2", "Back", icon = icon("arrow-left"),
                         class = "btn btn-secondary btn-block")
          ),
          column(
            6,
            actionButton("next2", "Next", icon = icon("arrow-right"),
                         class = "btn btn-primary btn-block")
          )
        )
      )
    ),

    # Step 3
    shinyjs::hidden(
      div(
        id = "step3", class = "card mb-3 p-3",
        h4("3. Confirm & Create"),
        uiOutput("confirm_text"),
        fluidRow(
          column(
            6,
            actionButton("back3", "Back", icon = icon("arrow-left"),
                         class = "btn btn-secondary btn-block")
          ),
          column(
            6,
            actionButton("create", "Create Module", icon = icon("check"),
                         class = "btn btn-success btn-block")
          )
        )
      )
    )
  )
}
