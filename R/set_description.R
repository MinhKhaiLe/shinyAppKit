#' @title Shiny App for Editing DESCRIPTION File
#' @description
#' Provides a Shiny app interface for creating or updating a `DESCRIPTION` file
#' with fields such as repository name, title, authors, version, imports, and more.
#' Includes helper functions for assembling and formatting authors and imports.
#'
#' @name set_description
#' @import shiny
#' @import bslib
#' @import desc
#' @noRd
box::use(
  bslib      [bs_theme]
  ,htmltools  [div, tagList]
  ,shiny      [actionButton, checkboxInput, column, fluidPage, fluidRow, icon, modalDialog, navbarPage, NS, observe, observeEvent, reactiveVal, renderUI, shinyApp, showModal, tabPanel, textAreaInput, textInput, uiOutput]
)
#' Set or Update DESCRIPTION File
#'
#' Creates or updates a `DESCRIPTION` file with user-provided or default information.
#' If `app` is set to `TRUE`, launches a Shiny app for interactive editing.
#'
#' The function can also set the `URL` field (e.g. for internal pkgdown hosting).
#' If `url` is not provided, it is derived from `base_url` and `repo_name`
#' (i.e. `paste0(base_url, repo_name)`, with trailing slashes in `base_url` normalized).
#'
#' @param path Directory path for the `DESCRIPTION` file.
#' @param app Logical; if `TRUE`, launches the Shiny app.
#' @param repo_name Repository/package name for the `DESCRIPTION` file (`Package` field).
#' @param title Title of the application/package (`Title` field).
#' @param description Description text (`Description` field).
#' @param version Version of the application/package (`Version` field).
#' @param authors Authors in `Authors@R` format (character string with `person(...)` expressions).
#' @param license License information (`License` field).
#' @param db Default database identifier (`DB` field).
#' @param isProdRelease Logical indicating production release (`isProdRelease` field).
#' @param useShiny4internal Logical; if `TRUE`, sets `useShiny4internal: TRUE` in `DESCRIPTION`.
#' @param base_url Base URL for intranet documentation hosting. Used to build the default
#'   `URL` when `url` is `NULL`. Default is
#'   `"https://intranet.example.invalid/leitstand/pi/rdocs/"`.
#' @param url Optional explicit URL to write into the `URL` field. If `NULL` (default),
#'   the URL is constructed from `base_url` and `repo_name`.
#'
#' @return Invisibly returns `NULL`. The function creates or updates the `DESCRIPTION` file.
#'   If `app = TRUE`, it starts the Shiny app.
#' @export
#' @examples
#' if (interactive()) {
#'   set_description(app = FALSE, repo_name = "MyRepo")
#' }
set_description <- function(
  path = getwd(), app = TRUE, repo_name, title = NULL,
  description = NULL, version = NULL, authors = NULL, license = NULL,
  db = NULL, isProdRelease = NULL, useShiny4internal = TRUE,
  base_url = "https://intranet.example.invalid/leitstand/pi/rdocs/", url = NULL
) {
  description_file <- file.path(path, "DESCRIPTION")
  build_url <- function(base_url, repo_name) {
    if (is.null(repo_name) || !nzchar(repo_name)) return("")
    base <- sub("/+$", "", base_url)
    paste0(base, "/", repo_name)
  }

  `%||%` <- function(a, b) {
    if (!is.null(a) && !is.na(a) && nzchar(a)) a else b
  }

  if (!app) {
    # Non-app mode, directly update the DESCRIPTION file
    desc_obj <- if (file.exists(description_file)) desc::description$new(file = description_file) else desc::description$new("!new")
    # delete some default generated lines
    desc_obj$del("BugReports")
    desc_obj$del("Maintainer")

    existing_desc <- initialize_description(description_file)
    resolved_url <- url %||% existing_desc$url %||% build_url(base_url, repo_name)

    # Set DESCRIPTION fields, using existing values or provided inputs
    desc_obj$set("Package", repo_name)
    desc_obj$set("Title", title %||% existing_desc$title)
    desc_obj$set("Version", version %||% existing_desc$version)
    desc_obj$set("Authors@R", authors %||% existing_desc$authors)
    desc_obj$set("Description", description %||% existing_desc$description)
    desc_obj$set("License", license %||% existing_desc$license)
    desc_obj$set("DB", db %||% existing_desc$db)
    desc_obj$set("isProdRelease", as.character(isProdRelease %||% existing_desc$isProdRelease))
    desc_obj$set("useShiny4internal", as.character(useShiny4internal %||% existing_desc$useShiny4internal))
    if (nzchar(resolved_url)) desc_obj$set("URL", resolved_url)
    desc_obj$set("Imports", paste(existing_desc$imports, collapse = ",\n    "))

    # Write the updated DESCRIPTION file
    desc_obj$write(file = description_file)
    message("DESCRIPTION file created or updated at ", path)
    return()
  }

  # If app = TRUE, start Shiny app to edit DESCRIPTION file interactively
  existing_desc <- initialize_description(description_file)

  # Define the UI for the Shiny app
  ui <- fluidPage(
    theme = bs_theme(version = 5, fg = '#5F5F5F', bg = '#FFFFFF', primary = '#A9003D'),
    navbarPage(
      "DESCRIPTION File Creator",
      id = "navbar",
      tabPanel("General Information",
               fluidRow(
                 column(4,
                        checkboxInput("isProdRelease", "Production Release", value = existing_desc$isProdRelease)
                 ),
                 column(4,
                        checkboxInput("useShiny4internal", "Use Shiny4internal", value = existing_desc$useShiny4internal)
                 ),
                 column(4,
                        textInput("repo_name", "Repository Name", value = existing_desc$repo_name, width = "100%")
                 ),
                 column(6, textInput("version", "Version", value = existing_desc$version, width = "100%")),
                 column(6, textInput("title", "Title", value = existing_desc$title, width = "100%")),
                 column(12, textAreaInput("description", "Description", value = existing_desc$description, height = "150px", width = "100%")),
                 column(6, textInput("license", "License", value = existing_desc$license, width = "100%")),
                 column(6, textInput("db", "Database", value = existing_desc$db, width = "100%")),
                 column(12,
                        textInput(
                          "url",
                          "URL",
                          value = existing_desc$url %||% build_url(base_url, existing_desc$repo_name),
                          width = "100%"
                        )
                 )

               )
      ),

      # Tabs for Authors and Imports configuration
      tabPanel("Authors", uiOutput("authors_ui")),
      tabPanel("Imports", uiOutput("imports_ui")),

      footer = div(
        class = "text-center",
        actionButton("submit", "Save DESCRIPTION File", class = "btn btn-primary btn-lg", width = "100%")
      )
    )
  )

  # Define the server logic for the Shiny app
  server <- function(input, output, session) {
    # Initialize counters for unique IDs
    import_counter <- reactiveVal(length(initialize_imports(existing_desc$imports)))
    authors <- reactiveVal(initialize_authors(existing_desc$authors))
    imports <- reactiveVal(initialize_imports(existing_desc$imports))

    # Function to save current values of imports before modifying the list
    save_import_values <- function() {
      current_imports <- imports()
      updated_imports <- lapply(current_imports, function(imp) {
        # Capture current input values for each import entry
        pkg <- input[[paste0(imp$id, "-pkg")]]
        version <- input[[paste0(imp$id, "-version")]]
        list(id = imp$id, pkg = pkg, version = version)
      })
      imports(updated_imports)  # Update imports with saved values
    }

    # Render dynamic UI for authors
    output$authors_ui <- renderUI({
      tagList(
        lapply(authors(), function(author) {
          ns <- NS(author$id)
          fluidRow(
            column(3, textInput(ns("first"), "First Name", value = author$first)),
            column(3, textInput(ns("last"), "Last Name", value = author$last)),
            column(2, textInput(ns("role"), "Role", value = author$role)),
            column(3, textInput(ns("email"), "Email", value = author$email)),
            column(1, actionButton(ns("remove"), "", icon = icon("trash"), class = "btn btn-danger btn-sm mt-4"), style = "margin-top:10px")
          )
        })
      )
    })

    # Render dynamic UI for imports with an "Add Import" button
    output$imports_ui <- renderUI({
      tagList(
        lapply(imports(), function(imp) {
          ns <- NS(imp$id)
          fluidRow(
            column(5, textInput(ns("pkg"), "Package", value = imp$pkg, width = "100%")),
            column(5, textInput(ns("version"), "Version", value = imp$version, width = "100%")),
            column(2, actionButton(ns("remove"), "", icon = icon("trash"), class = "btn btn-danger btn-sm"), style = "margin-top:35px")
          )
        }),
        # Spacer for separation between the imports and the add button
        div(
          style = "display: flex; justify-content: center;margin-bottom: 30px;",
          actionButton("add_import", "Add More Package Import", class = "btn btn-primary",width = "50%")
        )
      )
    })


    # Observe the "Add Import" button click to add a new import line
    observeEvent(input$add_import, {
      save_import_values()  # Save current values before adding new line
      new_id <- paste0("import_", import_counter() + 1)
      new_import <- list(id = new_id, pkg = "", version = "")
      updated_imports <- c(imports(), list(new_import))
      imports(updated_imports)  # Update imports list

      import_counter(import_counter() + 1)  # Increment counter for unique ID
    })

    # Observers for dynamically handling removal buttons in imports
    observe({
      lapply(imports(), function(imp) {
        observeEvent(input[[paste0(imp$id, "-remove")]], {
          save_import_values()  # Save current values before deletion
          current_imports <- imports()
          # Remove the specific entry by filtering out the clicked entry
          updated_imports <- current_imports[sapply(current_imports, function(i) i$id != imp$id)]
          imports(updated_imports)  # Update imports list with saved values
        }, ignoreInit = TRUE)
      })
    })

    # Save DESCRIPTION file on submit button click
    observeEvent(input$submit, {
      desc_obj <- if (file.exists(description_file))
        desc::description$new(file = description_file)
      else
        desc::description$new("!new")

      desc_obj$set("Package", input$repo_name)
      desc_obj$set("Title", input$title)
      desc_obj$set("Version", input$version)
      desc_obj$set("Authors@R", paste(assemble_items_text(authors(), "author", input), collapse = ",\n"))
      desc_obj$set("Description", input$description)
      desc_obj$set("License", input$license)
      desc_obj$set("DB", input$db)
      desc_obj$set("isProdRelease", as.character(input$isProdRelease))
      desc_obj$set("useShiny4internal", as.character(input$useShiny4internal))
      resolved_url <- input$url %||% build_url(base_url, input$repo_name)
      if (nzchar(resolved_url)) desc_obj$set("URL", resolved_url)
      desc_obj$set("Imports", paste(assemble_items_text(imports(), "import", input), collapse = ",\n"))
      desc_obj$write(file = description_file)

      showModal(modalDialog(
        title = "Success",
        "The DESCRIPTION file has been created or updated successfully.",
        easyClose = TRUE
      ))
    })
  }

  shinyApp(ui, server)
}


#' Assemble Items Text for DESCRIPTION File
#'
#' Helper function to format authors or imports into a string format suitable for `DESCRIPTION` fields.
#' Converts items list of authors or imports into correctly formatted strings.
#'
#' @param items List of authors or imports with relevant information.
#' @param item_type Specifies whether the item is an "author" or an "import".
#' @param input List of inputs from the Shiny app.
#' @return A character vector of formatted author or import entries.
#' @noRd
assemble_items_text <- function(items, item_type, input = NULL) {
  vapply(items, function(item) {
    if (item_type == "author") {
      first <- input[[paste0(item$id, "-first")]]
      last  <- input[[paste0(item$id, "-last")]]

      # Role input can be NULL, character scalar, or character vector (depending on widget).
      role_input <- input[[paste0(item$id, "-role")]]

      role_input <- if (is.null(role_input) || length(role_input) == 0L) {
        ""
      } else if (is.character(role_input)) {
        paste(role_input, collapse = ",")
      } else {
        as.character(role_input)
      }

      role_parts <- trimws(unlist(strsplit(role_input, ",")))
      role_parts <- role_parts[nzchar(role_parts)]

      # Enforce a sane default to keep Authors@R valid.
      if (length(role_parts) == 0L) role_parts <- "aut"

      role_str <- paste0('"', role_parts, '"', collapse = ", ")

      email <- input[[paste0(item$id, "-email")]]

      sprintf(
        'person(given = "%s", family = "%s", role = c(%s), email = "%s")',
        first, last, role_str, email
      )

    } else if (item_type == "import") {
      pkg <- input[[paste0(item$id, "-pkg")]]
      version <- input[[paste0(item$id, "-version")]]
      if (nzchar(version)) sprintf('%s (>= %s)', pkg, version) else pkg
    }
  }, FUN.VALUE = character(1))
}



#' Initialize DESCRIPTION Data
#'
#' Loads or sets up default values for the DESCRIPTION file fields.
#'
#' @param description_file Path to the DESCRIPTION file.
#' @return A list with DESCRIPTION fields initialized, either from the file or with defaults.
#'
#' @export
initialize_description <- function(description_file) {
  `%||%` <- function(a, b) {
    if (!is.null(a) && !is.na(a) && nzchar(a)) a else b
  }
  if (file.exists(description_file)) {
    desc_obj <- description$new(file = description_file)
    list(
      repo_name = desc_obj$get("Package"),
      title = desc_obj$get("Title"),
      version = desc_obj$get("Version"),
      authors = desc_obj$get("Authors@R"),
      description = desc_obj$get("Description"),
      license = desc_obj$get("License"),
      url = desc_obj$get("URL") %||% "",
      db = desc_obj$get("DB") %||% "ta01copy",
      isProdRelease = as.logical(desc_obj$get("isProdRelease") %||% FALSE),
      useShiny4internal = as.logical(desc_obj$get("useShiny4internal") %||% TRUE),
      imports = desc_obj$get("Imports") %||% ""
    )
  } else {
    list(
      repo_name = "MyShinyApp",
      title = "My Shiny Application",
      version = "0.1.0",
      authors = 'person(given = "First", family = "Last", role = c("cre", "aut"), email = "first.last@internal.com")',
      description = "A Shiny application built by using shinyAppKit framework.",
      license = "Proprietary",
      db = "ta01copy",
      isProdRelease = FALSE,
      imports = c(
        "box (>= 1.2.0)",
        "bslib (>= 0.8.0)",
        "desc (>= 1.4.3)",
        "internalOracle (>= 2.5.0)",
        "keyring (>= 1.1.0)",
        "logger (>= 0.2.2)",
        "pkgdown (>= 2.0.2)",
        "renv (>= 1.1.4)",
        "roxygen2 (>= 7.1.2)",
        "shiny",
        "shinydashboard (>= 0.7.1)",
        "shinyjqui (>= 0.4.1)",
        "yaml (>= 2.2.1)"
      ),
      url = ""


    )
  }
}

#' Initialize Authors
#'
#' This function parses an authors string (provided as a valid R expression) into a
#' standardized list format. The expected input is a valid R expression using the
#' \code{person()} function (or a vector of such expressions), for example:
#' \code{"person(given = \"Khai\", family = \"Le\", role = c(\"cre\", \"aut\"), email = \"Minh-Khai@internal.com\")"}.
#'
#' If the input is \code{NULL} or an empty string, a default author is returned.
#'
#' @param authors_string A character string containing the authors information as a valid R expression.
#'
#' @return A list of authors. Each author is represented as a list with the following elements:
#'   \describe{
#'     \item{id}{A string identifier in the format \code{"author_X"}.}
#'     \item{first}{The first name, extracted from the \code{given} field.}
#'     \item{last}{The last name, extracted from the \code{family} field.}
#'     \item{role}{A comma-separated string of roles (concatenated if multiple are provided).}
#'     \item{email}{The email address.}
#'   }
#' @noRd
#' @examples
#' \dontrun{
#' # Example: R expression format
#' authors_string <- "person(given = \"Khai\", family = \"Le\", role = c(\"cre\", \"aut\"), email = \"Minh-Khai@internal.com\")"
#' initialize_authors(authors_string)
#' }
initialize_authors <- function(authors_string) {

  # If no authors string is provided, return a default author.
  if (is.null(authors_string) || trimws(authors_string) == "") {
    return(list(list(
      id    = "author_1",
      first = "First",
      last  = "Last",
      role  = "cre, aut",
      email = "first.last@example.com"
    )))
  }

  # Evaluate the provided authors string as an R expression.
  parsed <- tryCatch({
    res <- eval(parse(text = authors_string))
    # If a single person() object is returned, wrap it in a list.
    if (!is.list(res) || inherits(res, "person")) list(res) else res
  }, error = function(e) {
    stop("Error while parsing person() expression: ", e$message)
  })

  # Extract the desired fields from each person() object.
  lapply(seq_along(parsed), function(i) {
    author <- parsed[[i]]
    list(
      id    = paste0("author_", i),
      first = if (!is.null(author$given)) author$given else "",
      last  = if (!is.null(author$family)) author$family else "",
      role  = if (!is.null(author$role)) paste(author$role, collapse = ", ") else "",
      email = if (!is.null(author$email)) author$email else ""
    )
  })
}



#' Initialize Imports
#'
#' Parses the imports from the DESCRIPTION file or sets default imports.
#'
#' @param imports_string A string containing the imports from the DESCRIPTION file.
#' @return A list of import information.
#' @noRd
initialize_imports <- function(imports_string) {
  if (is.null(imports_string) || imports_string == "") {
    # Return default imports if none are provided
    default_imports <- c("shiny", "shinydashboard", "yaml")
  } else {
    # Split the imports_string into individual imports
    imports_split <- strsplit(imports_string, ",\\s*")[[1]]
    default_imports <- imports_split
  }

  # Create a list of imports with IDs
  imports <- lapply(seq_along(default_imports), function(i) {
    # Check if version is specified using regex
    match <- regexpr("\\(>=\\s*([^)]+)\\)", default_imports[[i]])
    if (match[1] > -1) {
      version <- regmatches(default_imports[[i]], match)
      version <- sub("\\(>=\\s*", "", version)
      version <- sub("\\)", "", version)
      pkg <- sub("\\s*\\(>=\\s*[^)]+\\)", "", default_imports[[i]])
    } else {
      version <- ""
      pkg <- default_imports[[i]]
    }
    list(
      id = paste0("import_", i),
      pkg = pkg,
      version = version
    )
  })
  return(imports)
}

#' Title
#'
#' @param author_string
#'
#' @return string
#' @noRd
extract_author_details <- function(author_string) {
  # Funktion zur Feldextraktion
  extract_field <- function(pattern, text) {
    match <- regmatches(text, regexec(pattern, text))[[1]]
    if (length(match) > 1) {
      trimws(match[2])  # Trimme Leerzeichen, falls noetig
    } else {
      NULL
    }
  }

  # Muster fuer die Felder
  given_pattern <- "given = \\\"([^\\\"]+)\\\""
  family_pattern <- "family = \\\"([^\\\"]+)\\\""
  role_pattern <- "role = c\\(([^\\)]+)\\)"
  email_pattern <- "email = \\\"([^\\\"]+)\\\""

  # Felder extrahieren
  given <- extract_field(given_pattern, author_string)
  family <- extract_field(family_pattern, author_string)
  role <- extract_field(role_pattern, author_string)
  email <- extract_field(email_pattern, author_string)

  # Konvertiere `role` in einen Vektor
  role_vector <- unlist(strsplit(role, ",\\s*"))
  role_vector <- gsub('"', "", role_vector)  # Entferne Anfuehrungszeichen

  # Rueckgabe als Liste
  list(
    given = given,
    family = family,
    role = role_vector,
    email = email
  )
}

