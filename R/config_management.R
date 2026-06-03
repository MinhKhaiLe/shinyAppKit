#' Initialize Configuration File
#'
#' Creates a YAML configuration file with environment sections
#' and writes a default template if none is provided.
#'
#' @title Initialize configuration file
#' @param file_path Character. Path to the YAML configuration file. Defaults to "config.yml".
#' @param template List. Named list defining environments and their default settings.
#'   If NULL, a basic template with "default" and "production" sections is used.
#' @param overwrite Logical. If TRUE, overwrite an existing file. Defaults to FALSE.
#' @param option_name Character. Name under which the first environment section is stored in options(). Defaults to "app.config".
#' @return Invisibly returns the normalized path to the created config file, or NULL if no file was written.
#' @examples
#' \dontrun{
#' # create config.yml in working directory
#' init_config()
#'
#' # create with custom template and path
#' tpl <- list(
#'   staging = list(url = "https://staging.example.com", debug = TRUE),
#'   production = list(url = "https://api.example.com", debug = FALSE)
#' )
#' init_config(
#'   file_path   = "config/app_config.yml",
#'   template    = tpl,
#'   overwrite   = TRUE,
#'   option_name = "myapp.config"
#' )
#' }
#' @rdname Config
#' @export
init_config <- function(
  file_path   = "config.yml",
  template    = NULL,
  overwrite   = FALSE,
  option_name = "app.config"
) {
  if (file.exists(file_path) && !overwrite) {
    message(sprintf("Config file already exists at '%s'", file_path))
    return(invisible(NULL))
  }

  if (is.null(template)) {
    template <- list(
      default = list(
        db = list(host = "localhost", user = "app_user", password = "secret"),
        api = list(base_url = "https://api.dev.example.com"),
        features = list(enable_beta = FALSE)
      ),
      production = list(
        db = list(host = "db.prod.example.com", user = "prod_user", password = "VERY_SECRET"),
        api = list(base_url = "https://api.example.com"),
        features = list(enable_beta = TRUE)
      )
    )
  }

  dir <- dirname(file_path)
  if (dir != "." && !dir.exists(dir)) dir.create(dir, recursive = TRUE)

  yaml::write_yaml(template, file_path)
  message(sprintf("Config file created at '%s'", normalizePath(file_path)))

  first_env <- names(template)[1]
  options(setNames(list(template[[first_env]]), option_name))

  invisible(normalizePath(file_path))
}

#' Load Configuration
#'
#' Reads a YAML configuration file and loads the specified environment
#' section into options for use within the application.
#'
#' @title Load configuration
#' @param file_path Character. Path to the YAML configuration file. Defaults to "config.yml".
#' @param env Character. Configuration environment section to load. Defaults to value of APP_ENV environment variable or "default".
#' @param option_name Character. Name under which the config list is stored in options(). Defaults to "app.config".
#' @return Named list of configuration values for the specified environment.
#' @examples
#' \dontrun{
#' # load default section
#' cfg <- load_config()
#'
#' # load staging section from custom path
#' cfg <- load_config(
#'   file_path   = "config/app_config.yml",
#'   env         = "staging",
#'   option_name = "myapp.config"
#' )
#' }
#' @rdname Config
#' @export
load_config <- function(
  file_path   = "config.yml",
  env         = Sys.getenv("APP_ENV", "default"),
  option_name = "app.config"
) {
  if (!file.exists(file_path)) {
    stop(sprintf("Configuration file not found at '%s'", file_path))
  }

  config_list <- yaml::read_yaml(file_path)
  if (!env %in% names(config_list)) {
    stop(sprintf("Environment '%s' not found in config file", env))
  }
  cfg <- config_list[[env]]

  options(setNames(list(cfg), option_name))
  return(cfg)
}

#' Retrieve Configuration Value
#'
#' Retrieves a single configuration value from the loaded options by using
#' a dot-separated key path (e.g. "db.host").
#'
#' @title Get configuration value
#' @param key Character. Dot-separated key path to the desired setting.
#' @param option_name Character. Name under which the config list is stored in options(). Defaults to "app.config".
#' @return The value at the specified key, or NULL if not found.
#' @examples
#' \dontrun{
#' # after load_config()
#' host <- get_config("db.host")
#' }
#' @rdname Config
#' @export
get_config <- function(
  key,
  option_name = "app.config"
) {
  cfg <- getOption(option_name)
  if (is.null(cfg)) {
    stop(sprintf("No configuration loaded under option '%s'", option_name))
  }

  parts <- strsplit(key, "\\.")[[1]]
  val <- cfg
  for (p in parts) {
    if (!is.list(val) || !p %in% names(val)) {
      warning(sprintf("Config key '%s' not found", key))
      return(NULL)
    }
    val <- val[[p]]
  }
  return(val)
}
