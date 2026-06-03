#' Initialize a standardized Docker deployment setup for Shiny applications
#'
#' Bootstraps a complete Docker-based deployment configuration for a Shiny project.
#' The function generates the infrastructure files required to build, test,
#' and deploy the application in a containerized environment.
#'
#' The goal is to remove manual setup work and enforce a consistent deployment
#' architecture across projects.
#'
#' # Mental model
#'
#' A Shiny deployment consists of three layers:
#'
#' * **Application** - the Shiny code inside the repository
#' * **Container runtime** - Docker image executing the app
#' * **CI/CD pipeline** - automated build and deployment workflow
#'
#' `init_docker_setup()` creates the configuration files that connect these layers.
#'
#' After initialization, the repository contains everything required to:
#'
#' * build a Docker image
#' * run the Shiny app inside a container
#' * integrate the project into a CI/CD pipeline
#'
#' # Files generated
#'
#' The following files are created in the project root:
#'
#' * **Dockerfile** - container specification used to build the Shiny runtime image
#' * **Jenkinsfile** - CI/CD pipeline definition for automated builds and tests
#' * **shiny-server.conf** - configuration for the Shiny Server runtime
#' * **quality.yml** - environment configuration for development and testing
#' * **productive.yml** - environment configuration for production deployment
#'
#' If a `renv.lock` file is present, repository URLs may be rewritten to match
#' the internal package infrastructure.
#'
#' # Design rules
#'
#' The setup assumes:
#'
#' * Docker is used as the deployment runtime
#' * CI/CD is managed via Jenkins pipelines
#' * configuration files live in the project root
#'
#' The generated files provide a **starting point** and may be adjusted after
#' initialization if project-specific requirements exist.
#'
#' @param path Character scalar. Root directory of the Shiny project.
#' Defaults to the current working directory.
#'
#' @param data_rights Integer. File permission mode applied to data directories
#' inside the Docker container. Default is `755`.
#'
#' @param app_port Integer. Port on which the Shiny application will run
#' inside the container. Default is `3838`.
#'
#' @return
#' No return value. The function writes configuration files to the project
#' directory.
#'
#' @examples
#' \dontrun{
#'
#' init_docker_setup()
#'
#' init_docker_setup(
#'   path = "my_shiny_project",
#'   data_rights = 755,
#'   app_port = 3838
#' )
#'
#' }
#'
#' @export
init_docker_setup <- function(path = getwd(), data_rights = 755, app_port = 3838) {
  # Step 1: Generate Dockerfile with the specified data permissions
  message("Generating Dockerfile...")
  set_dockerfile(path = path, data_rights = data_rights)

  # Step 2: Generate Jenkinsfile for CI/CD pipeline integration
  message("Generating Jenkinsfile...")
  build_jenkinsfile(path = path)

  # Step 3: Generate shiny-server configuration for the specified app port
  message("Generating shiny-server.conf...")
  set_shiny_conf(path = path, app_port = app_port)

  # Step 4: Generate quality.yml configuration for testing and development environments
  message("Generating quality.yml for testing and development...")
  build_quality_yml(path = path)

  # Step 5: Generate productive.yml configuration for production deployment
  message("Generating productive.yml for production deployment...")
  build_productive_yml(path = path)

  # Step 6: Update Internal URLs in renv.lock if applicable
  if (file.exists(file.path(path, "renv.lock")))
  tryCatch(
    update_repository_metadata(file.path(path, "renv.lock")),
    error = function(cond) {
      message("Failed to update Internal URLs in renv.lock during Docker setup.")
      message("Error: ", conditionMessage(cond))
      NULL
    }
  )

  message("Docker deployment files successfully created at ", path)
}
