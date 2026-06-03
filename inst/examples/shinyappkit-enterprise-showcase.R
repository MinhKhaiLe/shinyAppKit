# Reproducible ShinyAppKit Enterprise Showcase.
#
# Run from a shell:
# Rscript inst/examples/shinyappkit-enterprise-showcase.R

output_dir <- Sys.getenv("SHINYAPPKIT_SHOWCASE_OUTPUT", file.path(getwd(), "governance"))
app_dir <- Sys.getenv(
  "SHINYAPPKIT_SHOWCASE_APP",
  file.path(tempdir(), "shinyappkit-enterprise-showcase")
)

evidence <- shinyAppKit::build_enterprise_showcase_evidence(
  output_dir = output_dir,
  app_dir = app_dir,
  include_session = FALSE,
  overwrite = TRUE
)

cat("\nOpen the generated app with:\n")
cat("shiny::runApp(\"", evidence$app_path, "\")\n", sep = "")
