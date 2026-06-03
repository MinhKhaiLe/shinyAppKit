test_that("scaffold_module_assets_api writes into the module assets directory", {
  root <- withr::local_tempdir()
  module_dir <- file.path(root, "R", "modules", "scope_mod")
  dir.create(file.path(module_dir, "assets"), recursive = TRUE)
  writeLines("body {}", file.path(module_dir, "assets", "scope.css"))

  out <- scaffold_module_assets_api(
    module_name = "scope_mod",
    module_dir = module_dir,
    kinds = "CSS",
    api_location = "assets",
    overwrite = TRUE
  )

  expect_true(file.exists(out))
  expect_equal(normalizePath(out, winslash = "/", mustWork = TRUE),
               normalizePath(file.path(module_dir, "assets", "assets_api.R"), winslash = "/", mustWork = TRUE))
})

