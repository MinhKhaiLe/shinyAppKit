test_that("build dependency verification ignores R and base namespaces", {
  root <- withr::local_tempdir()
  desc_file <- file.path(root, "DESCRIPTION")

  writeLines(c(
    "Package: dependencyPolicy",
    "Title: Dependency Policy",
    "Version: 0.0.1",
    "Description: Test package.",
    "License: MIT",
    "Depends:",
    "    R (>= 4.1.0)",
    "Imports:",
    "    stats"
  ), desc_file)

  expect_no_error(.build_fail_if_missing_imports(desc_file))

  writeLines(c(
    "Package: dependencyPolicy",
    "Title: Dependency Policy",
    "Version: 0.0.1",
    "Description: Test package.",
    "License: MIT",
    "Imports:",
    "    package_that_should_not_exist_for_shinyappkit_tests"
  ), desc_file)

  expect_error(
    .build_fail_if_missing_imports(desc_file),
    "package_that_should_not_exist_for_shinyappkit_tests"
  )
})

test_that("sandbox reconciliation ignores self and optional app integrations", {
  root <- withr::local_tempdir()
  desc_file <- file.path(root, "DESCRIPTION")

  writeLines(c(
    "Package: shinyAppKit",
    "Title: ShinyAppKit",
    "Version: 0.0.1",
    "Description: Test package.",
    "License: MIT",
    "Enhances:",
    "    shiny4internal (>= 1.1.0)"
  ), desc_file)

  ignore <- .build_reconcile_ignore_packages(desc_file, "shinyAppKit")

  expect_true("shinyAppKit" %in% ignore)
  expect_true("shiny4internal" %in% ignore)
  expect_true("shinytest2" %in% ignore)
})
