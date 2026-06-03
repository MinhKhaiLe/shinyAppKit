test_that("use_workflow_contract writes and validates governed workflow evidence", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: workflowapp",
    "Title: Workflow App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  action <- use_workflow_contract(root, app_name = "Workflow App")
  path <- file.path(root, "governance", "shinyappkit-workflows.yml")
  contract <- shinyappkit_workflow_contract(root)
  workflows <- shinyappkit_workflows(contract)
  validation <- validate_workflow_contract(root)

  expect_equal(action$action, "written")
  expect_true(file.exists(path))
  expect_s3_class(contract, "shinyappkit_workflow_contract")
  expect_s3_class(validation, "shinyappkit_workflow_validation")
  expect_true(validation$passed)
  expect_true(all(c("decision_review", "incident_triage", "release_promotion") %in% workflows$id))
  expect_true(all(nzchar(workflows$permission)))
  expect_true("workflow_started" %in% contract$observability$audit_events)
})

test_that("use_workflow_contract is idempotent", {
  root <- withr::local_tempdir()
  writeLines(c(
    "Package: demoapp",
    "Title: Demo App",
    "Version: 0.0.1",
    "Description: Demo app."
  ), file.path(root, "DESCRIPTION"))

  first <- use_workflow_contract(root)
  second <- use_workflow_contract(root)

  expect_equal(first$action, "written")
  expect_equal(second$action, "skipped")
})

test_that("validate_workflow_contract reports missing or incomplete artifacts", {
  root <- withr::local_tempdir()

  missing <- validate_workflow_contract(root)
  expect_false(missing$passed)
  expect_equal(missing$results$id[!missing$results$passed], "file")

  dir.create(file.path(root, "governance"), recursive = TRUE)
  yaml::write_yaml(
    list(
      schema_version = "shinyappkit.workflow.v1",
      app = "Incomplete",
      actors = list(
        business_user = list(label = "Business", role = "viewer", responsibility = "Review")
      )
    ),
    file.path(root, "governance", "shinyappkit-workflows.yml")
  )

  incomplete <- validate_workflow_contract(root)
  expect_false(incomplete$passed)
  expect_true(all(c("actors", "workflows", "states", "slo", "approvals", "rollback", "observability") %in% incomplete$results$id[!incomplete$results$passed]))
})
