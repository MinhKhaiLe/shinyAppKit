test_that("shinyappkit_ops_snapshot summarizes readiness gates and audit evidence", {
  root <- file.path(withr::local_tempdir(), "ops-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Ops Dashboard",
    desc = "Operations snapshot test app.",
    renv = FALSE,
    ci = "github"
  )

  audit_path <- file.path(root, "logs", "audit.jsonl")
  shinyappkit_audit_event(
    "session_start",
    actor = "operator1",
    role = "operator",
    action = "read",
    resource = "ops-dashboard",
    metadata = list(source = "test"),
    path = audit_path
  )

  snapshot <- shinyappkit_ops_snapshot(
    root,
    audit_path = audit_path,
    gates = c("readiness", "benchmark", "frontend")
  )

  expect_s3_class(snapshot, "shinyappkit_ops_snapshot")
  expect_equal(snapshot$health$status, "healthy")
  expect_gte(snapshot$readiness$score, 94)
  expect_true(snapshot$quality_gates$passed)
  expect_true(snapshot$slo$passed)
  expect_equal(snapshot$audit$total_events, 1)
  expect_equal(snapshot$audit$last_event, "session_start")
})

test_that("shinyappkit_ops_snapshot warns on failed audit events", {
  audit_path <- file.path(withr::local_tempdir(), "logs", "audit.jsonl")
  shinyappkit_audit_event(
    "authorization_denied",
    actor = "viewer1",
    role = "viewer",
    action = "deploy",
    resource = "release",
    outcome = "failure",
    metadata = list(reason = "permission_denied"),
    path = audit_path
  )

  root <- file.path(withr::local_tempdir(), "ops-dashboard")
  create_shinyappkit_app(
    path = root,
    title = "Ops Dashboard",
    desc = "Operations snapshot warning app.",
    renv = FALSE,
    ci = "github"
  )

  snapshot <- shinyappkit_ops_snapshot(
    root,
    audit_path = audit_path,
    gates = c("readiness", "benchmark", "frontend")
  )

  expect_equal(snapshot$health$status, "warning")
  expect_equal(snapshot$audit$failure_events, 1)
})

test_that("shinyappkit_ops_panel renders operations health markup", {
  root <- file.path(withr::local_tempdir(), "ops-panel")
  create_shinyappkit_app(
    path = root,
    title = "Ops Panel",
    desc = "Operations panel test app.",
    renv = FALSE,
    ci = "github"
  )

  snapshot <- shinyappkit_ops_snapshot(root, gates = c("readiness", "benchmark", "frontend"))
  panel <- shinyappkit_ops_panel(snapshot)
  html <- paste(as.character(panel), collapse = "\n")

  expect_match(html, "sak-ops-panel", fixed = TRUE)
  expect_match(html, "Operations Health", fixed = TRUE)
  expect_match(html, "Quality Gates", fixed = TRUE)
  expect_match(html, "Operations SLO", fixed = TRUE)
  expect_match(html, "Audit Tail", fixed = TRUE)
  expect_match(html, "Readiness", fixed = TRUE)
})

test_that("ops_snapshot quality gate passes for governed ShinyAppKit apps", {
  root <- file.path(withr::local_tempdir(), "ops-gates")
  create_shinyappkit_app(
    path = root,
    title = "Ops Gates",
    desc = "Operations quality gate app.",
    renv = FALSE,
    ci = "github"
  )

  gates <- run_enterprise_quality_gates(root, gates = "ops_snapshot", quiet = TRUE)

  expect_s3_class(gates, "shinyappkit_quality_gates")
  expect_true(gates$passed)
  expect_equal(gates$score, 100)
  expect_equal(gates$results$gate, "ops_snapshot")
})
