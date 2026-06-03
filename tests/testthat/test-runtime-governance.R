test_that("shinyappkit_policy supports role-based permission checks", {
  policy <- shinyappkit_policy()

  expect_s3_class(policy, "shinyappkit_runtime_policy")
  expect_true(shinyappkit_can(policy, "viewer", "read", "app"))
  expect_false(shinyappkit_can(policy, "viewer", "execute", "workflow"))
  expect_true(shinyappkit_can(policy, "operator", "execute", "workflow"))
  expect_true(shinyappkit_can(policy, "admin", "delete", "release"))
  expect_true(shinyappkit_can(policy, NULL, "read", "app"))
})

test_that("shinyappkit_assert_can writes failed authorization audit events", {
  audit_path <- file.path(withr::local_tempdir(), "logs", "audit.jsonl")
  policy <- shinyappkit_policy()

  expect_error(
    shinyappkit_assert_can(
      policy,
      role = "viewer",
      action = "deploy",
      resource = "release",
      actor = "user1",
      audit_path = audit_path
    ),
    "not allowed"
  )

  log <- shinyappkit_read_audit_log(audit_path)
  expect_equal(nrow(log), 1)
  expect_equal(log$event, "authorization_denied")
  expect_equal(log$actor, "user1")
  expect_equal(log$outcome, "failure")
  expect_match(log$metadata, "permission_denied", fixed = TRUE)
})

test_that("shinyappkit_audit_event appends JSONL events and can read the tail", {
  audit_path <- file.path(withr::local_tempdir(), "audit", "events.jsonl")

  first <- shinyappkit_audit_event(
    "session_start",
    actor = "user1",
    role = "operator",
    action = "read",
    resource = "app",
    metadata = list(app = "demo"),
    path = audit_path
  )
  shinyappkit_audit_event(
    "export_downloaded",
    actor = "user1",
    role = "operator",
    action = "read",
    resource = "export",
    metadata = list(rows = 10),
    path = audit_path
  )

  expect_s3_class(first, "shinyappkit_audit_event")
  expect_true(file.exists(audit_path))

  all_events <- shinyappkit_read_audit_log(audit_path)
  last_event <- shinyappkit_read_audit_log(audit_path, n = 1)

  expect_equal(nrow(all_events), 2)
  expect_equal(nrow(last_event), 1)
  expect_equal(last_event$event, "export_downloaded")
  expect_equal(last_event$resource, "export")
  expect_match(last_event$metadata, "\"rows\":10", fixed = TRUE)
})
