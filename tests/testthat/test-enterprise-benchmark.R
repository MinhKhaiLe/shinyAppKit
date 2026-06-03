test_that("benchmark_enterprise_frameworks returns a weighted comparison", {
  benchmark <- benchmark_enterprise_frameworks()

  expect_s3_class(benchmark, "shinyappkit_framework_benchmark")
  expect_named(benchmark, c("profile", "matrix", "score", "gaps", "sources"))
  expect_true(all(c("golem", "rhino", "shinyappkit") %in% benchmark$score$framework))
  expect_true("internationalization" %in% benchmark$matrix$id)
  expect_true("feature_flags" %in% benchmark$matrix$id)
  expect_true("operations_slo" %in% benchmark$matrix$id)
  expect_true("performance_budget" %in% benchmark$matrix$id)
  expect_true("dependency_inventory" %in% benchmark$matrix$id)
  expect_true("data_governance" %in% benchmark$matrix$id)
  expect_true("security_controls" %in% benchmark$matrix$id)
  expect_true("workflow_contract" %in% benchmark$matrix$id)
  expect_true("action_registry" %in% benchmark$matrix$id)
  expect_true("design_tokens" %in% benchmark$matrix$id)
  expect_true("experience_contract" %in% benchmark$matrix$id)
  expect_true("visual_review" %in% benchmark$matrix$id)
  expect_gt(
    benchmark$score$score[benchmark$score$framework == "shinyappkit"],
    benchmark$score$score[benchmark$score$framework == "rhino"]
  )
  expect_equal(nrow(benchmark$gaps), 0)
  expect_equal(benchmark$score$score[benchmark$score$framework == "shinyappkit"], 100)
  expect_true(any(grepl("appsilon.github.io/rhino", benchmark$sources$url, fixed = TRUE)))
  expect_true(any(grepl("thinkr-open.github.io/golem", benchmark$sources$url, fixed = TRUE)))
})

test_that("regulated benchmark increases governance weights", {
  enterprise <- benchmark_enterprise_frameworks("enterprise")
  regulated <- benchmark_enterprise_frameworks("regulated")

  enterprise_weight <- enterprise$matrix$weight[enterprise$matrix$id == "release_evidence"]
  regulated_weight <- regulated$matrix$weight[regulated$matrix$id == "release_evidence"]

  expect_gt(regulated_weight, enterprise_weight)
})
