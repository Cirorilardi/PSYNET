test_that("partial batches are retried once on request and replace only their own rows", {
  fixture <- native_fixture()
  selected <- fixture$metrics$bootstrap_indices
  eligible <- fixture$metrics$eligible_indices
  plan <- PSYNET:::psynet_bootstrap_plan
  merge <- PSYNET:::psynet_bootstrap_merge
  for (procedure in c("nonparametric", "case")) {
    complete <- if (procedure == "case") fixture$case_result else fixture$edge_result
    partial <- complete
    partial$run_metadata$status <- "Incomplete"
    partial$run_metadata$completed_n_boot <- 38L
    partial$run_metadata$table_n_boot <- 38L
    pending <- c(if (procedure == "nonparametric") "edge", eligible)
    first <- merge(NULL, partial, plan(NULL, procedure, "M", 40L, selected, TRUE),
                   procedure, fixture$core, "M", 40L, selected, eligible)
    expect_setequal(first$incomplete, pending)
    expect_setequal(first$available, setdiff(selected, eligible))
    expect_false(plan(first, procedure, "M", 40L, selected, TRUE)$run)
    expect_false(plan(first, procedure, "M", 40L, selected, FALSE, TRUE)$run)
    retry <- plan(first, procedure, "M", 40L, selected, TRUE, TRUE)
    expect_setequal(retry$missing, eligible)
    expect_true(retry$run)
    expect_identical(retry$replace_edge, procedure == "nonparametric")

    # Also read the same incomplete batch in the original 1.8.8 envelope.
    legacy <- first
    legacy$incomplete <- NULL
    legacy$available <- selected
    expect_setequal(plan(legacy, procedure, "M", 40L, selected, TRUE)$incomplete, pending)

    recovered <- merge(first, complete, retry, procedure, fixture$core, "M", 40L, retry$missing, eligible)
    expect_length(recovered$incomplete, 0)
    expect_setequal(recovered$available, selected)
    expect_false(plan(recovered, procedure, "M", 40L, selected, TRUE, TRUE)$run)
    expect_identical(recovered$batches[[1L]], first$batches[[1L]])
    expect_length(recovered$batches, 2L)
    if (procedure == "case") {
      expect_equal(nrow(recovered$res$cs_table), nrow(complete$cs_table))
      expect_false(anyDuplicated(recovered$res$cs_table$Metric) > 0L)
      expect_equal(nrow(recovered$res$stability_curve), nrow(complete$stability_curve))
    } else {
      expect_equal(nrow(recovered$res$pairwise_differences), nrow(complete$pairwise_differences))
      expect_identical(recovered$res$edge_accuracy_table, complete$edge_accuracy_table)
      expect_false(plan(first, procedure, "M", 40L, character(), TRUE)$run)
      expect_true(plan(first, procedure, "M", 40L, character(), TRUE, TRUE)$run)
    }
  }

  # Nonfinite individual statistics are reported separately from a missing
  # recorded statistic. A deterministic ineligible metric does not retry.
  incomplete <- fixture$edge_result
  incomplete$statistic_counts <- subset(incomplete$statistic_counts, Metric != "strength")
  incomplete$statistic_counts$Finite <- 0L
  saved <- merge(NULL, incomplete, plan(NULL, "nonparametric", "M", 40L, selected, TRUE),
                 "nonparametric", fixture$core, "M", 40L, selected, eligible)
  expect_identical(saved$incomplete, "strength")
  expect_false(plan(saved, "nonparametric", "M", 40L, selected, TRUE, TRUE)$replace_edge)

  # A later partial metric must never replace a previously completed edge batch.
  p <- plan(NULL, "nonparametric", "M", 40L, "strength", TRUE)
  initial <- merge(NULL, fixture$edge_result, p, "nonparametric", fixture$core, "M", 40L, "strength")
  more <- plan(initial, "nonparametric", "M", 40L, c("strength", "closeness"), TRUE)
  partial <- fixture$edge_result
  partial$run_metadata$status <- "Incomplete"
  partial$edge_accuracy_table$Estimate <- 999
  added <- merge(initial, partial, more, "nonparametric", fixture$core, "M", 40L, more$missing)
  expect_identical(added$incomplete, "closeness")
  expect_identical(added$res$edge_accuracy_table, initial$res$edge_accuracy_table)
  retry <- plan(added, "nonparametric", "M", 40L, c("strength", "closeness"), TRUE, TRUE)
  expect_identical(retry$missing, "closeness")
  expect_false(retry$replace_edge)
  recovered <- merge(added, fixture$edge_result, retry, "nonparametric", fixture$core, "M", 40L, retry$missing)
  expect_identical(recovered$res$edge_accuracy_table, initial$res$edge_accuracy_table)
  expect_length(recovered$incomplete, 0)

})

test_that("native Run holds an incomplete bootstrap through redisplay and retries after OFF/ON", {
  skip_if_not_installed("RProtoBuf")
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-incomplete-")
  withr::defer(unlink(directory, recursive = TRUE))
  edge_calls <- case_calls <- 0L
  local_mocked_bindings(
    psynet_run_core = function(...) fixture$core,
    psynet_run_metrics = function(...) fixture$metrics,
    psynet_prepare_bootstrap = function(...) list(),
    psynet_run_boot_edges = function(...) {
      edge_calls <<- edge_calls + 1L
      if (edge_calls == 2L) stop("Transient fixture failure.")
      result <- fixture$edge_result
      if (edge_calls == 1L) {
        result$run_metadata$status <- "Incomplete"
        result$run_metadata$completed_n_boot <- 38L
        result$run_metadata$table_n_boot <- 38L
      }
      result
    },
    psynet_run_boot_case = function(...) {
      case_calls <<- case_calls + 1L
      fixture$case_result
    }, .package = "PSYNET"
  )
  run <- function(enabled, color = "black") {
    a <- native_instance(directory, fixture, list(runBootstrap = enabled, nodeColor = color))$analysis
    a$init()
    a$.load()
    a$postInit()
    a$run()
    expect_true(a$complete)
    a$.save()
    a
  }
  first <- run(TRUE)
  expect_equal(c(edge_calls, case_calls), c(1L, 1L))
  expect_true(any(vapply(first$results$bootstrapNotice$items,
                         function(item) grepl("Incomplete", item$content), logical(1))))
  original_case <- first$results$bootCaseState$state
  styled <- run(TRUE, "steelblue")
  paused <- run(FALSE)
  expect_equal(c(edge_calls, case_calls), c(1L, 1L))
  expect_identical(styled$results$bootEdgeState$state, paused$results$bootEdgeState$state)
  failed <- run(TRUE)
  expect_equal(c(edge_calls, case_calls), c(2L, 1L))
  expect_identical(failed$results$bootEdgeState$state, paused$results$bootEdgeState$state)
  expect_true(any(vapply(failed$results$statusNotice$items,
                         function(item) grepl("Transient fixture failure", item$content), logical(1))))
  run(TRUE, "steelblue")
  expect_equal(c(edge_calls, case_calls), c(2L, 1L))
  paused <- run(FALSE)
  expect_true(any(vapply(paused$results$statusNotice$items,
    function(item) grepl("Enable Run bootstrap to try again", item$content, fixed = TRUE), logical(1))))
  resumed <- run(TRUE)
  expect_equal(c(edge_calls, case_calls), c(3L, 1L))
  expect_length(resumed$results$bootEdgeState$state$incomplete, 0)
  expect_identical(resumed$results$bootCaseState$state, original_case)
  expect_identical(resumed$results$pairwiseDifferences$rowCount, first$results$pairwiseDifferences$rowCount)
  run(TRUE)
  expect_equal(c(edge_calls, case_calls), c(3L, 1L))
})

test_that("native table synchronization reuses rows and restores an empty dynamic table", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-table-writes-")
  withr::defer(unlink(directory, recursive = TRUE))
  writes <- character()
  original <- PSYNET:::psynet_fill_table
  local_mocked_bindings(psynet_fill_table = function(results, id, ...) {
    writes <<- c(writes, id)
    original(results, id, ...)
  }, .package = "PSYNET")
  a <- native_instance(directory, fixture)$analysis
  a$init()
  native_seed_results(a, fixture)
  a$postInit()
  expect_true("pairwiseDifferences" %in% writes)
  expected <- a$results$pairwiseDifferences$asDF
  writes <- character()
  a$postInit()
  expect_length(writes, 0L)
  expect_identical(a$results$pairwiseDifferences$asDF, expected)
  a$results$pairwiseDifferences$deleteRows()
  a$postInit()
  expect_identical(writes, "pairwiseDifferences")
  expect_identical(a$results$pairwiseDifferences$asDF, expected)
})

test_that("a displayed partial expected-influence bootstrap keeps its interpretation", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  dir <- tempfile("psynet-partial-ei-")
  withr::defer(unlink(dir, recursive = TRUE))
  a <- native_instance(dir, fixture, list(tableNodeMetrics = FALSE, plotCentralityRaw = FALSE,
    plotCentralityZ = FALSE, plotCentralityDiff = FALSE, tableCentralityStability = FALSE,
    plotCentralityStability = FALSE, tablePairwiseDifferences = TRUE))$analysis
  a$init()
  native_seed_results(a, fixture)
  s <- a$results$bootEdgeState$state
  s$incomplete <- "expectedInfluence"
  s$available <- setdiff(s$available, s$incomplete)
  a$results$bootEdgeState$setState(s)
  a$postInit()
  expect_false(a$results$nodeMetrics$visible)
  expect_true(a$results$pairwiseDifferences$visible)
  expect_true(any(vapply(a$results$statusNotice$items,
                         function(item) grepl("One-step expected influence", item$content), logical(1))))
})

test_that("hidden bootstrap tables defer their contents until requested", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-hidden-tables-")
  withr::defer(unlink(directory, recursive = TRUE))
  calls <- character()
  format_metric <- PSYNET:::psynet_format_metric_column
  cs_table <- PSYNET:::psynet_bootstrap_cs_table
  local_mocked_bindings(
    psynet_format_metric_column = function(data) {
      calls <<- c(calls, "format")
      format_metric(data)
    },
    psynet_bootstrap_cs_table = function(cache, selected) {
      calls <<- c(calls, "cs")
      cs_table(cache, selected)
    }, .package = "PSYNET"
  )

  changes <- list(tableCentralityStability = FALSE, tableEdgeAccuracy = FALSE,
                  tablePairwiseDifferences = FALSE, tableBootstrapDetails = FALSE)
  hidden <- native_instance(directory, fixture, changes)$analysis
  hidden$init()
  native_seed_results(hidden, fixture)
  hidden$postInit()
  expect_length(calls, 0L)
  expect_false(hidden$results$pairwiseDifferences$visible)
  expect_true(hidden$results$plots$plotEdgeAccuracyImg$visible)
  hidden$.save()

  shown <- native_instance(directory, fixture)$analysis
  shown$init()
  shown$.load()
  shown$postInit()
  expect_equal(sum(calls == "cs"), 1L)
  expect_equal(sum(calls == "format"), 2L)
  expect_equal(shown$results$pairwiseDifferences$rowCount, nrow(fixture$edge_result$pairwise_differences))
  expect_no_error(shown$serialize(final = TRUE))
})

test_that("descriptive node settings preserve the edge accuracy image on restore", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-edge-accuracy-")
  withr::defer(unlink(directory, recursive = TRUE))
  initial <- native_instance(directory, fixture)$analysis
  initial$init()
  native_seed_results(initial, fixture)
  initial$postInit()
  edge_image <- initial$results$plots$plotEdgeAccuracyImg
  expect_true(initial$.createImage(".plotEdgeAccuracy", edge_image))
  path <- edge_image$filePath
  expect_type(path, "character")
  initial$.save()

  for (name in c("computeDegree", "computeNodeMeanWeight", "computePredictability")) {
    changes <- stats::setNames(list(!isTRUE(initial$options$get(name))), name)
    restored <- native_instance(directory, fixture, changes)$analysis
    restored$init()
    restored$.load()
    expect_identical(restored$results$plots$plotEdgeAccuracyImg$filePath, path, info = name)
    restored$postInit()
    expect_identical(restored$results$plots$plotEdgeAccuracyImg$filePath, path, info = name)
  }
})
