test_that("a fresh pcor report identifies the sensitivity fits even with their table hidden", {
  fixture <- native_fixture()
  fits <- 0L
  estimate <- PSYNET:::psynet_kernel_estimate
  local_mocked_bindings(psynet_kernel_estimate = function(...) {
    fits <<- fits + 1L
    estimate(...)
  }, .package = "PSYNET")
  gammas <- numeric()
  glasso <- qgraph::EBICglasso
  local_mocked_bindings(EBICglasso = function(S, n, gamma, ...) {
    gammas <<- c(gammas, gamma)
    glasso(S, n, gamma = gamma, ...)
  }, .package = "qgraph")

  result <- PSYNET::psynet(data = fixture$data, nodes = fixture$core$node_names,
    measurementLevel = "continuous", estimationMethod = "pcor", runBootstrap = FALSE,
    tableEdgesSensitivity = FALSE, plotNetwork = FALSE)
  core <- result$coreState$state$core
  expect_false(result$edgesSensitivity$visible)
  expect_identical(fits, 1L)
  expect_identical(gammas, c(0, 0.25, 0.50))
  for (field in c("R", "W", "K", "edge_table"))
    expect_equal(core[[field]], fixture$core[[field]], tolerance = 1e-10)
  expect_identical(core$warnings, fixture$core$warnings)
  expect_length(core$warnings, 2L)
  text <- unname(vapply(result$statusNotice$items, function(x) x$content, character(1)))
  raw <- PSYNET:::psynet_escape_html(core$warnings)
  expect_true(all(paste("Edge sensitivity analysis (EBICglasso).", raw) %in% text))
  expect_false(any(raw %in% text))
})

test_that("warnings from a regularized primary fit or stepwise initialization stay unqualified", {
  fixture <- native_fixture()
  for (method in c("lasso", "ggmModSelect")) {
    result <- PSYNET::psynet(data = fixture$data, nodes = fixture$core$node_names,
      measurementLevel = "continuous", estimationMethod = method, runBootstrap = FALSE,
      tableEdgesSensitivity = FALSE, plotNetwork = FALSE)
    raw <- result$coreState$state$core$warnings
    expect_true(all(fixture$core$warnings %in% raw))
    text <- unname(vapply(result$statusNotice$items, function(x) x$content, character(1)))
    expect_true(all(PSYNET:::psynet_escape_html(raw) %in% text))
    expect_false(any(startsWith(text, "Edge sensitivity analysis (EBICglasso).")))
  }
})

test_that("native legacy restore labels only the known core warnings without fitting again", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  other <- "Another diagnostic mentions lambda < 1."
  fixture$core$warnings <- c(fixture$core$warnings, other)
  directory <- tempfile("psynet-warning-source-")
  withr::defer(unlink(directory, recursive = TRUE))
  old <- native_instance(directory, fixture)$analysis
  old$init()
  native_seed_results(old, fixture, legacy = TRUE)
  old$.save()

  restored <- native_instance(directory, fixture)$analysis
  restored$init()
  restored$.load()
  restored$postInit()
  saved <- restored$results$coreState$state
  expect_identical(saved$source_version, "0.21.33")
  expect_identical(saved$core$warnings, fixture$core$warnings)
  expect_identical(saved$core$W, fixture$core$W)
  expect_true(restored$results$edgesSensitivity$visible)
  text <- unname(vapply(restored$results$statusNotice$items, function(x) x$content, character(1)))
  expected <- paste("Edge sensitivity analysis (EBICglasso).",
                    PSYNET:::psynet_escape_html(fixture$core$warnings[1:2]))
  expect_true(all(expected %in% text))
  expect_true(PSYNET:::psynet_escape_html(other) %in% text)
  expect_equal(sum(startsWith(text, "Edge sensitivity analysis (EBICglasso).")), 2L)
})
