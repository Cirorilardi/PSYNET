test_that("bootstrap notices follow each requested procedure through a change of settings", {
  skip_if_not_installed("RProtoBuf")
  fixture <- native_fixture()
  directory <- tempfile("psynet-notices-")
  withr::defer(unlink(directory, recursive = TRUE))

  messages <- function(a) {
    vapply(a$results$bootstrapNotice$items, function(item) item$content, character(1))
  }
  history <- list()
  draw <- PSYNET:::psynet_observed_boot
  local_mocked_bindings(
    psynet_observed_boot = function(net, type, ...) {
      history[[length(history) + 1L]] <<- list(type = type, messages = messages(active))
      draw(net, type, ...)
    }, .package = "PSYNET"
  )
  active <- NULL
  run <- function(count, enabled, strength = TRUE, show_tables = TRUE, show_plot = TRUE) {
    changes <- list(nBoot = count, nCore = 1L, runBootstrap = enabled,
      computeStrength = strength, computeExpectedInfluence = FALSE,
      computeCloseness = FALSE, computeBetweenness = FALSE,
      tableBootstrapDetails = show_tables, tableEdgeAccuracy = FALSE,
      tablePairwiseDifferences = FALSE, tableCentralityStability = FALSE,
      plotEdgeAccuracy = show_plot, plotCentralityStability = FALSE,
      plotEdgeDiff = FALSE, plotCentralityDiff = FALSE)
    active <<- native_instance(directory, fixture, changes)$analysis
    active$init()
    active$.load()
    active$postInit()
    active$run()
    expect_true(active$complete)
    active$.save()
    active
  }
  run(4L, TRUE)
  expect_length(history, 2L)
  plots_only <- run(5L, FALSE, show_tables = FALSE)
  stale <- messages(plots_only)
  expect_true(plots_only$results$bootstrapNotice$visible)
  expect_true(any(grepl("Nonparametric.*4 requested resamples", stale)))
  expect_true(any(grepl("Case-dropping.*4 requested resamples", stale)))
  expect_false("bootstrapPlotNotice" %in% names(plots_only$results$plots$items))

  hidden <- run(5L, FALSE, show_tables = FALSE, show_plot = FALSE)
  expect_false(hidden$results$bootstrapNotice$visible)
  expect_length(history, 2L)
  complete <- run(5L, TRUE)
  expect_identical(vapply(history, function(event) event$type, character(1)),
    c("nonparametric", "case", "nonparametric", "case"))
  expect_false(any(grepl("Enable Run bootstrap", history[[3L]]$messages)))
  expect_false(any(grepl("Nonparametric.*4 requested resamples", history[[4L]]$messages)))
  expect_false(any(grepl("4 requested resamples", messages(complete))))
  expect_identical(complete$results$bootEdgeState$state$n_boot, 5L)
  expect_identical(complete$results$bootCaseState$state$n_boot, 5L)

  edges_only <- run(6L, TRUE, strength = FALSE)
  expect_length(history, 5L)
  expect_identical(history[[5L]]$type, "nonparametric")
  expect_false(any(grepl("Case-dropping", messages(edges_only), fixed = TRUE)))
  expect_identical(edges_only$results$bootEdgeState$state$n_boot, 6L)
  expect_identical(edges_only$results$bootCaseState$state, complete$results$bootCaseState$state)
})
