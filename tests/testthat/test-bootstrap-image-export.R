test_that("a direct native SAVE draws only current, visible bootstrap figures", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-bootstrap-export-")
  withr::defer(unlink(directory, recursive = TRUE))
  figures <- c('plots/plotEdgeAccuracyImg', 'plots/plotEdgeDiffImg',
               'plots/plotCentralityDiffImgs/"strength"', 'plots/plotStabilityImg')
  export <- function(a, path) a$.savePart(file.path(directory, "figure.pdf"), path)
  open <- function(options = list()) {
    object <- native_instance(directory, fixture, options)
    object$analysis$init()
    object$analysis$.load()
    object$analysis$postInit()
    object
  }
  seeded <- open()$analysis
  native_seed_results(seeded, fixture)
  seeded$postInit()
  seeded$.save()

  current <- open()
  for (figure in figures) {
    expect_no_error(export(current$analysis, figure))
    expect_gt(file.size(file.path(directory, "figure.pdf")), 1000)
  }
  expect_identical(current$reads$full, 0L)

  rendered <- list()
  local_mocked_bindings(psynet_draw_bootstrap = function(plot, ...) {
    rendered[[length(rendered) + 1L]] <<- plot
    invisible(TRUE)
  }, .package = "PSYNET")
  hidden <- open(list(plotEdgeAccuracy = FALSE, plotEdgeDiff = FALSE,
                      plotCentralityDiff = FALSE, plotCentralityStability = FALSE))
  stale <- open(list(nBoot = 41L))
  for (object in list(hidden, stale)) {
    for (figure in figures) expect_error(export(object$analysis, figure), "unavailable for the current settings")
    expect_identical(object$reads$full, 0L)
  }
  expect_length(rendered, 0L)

  # A direct SAVE can outlive the displayed revision. Exercise the guards
  # while the old image still has its visible flag and published fingerprint.
  analysis <- current$analysis
  edge_image <- analysis$results$plots$plotEdgeAccuracyImg
  edge_state <- edge_image$state
  edge_image$setState(NULL)
  expect_error(export(analysis, figures[1L]), "unavailable for the current settings")
  edge_image$setState(edge_state)
  edge_cache <- analysis$results$bootEdgeState$state
  mismatched <- edge_cache
  mismatched$core_key <- "previous-model"
  analysis$results$bootEdgeState$setState(mismatched)
  expect_error(export(analysis, figures[1L]), "unavailable for the current settings")
  mismatched <- edge_cache
  mismatched$n_boot <- 41L
  analysis$results$bootEdgeState$setState(mismatched)
  expect_error(export(analysis, figures[2L]), "unavailable for the current settings")
  analysis$results$bootEdgeState$setState(edge_cache)

  estimator <- analysis$options$option("estimationMethod")
  estimator$value <- "lasso"
  expect_error(export(analysis, figures[1L]), "unavailable for the current settings")
  estimator$value <- fixture$core$estimation_method
  strength <- analysis$options$option("computeStrength")
  strength$value <- FALSE
  expect_error(export(analysis, figures[3L]), "unavailable for the current settings")
  expect_error(export(analysis, figures[4L]), "unavailable for the current settings")
  metrics <- analysis$results$metricsState$state
  metrics$metrics$bootstrap_indices <- setdiff(metrics$metrics$bootstrap_indices, "strength")
  analysis$results$metricsState$setState(metrics)
  expect_error(export(analysis, figures[3L]), "unavailable for the current settings")
  expect_error(export(analysis, figures[4L]), "unavailable for the current settings")
  expect_length(rendered, 0L)
  analysis$postInit()
  expect_error(export(analysis, figures[3L]), "unavailable for the current settings")
  expect_no_error(export(analysis, figures[4L]))
  expect_length(rendered, 1L)
  expect_false("strength" %in% rendered[[1L]]$metrics)
  expect_identical(current$reads$full, 0L)
})
