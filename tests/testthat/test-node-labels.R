test_that("native matrix headers and exported NPN panels retain the selected node names", {
  skip_if_not_installed("RProtoBuf")
  fixture <- native_fixture()
  historical <- readRDS(test_path("fixtures", "public-matrices-0.21.33.rds"))
  fixture$data <- historical$data[seq_len(6L)]
  names(fixture$data) <- c("Test A", "Test-A", "Test.A", "Item [1]",
                           "\u00c9chelle [1]", "\u00c9chelle [2]")
  nodes <- names(fixture$data)[c(6L, 3L, 1L, 4L, 5L, 2L)]
  keys <- c("Node", ".psynet_node_2", "Test.A", "Test A", ".psynet_node_5",
            ".psynet_node_6", "Test-A")
  directory <- tempfile("psynet-node-labels-")
  withr::defer(unlink(directory, recursive = TRUE))
  open_analysis <- function() {
    analysis <- native_instance(directory, fixture, list(nodes = nodes, useNpn = TRUE,
      runBootstrap = FALSE, plotDistributions = TRUE))$analysis
    packet <- analysis$options$asProtoBuf()
    packet$names <- c(packet$names, "results/plots/plotDistributionsImg/widthScale")
    packet$add("options", native_option(1.25))
    analysis$options$fromProtoBuf(packet)
    analysis$init()
    analysis$.load()
    analysis$postInit()
    analysis
  }
  check_matrices <- function(analysis) {
    packet <- RProtoBuf::read(jamovi.coms.AnalysisResponse, analysis$serialize(final = TRUE))
    elements <- packet$results$group$elements
    names(elements) <- vapply(elements, function(element) element$name, "")
    ids <- c(corrMatrixR = "R", partialCorrW = "W", precisionK = "K")
    core <- analysis$results$coreState$state$core
    for (id in names(ids)) {
      columns <- elements[[id]]$table$columns
      public <- analysis$results$get(id)$asDF
      expect_identical(vapply(columns, function(column) column$title, ""), c("Node", nodes))
      expect_identical(vapply(columns, function(column) column$name, ""), keys)
      expect_identical(names(public), keys)
      expect_identical(public[[1L]], nodes)
      expect_identical(vapply(columns[[1L]]$cells, function(cell) cell$s, ""), nodes)
      wire_values <- vapply(columns[-1L], function(column)
        vapply(column$cells, function(cell) cell$d, numeric(1)), numeric(length(nodes)))
      expected <- unname(core[[ids[[id]]]])
      expect_identical(unname(wire_values), expected)
      expect_identical(unname(as.matrix(public[-1L])), expected)
    }
  }

  initial <- open_analysis()
  initial$run()
  expect_true(initial$complete)
  check_matrices(initial)
  draw <- PSYNET:::psynet_draw_distributions
  # Reproduce the PNG and image state saved by the preceding implementation.
  save_old_preview <- function() {
    local_mocked_bindings(psynet_draw_distributions = function(df, ...) {
      names(df) <- make.names(names(df), unique = TRUE)
      draw(df, ...)
    }, .package = "PSYNET")
    image <- initial$results$plots$plotDistributionsImg
    initial$.createImage(".plotDistributions", image)
    image$setState(list(key = initial$results$coreState$state$key))
    file.path(directory, "resources", image$filePath)
  }
  old_path <- save_old_preview()
  old_png <- digest::digest(file = old_path)
  old_size <- initial$results$plots$plotDistributionsImg$size
  expect_identical(old_size$width, 750L)
  old_items <- initial$results$plots$itemNames
  initial$.save()
  native_no_science()
  restored <- open_analysis()
  check_matrices(restored)

  drawn <- NULL
  local_mocked_bindings(psynet_draw_distributions = function(df, measurement_level, use_npn) {
    drawn <<- df
    draw(df, measurement_level, use_npn)
  }, .package = "PSYNET")
  image <- restored$results$plots$plotDistributionsImg
  expect_null(image$filePath)
  expect_identical(image$size, old_size)
  expect_identical(restored$results$plots$itemNames, old_items)
  expect_true(restored$.createImage(".plotDistributions", image))
  expect_identical(names(drawn), nodes)
  expect_false(identical(old_png, digest::digest(file = old_path)))
  restored$.save()
  reopened <- open_analysis()
  preview <- reopened$results$plots$plotDistributionsImg
  expect_identical(preview$filePath, image$filePath)
  expect_false(reopened$.createImage(".plotDistributions", preview))

  drawn <- NULL
  path <- file.path(directory, "distributions.pdf")
  expect_no_error(reopened$.savePart(path, "plots/plotDistributionsImg"))
  expect_gt(file.size(path), 1000)
  expect_identical(names(drawn), nodes)
  expected_scores <- lapply(fixture$data[nodes], function(x) {
    z <- stats::qnorm(rank(x, ties.method = "average") / (length(x) + 1))
    z / stats::sd(z)
  })
  expect_identical(unname(as.list(drawn)), unname(expected_scores))
})

test_that("unchanged NPN and raw distribution previews survive a native reload", {
  skip_if_not_installed("RProtoBuf")
  root <- tempfile("psynet-preview-")
  withr::defer(unlink(root, recursive = TRUE))
  for (npn in c(TRUE, FALSE)) {
    fixture <- native_fixture()
    if (!npn) names(fixture$data)[1L] <- "Item [1]"
    directory <- file.path(root, if (npn) "normal-scores" else "raw")
    open_analysis <- function() {
      analysis <- native_instance(directory, fixture, list(useNpn = npn,
        nodes = names(fixture$data), plotDistributions = TRUE))$analysis
      analysis$init()
      analysis$.load()
      analysis$postInit()
      analysis
    }
    initial <- open_analysis()
    initial$run()
    image <- initial$results$plots$plotDistributionsImg
    expect_true(initial$.createImage(".plotDistributions", image))
    expect_identical(image$state, list(key = initial$results$coreState$state$key))
    initial$.save()
    restored <- open_analysis()
    preview <- restored$results$plots$plotDistributionsImg
    expect_identical(preview$filePath, image$filePath)
    expect_false(restored$.createImage(".plotDistributions", preview))
  }
})
