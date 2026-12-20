test_that("native postInit restores result-driven tables and exports without run", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-")
  withr::defer(unlink(directory, recursive = TRUE))
  initial <- native_instance(directory, fixture)
  initial$analysis$init()
  native_seed_results(initial$analysis, fixture)
  initial$analysis$results$bootDisplayState$setState(list(failure = list(
    model_key = "fixture_model", n_boot = 40L, n_core = 1L, selected = fixture$metrics$bootstrap_indices,
    messages = "A previous bootstrap attempt could not be completed."
  )))
  initial$analysis$postInit()
  tables <- names(PSYNET:::psynet_table_clear)
  tables <- tables[vapply(tables, function(name) initial$analysis$results$get(name)$visible, logical(1))]
  expected <- lapply(tables, function(name) initial$analysis$results$get(name)$asDF)
  names(expected) <- tables
  expect_gt(nrow(expected$pairwiseDifferences), 0L)
  initial$analysis$.save()

  restored <- native_instance(directory, fixture)
  restored$analysis$init()
  restored$analysis$.load()
  expect_identical(restored$analysis$results$edgeAccuracy$rowCount, 0)
  restored$analysis$postInit()
  expect_identical(restored$reads$full, 0L)
  expect_null(restored$analysis$data)
  expect_true(any(vapply(restored$analysis$results$statusNotice$items,
                        function(notice) inherits(notice, "Notice") && grepl("previous bootstrap attempt", notice$content), logical(1))))
  for (name in tables) {
    table <- restored$analysis$results$get(name)
    expect_s3_class(table, "Table")
    expect_identical(table$asDF, expected[[name]], info = name)
  }
  expect_true(any(vapply(restored$analysis$results$networkSummary$columns,
                        function(column) identical(column$type, "integer"), logical(1))))
  expect_no_error(restored$analysis$serialize(final = TRUE))
  expect_no_error(restored$analysis$.createImages())
  expect_identical(restored$reads$full, 1L)
  expect_true(file.exists(file.path(directory, "resources",
    restored$analysis$results$plots$plotDistributionsImg$filePath)))
})

test_that("clearWith regenerates an image from unchanged cached results", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-style-")
  withr::defer(unlink(directory, recursive = TRUE))
  first <- native_instance(directory, fixture, list(nodeColor = "steelblue"))
  first$analysis$init()
  native_seed_results(first$analysis, fixture)
  first$analysis$postInit()
  first$analysis$.createImage(".plotNetwork", first$analysis$results$plots$plotNetworkImg)
  expect_false(is.null(first$analysis$results$plots$plotNetworkImg$filePath))
  first$analysis$.save()
  saved <- first$analysis$results$bootEdgeState$state
  changed <- native_instance(directory, fixture, list(nodeSize = 10, nodeColor = "invalid color"))
  changed$analysis$init()
  changed$analysis$.load()
  image <- changed$analysis$results$plots$plotNetworkImg
  expect_null(image$filePath)
  changed$analysis$postInit()
  expect_identical(image$state$style$nodeSize, 10)
  expect_identical(image$state$style$nodeColor, "steelblue")
  expect_true(any(vapply(changed$analysis$results$statusNotice$items,
                        function(notice) inherits(notice, "Notice") && grepl("Invalid color", notice$content), logical(1))))
  expect_identical(changed$analysis$results$bootEdgeState$state, saved)
  expect_true(changed$analysis$.createImage(".plotNetwork", image))
  expect_identical(changed$reads$full, 0L)
})

test_that("the first network render ignores legacy code and rejects unsafe state", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-security-")
  withr::defer(unlink(directory, recursive = TRUE))
  target <- native_instance(directory, fixture)
  target$analysis$init()
  native_seed_results(target$analysis, fixture)
  image <- target$analysis$results$plots$plotNetworkImg
  style <- stats::setNames(lapply(PSYNET:::psynet_style_options, target$analysis$options$get),
                           PSYNET:::psynet_style_options)
  image$setState(list(style = style))
  core <- target$analysis$results$coreState$state
  core$core$network_draw_spec <- list(defaults = quote(stop("Legacy defaults executed")),
                                      draw = quote(stop("Legacy drawing executed")))
  target$analysis$results$coreState$setState(core)
  expect_true(target$analysis$.createImage(".plotNetwork", image))

  hostile_directory <- tempfile("psynet-native-hostile-")
  withr::defer(unlink(hostile_directory, recursive = TRUE))
  hostile <- native_instance(hostile_directory, fixture)
  hostile$analysis$init()
  native_seed_results(hostile$analysis, fixture)
  hostile$analysis$results$plots$plotNetworkImg$setState(list(style = style))
  sentinel <- new.env(parent = emptyenv())
  sentinel$accessed <- FALSE
  value <- new.env(parent = emptyenv())
  makeActiveBinding("core", function() { sentinel$accessed <- TRUE; fixture$core }, value)
  hostile$analysis$results$coreState$setState(value)
  expect_error(hostile$analysis$.createImage(".plotNetwork", hostile$analysis$results$plots$plotNetworkImg),
               "unsupported data")
  expect_false(sentinel$accessed)
  hostile$analysis$results$coreState$setState(list(core = fixture$core))
  hostile$analysis$results$plots$plotNetworkImg$setState(structure(list(style = style), class = "unsupported"))
  expect_error(hostile$analysis$.createImage(".plotNetwork", hostile$analysis$results$plots$plotNetworkImg),
               "unsupported data")
  expect_false(sentinel$accessed)
})

test_that("Solid accepts historical text counts before validation and requires a new Run command", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-legacy-")
  withr::defer(unlink(directory, recursive = TRUE))
  for (value in c("", "40", "40\n", "invalid", "2147483648")) {
    for (enabled in c(TRUE, FALSE)) {
      target <- native_instance(directory, fixture, list(runBootstrap = enabled), raw_boot = value)
      expect_s3_class(target$analysis, "psynetClass")
      expect_no_error(target$analysis$init())
      expect_identical(target$analysis$options$nBoot, if (value == "40") 40L else 1000L)
      expect_false(target$analysis$options$runBootstrap)
      expect_identical(target$analysis$options$eval("(nBoot)"), target$analysis$options$nBoot)
      expect_false(target$analysis$options$eval("(runBootstrap)"))
      expect_no_error(target$analysis$postInit())
      expect_identical(target$reads$full, 0L)
      expect_null(target$analysis$results$bootEdgeState$state)
    }
  }
  target <- native_instance(directory, fixture, list(runBootstrap = TRUE))
  expect_true(target$analysis$options$runBootstrap)
  headless <- native_instance(directory, fixture, list(runBootstrap = TRUE), raw_boot = "40", dataset_id = "")
  expect_no_error(headless$analysis$init())
  expect_identical(headless$analysis$options$nBoot, 40L)
  expect_false(headless$analysis$options$runBootstrap)
  expect_error(PSYNET::psynet(data = fixture$data, nodes = c("D", "B", "A", "C"), nBoot = "40",
                              runBootstrap = TRUE), "non-numeric")
})

test_that("verified historical results survive headless restore, export and run", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  directory <- tempfile("psynet-native-restore-legacy-")
  withr::defer(unlink(directory, recursive = TRUE))
  old <- native_instance(directory, fixture, list(runBootstrap = TRUE), raw_boot = "40")$analysis
  old$init()
  native_seed_results(old, fixture, legacy = TRUE)
  old$.save()
  original_edge <- old$results$bootEdgeState$state
  original_case <- old$results$bootCaseState$state
  restored <- native_instance(directory, fixture, list(runBootstrap = TRUE), raw_boot = "40")
  analysis <- restored$analysis
  analysis$init()
  analysis$.load()
  expect_null(analysis$results$coreState$state$schema)
  analysis$postInit()
  expect_identical(restored$reads$full, 1L)
  expect_identical(analysis$results$coreState$state$source_version, "0.21.33")
  expect_false(analysis$options$runBootstrap)
  expect_identical(analysis$results$bootEdgeState$state$batches, original_edge$batches)
  expect_identical(analysis$results$bootCaseState$state$batches, original_case$batches)
  expect_identical(analysis$results$bootEdgeState$state$res, original_edge$res)
  expect_identical(analysis$results$bootCaseState$state$res, original_case$res)
  expect_false(identical(analysis$results$bootEdgeState$state$key, original_edge$key))
  expect_true(analysis$results$edgeAccuracy$visible)
  expect_true(analysis$results$centralityStability$visible)
  expect_gt(nrow(analysis$results$edgeAccuracy$asDF), 0L)
  exported <- tempfile(fileext = ".pdf")
  withr::defer(unlink(exported))
  expect_no_error(analysis$.savePart(exported, "plots/plotNetworkImg"))
  expect_gt(file.size(exported), 0)
  expect_no_error(analysis$run())
  expect_identical(analysis$results$bootEdgeState$state$res, original_edge$res)

  # A numeric count alone (for example after opening the options panel) must not prevent adoption.
  typed <- native_instance(directory, fixture)$analysis
  typed$init()
  typed$.load()
  typed$postInit()
  expect_identical(typed$results$coreState$state$source_version, "0.21.33")
  expect_true(typed$results$edgeAccuracy$visible)

  # nLambda affects auxiliary sensitivity output but does not change the pcor bootstrap model.
  for (raw in list("40", NULL)) {
    other_grid <- native_instance(directory, fixture, list(nLambda = 88L), raw_boot = raw)$analysis
    other_grid$init()
    other_grid$.load()
    expect_null(other_grid$results$coreState$state)
    other_grid$postInit()
    expect_identical(other_grid$results$bootEdgeState$state$key, analysis$results$bootEdgeState$state$key)
    expect_identical(other_grid$results$bootEdgeState$state$batches, original_edge$batches)
  }

  original_fixture <- fixture
  fixture$data[1L, 1L] <- fixture$data[1L, 1L] + 1
  changed <- native_instance(directory, fixture, list(runBootstrap = TRUE), raw_boot = "40")$analysis
  changed$init()
  changed$.load()
  changed$postInit()
  expect_null(changed$results$coreState$state)
  expect_false(changed$results$networkSummary$visible)
  expect_false(changed$results$plots$plotNetworkImg$visible)
  expect_false(changed$options$runBootstrap)
  expect_false(changed$results$edgeAccuracy$visible)
  expect_identical(changed$results$bootEdgeState$state$key, original_edge$key)
  changed$.save()
  reverted <- native_instance(directory, original_fixture)$analysis
  reverted$init()
  reverted$.load()
  reverted$postInit()
  expect_identical(reverted$results$bootEdgeState$state$key, analysis$results$bootEdgeState$state$key)
  expect_identical(reverted$results$bootEdgeState$state$batches, original_edge$batches)
  expect_identical(reverted$results$bootCaseState$state$res, original_case$res)
})
