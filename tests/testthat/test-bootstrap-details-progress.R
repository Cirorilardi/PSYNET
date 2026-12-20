test_that("Bootstrap Details reports the completed batch during the next procedure", {
  skip_if_not_installed("RProtoBuf")
  fixture <- native_fixture()
  directory <- tempfile("psynet-details-")
  withr::defer(unlink(directory, recursive = TRUE))
  open_analysis <- function(count) {
    analysis <- native_instance(directory, fixture, list(
      nBoot = count, nCore = 1L, runBootstrap = TRUE, useNpn = TRUE,
      computeStrength = TRUE, computeExpectedInfluence = FALSE,
      computeCloseness = FALSE, computeBetweenness = FALSE,
      tableBootstrapDetails = TRUE, plotDistributions = FALSE
    ))$analysis
    analysis$init()
    analysis$.load()
    analysis$postInit()
    analysis
  }
  previous <- open_analysis(4L)
  previous$run()
  previous$.save()

  current <- open_analysis(6L)
  checkpoint <- NULL
  current$.setCheckpoint(function(raw) {
    packet <- RProtoBuf::read(jamovi.coms.AnalysisResponse, raw)
    elements <- packet$results$group$elements
    names(elements) <- vapply(elements, function(element) element$name, character(1))
    progress <- vapply(elements$statusNotice$group$elements, function(item) item$notice$content, character(1))
    if (any(startsWith(progress, "Case-Dropping Bootstrap"))) checkpoint <<- elements$bootstrapDetails$table
    NULL
  })
  current$run()
  expect_true(current$complete)
  expect_false(is.null(checkpoint))
  columns <- lapply(checkpoint$columns, function(column) vapply(column$cells, function(cell) cell$s, character(1)))
  names(columns) <- vapply(checkpoint$columns, function(column) column$name, character(1))
  values <- function(procedure, detail) columns$Value[columns$Procedure == procedure & columns$Detail == detail]
  expect_identical(values("Nonparametric", "Configuration"), "Current settings")
  expect_identical(values("Nonparametric", "Requested resamples"), "6")
  expect_identical(values("Case-dropping", "Configuration"), "Saved settings")
  expect_identical(values("Case-dropping", "Requested resamples"), "4")
  notes <- vapply(checkpoint$notes, function(note) note$note, character(1))
  expect_true(any(startsWith(notes, "Nonparametric bootstrap: The normal-score transformation")))
  expect_true(any(startsWith(notes, "Case-dropping bootstrap (saved settings): The normal-score transformation")))
})
