sensitivity_fit <- function(input, ratio = 0.01) {
  settings <- input$settings
  PSYNET::psynet(data = input$data, nodes = settings$node_names,
                 measurementLevel = settings$measurement_level, estimationMethod = settings$estimation_method,
                 lambdaMinRatio = ratio, tableEdgesSensitivity = TRUE, runBootstrap = FALSE, plotNetwork = FALSE)
}

test_that("the public analysis accepts minimum lambda ratios strictly between zero and one", {
  cases <- psynet_reference_cases()
  for (id in c("pcor", "lasso", "stepwise", "ordinal")) {
    for (ratio in c(0, 1)) {
      expect_error(sensitivity_fit(cases[[id]], ratio),
                   "^Minimum lambda ratio must be strictly between zero and one\\.$")
    }
    for (ratio in c(0.00001, 0.01, 0.999)) {
      result <- sensitivity_fit(cases[[id]], ratio)
      expect_identical(result$coreState$state$core$lambda_min_ratio, ratio, info = id)
      expect_true(result$edgesSensitivity$visible, info = id)
    }
  }
})

test_that("the sensitivity table uses the same columns and values with either decimal mark", {
  cases <- psynet_reference_cases()
  fit <- function(input, mark) {
    withr::local_options(list(OutDec = mark))
    result <- sensitivity_fit(input)
    expect_identical(getOption("OutDec"), mark)
    expect_true(result$edgesSensitivity$visible)
    result
  }

  for (id in c("pcor", "lasso", "ordinal")) {
    point <- fit(cases[[id]], ".")
    comma <- fit(cases[[id]], ",")
    expected <- point$edgesSensitivity$asDF
    expect_true(all(c("LASSO_gamma_0.25", "LASSO_gamma_0.5") %in% names(expected)))
    expect_identical(comma$edgesSensitivity$asDF, expected, info = id)
    expect_identical(comma$coreState$state$key, point$coreState$state$key, info = id)
    saved <- comma$coreState$state$core$edge_table
    expect_identical(names(saved), chartr(".", ",", names(expected)), info = id)
    expect_identical(saved[["LASSO_gamma_0,25"]], expected[["LASSO_gamma_0.25"]])
    expect_identical(saved[["LASSO_gamma_0,5"]], expected[["LASSO_gamma_0.5"]])
  }
})

test_that("restoring a legacy sensitivity table preserves its original decimal keys", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  withr::local_options(list(OutDec = "."))
  fixture <- native_fixture()
  expected <- fixture$core$edge_table
  names(fixture$core$edge_table) <- chartr(".", ",", names(expected))
  directory <- tempfile("psynet-sensitivity-")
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
  expect_identical(saved$core$edge_table, fixture$core$edge_table)
  table <- restored$results$edgesSensitivity
  expect_true(table$visible)
  observed <- table$asDF
  expect_identical(names(observed), names(expected))
  for (key in c("LASSO_gamma_0.25", "LASSO_gamma_0.5"))
    expect_identical(observed[[key]], expected[[key]])
})
