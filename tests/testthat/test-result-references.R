test_that("individual outputs cite the methods used for the selected data and model", {
  cases <- psynet_reference_cases()
  fit <- function(data, level, estimator, missing = "listwise") {
    PSYNET::psynet(data = data, nodes = names(data), measurementLevel = level,
                   estimationMethod = estimator, missingMethod = missing,
                   plotNetwork = FALSE, tableCorrMatrixR = TRUE,
                   tableEdgesSensitivity = TRUE)
  }
  ordinal <- fit(cases$ordinal$data, "ordinal", "lasso")
  expect_equal(ordinal$corrMatrixR$getRefs(), "lavaan2012")
  expect_setequal(ordinal$networkSummary$getRefs(),
                  c("lavaan2012", "qgraph2012", "foygel2010", "friedman2008"))
  expect_true("epskamp2018" %in% ordinal$edgeAccuracy$getRefs())

  continuous <- fit(cases$pcor$data, "continuous", "pcor")
  expect_length(continuous$corrMatrixR$getRefs(), 0)
  expect_length(continuous$networkSummary$getRefs(), 0)
  expect_setequal(continuous$edgesSensitivity$getRefs(),
                  c("qgraph2012", "foygel2010", "friedman2008"))
  fiml <- fit(cases$fiml$data, "continuous", "lasso", "fiml")
  expect_equal(fiml$corrMatrixR$getRefs(), "lavaan2012")
})
