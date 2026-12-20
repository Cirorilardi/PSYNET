test_that("the three public matrix data frames match the original jamovi interface", {
  # Produced by PSYNET::psynet in a separate installation of 0.21.33 from
  # ultimo.zip. The input is a 100 x 10 matrix of rnorm draws, seed 7301.
  path <- test_path("fixtures", "public-matrices-0.21.33.rds")
  expect_identical(digest::digest(file = path, algo = "sha256"),
                   "af8ec02467bc2e280e54ed642dd0f2bf61d33937a7ef99c277613fa9fd212829")
  historical <- readRDS(path)
  nodes <- names(historical$data)
  results <- do.call(PSYNET::psynet, list(
    data = historical$data, nodes = nodes, measurementLevel = "continuous",
    estimationMethod = "pcor", runBootstrap = FALSE, plotNetwork = FALSE,
    tableCorrMatrixR = TRUE, tablePartialCorrW = TRUE, tablePrecisionK = TRUE
  ))
  for (id in names(historical$tables)) {
    table <- results$get(id)
    observed <- table$asDF
    expected <- historical$tables[[id]]
    expect_true(table$visible)
    expect_identical(dimnames(observed), dimnames(expected))
    expect_identical(vapply(observed, typeof, ""), vapply(expected, typeof, ""))
    psynet_expect_same(expected, observed, id)
    expect_identical(unname(vapply(table$columns, function(column) column$title, "")),
                     c("Node", nodes))
    expect_identical(ncol(jmvcore:::fold(table)$asDF), ncol(expected))
  }
})
