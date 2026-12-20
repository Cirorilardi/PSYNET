test_that("bootstrap input errors identify the setting that must change", {
  skip_if_not_installed("RProtoBuf")
  native_no_science()
  fixture <- native_fixture()
  dir <- tempfile("psynet-input-notices-")
  withr::defer(unlink(dir, recursive = TRUE))
  a <- native_instance(dir, fixture, list(randomSeed = .Machine$integer.max))$analysis
  a$init()
  native_seed_results(a, fixture)
  errors <- c("Case-dropping bootstrap failed: supplied seed is not a valid integer",
              "Nonparametric bootstrap failed: temporary failure.")
  failure <- list(model_key = "fixture_model", n_boot = 40L, n_core = as.integer(a$options$nCore),
                  selected = fixture$metrics$bootstrap_indices, messages = errors)
  messages <- function(a) vapply(a$results$statusNotice$items, function(x) x$content, character(1))
  a$results$bootDisplayState$setState(list(failure = failure))
  a$postInit()
  displayed <- messages(a)
  expect_match(grep("Case-dropping bootstrap failed", displayed, value = TRUE), "2147483646")
  expect_false(any(grepl("Case-dropping bootstrap failed.*try again with these settings", displayed)))
  expect_match(grep("Nonparametric bootstrap failed", displayed, value = TRUE), "Enable Run bootstrap")
  failure$messages <- paste("Bootstrap was not run: 16 processing cores were requested,",
                            "but this system reports 8. Reduce Processing cores and try again.")
  a$results$bootDisplayState$setState(list(failure = failure))
  a$postInit()
  displayed <- messages(a)
  expect_identical(unname(grep("Reduce Processing cores", displayed, value = TRUE)), failure$messages)
})

test_that("edge label diagnostics respect the selected order of the nodes", {
  conflict <- PSYNET:::psynet_edge_label_conflict
  expect_match(conflict(c("A", "B--C", "A--B", "C")), "A--B--C", fixed = TRUE)
  expect_match(conflict(c("A-", "B", "A", "-B")), "A---B", fixed = TRUE)
  expect_null(conflict(c("B--C", "A", "A--B", "C")))
  expect_null(conflict(c("A--B", "C", "D")))
})
