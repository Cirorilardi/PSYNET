test_that("distribution rendering preparation never estimates a model", {
  input <- psynet_reference_cases()$npn
  core <- PSYNET:::psynet_run_core(input$data, input$settings)
  local_mocked_bindings(psynet_kernel_estimate = function(...) stop("unexpected model fit"), .package = "PSYNET")
  expect_no_error(PSYNET:::psynet_distribution_data(input$data, core))
  expect_no_error(PSYNET:::psynet_run_metrics(core, list(compute_strength = TRUE)))
})

test_that("network render data reject executable values and ignore legacy expressions", {
  input <- psynet_reference_cases()$pcor
  core <- PSYNET:::psynet_run_core(input$data, input$settings)
  metrics <- PSYNET:::psynet_run_metrics(core, list(compute_predictability = TRUE))
  values <- core[c("W", "n_active_edges", "node_names", "random_seed", "measurement_level",
                   "estimation_method", "ebic_gamma")]
  values$compute_predictability <- TRUE
  values$show_predictability_rings <- TRUE
  values$r2_apparent_exact <- metrics$r2_apparent_exact
  expect_identical(PSYNET:::psynet_network_values(values), values)
  invalid <- values
  invalid$W <- quote(stop("legacy expression must remain unevaluated"))
  expect_error(PSYNET:::psynet_network_values(invalid), "unsupported data")
  expect_error(PSYNET:::psynet_draw_network(new.env(parent = emptyenv())), "unsupported|incomplete")
  expect_error(PSYNET:::psynet_network_values(structure(values, class = "unsupported")), "unsupported|incomplete")
  payload <- list(values = values,
    defaults = list(quote(stop("legacy defaults must remain unevaluated"))),
    draw = quote(stop("legacy drawing call must remain unevaluated")))
  before <- psynet_test_rng_state()
  grDevices::pdf(NULL)
  tryCatch(expect_no_error(PSYNET:::psynet_draw_network(payload)), finally = grDevices::dev.off())
  expect_identical(psynet_test_rng_state(), before)
})

test_that("bootstrap rendering accepts only its compact data schema", {
  expect_error(PSYNET:::psynet_restore_bootstrap_plot(list()), "unsupported data")
  expect_error(PSYNET:::psynet_restore_bootstrap_plot(new.env(parent = emptyenv())), "unsupported data")
  invalid <- structure(list(kind = "stability", data = quote(stop("unevaluated")),
                            metrics = "strength"), class = "psynet_bootstrap_plot")
  expect_error(PSYNET:::psynet_restore_bootstrap_plot(invalid), "unsupported data")
  malformed <- structure(list(kind = "pairwise", metric = "strength", ids = c("A", "B"),
    estimates = c(1, 2), item_a = 1, item_b = 3, significant = TRUE,
    diagonal_fill = "white", title = "Strength"), class = "psynet_bootstrap_plot")
  expect_error(PSYNET:::psynet_restore_bootstrap_plot(malformed), "unsupported data")
  rows <- data.frame(Metric = "strength", Drop = c(0.1, 0.2), Mean = c(0.9, 0.8),
                     Lower = c(0.8, 0.7), Upper = c(0.95, 0.9))
  spec <- PSYNET:::psynet_bootstrap_stability_plot(rows, "strength")
  expect_true(PSYNET:::psynet_is_data_state(spec))
  expect_s3_class(PSYNET:::psynet_restore_bootstrap_plot(spec), "ggplot")
  attr(spec, "unexpected") <- quote(stop("unevaluated attribute"))
  expect_false(PSYNET:::psynet_is_data_state(spec))
  expect_error(PSYNET:::psynet_restore_bootstrap_plot(spec), "unsupported data")
})

test_that("bootstrap selection preserves completed draws and separates execution permission", {
  core <- list(node_names = c("A", "B", "C"), n_analyzed = 20L,
    measurement_level = "continuous", missing_method = "listwise", use_npn = FALSE,
    estimation_method = "pcor", ebic_gamma = 0.5, n_lambda = 100L,
    lambda_min_ratio = 0.01, theoretical_threshold = FALSE)
  result <- function(metric, marker) list(
    edge_accuracy_table = data.frame(Node_1 = "A", Node_2 = "B", Estimate = marker),
    pairwise_differences = data.frame(Metric = c("edge", metric), Item_A = "A", Item_B = "B",
      Difference_A_minus_B = marker, CI95_Lower = marker - 0.1, CI95_Upper = marker + 0.1,
      CI_Excludes_Zero = TRUE),
    plot_centrality_diffs = stats::setNames(list(list(marker = marker)), metric),
    run_metadata = list(status = "Completed", statistics = c("edge", metric)),
    warnings = character())
  first_plan <- PSYNET:::psynet_bootstrap_plan(NULL, "nonparametric", "model", 40L, "strength", TRUE)
  expect_true(first_plan$run)
  first <- PSYNET:::psynet_bootstrap_merge(NULL, result("strength", 1), first_plan,
    "nonparametric", core, "model", 40L, "strength")
  expect_identical(first$context$n_analyzed, 20L)
  for (enabled in c(FALSE, TRUE)) {
    reuse <- PSYNET:::psynet_bootstrap_plan(first, "nonparametric", "model", 40L, "strength", enabled)
    expect_true(reuse$compatible)
    expect_false(reuse$run)
  }
  paused <- PSYNET:::psynet_bootstrap_plan(first, "nonparametric", "model", 40L,
    c("strength", "expectedInfluence"), FALSE)
  expect_false(paused$run)
  expect_identical(paused$missing, "expectedInfluence")
  next_plan <- PSYNET:::psynet_bootstrap_plan(first, "nonparametric", "model", 40L,
    c("strength", "expectedInfluence"), TRUE)
  next_cache <- PSYNET:::psynet_bootstrap_merge(first, result("expectedInfluence", 99), next_plan,
    "nonparametric", core, "model", 40L, "expectedInfluence")
  expect_identical(next_cache$res$edge_accuracy_table, first$res$edge_accuracy_table)
  psynet_expect_same(first$res$pairwise_differences,
                     next_cache$res$pairwise_differences[1:2, ], "preserved batch rows")
  expect_identical(rownames(next_cache$res$pairwise_differences[1:2, ]),
                   rownames(first$res$pairwise_differences))
  expect_identical(next_cache$available, c("strength", "expectedInfluence"))
  expect_length(next_cache$batches, 2L)
  expect_identical(next_cache$batches[[2L]]$statistics, "expectedInfluence")
  expect_false(PSYNET:::psynet_bootstrap_plan(next_cache, "nonparametric", "different", 40L,
    "strength", FALSE)$compatible)
  expect_false(PSYNET:::psynet_bootstrap_plan(next_cache, "nonparametric", "model", 41L,
    "strength", FALSE)$compatible)
})
