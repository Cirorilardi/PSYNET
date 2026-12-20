for (case_name in c("boot40", "npn_boot12", "ordinal_boot12")) {
  local({
    id <- case_name
    input <- psynet_reference_cases()[[id]]
    test_that(paste("serial bootstrap matches the historical standalone for", id), {
      original <- psynet_reference_run(input$data, input$settings, bootstrap = TRUE)
      settings <- PSYNET:::psynet_kernel_settings(input$settings)
      core <- PSYNET:::psynet_run_core(original$input_data, input$settings)
      metrics <- PSYNET:::psynet_run_metrics(core, list(
        compute_strength = settings$compute_strength,
        compute_expected_influence = settings$compute_expected_influence,
        compute_closeness = settings$compute_closeness,
        compute_betweenness = settings$compute_betweenness
      ))
      seed <- psynet_test_rng_state()
      fit <- PSYNET:::psynet_prepare_bootstrap(original$input_data, core)
      expect_identical(psynet_test_rng_state(), seed)
      psynet_expect_same(original$R, fit$results$correlation, paste(id, "bootstrap R"))
      psynet_expect_same(original$K, fit$results$precision, paste(id, "bootstrap K"))
      psynet_expect_same(original$W, fit$graph, paste(id, "bootstrap W"))
      boot_settings <- list(n_boot = settings$n_boot, n_core = 1L)
      edge <- PSYNET:::psynet_run_boot_edges(core, metrics, boot_settings, fit = fit)
      case_drop <- PSYNET:::psynet_run_boot_case(core, metrics, boot_settings, fit = fit)
      expect_identical(psynet_test_rng_state(), seed)
      psynet_expect_same(original$edge_accuracy_table, edge$edge_accuracy_table, paste(id, "edge accuracy"))
      psynet_expect_same(original$pairwise_differences, edge$pairwise_differences, paste(id, "contrasts"))
      psynet_expect_same(original$cs_table, case_drop$cs_table, paste(id, "CS"))
      psynet_expect_same(original$stability_curve, case_drop$stability_curve, paste(id, "stability"))
      expect_true(psynet_data_only(edge))
      expect_true(psynet_data_only(case_drop))
      expect_true(PSYNET:::psynet_is_data_state(edge))
      expect_true(PSYNET:::psynet_is_data_state(case_drop))
      expect_identical(edge$effective_n_boot, as.integer(settings$n_boot))
      expect_identical(case_drop$effective_n_boot, as.integer(settings$n_boot))
      expect_identical(edge$run_metadata$seed, as.integer(settings$random_seed))
      expect_identical(case_drop$run_metadata$seed, as.integer(settings$random_seed + 1L))
      if (settings$n_boot < 40L) expect_null(edge$pairwise_differences)
      else expect_gt(nrow(edge$pairwise_differences), 0L)
    })
  })
}

test_that("a reconstructed bootstrap fit cannot silently use different data", {
  input <- psynet_reference_cases()$pcor
  core <- PSYNET:::psynet_run_core(input$data, input$settings)
  changed <- input$data
  changed[1L, 1L] <- changed[1L, 1L] + 1
  seed <- psynet_test_rng_state()
  expect_error(PSYNET:::psynet_prepare_bootstrap(changed, core), "do not match the saved network")
  expect_identical(psynet_test_rng_state(), seed)
})

test_that("the RNG guard restores both an existing and an absent seed on errors", {
  set.seed(917)
  saved <- psynet_test_rng_state()
  expect_error(PSYNET:::psynet_with_rng_guard({ stats::runif(3); stop("cancelled") }), "cancelled")
  expect_identical(psynet_test_rng_state(), saved)
  rm(".Random.seed", envir = .GlobalEnv)
  on.exit(assign(".Random.seed", saved, envir = .GlobalEnv), add = TRUE)
  expect_error(PSYNET:::psynet_with_rng_guard({ stats::runif(3); stop("cancelled") }), "cancelled")
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})
