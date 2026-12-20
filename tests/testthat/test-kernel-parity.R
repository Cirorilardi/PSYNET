test_that("the scientific helpers and standalone defaults retain their historical definitions", {
  original <- psynet_reference_environment()
  ns <- asNamespace("PSYNET")
  for (name in c("count_distinct", "standardized_moment", "mardia_test", "estimate_ggm",
                 "npn_transform", "z_safe", "stability_by_drop", "pairwise_difference_table")) {
    current <- get(name, envir = ns)
    expect_identical(formals(current), formals(original[[name]]), info = name)
    expect_identical(deparse(body(current), width.cutoff = 500L),
                     deparse(body(original[[name]]), width.cutoff = 500L), info = name)
  }
  defaults <- PSYNET:::psynet_kernel_defaults()
  for (name in psynet_reference_names) expect_identical(defaults[[name]], original[[name]], info = name)
})

cases <- psynet_reference_cases()
for (case_name in setdiff(names(cases), c("boot40", "npn_boot12", "ordinal_boot12"))) {
  local({
    id <- case_name
    input <- cases[[id]]
    test_that(paste("core and metrics match the frozen standalone for", id), {
      original <- psynet_reference_run(input$data, input$settings)
      data <- original$input_data
      before <- psynet_test_rng_state()
      core <- PSYNET:::psynet_run_core(data, input$settings)
      expect_identical(psynet_test_rng_state(), before)
      for (field in c("node_diagnostics", "mardia_raw", "mardia_npn", "R", "K", "W",
                      "network_summary", "edge_table", "variability_table", "n_nodes",
                      "possible_edges", "n_active_edges", "n_comp")) {
        psynet_expect_same(original[[field]], core[[field]], paste(id, field))
      }
      expect_identical(core$W != 0, original$W != 0)
      expect_identical(sign(core$W), sign(original$W))
      expect_identical(core$n_analyzed, as.integer(nrow(original$analysis_data)))
      expect_identical(core$n_original, as.integer(nrow(data)))
      expect_identical(core$has_missing, anyNA(original$analysis_data))
      expect_true(psynet_data_only(core))
      expect_true(PSYNET:::psynet_is_data_state(core))
      expect_false(any(c("analysis_data", "transformed_data", "retained_rows", "estimated_network",
                         "network_draw_spec") %in% names(core)))
      expect_identical(unserialize(serialize(core, NULL)), core)

      settings <- PSYNET:::psynet_kernel_settings(input$settings)
      metrics <- PSYNET:::psynet_run_metrics(core, list(
        compute_degree = settings$compute_degree_mean_weight,
        compute_node_mean_weight = settings$compute_degree_mean_weight,
        compute_strength = settings$compute_strength,
        compute_expected_influence = settings$compute_expected_influence,
        compute_closeness = settings$compute_closeness,
        compute_betweenness = settings$compute_betweenness,
        compute_predictability = settings$compute_predictability
      ))
      expected_table <- original$centrality_table
      if (settings$measurement_level == "ordinal") expected_table$R2_Apparent_Exact <- NULL
      psynet_expect_same(expected_table, metrics$centrality_table, paste(id, "metrics"))
      for (field in c("centrality_indices", "index_labels", "r2_apparent_exact", "eligible_indices",
                      "bootstrap_indices")) psynet_expect_same(original[[field]], metrics[[field]], paste(id, field))
      distributions <- PSYNET:::psynet_distribution_data(data, core)
      psynet_expect_same(if (isTRUE(settings$use_npn)) original$transformed_data else original$analysis_data,
                         distributions, paste(id, "distributions"))
      expect_identical(psynet_test_rng_state(), before)
    })
  })
}

test_that("invalid scientific configurations retain their rejection semantics", {
  input <- cases$pcor
  combinations <- list(
    list(measurement_level = "ordinal", missing_method = "fiml"),
    list(measurement_level = "ordinal", use_npn = TRUE),
    list(use_npn = TRUE, missing_method = "fiml"),
    list(lambda_min_ratio = 0), list(lambda_min_ratio = 1)
  )
  for (changes in combinations) {
    settings <- utils::modifyList(input$settings, changes)
    reference_error <- tryCatch(psynet_reference_run(input$data, settings), error = identity)
    current_error <- tryCatch(PSYNET:::psynet_run_core(input$data, settings), error = identity)
    expect_s3_class(reference_error, "error")
    expect_s3_class(current_error, "error")
    expect_identical(conditionMessage(current_error), conditionMessage(reference_error))
  }
  for (ratio in c(0.00001, 0.999)) {
    settings <- utils::modifyList(input$settings, list(lambda_min_ratio = ratio, n_lambda = 3L))
    expect_no_error(PSYNET:::psynet_kernel_prepare(input$data, settings, diagnostics = FALSE))
  }
})
