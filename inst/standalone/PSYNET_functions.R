# ==============================================================================
# PSYNET: STANDALONE INPUT, DISPLAY AND EXPORT
# ==============================================================================

psynet_standalone_directory <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)$ofile
    if (!is.null(f) && nzchar(f))
      return(dirname(normalizePath(f, winslash = "/")))
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg))
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/")))
  normalizePath(getwd(), winslash = "/")
}

.psynet_kernel_file <- file.path(psynet_standalone_directory(), "..", "..", "R", "kernel.R")
if (file.exists(.psynet_kernel_file)) {
  source(.psynet_kernel_file, local = TRUE)
} else if (requireNamespace("PSYNET", quietly = TRUE)) {
  .psynet_kernel_names <- c(
    "psynet_kernel_defaults", "psynet_kernel_settings", "psynet_kernel_merge",
    "psynet_kernel_prepare", "psynet_kernel_data", "count_distinct",
    "standardized_moment", "mardia_test", "psynet_kernel_estimate",
    "psynet_kernel_fit", "estimate_ggm", "npn_transform",
    "psynet_kernel_topology", "psynet_kernel_core", "psynet_kernel_metrics",
    "z_safe", "correlate_sd_strength", "psynet_kernel_bootstrap",
    "run_bootnet", "stability_by_drop", "psynet_kernel_figures",
    "pairwise_difference_table", "plot_pairwise_differences", "psynet_kernel_network_arguments",
    "plot_network_results", "plot_distributions", "psynet_kernel_worksheets",
    "psynet_kernel_analysis"
  )
  for (.psynet_name in .psynet_kernel_names)
    assign(.psynet_name, getFromNamespace(.psynet_name, "PSYNET"), envir = environment())
  rm(.psynet_kernel_names, .psynet_name)
} else {
  stop("The shared PSYNET kernel was not found. Keep the source archive structure intact, or install PSYNET.")
}
rm(.psynet_kernel_file)

run_network_analysis <- function(data_file, settings, script_directory,
                                 csv_separator = ",", csv_decimal_mark = ".",
                                 missing_values = c("", "NA", "NaN"),
                                 save_output = TRUE, output_root = script_directory) {
  settings <- psynet_kernel_settings(settings)
  measurement_level <- settings$measurement_level
  missing_method <- settings$missing_method
  n_boot <- settings$n_boot
  if (is.null(data_file)) {
    message("Please select the dataset (.xlsx, .xls, .csv) from the dialog window...")
    data_file <- file.choose()
  }
  if (!file.exists(data_file)) data_file <- file.path(script_directory, data_file)
  file_extension <- tolower(tools::file_ext(data_file))
  stopifnot(file.exists(data_file), file_extension %in% c("xlsx", "xls", "csv"))

  # Dynamic package verification based on user settings
  required_packages <- c("bootnet", "qgraph", "igraph", "ggplot2", if (save_output) "writexl",
                 if (n_boot > 0L) c("pbapply", "dplyr"),
                 if (file_extension != "csv") "readxl",
                 if (measurement_level == "ordinal" || missing_method == "fiml") "lavaan")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Please install the missing packages prior to running this script:\n",
         "install.packages(c(", paste0('"', missing_packages, '"', collapse = ", "), "))")
  }

  input_data <- if (file_extension %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(data_file, na = missing_values, .name_repair = "minimal"))
  } else {
    read.csv(data_file, sep = csv_separator, dec = csv_decimal_mark, na.strings = missing_values, check.names = FALSE)
  }

  state <- psynet_kernel_merge(settings, psynet_kernel_prepare(input_data, settings))
  state <- psynet_kernel_fit(state, settings)

  cat("\n=== 1. NODE DESCRIPTIVE DIAGNOSTICS ===\n")
  print(state$node_diagnostics, row.names = FALSE, digits = 3)
  cat("\n=== 2. MARDIA'S MULTIVARIATE NORMALITY TEST (RAW DATA) ===\n")
  print(state$mardia_raw, row.names = FALSE, digits = 4)
  if (!is.null(state$mardia_npn)) {
    cat("\n=== 2B. MARDIA'S DESCRIPTIVE MOMENTS (NORMAL SCORES) ===\n")
    print(state$mardia_npn, row.names = FALSE, digits = 4)
  }
  cat("\n=== 3. ZERO-ORDER CORRELATION MATRIX (R) ===\n")
  print(round(state$R, 3))
  cat("\n=== 4. PARTIAL CORRELATION NETWORK WEIGHTS MATRIX (W) ===\n")
  print(round(state$W, 3))

  state <- psynet_kernel_topology(state, settings)
  cat("\n=== 5. GLOBAL NETWORK SUMMARY ===\n")
  print(state$network_summary, row.names = FALSE, digits = 4)

  state <- psynet_kernel_merge(state, psynet_kernel_metrics(state, settings))
  state$compute_closeness <- state$effective_compute_closeness
  cat("\n=== 6. SELECTED NODE CENTRALITY & PREDICTABILITY TABLE ===\n")
  print(state$centrality_table, row.names = FALSE, digits = 3)

  state <- psynet_kernel_bootstrap(state, settings)
  cat("\n=== 7. CORRELATION STABILITY (CS) COEFFICIENTS (TARGET r = 0.70) ===\n")
  print(state$cs_table, row.names = FALSE, digits = 3)

  state <- psynet_kernel_figures(
    state, create_plots = interactive() || save_output,
    compute_contrasts = interactive() || save_output
  )
  state$worksheets <- psynet_kernel_worksheets(state)
  if (interactive()) plot_network_results(state)

  collect_and_export_results(state, data_file, csv_separator, csv_decimal_mark,
                             missing_values, save_output, output_root)
}

collect_and_export_results <- function(state, data_file, csv_separator,
                                       csv_decimal_mark, missing_values,
                                       save_output, output_root) {
  estimated_network <- state$estimated_network
  network_summary <- state$network_summary
  node_diagnostics <- state$node_diagnostics
  mardia_raw <- state$mardia_raw
  mardia_npn <- state$mardia_npn
  R <- state$R
  W <- state$W
  K <- state$K
  centrality_table <- state$centrality_table
  variability_table <- state$variability_table
  edge_table <- state$edge_table
  cs_table <- state$cs_table
  boot_edges <- state$boot_edges
  boot_centrality <- state$boot_centrality
  edge_accuracy_table <- state$edge_accuracy_table
  retained_rows <- state$retained_rows
  compute_degree_mean_weight <- state$compute_degree_mean_weight
  compute_strength <- state$compute_strength
  compute_expected_influence <- state$compute_expected_influence
  compute_closeness <- state$compute_closeness
  compute_betweenness <- state$compute_betweenness
  compute_predictability <- state$compute_predictability
  n_lambda <- state$n_lambda
  lambda_min_ratio <- state$lambda_min_ratio
  n_boot <- state$n_boot
  n_core <- state$n_core
  random_seed <- state$random_seed
  node_names <- state$node_names
  show_predictability_rings <- state$show_predictability_rings
  estimation_method <- state$estimation_method
  measurement_level <- state$measurement_level
  missing_method <- state$missing_method
  # Each figure is saved as a 300 dpi PNG. The same figures are also available as
  # vector graphics. The workbook and R object contain the numerical results.

  results <- list(
    network_object = estimated_network,
    global_summary = network_summary,
    node_diagnostics = node_diagnostics,
    multivariate_norm = mardia_raw,
    multivariate_norm_npn = mardia_npn,
    zero_order_cor_R = R,
    partial_cor_W = W,
    precision_matrix_K = K,
    centrality_table = centrality_table,
    diff_variability = variability_table,
    edges_and_sensitivity = edge_table,
    stability_CS = cs_table,
    boot_nonparametric = boot_edges,
    boot_casedrop = boot_centrality,
    boot_edges_summary = edge_accuracy_table,
    kept_rows_indices = which(retained_rows),
    excluded_rows_indices = which(!retained_rows),
    active_metrics = list(
      degree_mean_weight = compute_degree_mean_weight,
      strength = compute_strength,
      expected_influence = compute_expected_influence,
      closeness = compute_closeness,
      betweenness = compute_betweenness,
      predictability_R2 = compute_predictability
    ),
    settings = list(
      file = normalizePath(data_file),
      csv_separator = csv_separator, csv_decimal_mark = csv_decimal_mark,
      n_lambda = n_lambda, lambda_min_ratio = lambda_min_ratio,
      n_boot = n_boot, n_core = n_core, seed = random_seed,
      node_names = node_names, missing_values = missing_values,
      predictability_rings = show_predictability_rings
    ),
    session_info = sessionInfo()
  )

  if (save_output) {
    folder_name <- paste("Network_Analysis", tools::file_path_sans_ext(basename(data_file)), estimation_method,
                  measurement_level, missing_method, sep = "_")
    output_directory <- file.path(output_root, folder_name)
    if (dir.exists(output_directory)) output_directory <- tempfile(paste0(folder_name, "_"), tmpdir = output_root)
    if (!dir.create(output_directory, recursive = TRUE)) stop("Failed to create output directory.")

    worksheets <- state$worksheets

    workbook_path <- file.path(output_directory, "Network_Results.xlsx")
    writexl::write_xlsx(worksheets, path = workbook_path)

    saveRDS(results, file.path(output_directory, "Network_Results.rds"))

    grDevices::png(file.path(output_directory, "Figure_%02d.png"), width = 10, height = 7.5,
                   units = "in", res = 300, bg = "white")
    tryCatch(plot_network_results(state), finally = dev.off())

    pdf(file.path(output_directory, "Network_Figures.pdf"), width = 10, height = 7.5)
    tryCatch(plot_network_results(state), finally = dev.off())

    grDevices::svg(file.path(output_directory, "Figure_%02d.svg"), width = 10, height = 7.5, onefile = FALSE)
    tryCatch(plot_network_results(state), finally = dev.off())

    capture.output(sessionInfo(), file = file.path(output_directory, "SessionInfo_Reproducibility.txt"))

    message("Results successfully exported to: ", normalizePath(output_directory, winslash = "/"))
  }

  state$results <- results
  if (save_output) state$output_directory <- output_directory
  invisible(state)
}
