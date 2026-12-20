# ==============================================================================
# PSYNET: INCREMENTAL JAMOVI ANALYSIS CONTROLLER
# ==============================================================================

# ==============================================================================
# 1. OPTION GROUPS, DEPENDENCY MAPS & CENTRALIZED LABEL REGISTRY
# ==============================================================================

psynet_core_options <- c(
  node_names = "nodes",
  measurement_level = "measurementLevel",
  missing_method = "missingMethod",
  use_npn = "useNpn",
  estimation_method = "estimationMethod",
  ebic_gamma = "ebicGamma",
  n_lambda = "nLambda",
  lambda_min_ratio = "lambdaMinRatio",
  theoretical_threshold = "theoreticalThreshold",
  random_seed = "randomSeed"
)

psynet_metric_options <- c(
  compute_degree = "computeDegree",
  compute_node_mean_weight = "computeNodeMeanWeight",
  compute_strength = "computeStrength",
  compute_expected_influence = "computeExpectedInfluence",
  compute_closeness = "computeCloseness",
  compute_betweenness = "computeBetweenness",
  compute_predictability = "computePredictability"
)

psynet_style_options <- c(
  "showPredictabilityRings", "netLayout", "netTheme", "nodeLabelMode",
  "nodeColors", "nodeColor", "posEdgeColor", "negEdgeColor",
  "nodeBorderColor", "labelColor", "pieColor", "bgColor",
  "nodeShape", "nodeSize", "edgeSize", "showEdgeLabels", "edgeLabelCex", "labelCex",
  "fadeEdges", "negDashed", "curvedEdges", "edgeMinimum", "edgeCut", "edgeMaximum",
  "customNetworkTitle"
)

psynet_core_clear <- c(
  "nodes", "measurementLevel", "missingMethod", "useNpn",
  "estimationMethod", "ebicGamma", "nLambda", "lambdaMinRatio",
  "theoreticalThreshold", "randomSeed"
)

psynet_boot_clear <- character()

psynet_table_clear <- list(
  codingTable = c("nodes", "measurementLevel", "missingMethod"),
  networkSummary = psynet_core_clear,
  nodeDiagnostics = c("nodes", "measurementLevel", "missingMethod", "useNpn"),
  mardiaRaw = c("nodes", "measurementLevel", "missingMethod"),
  mardiaNpn = c("nodes", "measurementLevel", "missingMethod", "useNpn"),
  nodeMetrics = c(psynet_core_clear, unname(psynet_metric_options)),
  diffVariability = psynet_core_clear,
  edgesSensitivity = psynet_core_clear,
  corrMatrixR = c("nodes", "measurementLevel", "missingMethod", "useNpn"),
  partialCorrW = psynet_core_clear,
  precisionK = psynet_core_clear,
  centralityStability = psynet_boot_clear,
  edgeAccuracy = psynet_boot_clear,
  pairwiseDifferences = psynet_boot_clear,
  bootstrapDetails = psynet_boot_clear
)

psynet_col_titles <- c(

  # Ordinal category coding
  Label                             = "Label",
  Code                              = "Code",
  Source                            = "Source",

  # Node diagnostics
  N_Observed                        = "N",
  N_Missing_Input                   = "Missing Values",
  Distinct_Values                   = "Distinct Values",
  Mean_Raw                          = "Mean",
  SD_Raw                            = "SD",
  Median_Raw                        = "Median",
  IQR_Raw                           = "IQR",
  Min_Raw                           = "Min",
  Max_Raw                           = "Max",
  Skewness_Raw                      = "Skewness",
  Excess_Kurtosis_Raw               = "Kurtosis",
  Shapiro_p_Raw                     = "Shapiro\u2013Wilk (p-value)",
  Skewness_NPN                      = "Skewness (NPN)",
  Excess_Kurtosis_NPN               = "Kurtosis (NPN)",

  # Mardia's multivariate normality test
  N_Complete                        = "N",
  Mardia_Skew                       = "Mardia Skewness",
  Chi2_Skew                         = "\u03c7\u00b2 (Skewness)",
  df                                = "df",
  p_Skew                            = "p (Skewness)",
  Mardia_Kurt                       = "Mardia Kurtosis",
  Z_Kurt                            = "z (Kurtosis)",
  p_Kurt                            = "p (Kurtosis)",

  # Node metrics
  Node                              = "Node",
  Degree                            = "Degree",
  Node_Mean_Weight                  = "Node Mean Weight",
  Strength_Raw                      = "Strength (raw)",
  Strength_Z                        = "Strength (z)",
  ExpectedInf_Raw                   = "Expected Influence (raw)",
  ExpectedInf_Z                     = "Expected Influence (z)",
  Closeness_Raw                     = "Closeness (raw)",
  Closeness_Z                       = "Closeness (z)",
  Betweenness_Raw                   = "Betweenness (raw)",
  Betweenness_Z                     = "Betweenness (z)",
  R2_Apparent_Exact                 = "R\u00b2 (Apparent)",

  # Association between node variability and strength
  N_Nodes                           = "Nodes",
  Pearson_r_SD_Str                  = "Pearson's r (SD, Strength)",
  Spearman_rho                      = "Spearman's \u03c1 (SD, Strength)",

  # Edge sensitivity
  Node_1                            = "Node 1",
  Node_2                            = "Node 2",
  Cor_Zero_R                        = "Zero-Order r",
  Edge_Weight_W                     = "Edge Weight (W)",
  Sign_Reversal                     = "Sign Reversal",
  LASSO_gamma_0                     = "LASSO (\u03b3 = 0)",
  LASSO_gamma_0.25                  = "LASSO (\u03b3 = 0.25)",
  LASSO_gamma_0.5                   = "LASSO (\u03b3 = 0.50)",
  Unregularized_Partial_Correlation = "Unregularized Partial r",

  # Centrality stability
  Metric                            = "Metric",
  CS_cor070                         = "CS (cor = 0.70)",
  Max_Grid_Drop                     = "Max Tested Drop",
  At_Grid_Limit                     = "CS Position",

  # Edge accuracy
  Estimate                          = "Sample",
  Bootstrap_Mean                    = "Boot Mean",
  SD_Boot                           = "Boot SD",
  CI95_Lower                        = "Lower",
  CI95_Upper                        = "Upper",
  Prop_Zero_Bootnet                 = "Prop. Zero",

  # Pairwise differences
  Item_A                            = "Item A",
  Item_B                            = "Item B",
  Difference_A_minus_B              = "Diff. (A \u2212 B)",
  CI_Excludes_Zero                  = "Significant"
)

psynet_integer_cols <- c(
  "N_Observed", "N_Missing_Input", "Distinct_Values",
  "N_Complete", "df", "Degree", "N_Nodes"
)

psynet_pvalue_cols <- c("Shapiro_p_Raw", "p_Skew", "p_Kurt")

psynet_diff_titles <- c(
  strength = "Pairwise Differences: Strength",
  expectedInfluence = "Pairwise Differences: Expected Influence",
  closeness = "Pairwise Differences: Closeness",
  betweenness = "Pairwise Differences: Betweenness"
)

psynet_pkg_versions <- function() {
  packages <- c("PSYNET", "bootnet", "qgraph", "igraph", "lavaan", "ggplot2", "jmvcore")
  vapply(packages, function(pkg) as.character(utils::packageVersion(pkg)), character(1))
}

psynet_hash <- function(...) {
  digest::digest(list(...), algo = "sha256")
}

psynet_model_settings <- function(settings) {
  ignored <- if (identical(settings$estimation_method, "lasso")) {
    character()
  } else {
    c("n_lambda", "lambda_min_ratio", "theoretical_threshold")
  }
  if (identical(settings$estimation_method, "pcor")) ignored <- c(ignored, "ebic_gamma")
  settings[setdiff(names(settings), ignored)]
}

psynet_cache_keys <- function(data, core_settings, metric_settings, versions) {
  environment <- list(versions, R.version.string, RNGkind())
  core <- psynet_hash("core", data, core_settings, environment)
  list(core = core, model = psynet_hash("model", data, psynet_model_settings(core_settings), environment),
       metrics = psynet_hash("metrics", core, metric_settings))
}

psynet_preprocessing_error <- function(settings) {
  if (identical(settings$measurement_level, "ordinal")) {
    if (!identical(settings$missing_method, "listwise")) {
      return("For ordinal variables, select Complete cases (listwise deletion). Two-stage FIML is available for continuous variables only.")
    }
    if (isTRUE(settings$use_npn)) {
      return("Turn off Apply rank-based normal scores (NPN) for ordinal variables. NPN is available for continuous variables with complete cases.")
    }
  } else if (isTRUE(settings$use_npn) && !identical(settings$missing_method, "listwise")) {
    return("Turn off Apply rank-based normal scores (NPN) to use Two-stage FIML, or select Complete cases (listwise deletion).")
  }
  NULL
}


# ==============================================================================
# 2. CACHE VALIDATION AND OUTPUT PRESENTATION
# ==============================================================================

psynet_bootstrap_incomplete <- function(cache) {
  if (!is.null(cache$incomplete)) return(as.character(cache$incomplete))
  # Schema 2 files written before partial results were tracked separately.
  unique(as.character(unlist(lapply(cache$batches, function(batch) {
    if (identical(batch$run_metadata$status, "Incomplete")) batch$statistics
  }), use.names = FALSE)))
}

psynet_bootstrap_failure_current <- function(failure, model_key, settings, selected) {
  !is.null(failure) && !is.null(model_key) &&
    identical(failure$model_key, model_key) && identical(failure$n_boot, settings$n_boot) &&
    identical(failure$n_core, settings$n_core) && identical(failure$selected, selected)
}

psynet_edge_label_conflict <- function(nodes) {
  if (length(nodes) < 3L || !any(grepl("-", nodes, fixed = TRUE))) return(NULL)
  pairs <- utils::combn(nodes, 2L)
  ids <- paste(pairs[1L, ], pairs[2L, ], sep = "--")
  second <- anyDuplicated(ids)
  if (second == 0L) return(NULL)
  first <- match(ids[second], ids)
  sprintf(paste("The node pairs (%s, %s) and (%s, %s) share bootnet's edge label '%s'.",
                "Rename one of these variables before retrying."),
          pairs[1L, first], pairs[2L, first], pairs[1L, second], pairs[2L, second], ids[second])
}

psynet_bootstrap_plan <- function(cache, procedure, core_key, n_boot, requested, enabled,
                                  retry_incomplete = FALSE) {
  requested <- unique(as.character(requested))
  compatible <- !is.null(cache) && identical(cache$schema, 2L) &&
    identical(cache$core_key, core_key) && identical(cache$n_boot, as.integer(n_boot))
  incomplete <- if (compatible) psynet_bootstrap_incomplete(cache) else character()
  available <- if (compatible) setdiff(psynet_bootstrap_available(cache), incomplete) else character()
  missing <- setdiff(requested, if (retry_incomplete) available else union(available, incomplete))
  replace_edge <- identical(procedure, "nonparametric") &&
    (!compatible || is.null(cache$res) || (retry_incomplete && "edge" %in% incomplete))
  list(
    key = psynet_hash(procedure, core_key, as.integer(n_boot)),
    compatible = compatible,
    available = available,
    incomplete = incomplete,
    missing = missing,
    replace_edge = replace_edge,
    run = isTRUE(enabled) && (length(missing) > 0L || replace_edge)
  )
}

psynet_bootstrap_metric_subset <- function(metrics, selected) {
  metrics$bootstrap_indices <- intersect(metrics$bootstrap_indices, selected)
  metrics$eligible_indices <- intersect(metrics$eligible_indices, selected)
  metrics$centrality_indices <- metrics$centrality_indices[
    intersect(names(metrics$centrality_indices), selected)
  ]
  metrics
}

psynet_bootstrap_available <- function(cache) {
  if (is.null(cache)) return(character())
  if (!is.null(cache$available)) return(as.character(cache$available))
  unique(c(
    setdiff(as.character(cache$res$pairwise_differences$Metric), "edge"),
    as.character(cache$res$cs_table$Metric),
    names(cache$res$plot_centrality_diffs)
  ))
}

psynet_bootstrap_merge <- function(cache, result, plan, procedure, core, core_key,
                                   n_boot, selected, eligible = intersect(selected, result$run_metadata$statistics)) {
  if (!plan$compatible) {
    cache <- list(
      schema = 2L, key = plan$key, core_key = core_key,
      n_boot = as.integer(n_boot), available = character(), res = NULL,
      context = list(
        nodes = core$node_names,
        n_analyzed = core$n_analyzed,
        measurement_level = core$measurement_level,
        missing_method = core$missing_method,
        use_npn = core$use_npn,
        estimation_method = core$estimation_method,
        ebic_gamma = core$ebic_gamma,
        n_lambda = core$n_lambda,
        lambda_min_ratio = core$lambda_min_ratio,
        theoretical_threshold = core$theoretical_threshold
      ),
      batches = list()
    )
  }

  batch <- result[c("run_metadata", "statistic_counts", "case_counts", "contrast_counts")]
  batch$metrics <- as.character(selected)
  retained_statistics <- c(if (plan$replace_edge) "edge", selected)
  expected <- intersect(retained_statistics, c("edge", eligible))
  metadata <- result$run_metadata
  batch$statistics <- intersect(metadata$statistics, retained_statistics)
  # A completed network batch can contain nonfinite values for individual
  # draws. Those are reported as such, and are not grounds for a fresh run.
  incomplete <- if (identical(metadata$status, "Incomplete") ||
                    (identical(metadata$status, "Not run") && plan$replace_edge)) {
    expected
  } else if (identical(metadata$status, "Completed") && !is.null(metadata$statistics)) {
    recorded <- if (is.null(result$statistic_counts)) metadata$statistics else result$statistic_counts$Metric
    setdiff(expected, recorded)
  } else character()
  cache$incomplete <- union(setdiff(plan$incomplete, retained_statistics), incomplete)
  for (field in c("statistic_counts", "case_counts", "contrast_counts")) {
    counts <- batch[[field]]
    if (!is.null(counts) && "Metric" %in% names(counts)) {
      batch[[field]] <- counts[counts$Metric %in% batch$statistics, , drop = FALSE]
    }
  }
  cache$batches[[length(cache$batches) + 1L]] <- batch
  result[c("run_metadata", "statistic_counts", "case_counts", "contrast_counts")] <- NULL

  if (is.null(cache$res)) {
    cache$res <- result
  } else if (identical(procedure, "nonparametric")) {
    if (plan$replace_edge) {
      edge_fields <- c("effective_n_boot", "edge_accuracy_table", "plot_edges", "plot_edge_diff")
      cache$res[edge_fields] <- result[edge_fields]
    }
    cache$res$pairwise_differences <- psynet_replace_metric_rows(
      cache$res$pairwise_differences, result$pairwise_differences, retained_statistics)
    for (metric in selected) {
      cache$res$plot_centrality_diffs[[metric]] <- result$plot_centrality_diffs[[metric]]
    }
    cache$res$warnings <- unique(c(cache$res$warnings, result$warnings))
  } else {
    cache$res$cs_table <- psynet_replace_metric_rows(cache$res$cs_table, result$cs_table, selected)
    cache$res$stability_curve <- psynet_replace_metric_rows(
      cache$res$stability_curve, result$stability_curve, selected)
    cache$res$plot_stability <- psynet_bootstrap_stability_plot(
      cache$res$stability_curve, unique(c(cache$available, cache$incomplete, selected))
    )
    cache$res$warnings <- unique(c(cache$res$warnings, result$warnings))
  }
  cache$available <- setdiff(union(cache$available, selected), cache$incomplete)
  cache
}

psynet_replace_metric_rows <- function(saved, replacement, metrics) {
  if (!is.null(saved)) saved <- saved[!saved$Metric %in% metrics, , drop = FALSE]
  if (!is.null(replacement)) replacement <- replacement[replacement$Metric %in% metrics, , drop = FALSE]
  rbind(saved, replacement)
}

psynet_bootstrap_cs_table <- function(cache, selected) {
  cs <- cache$res$cs_table
  if (!is.null(cs) && "Metric" %in% names(cs)) {
    cs <- cs[cs$Metric %in% selected, , drop = FALSE]
    at_limit <- cs$At_Grid_Limit
    cs$At_Grid_Limit <- ifelse(is.na(at_limit), "Unavailable",
                              ifelse(at_limit, "At tested limit", "Below tested limit"))
  } else {
    cs <- NULL
  }
  missing <- setdiff(selected, union(psynet_bootstrap_available(cache), psynet_bootstrap_incomplete(cache)))
  if (length(missing)) {
    cs <- rbind(cs, data.frame(
      Metric = missing, CS_cor070 = NA_real_, Max_Grid_Drop = NA_real_,
      At_Grid_Limit = "Not computed"
    ))
  }
  if (!is.null(cs) && nrow(cs)) cs <- cs[match(selected, cs$Metric), , drop = FALSE]
  cs
}

psynet_bootstrap_view <- function(cache, selected, differences = TRUE, stability_table = TRUE) {
  result <- cache$res
  if (is.null(result)) result <- list()
  if (!is.null(result$pairwise_differences)) {
    result$pairwise_differences <- if (differences) {
      result$pairwise_differences[result$pairwise_differences$Metric %in% c("edge", selected), , drop = FALSE]
    }
  }
  result$plot_centrality_diffs <- result$plot_centrality_diffs[
    intersect(selected, names(result$plot_centrality_diffs))
  ]
  result$cs_table <- if (stability_table) psynet_bootstrap_cs_table(cache, selected)

  if (!is.null(result$stability_curve)) {
    result$stability_curve <- result$stability_curve[
      result$stability_curve$Metric %in% selected, , drop = FALSE
    ]
    result$plot_stability <- psynet_bootstrap_stability_plot(result$stability_curve, selected)
  } else if (!length(selected)) {
    result$plot_stability <- NULL
  }
  result
}

# The same figure fingerprint is used when publishing an image and when
# servicing a direct SAVE request for its result path.
psynet_bootstrap_image <- function(option, key, result, selected = NULL, metric = NULL) {
  switch(option,
    plotEdgeAccuracy = list(plot = result$plot_edges,
      state = list(key = psynet_hash(key, result$edge_accuracy_table))),
    plotEdgeDiff = list(plot = result$plot_edge_diff,
      state = list(key = psynet_hash(key, result$plot_edge_diff))),
    plotCentralityDiff = {
      plot <- result$plot_centrality_diffs[[metric]]
      list(plot = plot, state = list(key = psynet_hash(key, plot), metric = metric))
    },
    plotCentralityStability = list(plot = result$plot_stability,
      state = list(key = psynet_hash(key, selected, result$stability_curve), metrics = selected))
  )
}

psynet_bootstrap_configuration_note <- function(cache, compatible, run_enabled) {
  if (is.null(cache) || isTRUE(compatible)) return(character())
  n_boot <- cache$n_boot
  count <- if (length(n_boot) == 1L && is.finite(n_boot)) {
    sprintf(" (%d requested resamples)", as.integer(n_boot))
  } else {
    ""
  }
  paste0(
    "Saved bootstrap results", count, " do not match the current settings or data. ",
    "Their inferential tables and figures are hidden.",
    if (!run_enabled) " Enable Run bootstrap to compute results for the current settings."
  )
}

psynet_bootstrap_details <- function(edge_cache, case_cache, selected, edge_current, case_current) {
  rows <- list()
  add <- function(procedure, batch, detail, value) {
    if (is.null(value) || !length(value)) value <- "Unavailable"
    value[is.na(value)] <- "Unavailable"
    rows[[length(rows) + 1L]] <<- data.frame(
      Procedure = procedure, Batch = as.integer(batch), Detail = detail,
      Value = paste(value, collapse = "; "), stringsAsFactors = FALSE
    )
  }
  count_range <- function(values) {
    values <- values[is.finite(values)]
    if (!length(values)) return("Unavailable")
    limits <- range(values)
    if (limits[1L] == limits[2L]) as.character(limits[1L]) else paste(limits, collapse = " to ")
  }

  for (procedure in c("nonparametric", "case")) {
    cache <- if (identical(procedure, "nonparametric")) edge_cache else case_cache
    current <- if (identical(procedure, "nonparametric")) edge_current else case_current
    label <- if (identical(procedure, "nonparametric")) "Nonparametric" else "Case-dropping"
    if (is.null(cache)) {
      add(label, NA_integer_, "Status", "Not computed")
      next
    }
    add(label, NA_integer_, "Configuration", if (isTRUE(current)) "Current settings" else "Saved settings")
    context <- cache$context
    if (!is.null(context)) {
      add(label, NA_integer_, "Analyzed cases", context$n_analyzed)
      add(label, NA_integer_, "Nodes", length(context$nodes))
      add(label, NA_integer_, "Measurement level", context$measurement_level)
      add(label, NA_integer_, "Missing data method", context$missing_method)
      add(label, NA_integer_, "NPN transformation", if (isTRUE(context$use_npn)) "Applied" else "Not applied")
      add(label, NA_integer_, "Estimator", context$estimation_method)
      if (!identical(context$estimation_method, "pcor")) {
        add(label, NA_integer_, "EBIC gamma", context$ebic_gamma)
      }
      if (identical(context$estimation_method, "lasso")) {
        add(label, NA_integer_, "LASSO grid size", context$n_lambda)
        add(label, NA_integer_, "Minimum lambda ratio", context$lambda_min_ratio)
        add(label, NA_integer_, "Theoretical threshold", if (isTRUE(context$theoretical_threshold)) "Applied" else "Not applied")
      }
    }
    incomplete <- intersect(c(if (identical(procedure, "nonparametric")) "edge", selected),
                            psynet_bootstrap_incomplete(cache))
    for (metric in incomplete) add(label, NA_integer_, psynet_metric_display_name(metric), "Incomplete")
    missing <- setdiff(selected, union(psynet_bootstrap_available(cache), incomplete))
    for (metric in missing) {
      add(label, NA_integer_, psynet_metric_display_name(metric), "Not computed")
    }
    if (!length(cache$batches)) {
      add(label, NA_integer_, "Run metadata", "Unavailable for saved results")
      next
    }
    for (i in seq_along(cache$batches)) {
      batch <- cache$batches[[i]]
      metadata <- batch$run_metadata
      add(label, i, "Status", metadata$status)
      add(label, i, "Selected metrics", if (length(batch$metrics)) psynet_metric_display_name(batch$metrics) else "None")
      add(label, i, "Computed statistics", if (length(metadata$statistics)) psynet_metric_display_name(metadata$statistics) else "None")
      add(label, i, "Stored statistics", if (length(batch$statistics)) psynet_metric_display_name(batch$statistics) else "None")
      add(label, i, "Random seed", metadata$seed)
      add(label, i, "Requested resamples", metadata$requested_n_boot)
      add(label, i, "Completed network resamples", metadata$completed_n_boot)
      add(label, i, "Resamples with statistic records", metadata$table_n_boot)
      add(label, i, "Requested processing cores", metadata$requested_cores)
      add(label, i, "Parallel workers", metadata$parallel_workers)
      add(label, i, "Main-process random-number generator", metadata$rng_kind)
      add(label, i, "Started (UTC)", metadata$started_at)
      add(label, i, "Completed (UTC)", metadata$completed_at)
      add(label, i, "Estimation retries", metadata$retry_count_status)
      versions <- metadata$package_versions
      if (length(versions)) {
        for (package in names(versions)) add(label, i, paste(package, "version"), versions[[package]])
      }
      for (field in c("statistic_counts", "contrast_counts")) {
        counts <- batch[[field]]
        if (is.null(counts) || !nrow(counts)) next
        unit <- if (identical(field, "statistic_counts")) "item" else "contrast"
        for (metric in intersect(batch$statistics, unique(as.character(counts$Metric)))) {
          part <- counts[counts$Metric == metric, , drop = FALSE]
          prefix <- paste0(psynet_metric_display_name(metric), ": ")
          add(label, i, paste0(prefix, "recorded resamples per ", unit), count_range(part$Replicates))
          add(label, i, paste0(prefix, "finite resamples per ", unit), count_range(part$Finite))
          add(label, i, paste0(prefix, "nonfinite resamples per ", unit), count_range(part$Nonfinite))
        }
      }
      counts <- batch$case_counts
      if (!is.null(counts) && nrow(counts)) {
        counts <- counts[counts$Metric %in% batch$statistics, , drop = FALSE]
        for (j in seq_len(nrow(counts))) {
          add(label, i, sprintf("%s: finite profile correlations at %.1f%% drop",
                               psynet_metric_display_name(counts$Metric[j]), 100 * counts$Drop[j]),
              sprintf("%d of %d (%d nonfinite)", counts$Finite[j], counts$Replicates[j], counts$Nonfinite[j]))
        }
      }
    }
  }
  do.call(rbind, rows)
}

psynet_analysis_notes <- function(core, metrics, style) {
  notes <- character()
  if (identical(core$missing_method, "fiml") && isTRUE(core$has_missing)) {
    notes <- c(notes, paste(
      "Two-stage FIML supplies a plug-in correlation matrix to network estimation.",
      sprintf("Model-selection criteria use the analyzed sample size (N = %d),", core$n_analyzed),
      "not pair-specific sample sizes."
    ))
  }
  if (any(c("closeness", "betweenness") %in% metrics$bootstrap_indices) &&
      any(core$W < 0, na.rm = TRUE)) {
    notes <- c(notes, paste(
      "Closeness and Betweenness use shortest paths based on absolute edge weights.",
      "Negative edges contribute through their magnitude."
    ))
  }
  r2 <- metrics$r2_apparent_exact
  if (isTRUE(metrics$compute_predictability) && isTRUE(style$showPredictabilityRings) &&
      any(is.finite(r2) & (r2 < -1e-8 | r2 > 1 + 1e-8))) {
    notes <- c(notes, paste(
      "Some apparent R-squared values fall outside [0, 1].",
      "The table retains the calculated values; predictability rings are limited to [0, 1]."
    ))
  }
  notes
}

psynet_escape_html <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  gsub(">", "&gt;", text, fixed = TRUE)
}

psynet_saved_state <- function(state, label = "results") {
  if (is.null(state)) return(NULL)
  if (!is.list(state) || is.object(state) || !psynet_is_data_state(state)) {
    stop("The saved ", label, " contain unsupported data. Recalculate the analysis.", call. = FALSE)
  }
  state
}

psynet_read_core_state <- function(state) {
  if (is.null(state)) return(NULL)
  if (!is.list(state) || is.object(state)) {
    stop("The saved network contains unsupported data. Recalculate the analysis.", call. = FALSE)
  }
  state <- state[intersect(c("schema", "key", "model_key", "source_version", "core"), names(state))]
  state$core <- psynet_cached_core(state$core)
  psynet_saved_state(state, "network results")
}

psynet_cached_core <- function(core) {
  if (is.null(core)) return(NULL)
  if (!is.list(core) || is.object(core))
    stop("The saved network contains unsupported data. Recalculate the analysis.", call. = FALSE)
  fields <- c(names(psynet_core_options), "node_diagnostics", "mardia_raw", "mardia_npn",
              "R", "W", "K", "network_summary", "edge_table", "variability_table", "n_nodes",
              "possible_edges", "n_active_edges", "n_comp", "n_analyzed", "n_original",
              "has_missing", "level_map", "warnings")
  core <- core[intersect(fields, names(core))]
  if (!psynet_is_data_state(core))
    stop("The saved network contains unsupported data. Recalculate the analysis.", call. = FALSE)
  if (is.null(core$n_analyzed)) core$n_analyzed <- as.integer(core$network_summary$N_Analyzed[1L])
  if (is.null(core$n_original)) core$n_original <- as.integer(core$network_summary$N_Input[1L])
  if (is.null(core$has_missing)) {
    core$has_missing <- identical(core$missing_method, "fiml") &&
      any(core$node_diagnostics$N_Observed < core$n_analyzed)
  }
  core
}

psynet_bootstrap_error <- function(error) {
  if (inherits(error, "interrupt") ||
      (!is.null(error$code) && error$code %in% c("restart", "restarting", "cancel", "cancelled", "interrupted"))) {
    stop(error)
  }
  conditionMessage(error)
}

psynet_network_summary_row <- function(core) {
  s <- core$network_summary
  if (is.null(s) || nrow(s) == 0L) return(list())

  rows <- list()
  add_int <- function(section, metric, val) {
    if (!is.na(val)) {
      rows[[length(rows) + 1L]] <<- list(
        section = section,
        metric = metric,
        value = as.integer(round(val))
      )
    }
  }
  add_num <- function(section, metric, val) {
    if (!is.na(val) && is.finite(val)) {
      rows[[length(rows) + 1L]] <<- list(
        section = section,
        metric = metric,
        value = as.numeric(val)
      )
    }
  }
  add_txt <- function(section, metric, val) {
    if (!is.na(val) && nzchar(as.character(val))) {
      rows[[length(rows) + 1L]] <<- list(
        section = section,
        metric = metric,
        value = as.character(val)
      )
    }
  }

  level_label <- if (identical(core$measurement_level, "ordinal")) "Ordinal" else "Continuous"
  missing_label <- if (identical(core$missing_method, "fiml")) "Two-stage FIML" else "Listwise Deletion"
  est_label <- switch(
    core$estimation_method,
    lasso = "EBICglasso",
    pcor = "Unregularized Partial Correlations",
    ggmModSelect = "Stepwise Selection (ggmModSelect)",
    core$estimation_method
  )

  # 1. Sample and Data
  add_int("Sample and Data", "N Input", s$N_Input[1L])
  add_int("Sample and Data", "N Analyzed", s$N_Analyzed[1L])
  add_int("Sample and Data", "N Excluded", s$N_Excluded[1L])
  add_num("Sample and Data", "Percent Excluded (%)", s$Percent_Excluded[1L])
  add_txt("Sample and Data", "Measurement Level", level_label)
  add_txt("Sample and Data", "Missing Data Method", missing_label)
  if (identical(core$measurement_level, "continuous")) {
    add_txt("Sample and Data", "NPN Transformation", if (isTRUE(s$NPN_Transformation[1L])) "Applied" else "Not applied")
  }

  # 2. Network Structure
  add_int("Network Structure", "Nodes", s$N_Nodes[1L])
  add_int("Network Structure", "Possible Edges", s$Possible_Edges[1L])
  add_int("Network Structure", "Nonzero Edges", s$Nonzero_Edges[1L])
  add_int("Network Structure", "Positive Edges", s$Positive_Edges[1L])
  add_int("Network Structure", "Negative Edges", s$Negative_Edges[1L])
  add_num("Network Structure", "Density", s$Density[1L])
  add_num("Network Structure", "Sparsity", s$Sparsity[1L])
  add_num("Network Structure", "Mean Signed Weight", s$Mean_Signed_Weight[1L])
  add_num("Network Structure", "Global Mean Weight", s$Global_Mean_Weight[1L])
  if (isTRUE(core$n_active_edges > 0L)) {
    add_num("Network Structure", "Mean Active Weight", s$Mean_Active_Weight[1L])
    add_num("Network Structure", "Min Active Edge", s$Min_Active_Edge[1L])
    add_num("Network Structure", "Max Active Edge", s$Max_Active_Edge[1L])
  }
  add_int("Network Structure", "Connected Components", s$Connected_Components[1L])
  add_txt("Network Structure", "Network Connectivity", if (isTRUE(s$Connected_Network[1L])) "Connected" else "Disconnected")

  # 3. Estimation
  add_txt("Estimation", "Estimator", est_label)

  # 4. Regularization (structurally applicable to LASSO and ggmModSelect only)
  if (!identical(core$estimation_method, "pcor")) {
    add_num("Regularization", "EBIC Gamma", s$Gamma_EBIC[1L])
  }
  if (identical(core$estimation_method, "lasso")) {
    add_num("Regularization", "Lambda Selected", s$Lambda_Selected[1L])
    add_num("Regularization", "Lambda Ratio", s$Lambda_Ratio[1L])
    add_txt("Regularization", "LASSO Theoretical Threshold",
            if (isTRUE(s$LASSO_Theoretical_Threshold[1L])) "Applied" else "Not applied")
    if (!is.na(s$Lambda_At_Minimum[1L])) {
      add_txt("Regularization", "Selected Lambda Position",
              if (isTRUE(s$Lambda_At_Minimum[1L])) "At lower bound" else "Above lower bound")
    }
  }

  # 5. Model Diagnostics
  add_num("Model Diagnostics", "Min Eigenvalue (R)", s$Min_Eigenvalue_R[1L])
  if (!identical(core$estimation_method, "pcor")) {
    add_num("Model Diagnostics", "EBIC Value", s$EBIC_Value[1L])
  }

  # Solid folds name[metric] columns into three visible columns. Each statistic
  # keeps its own numeric type when exported through Table$asDF.
  row <- list()
  for (item in rows) {
    keys <- paste0(names(item), "[", item$metric, "]")
    row[keys] <- unname(item)
  }
  row
}

psynet_fill_network_summary <- function(results, core) {
  table <- results$get("networkSummary")
  row <- psynet_network_summary_row(core)
  if (!length(row)) {
    table$deleteRows()
    table$setVisible(FALSE)
    return(invisible(NULL))
  }
  for (name in names(table$columns)) table$columns[[name]]$setVisible(name %in% names(row))
  if (!table$rowCount) table$addRow(rowKey = "1", values = row)
  else table$setRow(rowNo = 1L, values = row)
  table$setVisible(TRUE)

  invisible(NULL)
}

psynet_prepare_node_diagnostics <- function(core) {
  df <- core$node_diagnostics
  if (is.null(df) || nrow(df) == 0L) return(NULL)
  if (identical(core$measurement_level, "ordinal") && "Shapiro_p_Raw" %in% names(df)) {
    df$Shapiro_p_Raw <- NULL
  }
  df
}

psynet_prepare_edge_sensitivity <- function(core) {
  df <- core$edge_table
  if (is.null(df) || nrow(df) == 0L) return(NULL)
  # A saved fit may use a different decimal mark from the current session.
  gamma <- names(df) %in% c("LASSO_gamma_0,25", "LASSO_gamma_0,5")
  if (any(gamma)) names(df)[gamma] <- chartr(",", ".", names(df)[gamma])
  df
}

psynet_format_metric_column <- function(df) {
  if (is.null(df) || nrow(df) == 0L || !"Metric" %in% names(df)) return(df)
  df$Metric <- psynet_metric_display_name(df$Metric)
  df
}

psynetClass <- R6::R6Class(
  "psynetClass",
  inherit = psynetBase,
  public = list(
    initialize = function(options, data = NULL, datasetId = "", analysisId = "", revision = 0) {
      # Solid reads the saved options before constructing the analysis and validates them in init().
      count <- options$option("nBoot")
      if (is.character(count$value) && !is.null(options$asProtoBuf())) {
        raw <- count$value
        valid <- length(raw) == 1L && !is.na(raw) && grepl("^[1-9][0-9]*$", raw)
        value <- if (valid) suppressWarnings(as.integer(raw)) else NA_integer_
        count$value <- if (is.na(value)) 1000L else value
        run <- options$option("runBootstrap")
        run$value <- FALSE
        # Result bindings use the public option-values environment.
        values <- options$values()
        values$nBoot <- count$value
        values$runBootstrap <- FALSE
        private$.legacyBootstrap <- TRUE
      }
      super$initialize(options = options, data = data, datasetId = datasetId,
                       analysisId = analysisId, revision = revision)
    }
  ),
  private = list(
    .legacyBootstrap = FALSE,
    .tableKeys = list(),
    .bootstrapErrors = character(),
    .attemptedBootstrap = FALSE,
    .distributionImageTemplate = NULL,

    .init = function() {
      psynet_prepare_tables(self$results, self$options)
      if (isTRUE(self$options$useNpn)) {
        nodes <- self$options$nodes
        # Match the column-name handling of the older NPN data frame.
        probe <- stats::setNames(as.list(seq_along(nodes)), nodes)
        if (!identical(names(as.data.frame(probe)), nodes))
          private$.distributionImageTemplate <- self$results$plots$plotDistributionsImg$clone()
      }
      if (length(self$options$nodes) < 3L) private$.showEmpty()
    },

    .postInit = function() {
      private$.restoreLegacyKeys()
      private$.syncCachedOutputs()
    },

    .restoreLegacyKeys = function() {
      if (length(self$options$nodes) < 3L) return(invisible(NULL))
      state <- self$results$coreState$state
      if (!is.null(state) && (!is.list(state) || is.object(state))) return(invisible(NULL))
      legacy_core <- !is.null(state) && is.null(state$schema) && is.null(state$model_key)
      items <- list(nonparametric = self$results$bootEdgeState, case = self$results$bootCaseState)
      needs_check <- vapply(items, function(item) {
        cache <- item$state
        if (!is.list(cache) || is.object(cache)) return(FALSE)
        marker <- cache$legacy_checked_model
        (is.null(state) && !is.null(cache$key) && (private$.legacyBootstrap || is.null(cache$incomplete))) ||
          (!is.null(marker) && !identical(marker, state$model_key))
      }, logical(1))
      if (!legacy_core && !any(needs_check)) return(invisible(NULL))

      # 0.21.33 stored a core key but only stored the model key in bootstrap caches.
      # Verify the original data, options, R, RNG and dependency versions before reusing them.
      data <- self$data
      if (is.null(data) || nrow(data) == 0L) data <- self$readDataset()
      data <- data[, self$options$nodes, drop = FALSE]
      core_settings <- lapply(psynet_core_options, self$options$get)
      metric_settings <- lapply(psynet_metric_options, self$options$get)
      versions <- psynet_pkg_versions()
      legacy_versions <- versions
      legacy_versions["PSYNET"] <- "0.21.33"
      old <- psynet_cache_keys(data, core_settings, metric_settings, legacy_versions)
      current <- psynet_cache_keys(data, core_settings, metric_settings, versions)
      for (procedure in names(items)) {
        item <- items[[procedure]]
        cache <- psynet_saved_state(item$state, "bootstrap results")
        if (!identical(cache$schema, 2L) || !is.integer(cache$n_boot) ||
            length(cache$n_boot) != 1L || is.na(cache$n_boot) || cache$n_boot < 1L) next
        matched <- identical(cache$core_key, old$model) &&
          identical(cache$key, psynet_hash(procedure, old$model, cache$n_boot))
        if (matched) {
          cache$core_key <- current$model
          cache$key <- psynet_hash(procedure, current$model, cache$n_boot)
        }
        # Check a previous-configuration batch again if the user later restores its original model.
        checked <- if (!identical(cache$core_key, current$model)) current$model else NULL
        if (matched || !identical(cache$legacy_checked_model, checked)) {
          cache$legacy_checked_model <- checked
          item$setState(cache)
        }
      }

      if (!legacy_core) return(invisible(NULL))
      saved <- psynet_read_core_state(state)
      if (!identical(saved$key, old$core)) {
        # The next analysis run may re-estimate the network. Historical bootstrap batches stay
        # available as previous-configuration metadata; a SAVE request cannot export stale values.
        self$results$coreState$setState(NULL)
        self$results$metricsState$setState(NULL)
        for (id in names(psynet_table_clear)) self$results$get(id)$setVisible(FALSE)
        for (item in self$results$plots$items) item$setVisible(FALSE)
        psynet_sync_notices(self$results$statusNotice, self$options, info = paste(
          "The saved network could not be matched to the current data, model settings and software.",
          "Recalculate the network to display current results."))
        return(invisible(NULL))
      }
      self$results$coreState$setState(list(schema = 1L, key = current$core,
        model_key = current$model, source_version = "0.21.33", core = saved$core))

      metrics <- psynet_saved_state(self$results$metricsState$state, "node metrics")
      if (identical(metrics$key, old$metrics)) {
        metrics$key <- current$metrics
        self$results$metricsState$setState(metrics)
      } else {
        self$results$metricsState$setState(NULL)
      }

      invisible(NULL)
    },

    .showEmpty = function() {
      for (id in names(psynet_table_clear)) self$results$get(id)$setVisible(FALSE)
      self$results$statusNotice$setVisible(FALSE)
      self$results$bootstrapNotice$setVisible(FALSE)
      for (item in self$results$plots$items) item$setVisible(FALSE)
      self$results$emptyState$setContent(paste0(
        "<p>Select at least three variables in Network nodes.</p>",
        "<p>For clearer plots, use short, unique variable names.</p>"
      ))
      self$results$emptyState$setVisible(TRUE)
      invisible(NULL)
    },

    .reportProgress = function(title, detail = NULL, pct = NULL) {
      message <- paste(c(title, detail), collapse = ": ")
      psynet_sync_notices(self$results$statusNotice, self$options, info = message,
                          errors = private$.bootstrapErrors)
      private$.checkpoint()
    },

    .context = function() {
      data <- self$data[, self$options$nodes, drop = FALSE]
      core_settings <- lapply(psynet_core_options, self$options$get)
      metric_settings <- lapply(psynet_metric_options, self$options$get)
      preprocessing_error <- psynet_preprocessing_error(core_settings)
      if (!is.null(preprocessing_error)) stop(preprocessing_error, call. = FALSE)
      if (!is.finite(core_settings$lambda_min_ratio) || core_settings$lambda_min_ratio <= 0 ||
          core_settings$lambda_min_ratio >= 1) {
        stop("Minimum lambda ratio must be strictly between zero and one.", call. = FALSE)
      }
      n_boot <- self$options$nBoot
      if (!is.numeric(n_boot) || length(n_boot) != 1L || !is.finite(n_boot) ||
          n_boot < 1 || n_boot != floor(n_boot) || n_boot > .Machine$integer.max) {
        stop("Resamples per procedure must be a positive integer.", call. = FALSE)
      }
      keys <- psynet_cache_keys(data, core_settings, metric_settings, psynet_pkg_versions())
      list(
        data = data, core_settings = core_settings, metric_settings = metric_settings,
        core_key = keys$core, model_key = keys$model, metrics_key = keys$metrics,
        boot_settings = list(n_boot = as.integer(n_boot), n_core = as.integer(self$options$nCore)),
        boot_active = isTRUE(self$options$runBootstrap)
      )
    },

    .estimateCore = function(context) {
      saved <- psynet_read_core_state(self$results$coreState$state)
      if (!identical(saved$key, context$core_key) || !identical(saved$schema, 1L)) {
        self$results$metricsState$setState(NULL)
        core <- psynet_run_core(context$data, context$core_settings, progress = private$.reportProgress)
        saved <- list(schema = 1L, key = context$core_key, model_key = context$model_key, core = core)
        self$results$coreState$setState(saved)
      }
      saved$core
    },

    .estimateMetrics = function(context, core) {
      saved <- psynet_saved_state(self$results$metricsState$state, "node metrics")
      if (!identical(saved$key, context$metrics_key)) {
        metrics <- psynet_run_metrics(core, context$metric_settings)
        saved <- list(key = context$metrics_key, metrics = metrics)
        self$results$metricsState$setState(saved)
      }
      saved$metrics
    },

    .runBootstrap = function(context, core, metrics) {
      selected <- as.character(metrics$bootstrap_indices)
      edge_cache <- psynet_saved_state(self$results$bootEdgeState$state, "bootstrap results")
      case_cache <- psynet_saved_state(self$results$bootCaseState$state, "bootstrap results")
      display <- psynet_saved_state(self$results$bootDisplayState$state, "bootstrap display settings")
      retry_key <- psynet_hash(context$model_key, context$boot_settings$n_boot)
      retry <- context$boot_active && identical(display$retry_after_pause, retry_key)
      edge_plan <- psynet_bootstrap_plan(edge_cache, "nonparametric", context$model_key,
                                         context$boot_settings$n_boot, selected, context$boot_active, retry)
      case_plan <- psynet_bootstrap_plan(case_cache, "case", context$model_key,
                                         context$boot_settings$n_boot, selected, context$boot_active, retry)
      # A completed OFF run arms one explicit retry. Redisplay, restore and
      # unrelated edits while Run stays on must not restart partial batches.
      prior_failure <- psynet_bootstrap_failure_current(
        display$failure, context$model_key, context$boot_settings, selected)
      arm <- !context$boot_active && (prior_failure || length(c(edge_plan$incomplete, case_plan$incomplete)) > 0L)
      next_retry_key <- if (arm) retry_key else NULL
      if (!identical(display$retry_after_pause, next_retry_key)) {
        display$retry_after_pause <- next_retry_key
        self$results$bootDisplayState$setState(display)
      }
      if ((!edge_plan$run && !case_plan$run) || (prior_failure && !retry)) return(invisible(NULL))
      private$.syncCachedOutputs()
      private$.attemptedBootstrap <- TRUE
      available <- parallel::detectCores(logical = TRUE)
      if (length(available) && is.finite(available) && context$boot_settings$n_core > available) {
        private$.bootstrapErrors <- sprintf(
          "Bootstrap was not run: %d processing cores were requested, but this system reports %d. Reduce Processing cores and try again.",
          context$boot_settings$n_core, available
        )
        return(invisible(NULL))
      }
      fit <- tryCatch(psynet_prepare_bootstrap(context$data, core), error = function(error) {
        private$.bootstrapErrors <- paste("Bootstrap preparation failed:", psynet_bootstrap_error(error))
        NULL
      })
      if (is.null(fit)) return(invisible(NULL))
      both <- edge_plan$run && case_plan$run
      if (edge_plan$run) {
        result <- tryCatch(psynet_run_boot_edges(
          core, psynet_bootstrap_metric_subset(metrics, edge_plan$missing), context$boot_settings,
          progress = private$.reportProgress, pct_start = 0L, pct_end = if (both) 50L else 100L,
          fit = fit
        ), error = function(error) {
          private$.bootstrapErrors <- c(private$.bootstrapErrors,
            paste("Nonparametric bootstrap failed:", psynet_bootstrap_error(error)))
          NULL
        })
        if (!is.null(result)) self$results$bootEdgeState$setState(psynet_bootstrap_merge(
          edge_cache, result, edge_plan, "nonparametric", core, context$model_key,
          context$boot_settings$n_boot, edge_plan$missing, metrics$eligible_indices
        ))
        if (case_plan$run) {
          boot <- private$.bootstrapStatus(context$model_key, selected)
          if (!is.null(result) && isTRUE(self$options$tableBootstrapDetails))
            private$.syncBootstrapDetails(boot)
          private$.syncBootstrapNotices(boot)
        }
      }
      if (case_plan$run) {
        result <- tryCatch(psynet_run_boot_case(
          core, psynet_bootstrap_metric_subset(metrics, case_plan$missing), context$boot_settings,
          progress = private$.reportProgress, pct_start = if (both) 50L else 0L, pct_end = 100L,
          fit = fit
        ), error = function(error) {
          private$.bootstrapErrors <- c(private$.bootstrapErrors,
            paste("Case-dropping bootstrap failed:", psynet_bootstrap_error(error)))
          NULL
        })
        if (!is.null(result)) self$results$bootCaseState$setState(psynet_bootstrap_merge(
          case_cache, result, case_plan, "case", core, context$model_key,
          context$boot_settings$n_boot, case_plan$missing, metrics$eligible_indices
        ))
      }
      invisible(NULL)
    },

    .syncTable = function(id, show, data, key = psynet_hash(data, note_text), preserve_col_names = FALSE,
                          note_key = NULL, note_text = NULL) {
      table <- self$results$get(id)
      if (!isTRUE(show)) {
        table$setVisible(FALSE)
        return(invisible(NULL))
      }
      # This memo is local to this native analysis instance. A freshly loaded
      # table must establish its rows, column visibility and notes once.
      prior <- private$.tableKeys[[id]]
      if (!is.null(prior) && identical(prior$key, key) && identical(prior$rows, table$rowCount)) {
        table$setVisible(TRUE)
        return(invisible(NULL))
      }
      if (is.null(data) || !nrow(data)) {
        private$.tableKeys[[id]] <- NULL
        table$setVisible(FALSE)
        return(invisible(NULL))
      }
      psynet_fill_table(self$results, id, data, preserve_col_names, note_key, note_text)
      private$.tableKeys[[id]] <- list(key = key, rows = table$rowCount)
      invisible(NULL)
    },

    .syncReferences = function(core) {
      correlation_refs <- character()
      if (identical(core$measurement_level, "ordinal") ||
          (identical(core$missing_method, "fiml") && isTRUE(core$has_missing))) {
        correlation_refs <- "lavaan2012"
      }
      model_refs <- switch(core$estimation_method,
        lasso = c("qgraph2012", "foygel2010", "friedman2008"),
        ggmModSelect = c("qgraph2012", "foygel2010"),
        character()
      )
      fitted_refs <- c(correlation_refs, model_refs)
      self$results$corrMatrixR$setRefs(correlation_refs)
      for (id in c("networkSummary", "partialCorrW", "precisionK"))
        self$results$get(id)$setRefs(fitted_refs)
      self$results$edgesSensitivity$setRefs(c(correlation_refs, "qgraph2012", "foygel2010", "friedman2008"))
      self$results$plots$plotNetworkImg$setRefs(unique(c("qgraph2012", fitted_refs)))

      metric_refs <- "bringmann2019"
      if (isTRUE(self$options$computeCloseness) || isTRUE(self$options$computeBetweenness))
        metric_refs <- c(metric_refs, "qgraph2012")
      if (isTRUE(self$options$computePredictability) && identical(core$measurement_level, "continuous"))
        metric_refs <- c(metric_refs, "haslbeck2018")
      self$results$nodeMetrics$setRefs(metric_refs)
    },

    .hideBootstrapOutputs = function() {
      for (id in c("centralityStability", "edgeAccuracy", "pairwiseDifferences"))
        self$results$get(id)$setVisible(FALSE)
      plots <- self$results$plots
      for (id in c("plotEdgeAccuracyImg", "plotEdgeDiffImg", "plotCentralityDiffImgs", "plotStabilityImg"))
        plots$get(id)$setVisible(FALSE)
      for (item in plots$plotCentralityDiffImgs$items) item$setVisible(FALSE)
      self$results$bootstrapNotice$setVisible(FALSE)
      invisible(NULL)
    },

    .syncCoreTables = function(core, core_key) {
      has_coding <- isTRUE(self$options$tableOrdinalCoding) &&
        identical(core$measurement_level, "ordinal") &&
        !is.null(core$level_map) && nrow(core$level_map) > 0L
      private$.syncTable("codingTable", has_coding, core$level_map, core_key)

      show_summary <- isTRUE(self$options$tableNetworkSummary)
      if (show_summary && (!identical(private$.tableKeys$networkSummary, core_key) ||
                           !self$results$networkSummary$rowCount)) {
        psynet_fill_network_summary(self$results, core)
        private$.tableKeys$networkSummary <- core_key
      } else {
        self$results$networkSummary$setVisible(show_summary && self$results$networkSummary$rowCount > 0L)
      }

      private$.syncTable(
        "nodeDiagnostics",
        isTRUE(self$options$tableNodeDiagnostics),
        psynet_prepare_node_diagnostics(core),
        core_key,
        note_key = "kurtosis",
        note_text = "Kurtosis values represent sample excess kurtosis (fourth standardized moment minus 3)."
      )

      is_continuous <- identical(core$measurement_level, "continuous")
      private$.syncTable(
        "mardiaRaw",
        is_continuous && isTRUE(self$options$tableMardiaRaw),
        if (is_continuous) core$mardia_raw else NULL,
        core_key
      )
      private$.syncTable(
        "mardiaNpn",
        is_continuous && isTRUE(core$use_npn) && isTRUE(self$options$tableMardiaNpn),
        if (is_continuous && isTRUE(core$use_npn)) core$mardia_npn else NULL,
        core_key
      )
      private$.syncTable(
        "diffVariability",
        isTRUE(self$options$tableDiffVariability),
        core$variability_table,
        core_key
      )
      private$.syncTable(
        "edgesSensitivity",
        isTRUE(self$options$tableEdgesSensitivity),
        psynet_prepare_edge_sensitivity(core),
        core_key
      )
      private$.syncTable(
        "corrMatrixR",
        isTRUE(self$options$tableCorrMatrixR),
        data.frame(Node = core$node_names, core$R, check.names = FALSE),
        core_key,
        preserve_col_names = TRUE
      )
      private$.syncTable(
        "partialCorrW",
        isTRUE(self$options$tablePartialCorrW),
        data.frame(Node = core$node_names, core$W, check.names = FALSE),
        core_key,
        preserve_col_names = TRUE
      )
      private$.syncTable(
        "precisionK",
        isTRUE(self$options$tablePrecisionK),
        data.frame(Node = core$node_names, core$K, check.names = FALSE),
        core_key,
        preserve_col_names = TRUE
      )

      invisible(NULL)
    },

    .syncCachedOutputs = function() {
      if (length(self$options$nodes) < 3L) return(private$.showEmpty())
      self$results$emptyState$setVisible(FALSE)
      core_saved <- psynet_read_core_state(self$results$coreState$state)
      core <- core_saved$core
      if (is.null(core)) return(private$.hideBootstrapOutputs())
      if (!identical(core_saved, self$results$coreState$state)) self$results$coreState$setState(core_saved)
      core_key <- core_saved$key
      private$.syncCoreTables(core, if (is.null(core_key)) psynet_hash(core) else core_key)
      metrics_saved <- psynet_saved_state(self$results$metricsState$state, "node metrics")
      metrics <- metrics_saved$metrics
      if (is.null(metrics)) return(private$.hideBootstrapOutputs())
      model_key <- core_saved$model_key
      metrics_key <- metrics_saved$key
      private$.syncTable("nodeMetrics", self$options$tableNodeMetrics, metrics$centrality_table,
                         if (is.null(metrics_key)) psynet_hash(metrics) else metrics_key)
      style <- stats::setNames(lapply(psynet_style_options, self$options$get), psynet_style_options)
      saved_style <- psynet_saved_state(self$results$networkStyleState$state, "network appearance")
      previous_image <- psynet_saved_state(self$results$plots$plotNetworkImg$state, "network image settings")
      style_check <- psynet_sanitize_network_style(style, if (is.null(saved_style)) previous_image$style else saved_style)
      style <- style_check$style
      if (!identical(saved_style, style)) self$results$networkStyleState$setState(style)
      selected_metrics <- as.character(metrics$bootstrap_indices)
      boot <- private$.bootstrapDisplay(model_key, selected_metrics)
      private$.syncBootstrapTables(boot)
      private$.syncCorePlots(core, metrics, core_key, metrics_key, style)
      private$.syncBootstrapPlots(boot)
      private$.syncBootstrapNotices(boot)
      private$.syncNotes(core_saved, metrics, style_check, boot)
      private$.syncReferences(core)
      invisible(NULL)
    },

    .bootstrapDisplay = function(model_key, selected_metrics) {
      boot <- private$.bootstrapStatus(model_key, selected_metrics)
      boot$edge <- psynet_bootstrap_view(
        if (boot$edge_current) boot$edge_saved else NULL, selected_metrics,
        differences = boot$edge_current && isTRUE(self$options$tablePairwiseDifferences), stability_table = FALSE
      )
      boot$case <- psynet_bootstrap_view(
        if (boot$case_current) boot$case_saved else NULL, selected_metrics, differences = FALSE,
        stability_table = boot$case_current && isTRUE(self$options$tableCentralityStability)
      )
      settings <- list(n_boot = as.integer(self$options$nBoot), n_core = as.integer(self$options$nCore))
      boot$errors <- private$.bootstrapDisplayErrors(model_key, settings, selected_metrics)
      boot
    },

    .bootstrapStatus = function(model_key, selected_metrics) {
      n_boot <- as.integer(self$options$nBoot)
      run_enabled <- isTRUE(self$options$runBootstrap)
      boot_edge_saved <- psynet_saved_state(self$results$bootEdgeState$state, "bootstrap results")
      boot_case_saved <- psynet_saved_state(self$results$bootCaseState$state, "bootstrap results")
      edge_plan <- psynet_bootstrap_plan(boot_edge_saved, "nonparametric", model_key, n_boot,
                                         selected_metrics, FALSE)
      case_plan <- psynet_bootstrap_plan(boot_case_saved, "case", model_key, n_boot,
                                         selected_metrics, FALSE)
      edge_current <- edge_plan$compatible
      case_current <- case_plan$compatible
      edge_configuration <- psynet_bootstrap_configuration_note(boot_edge_saved, edge_current, run_enabled)
      case_configuration <- if (length(selected_metrics)) {
        psynet_bootstrap_configuration_note(boot_case_saved, case_current, run_enabled)
      } else character()
      edge_incomplete <- intersect(c("edge", selected_metrics), edge_plan$incomplete)
      case_incomplete <- intersect(selected_metrics, case_plan$incomplete)
      partial_note <- function(label, incomplete) {
        if (length(incomplete)) paste0(label, ": Incomplete bootstrap results for ",
          paste(psynet_metric_display_name(incomplete), collapse = ", "), ". ",
          if (run_enabled) "To retry, turn Run bootstrap off, then on." else "Enable Run bootstrap to retry.",
          " Completed statistics are retained.")
      }
      missing_note <- function(label, missing) {
        if (length(missing)) paste0(label, ": Not computed for ",
          paste(psynet_metric_display_name(missing), collapse = ", "), ".",
          if (!run_enabled) " Enable Run bootstrap to compute these results.")
      }
      edge_missing <- if (is.null(boot_edge_saved) || edge_current) {
        c(if (is.null(boot_edge_saved)) "edge", edge_plan$missing)
      }
      case_missing <- if (is.null(boot_case_saved) || case_current) case_plan$missing
      edge_missing_note <- missing_note("Nonparametric", edge_missing)
      difference_status <- character()
      show_differences <- isTRUE(self$options$tablePairwiseDifferences) ||
        isTRUE(self$options$plotCentralityDiff) || isTRUE(self$options$plotEdgeDiff)
      if (show_differences && edge_current) {
        saved_n_boot <- boot_edge_saved$n_boot
        if (is.null(saved_n_boot)) saved_n_boot <- boot_edge_saved$res$effective_n_boot
        if (length(saved_n_boot) && is.finite(saved_n_boot) && saved_n_boot < 40L) {
          difference_status <- "Pairwise differences require at least 40 resamples per procedure."
        } else if (isTRUE(self$options$tablePairwiseDifferences) || isTRUE(self$options$plotCentralityDiff)) {
          unavailable <- setdiff(
            intersect(selected_metrics, psynet_bootstrap_available(boot_edge_saved)),
            as.character(boot_edge_saved$res$pairwise_differences$Metric)
          )
          if (length(unavailable)) {
            difference_status <- paste0(
              "Pairwise differences for ", paste(psynet_metric_display_name(unavailable), collapse = ", "),
              ": Unavailable for the saved bootstrap results."
            )
          }
        }
      }
      bootstrap_notes <- unique(c(
        if (length(edge_configuration)) paste("Nonparametric:", edge_configuration),
        if (length(case_configuration)) paste("Case-dropping:", case_configuration),
        partial_note("Nonparametric", edge_incomplete),
        partial_note("Case-dropping", case_incomplete),
        edge_missing_note,
        missing_note("Case-dropping", case_missing),
        difference_status
      ))
      list(edge_saved = boot_edge_saved, case_saved = boot_case_saved,
           edge_current = edge_current, case_current = case_current,
           selected = selected_metrics, edge_configuration = edge_configuration, case_configuration = case_configuration,
           missing_note = edge_missing_note, difference_status = difference_status, notes = bootstrap_notes)
    },

    .bootstrapDisplayErrors = function(model_key, boot_settings, selected_metrics) {
      display_keys <- psynet_saved_state(self$results$bootDisplayState$state, "bootstrap display settings")
      if (is.null(display_keys)) display_keys <- list()
      new_display_keys <- display_keys
      if (private$.attemptedBootstrap) {
        new_display_keys$failure <- if (length(private$.bootstrapErrors)) {
          list(model_key = model_key, n_boot = boot_settings$n_boot, n_core = boot_settings$n_core,
               selected = selected_metrics, messages = private$.bootstrapErrors)
        } else NULL
      }
      failure <- new_display_keys$failure
      if (!identical(display_keys, new_display_keys)) self$results$bootDisplayState$setState(new_display_keys)
      if (psynet_bootstrap_failure_current(failure, model_key, boot_settings, selected_metrics)) {
        retry <- if (isTRUE(self$options$runBootstrap)) {
          "To try again with these settings, turn Run bootstrap off, then on."
        } else "Enable Run bootstrap to try again with these settings."
        messages <- failure$messages
        needs_fewer_cores <- startsWith(messages, "Bootstrap was not run:") &
          endsWith(messages, "Reduce Processing cores and try again.")
        rendered <- messages
        rendered[!needs_fewer_cores] <- paste(messages[!needs_fewer_cores], retry)
        edge_error <- startsWith(messages, "Nonparametric bootstrap failed:")
        if (any(edge_error)) {
          conflict <- psynet_edge_label_conflict(self$options$nodes)
          if (!is.null(conflict)) rendered[edge_error] <- paste(messages[edge_error], conflict)
        }
        if (isTRUE(self$options$randomSeed == .Machine$integer.max)) {
          case_error <- startsWith(messages, "Case-dropping bootstrap failed:")
          rendered[case_error] <- paste(paste0(sub("[.!?]$", "", messages[case_error]), "."),
            "Case-dropping uses Random seed plus one.",
            "Set Random seed to 2147483646 or less to run this procedure."
          )
        }
        rendered
      } else character()
    },

    .syncBootstrapTables = function(boot) {
      private$.syncTable(
        "centralityStability", isTRUE(self$options$tableCentralityStability) && boot$case_current,
        psynet_format_metric_column(boot$case$cs_table),
        note_key = "bootstrap",
        note_text = paste(c(
          boot$case_configuration,
          "CS Position describes whether the CS coefficient reaches the largest tested case drop.",
          "Unavailable indicates that the coefficient could not be estimated;",
          "Not computed indicates that no bootstrap result is stored for the selected metric."
        ), collapse = " ")
      )

      private$.syncTable(
        "edgeAccuracy", isTRUE(self$options$tableEdgeAccuracy) && boot$edge_current, boot$edge$edge_accuracy_table,
        note_key = "bootstrap", note_text = paste(boot$edge_configuration, collapse = " ")
      )

      private$.syncTable(
        "pairwiseDifferences", isTRUE(self$options$tablePairwiseDifferences) && boot$edge_current,
        psynet_format_metric_column(boot$edge$pairwise_differences),
        note_key = "significance",
        note_text = paste(c(
          "Significant indicates that the pointwise 95% bootstrap interval for the difference excludes zero.",
          "No adjustment for multiple comparisons is applied.",
          boot$edge_configuration,
          boot$difference_status,
          if (length(setdiff(boot$selected, psynet_bootstrap_available(boot$edge_saved)))) boot$missing_note
        ), collapse = " ")
      )

      private$.syncBootstrapDetails(boot)
      invisible(NULL)
    },

    .syncBootstrapDetails = function(boot) {
      table <- self$results$bootstrapDetails
      if (isTRUE(self$options$tableBootstrapDetails)) {
        details <- psynet_bootstrap_details(
          boot$edge_saved, boot$case_saved, boot$selected, boot$edge_current, boot$case_current
        )
        private$.syncTable(
          "bootstrapDetails", TRUE, details, psynet_hash(details),
          note_key = "counts",
          note_text = paste(
            "Completed network resamples and finite statistic counts describe different stages.",
            "Finite counts exclude nonfinite values; case-dropping counts refer to profile correlations at each tested drop.",
            "When a metric is added later, its batch is recorded separately. Existing edge results retain their original batch."
          )
        )
      } else {
        table$setVisible(FALSE)
      }
      psynet_sync_table_method_notes(table, if (isTRUE(table$visible) && table$rowCount > 0L) {
        psynet_bootstrap_method_notes(boot$edge_saved, boot$case_saved, boot$edge_current, boot$case_current)
      } else character())
      invisible(NULL)
    },

    .syncCorePlots = function(core, metrics, core_key, metrics_key, style) {
      plots <- self$results$plots
      show_network <- isTRUE(self$options$plotNetwork)
      plots$plotNetworkImg$setVisible(show_network)
      if (show_network) {
        plots$plotNetworkImg$setSize(600L, 450L)
        net_state <- list(
          core_key = core_key,
          r2_key = psynet_hash(metrics$compute_predictability, metrics$r2_apparent_exact),
          style = style
        )
        if (!identical(plots$plotNetworkImg$state, net_state)) {
          plots$plotNetworkImg$setState(net_state)
        }
      }

      show_dist <- isTRUE(self$options$plotDistributions)
      dist <- plots$plotDistributionsImg
      if (show_dist) {
        dist_state <- list(key = core_key)
        if (!is.null(private$.distributionImageTemplate)) dist_state$panel_names <- core$node_names
        if (!identical(dist$state, dist_state)) {
          if (!is.null(dist_state$panel_names) && !is.null(dist$filePath)) {
            # A restored PNG keeps its old title. Replace it with the same
            # generated image definition so jamovi renders the new panels once.
            dist <- private$.distributionImageTemplate$clone()
            plots$add(dist)
          }
          dist$setState(dist_state)
        }
      }
      dist$setVisible(show_dist)

      has_values <- function(scale) {
        cols <- paste0(unname(metrics$index_labels[names(metrics$centrality_indices)]), "_", scale)
        length(metrics$centrality_indices) > 0L &&
          any(is.finite(as.matrix(metrics$centrality_table[, cols, drop = FALSE])))
      }
      c_dims <- psynet_centrality_dimensions(core$node_names, names(metrics$centrality_indices))

      has_c_raw <- isTRUE(self$options$plotCentralityRaw) && has_values("Raw")
      plots$plotCentralityRawImg$setVisible(has_c_raw)
      if (has_c_raw) {
        plots$plotCentralityRawImg$setSize(c_dims$width, c_dims$height)
        c_raw_state <- list(key = metrics_key)
        if (!identical(plots$plotCentralityRawImg$state, c_raw_state)) {
          plots$plotCentralityRawImg$setState(c_raw_state)
        }
      }

      has_c_z <- isTRUE(self$options$plotCentralityZ) && has_values("Z")
      plots$plotCentralityZImg$setVisible(has_c_z)
      if (has_c_z) {
        plots$plotCentralityZImg$setSize(c_dims$width, c_dims$height)
        c_z_state <- list(key = metrics_key)
        if (!identical(plots$plotCentralityZImg$state, c_z_state)) {
          plots$plotCentralityZImg$setState(c_z_state)
        }
      }
      invisible(NULL)
    },

    .syncBootstrapPlots = function(boot) {
      plots <- self$results$plots
      has_ea <- !is.null(boot$edge) &&
        isTRUE(self$options$plotEdgeAccuracy) && !is.null(boot$edge$plot_edges)
      plots$plotEdgeAccuracyImg$setVisible(has_ea)
      if (has_ea) {
        ea_state <- psynet_bootstrap_image("plotEdgeAccuracy", boot$edge_saved$key, boot$edge)$state
        if (!identical(plots$plotEdgeAccuracyImg$state, ea_state)) {
          plots$plotEdgeAccuracyImg$setState(ea_state)
        }
      }

      has_ed <- !is.null(boot$edge) &&
        isTRUE(self$options$plotEdgeDiff) && !is.null(boot$edge$plot_edge_diff)
      plots$plotEdgeDiffImg$setVisible(has_ed)
      if (has_ed) {
        ed_state <- psynet_bootstrap_image("plotEdgeDiff", boot$edge_saved$key, boot$edge)$state
        if (!identical(plots$plotEdgeDiffImg$state, ed_state)) {
          plots$plotEdgeDiffImg$setState(ed_state)
        }
      }

      diff_keys <- names(boot$edge$plot_centrality_diffs)
      has_cd <- isTRUE(self$options$plotCentralityDiff) && length(diff_keys) > 0L
      arr <- plots$plotCentralityDiffImgs
      arr$setVisible(has_cd)
      for (m in names(psynet_diff_titles)) {
        item <- arr$get(key = m)
        item_visible <- has_cd && m %in% diff_keys
        item$setVisible(item_visible)
        if (item_visible) {
          item_title <- unname(psynet_diff_titles[[m]])
          if (!identical(item$title, item_title)) item$setTitle(item_title)
          item_state <- psynet_bootstrap_image("plotCentralityDiff", boot$edge_saved$key,
                                               boot$edge, metric = m)$state
          if (!identical(item$state, item_state)) {
            item$setState(item_state)
          }
        }
      }

      has_st <- !is.null(boot$case) &&
        isTRUE(self$options$plotCentralityStability) && !is.null(boot$case$plot_stability)
      plots$plotStabilityImg$setVisible(has_st)
      if (has_st) {
        st_state <- psynet_bootstrap_image("plotCentralityStability", boot$case_saved$key,
                                           boot$case, boot$selected)$state
        if (!identical(plots$plotStabilityImg$state, st_state)) {
          plots$plotStabilityImg$setState(st_state)
        }
      }

      invisible(NULL)
    },

    .syncBootstrapNotices = function(boot) {
      outputs <- c("tableCentralityStability", "tableEdgeAccuracy", "tablePairwiseDifferences",
                   "tableBootstrapDetails", "plotEdgeAccuracy", "plotEdgeDiff",
                   "plotCentralityDiff", "plotCentralityStability")
      show <- any(vapply(outputs, function(option) isTRUE(self$options$get(option)), logical(1)))
      psynet_sync_notices(self$results$bootstrapNotice, self$options,
                          warnings = if (show) boot$notes else character())
      invisible(NULL)
    },

    .syncNotes = function(core_saved, metrics, style_check, boot) {
      core <- core_saved$core
      style <- style_check$style
      method_status <- psynet_sync_output_method_notes(
        self$results, core, metrics, style,
        boot$edge_saved, boot$case_saved, boot$edge_current, boot$case_current
      )
      parallel_batches <- c(boot$edge_saved$batches, boot$case_saved$batches)
      parallel_used <- any(vapply(parallel_batches, function(batch) {
        metadata <- batch$run_metadata
        isTRUE(metadata$requested_cores > 1L) &&
          identical(unname(metadata$package_versions["bootnet"]), "1.8") &&
          !identical(metadata$status, "Not run")
      }, logical(1)))
      parallel_note <- if (parallel_used) paste(
        "With bootnet 1.8, the main-process random seed does not ensure identical results across fresh parallel bootstrap runs.",
        "Use one Processing Core when repeatability is required. Saved bootstrap results remain unchanged when redisplayed."
      ) else character()
      psynet_sync_notices(
        self$results$statusNotice, self$options,
        info = c(if (private$.legacyBootstrap)
                   "The earlier bootstrap request was cleared. Enable Run bootstrap to request new resamples.",
                 if (identical(core_saved$source_version, "0.21.33"))
                   "The network was restored from PSYNET 0.21.33 after checking its saved inputs and software versions.",
                 method_status, psynet_analysis_notes(core, metrics, style)),
        warnings = c(parallel_note, style_check$warnings, psynet_core_warning_text(core), metrics$warnings,
                     boot$edge$warnings, boot$case$warnings),
        errors = boot$errors
      )
      invisible(NULL)
    },

    .run = function() {
      if (length(self$options$nodes) < 3L) return(private$.showEmpty())
      private$.bootstrapErrors <- character()
      private$.attemptedBootstrap <- FALSE
      context <- private$.context()
      core <- private$.estimateCore(context)
      metrics <- private$.estimateMetrics(context, core)
      private$.runBootstrap(context, core, metrics)
      private$.syncCachedOutputs()
      invisible(NULL)
    },

    .plotNetwork = function(image, ...) {
      core <- psynet_read_core_state(self$results$coreState$state)$core
      metrics <- psynet_saved_state(self$results$metricsState$state, "node metrics")$metrics
      item <- psynet_saved_state(image$state, "image settings")
      if (is.null(core) || is.null(metrics) || is.null(item)) return(FALSE)

      payload <- list(
        values = list(
          W = core$W,
          n_active_edges = core$n_active_edges,
          node_names = core$node_names,
          random_seed = core$random_seed,
          measurement_level = core$measurement_level,
          estimation_method = core$estimation_method,
          ebic_gamma = core$ebic_gamma,
          compute_predictability = isTRUE(metrics$compute_predictability),
          show_predictability_rings = isTRUE(item$style$showPredictabilityRings),
          r2_apparent_exact = metrics$r2_apparent_exact
        )
      )
      psynet_draw_network(payload, item$style)
      TRUE
    },

    .plotDistributions = function(image, ...) {
      core <- psynet_read_core_state(self$results$coreState$state)$core
      if (is.null(core)) return(FALSE)
      use_npn <- identical(core$measurement_level, "continuous") && isTRUE(core$use_npn)
      df <- psynet_distribution_data(self$data[, core$node_names, drop = FALSE], core)
      # The NPN data frame can have syntactic R names; draw the selected labels.
      names(df) <- core$node_names
      psynet_draw_distributions(df, core$measurement_level, use_npn = use_npn)
      TRUE
    },

    .plotCentralityRaw = function(image, ...) {
      core <- psynet_read_core_state(self$results$coreState$state)$core
      metrics <- psynet_saved_state(self$results$metricsState$state, "node metrics")$metrics
      if (is.null(core) || is.null(metrics)) return(FALSE)
      psynet_draw_centrality(core, metrics, "Raw")
    },

    .plotCentralityZ = function(image, ...) {
      core <- psynet_read_core_state(self$results$coreState$state)$core
      metrics <- psynet_saved_state(self$results$metricsState$state, "node metrics")$metrics
      if (is.null(core) || is.null(metrics)) return(FALSE)
      psynet_draw_centrality(core, metrics, "Z")
    },

    .renderBootstrapImage = function(image, option, cache) {
      unavailable <- function() stop("This bootstrap figure is unavailable for the current settings.",
                                     call. = FALSE)
      if (!isTRUE(self$options$get(option)) || !isTRUE(image$visible)) unavailable()
      item <- psynet_saved_state(image$state, "image settings")
      core <- psynet_read_core_state(self$results$coreState$state)
      cache <- psynet_saved_state(cache, "bootstrap results")
      if (is.null(item) || is.null(core$model_key) || !identical(cache$schema, 2L) ||
          !identical(cache$core_key, core$model_key) ||
          !identical(cache$n_boot, as.integer(self$options$nBoot))) unavailable()
      current_settings <- psynet_model_settings(lapply(psynet_core_options, self$options$get))
      if (!isTRUE(all.equal(core$core[names(current_settings)], current_settings, tolerance = 0)))
        unavailable()

      metrics <- psynet_saved_state(self$results$metricsState$state, "node metrics")$metrics
      if (is.null(metrics)) unavailable()
      active <- c(strength = self$options$computeStrength,
                  expectedInfluence = self$options$computeExpectedInfluence,
                  closeness = self$options$computeCloseness,
                  betweenness = self$options$computeBetweenness)
      selected <- intersect(as.character(metrics$bootstrap_indices), names(active)[active])
      if (identical(option, "plotCentralityDiff") &&
          (!isTRUE(self$results$plots$plotCentralityDiffImgs$visible) ||
           !(image$key %in% selected))) unavailable()
      stability <- identical(option, "plotCentralityStability")
      result <- if (stability) {
        psynet_bootstrap_view(cache, selected, differences = FALSE, stability_table = FALSE)
      } else cache$res
      spec <- psynet_bootstrap_image(option, cache$key, result, selected, image$key)
      if (is.null(spec$plot) || !identical(item, spec$state)) unavailable()
      psynet_draw_bootstrap(spec$plot, stability = stability)
    },

    .plotEdgeAccuracy = function(image, ...) {
      private$.renderBootstrapImage(image, "plotEdgeAccuracy", self$results$bootEdgeState$state)
    },

    .plotEdgeDiff = function(image, ...) {
      private$.renderBootstrapImage(image, "plotEdgeDiff", self$results$bootEdgeState$state)
    },

    .plotCentralityDiff = function(image, ...) {
      private$.renderBootstrapImage(image, "plotCentralityDiff", self$results$bootEdgeState$state)
    },

    .plotStability = function(image, ...) {
      private$.renderBootstrapImage(image, "plotCentralityStability", self$results$bootCaseState$state)
    }
  )
)
