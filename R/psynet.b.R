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

psynet_preprocessing_error <- function(settings) {
  if (identical(settings$measurement_level, "ordinal")) {
    if (!identical(settings$missing_method, "listwise")) {
      return("For ordinal variables, select Complete Cases (Listwise Deletion). Two-Stage FIML is available for continuous variables only.")
    }
    if (isTRUE(settings$use_npn)) {
      return("Turn off Apply Rank-Based Normal Scores (NPN) for ordinal variables. NPN is available for continuous variables with complete cases.")
    }
  } else if (isTRUE(settings$use_npn) && !identical(settings$missing_method, "listwise")) {
    return("Turn off Apply Rank-Based Normal Scores (NPN) to use Two-Stage FIML, or select Complete Cases (Listwise Deletion).")
  }
  NULL
}


# ==============================================================================
# 2. INPUT VALIDATION, HTML PROGRESS BAR & TABLE PRESENTATION HELPERS
# ==============================================================================

psynet_parse_n_boot <- function(value) {
  if (is.null(value) || length(value) != 1L || is.na(value)) {
    return(list(valid = FALSE, n_boot = 0L, empty = TRUE))
  }
  if (is.numeric(value)) {
    if (!is.finite(value) || value <= 0 || value > .Machine$integer.max || value != floor(value)) {
      return(list(valid = FALSE, n_boot = 0L, empty = FALSE))
    }
    return(list(valid = TRUE, n_boot = as.integer(value), empty = FALSE))
  }
  txt <- as.character(value)
  if (!nzchar(trimws(txt))) {
    return(list(valid = FALSE, n_boot = 0L, empty = TRUE))
  }
  if (!grepl("^[1-9][0-9]*$", txt)) {
    return(list(valid = FALSE, n_boot = 0L, empty = FALSE))
  }
  val <- suppressWarnings(as.integer(txt))
  if (is.na(val) || val <= 0L) {
    return(list(valid = FALSE, n_boot = 0L, empty = FALSE))
  }
  list(valid = TRUE, n_boot = val, empty = FALSE)
}

psynet_bootstrap_plan <- function(cache, procedure, core_key, n_boot, requested, enabled) {
  requested <- unique(as.character(requested))
  compatible <- !is.null(cache) && identical(cache$schema, 2L) &&
    identical(cache$core_key, core_key) && identical(cache$n_boot, as.integer(n_boot))
  available <- if (compatible) cache$available else character()
  missing <- setdiff(requested, available)
  has_result <- compatible && !is.null(cache$res)
  run <- isTRUE(enabled) &&
    (length(missing) > 0L || (identical(procedure, "nonparametric") && !has_result))
  list(
    key = psynet_hash(procedure, core_key, as.integer(n_boot)),
    compatible = compatible,
    available = available,
    missing = missing,
    run = run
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
                                   n_boot, selected) {
  if (!plan$compatible) {
    cache <- list(
      schema = 2L, key = plan$key, core_key = core_key,
      n_boot = as.integer(n_boot), available = character(), res = NULL,
      context = list(
        nodes = core$node_names,
        n_analyzed = nrow(core$analysis_data),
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
  retained_statistics <- if (identical(procedure, "nonparametric")) {
    c(if (is.null(cache$res)) "edge", selected)
  } else {
    selected
  }
  batch$statistics <- intersect(result$run_metadata$statistics, retained_statistics)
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
    new_rows <- result$pairwise_differences
    if (!is.null(new_rows) && nrow(new_rows)) {
      new_rows <- new_rows[new_rows$Metric %in% selected, , drop = FALSE]
      cache$res$pairwise_differences <- rbind(cache$res$pairwise_differences, new_rows)
    }
    for (metric in intersect(names(result$plot_centrality_diffs), selected)) {
      cache$res$plot_centrality_diffs[[metric]] <- result$plot_centrality_diffs[[metric]]
    }
    cache$res$warnings <- unique(c(cache$res$warnings, result$warnings))
  } else {
    cache$res$cs_table <- rbind(cache$res$cs_table, result$cs_table)
    cache$res$stability_curve <- rbind(cache$res$stability_curve, result$stability_curve)
    cache$res$plot_stability <- psynet_bootstrap_stability_plot(
      cache$res$stability_curve, unique(c(cache$available, selected))
    )
    cache$res$warnings <- unique(c(cache$res$warnings, result$warnings))
  }
  cache$available <- unique(c(cache$available, selected))
  cache
}

psynet_bootstrap_view <- function(cache, selected) {
  result <- cache$res
  if (is.null(result)) result <- list()
  if (!is.null(result$pairwise_differences)) {
    result$pairwise_differences <- result$pairwise_differences[
      result$pairwise_differences$Metric %in% c("edge", selected), , drop = FALSE
    ]
  }
  result$plot_centrality_diffs <- result$plot_centrality_diffs[
    intersect(selected, names(result$plot_centrality_diffs))
  ]

  cs <- result$cs_table
  if (!is.null(cs) && "Metric" %in% names(cs)) {
    cs <- cs[cs$Metric %in% selected, , drop = FALSE]
    at_limit <- cs$At_Grid_Limit
    cs$At_Grid_Limit <- ifelse(is.na(at_limit), "Unavailable",
                              ifelse(at_limit, "At tested limit", "Below tested limit"))
  } else {
    cs <- NULL
  }
  missing <- setdiff(selected, psynet_bootstrap_available(cache))
  if (length(missing)) {
    cs <- rbind(cs, data.frame(
      Metric = missing, CS_cor070 = NA_real_, Max_Grid_Drop = NA_real_,
      At_Grid_Limit = "Not computed"
    ))
  }
  if (!is.null(cs) && nrow(cs)) cs <- cs[match(selected, cs$Metric), , drop = FALSE]
  result$cs_table <- cs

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

psynet_bootstrap_configuration_note <- function(cache, compatible) {
  if (is.null(cache) || isTRUE(compatible)) return(character())
  n_boot <- if (!is.null(cache$n_boot)) cache$n_boot else cache$res$effective_n_boot
  count <- if (length(n_boot) && is.finite(n_boot)) {
    sprintf(" (%d requested resamples per procedure)", as.integer(n_boot))
  } else {
    ""
  }
  paste0(
    "Saved bootstrap results", count,
    " do not match the current data, analytical settings or requested resample count. ",
    "Their inferential tables and figures are hidden; the saved results remain available if you restore the matching settings. ",
    "Enable Run Bootstrap with a valid resample count to compute results for the current analysis."
  )
}

psynet_bootstrap_details <- function(edge_cache, case_cache, selected, edge_current, case_current) {
  rows <- list()
  add <- function(procedure, batch, detail, value) {
    if (is.null(value) || !length(value)) value <- "Unavailable"
    value[is.na(value)] <- "Unavailable"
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
    missing <- setdiff(selected, psynet_bootstrap_available(cache))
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
  if (identical(core$missing_method, "fiml") && anyNA(core$analysis_data)) {
    notes <- c(notes, sprintf(
      "Two-stage FIML supplies a plug-in correlation matrix to network estimation. Model-selection criteria use the analyzed sample size (N = %d), not pair-specific sample sizes.",
      nrow(core$analysis_data)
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

psynet_progress_html <- function(title, detail = NULL, pct = NULL) {
  pct_val <- if (is.null(pct)) NULL else max(0L, min(100L, as.integer(round(pct))))
  paste0(
    "<div style='margin:6px 0;padding:10px 12px;border:1px solid #d0d7de;border-radius:6px;background:#f8f9fa;'>",
    "<div style='display:flex;justify-content:space-between;font-weight:600;margin-bottom:6px;'>",
    "<span>", psynet_escape_html(title), "</span>",
    if (!is.null(pct_val)) paste0("<span>", pct_val, "%</span>") else "",
    "</div>",
    if (!is.null(pct_val)) paste0(
      "<div style='width:100%;height:10px;background:#e1e4e8;border-radius:5px;overflow:hidden;'>",
      "<div style='width:", pct_val, "%;height:100%;background:#2b6cb0;'></div>",
      "</div>"
    ) else "",
    if (!is.null(detail) && nzchar(detail)) paste0(
      "<div style='margin-top:6px;font-size:0.9em;color:#57606a;'>", psynet_escape_html(detail), "</div>"
    ) else "",
    "</div>"
  )
}

psynet_table_empty <- function(table) {
  length(table$columns) == 0L || table$rowCount == 0L
}

psynet_is_whole_vector <- function(x) {
  is.numeric(x) && length(x) > 0L && all(is.na(x) | (is.finite(x) & abs(x - round(x)) < 1e-12))
}

psynet_fill_table <- function(results, id, data, preserve_col_names = FALSE, note_key = NULL, note_text = NULL) {
  table <- results$get(id)
  available <- !is.null(data) && nrow(data) > 0L

  if (!available) {
    table$deleteRows()
    table$setVisible(FALSE)
    return(invisible(NULL))
  }

  if (identical(id, "pairwiseDifferences") && "CI_Excludes_Zero" %in% names(data)) {
    significant <- data$CI_Excludes_Zero
    data$CI_Excludes_Zero <- ifelse(is.na(significant), "Unavailable", ifelse(significant, "Yes", "No"))
  }

  labels <- names(data)
  keys <- as.character(labels)
  if (preserve_col_names && length(keys) > 1L) {
    # Solid interprets brackets as column folds and uses a JS object for its keys.
    # Keep user labels for the header while protecting the renderer's internal keys.
    js_properties <- c("__proto__", "constructor", "toString", "valueOf", "hasOwnProperty",
                       "isPrototypeOf", "propertyIsEnumerable", "toLocaleString",
                       "__defineGetter__", "__defineSetter__", "__lookupGetter__", "__lookupSetter__")
    reserved <- which(grepl("[", keys, fixed = TRUE) | keys %in% js_properties)
    keys[reserved] <- paste0(".psynet_node_", reserved)
  }
  keys <- make.unique(keys)

  if (length(keys) && length(table$columns) && !identical(names(table$columns), keys)) {
    table <- psynetTable$new(
      options = table$options,
      name = id,
      title = table$title,
      clearWith = as.list(psynet_table_clear[[id]])
    )
    results$add(table)
  }

  table$deleteRows()
  table$setVisible(TRUE)

  need_cols <- length(table$columns) == 0L
  for (j in seq_along(data)) {
    x <- data[[j]]
    matrix_value <- preserve_col_names && j > 1L
    is_int_col <- (!matrix_value && labels[j] %in% psynet_integer_cols) ||
      (identical(id, "codingTable") && identical(labels[j], "Code") && psynet_is_whole_vector(x))

    if (is_int_col && is.numeric(x)) {
      data[[j]] <- as.integer(round(x))
      type <- "integer"
    } else if (is.integer(x) && !is.factor(x)) {
      type <- "integer"
    } else if (is.numeric(x)) {
      type <- "number"
    } else {
      data[[j]] <- as.character(x)
      type <- "text"
    }

    if (need_cols) {
      col_title <- if (matrix_value) {
        labels[j]
      } else if (labels[j] %in% names(psynet_col_titles)) {
        psynet_col_titles[[labels[j]]]
      } else {
        gsub("_", " ", labels[j], fixed = TRUE)
      }

      super_title <- if (!matrix_value && labels[j] %in% c("CI95_Lower", "CI95_Upper")) {
        "95% CI"
      } else {
        NULL
      }

      format <- if (!matrix_value && labels[j] %in% psynet_pvalue_cols) "zto,pvalue" else ""

      table$addColumn(
        name = keys[j],
        title = col_title,
        superTitle = super_title,
        type = type,
        format = format
      )
    } else if ((identical(id, "nodeMetrics") && identical(labels[j], "R2_Apparent_Exact")) ||
               (identical(id, "pairwiseDifferences") && identical(labels[j], "CI_Excludes_Zero")) ||
               (identical(id, "centralityStability") && identical(labels[j], "At_Grid_Limit"))) {
      table$getColumn(keys[j])$setTitle(psynet_col_titles[[labels[j]]])
    }
  }

  names(data) <- keys
  for (i in seq_len(nrow(data))) {
    table$addRow(rowKey = i, values = as.list(data[i, , drop = FALSE]))
  }

  if (!is.null(note_key)) {
    table$setNote(note_key, if (length(note_text) && nzchar(note_text)) note_text else NULL,
                  init = FALSE)
  }

  invisible(NULL)
}

# Build the compact vertical Global Network Summary (Section | Metric | Value)
# while preserving native numeric precision for continuous statistics, exact
# integer formatting for discrete counts, and conditional omission of
# structurally inapplicable fields.
psynet_fill_network_summary <- function(results, core) {
  table <- results$get("networkSummary")
  s <- core$network_summary
  if (is.null(s) || nrow(s) == 0L) {
    table$deleteRows()
    table$setVisible(FALSE)
    return(invisible(NULL))
  }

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
  missing_label <- if (identical(core$missing_method, "fiml")) "Two-Stage FIML" else "Listwise Deletion"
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
  if (!identical(names(table$columns), names(row))) {
    table <- psynetTable$new(
      options = table$options, name = "networkSummary", title = table$title,
      clearWith = as.list(psynet_table_clear$networkSummary)
    )
    results$add(table)
    titles <- c(section = "Section", metric = "Metric", value = "Value")
    for (item in rows) {
      for (field in names(item)) {
        type <- switch(typeof(item[[field]]), integer = "integer", double = "number", "text")
        table$addColumn(
          name = paste0(field, "[", item$metric, "]"), title = titles[[field]],
          type = type, combineBelow = identical(field, "section")
        )
      }
    }
  }
  table$deleteRows()
  table$addRow(rowKey = 1L, values = row)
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

psynet_format_metric_column <- function(df) {
  if (is.null(df) || nrow(df) == 0L || !"Metric" %in% names(df)) return(df)
  df$Metric <- psynet_metric_display_name(df$Metric)
  df
}

psynetStyleHtml <- R6::R6Class(
  "psynetStyleHtml",
  inherit = jmvcore::Html,
  public = list(
    asString = function() ""
  )
)


# ==============================================================================
# 3. JAMOVI R6 ANALYSIS CLASS (MODULAR INCREMENTAL LIFECYCLE)
# ==============================================================================

psynetClass <- R6::R6Class(
  "psynetClass",
  inherit = psynetBase,
  public = list(

    serialize = function(final = FALSE, createErrorOnFailure = TRUE, includeState = TRUE) {
      response <- super$serialize(final, createErrorOnFailure, includeState)
      # jamovi Solid 2.7.41 accepts at most 4 MiB, including its ComsMessage envelope.
      if (length(response) <= 4 * 1024^2 - 64L) return(response)

      private$.results <- psynetResults$new(options = self$options)
      private$.results$.setParent(self)
      self$setError(paste(
        "These results exceed the 4 MiB limit of jamovi Solid 2.7.41.",
        "Select fewer nodes or run the standalone R script for the full output."
      ))
      original <- private$.options
      on.exit(private$.options <- original)
      private$.options <- jmvcore::Options$new()
      super$serialize(final, createErrorOnFailure, includeState = FALSE)
    }
  ),
  private = list(

    .init = function() {
      psynet_prepare_tables(self$results, psynet_table_clear)
      style_file <- system.file("psynet.css", package = "PSYNET", mustWork = TRUE)
      output_style <- paste(readLines(style_file, warn = FALSE), collapse = "\n")
      style_result <- psynetStyleHtml$new(
        options = self$options, name = "psynetOutputStyle", title = "",
        visible = TRUE, clearWith = character()
      )
      self$results$add(style_result)
      style_result$setContent(paste0("<style>", output_style, "</style>"))
      if (length(self$options$nodes) < 3L) {
        private$.clearAll(waiting = TRUE, preserve = TRUE)
      }
    },

    .clearAll = function(waiting = FALSE, preserve = FALSE) {
      if (!preserve) {
        self$results$coreState$setState(NULL)
        self$results$metricsState$setState(NULL)
        self$results$bootEdgeState$setState(NULL)
        self$results$bootCaseState$setState(NULL)
        self$results$bootDisplayState$setState(NULL)
      }
      for (id in names(psynet_table_clear)) {
        if (preserve) self$results$get(id)$setVisible(FALSE)
        else psynet_fill_table(self$results, id, NULL)
      }
      self$results$bootstrapNotice$setVisible(FALSE)
      for (item in self$results$plots$plotCentralityDiffImgs$items) item$setVisible(FALSE)
      for (plot in self$results$plots$items) plot$setVisible(FALSE)
      self$results$statusNotice$setVisible(waiting)
      if (waiting) {
        self$results$statusNotice$setContent(paste0(
          "<p>Select at least three variables in Network Nodes.</p>",
          "<p>For clearer plots, use short, unique variable names, ",
          "preferably no more than 3 characters.</p>"
        ))
      }
    },

    .reportProgress = function(title, detail = NULL, pct = NULL) {
      self$results$statusNotice$setContent(psynet_progress_html(title, detail, pct))
      self$results$statusNotice$setVisible(TRUE)
      private$.checkpoint()
    },

    .syncTable = function(id, show, data, dirty, preserve_col_names = FALSE,
                          note_key = NULL, note_text = NULL) {
      tbl <- self$results$get(id)
      available <- isTRUE(show) && !is.null(data) && nrow(data) > 0L
      if (!available) {
        if (dirty) tbl$deleteRows()
        tbl$setVisible(FALSE)
        return(invisible(NULL))
      }
      if (dirty || psynet_table_empty(tbl)) {
        psynet_fill_table(
          self$results, id, data,
          preserve_col_names = preserve_col_names,
          note_key = note_key,
          note_text = note_text
        )
      } else {
        tbl$setVisible(TRUE)
        if (!is.null(note_key)) {
          tbl$setNote(note_key, if (length(note_text) && nzchar(note_text)) note_text else NULL,
                      init = FALSE)
        }
      }
      invisible(NULL)
    },

    .run = function() {
      nodes <- self$options$nodes
      if (length(nodes) < 3L) {
        private$.clearAll(waiting = TRUE, preserve = TRUE)
        return(invisible(NULL))
      }

      data <- self$data[, nodes, drop = FALSE]
      env_sig <- list(psynet_pkg_versions(), R.version.string, RNGkind())

      core_settings <- lapply(psynet_core_options, self$options$get)
      metric_settings <- lapply(psynet_metric_options, self$options$get)
      preprocessing_error <- psynet_preprocessing_error(core_settings)
      if (!is.null(preprocessing_error)) {
        private$.clearAll(waiting = FALSE, preserve = TRUE)
        stop(preprocessing_error, call. = FALSE)
      }
      style <- stats::setNames(lapply(psynet_style_options, self$options$get), psynet_style_options)
      style_check <- psynet_sanitize_network_style(style, self$results$plots$plotNetworkImg$state$style)
      style <- style_check$style

      # --- BOOTSTRAP INPUT VALIDATION ---
      run_boot_checked <- isTRUE(self$options$runBootstrap)
      parsed_boot <- psynet_parse_n_boot(self$options$nBoot)
      boot_active <- run_boot_checked && isTRUE(parsed_boot$valid)
      boot_note <- if (run_boot_checked && !parsed_boot$valid) {
        if (parsed_boot$empty) {
          "Bootstrap is enabled, but Resamples per Procedure is empty. Enter a positive integer and press Enter to run the bootstrap."
        } else {
          "Resamples per Procedure must be a positive integer. Bootstrap was not executed."
        }
      } else {
        character()
      }

      boot_settings <- list(
        n_boot = parsed_boot$n_boot,
        n_core = as.integer(self$options$nCore)
      )

      # --- STAGE 1: CORE GGM ESTIMATION (CACHED INDEPENDENTLY) ---
      core_key <- psynet_hash("core", data, core_settings, env_sig)
      model_key <- psynet_hash("model", data, psynet_model_settings(core_settings), env_sig)
      core_saved <- self$results$coreState$state
      core_changed <- !identical(core_saved$key, core_key)

      if (core_changed) {
        self$results$metricsState$setState(NULL)

        core <- tryCatch(
          psynet_run_core(data, core_settings, progress = private$.reportProgress),
          error = function(e) {
            private$.clearAll(waiting = FALSE, preserve = TRUE)
            stop(e)
          }
        )
        core_saved <- list(key = core_key, core = core)
        self$results$coreState$setState(core_saved)
      }
      core <- core_saved$core

      # Stage 1 tables (populated lazily from cached coreState when visible)
      has_coding <- isTRUE(self$options$tableOrdinalCoding) &&
        identical(core$measurement_level, "ordinal") &&
        !is.null(core$level_map) && nrow(core$level_map) > 0L
      private$.syncTable("codingTable", has_coding, core$level_map, core_changed)

      show_summary <- isTRUE(self$options$tableNetworkSummary)
      if (show_summary) {
        if (core_changed || psynet_table_empty(self$results$networkSummary)) {
          psynet_fill_network_summary(self$results, core)
        } else {
          self$results$networkSummary$setVisible(TRUE)
        }
      } else {
        if (core_changed) self$results$networkSummary$deleteRows()
        self$results$networkSummary$setVisible(FALSE)
      }

      private$.syncTable(
        "nodeDiagnostics",
        isTRUE(self$options$tableNodeDiagnostics),
        psynet_prepare_node_diagnostics(core),
        core_changed,
        note_key = "kurtosis",
        note_text = "Kurtosis values represent sample excess kurtosis (fourth standardized moment minus 3)."
      )

      is_continuous <- identical(core$measurement_level, "continuous")
      private$.syncTable(
        "mardiaRaw",
        is_continuous && isTRUE(self$options$tableMardiaRaw),
        if (is_continuous) core$mardia_raw else NULL,
        core_changed
      )
      private$.syncTable(
        "mardiaNpn",
        is_continuous && isTRUE(core$use_npn) && isTRUE(self$options$tableMardiaNpn),
        if (is_continuous && isTRUE(core$use_npn)) core$mardia_npn else NULL,
        core_changed
      )
      private$.syncTable(
        "diffVariability",
        isTRUE(self$options$tableDiffVariability),
        core$variability_table,
        core_changed
      )
      private$.syncTable(
        "edgesSensitivity",
        isTRUE(self$options$tableEdgesSensitivity),
        core$edge_table,
        core_changed
      )
      private$.syncTable(
        "corrMatrixR",
        isTRUE(self$options$tableCorrMatrixR),
        data.frame(Node = core$node_names, core$R, check.names = FALSE),
        core_changed,
        preserve_col_names = TRUE
      )
      private$.syncTable(
        "partialCorrW",
        isTRUE(self$options$tablePartialCorrW),
        data.frame(Node = core$node_names, core$W, check.names = FALSE),
        core_changed,
        preserve_col_names = TRUE
      )
      private$.syncTable(
        "precisionK",
        isTRUE(self$options$tablePrecisionK),
        data.frame(Node = core$node_names, core$K, check.names = FALSE),
        core_changed,
        preserve_col_names = TRUE
      )

      # --- STAGE 2: NODE METRICS & PREDICTABILITY (REUSES coreState) ---
      metrics_key <- psynet_hash("metrics", core_key, metric_settings)
      metrics_saved <- self$results$metricsState$state
      metrics_changed <- core_changed || !identical(metrics_saved$key, metrics_key)

      if (metrics_changed) {
        metrics <- psynet_run_metrics(core, metric_settings)
        metrics_saved <- list(key = metrics_key, metrics = metrics)
        self$results$metricsState$setState(metrics_saved)
      }
      metrics <- metrics_saved$metrics

      private$.syncTable(
        "nodeMetrics",
        isTRUE(self$options$tableNodeMetrics),
        metrics$centrality_table,
        metrics_changed
      )

      # --- STAGE 3A & 3B: BOOTSTRAP (CACHED SEPARATELY PER PROCEDURE) ---
      selected_metrics <- as.character(metrics$bootstrap_indices)
      boot_edge_saved <- self$results$bootEdgeState$state
      boot_case_saved <- self$results$bootCaseState$state
      edge_plan <- psynet_bootstrap_plan(
        boot_edge_saved, "nonparametric", model_key, boot_settings$n_boot,
        selected_metrics, boot_active
      )
      case_plan <- psynet_bootstrap_plan(
        boot_case_saved, "case", model_key, boot_settings$n_boot,
        selected_metrics, boot_active
      )
      need_boot_edge <- edge_plan$run
      need_boot_case <- case_plan$run
      both_needed <- need_boot_edge && need_boot_case

      if (need_boot_edge) {
        edge_metrics <- psynet_bootstrap_metric_subset(metrics, edge_plan$missing)
        edge_result <- tryCatch(
          psynet_run_boot_edges(
            core, edge_metrics, boot_settings,
            progress = private$.reportProgress,
            pct_start = 0L,
            pct_end = if (both_needed) 50L else 100L
          ),
          error = function(e) {
            private$.clearAll(waiting = FALSE, preserve = TRUE)
            stop(e)
          }
        )
        boot_edge_saved <- psynet_bootstrap_merge(
          boot_edge_saved, edge_result, edge_plan, "nonparametric",
          core, model_key, boot_settings$n_boot, edge_plan$missing
        )
        self$results$bootEdgeState$setState(boot_edge_saved)
      }

      if (need_boot_case) {
        case_metrics <- psynet_bootstrap_metric_subset(metrics, case_plan$missing)
        case_result <- tryCatch(
          psynet_run_boot_case(
            core, case_metrics, boot_settings,
            progress = private$.reportProgress,
            pct_start = if (both_needed) 50L else 0L,
            pct_end = 100L
          ),
          error = function(e) {
            private$.clearAll(waiting = FALSE, preserve = TRUE)
            stop(e)
          }
        )
        boot_case_saved <- psynet_bootstrap_merge(
          boot_case_saved, case_result, case_plan, "case",
          core, model_key, boot_settings$n_boot, case_plan$missing
        )
        self$results$bootCaseState$setState(boot_case_saved)
      }

      edge_current <- psynet_bootstrap_plan(
        boot_edge_saved, "nonparametric", model_key, boot_settings$n_boot,
        selected_metrics, FALSE
      )$compatible
      case_current <- psynet_bootstrap_plan(
        boot_case_saved, "case", model_key, boot_settings$n_boot,
        selected_metrics, FALSE
      )$compatible
      edge_configuration <- psynet_bootstrap_configuration_note(boot_edge_saved, edge_current)
      case_configuration <- psynet_bootstrap_configuration_note(boot_case_saved, case_current)
      boot_edge <- psynet_bootstrap_view(if (edge_current) boot_edge_saved else NULL, selected_metrics)
      boot_case <- psynet_bootstrap_view(if (case_current) boot_case_saved else NULL, selected_metrics)
      missing_metrics <- unique(c(
        setdiff(selected_metrics, psynet_bootstrap_available(boot_edge_saved)),
        setdiff(selected_metrics, psynet_bootstrap_available(boot_case_saved))
      ))
      missing_note <- if (length(missing_metrics)) {
        paste0(
          paste(psynet_metric_display_name(missing_metrics), collapse = ", "),
          ": Not computed. Enable Run Bootstrap with a positive resample count to compute the missing results."
        )
      } else if (is.null(boot_edge_saved)) {
        "Bootstrap results: Not computed. Enable Run Bootstrap with a positive resample count to compute them."
      } else {
        character()
      }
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
            as.character(boot_edge$pairwise_differences$Metric)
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
        missing_note,
        difference_status
      ))
      bootstrap_notice <- if (length(bootstrap_notes)) {
        paste0("<ul>", paste0("<li>", psynet_escape_html(bootstrap_notes), "</li>", collapse = ""), "</ul>")
      } else {
        ""
      }

      display_keys <- self$results$bootDisplayState$state
      if (is.null(display_keys)) display_keys <- list()
      new_display_keys <- display_keys
      cs_table <- psynet_format_metric_column(boot_case$cs_table)
      cs_note <- paste(c(case_configuration,
        "CS Position describes whether the CS coefficient reaches the largest tested case drop. Unavailable indicates that the coefficient could not be estimated; Not computed indicates that no bootstrap result is stored for the selected metric."),
        collapse = " ")
      new_display_keys$centralityStability <- psynet_hash(cs_table, cs_note)
      private$.syncTable(
        "centralityStability", isTRUE(self$options$tableCentralityStability) && case_current, cs_table,
        !identical(display_keys$centralityStability, new_display_keys$centralityStability),
        note_key = "bootstrap", note_text = cs_note
      )

      edge_note <- paste(edge_configuration, collapse = " ")
      new_display_keys$edgeAccuracy <- psynet_hash(boot_edge$edge_accuracy_table, edge_note)
      private$.syncTable(
        "edgeAccuracy", isTRUE(self$options$tableEdgeAccuracy) && edge_current, boot_edge$edge_accuracy_table,
        !identical(display_keys$edgeAccuracy, new_display_keys$edgeAccuracy),
        note_key = "bootstrap", note_text = edge_note
      )

      differences <- psynet_format_metric_column(boot_edge$pairwise_differences)
      difference_note <- paste(c(
        "Significant indicates that the pointwise 95% bootstrap interval for the difference excludes zero. No adjustment for multiple comparisons is applied.",
        edge_configuration,
        difference_status,
        if (length(setdiff(selected_metrics, psynet_bootstrap_available(boot_edge_saved)))) missing_note
      ), collapse = " ")
      new_display_keys$pairwiseDifferences <- psynet_hash(differences, difference_note)
      private$.syncTable(
        "pairwiseDifferences", isTRUE(self$options$tablePairwiseDifferences) && edge_current, differences,
        !identical(display_keys$pairwiseDifferences, new_display_keys$pairwiseDifferences),
        note_key = "significance", note_text = difference_note
      )

      show_details <- isTRUE(self$options$tableBootstrapDetails)
      if (show_details) {
        details <- psynet_bootstrap_details(
          boot_edge_saved, boot_case_saved, selected_metrics, edge_current, case_current
        )
        new_display_keys$bootstrapDetails <- psynet_hash(details)
        private$.syncTable(
          "bootstrapDetails", TRUE, details,
          !identical(display_keys$bootstrapDetails, new_display_keys$bootstrapDetails),
          note_key = "counts",
          note_text = paste(
            "Completed network resamples and finite statistic counts describe different stages.",
            "Finite counts exclude nonfinite values; case-dropping counts refer to profile correlations at each tested drop.",
            "When a metric is added later, its batch is recorded separately. Existing edge results retain their original batch."
          )
        )
      } else {
        self$results$bootstrapDetails$setVisible(FALSE)
      }
      if (!identical(display_keys, new_display_keys)) self$results$bootDisplayState$setState(new_display_keys)
      show_boot_tables <- any(vapply(c("tableCentralityStability", "tableEdgeAccuracy",
        "tablePairwiseDifferences", "tableBootstrapDetails"), function(option) isTRUE(self$options$get(option)), logical(1)))
      self$results$bootstrapNotice$setContent(bootstrap_notice)
      self$results$bootstrapNotice$setVisible(show_boot_tables && nzchar(bootstrap_notice))
      boot_edge_key <- psynet_hash(boot_edge_saved$key, boot_edge$edge_accuracy_table)
      boot_case_key <- psynet_hash(boot_case_saved$key, selected_metrics, boot_case$stability_curve)

      # --- STAGE 4: SELECTIVE INCREMENTAL PLOTS ---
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
          plots$plotNetworkImg$.setPath(NULL)
        }
      }

      show_dist <- isTRUE(self$options$plotDistributions)
      plots$plotDistributionsImg$setVisible(show_dist)
      if (show_dist) {
        dist_state <- list(key = core_key)
        if (!identical(plots$plotDistributionsImg$state, dist_state)) {
          plots$plotDistributionsImg$setState(dist_state)
          plots$plotDistributionsImg$.setPath(NULL)
        }
      }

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
          plots$plotCentralityRawImg$.setPath(NULL)
        }
      }

      has_c_z <- isTRUE(self$options$plotCentralityZ) && has_values("Z")
      plots$plotCentralityZImg$setVisible(has_c_z)
      if (has_c_z) {
        plots$plotCentralityZImg$setSize(c_dims$width, c_dims$height)
        c_z_state <- list(key = metrics_key)
        if (!identical(plots$plotCentralityZImg$state, c_z_state)) {
          plots$plotCentralityZImg$setState(c_z_state)
          plots$plotCentralityZImg$.setPath(NULL)
        }
      }

      has_ea <- !is.null(boot_edge) &&
        isTRUE(self$options$plotEdgeAccuracy) && !is.null(boot_edge$plot_edges)
      plots$plotEdgeAccuracyImg$setVisible(has_ea)
      if (has_ea) {
        ea_state <- list(key = boot_edge_key)
        if (!identical(plots$plotEdgeAccuracyImg$state, ea_state)) {
          plots$plotEdgeAccuracyImg$setState(ea_state)
          plots$plotEdgeAccuracyImg$.setPath(NULL)
        }
      }

      has_ed <- !is.null(boot_edge) &&
        isTRUE(self$options$plotEdgeDiff) && !is.null(boot_edge$plot_edge_diff)
      plots$plotEdgeDiffImg$setVisible(has_ed)
      if (has_ed) {
        ed_state <- list(key = boot_edge_key)
        if (!identical(plots$plotEdgeDiffImg$state, ed_state)) {
          plots$plotEdgeDiffImg$setState(ed_state)
          plots$plotEdgeDiffImg$.setPath(NULL)
        }
      }

      diff_keys <- names(boot_edge$plot_centrality_diffs)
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
          item_state <- list(key = boot_edge_saved$key, metric = m)
          if (!identical(item$state, item_state)) {
            item$setState(item_state)
            item$.setPath(NULL)
          }
        }
      }

      has_st <- !is.null(boot_case) &&
        isTRUE(self$options$plotCentralityStability) && !is.null(boot_case$plot_stability)
      plots$plotStabilityImg$setVisible(has_st)
      if (has_st) {
        st_state <- list(key = boot_case_key, metrics = selected_metrics)
        if (!identical(plots$plotStabilityImg$state, st_state)) {
          plots$plotStabilityImg$setState(st_state)
          plots$plotStabilityImg$.setPath(NULL)
        }
      }

      show_boot_plots <- any(vapply(c("plotEdgeAccuracy", "plotEdgeDiff", "plotCentralityDiff",
        "plotCentralityStability"), function(option) isTRUE(self$options$get(option)), logical(1)))
      plots$bootstrapPlotNotice$setContent(bootstrap_notice)
      plots$bootstrapPlotNotice$setVisible(show_boot_plots && nzchar(bootstrap_notice))

      # --- FINAL STATUS & DIAGNOSTIC NOTES ---
      method_status <- psynet_sync_output_method_notes(
        self$results, core, metrics, style,
        boot_edge_saved, boot_case_saved, edge_current, case_current
      )
      parallel_batches <- c(boot_edge_saved$batches, boot_case_saved$batches)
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
      notes <- unique(c(
        boot_note,
        if (show_boot_tables || show_boot_plots) bootstrap_notes,
        parallel_note,
        style_check$warnings,
        method_status,
        psynet_analysis_notes(core, metrics, style),
        core$warnings,
        metrics$warnings,
        if (!is.null(boot_edge)) boot_edge$warnings,
        if (!is.null(boot_case)) boot_case$warnings
      ))
      self$results$statusNotice$setVisible(length(notes) > 0L)
      if (length(notes)) {
        lines <- paste0("<li>", psynet_escape_html(notes), "</li>", collapse = "")
        self$results$statusNotice$setContent(paste0("<ul>", lines, "</ul>"))
      } else {
        self$results$statusNotice$setContent("")
      }
    },

    # ==========================================================================
    # INDIVIDUAL PLOT RENDERERS (READ DIRECTLY FROM MODULAR CACHED STATES)
    # ==========================================================================

    .plotNetwork = function(image, ...) {
      core <- self$results$coreState$state$core
      metrics <- self$results$metricsState$state$metrics
      item <- image$state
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
        ),
        defaults = core$network_draw_spec$defaults,
        draw = core$network_draw_spec$draw
      )
      psynet_draw_network(payload, item$style)
      TRUE
    },

    .plotDistributions = function(image, ...) {
      core <- self$results$coreState$state$core
      if (is.null(core)) return(FALSE)
      use_npn <- identical(core$measurement_level, "continuous") && isTRUE(core$use_npn) &&
        !is.null(core$transformed_data)
      df <- if (use_npn) core$transformed_data else core$analysis_data
      psynet_draw_distributions(df, core$measurement_level, use_npn = use_npn)
      TRUE
    },

    .plotCentralityRaw = function(image, ...) {
      core <- self$results$coreState$state$core
      metrics <- self$results$metricsState$state$metrics
      if (is.null(core) || is.null(metrics)) return(FALSE)
      psynet_draw_centrality(core, metrics, "Raw")
    },

    .plotCentralityZ = function(image, ...) {
      core <- self$results$coreState$state$core
      metrics <- self$results$metricsState$state$metrics
      if (is.null(core) || is.null(metrics)) return(FALSE)
      psynet_draw_centrality(core, metrics, "Z")
    },

    .plotEdgeAccuracy = function(image, ...) {
      res <- self$results$bootEdgeState$state$res
      if (is.null(res) || is.null(res$plot_edges)) return(FALSE)
      psynet_draw_bootstrap(res$plot_edges)
    },

    .plotEdgeDiff = function(image, ...) {
      res <- self$results$bootEdgeState$state$res
      if (is.null(res) || is.null(res$plot_edge_diff)) return(FALSE)
      psynet_draw_bootstrap(res$plot_edge_diff)
    },

    .plotCentralityDiff = function(image, ...) {
      res <- self$results$bootEdgeState$state$res
      item <- image$state
      if (is.null(res) || is.null(item) || is.null(res$plot_centrality_diffs[[item$metric]])) return(FALSE)
      psynet_draw_bootstrap(res$plot_centrality_diffs[[item$metric]])
    },

    .plotStability = function(image, ...) {
      item <- image$state
      res <- psynet_bootstrap_view(self$results$bootCaseState$state, item$metrics)
      if (is.null(res) || is.null(res$plot_stability)) return(FALSE)
      psynet_draw_bootstrap(res$plot_stability, stability = TRUE)
    }
  )
)
