psynet_core_warning_text <- function(core) {
  warnings <- core$warnings
  # Saved core warnings contain deduplicated text. Only pcor rules out a
  # primary fit (or stepwise initialization) as the source of these notices.
  if (!identical(core$estimation_method, "pcor") || !length(warnings)) return(warnings)
  sensitivity <- which(startsWith(warnings, "Note: Network with lowest lambda selected") |
                       startsWith(warnings, "A dense regularized network was selected (lambda"))
  warnings[sensitivity] <- paste("Edge sensitivity analysis (EBICglasso).", warnings[sensitivity])
  warnings
}

psynet_method_notes <- function(core, metrics) {
  continuous <- identical(core$measurement_level, "continuous")
  ordinal <- identical(core$measurement_level, "ordinal")
  npn <- continuous && identical(core$missing_method, "listwise") && isTRUE(core$use_npn)
  fiml <- continuous && identical(core$missing_method, "fiml") && isTRUE(core$has_missing)
  network <- character()

  if (npn) {
    network["psynet_method_npn"] <- paste(
      "Rank-based normal scores were obtained using the shrinkage form of the nonparanormal transformation.",
      "Network estimates refer to the transformed scale."
    )
  }
  if (ordinal) {
    network["psynet_method_polychoric"] <- paste(
      "Polychoric correlations treat ordered categories as discretized latent continuous responses under a Gaussian threshold model.",
      "Network edges describe conditional associations among those latent responses."
    )
  }
  if (continuous && identical(core$missing_method, "fiml") && !fiml) {
    network["psynet_method_fiml_unused"] <- paste(
      "Two-stage FIML was selected; no missing values were present in the analyzed variables,",
      "so Pearson correlations were used."
    )
  }

  nodes <- character()
  columns <- names(metrics$centrality_table)
  if (continuous && isTRUE(metrics$compute_predictability) && "R2_Apparent_Exact" %in% columns) {
    nodes["psynet_method_r2"] <- if (fiml) {
      paste(
        "R\u00b2 is a plug-in estimate based on the FIML-estimated covariance matrix;",
        "out-of-sample predictive performance was not assessed."
      )
    } else if (npn) {
      paste(
        "Apparent R\u00b2 refers to the rank-based normal-score scale.",
        "It is evaluated on the data used to estimate the network and does not assess out-of-sample performance."
      )
    } else {
      paste(
        "Apparent R\u00b2 is evaluated on the observations used to estimate the network.",
        "It describes prediction on the original score scale and does not assess out-of-sample performance."
      )
    }
  }
  if ("ExpectedInf_Raw" %in% columns && "expectedInfluence" %in% names(metrics$centrality_indices)) {
    nodes["psynet_method_ei"] <- paste(
      "One-step expected influence is the sum of the signed edge weights connected to each node.",
      "Its interpretation depends on the direction of variable scoring."
    )
  }

  variability <- c(psynet_method_variability = paste(
    "Correlations are calculated across nodes using raw-score standard deviations and strength.",
    "Interpretation depends on the units and ranges of the variables.",
    "These associations alone do not establish that score variability has distorted the network."
  ))
  if (ordinal) {
    variability["psynet_method_ordinal_coding"] <-
      "For ordinal variables, raw-score standard deviations also depend on category coding."
  }
  list(network = network, nodes = nodes, variability = variability)
}

psynet_bootstrap_method_notes <- function(edge_cache, case_cache, edge_current, case_current) {
  caches <- list(nonparametric = edge_cache, case = case_cache)
  current <- c(nonparametric = isTRUE(edge_current), case = isTRUE(case_current))
  has_npn <- vapply(caches, function(cache) {
    !is.null(cache) && identical(cache$context$measurement_level, "continuous") &&
      identical(cache$context$missing_method, "listwise") && isTRUE(cache$context$use_npn) &&
      any(vapply(cache$batches, function(batch) {
        isTRUE(batch$run_metadata$completed_n_boot > 0L)
      }, logical(1L)))
  }, logical(1L))
  text <- "The normal-score transformation was re-estimated within each bootstrap resample."
  if (all(has_npn) && all(current)) {
    return(c(psynet_method_bootstrap_npn = text))
  }

  notes <- character()
  labels <- c(nonparametric = "Nonparametric bootstrap", case = "Case-dropping bootstrap")
  for (procedure in names(caches)[has_npn]) {
    scope <- if (current[[procedure]]) "" else " (saved settings)"
    notes[paste0("psynet_method_bootstrap_npn_", procedure)] <-
      paste0(labels[[procedure]], scope, ": ", text)
  }
  notes
}

psynet_sync_table_method_notes <- function(table, notes) {
  existing <- as.character(names(table$notes))
  keys <- union(names(notes), existing[startsWith(existing, "psynet_method_")])
  for (key in keys) {
    text <- if (key %in% names(notes)) unname(notes[[key]]) else NULL
    previous <- table$notes[[key]]
    if (is.null(text)) {
      if (!is.null(previous)) table$setNote(key, NULL)
    } else if (is.null(previous) || !identical(previous$note, text) || !identical(previous$init, FALSE)) {
      table$setNote(key, text, init = FALSE)
    }
  }
  invisible(NULL)
}

psynet_sync_output_method_notes <- function(results, core, metrics, style,
                                            edge_cache, case_cache, edge_current, case_current) {
  notes <- psynet_method_notes(core, metrics)
  visible <- function(table) isTRUE(table$visible) && table$rowCount > 0L
  summary_visible <- visible(results$networkSummary)
  correlations_visible <- visible(results$corrMatrixR)
  nodes_visible <- visible(results$nodeMetrics)
  psynet_sync_table_method_notes(results$networkSummary, if (summary_visible) notes$network else character())
  psynet_sync_table_method_notes(results$corrMatrixR,
    if (!summary_visible && correlations_visible) notes$network else character())
  psynet_sync_table_method_notes(results$nodeMetrics, if (nodes_visible) notes$nodes else character())
  psynet_sync_table_method_notes(results$diffVariability,
    if (visible(results$diffVariability)) notes$variability else character())
  status <- character()
  plots <- results$plots
  network_visible <- isTRUE(plots$plotNetworkImg$visible)
  if (!summary_visible && !correlations_visible && network_visible) {
    status <- c(status, notes$network)
  }
  if (!nodes_visible && network_visible && isTRUE(style$showPredictabilityRings) &&
      any(is.finite(metrics$r2_apparent_exact))) {
    status <- c(status, notes$nodes[names(notes$nodes) == "psynet_method_r2"])
  }
  ei_case <- isTRUE(case_current) && "expectedInfluence" %in% union(case_cache$available, psynet_bootstrap_incomplete(case_cache))
  ei_edge <- isTRUE(edge_current) && "expectedInfluence" %in% union(edge_cache$available, psynet_bootstrap_incomplete(edge_cache))
  differences <- plots$plotCentralityDiffImgs
  ei_difference <- isTRUE(differences$visible) &&
    "expectedInfluence" %in% unlist(differences$itemKeys) &&
    isTRUE(differences$get(key = "expectedInfluence")$visible)
  ei_visible <- isTRUE(plots$plotCentralityRawImg$visible) || isTRUE(plots$plotCentralityZImg$visible) ||
    (ei_case && (visible(results$centralityStability) || isTRUE(plots$plotStabilityImg$visible))) ||
    (ei_edge && (visible(results$pairwiseDifferences) || ei_difference))
  if (!nodes_visible && ei_visible) {
    status <- c(status, notes$nodes[names(notes$nodes) == "psynet_method_ei"])
  }
  unname(status)
}
