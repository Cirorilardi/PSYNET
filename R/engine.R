# ==============================================================================
# PSYNET: MODULAR JAMOVI ENGINE (INCREMENTAL STAGES + LIVE PROGRESS)
# ==============================================================================

# ==============================================================================
# 1. STANDALONE SETTINGS & DATA DECODING
# ==============================================================================

psynet_setting_names <- c(
  "node_names", "measurement_level", "missing_method", "use_npn",
  "estimation_method", "ebic_gamma", "n_lambda", "lambda_min_ratio",
  "theoretical_threshold", "compute_degree_mean_weight", "compute_strength",
  "compute_expected_influence", "compute_closeness", "compute_betweenness",
  "compute_predictability", "show_predictability_rings", "n_boot", "n_core",
  "random_seed"
)

psynet_assignment <- function(expr, name) {
  is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% name
}

psynet_defaults <- function(source_dir) {
  main <- parse(file = file.path(source_dir, "PSYNET_main.R"), keep.source = FALSE)
  wanted <- c(psynet_setting_names, "csv_separator", "csv_decimal_mark", "missing_values")
  selected <- Filter(function(x) psynet_assignment(x, wanted), as.list(main))

  defaults <- new.env(parent = baseenv())
  for (expr in selected) eval(expr, envir = defaults)
  stopifnot(length(selected) == length(wanted), setequal(ls(defaults), wanted))
  as.list(defaults)
}

psynet_node_data <- function(data, node_names, measurement_level) {
  if (!is.character(node_names) || length(node_names) < 3L ||
      anyNA(node_names) || anyDuplicated(node_names) || anyDuplicated(names(data)) ||
      !all(node_names %in% names(data))) {
    stop("Select at least three distinct, available node variables.")
  }

  data <- data[, node_names, drop = FALSE]
  maps <- list()

  for (node in node_names) {
    x <- data[[node]]
    if (is.numeric(x) && !is.factor(x)) next
    if (!is.factor(x)) stop("Node '", node, "' needs numeric scores or defined factor levels.")

    labels <- levels(x)
    codes <- attr(x, "values", exact = TRUE)

    if (!is.null(codes)) {
      if (!is.numeric(codes) || length(codes) != length(labels)) {
        stop("Invalid numeric category metadata for node '", node, "'.")
      }
      values <- jmvcore::toNumeric(x)
      origin <- "Stored numeric values"
    } else {
      codes <- suppressWarnings(as.numeric(labels))
      origin <- "Numeric level labels"
      if (!all(is.finite(codes))) {
        if (measurement_level != "ordinal") {
          stop("Continuous node '", node, "' has text labels without numeric scores.")
        }
        if (!is.ordered(x)) {
          stop("Declare '", node, "' ordinal and arrange its text levels in score order ",
               "in the data editor before analysis.")
        }
        codes <- seq_along(labels)
        origin <- "Level order (1 to K)"
      }
      values <- codes[as.integer(x)]
    }

    if (any(!is.finite(codes)) || anyDuplicated(codes)) {
      stop("Each category of node '", node, "' needs a distinct finite numeric code.")
    }
    if (measurement_level == "ordinal" && is.unsorted(codes, strictly = TRUE)) {
      stop("The level order of '", node, "' disagrees with its numeric score order. ",
           "Align the level order and scoring in the data editor before analysis.")
    }
    if (!identical(is.na(as.vector(values)), is.na(as.vector(x)))) {
      stop("Missingness changed while decoding node '", node, "'.")
    }

    data[[node]] <- as.numeric(values)
    maps[[node]] <- data.frame(
      Node = rep(node, length(labels)),
      Label = labels,
      Code = codes,
      Source = rep(origin, length(labels)),
      stringsAsFactors = FALSE
    )
  }

  level_map <- if (length(maps)) do.call(rbind, unname(maps)) else
    data.frame(Node = character(), Label = character(), Code = numeric(), Source = character())
  list(data = data, level_map = level_map)
}

psynet_metric_display_name <- function(metric) {
  map <- c(
    edge = "Edge",
    strength = "Strength",
    expectedInfluence = "Expected Influence",
    closeness = "Closeness",
    betweenness = "Betweenness"
  )
  out <- as.character(metric)
  matched <- out %in% names(map)
  out[matched] <- unname(map[out[matched]])
  out
}


# ==============================================================================
# 2. STANDALONE BOUNDARIES & ISOLATED KERNEL LOADER
# ==============================================================================

psynet_statements <- function(stage) {
  call <- body(stage)
  stopifnot(identical(call[[1L]], as.name("evalq")),
            identical(call[[2L]][[1L]], as.name("{")))
  as.list(call[[2L]])[-1L]
}

psynet_boundary <- function(statements, target) {
  at <- which(vapply(statements, psynet_assignment, logical(1), name = target))
  if (length(at) != 1L) stop("Cannot locate the standalone assignment to '", target, "'.")
  at
}

psynet_prepare <- function(state) {
  statements <- psynet_statements(state$prepare_network_data)
  imported <- psynet_boundary(statements, "input_data")
  for (expr in statements[seq.int(imported + 1L, length(statements))]) eval(expr, state)
}

psynet_prepare_figures <- function(state) {
  statements <- psynet_statements(state$prepare_network_figures)
  stopifnot(identical(tail(statements, 1L)[[1L]], quote(if (interactive()) plot_network_results())))
  if (grDevices::dev.cur() == 1L) {
    grDevices::pdf(NULL)
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(which = device), add = TRUE)
  }
  state$save_output <- TRUE
  on.exit(state$save_output <- FALSE, add = TRUE)
  for (expr in head(statements, -1L)) eval(expr, state)
}

psynet_collect <- function(state) {
  statements <- psynet_statements(state$collect_and_export_results)
  stopifnot(length(statements) == 2L, psynet_assignment(statements[[1L]], "results"),
            identical(statements[[2L]][[2L]], quote(save_output)))
  tables <- as.list(statements[[2L]][[3L]])[-1L]
  first <- psynet_boundary(tables, "worksheets")
  last <- psynet_boundary(tables, "workbook_path") - 1L
  for (expr in tables[seq.int(first, last)]) eval(expr, state)
}

# Source PSYNET_functions.R directly into `target_env` so helper functions
# resolve lexical bindings in `target_env`, while keeping worker kernels
# (`npn_transform`, `estimate_ggm`) isolated in a minimal environment for
# parallel bootnet serialization.
psynet_source_into <- function(target_env, source_dir = NULL) {
  if (is.null(source_dir)) source_dir <- system.file("standalone", package = "PSYNET", mustWork = TRUE)
  sys.source(file.path(source_dir, "PSYNET_functions.R"), envir = target_env, keep.source = FALSE)
  kernels <- new.env(parent = environment(psynet_fit))
  for (name in c("npn_transform", "estimate_ggm")) {
    fun <- target_env[[name]]
    environment(fun) <- kernels
    kernels[[name]] <- target_env[[name]] <- fun
  }
  list(env = target_env, kernels = kernels, source_dir = source_dir)
}

psynet_with_rng_guard <- function(expr) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_seed) assign(".Random.seed", previous_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  force(expr)
}

psynet_capture_warnings <- function(expr) {
  warns <- character()
  res <- NULL
  withCallingHandlers(
    utils::capture.output(res <- force(expr), file = nullfile()),
    warning = function(w) {
      warns <<- union(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      details <- trimws(conditionMessage(m))
      if (startsWith(details, "Closeness omitted") ||
          startsWith(details, "Note: Network with lowest lambda selected")) {
        warns <<- union(warns, details)
      }
      invokeRestart("muffleMessage")
    }
  )
  list(value = res, warnings = warns)
}

psynet_network_draw_spec <- function(standalone_env) {
  expressions <- as.list(body(standalone_env$plot_network_results))[-1L]
  network_call <- Filter(function(x) {
    is.call(x) && identical(x[[1L]], quote(qgraph::qgraph))
  }, expressions)
  defaults <- Filter(function(x) {
    is.call(x) && identical(x[[1L]], quote(`<-`)) &&
      as.character(x[[2L]]) %in% c("draw_rings", "ring_values", "network_title")
  }, expressions)
  stopifnot(length(network_call) == 1L, length(defaults) == 3L)
  list(defaults = defaults, draw = network_call[[1L]])
}


# ==============================================================================
# 3. INCREMENTAL STAGE 1: DATA PREPARATION, GGM FIT & TOPOLOGY
# ==============================================================================

psynet_run_core <- function(data, settings, progress = NULL, source_dir = NULL) {
  psynet_with_rng_guard({
    if (is.null(source_dir)) source_dir <- system.file("standalone", package = "PSYNET", mustWork = TRUE)
    defaults <- psynet_defaults(source_dir)
    defaults[names(settings)] <- settings
    defaults$n_boot <- 0L
    defaults$n_core <- 1L
    state <- list2env(defaults, parent = environment(psynet_fit))
    psynet_source_into(state, source_dir)
    state$save_output <- FALSE

    if (!is.null(progress)) progress("Checking data and assumptions", "Validating variables and missingness", 15L)
    nodes <- psynet_node_data(data, state$node_names, state$measurement_level)
    state$input_data <- nodes$data
    state$level_map <- nodes$level_map

    w1 <- psynet_capture_warnings(psynet_prepare(state))$warnings

    if (!is.null(progress)) progress("Estimating Gaussian graphical model", "Computing correlation and precision matrices", 55L)
    w2 <- psynet_capture_warnings(state$fit_network_model(state))$warnings

    if (!is.null(progress)) progress("Summarizing topology and sensitivity", "Evaluating density and regularization path", 85L)
    w3 <- psynet_capture_warnings(state$summarize_network_topology(state))$warnings

    node_strength <- rowSums(abs(state$W))
    node_sd <- state$node_diagnostics$SD_Raw
    cor_sd <- function(method) {
      if (stats::sd(node_sd) > 1e-8 && stats::sd(node_strength) > 1e-8)
        stats::cor(node_sd, node_strength, method = method) else NA_real_
    }
    variability_table <- data.frame(
      N_Nodes = as.integer(state$n_nodes),
      Pearson_r_SD_Str = cor_sd("pearson"),
      Spearman_rho = cor_sd("spearman")
    )

    list(
      node_names = state$node_names,
      measurement_level = state$measurement_level,
      missing_method = state$missing_method,
      use_npn = state$use_npn,
      estimation_method = state$estimation_method,
      ebic_gamma = state$ebic_gamma,
      n_lambda = state$n_lambda,
      lambda_min_ratio = state$lambda_min_ratio,
      theoretical_threshold = state$theoretical_threshold,
      random_seed = state$random_seed,
      level_map = state$level_map,
      analysis_data = state$analysis_data,
      transformed_data = state$transformed_data,
      node_diagnostics = state$node_diagnostics,
      mardia_raw = state$mardia_raw,
      mardia_npn = state$mardia_npn,
      estimated_network = state$estimated_network,
      R = state$R,
      W = state$W,
      K = state$K,
      network_summary = state$network_summary,
      edge_table = state$edge_table,
      variability_table = variability_table,
      n_nodes = as.integer(state$n_nodes),
      possible_edges = as.integer(round(state$possible_edges)),
      n_active_edges = as.integer(state$n_active_edges),
      n_comp = as.integer(state$n_comp),
      retained_rows = state$retained_rows,
      network_draw_spec = psynet_network_draw_spec(state),
      warnings = unique(c(w1, w2, w3))
    )
  })
}


# ==============================================================================
# 4. INCREMENTAL STAGE 2: NODE CENTRALITY & PREDICTABILITY
# ==============================================================================

psynet_run_metrics <- function(core, metric_settings, source_dir = NULL) {
  state <- new.env(parent = environment(psynet_fit))
  psynet_source_into(state, source_dir)
  for (nm in c("node_names", "measurement_level", "R", "W", "K", "n_nodes", "n_comp", "node_diagnostics")) {
    state[[nm]] <- core[[nm]]
  }

  # Preserve standalone computation of Degree and Node Mean Weight, then filter
  # columns according to independent UI toggles.
  want_degree <- isTRUE(metric_settings$compute_degree)
  want_mean_weight <- isTRUE(metric_settings$compute_node_mean_weight)
  want_predictability <- isTRUE(metric_settings$compute_predictability) &&
    identical(core$measurement_level, "continuous")

  state$compute_degree_mean_weight <- want_degree || want_mean_weight
  state$compute_strength <- isTRUE(metric_settings$compute_strength)
  state$compute_expected_influence <- isTRUE(metric_settings$compute_expected_influence)
  state$compute_closeness <- isTRUE(metric_settings$compute_closeness)
  state$compute_betweenness <- isTRUE(metric_settings$compute_betweenness)
  state$compute_predictability <- want_predictability

  res <- psynet_capture_warnings(state$compute_node_metrics(state))

  centrality_table <- state$centrality_table
  if (!want_degree && "Degree" %in% names(centrality_table)) {
    centrality_table$Degree <- NULL
  }
  if (!want_mean_weight && "Node_Mean_Weight" %in% names(centrality_table)) {
    centrality_table$Node_Mean_Weight <- NULL
  }
  if ("Degree" %in% names(centrality_table)) {
    centrality_table$Degree <- as.integer(round(centrality_table$Degree))
  }
  if (!want_predictability && "R2_Apparent_Exact" %in% names(centrality_table)) {
    centrality_table$R2_Apparent_Exact <- NULL
  }

  bootstrap_indices <- names(state$centrality_indices)
  eligible_indices <- bootstrap_indices[vapply(state$centrality_indices, function(x) {
    s <- stats::sd(x)
    is.finite(s) && s > 1e-8
  }, logical(1))]

  list(
    centrality_table = centrality_table,
    centrality_indices = state$centrality_indices,
    index_labels = state$index_labels,
    r2_apparent_exact = state$r2_apparent_exact,
    bootstrap_indices = bootstrap_indices,
    eligible_indices = eligible_indices,
    compute_predictability = want_predictability,
    warnings = res$warnings
  )
}


# ==============================================================================
# 5. INCREMENTAL STAGE 3A & 3B: BOOTSTRAP WITH LIVE PROGRESS BAR
# ==============================================================================

psynet_progress_bar <- function(min, max, ..., batches = FALSE) {
  value <- min
  update <- function(n) {
    value <<- n
    signalCondition(structure(list(message = "", done = n, total = max, batches = batches),
                              class = c("psynet_tick", "condition")))
  }
  update(min)
  structure(list(getVal = function() value, up = update, kill = function() NULL),
            class = "txtProgressBar")
}

psynet_batch_bar <- function(min, max) psynet_progress_bar(min, max, batches = TRUE)

psynet_observed_boot <- function(net, type, settings, progress,
                                 pct_start = 0L, pct_end = 100L, ...) {
  boot <- bootnet::bootnet
  batches <- pbapply::pblapply
  environment(batches) <- list2env(list(startpb = psynet_batch_bar), parent = environment(batches))
  environment(boot) <- list2env(list(txtProgressBar = psynet_progress_bar, pblapply = batches),
                                parent = environment(boot))
  old <- pbapply::pboptions(type = "txt")
  on.exit(pbapply::pboptions(old))
  pass <- 0L
  last <- -Inf
  title <- if (type == "case") "Case-Dropping Bootstrap (Centrality Stability)" else
    "Nonparametric Bootstrap (Edge Accuracy)"
  withCallingHandlers(
    boot(net, type = type, nBoots = settings$n_boot, nCores = settings$n_core, ..., verbose = TRUE),
    psynet_tick = function(e) {
      if (e$done == 0L) pass <<- pass + 1L
      now <- proc.time()[[3L]]
      if (is.null(progress) || (now - last < 0.5 && !e$done %in% c(0, 1, e$total))) return()
      last <<- now
      phase_idx <- max(1L, min(2L, pass))
      phase_label <- c("Fitting networks", "Computing statistics")[phase_idx]
      frac <- if (e$total > 0) e$done / e$total else 1
      # Pass 1 occupies the first 80% of the stage, pass 2 the final 20%.
      stage_frac <- if (phase_idx == 1L) 0.80 * frac else 0.80 + 0.20 * frac
      overall_pct <- pct_start + (pct_end - pct_start) * stage_frac
      detail <- sprintf("%s: %d/%d %s", phase_label,
                        e$done, e$total, if (e$batches) "batches" else "replicates")
      progress(title, detail, overall_pct)
    }
  )
}

# Persist figure data without retaining ggplot environments or bootstrap draws.
psynet_bootstrap_edge_plot <- function(summary) {
  summary$type <- factor(summary$type, levels = "edge")
  ordering <- dplyr::summarise(
    dplyr::group_by(summary, id),
    sample = sample[type == "edge"], mean = mean(mean, na.rm = TRUE),
    .groups = "drop"
  )
  ordering$order <- order(order(ordering$sample, ordering$mean))
  summary <- dplyr::left_join(summary, ordering[c("id", "order")], by = "id")
  summary <- dplyr::arrange(summary, dplyr::row_number(order))
  summary$id <- gsub("^(E|N): ", "", as.character(summary$id))
  summary$id <- factor(summary$id, levels = unique(summary$id))
  summary$lbound <- summary$q2.5
  summary$ubound <- summary$q97.5
  columns <- c("type", "id", "sample", "mean", "lbound", "ubound")
  structure(list(
    kind = "edges",
    data = as.data.frame(summary[, columns, drop = FALSE]),
    y_expand = graphics::par("pin")[1L] / graphics::par("pin")[2L] * 0.01 * c(1, 1)
  ), class = "psynet_bootstrap_plot")
}

psynet_bootstrap_pairwise_plot <- function(contrasts, observed, sample_network) {
  metric <- contrasts$Metric[1L]
  observed <- observed[observed$type == metric &
                         observed$id %in% c(contrasts$Item_A, contrasts$Item_B), ]
  observed <- observed[order(observed$value), ]
  ids <- as.character(observed$id)
  diagonal_fill <- "white"
  if (metric == "edge") {
    graph <- plot(sample_network, DoNotPlot = TRUE)
    edge_ids <- paste(sample_network$labels[graph$Edgelist$from],
                      sample_network$labels[graph$Edgelist$to], sep = "--")
    diagonal_fill <- graph$graphAttributes$Edges$color[match(ids, edge_ids)]
    diagonal_fill[is.na(diagonal_fill)] <- "white"
  }
  title <- switch(metric, edge = "Edge weights", expectedInfluence = "Expected influence",
                  tools::toTitleCase(metric))
  structure(list(
    kind = "pairwise", metric = metric, ids = ids,
    estimates = observed$value,
    item_a = match(contrasts$Item_A, ids), item_b = match(contrasts$Item_B, ids),
    significant = contrasts$CI_Excludes_Zero,
    diagonal_fill = diagonal_fill,
    title = title
  ), class = "psynet_bootstrap_plot")
}

psynet_bootstrap_stability_plot <- function(stability_curve, metrics) {
  if (is.null(stability_curve) || !nrow(stability_curve) || !length(metrics)) return(NULL)
  rows <- stability_curve[stability_curve$Metric %in% metrics, , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  structure(list(kind = "stability", data = as.data.frame(rows), metrics = metrics),
            class = "psynet_bootstrap_plot")
}

psynet_restore_bootstrap_plot <- function(plot) {
  if (!inherits(plot, "psynet_bootstrap_plot")) return(plot)

  if (identical(plot$kind, "edges")) {
    summary <- plot$data
    summary$numericID <- as.numeric(summary$id)
    lower <- data.frame(summary[c("type", "id", "numericID")], ci = summary$lbound)
    upper <- data.frame(summary[c("type", "id", "numericID")], ci = summary$ubound)
    polygon <- rbind(lower, upper[rev(seq_len(nrow(upper))), , drop = FALSE])
    points <- rbind(
      data.frame(summary[c("type", "id", "numericID")], var = "sample", value = summary$sample, alpha = 1),
      data.frame(summary[c("type", "id", "numericID")], var = "mean", value = summary$mean, alpha = 1)
    )
    return(ggplot2::ggplot(points, ggplot2::aes(value, numericID, colour = var)) +
      ggplot2::geom_polygon(ggplot2::aes(ci, numericID), fill = "black", colour = NA,
                            alpha = 0.1, data = polygon) +
      ggplot2::geom_path(ggplot2::aes(mean, numericID), colour = "black", linewidth = 0.5, data = summary) +
      ggplot2::geom_path(ggplot2::aes(sample, numericID), colour = "darkred", linewidth = 1, data = summary) +
      ggplot2::geom_point(ggplot2::aes(alpha = alpha), show.legend = c(alpha = FALSE, colour = TRUE)) +
      ggplot2::theme_bw() + ggplot2::labs(x = "", y = "") +
      ggplot2::scale_y_continuous(breaks = seq_along(levels(summary$id)), labels = levels(summary$id),
                                 expand = plot$y_expand) +
      ggplot2::scale_colour_manual("", values = c("black", "darkred"), labels = c("Bootstrap mean", "Sample")) +
      ggplot2::theme(legend.position = "top") + ggplot2::facet_grid(~ type, scales = "free"))
  }

  if (identical(plot$kind, "pairwise")) {
    ids <- plot$ids
    cells <- data.frame(
      x = factor(ids[c(plot$item_a, plot$item_b)], levels = ids),
      y = factor(ids[c(plot$item_b, plot$item_a)], levels = ids),
      excludes_zero = rep(plot$significant, 2L)
    )
    cells$interval <- factor(cells$excludes_zero, levels = c(FALSE, TRUE, NA), exclude = NULL,
                             labels = c("Includes zero", "Excludes zero", "Unavailable"))
    diagonal <- data.frame(id = factor(ids, levels = ids), value = plot$estimates)
    figure <- ggplot2::ggplot(cells, ggplot2::aes(x, y)) +
      ggplot2::geom_tile(ggplot2::aes(fill = interval), colour = "white") +
      ggplot2::geom_tile(data = diagonal, ggplot2::aes(id, id), fill = plot$diagonal_fill, colour = "white") +
      ggplot2::scale_fill_manual(name = "Pointwise 95% interval",
        values = c("Excludes zero" = "black", "Includes zero" = "lightgray", "Unavailable" = "#D89039")) +
      ggplot2::coord_fixed() + ggplot2::labs(x = NULL, y = NULL, title = plot$title) +
      ggplot2::theme_bw(base_size = 9) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1), legend.position = "bottom")
    if (plot$metric != "edge") {
      figure <- figure + ggplot2::geom_text(data = diagonal, ggplot2::aes(id, id, label = signif(value, 2)))
    }
    return(figure)
  }

  if (identical(plot$kind, "stability")) {
    rows <- plot$data
    rows$Metric <- factor(psynet_metric_display_name(rows$Metric),
                          levels = psynet_metric_display_name(plot$metrics))
    return(ggplot2::ggplot(rows, ggplot2::aes(100 * (1 - Drop), Mean, colour = Metric, fill = Metric)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Lower, ymax = Upper), alpha = 0.15, colour = NA) +
      ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
      ggplot2::geom_line(linewidth = 0.75) + ggplot2::geom_point(size = 2) +
      ggplot2::scale_x_reverse(labels = function(x) paste0(x, "%")) +
      ggplot2::coord_cartesian(ylim = c(-1, 1)) + ggplot2::theme_bw() +
      ggplot2::theme(legend.position = "top", legend.title = ggplot2::element_blank()) +
      ggplot2::labs(x = "Cases Retained", y = "Mean Correlation with Full-Sample Profile"))
  }
  stop("Unknown bootstrap figure specification.")
}

psynet_bootstrap_versions <- function(source_dir = NULL) {
  packages <- c("PSYNET", "bootnet", "qgraph", "lavaan")
  versions <- vapply(packages, function(package) {
    tryCatch(as.character(utils::packageVersion(package)), error = function(e) NA_character_)
  }, character(1L))
  if (!is.null(source_dir)) {
    description <- file.path(source_dir, "..", "..", "DESCRIPTION")
    if (file.exists(description)) {
      entry <- read.dcf(description, fields = c("Package", "Version"))
      if (identical(unname(entry[1L, "Package"]), "PSYNET")) versions["PSYNET"] <- entry[1L, "Version"]
    }
  }
  c(versions["PSYNET"], R = as.character(getRversion()), versions[setdiff(packages, "PSYNET")])
}

psynet_bootstrap_metadata <- function(boot, procedure, core, metrics, settings,
                                      rng_kind, started_at = NA_character_, source_dir = NULL) {
  versions <- psynet_bootstrap_versions(source_dir)
  completed <- if (is.null(boot)) 0L else sum(vapply(boot$boots, function(result) {
    is.list(result) && !inherits(result, "try-error") && !is.null(result$graph)
  }, logical(1L)))
  table_count <- if (is.null(boot)) 0L else length(unique(boot$bootTable$name))
  workers <- if (is.null(boot) || settings$n_core <= 1L) 0L else
    if (identical(unname(versions["bootnet"]), "1.8")) as.integer(settings$n_core) - 1L else NA_integer_
  list(
    procedure = procedure,
    status = if (is.null(boot)) "Not run" else
      if (completed == settings$n_boot && table_count == completed) "Completed" else "Incomplete",
    seed = if (is.null(boot)) NA_integer_ else
      as.integer(core$random_seed) + as.integer(procedure == "case"),
    requested_n_boot = as.integer(settings$n_boot), completed_n_boot = as.integer(completed),
    table_n_boot = as.integer(table_count),
    selected_metrics = metrics$bootstrap_indices,
    statistics = if (is.null(boot)) character() else unique(as.character(boot$sampleTable$type)),
    requested_cores = as.integer(settings$n_core), parallel_workers = workers,
    rng_kind = if (is.null(boot)) NA_character_ else rng_kind, package_versions = versions,
    retry_count = NA_integer_, retry_count_status = "Unavailable from bootnet",
    started_at = started_at,
    completed_at = if (is.null(boot)) NA_character_ else format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  )
}

psynet_bootstrap_statistic_counts <- function(boot) {
  draws <- length(unique(boot$bootTable$name))
  rows <- dplyr::summarise(dplyr::group_by(boot$bootTable, Metric = type, Item = id),
    Replicates = draws, Finite = sum(is.finite(value)), Nonfinite = draws - sum(is.finite(value)),
    .groups = "drop")
  as.data.frame(rows)
}

psynet_bootstrap_case_counts <- function(boot) {
  profile_cor <- function(x, y) {
    if (any(is.infinite(x)) || any(is.infinite(y)) ||
        sum(!is.na(x)) < 2L || sum(!is.na(y)) < 2L) return(NA_real_)
    if (stats::sd(x, na.rm = TRUE) == 0 || stats::sd(y, na.rm = TRUE) == 0) return(0)
    stats::cor(x, y)
  }
  sample <- boot$sampleTable[c("type", "id", "value")]
  names(sample)[3L] <- "original"
  rows <- dplyr::left_join(boot$bootTable, sample, by = c("type", "id"))
  draws <- dplyr::summarise(dplyr::group_by(rows, type, nPerson, name),
    finite = is.finite(profile_cor(value, original)), .groups = "drop")
  counts <- dplyr::summarise(dplyr::group_by(draws, Metric = type, nPerson),
    Drop = 1 - dplyr::first(nPerson) / boot$sample$nPerson,
    Replicates = dplyr::n(), Finite = sum(finite), Nonfinite = sum(!finite), .groups = "drop")
  as.data.frame(counts)
}

psynet_bootstrap_contrast_counts <- function(boot, contrasts) {
  if (is.null(contrasts) || !nrow(contrasts)) return(NULL)
  draws <- unique(boot$bootTable$name)
  tables <- lapply(unique(contrasts$Metric), function(metric) {
    pairs <- contrasts[contrasts$Metric == metric, , drop = FALSE]
    ids <- unique(c(pairs$Item_A, pairs$Item_B))
    rows <- boot$bootTable[boot$bootTable$type == metric & boot$bootTable$id %in% ids, ]
    index <- cbind(match(rows$name, draws), match(rows$id, ids))
    values <- matrix(NA_real_, nrow = length(draws), ncol = length(ids))
    values[index] <- rows$value
    a <- match(pairs$Item_A, ids)
    b <- match(pairs$Item_B, ids)
    finite <- vapply(seq_along(a), function(i) sum(is.finite(values[, a[i]] - values[, b[i]])), integer(1L))
    data.frame(Metric = metric, Item_A = pairs$Item_A, Item_B = pairs$Item_B,
               Replicates = length(draws), Finite = finite, Nonfinite = length(draws) - finite)
  })
  do.call(rbind, tables)
}

psynet_run_boot_edges <- function(core, metrics, boot_settings, progress = NULL,
                                  pct_start = 0L, pct_end = 100L, source_dir = NULL) {
  n_boot <- as.integer(boot_settings$n_boot)
  n_core <- as.integer(boot_settings$n_core)
  if (n_boot <= 0L) {
    return(list(
      effective_n_boot = 0L,
      edge_accuracy_table = NULL,
      pairwise_differences = NULL,
      plot_edges = NULL,
      plot_edge_diff = NULL,
      plot_centrality_diffs = list(),
      run_metadata = psynet_bootstrap_metadata(NULL, "nonparametric", core, metrics,
                                               boot_settings, RNGkind(), source_dir = source_dir),
      statistic_counts = NULL, contrast_counts = NULL,
      warnings = character()
    ))
  }

  psynet_with_rng_guard({
    helper_env <- new.env(parent = environment(psynet_fit))
    loaded <- psynet_source_into(helper_env, source_dir)
    net <- core$estimated_network
    net$estimator <- loaded$kernels$estimate_ggm
    net$arguments$npn_function <- loaded$kernels$npn_transform

    if (!is.null(progress)) {
      detail <- if (n_core > 1L) sprintf("Running %d resamples with nCores = %d...", n_boot, n_core)
                else sprintf("Starting %d resamples (serial mode)...", n_boot)
      progress("Nonparametric Bootstrap (Edge Accuracy)", detail, pct_start)
    }

    eligible <- metrics$eligible_indices
    set.seed(core$random_seed)
    rng_kind <- RNGkind()
    started_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
    boot_res <- psynet_capture_warnings(
      psynet_observed_boot(
        net, "nonparametric", boot_settings, progress,
        pct_start = pct_start, pct_end = pct_end,
        statistics = c("edge", eligible),
        computeCentrality = length(eligible) > 0L
      )
    )
    boot_edges <- boot_res$value

    b <- as.data.frame(summary(boot_edges, statistics = "edge"))
    pos <- cbind(match(b$node1, core$node_names), match(b$node2, core$node_names))
    stopifnot(nrow(b) == core$possible_edges, !anyNA(pos), all(pos[, 1L] != pos[, 2L]),
              !anyDuplicated(pmin(pos[, 1L], pos[, 2L]) + core$n_nodes * pmax(pos[, 1L], pos[, 2L])),
              max(abs(b$sample - core$W[pos])) < 1e-7)

    edge_accuracy_table <- data.frame(
      Node_1 = b$node1,
      Node_2 = b$node2,
      Estimate = b$sample,
      Bootstrap_Mean = b$mean,
      SD_Boot = b$sd,
      CI95_Lower = b$q2.5,
      CI95_Upper = b$q97.5,
      Prop_Zero_Bootnet = b$prop0
    )

    if (grDevices::dev.cur() == 1L) {
      grDevices::pdf(NULL)
      device <- grDevices::dev.cur()
      on.exit(grDevices::dev.off(which = device), add = TRUE)
    }

    if (!is.null(progress)) {
      progress("Nonparametric Bootstrap (Edge Accuracy)",
               "Computing 95% confidence intervals and pairwise difference tests", pct_end)
    }

    plot_edges <- psynet_bootstrap_edge_plot(b)
    pairwise_differences <- NULL
    plot_edge_diff <- NULL
    plot_centrality_diffs <- list()

    if (n_boot >= 40L) {
      pairwise_differences <- helper_env$pairwise_difference_table(boot_edges, c(eligible, "edge"))
      if (!is.null(pairwise_differences) && nrow(pairwise_differences) > 0L) {
        for (m in intersect(c("edge", eligible), pairwise_differences$Metric)) {
          rows <- pairwise_differences[pairwise_differences$Metric == m, , drop = FALSE]
          p_obj <- psynet_bootstrap_pairwise_plot(
            rows, boot_edges$sampleTable, boot_edges$sample
          )
          if (m == "edge") plot_edge_diff <- p_obj else plot_centrality_diffs[[m]] <- p_obj
        }
      }
    }

    metadata <- psynet_bootstrap_metadata(boot_edges, "nonparametric", core, metrics,
                                          boot_settings, rng_kind, started_at, loaded$source_dir)
    list(
      effective_n_boot = metadata$completed_n_boot,
      edge_accuracy_table = edge_accuracy_table,
      pairwise_differences = pairwise_differences,
      plot_edges = plot_edges,
      plot_edge_diff = plot_edge_diff,
      plot_centrality_diffs = plot_centrality_diffs,
      run_metadata = metadata,
      statistic_counts = psynet_bootstrap_statistic_counts(boot_edges),
      contrast_counts = psynet_bootstrap_contrast_counts(boot_edges, pairwise_differences),
      warnings = boot_res$warnings
    )
  })
}

psynet_run_boot_case <- function(core, metrics, boot_settings, progress = NULL,
                                 pct_start = 0L, pct_end = 100L, source_dir = NULL) {
  n_boot <- as.integer(boot_settings$n_boot)
  n_core <- as.integer(boot_settings$n_core)
  bootstrap_indices <- metrics$bootstrap_indices
  eligible <- metrics$eligible_indices
  case_max_grid <- min(0.75, 1 - (core$n_nodes + 2L) / nrow(core$analysis_data))

  cs_values <- stats::setNames(rep(NA_real_, length(bootstrap_indices)), bootstrap_indices)
  observed_max_drop <- NA_real_
  stability_curve <- NULL
  plot_stability <- NULL
  warns <- character()
  metadata <- psynet_bootstrap_metadata(NULL, "case", core, metrics,
                                        boot_settings, RNGkind(), source_dir = source_dir)
  statistic_counts <- NULL
  case_counts <- NULL

  if (n_boot > 0L && length(eligible) > 0L && case_max_grid >= 0.15) {
    psynet_with_rng_guard({
      helper_env <- new.env(parent = environment(psynet_fit))
      loaded <- psynet_source_into(helper_env, source_dir)
      net <- core$estimated_network
      net$estimator <- loaded$kernels$estimate_ggm
      net$arguments$npn_function <- loaded$kernels$npn_transform

      if (!is.null(progress)) {
        detail <- if (n_core > 1L) sprintf("Running %d case-dropping resamples with nCores = %d...", n_boot, n_core)
                  else sprintf("Starting %d case-dropping resamples (serial mode)...", n_boot)
        progress("Case-Dropping Bootstrap (Centrality Stability)", detail, pct_start)
      }

      set.seed(core$random_seed + 1L)
      rng_kind <- RNGkind()
      started_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
      boot_res <- psynet_capture_warnings(
        psynet_observed_boot(
          net, "case", boot_settings, progress,
          pct_start = pct_start, pct_end = pct_end,
          statistics = eligible, caseMin = 0.05, caseMax = case_max_grid,
          caseN = 10
        )
      )
      warns <- boot_res$warnings
      boot_centrality <- boot_res$value

      stability_curve <- helper_env$stability_by_drop(boot_centrality)
      for (m in eligible) {
        passes <- stability_curve$Metric == m & stability_curve$P_Above > 0.95
        cs_values[m] <- max(c(0, stability_curve$Drop[passes]), na.rm = TRUE)
      }
      observed_max_drop <- max(stability_curve$Drop)

      plot_stability <- psynet_bootstrap_stability_plot(stability_curve, eligible)
      metadata <- psynet_bootstrap_metadata(boot_centrality, "case", core, metrics,
                                            boot_settings, rng_kind, started_at, loaded$source_dir)
      statistic_counts <- psynet_bootstrap_statistic_counts(boot_centrality)
      case_counts <- psynet_bootstrap_case_counts(boot_centrality)
    })
  }

  cs_table <- if (length(bootstrap_indices)) {
    data.frame(
      Metric = bootstrap_indices,
      CS_cor070 = unname(cs_values),
      Max_Grid_Drop = observed_max_drop,
      At_Grid_Limit = abs(cs_values - observed_max_drop) < 1e-8
    )
  } else {
    data.frame(Note = "No centrality metric selected")
  }

  list(
    effective_n_boot = metadata$completed_n_boot,
    cs_table = cs_table,
    stability_curve = stability_curve,
    plot_stability = plot_stability,
    run_metadata = metadata,
    statistic_counts = statistic_counts,
    case_counts = case_counts,
    warnings = warns
  )
}


# ==============================================================================
# 6. STANDALONE COMPATIBILITY WRAPPER
# ==============================================================================

psynet_fit <- function(data, settings = list(), progress = NULL, source_dir = NULL) {
  if (is.null(source_dir)) source_dir <- system.file("standalone", package = "PSYNET", mustWork = TRUE)
  if (!is.list(settings) || (length(settings) && is.null(names(settings))) ||
      anyDuplicated(names(settings)) || !all(names(settings) %in% psynet_setting_names)) {
    stop("Unknown, duplicate or unnamed PSYNET setting.")
  }

  defaults <- psynet_defaults(source_dir)
  defaults[names(settings)] <- settings
  state <- list2env(defaults, parent = environment(psynet_fit))
  psynet_source_into(state, source_dir)

  state$save_output <- FALSE
  nodes <- psynet_node_data(data, state$node_names, state$measurement_level)
  state$input_data <- nodes$data
  state$level_map <- nodes$level_map
  state$warnings <- character()

  psynet_with_rng_guard({
    stages <- list(
      "Checking data and assumptions" = psynet_prepare,
      "Estimating the network" = state$fit_network_model,
      "Summarizing topology and sensitivity" = state$summarize_network_topology,
      "Computing node metrics" = state$compute_node_metrics,
      "Bootstrapping accuracy and stability" = state$assess_bootstrap_accuracy_and_stability,
      "Preparing figures and contrasts" = psynet_prepare_figures,
      "Collecting tables and results" = psynet_collect
    )
    for (label in names(stages)) {
      if (!is.null(progress)) progress(label)
      res <- psynet_capture_warnings(stages[[label]](state))
      state$warnings <- union(state$warnings, res$warnings)
    }
  })

  state
}
