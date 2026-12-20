# ==============================================================================
# PSYNET: STAGED ANALYSIS AND PERSISTENT RESULTS
# ==============================================================================

psynet_setting_names <- c(
  "node_names", "measurement_level", "missing_method", "use_npn",
  "estimation_method", "ebic_gamma", "n_lambda", "lambda_min_ratio",
  "theoretical_threshold", "compute_degree_mean_weight", "compute_strength",
  "compute_expected_influence", "compute_closeness", "compute_betweenness",
  "compute_predictability", "show_predictability_rings", "n_boot", "n_core",
  "random_seed"
)

psynet_defaults <- function() psynet_kernel_defaults()

psynet_resolve_settings <- function(settings = list()) {
  if (!is.list(settings) || (length(settings) && is.null(names(settings))) ||
      anyDuplicated(names(settings)) || !all(names(settings) %in% psynet_setting_names)) {
    stop("Unknown, duplicate or unnamed PSYNET setting.")
  }
  defaults <- psynet_defaults()
  defaults[names(settings)] <- settings
  defaults
}

# Result state contains values and a small set of statistical data classes.
psynet_is_data_state <- function(value) {
  if (isS4(value) || !typeof(value) %in% c("NULL", "logical", "integer", "double",
                                        "complex", "character", "raw", "list")) return(FALSE)
  classes <- attr(value, "class", exact = TRUE)
  if (!is.null(classes)) {
    allowed <- list("data.frame", "factor", c("ordered", "factor"),
                    c("tbl_df", "tbl", "data.frame"), "psynet_bootstrap_plot",
                    c("lavaan.matrix.symmetric", "matrix"), c("matrix", "array"))
    if (!any(vapply(allowed, identical, logical(1), classes))) return(FALSE)
    if ("data.frame" %in% classes && !is.list(value)) return(FALSE)
    if ("factor" %in% classes && !identical(typeof(value), "integer")) return(FALSE)
    if ("matrix" %in% classes && (!is.matrix(value) || !is.numeric(value))) return(FALSE)
    if (identical(classes, "psynet_bootstrap_plot") && !is.list(value)) return(FALSE)
  }
  attrs <- attributes(value)
  if (!is.null(attrs) && !all(vapply(attrs, psynet_is_data_state, logical(1)))) return(FALSE)
  if (is.list(value)) return(all(vapply(unclass(value), psynet_is_data_state, logical(1))))
  TRUE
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

# ==============================================================================
# DATA PREPARATION, FIT AND TOPOLOGY
# ==============================================================================

psynet_run_core <- function(data, settings, progress = NULL) {
  psynet_with_rng_guard({
    settings <- psynet_resolve_settings(settings)
    settings$n_boot <- 0L
    settings$n_core <- 1L
    nodes <- psynet_node_data(data, settings$node_names, settings$measurement_level)
    captured <- psynet_capture_warnings(psynet_kernel_core(nodes$data, settings, progress))
    state <- captured$value

    fields <- c("node_diagnostics", "mardia_raw", "mardia_npn", "R", "W", "K",
                "network_summary", "edge_table", "variability_table", "n_nodes",
                "possible_edges", "n_active_edges", "n_comp", "n_analyzed", "n_original",
                "has_missing")
    core <- c(settings[c("node_names", "measurement_level", "missing_method", "use_npn",
                        "estimation_method", "ebic_gamma", "n_lambda", "lambda_min_ratio",
                        "theoretical_threshold", "random_seed")], state[fields])
    for (name in c("n_nodes", "possible_edges", "n_active_edges", "n_comp", "n_analyzed", "n_original"))
      core[[name]] <- as.integer(round(core[[name]]))
    core$level_map <- nodes$level_map
    core$warnings <- unique(c(captured$warnings, state$warnings))
    core
  })
}

# Data for a distribution figure use the same decoder, case selection and NPN.
# This path performs no model fit, diagnostics or resampling.
psynet_distribution_data <- function(data, core) {
  settings <- psynet_resolve_settings(core[intersect(names(core), psynet_setting_names)])
  settings$n_boot <- 0L
  settings$n_core <- 1L
  nodes <- psynet_node_data(data, core$node_names, core$measurement_level)
  prepared <- psynet_kernel_data(nodes$data, settings, transform = isTRUE(core$use_npn))
  if (isTRUE(core$use_npn)) prepared$transformed_data else prepared$analysis_data
}

# Reconstruct the fitted object only when a new bootstrap procedure needs it.
# The object remains local to the current run and is never placed in result state.
psynet_prepare_bootstrap <- function(data, core) {
  psynet_with_rng_guard({
    settings <- psynet_resolve_settings(core[intersect(names(core), psynet_setting_names)])
    settings$n_boot <- 0L
    settings$n_core <- 1L
    nodes <- psynet_node_data(data, core$node_names, core$measurement_level)
    prepared <- psynet_kernel_prepare(nodes$data, settings, diagnostics = FALSE)
    fitted <- psynet_capture_warnings(psynet_kernel_fit(prepared, settings, diagnostics = FALSE))$value
    same_matrix <- function(x, y) {
      identical(dim(x), dim(y)) && identical(dimnames(x), dimnames(y)) &&
        all(is.finite(x)) && all(is.finite(y)) && max(abs(x - y)) <= 1e-10
    }
    if (!identical(as.integer(prepared$n_analyzed), as.integer(core$n_analyzed)) ||
        !same_matrix(fitted$R, core$R) || !same_matrix(fitted$K, core$K) ||
        !same_matrix(fitted$W, core$W) || !identical(fitted$W != 0, core$W != 0)) {
      stop("The current data and model do not match the saved network. Recalculate the network before bootstrapping.")
    }
    fitted$estimated_network
  })
}


# ==============================================================================
# NODE CENTRALITY AND APPARENT PREDICTABILITY
# ==============================================================================

psynet_run_metrics <- function(core, metric_settings) {
  want_degree <- isTRUE(metric_settings$compute_degree)
  want_mean_weight <- isTRUE(metric_settings$compute_node_mean_weight)
  want_predictability <- isTRUE(metric_settings$compute_predictability) &&
    identical(core$measurement_level, "continuous")
  settings <- psynet_resolve_settings(list(
    compute_degree_mean_weight = want_degree || want_mean_weight,
    compute_strength = isTRUE(metric_settings$compute_strength),
    compute_expected_influence = isTRUE(metric_settings$compute_expected_influence),
    compute_closeness = isTRUE(metric_settings$compute_closeness),
    compute_betweenness = isTRUE(metric_settings$compute_betweenness),
    compute_predictability = want_predictability
  ))
  captured <- psynet_capture_warnings(psynet_kernel_metrics(core, settings))
  state <- captured$value
  centrality_table <- state$centrality_table
  if (!want_degree && "Degree" %in% names(centrality_table)) centrality_table$Degree <- NULL
  if (!want_mean_weight && "Node_Mean_Weight" %in% names(centrality_table)) centrality_table$Node_Mean_Weight <- NULL
  if ("Degree" %in% names(centrality_table)) centrality_table$Degree <- as.integer(round(centrality_table$Degree))
  if (!want_predictability && "R2_Apparent_Exact" %in% names(centrality_table)) centrality_table$R2_Apparent_Exact <- NULL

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
    warnings = unique(c(captured$warnings, state$warnings))
  )
}


# ==============================================================================
# BOOTSTRAP PROCEDURES AND COMPACT FIGURE DATA
# ==============================================================================

psynet_observed_boot <- function(net, type, settings, progress = NULL,
                                 pct_start = 0L, pct_end = 100L, ...) {
  # The public bootstrap call is unchanged; progress is reported between stages.
  bootnet::bootnet(net, type = type, nBoots = settings$n_boot,
                  nCores = settings$n_core, ..., verbose = TRUE)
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
  fail <- function() stop("The saved bootstrap figure contains unsupported data. Recalculate the bootstrap.", call. = FALSE)
  if (!is.list(plot) || !identical(attr(plot, "class", exact = TRUE), "psynet_bootstrap_plot") ||
      !psynet_is_data_state(plot)) fail()
  plot <- unclass(plot)
  if (!is.character(plot$kind) || length(plot$kind) != 1L || is.na(plot$kind)) fail()
  metrics <- c("strength", "expectedInfluence", "closeness", "betweenness")
  numeric_columns <- function(data, columns) {
    is.data.frame(data) && all(columns %in% names(data)) &&
      all(vapply(data[columns], is.numeric, logical(1)))
  }

  if (identical(plot$kind, "edges")) {
    if (!numeric_columns(plot$data, c("sample", "mean", "lbound", "ubound")) ||
        !all(c("type", "id") %in% names(plot$data)) ||
        !is.factor(plot$data$type) || !is.factor(plot$data$id) ||
        !is.numeric(plot$y_expand) || length(plot$y_expand) != 2L ||
        any(!is.finite(plot$y_expand))) fail()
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
    n <- length(plot$ids)
    valid_index <- function(x) is.numeric(x) && all(is.finite(x)) &&
      all(x == floor(x)) && all(x >= 1L & x <= n)
    if (!is.character(plot$metric) || length(plot$metric) != 1L ||
        !plot$metric %in% c("edge", metrics) || !is.character(plot$ids) ||
        anyNA(plot$ids) || anyDuplicated(plot$ids) ||
        !is.numeric(plot$estimates) || length(plot$estimates) != n ||
        !valid_index(plot$item_a) || !valid_index(plot$item_b) ||
        length(plot$item_a) != length(plot$item_b) ||
        !is.logical(plot$significant) || length(plot$significant) != length(plot$item_a) ||
        !is.character(plot$diagonal_fill) || !length(plot$diagonal_fill) %in% c(1L, n) ||
        !is.character(plot$title) || length(plot$title) != 1L || anyNA(plot$title)) fail()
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
    if (!numeric_columns(plot$data, c("Drop", "Mean", "Lower", "Upper")) ||
        !"Metric" %in% names(plot$data) ||
        !(is.character(plot$data$Metric) || is.factor(plot$data$Metric)) ||
        !is.character(plot$metrics) || !all(plot$metrics %in% metrics)) fail()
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
  fail()
}

psynet_bootstrap_versions <- function() {
  packages <- c("PSYNET", "bootnet", "qgraph", "lavaan")
  versions <- vapply(packages, function(package) {
    tryCatch(as.character(utils::packageVersion(package)), error = function(e) NA_character_)
  }, character(1L))
  c(versions["PSYNET"], R = as.character(getRversion()), versions[setdiff(packages, "PSYNET")])
}

psynet_bootstrap_metadata <- function(boot, procedure, core, metrics, settings,
                                      rng_kind, started_at = NA_character_) {
  versions <- psynet_bootstrap_versions()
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
                                  pct_start = 0L, pct_end = 100L, fit = NULL) {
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
                                               boot_settings, RNGkind()),
      statistic_counts = NULL, contrast_counts = NULL,
      warnings = character()
    ))
  }

  psynet_with_rng_guard({
    if (is.null(fit)) stop("A current, transient network fit is required for bootstrap resampling.")
    net <- fit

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
      pairwise_differences <- pairwise_difference_table(boot_edges, c(eligible, "edge"))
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
                                          boot_settings, rng_kind, started_at)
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
                                 pct_start = 0L, pct_end = 100L, fit = NULL) {
  n_boot <- as.integer(boot_settings$n_boot)
  n_core <- as.integer(boot_settings$n_core)
  bootstrap_indices <- metrics$bootstrap_indices
  eligible <- metrics$eligible_indices
  case_max_grid <- min(0.75, 1 - (core$n_nodes + 2L) / core$n_analyzed)

  cs_values <- stats::setNames(rep(NA_real_, length(bootstrap_indices)), bootstrap_indices)
  observed_max_drop <- NA_real_
  stability_curve <- NULL
  plot_stability <- NULL
  warns <- character()
  metadata <- psynet_bootstrap_metadata(NULL, "case", core, metrics,
                                        boot_settings, RNGkind())
  statistic_counts <- NULL
  case_counts <- NULL

  if (n_boot > 0L && length(eligible) > 0L && case_max_grid >= 0.15) {
    psynet_with_rng_guard({
      if (is.null(fit)) stop("A current, transient network fit is required for bootstrap resampling.")
      net <- fit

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

      stability_curve <- stability_by_drop(boot_centrality)
      for (m in eligible) {
        passes <- stability_curve$Metric == m & stability_curve$P_Above > 0.95
        cs_values[m] <- max(c(0, stability_curve$Drop[passes]), na.rm = TRUE)
      }
      observed_max_drop <- max(stability_curve$Drop)

      plot_stability <- psynet_bootstrap_stability_plot(stability_curve, eligible)
      metadata <- psynet_bootstrap_metadata(boot_centrality, "case", core, metrics,
                                            boot_settings, rng_kind, started_at)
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
# COMPLETE LOCAL ANALYSIS
# ==============================================================================

psynet_fit <- function(data, settings = list(), progress = NULL) {
  settings <- psynet_resolve_settings(settings)
  nodes <- psynet_node_data(data, settings$node_names, settings$measurement_level)
  if (grDevices::dev.cur() == 1L) {
    grDevices::pdf(NULL)
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(which = device), add = TRUE)
  }
  psynet_with_rng_guard({
    captured <- psynet_capture_warnings(psynet_kernel_analysis(nodes$data, settings, progress,
                                                              prepare_figures = FALSE))
    state <- captured$value
    state$bootstrap_plots <- list()
    if (!is.null(state$boot_edges)) {
      edge_summary <- as.data.frame(summary(state$boot_edges, statistics = "edge"))
      state$bootstrap_plots$edges <- psynet_bootstrap_edge_plot(edge_summary)
      differences <- state$pairwise_differences
      if (!is.null(differences) && nrow(differences)) {
        for (metric in intersect(c("edge", state$eligible_indices), differences$Metric)) {
          rows <- differences[differences$Metric == metric, , drop = FALSE]
          name <- if (metric == "edge") "edge_differences" else metric
          state$bootstrap_plots[[name]] <- psynet_bootstrap_pairwise_plot(
            rows, state$boot_edges$sampleTable, state$boot_edges$sample)
        }
      }
      if (!is.null(state$stability_curve)) state$bootstrap_plots$stability <-
        psynet_bootstrap_stability_plot(state$stability_curve, state$eligible_indices)
    }
    state$level_map <- nodes$level_map
    state$warnings <- unique(c(captured$warnings, state$warnings))
    state
  })
}
