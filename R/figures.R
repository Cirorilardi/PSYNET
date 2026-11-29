# ==============================================================================
# PSYNET: FIGURE RENDERERS (NETWORK, DISTRIBUTIONS, CENTRALITY & BOOTSTRAP)
# ==============================================================================

# ==============================================================================
# 1. COLOR VALIDATION & PER-NODE COLOR RESOLUTION
# ==============================================================================

psynet_color <- function(value) {
  if (is.null(value) || length(value) != 1L || is.na(value)) return(NULL)
  value <- trimws(as.character(value))
  if (!nzchar(value) || identical(value, "theme")) return(NULL)

  valid <- tryCatch({ grDevices::col2rgb(value); TRUE }, error = function(e) FALSE)
  if (!valid) {
    warning("Invalid colour '", value, "'. The default colour is used.", call. = FALSE)
    return(NULL)
  }
  value
}

psynet_sanitize_network_style <- function(style, previous_style = list()) {
  if (!is.list(previous_style)) previous_style <- list()
  warnings <- character()
  valid_color <- function(value) {
    if (is.null(value) || length(value) != 1L || is.na(value)) return(TRUE)
    value <- trimws(as.character(value))
    !nzchar(value) || identical(value, "theme") ||
      tryCatch({ grDevices::col2rgb(value); TRUE }, error = function(e) FALSE)
  }
  clean_color <- function(value, previous, label) {
    if (valid_color(value)) return(value)
    replacement <- if (valid_color(previous) && !is.null(previous) &&
                       length(previous) == 1L && !is.na(previous)) {
      trimws(as.character(previous))
    } else {
      "theme"
    }
    action <- if (nzchar(replacement) && !identical(replacement, "theme")) {
      paste0("The previous colour (", replacement, ") is retained.")
    } else {
      "The default colour is used."
    }
    warnings <<- c(warnings, paste0(
      "Invalid colour '", as.character(value), "' for ", label, ". ", action,
      " Enter a valid HEX colour or R colour name."
    ))
    replacement
  }

  fields <- c(
    nodeColor = "the default node colour",
    posEdgeColor = "positive edges",
    negEdgeColor = "negative edges",
    nodeBorderColor = "node borders",
    labelColor = "node labels",
    pieColor = "predictability rings",
    bgColor = "the background"
  )
  for (field in intersect(names(fields), names(style))) {
    style[[field]] <- clean_color(style[[field]], previous_style[[field]], fields[[field]])
  }

  previous_nodes <- list()
  for (entry in previous_style$nodeColors) {
    if (!is.list(entry) || is.null(entry$var) || is.null(entry$color)) next
    node <- as.character(entry$var)[1L]
    if (!is.na(node) && nzchar(node)) previous_nodes[[node]] <- entry$color
  }
  if (is.list(style$nodeColors)) {
    for (i in seq_along(style$nodeColors)) {
      entry <- style$nodeColors[[i]]
      if (!is.list(entry) || is.null(entry$var) || is.null(entry$color)) next
      node <- as.character(entry$var)[1L]
      if (is.na(node) || !nzchar(node)) next
      style$nodeColors[[i]]$color <- clean_color(
        entry$color, previous_nodes[[node]], paste0("node '", node, "'")
      )
    }
  }
  list(style = style, warnings = unique(warnings))
}

psynet_resolve_node_colors <- function(node_names, node_colors, default_color, theme_fill = "white") {
  fallback <- psynet_color(default_color)
  override_map <- character()

  if (is.list(node_colors) && length(node_colors) > 0L) {
    for (entry in node_colors) {
      if (is.list(entry) && !is.null(entry$var) && !is.null(entry$color)) {
        v <- as.character(entry$var)[1L]
        c_val <- psynet_color(entry$color)
        if (!is.na(v) && nzchar(v) && !is.null(c_val)) {
          override_map[v] <- c_val
        }
      }
    }
  }

  has_overrides <- length(override_map) > 0L && any(node_names %in% names(override_map))
  if (!has_overrides) return(fallback)

  base_fill <- if (!is.null(fallback)) fallback else theme_fill
  resolved <- rep(base_fill, length(node_names))
  matched <- node_names %in% names(override_map)
  resolved[matched] <- unname(override_map[node_names[matched]])
  resolved
}


# ==============================================================================
# 2. NETWORK PLOT RENDERER (LAYOUT-INVARIANT LABELS & PER-VARIABLE COLORS)
# ==============================================================================

psynet_draw_network <- function(payload, style = list()) {
  plot_env <- list2env(payload$values, parent = baseenv())
  if (!is.null(style$showPredictabilityRings)) {
    plot_env$show_predictability_rings <- isTRUE(style$showPredictabilityRings)
  }

  for (expression in payload$defaults) eval(expression, envir = plot_env)
  args <- lapply(as.list(payload$draw)[-1L], eval, envir = plot_env)
  names(args)[1L] <- "input"

  # Title is strictly opt-in: omit unless non-empty user text is supplied.
  user_title <- if (!is.null(style$customNetworkTitle)) trimws(as.character(style$customNetworkTitle)[1L]) else ""
  args$title <- if (!is.na(user_title) && nzchar(user_title)) user_title else ""

  # Layout geometry (identical across Variable Names and Numbered Nodes modes).
  if (!is.null(style$netLayout) && !identical(style$netLayout, "auto")) {
    args$layout <- style$netLayout
    if (identical(style$netLayout, "mds")) {
      # Classical MDS positions nodes using 1 - |w| as a display dissimilarity.
      args$layout <- if (plot_env$n_active_edges) {
        dissimilarities <- stats::as.dist(1 - abs(plot_env$W))
        points <- stats::cmdscale(dissimilarities, k = 2L, add = TRUE)$points
        if (ncol(points) == 2L && all(is.finite(points))) points else "circle"
      } else "circle"
    }
  }

  if (!is.null(style$netTheme)) args$theme <- style$netTheme
  if (!is.null(style$nodeSize)) args$vsize <- style$nodeSize
  if (!is.null(style$edgeSize)) args$esize <- style$edgeSize
  if (!is.null(style$showEdgeLabels)) args$edge.labels <- isTRUE(style$showEdgeLabels)
  if (!is.null(style$edgeLabelCex)) args$edge.label.cex <- style$edgeLabelCex
  if (!is.null(style$nodeShape) && !identical(style$nodeShape, "circle")) {
    args$shape <- style$nodeShape
    # qgraph supports predictability rings only on circles and squares.
    if (!identical(style$nodeShape, "square")) args$pie <- NULL
  }
  if (!is.null(style$labelCex) && style$labelCex != 1) args$label.cex <- style$labelCex
  if (identical(style$fadeEdges, FALSE)) args$fade <- FALSE
  if (isTRUE(style$negDashed)) args$negDashed <- TRUE
  if (isTRUE(style$curvedEdges)) args$curveAll <- TRUE
  if (isTRUE(style$edgeMinimum > 0)) args$minimum <- style$edgeMinimum
  if (isTRUE(style$edgeCut > 0)) args$cut <- style$edgeCut
  if (isTRUE(style$edgeMaximum > 0)) args$maximum <- style$edgeMaximum

  # Label mode: Variable Names vs Numbered Nodes with Legend.
  # Because layout coordinates depend solely on W, layout mode, and random_seed,
  # switching between label modes preserves identical node positions and edges.
  if (identical(style$nodeLabelMode, "numbered")) {
    n_nodes <- length(plot_env$node_names)
    max_chars <- max(12L, max(nchar(plot_env$node_names)))
    args$labels <- as.character(seq_len(n_nodes))
    args$nodeNames <- plot_env$node_names
    args$legend <- TRUE
    args$legend.cex <- max(0.32, min(0.48, 7 / max_chars))
    args$GLratio <- 2.1
  } else {
    args$labels <- plot_env$node_names
    args$legend <- FALSE
  }

  # Node fill colors (per-variable overrides with optional global default).
  # Ungrouped qgraph nodes inherit the background unless a fill is specified.
  theme_fill <- psynet_color(style$bgColor)
  if (is.null(theme_fill)) theme_fill <- if (identical(args$theme, "Fried")) "gray" else "white"
  resolved_nodes <- psynet_resolve_node_colors(
    plot_env$node_names, style$nodeColors, style$nodeColor, theme_fill
  )
  if (!is.null(resolved_nodes)) args$color <- resolved_nodes

  # Global edge, border, label, ring, and background colors.
  color_map <- c(
    posEdgeColor = "posCol",
    negEdgeColor = "negCol",
    nodeBorderColor = "border.color",
    labelColor = "label.color",
    pieColor = "pieColor",
    bgColor = "bg"
  )
  for (key in names(color_map)) {
    if (key == "pieColor" && is.null(args$pie)) next
    col_val <- psynet_color(style[[key]])
    if (!is.null(col_val)) args[[color_map[[key]]]] <- col_val
  }

  withr::with_seed(plot_env$random_seed, do.call(qgraph::qgraph, args))
  invisible(TRUE)
}


# ==============================================================================
# 3. ADAPTIVE VARIABLE DISTRIBUTIONS RENDERER
# ==============================================================================

psynet_draw_distributions <- function(df, measurement_level, use_npn = FALSE) {
  op <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(op), add = TRUE)

  is_ordinal <- identical(measurement_level, "ordinal")
  is_npn <- !is_ordinal && isTRUE(use_npn)

  x_lab <- if (is_ordinal) {
    "Category"
  } else if (is_npn) {
    "Normal Score"
  } else {
    "Score"
  }

  nc <- ceiling(sqrt(ncol(df)))
  nr <- ceiling(ncol(df) / nc)
  graphics::par(mfrow = c(nr, nc), mar = c(3.0, 4.0, 3.2, 0.7), oma = c(0, 0, 0, 0),
                mgp = c(3.1, 0.5, 0), cex = 0.85, cex.axis = 0.85, cex.lab = 0.9, cex.main = 1)

  for (nm in names(df)) {
    x <- as.numeric(df[[nm]][!is.na(df[[nm]])])
    if (is_ordinal) {
      counts <- table(x)
      graphics::barplot(
        counts,
        main = nm,
        xlab = "",
        ylab = "Frequency",
        col = "grey40",
        las = 1
      )
    } else {
      graphics::hist(
        x,
        freq = FALSE,
        col = "grey40",
        border = "white",
        main = nm,
        xlab = "",
        ylab = "Density",
        las = 1
      )
      if (length(unique(x)) > 2L) {
        graphics::lines(stats::density(x), col = "firebrick", lwd = 1.8)
      }
    }
    graphics::title(xlab = x_lab, line = 1.8)
  }

  invisible(TRUE)
}


# ==============================================================================
# 4. COMPACT SIDE-BY-SIDE CENTRALITY PROFILES (RAW AND Z-STANDARDIZED)
# ==============================================================================

psynet_centrality_dimensions <- function(node_names, metric_keys) {
  list(width = 600L, height = 400L)
}

psynet_draw_centrality <- function(core, metrics, score_scale) {
  active_keys <- names(metrics$centrality_indices)
  if (!length(active_keys)) return(FALSE)

  plot_data <- do.call(rbind, lapply(active_keys, function(m) {
    data.frame(
      Node = factor(core$node_names, levels = core$node_names),
      Metric = if (m == "expectedInfluence") "Expected influence" else unname(metrics$index_labels[m]),
      Value = metrics$centrality_table[[paste0(metrics$index_labels[m], "_", score_scale)]]
    )
  }))

  if (!any(is.finite(plot_data$Value))) return(FALSE)

  print(
    ggplot2::ggplot(plot_data, ggplot2::aes(Value, Node)) +
      ggplot2::geom_path(ggplot2::aes(group = 1), colour = "grey45", linewidth = 0.8, na.rm = TRUE) +
      ggplot2::geom_point(size = 2.5, na.rm = TRUE) +
      ggplot2::facet_wrap(~ Metric, scales = if (score_scale == "Z") "fixed" else "free_x") +
      ggplot2::labs(x = if (score_scale == "Z") "Standardized z-score" else "Raw Centrality Value", y = NULL) +
      ggplot2::theme_bw()
  )
  invisible(TRUE)
}


# ==============================================================================
# 5. STANDALONE FIGURE DISPATCHER
# ==============================================================================

psynet_draw_bootstrap <- function(plot, stability = FALSE) {
  # Each bootstrap image contains one statistic, identified by its jamovi heading.
  plot <- psynet_restore_bootstrap_plot(plot)
  plot <- plot + ggplot2::labs(title = NULL, subtitle = NULL) +
    ggplot2::theme(strip.text = ggplot2::element_blank(),
                   strip.background = ggplot2::element_blank())
  if (stability) plot <- plot + ggplot2::labs(caption = NULL)
  print(plot)
  invisible(TRUE)
}

psynet_figure_ids <- function(state) {
  metrics <- unname(state$index_labels[names(state$centrality_indices)])
  has_values <- function(scale) {
    if (!length(metrics)) return(FALSE)
    columns <- paste0(metrics, "_", scale)
    any(is.finite(as.matrix(state$centrality_table[, columns, drop = FALSE])))
  }

  c("distributions", "network",
    if (has_values("Raw")) "centralityRaw",
    if (has_values("Z")) "centralityZ",
    names(state$bootstrap_plots))
}

psynet_draw_figure <- function(state, id, style = list()) {
  if (id %in% names(state$bootstrap_plots)) {
    return(psynet_draw_bootstrap(state$bootstrap_plots[[id]], stability = identical(id, "stability")))
  }

  if (identical(id, "distributions")) {
    df <- if (identical(state$measurement_level, "continuous") && isTRUE(state$use_npn) &&
              !is.null(state$transformed_data)) {
      state$transformed_data
    } else {
      state$analysis_data
    }
    return(psynet_draw_distributions(df, state$measurement_level, isTRUE(state$use_npn)))
  }

  if (id %in% c("centralityRaw", "centralityZ")) {
    core <- list(node_names = state$node_names)
    metrics <- list(
      centrality_indices = state$centrality_indices,
      index_labels = state$index_labels,
      centrality_table = state$centrality_table
    )
    return(psynet_draw_centrality(core, metrics, if (id == "centralityRaw") "Raw" else "Z"))
  }

  if (identical(id, "network")) {
    spec <- psynet_network_draw_spec(state)
    fields <- c("W", "n_active_edges", "node_names", "random_seed", "measurement_level",
                "estimation_method", "ebic_gamma", "compute_predictability",
                "show_predictability_rings", "r2_apparent_exact")
    payload <- list(
      values = mget(fields, envir = state, inherits = FALSE),
      defaults = spec$defaults,
      draw = spec$draw
    )
    return(psynet_draw_network(payload, style))
  }

  stop("Unknown PSYNET figure identifier: ", id)
}
