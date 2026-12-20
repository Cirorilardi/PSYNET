# ==============================================================================
# PSYNET: CENTRALITY PROFILE PARITY WITH THE FROZEN STANDALONE SCRIPT
# ==============================================================================

.verification_script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.verification_tools <- if (length(.verification_script)) dirname(normalizePath(
  sub("^--file=", "", .verification_script[[1L]]), mustWork = TRUE)) else file.path(getwd(), "tools")
source(file.path(.verification_tools, "verify-reference.R"), local = TRUE)


# Install PSYNET, then run: Rscript tools/verify-centrality-profiles.R
# --source=/path/to/PSYNET tests an unpacked source tree with dependencies installed.
# --output=/path/to/results retains paired 600 x 400 PNGs and check results.
# Devices use 72 dpi, matching jamovi's 600/72 by 400/72 inch image geometry.
# --baseline=/path/to/PSYNET additionally checks unchanged numerical results.
# The expected plots are evaluated from the standalone AST, never reconstructed.

verify_centrality_profiles <- function(source = NULL, output = NULL, states = NULL,
                                      include_fixtures = TRUE, baseline = NULL) {
  if (is.null(source)) {
    module <- asNamespace("PSYNET")
    standalone <- psynet_verify_reference()
    script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    source_root <- if (length(script)) dirname(dirname(normalizePath(
      sub("^--file=", "", script[[1L]]), mustWork = TRUE))) else getwd()
  } else {
    source_root <- normalizePath(source, mustWork = TRUE)
    module <- new.env(parent = globalenv())
    sys.source(file.path(source_root, "R", "kernel.R"), envir = module)
    sys.source(file.path(source_root, "R", "engine.R"), envir = module)
    sys.source(file.path(source_root, "R", "figures.R"), envir = module)
    standalone <- psynet_verify_reference(source_root)
  }

  reference <- new.env(parent = globalenv())
  sys.source(file.path(standalone, "PSYNET_functions.R"), envir = reference)
  statements <- as.list(body(reference$plot_network_results))[-1L]
  loops <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1L]], as.name("for")) &&
      identical(expr[[2L]], as.name("score_scale"))
  }, statements)
  stopifnot(length(loops) == 1L)
  reference_loop <- loops[[1L]]

  temporary <- is.null(output)
  if (temporary) output <- tempfile("psynet-centrality-profiles-")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  output <- normalizePath(output, mustWork = TRUE)
  if (temporary) on.exit(unlink(output, recursive = TRUE), add = TRUE)

  same <- function(expected, observed, label) {
    difference <- all.equal(expected, observed, tolerance = 0, check.attributes = TRUE)
    if (!isTRUE(difference)) stop(label, ": ", paste(difference, collapse = "; "), call. = FALSE)
  }
  seed <- function() {
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  }
  data_payload <- function(x) {
    # Fitted estimator closures may force cached promises when inspected. Keep
    # every numerical value, label and metadata field, excluding their internals.
    if (is.environment(x) || is.function(x) || typeof(x) %in% c("externalptr", "weakref"))
      return(list(omitted_runtime_object = typeof(x)))
    if (is.list(x)) {
      result <- lapply(x, data_payload)
      attributes(result) <- lapply(attributes(x), data_payload)
      return(result)
    }
    x
  }
  input_snapshot <- function(core, metrics) {
    serialize(data_payload(list(core = core, metrics = metrics)), NULL, version = 2L)
  }
  capture_reference <- function(core, metrics) {
    context <- list2env(list(node_names = core$node_names,
      centrality_indices = metrics$centrality_indices, index_labels = metrics$index_labels,
      centrality_table = metrics$centrality_table), parent = globalenv())
    plots <- list()
    context$print <- function(x, ...) {
      stopifnot(inherits(x, "ggplot"))
      plots[[context$score_scale]] <<- x
      invisible(x)
    }
    eval(reference_loop, context)
    plots
  }
  capture_module <- function(core, metrics, score_scale) {
    # Only intercept print(); the unmodified renderer body reads the actual inputs.
    draw <- module$psynet_draw_centrality
    context <- new.env(parent = environment(draw))
    plots <- list()
    context$print <- function(x, ...) {
      stopifnot(inherits(x, "ggplot"))
      plots[[length(plots) + 1L]] <<- x
      invisible(x)
    }
    environment(draw) <- context
    result <- draw(core, metrics, score_scale)
    list(result = result, plots = plots)
  }
  scale_details <- function(scales) lapply(scales, function(scale) list(
    limits = scale$get_limits(), breaks = scale$get_breaks(), labels = scale$get_labels(),
    range = scale$range$range, expand = scale$expand
  ))
  build_details <- function(plot) {
    built <- suppressWarnings(ggplot2::ggplot_build(plot))
    list(layers = built$data, panels = built$layout$layout,
      x = scale_details(built$layout$panel_scales_x),
      y = scale_details(built$layout$panel_scales_y),
      ranges = lapply(built$layout$panel_params, function(panel) panel[c("x.range", "y.range")]))
  }
  png_bytes <- function(draw, name) {
    path <- file.path(output, name)
    grDevices::png(path, width = 600L, height = 400L, res = 72, bg = "white")
    tryCatch(suppressWarnings(draw()), finally = grDevices::dev.off())
    stopifnot(file.exists(path), file.size(path) > 1000)
    readBin(path, what = "raw", n = file.size(path))
  }

  checks <- list()
  metric_keys <- c("strength", "expectedInfluence", "closeness", "betweenness")
  run_case <- function(name, core, metrics, masks = NULL) {
    keys <- names(metrics$centrality_indices)
    stopifnot(all(keys %in% metric_keys), !anyDuplicated(keys))
    if (is.null(masks)) masks <- seq.int(0L, 2L ^ length(keys) - 1L)
    for (mask in masks) {
      active <- keys[as.logical(intToBits(as.integer(mask))[seq_along(keys)])]
      selected <- metrics
      selected$centrality_indices <- metrics$centrality_indices[active]
      before <- input_snapshot(core, selected)
      before_seed <- seed()
      expected <- capture_reference(core, selected)
      same(list(width = 600L, height = 400L),
        module$psynet_centrality_dimensions(core$node_names, active), paste(name, "dimensions"))
      for (score_scale in c("Raw", "Z")) {
        id <- sprintf("%s-selection-%02d-%s", name, mask, tolower(score_scale))
        observed <- capture_module(core, selected, score_scale)
        visible <- !is.null(expected[[score_scale]])
        stopifnot(identical(observed$result, visible), length(observed$plots) == as.integer(visible))
        bytes <- panels <- facet_rows <- facet_columns <- x_scales <- 0L
        if (visible) {
          target <- expected[[score_scale]]
          plot <- observed$plots[[1L]]
          same(target$data, plot$data, paste(id, "Raw/Z values and node/metric order"))
          stopifnot(identical(target$data, plot$data))
          same(target$labels, plot$labels, paste(id, "axis labels"))
          same(target$theme, plot$theme, paste(id, "theme"))
          expected_build <- build_details(target)
          observed_build <- build_details(plot)
          same(expected_build, observed_build, paste(id, "layers, facets and scales"))
          panels <- nrow(observed_build$panels)
          facet_rows <- max(observed_build$panels$ROW)
          facet_columns <- max(observed_build$panels$COL)
          x_scales <- length(observed_build$x)
          expected_bytes <- png_bytes(function() print(target), paste0(id, "-reference.png"))
          observed_bytes <- png_bytes(function() {
            stopifnot(isTRUE(module$psynet_draw_centrality(core, selected, score_scale)))
          }, paste0(id, "-module.png"))
          stopifnot(identical(expected_bytes, observed_bytes))
          bytes <- length(observed_bytes)
        }
        stopifnot(identical(before_seed, seed()), identical(before, input_snapshot(core, selected)))
        checks[[length(checks) + 1L]] <<- data.frame(
          Case = name, Selection = mask, Metrics = paste(active, collapse = ";"),
          Scale = score_scale, Visible = visible, Panels = panels,
          Facet_Rows = facet_rows, Facet_Columns = facet_columns, X_Scales = x_scales,
          Data = TRUE, Labels = TRUE,
          Layers_Facets_Scales = TRUE, Read_Only = TRUE, RNG = TRUE,
          PNG = if (visible) TRUE else NA, Bytes = bytes, stringsAsFactors = FALSE
        )
      }
    }
    message("PASS ", name, ": ", length(masks), " metric selections, Raw and Z.")
  }

  # Fixed numerical fixtures include deliberately unsorted names and stored Z
  # sentinels: a renderer that recalculates or modifies the table must fail.
  if (include_fixtures) {
    nodes <- c("Zeta_9", "A space", "Beta[3]", "N:4", "mu-2", "Item/7", "Q.1")
    raw <- list(strength = c(0.2, 1.4, 0, 0.7, 2.3, 0.7, 0.1),
      expectedInfluence = c(-0.9, 0.2, 0, -0.4, 1.3, 0.2, -0.1),
      closeness = c(0.001, 0.04, 0.02, 0.003, 0.01, 0.02, 0.08),
      betweenness = c(0, 3, 0, 2, 7, 2, 1))
    z <- list(strength = c(-1.8, 0.2, -0.7, 0.4, 1.6, 0.4, -0.2),
      expectedInfluence = c(-2.1, 0.8, 0.1, -0.3, 2.4, 0.8, -0.1),
      closeness = c(-0.2, 0.9, 0, -0.1, 0.5, 0, 1.2),
      betweenness = c(-0.9, 0.3, -0.9, 0.1, 1.8, 0.1, -0.4))
    labels <- c(strength = "Strength", expectedInfluence = "ExpectedInf",
      closeness = "Closeness", betweenness = "Betweenness")
    fixture_metrics <- function(raw_values, z_values, node_names = nodes) {
      table <- data.frame(Node = node_names, stringsAsFactors = FALSE)
      for (key in metric_keys) {
        table[[paste0(labels[key], "_Raw")]] <- raw_values[[key]]
        table[[paste0(labels[key], "_Z")]] <- z_values[[key]]
      }
      list(centrality_indices = raw_values, index_labels = labels, centrality_table = table,
        run_metadata = list(seed = 271L, completed_n_boot = 40L,
          completed_at = "2026-01-01T00:00:00Z", note = "read-only renderer fixture"))
    }
    core <- list(node_names = nodes, measurement_level = "continuous")
    finite <- fixture_metrics(raw, z)
    run_case("fixture-finite", core, finite)

    nonfinite <- rep(c(NA_real_, NaN, Inf, -Inf), length.out = length(nodes))
    mixed_raw <- raw
    mixed_z <- z
    mixed_raw$strength[2:5] <- c(NA_real_, NaN, Inf, -Inf)
    mixed_raw$expectedInfluence <- nonfinite
    mixed_raw$betweenness[3:6] <- c(NA_real_, NaN, Inf, -Inf)
    mixed_z$strength <- mixed_z$betweenness <- nonfinite
    mixed_z$closeness[2:5] <- c(NA_real_, NaN, Inf, -Inf)
    run_case("fixture-mixed-nonfinite", core, fixture_metrics(mixed_raw, mixed_z))
    absent <- setNames(rep(list(nonfinite), length(metric_keys)), metric_keys)
    run_case("fixture-all-nonfinite", core, fixture_metrics(absent, absent), 15L)
    constant_raw <- setNames(rep(list(rep(1, length(nodes))), length(metric_keys)), metric_keys)
    constant_z <- setNames(rep(list(rep(NA_real_, length(nodes))), length(metric_keys)), metric_keys)
    run_case("fixture-constant", core, fixture_metrics(constant_raw, constant_z), 15L)

    # Changing only the declared measurement level must preserve the full format.
    core$measurement_level <- "ordinal"
    run_case("fixture-ordinal-format", core, finite, 15L)
    for (scale in c("raw", "z")) {
      paths <- file.path(output, paste0(c("fixture-finite", "fixture-ordinal-format"),
        "-selection-15-", scale, "-module.png"))
      stopifnot(identical(unname(tools::md5sum(paths)[1L]), unname(tools::md5sum(paths)[2L])))
    }
    reordered <- finite
    reordered$centrality_indices <- reordered$centrality_indices[rev(metric_keys)]
    run_case("fixture-reordered-metrics", core, reordered, 15L)
    for (n in c(15L, 20L)) {
      dense_nodes <- sprintf("Cognitive measure %02d", seq_len(n))
      dense_raw <- lapply(raw, rep, length.out = n)
      dense_z <- lapply(z, rep, length.out = n)
      run_case(paste0("fixture-", n, "-nodes"),
        list(node_names = dense_nodes, measurement_level = "continuous"),
        fixture_metrics(dense_raw, dense_z, dense_nodes), 15L)
    }
  }

  numerical_checks <- list()
  if (is.null(states)) {
    states <- list()
    metric_settings <- list(compute_strength = TRUE, compute_expected_influence = TRUE,
      compute_closeness = TRUE, compute_betweenness = TRUE, compute_degree = TRUE,
      compute_node_mean_weight = TRUE, compute_predictability = TRUE)
    if (!is.null(baseline)) {
      baseline <- normalizePath(baseline, mustWork = TRUE)
      old <- new.env(parent = globalenv())
      sys.source(file.path(baseline, "R", "engine.R"), envir = old)
      old_standalone <- file.path(baseline, "inst", "standalone")

    }
    for (level in c("continuous", "ordinal")) {
      data <- utils::read.csv(file.path(source_root, "validation", "datasets",
        paste0(level, "-200x10.csv")), check.names = FALSE)
      settings <- list(node_names = names(data), measurement_level = level,
        estimation_method = "pcor", use_npn = FALSE, random_seed = 731L)
      core <- module$psynet_run_core(data, settings)
      metrics <- module$psynet_run_metrics(core, metric_settings)
      stopifnot(identical(names(metrics$centrality_indices), metric_keys))
      if (!is.null(baseline)) {
        old_core <- old$psynet_run_core(data, settings, source_dir = old_standalone)
        old_metrics <- old$psynet_run_metrics(old_core, metric_settings, source_dir = old_standalone)
        fields <- c("node_names", "measurement_level",
          "R", "W", "K", "node_diagnostics", "network_summary", "edge_table",
          "variability_table", "n_nodes", "n_comp", "warnings")
        same(old_core[fields], core[fields], paste(level, "baseline numerical core"))
        same(old_metrics, metrics, paste(level, "baseline numerical metrics including Z"))
        stopifnot(identical(old_core[fields], core[fields]), identical(old_metrics, metrics))
        numerical_checks[[level]] <- list(exact = TRUE, maximum_absolute_difference = 0,
          observations = nrow(data), nodes = ncol(data))
      }
      states[[paste0(level, "-200x10")]] <- list(core = core, metrics = metrics)
    }
  }
  for (name in names(states)) {
    state <- states[[name]]
    if (is.environment(state) || (!is.null(state$centrality_table) && is.null(state$core))) {
      core <- list(node_names = state$node_names, measurement_level = state$measurement_level)
      metrics <- if (is.environment(state)) mget(c("centrality_indices", "index_labels", "centrality_table"), envir = state) else
        state[c("centrality_indices", "index_labels", "centrality_table")]
    } else {
      core <- state$core
      metrics <- state$metrics
    }
    run_case(name, core, metrics)
  }

  results <- do.call(rbind, checks)
  report <- list(status = "passed", comparisons = nrow(results),
    rendered_pairs = sum(results$Visible), guarded_cases = sum(!results$Visible),
    dimensions = c(width = 600L, height = 400L, dpi = 72L),
    reference = "Actual score_scale loop AST from frozen 0.21.33 plot_network_results",
    numerical_checks = numerical_checks,
    versions = c(R = as.character(getRversion()), ggplot2 = as.character(utils::packageVersion("ggplot2"))),
    checks = results)
  utils::write.csv(results, file.path(output, "checks.csv"), row.names = FALSE)
  saveRDS(report, file.path(output, "results.rds"), version = 2L)
  writeLines(capture.output(str(report[setdiff(names(report), "checks")])), file.path(output, "summary.txt"))
  message("PASS ", report$comparisons, " centrality comparisons; ", report$rendered_pairs,
    " byte-identical PNG pairs; ", report$guarded_cases, " empty/nonfinite guards.")
  invisible(report)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  value <- function(prefix) {
    found <- args[startsWith(args, prefix)]
    if (length(found) > 1L) stop("Repeated option: ", prefix, call. = FALSE)
    if (length(found)) substring(found, nchar(prefix) + 1L) else NULL
  }
  stopifnot(all(startsWith(args, "--source=") | startsWith(args, "--output=") |
    startsWith(args, "--baseline=")))
  verify_centrality_profiles(source = value("--source="), output = value("--output="),
    baseline = value("--baseline="))
}
