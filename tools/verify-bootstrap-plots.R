# ==============================================================================
# PSYNET: BOOTSTRAP FIGURE DATA AND RENDERING VERIFICATION
# ==============================================================================

.verification_script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.verification_tools <- if (length(.verification_script)) dirname(normalizePath(
  sub("^--file=", "", .verification_script[[1L]]), mustWork = TRUE)) else file.path(getwd(), "tools")
source(file.path(.verification_tools, "verify-reference.R"), local = TRUE)


# Install PSYNET, then run: Rscript tools/verify-bootstrap-plots.R
# Use --source=/path/to/PSYNET to test an unpacked source tree with its dependencies
# installed. Use --output=/path/to/results to retain paired PNGs and check results.

verify_bootstrap_plots <- function(source = NULL, output = NULL) {

  if (is.null(source)) {
    module <- asNamespace("PSYNET")
    standalone <- psynet_verify_reference()
  } else {
    source <- normalizePath(source, mustWork = TRUE)
    module <- new.env(parent = globalenv())
    sys.source(file.path(source, "R", "kernel.R"), envir = module)
    sys.source(file.path(source, "R", "engine.R"), envir = module)
    standalone <- psynet_verify_reference(source)
  }
  reference <- new.env(parent = globalenv())
  sys.source(file.path(standalone, "PSYNET_functions.R"), envir = reference)

  temporary <- is.null(output)
  if (temporary) output <- tempfile("psynet-bootstrap-plots-")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  output <- normalizePath(output, mustWork = TRUE)
  if (temporary) on.exit(unlink(output, recursive = TRUE), add = TRUE)

  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if (had_seed) assign(".Random.seed", previous_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)

  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(which = device), add = TRUE)

  checks <- list()
  quiet <- function(expr) suppressWarnings(suppressMessages(force(expr)))
  same <- function(expected, observed, label) {
    difference <- all.equal(expected, observed, tolerance = 0, check.attributes = TRUE)
    if (!isTRUE(difference))
      stop(label, ": ", paste(difference, collapse = "; "), call. = FALSE)
  }
  data_only <- function(x) {
    if (is.environment(x) || is.function(x) || is.language(x) || isS4(x) ||
        typeof(x) %in% c("externalptr", "weakref")) return(FALSE)
    if (!is.null(attributes(x)) && !all(vapply(attributes(x), data_only, logical(1L))))
      return(FALSE)
    if (is.list(x)) return(all(vapply(x, data_only, logical(1L))))
    is.atomic(x) || is.null(x)
  }

  # Reference-layer inspection is confined to verification of the persisted data.
  layer_data <- function(plot, columns) {
    matches <- Filter(function(layer) {
      is.data.frame(layer$data) && all(columns %in% names(layer$data))
    }, plot$layers)
    stopifnot(length(matches) > 0L)
    matches[[1L]]$data
  }
  expected_edge_spec <- function(plot) {
    columns <- c("type", "id", "sample", "mean", "lbound", "ubound")
    structure(list(
      kind = "edges",
      data = as.data.frame(layer_data(plot, columns)[, columns, drop = FALSE]),
      y_expand = plot$scales$get_scales("y")$expand
    ), class = "psynet_bootstrap_plot")
  }
  expected_pairwise_spec <- function(plot, metric) {
    diagonal <- layer_data(plot, c("id", "value"))
    tiles <- Filter(function(layer) {
      is.data.frame(layer$data) && all(c("id", "value") %in% names(layer$data)) &&
        inherits(layer$geom, "GeomTile")
    }, plot$layers)
    stopifnot(length(tiles) == 1L)
    cells <- plot$data
    first <- seq_len(nrow(cells) %/% 2L)
    structure(list(
      kind = "pairwise", metric = metric, ids = levels(diagonal$id),
      estimates = diagonal$value,
      item_a = as.integer(cells$x[first]), item_b = as.integer(cells$y[first]),
      significant = cells$excludes_zero[first],
      diagonal_fill = tiles[[1L]]$aes_params$fill,
      title = plot$labels$title
    ), class = "psynet_bootstrap_plot")
  }
  png_bytes <- function(plot, name) {
    path <- file.path(output, name)
    grDevices::png(path, width = 600L, height = 450L, res = 96, bg = "white")
    tryCatch(quiet(print(plot)), finally = grDevices::dev.off())
    stopifnot(file.exists(path), file.size(path) > 1000)
    readBin(path, what = "raw", n = file.size(path))
  }
  compare_plot <- function(name, expected_plot, observed_spec, expected_spec) {
    stopifnot(inherits(observed_spec, "psynet_bootstrap_plot"), data_only(observed_spec))
    same(expected_spec, observed_spec, paste(name, "figure data"))
    stopifnot(identical(expected_spec, observed_spec))
    restored_spec <- unserialize(serialize(observed_spec, NULL, version = 2L))
    stopifnot(identical(observed_spec, restored_spec), data_only(restored_spec))
    observed_plot <- module$psynet_restore_bootstrap_plot(restored_spec)
    same(quiet(ggplot2::ggplot_build(expected_plot)$data),
         quiet(ggplot2::ggplot_build(observed_plot)$data), paste(name, "rendered layers"))
    expected_bytes <- png_bytes(expected_plot, paste0(name, "-reference.png"))
    observed_bytes <- png_bytes(observed_plot, paste0(name, "-module.png"))
    stopifnot(identical(expected_bytes, observed_bytes))
    checks[[length(checks) + 1L]] <<- data.frame(
      Figure = name, Data = TRUE, Serialization = TRUE, Layers = TRUE, PNG = TRUE,
      Bytes = length(observed_bytes)
    )
    message("PASS ", name, ": figure data, serialization, layers, PNG.")
    invisible(observed_spec)
  }

  # A serial fixture covers the actual estimator, bootstrap and result assembly.
  set.seed(5721)
  precision <- diag(6L)
  precision[cbind(seq_len(5L), 2:6)] <- c(-0.35, 0.35, -0.3, 0.4, -0.3)
  precision[lower.tri(precision)] <- t(precision)[lower.tri(precision)]
  observations <- matrix(stats::rnorm(240L * 6L), ncol = 6L) %*% chol(solve(precision))
  observations <- as.data.frame(observations)
  names(observations) <- c("S-1", "E 2", "C[3]", "B:4", "N_5", "Z6")
  core <- module$psynet_run_core(observations, list(
    node_names = names(observations), measurement_level = "continuous",
    estimation_method = "pcor", use_npn = FALSE, random_seed = 814L
  ))
  metric_names <- c("strength", "expectedInfluence", "closeness", "betweenness")
  metrics <- module$psynet_run_metrics(core, list(
    compute_strength = TRUE, compute_expected_influence = TRUE,
    compute_closeness = TRUE, compute_betweenness = TRUE
  ))
  stopifnot(setequal(metrics$eligible_indices, metric_names),
            any(core$W > 0), any(core$W < 0))
  transient_fit <- module$psynet_prepare_bootstrap(observations, core)
  set.seed(core$random_seed)
  boot <- quiet(bootnet::bootnet(
    transient_fit, type = "nonparametric", nBoots = 40L, nCores = 1L,
    statistics = c("edge", metrics$eligible_indices), computeCentrality = TRUE,
    verbose = FALSE
  ))
  stopifnot(length(unique(boot$bootTable$name)) == 40L)
  summary <- as.data.frame(summary(boot, statistics = "edge"))
  edge_plot <- quiet(plot(boot, statistics = "edge", labels = TRUE,
                          order = "sample", CIstyle = "quantiles"))
  edge_spec <- compare_plot("bootstrap-edge-accuracy", edge_plot,
    module$psynet_bootstrap_edge_plot(summary), expected_edge_spec(edge_plot))

  contrasts <- reference$pairwise_difference_table(boot, c(metric_names, "edge"))
  stopifnot(setequal(unique(contrasts$Metric), c(metric_names, "edge")))
  pairwise_specs <- list()
  for (metric in c("edge", metric_names)) {
    rows <- contrasts[contrasts$Metric == metric, , drop = FALSE]
    expected <- quiet(reference$plot_pairwise_differences(rows, boot$sampleTable, boot$sample))
    pairwise_specs[[metric]] <- compare_plot(paste0("bootstrap-pairwise-", metric), expected,
      module$psynet_bootstrap_pairwise_plot(rows, boot$sampleTable, boot$sample),
      expected_pairwise_spec(expected, metric))
  }

  before <- .Random.seed
  result <- module$psynet_run_boot_edges(core, metrics,
    list(n_boot = 40L, n_core = 1L), fit = transient_fit)
  stopifnot(identical(before, .Random.seed), result$effective_n_boot == 40L)
  same(edge_spec, result$plot_edges, "bootstrap result edge figure")
  same(pairwise_specs$edge, result$plot_edge_diff, "bootstrap result edge contrasts")
  same(contrasts, result$pairwise_differences, "bootstrap result contrast table")
  for (metric in metric_names) {
    same(pairwise_specs[[metric]], result$plot_centrality_diffs[[metric]],
         paste("bootstrap result", metric))
  }
  same(unname(summary$sample), result$edge_accuracy_table$Estimate, "bootstrap sample estimates")
  same(unname(summary$mean), result$edge_accuracy_table$Bootstrap_Mean, "bootstrap means")
  same(unname(summary$q2.5), result$edge_accuracy_table$CI95_Lower, "bootstrap lower limits")
  same(unname(summary$q97.5), result$edge_accuracy_table$CI95_Upper, "bootstrap upper limits")
  message("PASS bootstrap result assembly and RNG preservation.")

  # Inject direct summary fixtures into the unchanged bootnet plot method.
  fixture_plot <- utils::getS3method("plot", "bootnet")
  fixture_context <- new.env(parent = environment(fixture_plot))
  fixture_context$summary <- function(object, ...) object$summary
  environment(fixture_plot) <- fixture_context
  edge_fixture <- data.frame(
    type = "edge",
    id = c("E: X 2--Y-1", "N: [a]--b", "Z--A", "a--2", "E: nm[1]--x_2",
           "A:B--C D", "0--N", "A--F"),
    node1 = paste0("A", seq_len(8L)), node2 = paste0("B", seq_len(8L)),
    sample = c(0.2, 0, 0, -0.4, 0.2, 0, 0.9, -0.4),
    mean = c(0.2, 0, 0, -0.3, NA_real_, NaN, Inf, -Inf),
    q2.5 = c(0.1, NA_real_, -0.1, -Inf, 0.2, NaN, 0.8, -0.9),
    q97.5 = c(0.3, 0.1, NA_real_, -0.2, Inf, NaN, 0.95, -0.2),
    prop0 = c(0, 1, 0.5, 0, 0, 0.7, 0, 0), stringsAsFactors = FALSE
  )
  for (kind in c("character", "factor", "zero")) {
    rows <- edge_fixture[c(8L, 4L, 2L, 7L, 3L, 1L, 5L, 6L), , drop = FALSE]
    if (kind == "factor") rows$id <- factor(rows$id, levels = rev(rows$id))
    if (kind == "zero") {
      rows$sample <- rows$mean <- rows$q2.5 <- rows$q97.5 <- 0
      rows$prop0 <- 1
    }
    fixture <- list(type = "nonparametric", sampleTable = data.frame(graph = 1), summary = rows)
    expected <- quiet(fixture_plot(fixture, statistics = "edge", labels = TRUE,
                                   order = "sample", CIstyle = "quantiles"))
    compare_plot(paste0("summary-", kind), expected,
      module$psynet_bootstrap_edge_plot(rows), expected_edge_spec(expected))
  }

  # Tied estimates retain their original order, including when ids are factors.
  ids <- c("Y--item", "A space", "X[2]", "q/r", "zero", "NA item", "NaN item")
  for (metric in metric_names) {
    for (kind in c("finite", "nonfinite")) {
      estimates <- if (kind == "finite") c(0.2, 0.2, -0.3, 0, 0, 0.9, -0.3) else
        c(0.2, 0.2, -0.3, 0, Inf, NA_real_, NaN)
      observed <- data.frame(type = metric, id = factor(ids, levels = rev(ids)), value = estimates)
      observed <- rbind(observed, data.frame(type = "unused", id = ids[1L], value = 100))
      pairs <- utils::combn(ids, 2L)[, rev(seq_len(choose(length(ids), 2L))), drop = FALSE]
      rows <- data.frame(
        Metric = metric, Item_A = pairs[1L, ], Item_B = pairs[2L, ],
        CI_Excludes_Zero = rep(c(FALSE, TRUE, NA), length.out = ncol(pairs))
      )
      expected <- reference$plot_pairwise_differences(rows, observed, boot$sample)
      compare_plot(paste0("pairwise-", metric, "-", kind), expected,
        module$psynet_bootstrap_pairwise_plot(rows, observed, boot$sample),
        expected_pairwise_spec(expected, metric))
    }
  }

  # Edge diagonal colours follow the network, with white for absent edges.
  network <- boot$sample
  network$graph[,] <- 0
  weights <- c(0.45, -0.45, 0.15, -0.15, 0)
  network$graph[cbind(seq_len(5L), 2:6)] <- weights
  network$graph[lower.tri(network$graph)] <- t(network$graph)[lower.tri(network$graph)]
  ids <- paste(network$labels[seq_len(5L)], network$labels[2:6], sep = "--")
  observed <- data.frame(type = "edge", id = ids, value = weights)
  pairs <- utils::combn(ids, 2L)
  rows <- data.frame(
    Metric = "edge", Item_A = pairs[1L, ], Item_B = pairs[2L, ],
    CI_Excludes_Zero = rep(c(FALSE, TRUE, NA), length.out = ncol(pairs))
  )
  expected <- quiet(reference$plot_pairwise_differences(rows, observed, network))
  spec <- module$psynet_bootstrap_pairwise_plot(rows, observed, network)
  stopifnot(length(unique(spec$diagonal_fill)) >= 3L,
            spec$diagonal_fill[match(ids[5L], spec$ids)] == "white")
  compare_plot("pairwise-edge-colours", expected, spec, expected_pairwise_spec(expected, "edge"))

  results <- do.call(rbind, checks)
  utils::write.csv(results, file.path(output, "checks.csv"), row.names = FALSE)
  packages <- c("bootnet", "ggplot2", "qgraph", "dplyr")
  versions <- c(R = as.character(getRversion()), vapply(packages, function(package) {
    as.character(utils::packageVersion(package))
  }, character(1L)))
  report <- list(status = "passed", figures = nrow(results), bootstrap_replicates = 40L,
                 metrics = metric_names, versions = versions, checks = results)
  saveRDS(report, file.path(output, "results.rds"), version = 2L)
  message("PASS ", nrow(results), " bootstrap figure comparisons.")
  invisible(report)
}

args <- commandArgs(trailingOnly = TRUE)
value <- function(prefix) {
  found <- args[startsWith(args, prefix)]
  if (length(found) > 1L) stop("Repeated option: ", prefix, call. = FALSE)
  if (length(found)) substring(found, nchar(prefix) + 1L) else NULL
}
stopifnot(all(startsWith(args, "--source=") | startsWith(args, "--output=")))
verify_bootstrap_plots(source = value("--source="), output = value("--output="))
