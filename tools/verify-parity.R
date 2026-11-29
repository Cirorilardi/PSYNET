# ==============================================================================
# PSYNET: STANDALONE AND JAMOVI NUMERICAL PARITY ON SIMULATED DATA
# ==============================================================================

# Install PSYNET first, then run: Rscript tools/verify-parity.R
# Add --full for both 1,000-draw bootstraps on the seven-node ordinal example.
# Add --parallel to exercise socket workers. Serial runs use identical seeds.
# From the source package root, run: Rscript tools/verify-parity.R continuous200 ordinal200
# These two fixed datasets each contain 200 rows and ten items. Each route runs
# 40 draws per procedure. These short runs test numerical regression only.

stopifnot(requireNamespace("PSYNET", quietly = TRUE))
args <- commandArgs(trailingOnly = TRUE)
reference <- system.file("standalone", package = "PSYNET", mustWork = TRUE)
tolerance <- 1e-10

# --- A. Simulated Independent Observations ---

set.seed(481)
n <- 108L
z <- matrix(rnorm(n * 5L), nrow = n)
continuous <- data.frame(
  A = z[, 1L],
  B = 0.7 * z[, 1L] + z[, 2L],
  C = -0.6 * z[, 2L] + z[, 3L],
  D = 0.8 * z[, 3L] + z[, 4L]
)
continuous <- round(continuous, 7L)
ordinal <- as.data.frame(lapply(continuous, function(x) {
  c(0L, 2L, 5L, 9L)[as.integer(cut(x, quantile(x, 0:4 / 4), include.lowest = TRUE))]
}))
incomplete <- continuous
incomplete[c(2, 5, 9), 2L] <- NA
incomplete[c(5, 17), 4L] <- NA
incomplete[13, ] <- NA

# Balanced orthogonal columns yield exact zero correlations.
isolated <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1), D = c(-1, 1))

# --- B. Independent Standalone and jamovi Entry Points ---

run_reference <- function(path, config, work) {
  context <- new.env(parent = globalenv())
  context$script_directory <- work
  context$commandArgs <- function(trailingOnly = FALSE) path
  sys.source(file.path(reference, "PSYNET_functions.R"), envir = context)
  main <- readLines(file.path(reference, "PSYNET_main.R"), warn = FALSE)
  start <- match("arguments <- commandArgs(trailingOnly = TRUE)", main)
  stopifnot(!is.na(start))
  panel <- parse(text = main[start:length(main)])
  last <- length(panel)
  stopifnot(identical(panel[[last]], quote(run_network_analysis())))
  for (expr in panel[-last]) eval(expr, context)
  for (name in names(config)) assign(name, config[[name]], envir = context)

  context$save_output <- TRUE
  context$output_root <- work
  eval(panel[[last]], context)
  context
}

module_options <- c(
  node_names = "nodes",
  measurement_level = "measurementLevel",
  use_npn = "useNpn",
  missing_method = "missingMethod",
  estimation_method = "estimationMethod",
  theoretical_threshold = "theoreticalThreshold",
  n_lambda = "nLambda",
  ebic_gamma = "ebicGamma",
  lambda_min_ratio = "lambdaMinRatio",
  compute_strength = "computeStrength",
  compute_betweenness = "computeBetweenness",
  compute_closeness = "computeCloseness",
  compute_expected_influence = "computeExpectedInfluence",
  n_core = "nCore"
)

run_module <- function(data, config) {
  n_boot_val <- if (!is.null(config$n_boot)) as.integer(config$n_boot) else 0L
  clean_cfg <- config[setdiff(names(config), "n_boot")]
  args <- clean_cfg
  names(args) <- unname(module_options[names(clean_cfg)])
  stopifnot(!anyNA(names(args)))

  extra <- list(
    data = data,
    computeDegree = TRUE,
    computeNodeMeanWeight = TRUE,
    computePredictability = TRUE,
    runBootstrap = n_boot_val > 0L,
    nBoot = if (n_boot_val > 0L) as.character(n_boot_val) else "",
    tableNetworkSummary = TRUE,
    tableOrdinalCoding = TRUE,
    tableNodeDiagnostics = TRUE,
    tableMardiaRaw = TRUE,
    tableMardiaNpn = TRUE,
    tableNodeMetrics = TRUE,
    tableDiffVariability = TRUE,
    tableEdgesSensitivity = TRUE,
    tableCorrMatrixR = TRUE,
    tablePartialCorrW = TRUE,
    tablePrecisionK = TRUE,
    tableCentralityStability = TRUE,
    tableEdgeAccuracy = TRUE,
    tablePairwiseDifferences = TRUE
  )
  do.call(PSYNET::psynet, c(extra, args))
}

# --- C. Compare Numeric Values, Missingness, Labels and Order ---

maximum_error <- function(reference, observed, where) {
  check <- function(condition, description) {
    if (!isTRUE(condition)) stop(where, ": ", description, call. = FALSE)
  }

  if (is.null(reference) || is.null(observed)) {
    check(is.null(reference) && is.null(observed), "availability differs")
    return(0)
  }
  if (is.list(reference) && !is.matrix(reference)) {
    check(identical(names(reference), names(observed)), "member names or order differ")
    check(identical(length(reference), length(observed)), "member count differs")
    if (is.data.frame(reference))
      check(identical(dim(reference), dim(observed)), "table shape differs")
    deltas <- vapply(seq_along(reference), function(i) {
      maximum_error(reference[[i]], observed[[i]], paste0(where, "/", names(reference)[i]))
    }, numeric(1L))
    return(max(c(0, deltas)))
  }

  check(identical(dim(reference), dim(observed)), "dimensions differ")
  check(identical(dimnames(reference), dimnames(observed)), "dimension names or node order differ")
  check(identical(length(reference), length(observed)), "value count differs")
  check(identical(unname(is.na(reference)), unname(is.na(observed))), "missingness differs")

  if (is.numeric(reference) && is.numeric(observed)) {
    check(identical(unname(is.nan(reference)), unname(is.nan(observed))), "NaN locations differ")
    finite <- is.finite(reference)
    check(identical(unname(finite), unname(is.finite(observed))), "infinite values differ")
    check(all(reference[!finite & !is.na(reference)] == observed[!finite & !is.na(observed)]),
          "infinity signs differ")
    error <- max(c(0, abs(reference[finite] - observed[finite])))
    check(error <= tolerance, paste("maximum absolute error", format(error, digits = 16)))
    return(error)
  }

  check(identical(as.character(reference), as.character(observed)), "categorical values or order differ")
  0
}

native_ids <- c(
  "2_Node_Diagnostics" = "nodeDiagnostics",
  "3_Mardia_Raw" = "mardiaRaw",
  "4_Node_Metrics" = "nodeMetrics",
  "5_Differential_Variability" = "diffVariability",
  "6_Centrality_Stability" = "centralityStability",
  "7_Edges_and_Sensitivity" = "edgesSensitivity",
  "8_Correlation_R" = "corrMatrixR",
  "9_Partial_Correlations_W" = "partialCorrW",
  "10_Precision_K" = "precisionK",
  "3B_Mardia_NPN_Descriptive" = "mardiaNpn",
  "11_Edge_Accuracy" = "edgeAccuracy",
  "12_Pairwise_Differences" = "pairwiseDifferences"
)

metric_display <- function(x) {
  map <- c(edge = "Edge", strength = "Strength", expectedInfluence = "Expected Influence",
           closeness = "Closeness", betweenness = "Betweenness")
  out <- as.character(x)
  m <- out %in% names(map)
  out[m] <- unname(map[out[m]])
  out
}

# The native summary is vertical and contains both text and numeric values.
# Its display labels differ from the standalone workbook's column names.
verify_summary <- function(expected, shown) {
  # jamovi presents each folded column group as one visible row. The physical
  # data frame stores all three typed cells of each group across one row.
  value_cols <- grep("^value\\[", names(shown), value = TRUE)
  if (length(value_cols)) {
    stopifnot(nrow(shown) == 1L)
    metrics <- sub("^value\\[(.*)\\]$", "\\1", value_cols)
    measures <- paste0("metric[", metrics, "]")
    stopifnot(all(measures %in% names(shown)), identical(metrics, unname(vapply(shown[measures], as.character, character(1)))))
    values <- lapply(shown[value_cols], function(x) x[[1L]])
  } else {
    metrics <- as.character(shown$metric)
    values <- as.list(shown$value)
  }
  labels <- c(N_Input = "N Input", N_Analyzed = "N Analyzed", N_Excluded = "N Excluded",
              Percent_Excluded = "Percent Excluded (%)", N_Nodes = "Nodes", Possible_Edges = "Possible Edges",
              Nonzero_Edges = "Nonzero Edges", Positive_Edges = "Positive Edges", Negative_Edges = "Negative Edges",
              Density = "Density", Sparsity = "Sparsity", Mean_Signed_Weight = "Mean Signed Weight",
              Global_Mean_Weight = "Global Mean Weight", Mean_Active_Weight = "Mean Active Weight",
              Min_Active_Edge = "Min Active Edge", Max_Active_Edge = "Max Active Edge",
              Connected_Components = "Connected Components", Min_Eigenvalue_R = "Min Eigenvalue (R)",
              Gamma_EBIC = "EBIC Gamma", Lambda_Selected = "Lambda Selected", Lambda_Ratio = "Lambda Ratio",
              EBIC_Value = "EBIC Value")
  stopifnot(!anyDuplicated(metrics))
  err <- vapply(names(labels), function(key) {
    value <- expected[[key]]
    at <- match(labels[[key]], metrics)
    if (!is.finite(value)) {
      stopifnot(is.na(at))
      return(0)
    }
    stopifnot(!is.na(at))
    native_value <- values[[at]]
    if (length(value_cols)) {
      stopifnot(is.numeric(native_value))
    } else if (!is.numeric(native_value)) {
      native_value <- as.numeric(as.character(native_value))
    }
    maximum_error(value, native_value, paste("Native summary", key))
  }, numeric(1))
  text <- c("Measurement Level" = if (expected$Measurement_Level == "ordinal") "Ordinal" else "Continuous",
            "Missing Data Method" = if (expected$Missing_Method == "fiml") "Two-Stage FIML" else "Listwise Deletion",
            "Network Connectivity" = if (expected$Connected_Network) "Connected" else "Disconnected",
            "Estimator" = switch(expected$Estimator, lasso = "EBICglasso", pcor = "Unregularized Partial Correlations",
                                 ggmModSelect = "Stepwise Selection (ggmModSelect)"))
  if (expected$Measurement_Level == "continuous") text["NPN Transformation"] <- if (expected$NPN_Transformation) "Applied" else "Not applied"
  if (expected$Estimator == "lasso") {
    text["LASSO Theoretical Threshold"] <- if (expected$LASSO_Theoretical_Threshold) "Applied" else "Not applied"
    if (!is.na(expected$Lambda_At_Minimum)) text["Selected Lambda Position"] <- if (expected$Lambda_At_Minimum) "At lower bound" else "Above lower bound"
  }
  for (key in names(text)) {
    at <- match(key, metrics)
    stopifnot(!is.na(at), identical(as.character(values[[at]]), unname(text[[key]])))
  }
  stopifnot(setequal(metrics, c(unname(labels[vapply(names(labels), function(k) is.finite(expected[[k]]), logical(1))]), names(text))))
  max(err)
}

verify_case <- function(id, fixture, settings, labelled = FALSE, parallel = FALSE, rejected = NULL) {
  message("Testing ", id, " ...")
  work <- tempfile("psynet-parity-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  if (grDevices::dev.cur() == 1L) {
    grDevices::pdf(NULL)
    plot_device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(which = plot_device), add = TRUE)
  }
  path <- file.path(work, "observations.csv")
  utils::write.csv(fixture, path, row.names = FALSE)
  data <- utils::read.csv(path, check.names = FALSE)
  if (labelled) {
    data[] <- lapply(data, function(x) {
      codes <- as.integer(sort(unique(x[!is.na(x)])))
      labels <- if (length(codes) == 5L) c("Never", "Rarely", "Sometimes", "Often", "Always") else
        c("low", "some", "often", "high")
      value <- ordered(x, levels = codes, labels = labels)
      attr(value, "values") <- codes
      value
    })
  }

  config <- utils::modifyList(
    list(node_names = c("D", "B", "A", "C"), measurement_level = "continuous",
         estimation_method = "pcor", n_boot = 0L),
    settings
  )
  if (!is.null(rejected)) {
    reference_error <- tryCatch({ run_reference(path, config, work); "" }, error = conditionMessage)
    module_error <- tryCatch({ run_module(data, config); "" }, error = conditionMessage)
    if (!grepl(rejected, reference_error, fixed = TRUE) || !grepl(rejected, module_error, fixed = TRUE))
      stop("The two routes must reject ", id, " for the same reason.", call. = FALSE)
    message("PASS ", id, " | identical reason for rejection")
    return(invisible(NULL))
  }

  local_ref <- run_reference(path, config, work)
  results <- run_module(data, config)
  core <- results$coreState$state$core
  sheets <- local_ref$worksheets
  workbook <- file.path(local_ref$output_directory, "Network_Results.xlsx")
  stopifnot(identical(readxl::excel_sheets(workbook), names(sheets)))

  errors <- c(
    W = maximum_error(local_ref$W, core$W, "W"),
    K = maximum_error(local_ref$K, core$K, "K"),
    R = maximum_error(local_ref$R, core$R, "R"),
    Network_Summary = maximum_error(sheets[["1_Network_Summary"]], core$network_summary, "1_Network_Summary"),
    Selection = maximum_error(local_ref$retained_rows, core$retained_rows, "Retained observations")
  )
  fixed_dataset <- id %in% c("continuous200", "ordinal200")
  if (fixed_dataset) {
    stopifnot(identical(dim(fixture), c(200L, 10L)), sum(core$retained_rows) == 200L)
    # Compare the fitted marginal matrix against a separate call to lavaan or stats
    # that consumes the original numeric CSV, bypassing the module's factor decoder.
    original <- fixture[, config$node_names, drop = FALSE]
    direct <- if (config$measurement_level == "ordinal") {
      stopifnot(all(vapply(original, function(x) identical(sort(unique(x)), 1:5), logical(1))))
      as.matrix(lavaan::lavCor(as.data.frame(lapply(original, ordered)), ordered = names(original), output = "cor"))
    } else stats::cor(original)
    errors["Direct_R"] <- maximum_error(direct, core$R, "Independent marginal correlation check")
    if (labelled) {
      map <- results$codingTable$asDF
      stopifnot(results$codingTable$visible, nrow(map) == 50L,
                identical(as.character(map$Node), rep(config$node_names, each = 5L)),
                identical(as.integer(map$Code), rep(1:5, times = 10L)),
                identical(as.character(map$Label), rep(levels(data[[1L]]), times = 10L)))
    }
    for (sheet in names(sheets)) {
      sheet_data <- as.data.frame(readxl::read_excel(workbook, sheet = sheet, .name_repair = "minimal"))
      errors[paste0("XLSX_", sheet)] <- maximum_error(sheets[[sheet]], sheet_data, paste("Workbook", sheet))
    }
    stopifnot(nrow(local_ref$edge_accuracy_table) == 45L, nrow(local_ref$pairwise_differences) > 0L,
              length(unique(local_ref$boot_edges$bootTable$name)) == config$n_boot,
              length(unique(local_ref$boot_centrality$bootTable$name)) == config$n_boot)
    errors["Case_Drop_Curve"] <- maximum_error(local_ref$stability_curve,
      results$bootCaseState$state$res$stability_curve, "Case-drop probability, mean and quantiles by fraction")
  }
  stopifnot(results$networkSummary$visible)
  errors["Displayed_Summary"] <- verify_summary(sheets[["1_Network_Summary"]], results$networkSummary$asDF)

  for (sheet in names(native_ids)) {
    if (!sheet %in% names(sheets)) next
    native <- results$get(native_ids[[sheet]])
    if (config$n_boot == 0L && sheet == "6_Centrality_Stability") {
      selected <- as.character(results$metricsState$state$metrics$bootstrap_indices)
      stopifnot(identical(native$visible, length(selected) > 0L))
      if (length(selected)) {
        shown <- native$asDF
        stopifnot(identical(as.character(shown$Metric), metric_display(selected)),
                  all(is.na(shown$CS_cor070)), all(is.na(shown$Max_Grid_Drop)),
                  all(shown$At_Grid_Limit == "Not computed"))
      }
      next
    }
    if (identical(config$measurement_level, "ordinal") && sheet == "3_Mardia_Raw") {
      stopifnot(!native$visible)
      next
    }
    expected <- sheets[[sheet]]
    if (identical(config$measurement_level, "ordinal") && sheet == "2_Node_Diagnostics") {
      expected$Shapiro_p_Raw <- NULL
    }
    if (identical(config$measurement_level, "ordinal") && sheet == "4_Node_Metrics") {
      expected$R2_Apparent_Exact <- NULL
    }
    if (sheet %in% c("6_Centrality_Stability", "12_Pairwise_Differences") && "Metric" %in% names(expected)) {
      expected$Metric <- metric_display(expected$Metric)
    }
    if (sheet == "6_Centrality_Stability") {
      if (!parallel) errors["Stability_Internal"] <- maximum_error(sheets[[sheet]],
        results$bootCaseState$state$res$cs_table, "Internal centrality stability")
      flags <- expected$At_Grid_Limit
      expected$At_Grid_Limit <- ifelse(is.na(flags), "Unavailable",
                                      ifelse(flags, "At tested limit", "Below tested limit"))
    }
    if (sheet == "12_Pairwise_Differences") {
      if (!parallel) errors["Pairwise_Internal"] <- maximum_error(sheets[[sheet]],
        results$bootEdgeState$state$res$pairwise_differences, "Internal pairwise differences")
      flags <- expected$CI_Excludes_Zero
      expected$CI_Excludes_Zero <- ifelse(is.na(flags), "Unavailable", ifelse(flags, "Yes", "No"))
    }

    stopifnot(identical(native$visible, nrow(expected) > 0L))
    if (!native$visible) next
    if (parallel && sheet %in% c("6_Centrality_Stability", "11_Edge_Accuracy", "12_Pairwise_Differences")) next
    errors[sheet] <- maximum_error(expected, native$asDF, sheet)
  }

  if (fixed_dataset) {
    message(sprintf("  N = %d, items = %d, edges = %d/%d, lambda = %.10g, minimum eigenvalue(R) = %.10g",
                    nrow(fixture), ncol(fixture), core$n_active_edges, core$possible_edges,
                    core$network_summary$Lambda_Selected, core$network_summary$Min_Eigenvalue_R))
    message(sprintf("  %d edge draws, %d case draws, %d edge intervals, %d pairwise contrasts",
                    config$n_boot, config$n_boot, nrow(local_ref$edge_accuracy_table),
                    nrow(local_ref$pairwise_differences)))
    message(paste(sprintf("  %-38s %.12g", names(errors), errors), collapse = "\n"))
  }
  scope <- if (parallel) "max error on deterministic outputs" else "max absolute error"
  message(sprintf("PASS %-13s | %2d sheets | N = %3d | %s %.3g",
                  id, length(sheets), sum(core$retained_rows), scope, max(errors)))
}

# --- D. Test Matrix ---

cases <- list(
  ordinal = list(ordinal, list(measurement_level = "ordinal", estimation_method = "lasso"), labelled = TRUE),
  npn = list(incomplete, list(use_npn = TRUE, compute_expected_influence = TRUE)),
  fiml = list(incomplete, list(missing_method = "fiml", estimation_method = "lasso")),
  stepwise = list(continuous, list(estimation_method = "ggmModSelect")),
  threshold = list(continuous, list(estimation_method = "lasso", theoretical_threshold = TRUE,
                                    n_lambda = 31L, lambda_min_ratio = 0.04, ebic_gamma = 0.25)),
  isolates = list(isolated, list(estimation_method = "lasso", compute_closeness = TRUE, compute_betweenness = TRUE)),
  no_centrality = list(continuous, list(compute_strength = FALSE)),
  short = list(continuous, list(n_boot = 12L)),
  contrasts = list(continuous, list(n_boot = 40L, compute_expected_influence = TRUE, compute_closeness = TRUE)),
  two_metrics = list(continuous, list(n_boot = 40L, compute_expected_influence = TRUE)),
  four_metrics = list(continuous, list(n_boot = 40L, compute_expected_influence = TRUE,
                                     compute_closeness = TRUE, compute_betweenness = TRUE)),
  ordinal_fiml = list(ordinal, list(measurement_level = "ordinal", missing_method = "fiml"),
                      rejected = "Gaussian FIML is inappropriate for ordinal variables"),
  ordinal_npn = list(ordinal, list(measurement_level = "ordinal", use_npn = TRUE),
                     rejected = "The nonparanormal transformation (NPN) applies to continuous variables"),
  ordinal_missing = list(replace(ordinal, 2L, list(replace(ordinal[[2L]], c(1L, 4L, 11L), NA_integer_))),
                         list(measurement_level = "ordinal"), labelled = TRUE),
  npn_fiml = list(incomplete, list(use_npn = TRUE, missing_method = "fiml"),
                  rejected = "The nonparanormal transformation requires complete cases"),
  constant = list(transform(continuous, D = 1), list(), rejected = "Zero-variance"),
  singular = list(transform(continuous, D = B), list(), rejected = "numerically near-singular")
)

# Resolve fixtures relative to this verification script, including when called from another directory.
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
source_root <- if (length(script_arg)) dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1L]])))) else getwd()
for (scale in c("continuous", "ordinal")) {
  name <- paste0(scale, "200")
  if (!any(args %in% c(name, "--datasets"))) next
  file <- file.path(source_root, "validation", "datasets", paste0(scale, "-200x10.csv"))
  dataset <- utils::read.csv(file, check.names = FALSE)
  cases[[name]] <- list(dataset, list(node_names = names(dataset), measurement_level = scale,
    estimation_method = "lasso", n_boot = 40L, n_core = 1L, compute_expected_influence = TRUE),
    labelled = scale == "ordinal")
}
if ("--full" %in% args) {
  example_file <- system.file("extdata", "ordinal-example.csv", package = "PSYNET", mustWork = TRUE)
  cases$full <- list(
    utils::read.csv(example_file),
    list(node_names = paste0("item", seq_len(7L)), measurement_level = "ordinal",
         estimation_method = "lasso", n_boot = 1000L)
  )
}
if ("--parallel" %in% args) {
  cases$parallel <- list(continuous, list(n_boot = 12L, n_core = 2L), parallel = TRUE)
}
requested <- setdiff(args, c("--full", "--parallel", "--datasets"))
if ("--datasets" %in% args) requested <- unique(c(requested, "continuous200", "ordinal200"))
if (length(requested)) {
  stopifnot(all(requested %in% names(cases)))
  cases <- cases[requested]
}

for (id in names(cases)) do.call(verify_case, c(list(id = id), cases[[id]]))
message("Completed with PSYNET ", packageVersion("PSYNET"), ", R ", getRversion(),
        " (", R.version$platform, "), bootnet ", packageVersion("bootnet"),
        ", qgraph ", packageVersion("qgraph"), ", lavaan ", packageVersion("lavaan"),
        " and jmvcore ", packageVersion("jmvcore"), ".")
