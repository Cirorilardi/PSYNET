psynet_reference_directory <- function() {
  configured <- getOption("psynet.oracle.dir", Sys.getenv("PSYNET_ORACLE_DIR", ""))
  if (nzchar(configured)) return(normalizePath(configured, mustWork = TRUE))
  testthat::test_path("fixtures", "oracle-0.21.33")
}

psynet_reference_names <- c(
  "node_names", "measurement_level", "missing_method", "use_npn", "estimation_method",
  "ebic_gamma", "n_lambda", "lambda_min_ratio", "theoretical_threshold",
  "compute_degree_mean_weight", "compute_strength", "compute_expected_influence",
  "compute_closeness", "compute_betweenness", "compute_predictability",
  "show_predictability_rings", "n_boot", "n_core", "random_seed",
  "csv_separator", "csv_decimal_mark", "missing_values"
)

psynet_reference_environment <- function(directory = psynet_reference_directory()) {
  expected <- c(
    PSYNET_main.R = "ba6171f31381805ecde54e5264d177de6e08d151924eae1dd50b1e5e7d243742",
    PSYNET_functions.R = "82e5f0549002c9a19762f6bdf2c6deccdafda6197fad9286093dfc029c1d7d0b"
  )
  observed <- vapply(names(expected), function(name)
    digest::digest(file = file.path(directory, name), algo = "sha256"), character(1))
  stopifnot(identical(observed, expected))
  context <- new.env(parent = globalenv())
  sys.source(file.path(directory, "PSYNET_functions.R"), envir = context)
  panel <- parse(file = file.path(directory, "PSYNET_main.R"), keep.source = FALSE)
  assignments <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1L]], as.name("<-")) && is.symbol(expr[[2L]]) &&
      as.character(expr[[2L]]) %in% psynet_reference_names
  }, as.list(panel))
  stopifnot(length(assignments) == length(psynet_reference_names))
  for (expr in assignments) eval(expr, context)
  context
}

psynet_test_rng_state <- function() {
  get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
}

psynet_reference_run <- function(data, settings = list(), bootstrap = FALSE) {
  context <- psynet_reference_environment()
  for (name in names(settings)) context[[name]] <- settings[[name]]
  if (!bootstrap) context$n_boot <- 0L
  directory <- tempfile("psynet-reference-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  context$script_directory <- directory
  context$data_file <- file.path(directory, "observations.csv")
  context$save_output <- FALSE
  utils::write.csv(data, context$data_file, row.names = FALSE, na = "NA")
  old_seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
    } else assign(".Random.seed", old_seed, envir = .GlobalEnv)
  }, add = TRUE)
  suppressMessages(suppressWarnings(utils::capture.output({
    context$prepare_network_data(context)
    context$fit_network_model(context)
    context$summarize_network_topology(context)
    context$compute_node_metrics(context)
    context$assess_bootstrap_accuracy_and_stability(context)
  }, file = nullfile())))
  context$pairwise_differences <- if (bootstrap && context$n_boot >= 40L)
    context$pairwise_difference_table(context$boot_edges, c(context$eligible_indices, "edge")) else NULL
  context
}

psynet_reference_projection <- function(context) {
  fields <- c("node_names", "measurement_level", "input_data", "analysis_data",
              "transformed_data", "retained_rows", "node_diagnostics", "mardia_raw", "mardia_npn",
              "R", "K", "W", "network_summary", "edge_table", "variability_table",
              "n_nodes", "possible_edges", "n_active_edges", "n_comp", "centrality_table",
              "centrality_indices", "index_labels", "r2_apparent_exact", "eligible_indices",
              "bootstrap_indices", "edge_accuracy_table", "stability_curve", "cs_table",
              "pairwise_differences")
  stats::setNames(lapply(fields, function(name) context[[name]]), fields)
}

psynet_reference_cases <- function() {
  set.seed(481)
  n <- 108L
  z <- matrix(rnorm(n * 5L), nrow = n)
  continuous <- round(data.frame(A = z[, 1L], B = 0.7 * z[, 1L] + z[, 2L],
    C = -0.6 * z[, 2L] + z[, 3L], D = 0.8 * z[, 3L] + z[, 4L]), 7L)
  ordinal <- as.data.frame(lapply(continuous, function(x)
    c(0L, 2L, 5L, 9L)[as.integer(cut(x, quantile(x, 0:4 / 4), include.lowest = TRUE))]))
  incomplete <- continuous
  incomplete[c(2, 5, 9), 2L] <- NA
  incomplete[c(5, 17), 4L] <- NA
  incomplete[13, ] <- NA
  isolated <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1), D = c(-1, 1))
  config <- list(node_names = c("D", "B", "A", "C"), measurement_level = "continuous",
    estimation_method = "pcor", n_boot = 0L, compute_expected_influence = TRUE,
    compute_closeness = TRUE, compute_betweenness = TRUE, random_seed = 1234L)
  case <- function(data, changes = list()) list(data = data, settings = utils::modifyList(config, changes))
  list(
    pcor = case(continuous),
    lasso = case(continuous, list(estimation_method = "lasso")),
    ordinal = case(ordinal, list(measurement_level = "ordinal", estimation_method = "lasso")),
    npn = case(incomplete, list(use_npn = TRUE)),
    fiml = case(incomplete, list(missing_method = "fiml", estimation_method = "lasso")),
    fiml_complete = case(continuous, list(missing_method = "fiml")),
    stepwise = case(continuous, list(estimation_method = "ggmModSelect")),
    threshold = case(continuous, list(estimation_method = "lasso", theoretical_threshold = TRUE,
      n_lambda = 31L, lambda_min_ratio = 0.04, ebic_gamma = 0.25)),
    isolates = case(isolated, list(estimation_method = "lasso")),
    no_centrality = case(continuous, list(compute_strength = FALSE, compute_expected_influence = FALSE,
      compute_closeness = FALSE, compute_betweenness = FALSE)),
    boot40 = case(continuous, list(n_boot = 40L)),
    npn_boot12 = case(incomplete, list(use_npn = TRUE, n_boot = 12L)),
    ordinal_boot12 = case(ordinal, list(measurement_level = "ordinal", estimation_method = "lasso", n_boot = 12L))
  )
}

psynet_expect_same <- function(expected, observed, path = "result", tolerance = 1e-10) {
  if (is.null(expected) || is.null(observed)) {
    testthat::expect_identical(is.null(observed), is.null(expected), info = path)
    return(invisible(NULL))
  }
  if (is.list(expected) && !is.matrix(expected)) {
    testthat::expect_identical(names(observed), names(expected), info = path)
    testthat::expect_identical(length(observed), length(expected), info = path)
    if (is.data.frame(expected)) testthat::expect_identical(dim(observed), dim(expected), info = path)
    for (i in seq_along(expected)) psynet_expect_same(expected[[i]], observed[[i]],
      paste0(path, "/", names(expected)[i]), tolerance)
    return(invisible(NULL))
  }
  testthat::expect_identical(dim(observed), dim(expected), info = path)
  testthat::expect_identical(dimnames(observed), dimnames(expected), info = path)
  testthat::expect_identical(names(observed), names(expected), info = path)
  testthat::expect_identical(length(observed), length(expected), info = path)
  testthat::expect_identical(unname(is.na(observed)), unname(is.na(expected)), info = path)
  if (is.numeric(expected) && is.numeric(observed)) {
    testthat::expect_identical(unname(is.nan(observed)), unname(is.nan(expected)), info = path)
    testthat::expect_identical(unname(is.finite(observed)), unname(is.finite(expected)), info = path)
    finite <- is.finite(expected)
    testthat::expect_true(max(c(0, abs(expected[finite] - observed[finite]))) <= tolerance, info = path)
    nonfinite <- !finite & !is.na(expected)
    testthat::expect_true(all(observed[nonfinite] == expected[nonfinite]), info = path)
  } else testthat::expect_identical(as.character(observed), as.character(expected), info = path)
  invisible(NULL)
}

psynet_data_only <- function(x) {
  if (is.environment(x) || is.function(x) || is.language(x) || isS4(x) ||
      typeof(x) %in% c("externalptr", "weakref")) return(FALSE)
  attributes_ok <- is.null(attributes(x)) || all(vapply(attributes(x), psynet_data_only, logical(1)))
  attributes_ok && if (is.list(x)) all(vapply(x, psynet_data_only, logical(1))) else is.atomic(x) || is.null(x)
}
