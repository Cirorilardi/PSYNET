# ==============================================================================
# PSYNET: SHARED ANALYSIS KERNEL
# ==============================================================================

psynet_kernel_defaults <- function() {
  list(
    node_names = paste0("item", 1:7),
    measurement_level = "ordinal", missing_method = "listwise", use_npn = FALSE,
    estimation_method = "lasso", ebic_gamma = 0.50, n_lambda = 100L,
    lambda_min_ratio = 0.01, theoretical_threshold = FALSE,
    compute_degree_mean_weight = TRUE, compute_strength = TRUE,
    compute_expected_influence = FALSE, compute_closeness = FALSE,
    compute_betweenness = FALSE, compute_predictability = TRUE,
    show_predictability_rings = TRUE, n_boot = 1000L, n_core = 1L,
    random_seed = 1234L, csv_separator = ",", csv_decimal_mark = ".",
    missing_values = c("", "NA", "NaN")
  )
}

psynet_kernel_settings <- function(settings) {
  defaults <- psynet_kernel_defaults()
  defaults[names(settings)] <- settings
  defaults
}

psynet_kernel_merge <- function(state, values) {
  state[names(values)] <- values
  state
}

# Data preparation and descriptive diagnostics
psynet_kernel_prepare <- function(data, settings, diagnostics = TRUE) {
  settings <- psynet_kernel_settings(settings)
  input_data <- data
  node_names <- settings$node_names
  measurement_level <- settings$measurement_level
  missing_method <- settings$missing_method
  use_npn <- settings$use_npn
  estimation_method <- settings$estimation_method
  ebic_gamma <- settings$ebic_gamma
  n_lambda <- settings$n_lambda
  lambda_min_ratio <- settings$lambda_min_ratio
  n_boot <- settings$n_boot
  n_core <- settings$n_core

  stopifnot(
    all(node_names %in% names(input_data)), !anyDuplicated(names(input_data)),
    !anyDuplicated(node_names), length(node_names) >= 3L,
    measurement_level %in% c("continuous", "ordinal"), missing_method %in% c("listwise", "fiml"),
    estimation_method %in% c("lasso", "pcor", "ggmModSelect"),
    is.numeric(ebic_gamma), ebic_gamma >= 0, ebic_gamma <= 1,
    n_boot >= 0, n_boot == floor(n_boot), n_core >= 1, n_core == floor(n_core),
    n_lambda >= 2, n_lambda == floor(n_lambda), lambda_min_ratio > 0, lambda_min_ratio < 1
  )
  if (measurement_level == "ordinal" && missing_method == "fiml") {
    stop("Gaussian FIML is inappropriate for ordinal variables. Please set missing_method = 'listwise'.")
  }
  if (measurement_level == "ordinal" && use_npn) {
    stop("The nonparanormal transformation (NPN) applies to continuous variables, not ordinal items.")
  }
  if (use_npn && missing_method != "listwise") {
    stop("The nonparanormal transformation requires complete cases (missing_method = 'listwise').")
  }

  raw_nodes <- input_data[, node_names, drop = FALSE]
  if (!all(vapply(raw_nodes, is.numeric, logical(1))) || any(is.infinite(as.matrix(raw_nodes)))) {
    stop("Node columns must be numeric and free of infinite values. Check missing_values for text codes in the input file.")
  }

  retained_rows <- if (missing_method == "listwise") complete.cases(raw_nodes) else rowSums(!is.na(raw_nodes)) > 0
  analysis_data <- raw_nodes[retained_rows, , drop = FALSE]
  if (nrow(analysis_data) < ncol(analysis_data) + 2L) stop("Insufficient valid observations relative to the number of nodes.")

  distinct_values <- count_distinct(analysis_data)
  if (any(distinct_values < 2L)) {
    stop("Zero-variance (constant) nodes detected: ", paste(names(analysis_data)[distinct_values < 2L], collapse = ", "))
  }
  node_diagnostics <- mardia_raw <- NULL
  if (diagnostics) {
    node_diagnostics <- data.frame(
      Node = node_names,
      N_Observed = colSums(!is.na(analysis_data)),
      N_Missing_Input = colSums(is.na(raw_nodes)),
      Distinct_Values = distinct_values,
      Mean_Raw = vapply(analysis_data, mean, numeric(1), na.rm = TRUE),
      SD_Raw = vapply(analysis_data, sd, numeric(1), na.rm = TRUE),
      Median_Raw = vapply(analysis_data, median, numeric(1), na.rm = TRUE),
      IQR_Raw = vapply(analysis_data, IQR, numeric(1), na.rm = TRUE),
      Min_Raw = vapply(analysis_data, min, numeric(1), na.rm = TRUE),
      Max_Raw = vapply(analysis_data, max, numeric(1), na.rm = TRUE),
      Skewness_Raw = vapply(analysis_data, standardized_moment, numeric(1), moment_order = 3),
      Excess_Kurtosis_Raw = vapply(analysis_data, standardized_moment, numeric(1), moment_order = 4) - 3,
      Shapiro_p_Raw = vapply(analysis_data, function(x) {
        x <- x[!is.na(x)]
        if (measurement_level == "continuous" && length(x) >= 3 && length(x) <= 5000) shapiro.test(x)$p.value else NA_real_
      }, numeric(1))
    )

    mardia_raw <- if (measurement_level == "continuous") mardia_test(analysis_data) else
      data.frame(Note = "Mardia's multivariate normality test omitted for ordinal nodes")
  }
  list(raw_nodes = raw_nodes, analysis_data = analysis_data,
       retained_rows = retained_rows, node_diagnostics = node_diagnostics,
       mardia_raw = mardia_raw, n_original = nrow(input_data),
       n_analyzed = nrow(analysis_data), has_missing = anyNA(analysis_data))
}

psynet_kernel_data <- function(data, settings, transform = FALSE) {
  settings <- psynet_kernel_settings(settings)
  prepared <- psynet_kernel_prepare(data, settings, diagnostics = FALSE)
  transformed_data <- if (transform && settings$use_npn)
    npn_transform(prepared$analysis_data) else NULL
  psynet_kernel_merge(prepared, list(transformed_data = transformed_data))
}

count_distinct <- function(df) vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1))

standardized_moment <- function(x, moment_order) {
  centered_values <- x[is.finite(x)] - mean(x, na.rm = TRUE)
  mean(centered_values^moment_order) / mean(centered_values^2)^(moment_order / 2)
}

mardia_test <- function(X) {
  X <- as.matrix(X[complete.cases(X), , drop = FALSE])
  n <- nrow(X)
  p <- ncol(X)
  result <- data.frame(N_Complete = n, Mardia_Skew = NA_real_, Chi2_Skew = NA_real_,
                      df = p * (p + 1) * (p + 2) / 6, p_Skew = NA_real_,
                      Mardia_Kurt = NA_real_, Z_Kurt = NA_real_, p_Kurt = NA_real_)
  if (n <= p) return(result)
  Xc <- scale(X, center = TRUE, scale = FALSE)
  U <- tryCatch(chol(crossprod(Xc) / n), error = function(e) NULL)
  if (is.null(U)) return(result)
  Z <- t(forwardsolve(t(U), t(Xc)))
  result$Mardia_Skew <- sum(vapply(seq_len(p), function(j) {
    sum((crossprod(Z, Z * Z[, j]) / n)^2)
  }, numeric(1)))
  result$Chi2_Skew <- n * result$Mardia_Skew / 6
  result$p_Skew <- pchisq(result$Chi2_Skew, result$df, lower.tail = FALSE)
  result$Mardia_Kurt <- mean(rowSums(Z^2)^2)
  result$Z_Kurt <- (result$Mardia_Kurt - p * (p + 2)) / sqrt(8 * p * (p + 2) / n)
  result$p_Kurt <- 2 * pnorm(-abs(result$Z_Kurt))
  result
}

# Preprocessing is re-estimated by estimate_ggm() in every resample.
psynet_kernel_estimate <- function(analysis_data, settings) {
  settings <- psynet_kernel_settings(settings)
  measurement_level <- settings$measurement_level
  use_npn <- settings$use_npn
  missing_method <- settings$missing_method
  estimation_method <- settings$estimation_method
  ebic_gamma <- settings$ebic_gamma
  n_lambda <- settings$n_lambda
  lambda_min_ratio <- settings$lambda_min_ratio
  theoretical_threshold <- settings$theoretical_threshold
  random_seed <- settings$random_seed
  set.seed(random_seed)
  bootnet::estimateNetwork(
    data = analysis_data, fun = estimate_ggm,
    measurement_level = measurement_level, use_npn = use_npn,
    missing_method = missing_method, estimation_method = estimation_method,
    ebic_gamma = ebic_gamma, n_lambda = n_lambda, lambda_min_ratio = lambda_min_ratio,
    theoretical_threshold = theoretical_threshold, npn_function = npn_transform, verbose = FALSE
  )
}

psynet_kernel_fit <- function(prepared, settings, diagnostics = TRUE) {
  settings <- psynet_kernel_settings(settings)
  analysis_data <- prepared$analysis_data
  node_diagnostics <- prepared$node_diagnostics
  use_npn <- settings$use_npn
  estimated_network <- psynet_kernel_estimate(analysis_data, settings)
  transformed_data <- NULL
  mardia_npn <- NULL
  if (diagnostics && use_npn) {
    transformed_data <- npn_transform(analysis_data)
    node_diagnostics$Skewness_NPN <- vapply(transformed_data, standardized_moment, numeric(1), moment_order = 3)
    node_diagnostics$Excess_Kurtosis_NPN <- vapply(transformed_data, standardized_moment, numeric(1), moment_order = 4) - 3
    # Rank normalization uses the same observations. Report descriptive moments only.
    mardia_npn <- mardia_test(transformed_data)[c("N_Complete", "Mardia_Skew", "Mardia_Kurt")]
  }

  R <- estimated_network$results$correlation
  W <- estimated_network$graph
  K <- estimated_network$results$precision
  psynet_kernel_merge(prepared, list(
    estimated_network = estimated_network, transformed_data = transformed_data,
    node_diagnostics = node_diagnostics, mardia_npn = mardia_npn,
    R = R, W = W, K = K
  ))
}

estimate_ggm <- function(data, measurement_level, use_npn, missing_method, estimation_method,
                             ebic_gamma, n_lambda, lambda_min_ratio, theoretical_threshold = FALSE,
                             npn_function = npn_transform) {
  data <- as.data.frame(data)
  original_names <- names(data)
  names(data) <- paste0("V", seq_along(data))
  if (nrow(data) < ncol(data) + 2L ||
      any(vapply(data, function(x) length(unique(x[!is.na(x)])) < 2L, logical(1)))) {
    stop("Subsample too small or zero-variance node encountered during estimation/resampling.")
  }

# Step 1: Rank-based nonparanormal transformation 

  if (use_npn) data <- npn_function(data)

# Step 2: Marginal zero-order correlation matrix (R)
# - Ordinal scale: Polychoric correlations via lavaan (assumes continuous Gaussian liabilities).
# - Continuous + FIML: Saturated ML covariance converted to correlation matrix (plug-in EBIC).
# - Continuous + Complete cases: Standard Pearson product-moment correlation matrix.

  if (measurement_level == "ordinal") {
    data[] <- lapply(data, ordered)
    R <- lavaan::lavCor(data, ordered = names(data), output = "cor")
  } else if (missing_method == "fiml" && anyNA(data)) {
    if (any(crossprod(!is.na(as.matrix(data)) * 1L) == 0)) {
      stop("FIML estimation failed: at least one pair of nodes shares zero joint observations.")
    }
    fit_fiml <- lavaan::lavCor(as.data.frame(scale(data)), missing = "fiml", estimator = "ML",
                               meanstructure = TRUE, se = "none", test = "none", output = "fit")
    if (!isTRUE(lavaan::lavInspect(fit_fiml, "converged"))) stop("FIML estimation did not converge.")
    R <- cov2cor(lavaan::lavInspect(fit_fiml, "cov.ov"))
  } else {
    R <- cor(data)
  }

# Step 3: Require a numerically invertible positive-definite correlation matrix.

  R <- as.matrix(R)
  if (any(!is.finite(R))) stop("Correlation matrix R contains non-finite values.")
  min_eigen_R <- min(eigen(R, symmetric = TRUE, only.values = TRUE)$values)
  if (min_eigen_R <= 1e-8) stop("Correlation matrix R is indefinite, singular or numerically near-singular (minimum eigenvalue <= 1e-8).")
  dimnames(R) <- list(original_names, original_names)

# Step 4: Precision matrix (K) and partial correlation network (W) estimation

  n <- nrow(data)
  lambda <- lambda_ratio <- ebic <- NA_real_
  lambda_at_minimum <- NA

  if (estimation_method == "pcor" || all(R[upper.tri(R)] == 0)) {
    # Unregularized GGM via Cholesky inversion of R
    K <- chol2inv(chol(R))
  } else if (estimation_method == "lasso") {
    # L1-regularized GGM via EBICglasso
    fit <- qgraph::EBICglasso(R, n, gamma = ebic_gamma, nlambda = n_lambda,
                            lambda.min.ratio = lambda_min_ratio, returnAllResults = TRUE,
                            refit = FALSE, threshold = theoretical_threshold, verbose = FALSE)
    idx <- which.min(fit$ebic)
    K <- fit$optwi
    lambda <- fit$lambda[idx]
    lambda_ratio <- lambda / max(fit$lambda)
    ebic <- fit$ebic[idx]
    lambda_at_minimum <- lambda == min(fit$lambda)
  } else {

# Stepwise unregularized model selection minimizing EBIC (ggmModSelect)
# Rescales normalized precision P to match diag(K^-1) = diag(R) without a second fit.

    fit <- qgraph::ggmModSelect(R, n, gamma = ebic_gamma, criterion = "ebic", verbose = FALSE)
    P <- diag(ncol(R)) - fit$graph
    d <- sqrt(diag(chol2inv(chol(P))) / diag(R))
    K <- P * tcrossprod(d)
    ebic <- fit$criterion
  }

# Enforce exact upper-triangular symmetry (matching qgraph::wi2net convention)

  K[lower.tri(K)] <- t(K)[lower.tri(K)]
  if (inherits(try(chol(K), silent = TRUE), "try-error")) stop("Precision matrix K is not positive definite.")
  dimnames(K) <- list(original_names, original_names)

  W <- -cov2cor(K)
  diag(W) <- 0
  W[lower.tri(W)] <- t(W)[lower.tri(W)]

  list(graph = W, results = list(correlation = R, precision = K,
       gamma = if (estimation_method == "pcor") NA_real_ else ebic_gamma,
       lambda = lambda, lambda_ratio = lambda_ratio, lambda_at_minimum = lambda_at_minimum,
       EBIC = ebic, min_eigen_R = min_eigen_R))
}

# Map empirical ranks (averaging ties) to normal quantiles and scale to unit SD.
# The rank mapping preserves ties. Gaussian marginals and joint normality are
# not guaranteed. This is the shrinkage form of the nonparanormal transformation.
npn_transform <- function(df) {
  as.data.frame(lapply(df, function(x) {
    z <- qnorm(rank(x, ties.method = "average") / (length(x) + 1))
    z / sd(z)
  }))
}

# Global topology and regularization sensitivity
psynet_kernel_topology <- function(fitted, settings) {
  settings <- psynet_kernel_settings(settings)
  input_data <- fitted$raw_nodes
  analysis_data <- fitted$analysis_data
  retained_rows <- fitted$retained_rows
  estimated_network <- fitted$estimated_network
  R <- fitted$R
  W <- fitted$W
  node_names <- settings$node_names
  measurement_level <- settings$measurement_level
  use_npn <- settings$use_npn
  missing_method <- settings$missing_method
  estimation_method <- settings$estimation_method
  ebic_gamma <- settings$ebic_gamma
  n_lambda <- settings$n_lambda
  lambda_min_ratio <- settings$lambda_min_ratio
  theoretical_threshold <- settings$theoretical_threshold
  edge_weights <- W[upper.tri(W)]
  nonzero_weights <- edge_weights[edge_weights != 0]
  n_nodes <- ncol(W)
  possible_edges <- n_nodes * (n_nodes - 1L) / 2L
  n_active_edges <- length(nonzero_weights)
  topology <- igraph::graph_from_adjacency_matrix(W != 0, mode = "undirected")
  n_comp <- igraph::components(topology)$no

  network_summary <- data.frame(
    N_Input = nrow(input_data),
    N_Analyzed = nrow(analysis_data),
    N_Excluded = sum(!retained_rows),
    Percent_Excluded = 100 * mean(!retained_rows),  # Percentage of all input rows.
    N_Nodes = n_nodes,
    Possible_Edges = possible_edges,
    Nonzero_Edges = n_active_edges,
    Positive_Edges = sum(nonzero_weights > 0),
    Negative_Edges = sum(nonzero_weights < 0),
    Density = n_active_edges / possible_edges,
    Sparsity = 1 - (n_active_edges / possible_edges),
    Mean_Signed_Weight = mean(edge_weights),
    Global_Mean_Weight = mean(abs(edge_weights)),   # Mean absolute weight across all possible edges
    Mean_Active_Weight = if (n_active_edges > 0) mean(abs(nonzero_weights)) else NA_real_,
    Min_Active_Edge = if (n_active_edges > 0) min(nonzero_weights) else NA_real_,
    Max_Active_Edge = if (n_active_edges > 0) max(nonzero_weights) else NA_real_,
    Connected_Components = n_comp,
    Connected_Network = (n_comp == 1L),
    Min_Eigenvalue_R = estimated_network$results$min_eigen_R,
    Measurement_Level = measurement_level,
    NPN_Transformation = use_npn,
    Missing_Method = missing_method,
    Estimator = estimation_method,
    Gamma_EBIC = estimated_network$results$gamma,
    Lambda_Selected = estimated_network$results$lambda,
    Lambda_Ratio = estimated_network$results$lambda_ratio,
    LASSO_Theoretical_Threshold = theoretical_threshold,
    Lambda_At_Minimum = estimated_network$results$lambda_at_minimum,
    EBIC_Value = estimated_network$results$EBIC
  )


  node_pairs <- which(upper.tri(W), arr.ind = TRUE)
  edge_table <- data.frame(
    Node_1 = node_names[node_pairs[, 1]],
    Node_2 = node_names[node_pairs[, 2]],
    Cor_Zero_R = R[upper.tri(R)],
    Edge_Weight_W = W[upper.tri(W)]
  )
  edge_table$Sign_Reversal <- with(edge_table, Cor_Zero_R * Edge_Weight_W < 0)

  for (g in c(0, 0.25, 0.50)) {
    M <- if (all(R[upper.tri(R)] == 0) || (estimation_method == "lasso" && ebic_gamma == g)) W else
      qgraph::EBICglasso(R, nrow(analysis_data), gamma = g, nlambda = n_lambda,
                        lambda.min.ratio = lambda_min_ratio, refit = FALSE,
                        threshold = theoretical_threshold, verbose = FALSE)
    edge_table[[paste0("LASSO_gamma_", g)]] <- M[upper.tri(M)]
  }
  W_unreg <- if (estimation_method == "pcor") W else -cov2cor(chol2inv(chol(R)))
  edge_table$Unregularized_Partial_Correlation <- W_unreg[upper.tri(W_unreg)]
  edge_table <- edge_table[order(-abs(edge_table$Edge_Weight_W)), ]

  psynet_kernel_merge(fitted, list(
    network_summary = network_summary, edge_table = edge_table,
    n_nodes = n_nodes, possible_edges = possible_edges,
    n_active_edges = n_active_edges, n_comp = n_comp
  ))
}

psynet_kernel_core <- function(data, settings, progress = NULL) {
  settings <- psynet_kernel_settings(settings)
  if (!is.null(progress)) progress("Checking data and assumptions", "Validating variables and missingness", 15L)
  prepared <- psynet_kernel_prepare(data, settings)
  if (!is.null(progress)) progress("Estimating Gaussian graphical model", "Computing correlation and precision matrices", 55L)
  fitted <- psynet_kernel_fit(prepared, settings)
  if (!is.null(progress)) progress("Summarizing topology and sensitivity", "Evaluating density and regularization path", 85L)
  core <- psynet_kernel_merge(settings, psynet_kernel_topology(fitted, settings))
  node_strength <- rowSums(abs(core$W))
  node_sd <- core$node_diagnostics$SD_Raw
  core$variability_table <- data.frame(
    N_Nodes = core$n_nodes,
    Pearson_r_SD_Str = correlate_sd_strength("pearson", node_sd, node_strength),
    Spearman_rho = correlate_sd_strength("spearman", node_sd, node_strength)
  )
  core
}

# Node metrics and apparent predictability
psynet_kernel_metrics <- function(core, settings) {
  settings <- psynet_kernel_settings(settings)
  node_names <- core$node_names
  measurement_level <- core$measurement_level
  R <- core$R
  W <- core$W
  K <- core$K
  n_nodes <- core$n_nodes
  n_comp <- core$n_comp
  node_diagnostics <- core$node_diagnostics
  compute_degree_mean_weight <- settings$compute_degree_mean_weight
  compute_strength <- settings$compute_strength
  compute_expected_influence <- settings$compute_expected_influence
  compute_closeness <- settings$compute_closeness
  compute_betweenness <- settings$compute_betweenness
  compute_predictability <- settings$compute_predictability
  centrality_table <- data.frame(Node = node_names)
  node_strength <- rowSums(abs(W))

  if (compute_degree_mean_weight) {
    degree <- rowSums(W != 0)
    centrality_table$Degree <- degree
    centrality_table$Node_Mean_Weight <- ifelse(degree > 0, node_strength / degree, NA_real_)
  }
  if (compute_closeness && n_comp > 1L) {
    message("Closeness omitted because the observed network is disconnected (>1 component).")
    compute_closeness <- FALSE
  }

  centrality_indices <- list(
    strength = if (compute_strength) node_strength,
    expectedInfluence = if (compute_expected_influence) rowSums(W)
  )
  if (compute_closeness || compute_betweenness) {
    path_centrality <- if (any(W != 0)) qgraph::centrality(W, all.shortest.paths = FALSE) else
      list(Betweenness = rep(0, n_nodes))
    if (compute_closeness) centrality_indices$closeness <- path_centrality$Closeness
    if (compute_betweenness) centrality_indices$betweenness <- path_centrality$Betweenness
  }

  centrality_indices <- Filter(Negate(is.null), centrality_indices)
  index_labels <- c(strength = "Strength", expectedInfluence = "ExpectedInf",
                 closeness = "Closeness", betweenness = "Betweenness")
  for (m in names(centrality_indices)) {
    centrality_table[[paste0(index_labels[m], "_Raw")]] <- centrality_indices[[m]]
    centrality_table[[paste0(index_labels[m], "_Z")]] <- z_safe(centrality_indices[[m]])
  }

  r2_apparent_exact <- rep(NA_real_, n_nodes)
  if (compute_predictability) {
    if (measurement_level == "continuous") {
      E <- sweep(K, 1, diag(K), "/")
      r2_apparent_exact <- 1 - rowSums((E %*% R) * E)
    }
    centrality_table$R2_Apparent_Exact <- r2_apparent_exact
  }


  node_sd <- node_diagnostics$SD_Raw
  variability_table <- data.frame(
    N_Nodes = n_nodes, Pearson_r_SD_Str = correlate_sd_strength("pearson", node_sd, node_strength), Spearman_rho = correlate_sd_strength("spearman", node_sd, node_strength)
  )

  list(centrality_table = centrality_table, centrality_indices = centrality_indices,
       index_labels = index_labels, r2_apparent_exact = r2_apparent_exact,
       variability_table = variability_table,
       effective_compute_closeness = compute_closeness)
}

z_safe <- function(x) {
  s <- sd(x)
  if (is.finite(s) && s > 1e-8) as.numeric(scale(x)) else rep(NA_real_, length(x))
}

correlate_sd_strength <- function(method, node_sd, node_strength) {
  if (sd(node_sd) > 1e-8 && sd(node_strength) > 1e-8)
    cor(node_sd, node_strength, method = method) else NA_real_
}

# Nonparametric accuracy and case-dropping stability
psynet_kernel_bootstrap <- function(state, settings) {
  settings <- psynet_kernel_settings(settings)
  centrality_indices <- state$centrality_indices
  n_nodes <- state$n_nodes
  analysis_data <- state$analysis_data
  estimated_network <- state$estimated_network
  node_names <- state$node_names
  possible_edges <- state$possible_edges
  W <- state$W
  n_boot <- settings$n_boot
  n_core <- settings$n_core
  random_seed <- settings$random_seed
  # The nonparametric bootstrap resamples independent rows with replacement.
  # Percentile intervals describe edge precision. 
  # The pairwise difference plots use unadjusted exploratory tests.
  # The case-dropping bootstrap subsamples rows without replacement. On the tested
  # grid, CS is the largest drop fraction for which the estimated probability of a
  # Pearson correlation above 0.70 with the full-sample centrality profile exceeds
  # 0.95. The 0.25 and 0.50 benchmarks are interpretive guidelines.

  bootstrap_indices <- names(centrality_indices)
  eligible_indices <- bootstrap_indices[vapply(centrality_indices, function(x) {
    s <- sd(x)
    is.finite(s) && s > 1e-8
  }, logical(1))]

  boot_edges <- boot_centrality <- edge_accuracy_table <- stability_curve <- NULL
  cs_values <- setNames(rep(NA_real_, length(bootstrap_indices)), bootstrap_indices)
  case_max_grid <- min(0.75, 1 - (n_nodes + 2L) / nrow(analysis_data))
  observed_max_drop <- NA_real_

  if (n_boot > 0L) {
    set.seed(random_seed)
    boot_edges <- run_bootnet(
      estimated_network, type = "nonparametric", n_boot = n_boot, n_core = n_core,
      statistics = c("edge", eligible_indices),
      computeCentrality = length(eligible_indices) > 0L
    )
    b <- as.data.frame(summary(boot_edges, statistics = "edge"))

    pos <- cbind(match(b$node1, node_names), match(b$node2, node_names))
    stopifnot(nrow(b) == possible_edges, !anyNA(pos), all(pos[, 1] != pos[, 2]),
              !anyDuplicated(pmin(pos[, 1], pos[, 2]) + n_nodes * pmax(pos[, 1], pos[, 2])),
              max(abs(b$sample - W[pos])) < 1e-7)

    edge_accuracy_table <- data.frame(
      Node_1 = b$node1, Node_2 = b$node2, Estimate = b$sample,
      Bootstrap_Mean = b$mean, SD_Boot = b$sd, CI95_Lower = b$q2.5, CI95_Upper = b$q97.5,
      Prop_Zero_Bootnet = b$prop0
    )

    if (length(eligible_indices) && case_max_grid >= 0.15) {
      set.seed(random_seed + 1L)
      boot_centrality <- run_bootnet(
        estimated_network, type = "case", n_boot = n_boot, n_core = n_core,
        statistics = eligible_indices, caseMin = 0.05, caseMax = case_max_grid,
        caseN = 10
      )
      stability_curve <- stability_by_drop(boot_centrality)
      for (m in eligible_indices) {
        passes <- stability_curve$Metric == m & stability_curve$P_Above > 0.95
        cs_values[m] <- max(c(0, stability_curve$Drop[passes]), na.rm = TRUE)
      }
      observed_max_drop <- max(stability_curve$Drop)
    }
  }

  cs_table <- if (length(bootstrap_indices)) {
    data.frame(Metric = bootstrap_indices, CS_cor070 = unname(cs_values),
               Max_Grid_Drop = observed_max_drop,
               At_Grid_Limit = abs(cs_values - observed_max_drop) < 1e-8)
  } else data.frame(Note = "No centrality metric selected")

  psynet_kernel_merge(state, list(
    bootstrap_indices = bootstrap_indices, eligible_indices = eligible_indices,
    boot_edges = boot_edges, boot_centrality = boot_centrality,
    edge_accuracy_table = edge_accuracy_table, stability_curve = stability_curve,
    cs_values = cs_values, case_max_grid = case_max_grid,
    observed_max_drop = observed_max_drop, cs_table = cs_table
  ))
}

run_bootnet <- function(network, type, n_boot, n_core, ...) {
  label <- switch(type, nonparametric = "Nonparametric edge bootstrap",
                  case = "Case-dropping centrality bootstrap")
  message("\n", label, " (", n_boot, " resamples)")
  previous <- pbapply::pboptions(type = "txt", style = 3, char = "=")
  on.exit(pbapply::pboptions(previous), add = TRUE)
  withCallingHandlers(
    bootnet::bootnet(network, type = type, nBoots = n_boot, nCores = n_core, ..., verbose = TRUE),
    message = function(m) {
      if (startsWith(conditionMessage(m), "Note: Network with lowest lambda selected"))
        invokeRestart("muffleMessage")
    }
  )
}

stability_by_drop <- function(boot) {
  profile_cor <- function(x, y) {
    if (any(is.infinite(x)) || any(is.infinite(y)) ||
        sum(!is.na(x)) < 2L || sum(!is.na(y)) < 2L) return(NA_real_)
    if (sd(x, na.rm = TRUE) == 0 || sd(y, na.rm = TRUE) == 0) return(0)
    cor(x, y)
  }
  sample <- boot$sampleTable[c("type", "id", "value")]
  names(sample)[3L] <- "original"
  rows <- dplyr::left_join(boot$bootTable, sample, by = c("type", "id"))
  draws <- dplyr::summarise(dplyr::group_by(rows, type, nPerson, name),
                            r = profile_cor(value, original), .groups = "drop")
  dplyr::summarise(dplyr::group_by(draws, Metric = type, nPerson),
                   Drop = 1 - dplyr::first(nPerson) / boot$sample$nPerson,
                   Mean = mean(r, na.rm = TRUE),
                   Lower = quantile(r, 0.025, na.rm = TRUE, type = 6, names = FALSE),
                   Upper = quantile(r, 0.975, na.rm = TRUE, type = 6, names = FALSE),
                   P_Above = mean(r > 0.70, na.rm = TRUE), .groups = "drop")
}

# Figure objects are transient and are never required for numerical estimation.
psynet_kernel_figures <- function(state, create_plots = TRUE,
                                 compute_contrasts = TRUE) {
  boot_edges <- state$boot_edges
  n_boot <- state$n_boot
  eligible_indices <- state$eligible_indices
  stability_curve <- state$stability_curve
  pairwise_differences <- NULL
  bootstrap_plots <- list()
  if (!is.null(boot_edges)) {
    if (create_plots) {
      bootstrap_plots$edges <- plot(boot_edges, statistics = "edge", labels = TRUE,
                                    order = "sample", CIstyle = "quantiles")
    }
    if (n_boot >= 40L && compute_contrasts) {
      pairwise_differences <- pairwise_difference_table(boot_edges, c(eligible_indices, "edge"))
      if (create_plots) for (m in intersect(c("edge", eligible_indices), pairwise_differences$Metric)) {
        rows <- pairwise_differences[pairwise_differences$Metric == m, ]
        name <- if (m == "edge") "edge_differences" else m
        bootstrap_plots[[name]] <- plot_pairwise_differences(rows, boot_edges$sampleTable, boot_edges$sample)
      }
    }
    if (create_plots && !is.null(stability_curve)) {
      bootstrap_plots$stability <- ggplot2::ggplot(
        stability_curve, ggplot2::aes(100 * (1 - Drop), Mean, colour = Metric, fill = Metric)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = Lower, ymax = Upper), alpha = 0.15, colour = NA) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
        ggplot2::geom_line() + ggplot2::geom_point() +
        ggplot2::scale_x_reverse(labels = function(x) paste0(x, "%")) +
        ggplot2::coord_cartesian(ylim = c(-1, 1)) + ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top") +
        ggplot2::labs(x = "Cases retained", y = "Mean correlation with the full-sample profile",
                      caption = "Bands span the central 95% of replicate correlations. Flat profiles count as zero.")
    }
  }

  psynet_kernel_merge(state, list(
    pairwise_differences = pairwise_differences, bootstrap_plots = bootstrap_plots
  ))
}

# Paired percentiles are pointwise and unadjusted for multiple comparisons.
pairwise_difference_table <- function(boot, metrics) {
  draws <- unique(boot$bootTable$name)
  tables <- lapply(metrics, function(metric) {
    observed <- boot$sampleTable[boot$sampleTable$type == metric, ]
    if (metric == "edge") observed <- observed[observed$value != 0, ]
    if (nrow(observed) < 2L) return(NULL)
    observed <- observed[order(observed$value, decreasing = TRUE), ]
    ids <- as.character(observed$id)

    rows <- boot$bootTable[boot$bootTable$type == metric & boot$bootTable$id %in% ids, ]
    index <- cbind(match(rows$name, draws), match(rows$id, ids))
    stopifnot(!anyNA(ids), !anyDuplicated(ids), !anyNA(index), !anyDuplicated(index, MARGIN = 1L))
    values <- matrix(NA_real_, nrow = length(draws), ncol = length(ids))
    values[index] <- rows$value

    pairs <- utils::combn(seq_along(ids), 2L)
    a <- pairs[1L, ]
    b <- pairs[2L, ]
    limits <- vapply(seq_along(a), function(i) {
      difference <- values[, a[i]] - values[, b[i]]
      if (any(!is.finite(difference))) return(c(NA_real_, NA_real_))
      stats::quantile(difference, c(0.025, 0.975), type = 6, names = FALSE)
    }, numeric(2L))
    data.frame(Metric = metric, Item_A = ids[a], Item_B = ids[b],
               Difference_A_minus_B = observed$value[a] - observed$value[b],
               CI95_Lower = limits[1L, ], CI95_Upper = limits[2L, ],
               CI_Excludes_Zero = limits[1L, ] > 0 | limits[2L, ] < 0)
  })
  do.call(rbind, tables)
}

plot_pairwise_differences <- function(contrasts, observed, sample_network) {
  metric <- contrasts$Metric[1L]
  observed <- observed[observed$type == metric & observed$id %in% c(contrasts$Item_A, contrasts$Item_B), ]
  observed <- observed[order(observed$value), ]
  ids <- as.character(observed$id)
  cells <- data.frame(
    x = factor(c(contrasts$Item_A, contrasts$Item_B), levels = ids),
    y = factor(c(contrasts$Item_B, contrasts$Item_A), levels = ids),
    excludes_zero = rep(contrasts$CI_Excludes_Zero, 2L)
  )
  cells$interval <- factor(cells$excludes_zero, levels = c(FALSE, TRUE, NA), exclude = NULL,
                           labels = c("Includes zero", "Excludes zero", "Unavailable"))
  diagonal <- data.frame(id = factor(ids, levels = ids), value = observed$value)
  diagonal_fill <- "white"
  if (metric == "edge") {
    graph <- plot(sample_network, DoNotPlot = TRUE)
    edge_ids <- paste(sample_network$labels[graph$Edgelist$from],
                      sample_network$labels[graph$Edgelist$to], sep = "--")
    diagonal_fill <- graph$graphAttributes$Edges$color[match(ids, edge_ids)]
    diagonal_fill[is.na(diagonal_fill)] <- "white"
  }
  title <- switch(metric, edge = "Edge weights", expectedInfluence = "Expected influence", tools::toTitleCase(metric))
  p <- ggplot2::ggplot(cells, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = interval), colour = "white") +
    ggplot2::geom_tile(data = diagonal, ggplot2::aes(id, id), fill = diagonal_fill, colour = "white") +
    ggplot2::scale_fill_manual(name = "Pointwise 95% interval",
                               values = c("Excludes zero" = "black", "Includes zero" = "lightgray", "Unavailable" = "#D89039")) +
    ggplot2::coord_fixed() + ggplot2::labs(x = NULL, y = NULL, title = title) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1), legend.position = "bottom")
  if (metric != "edge") p <- p + ggplot2::geom_text(data = diagonal, ggplot2::aes(id, id, label = signif(value, 2)))
  p
}

psynet_kernel_network_arguments <- function(W, node_names, n_active_edges,
    measurement_level, estimation_method, ebic_gamma, compute_predictability,
    show_predictability_rings, r2_apparent_exact) {
  draw_rings <- compute_predictability && show_predictability_rings &&
    measurement_level == "continuous" && all(!is.na(r2_apparent_exact))
  ring_values <- if (draw_rings) pmin(1, pmax(0, r2_apparent_exact)) else NULL

  network_title <- switch(estimation_method,
    "lasso" = paste0("GGM Network (EBICglasso, gamma = ", ebic_gamma, ")"),
    "pcor" = "Unregularized Partial Correlation Network (PCOR)",
    "ggmModSelect" = paste0("Stepwise GGM Network (ggmModSelect, gamma = ", ebic_gamma, ")")
  )
  list(
    W, layout = if (n_active_edges) "spring" else "circle", labels = node_names,
    theme = "colorblind", maximum = max(abs(W), 0.40), vsize = 7, esize = 12,
    edge.labels = TRUE, edge.label.cex = 0.75,
    pie = ring_values, title = network_title
  )
}

plot_network_results <- function(state) {
  analysis_data <- state$analysis_data
  use_npn <- state$use_npn
  transformed_data <- state$transformed_data
  random_seed <- state$random_seed
  compute_predictability <- state$compute_predictability
  show_predictability_rings <- state$show_predictability_rings
  measurement_level <- state$measurement_level
  r2_apparent_exact <- state$r2_apparent_exact
  estimation_method <- state$estimation_method
  ebic_gamma <- state$ebic_gamma
  W <- state$W
  n_active_edges <- state$n_active_edges
  node_names <- state$node_names
  centrality_indices <- state$centrality_indices
  index_labels <- state$index_labels
  centrality_table <- state$centrality_table
  bootstrap_plots <- state$bootstrap_plots

  # Marginal variable distributions

  plot_distributions(analysis_data, "Variable Distributions: Raw Data", measurement_level)
  if (use_npn) plot_distributions(transformed_data, "Variable Distributions: Non-Paranormal Transformed Data", measurement_level)

  # Main Network Plot (Fruchterman-Reingold layout + Predictability rings)

  set.seed(random_seed)
  arguments <- psynet_kernel_network_arguments(
    W, node_names, n_active_edges, measurement_level, estimation_method,
    ebic_gamma, compute_predictability, show_predictability_rings, r2_apparent_exact
  )
  do.call(qgraph::qgraph, arguments)

  # Centrality Profiles (Raw and Standardized z-scores)

  for (score_scale in if (length(centrality_indices)) c("Raw", "Z")) {
    plot_data <- do.call(rbind, lapply(names(centrality_indices), function(m) {
      data.frame(Node = factor(node_names, levels = node_names), Metric = if (m == "expectedInfluence") "Expected influence" else unname(index_labels[m]),
                 Value = centrality_table[[paste0(index_labels[m], "_", score_scale)]])
    }))
    if (any(is.finite(plot_data$Value))) print(
      ggplot2::ggplot(plot_data, ggplot2::aes(Value, Node)) +
        ggplot2::geom_path(ggplot2::aes(group = 1), colour = "grey45", linewidth = 0.8, na.rm = TRUE) +
        ggplot2::geom_point(size = 2.5, na.rm = TRUE) +
        ggplot2::facet_wrap(~ Metric, scales = if (score_scale == "Z") "fixed" else "free_x") +
        ggplot2::labs(x = if (score_scale == "Z") "Standardized z-score" else "Raw Centrality Value", y = NULL) +
        ggplot2::theme_bw()
    )
  }

  # Pre-computed Bootstrap Accuracy, Difference & Stability Plots

  for (plot_object in bootstrap_plots) print(plot_object)
}

plot_distributions <- function(df, plot_title, measurement_level) {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  nc <- ceiling(sqrt(ncol(df)))
  nr <- ceiling(ncol(df) / nc)
  par(mfrow = c(nr, nc), mar = c(3, 3, 2, 1), oma = c(0, 0, 2, 0))
  for (nm in names(df)) {
    x <- as.numeric(df[[nm]][!is.na(df[[nm]])])
    if (measurement_level == "ordinal") {
      barplot(table(x), main = nm, ylab = "Frequency", col = "grey40")
      next
    }
    hist(x, freq = FALSE, col = "grey40", border = "white", main = nm, xlab = "", ylab = "Density")
    if (length(unique(x)) > 2) lines(density(x), col = "firebrick", lwd = 1.8)
  }
  mtext(plot_title, outer = TRUE, cex = 1.2, font = 2)
}

psynet_kernel_worksheets <- function(state) {
  network_summary <- state$network_summary
  node_diagnostics <- state$node_diagnostics
  mardia_raw <- state$mardia_raw
  centrality_table <- state$centrality_table
  variability_table <- state$variability_table
  cs_table <- state$cs_table
  edge_table <- state$edge_table
  node_names <- state$node_names
  R <- state$R
  W <- state$W
  K <- state$K
  mardia_npn <- state$mardia_npn
  edge_accuracy_table <- state$edge_accuracy_table
  pairwise_differences <- state$pairwise_differences
  worksheets <- list(
    "1_Network_Summary" = network_summary,
    "2_Node_Diagnostics" = node_diagnostics,
    "3_Mardia_Raw" = mardia_raw,
    "4_Node_Metrics" = centrality_table,
    "5_Differential_Variability" = variability_table,
    "6_Centrality_Stability" = cs_table,
    "7_Edges_and_Sensitivity" = edge_table,
    "8_Correlation_R" = data.frame(Node = node_names, R, check.names = FALSE),
    "9_Partial_Correlations_W" = data.frame(Node = node_names, W, check.names = FALSE),
    "10_Precision_K" = data.frame(Node = node_names, K, check.names = FALSE)
  )
  if (!is.null(mardia_npn)) {
    worksheets[["3B_Mardia_NPN_Descriptive"]] <- mardia_npn
  }
  if (!is.null(edge_accuracy_table)) worksheets[["11_Edge_Accuracy"]] <- edge_accuracy_table
  if (!is.null(pairwise_differences)) worksheets[["12_Pairwise_Differences"]] <- pairwise_differences
  worksheets
}

psynet_kernel_analysis <- function(data, settings, progress = NULL,
                                   prepare_figures = TRUE) {
  settings <- psynet_kernel_settings(settings)
  stage <- function(label) if (!is.null(progress)) progress(label)
  stage("Checking data and assumptions")
  prepared <- psynet_kernel_prepare(data, settings)
  stage("Estimating the network")
  fitted <- psynet_kernel_fit(prepared, settings)
  stage("Summarizing topology and sensitivity")
  state <- psynet_kernel_merge(settings, psynet_kernel_topology(fitted, settings))
  stage("Computing node metrics")
  state <- psynet_kernel_merge(state, psynet_kernel_metrics(state, settings))
  state$compute_closeness <- state$effective_compute_closeness
  stage("Bootstrapping accuracy and stability")
  state <- psynet_kernel_bootstrap(state, settings)
  stage("Preparing figures and contrasts")
  state <- psynet_kernel_figures(state, create_plots = prepare_figures)
  stage("Collecting tables and results")
  state$worksheets <- psynet_kernel_worksheets(state)
  state
}
