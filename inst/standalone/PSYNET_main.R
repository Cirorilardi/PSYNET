# ==============================================================================
# PSYNET: PSYCHOMETRIC NETWORK ANALYSIS
# ==============================================================================

# Methodological & Theoretical Framework:

# - Borsboom, D., et al. (2021). Network analysis of multivariate data in
#   psychological science. Nature Reviews Methods Primers, 1, 58.
# - Bringmann, L. F., et al. (2019). What do centrality measures measure in
#   psychological networks? Journal of Abnormal Psychology, 128(8), 892-903.
# - Burger, J., et al. (2023). Reporting standards for psychological network
#   analyses in cross-sectional data. Psychological Methods, 28(4), 806-824.
# - Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological
#   networks and their accuracy: A tutorial paper. Behavior Research Methods,
#   50, 195-212.
# - Haslbeck, J. M. B., & Waldorp, L. J. (2018). How well do network models
#   predict observations? On the importance of predictability in network models.
#   Behavior Research Methods, 50, 853-861.
# - Tosi, G., & Romano, D. (2026). Estimating and interpreting psychometric
#   networks in neuropsychology: A tutorial with conceptual extensions.
#   Journal of Neuropsychology. https://doi.org/10.1111/jnp.70076
# - Williams, D. R., & Rast, P. (2020). Back to the basics: Rethinking partial
#   correlation network methodology. British Journal of Mathematical and
#   Statistical Psychology, 73(2), 187-212.

# ==============================================================================
# 0. OUTPUT DIRECTORY
# =============================================================================

get_script_directory <- function() {
  
# 1. Check if invoked via source()
  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)$ofile
    if (!is.null(f) && nzchar(f)) return(dirname(normalizePath(f, winslash = "/")))
  }
  
# 2. Check if invoked via command-line Rscript
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/")))
  }
  
# 3. Check if executed interactively inside RStudio
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getActiveDocumentContext()$path
    if (!is.null(p) && nzchar(p)) return(dirname(normalizePath(p, winslash = "/")))
  }
  
# 4. Fallback to current working directory if the script is unsaved
  normalizePath(getwd(), winslash = "/")
}

script_directory <- get_script_directory()
source(file.path(script_directory, "PSYNET_functions.R"), local = TRUE)

# ==============================================================================
# 1. CONTROL PANEL (ANALYTICAL SETTINGS & HYPERPARAMETERS)
# ==============================================================================

# --- A. Data Import & Node Selection ---

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) > 1L) stop("Supply one input file path.")
data_file <- if (length(arguments)) arguments[1L] else NULL  # NULL opens a file chooser.
node_names <- paste0("item", 1:7)
csv_separator <- ","
csv_decimal_mark <- "."
missing_values <- c("", "NA", "NaN")  

# --- B. Variable Type & Missing Data ---

measurement_level <- "ordinal"      # "continuous" or "ordinal"
missing_method <- "listwise"        # "listwise" or "fiml" (2-stage, continuous only)
use_npn <- FALSE                    # Recompute normal scores in each bootstrap sample.

# --- C. Gaussian Graphical Model (GGM) Estimation & Regularization ---

# In finite samples, unregularized partial correlations ("pcor") are rarely exact
# zeros due to sampling noise. Regularized estimation ("lasso") applies a penalty via 
# the graphical LASSO, shrinking weak edges to zero to yield a sparse network. 
# The tuning parameter lambda is selected by minimizing the Extended Bayesian Information Criterion (EBIC),
# governed by gamma (0 = liberal/BIC, 0.25 = moderate, 0.50 = conservative).

estimation_method <- "lasso"        # "lasso" = EBICglasso; "pcor" = unregularized; "ggmModSelect" = stepwise
ebic_gamma <- 0.50                  # EBIC complexity penalty hyperparameter (0.50 is a reference standard)
n_lambda <- 100L                    # Number of candidate lambda values along the regularization path
lambda_min_ratio <- 0.01            # Lower bound of the lambda grid relative to lambda_max (1% is a reference standard)
theoretical_threshold <- FALSE      # Apply qgraph theoretical thresholding on K prior to lambda selection

# --- D. Individual Toggles for Node Centrality & Topological Metrics ---

compute_degree_mean_weight <- TRUE   # Degree (active edges) & Node Mean Weight (Strength / Degree)
compute_strength <- TRUE             # Node Strength (sum of absolute edge weights |w_ij|)
compute_expected_influence <- FALSE  # Expected Influence 1-step (sum of signed edge weights w_ij)
compute_closeness <- FALSE           # Closeness (inverse sum of shortest-path distances)
compute_betweenness <- FALSE         # Betweenness (frequency on shortest paths between node pairs)
compute_predictability <- TRUE       # Apparent Predictability R^2 (variance explained by direct neighbors)

show_predictability_rings <- TRUE    # Render Predictability R^2 as a circular ring around nodes in qgraph

# --- E. Non-Parametric & Case-Dropping Bootstrap Settings ---

n_boot <- 1000L                     # Draws per bootstrap procedure. Set to 0 for point estimates only.
n_core <- 1L            
random_seed <- 1234L
save_output <- TRUE
output_root <- script_directory


analysis <- run_network_analysis(
  data_file = data_file,
  settings = list(
    node_names = node_names,
    measurement_level = measurement_level,
    missing_method = missing_method,
    use_npn = use_npn,
    estimation_method = estimation_method,
    ebic_gamma = ebic_gamma,
    n_lambda = n_lambda,
    lambda_min_ratio = lambda_min_ratio,
    theoretical_threshold = theoretical_threshold,
    compute_degree_mean_weight = compute_degree_mean_weight,
    compute_strength = compute_strength,
    compute_expected_influence = compute_expected_influence,
    compute_closeness = compute_closeness,
    compute_betweenness = compute_betweenness,
    compute_predictability = compute_predictability,
    show_predictability_rings = show_predictability_rings,
    n_boot = n_boot,
    n_core = n_core,
    random_seed = random_seed
  ),
  script_directory = script_directory,
  csv_separator = csv_separator, csv_decimal_mark = csv_decimal_mark,
  missing_values = missing_values, save_output = save_output,
  output_root = output_root
)
results <- analysis$results
worksheets <- analysis$worksheets
