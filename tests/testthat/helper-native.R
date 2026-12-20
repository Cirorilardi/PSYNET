native_fixture <- function() {
  readRDS(test_path("fixtures", "native-bootstrap-0.21.33.rds"))
}

native_option <- function(value) {
  packet <- RProtoBuf::new(jamovi.coms.AnalysisOption)
  if (is.null(value)) packet$o <- 0L
  else if (length(value) > 1L || is.list(value)) {
    values <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
    if (!is.null(names(value))) {
      values$names <- names(value)
      values$hasNames <- TRUE
    }
    for (item in value) values$add("options", native_option(item))
    packet$c <- values
  } else if (is.logical(value)) packet$o <- as.integer(value)
  else if (is.integer(value)) packet$i <- value
  else if (is.numeric(value)) packet$d <- value
  else if (is.character(value)) packet$s <- value
  else stop("Unexpected option type in the lifecycle fixture.")
  packet
}

native_instance <- function(directory, fixture, changes = list(), raw_boot = NULL, dataset_id = "native") {
  jmvcore:::initProtoBuf()
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(directory, "resources"), showWarnings = FALSE)
  options <- list(nBoot = 40L, runBootstrap = FALSE)
  for (field in names(PSYNET:::psynet_core_options))
    options[[PSYNET:::psynet_core_options[[field]]]] <- fixture$core[[field]]
  for (field in names(PSYNET:::psynet_metric_options))
    options[[PSYNET:::psynet_metric_options[[field]]]] <- fixture$metric_settings[[field]]
  for (field in c("tableNetworkSummary", "tableNodeDiagnostics", "tableMardiaRaw", "tableNodeMetrics",
                  "tableDiffVariability", "tableEdgesSensitivity", "tableCorrMatrixR", "tablePartialCorrW",
                  "tablePrecisionK", "tableCentralityStability", "tableEdgeAccuracy", "tablePairwiseDifferences",
                  "tableBootstrapDetails", "plotNetwork", "plotDistributions", "plotCentralityRaw",
                  "plotCentralityZ", "plotEdgeAccuracy", "plotEdgeDiff", "plotCentralityDiff",
                  "plotCentralityStability")) options[[field]] <- TRUE
  options <- do.call(PSYNET::psynetOptions$new, utils::modifyList(options, changes))
  values <- lapply(options$options, function(option) option$value)
  if (!is.null(raw_boot)) values$nBoot <- raw_boot
  packet <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
  packet$names <- names(values)
  packet$hasNames <- TRUE
  for (value in values) packet$add("options", native_option(value))
  analysis <- jmvcore::create("PSYNET", "psynet", packet$serialize(NULL), dataset_id, 1L, 0L)
  reads <- new.env(parent = emptyenv())
  reads$full <- 0L
  analysis$.setReadDatasetHeaderSource(function(variables) fixture$data[0L, unlist(variables), drop = FALSE])
  analysis$.setReadDatasetSource(function(variables) {
    reads$full <- reads$full + 1L
    fixture$data[, unlist(variables), drop = FALSE]
  })
  analysis$.setStatePathSource(function() file.path(directory, "state.pb"))
  analysis$.setResourcesPathSource(function(name, suffix) {
    list(rootPath = file.path(directory, "resources"), relPath = paste0(name, ".", suffix))
  })
  list(analysis = analysis, reads = reads)
}

native_seed_results <- function(analysis, fixture, legacy = FALSE) {
  selected <- fixture$metrics$bootstrap_indices
  keys <- list(core = "fixture_core", model = "fixture_model", metrics = "fixture_metrics")
  if (legacy) {
    versions <- PSYNET:::psynet_pkg_versions()
    versions["PSYNET"] <- "0.21.33"
    data <- fixture$data[, analysis$options$nodes, drop = FALSE]
    core_settings <- lapply(PSYNET:::psynet_core_options, analysis$options$get)
    metric_settings <- lapply(PSYNET:::psynet_metric_options, analysis$options$get)
    environment <- list(versions, R.version.string, RNGkind())
    keys$core <- PSYNET:::psynet_hash("core", data, core_settings, environment)
    keys$model <- PSYNET:::psynet_hash("model", data, PSYNET:::psynet_model_settings(core_settings), environment)
    keys$metrics <- PSYNET:::psynet_hash("metrics", keys$core, metric_settings)
    analysis$results$coreState$setState(list(key = keys$core, core = fixture$core))
  } else {
    analysis$results$coreState$setState(list(schema = 1L, key = keys$core,
      model_key = keys$model, core = fixture$core))
  }
  analysis$results$metricsState$setState(list(key = keys$metrics, metrics = fixture$metrics))
  for (procedure in c("nonparametric", "case")) {
    plan <- PSYNET:::psynet_bootstrap_plan(NULL, procedure, keys$model, 40L, selected, FALSE)
    result <- if (procedure == "nonparametric") fixture$edge_result else fixture$case_result
    saved <- PSYNET:::psynet_bootstrap_merge(NULL, result, plan, procedure, fixture$core,
      keys$model, 40L, selected)
    if (legacy) saved$incomplete <- NULL
    name <- if (procedure == "nonparametric") "bootEdgeState" else "bootCaseState"
    analysis$results$get(name)$setState(saved)
  }
}

native_no_science <- function(.local_envir = parent.frame()) {
  forbidden <- function(...) stop("A scientific stage was called during presentation.")
  local_mocked_bindings(
    psynet_run_core = forbidden, psynet_run_metrics = forbidden,
    psynet_prepare_bootstrap = forbidden, psynet_run_boot_edges = forbidden,
    psynet_run_boot_case = forbidden, .package = "PSYNET", .env = .local_envir
  )
}
