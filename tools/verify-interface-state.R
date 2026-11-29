# ==============================================================================
# PSYNET: INPUT RECOVERY AND PRESENTATION STATE CHECKS
# ==============================================================================

# Run with the Solid-compatible jmvcore and RProtoBuf. The short bootstrap
# procedures exercise state transitions; they are not inferential examples.

verify_interface_state <- function() {
  stopifnot(requireNamespace("PSYNET", quietly = TRUE),
            requireNamespace("RProtoBuf", quietly = TRUE))
  module <- asNamespace("PSYNET")
  jmvcore:::initProtoBuf()
  workspace <- tempfile("psynet-interface-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)

  set.seed(9103)
  common <- rnorm(120)
  data <- as.data.frame(replicate(4, 0.65 * common + rnorm(120)))
  names(data) <- c("A", "B", "C", "D")
  data[3L, 2L] <- NA_real_

  calls <- new.env(parent = emptyenv())
  calls$entries <- list()
  trace("bootnet", where = asNamespace("bootnet"), print = FALSE,
        tracer = substitute({
          log <- LOG
          log$entries[[length(log$entries) + 1L]] <- list(
            type = type, statistics = statistics, n_boot = nBoots
          )
        }, list(LOG = calls)))
  on.exit(untrace("bootnet", where = asNamespace("bootnet")), add = TRUE)
  count <- function() length(calls$entries)
  check <- function(ok, label) if (!isTRUE(ok)) stop(label, call. = FALSE)

  as_option <- function(value) {
    packet <- RProtoBuf::new(jamovi.coms.AnalysisOption)
    if (is.null(value)) packet$o <- 0L
    else if (length(value) > 1L || is.list(value)) {
      values <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
      if (!is.null(names(value))) {
        values$names <- names(value)
        values$hasNames <- TRUE
      }
      for (item in value) values$add("options", as_option(item))
      packet$c <- values
    } else if (is.logical(value)) packet$o <- as.integer(value)
    else if (is.integer(value)) packet$i <- value
    else if (is.numeric(value)) packet$d <- value
    else if (is.character(value)) packet$s <- value
    else stop("Unexpected option type in verification input.")
    packet
  }

  base <- list(
    nodes = names(data), measurementLevel = "continuous", missingMethod = "listwise",
    useNpn = FALSE, estimationMethod = "pcor", nLambda = 20L,
    nBoot = "40", runBootstrap = TRUE, nCore = 1L, randomSeed = 1234L,
    tableNodeMetrics = TRUE, tableEdgeAccuracy = TRUE, tableCentralityStability = TRUE,
    tablePairwiseDifferences = TRUE, tableBootstrapDetails = TRUE,
    plotEdgeAccuracy = TRUE, plotEdgeDiff = TRUE, plotCentralityStability = TRUE,
    plotCentralityDiff = TRUE
  )
  records <- list()

  instance <- function(scenario, changes = list(), input = data, image_options = list()) {
    folder <- file.path(workspace, scenario)
    dir.create(folder, showWarnings = FALSE)
    dir.create(file.path(folder, "resources"), showWarnings = FALSE)
    options <- do.call(PSYNET::psynetOptions$new, utils::modifyList(base, changes))
    values <- c(lapply(options$options, function(option) option$value), image_options)
    packet <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
    packet$names <- names(values)
    packet$hasNames <- TRUE
    for (value in values) packet$add("options", as_option(value))
    options$fromProtoBuf(packet)
    analysis <- PSYNET::psynetClass$new(options, input, datasetId = scenario, analysisId = 1L)
    analysis$.setStatePathSource(function() file.path(folder, "state.pb"))
    analysis$.setResourcesPathSource(function(name, suffix) {
      list(rootPath = file.path(folder, "resources"), relPath = paste0(name, ".", suffix))
    })
    analysis$init()
    analysis
  }

  caches <- function(analysis) list(
    edge = analysis$results$bootEdgeState$state,
    case = analysis$results$bootCaseState$state
  )
  inferential_visible <- function(analysis) {
    results <- analysis$results
    any(vapply(c("edgeAccuracy", "centralityStability", "pairwiseDifferences"),
               function(id) results$get(id)$visible, logical(1L))) ||
      any(vapply(c("plotEdgeAccuracyImg", "plotEdgeDiffImg", "plotStabilityImg"),
                 function(id) results$plots$get(id)$visible, logical(1L))) ||
      any(vapply(results$plots$plotCentralityDiffImgs$items,
                 function(item) item$visible, logical(1L)))
  }
  run <- function(scenario, label, changes = list(), input = data,
                  image_options = list(), load = TRUE, expected_calls = 0L,
                  expect_error = FALSE, render = FALSE, expected_cache = NULL) {
    analysis <- instance(scenario, changes, input, image_options)
    if (load) analysis$.load()
    restored_rows <- analysis$results$edgeAccuracy$rowCount
    before <- count()
    analysis$postInit()
    error <- tryCatch({ analysis$run(); "" }, error = function(e) conditionMessage(e))
    if (expect_error) {
      check(nzchar(error) && !analysis$complete, paste(label, "did not reject incompatible inputs"))
    } else {
      check(!nzchar(error) && analysis$complete, paste(label, "failed:", error))
    }
    if (render && !expect_error) invisible(analysis$.createImages())
    check(count() - before == expected_calls, paste(label, "unexpected bootstrap call count"))
    if (!is.null(expected_cache)) {
      check(identical(caches(analysis), expected_cache), paste(label, "changed saved bootstrap results"))
    }
    bytes <- length(analysis$serialize(final = TRUE))
    check(bytes < 4 * 1024^2, paste(label, "exceeded native response size"))
    analysis$.save()
    records[[length(records) + 1L]] <<- data.frame(
      scenario = scenario, step = label, bootstrap_calls = count() - before,
      complete = analysis$complete, inference_visible = inferential_visible(analysis),
      restored_edge_rows = restored_rows, response_bytes = bytes,
      error = error, stringsAsFactors = FALSE
    )
    message("PASS ", scenario, ": ", label, "; new bootstrap calls = ", count() - before)
    analysis
  }

  # Invalid combinations and temporarily incomplete node selections preserve
  # completed procedures without exposing incompatible inference.
  original <- run("recovery", "NPN baseline", list(useNpn = TRUE),
                  load = FALSE, expected_calls = 2L, render = TRUE)
  original_cache <- caches(original)
  invalid <- run("recovery", "NPN with FIML", list(useNpn = TRUE, missingMethod = "fiml"),
                 expect_error = TRUE, expected_cache = original_cache)
  check(!inferential_visible(invalid), "Invalid preprocessing displayed bootstrap inference.")
  check(grepl("NPN", records[[length(records)]]$error, fixed = TRUE),
        "Invalid preprocessing explanation did not identify NPN.")
  restored <- run("recovery", "return to NPN listwise", list(useNpn = TRUE),
                  expected_cache = original_cache, render = TRUE)
  check(inferential_visible(restored), "Compatible inference was not restored.")
  invalid_ordinal <- run("recovery", "ordinal with NPN",
                         list(measurementLevel = "ordinal", useNpn = TRUE),
                         expect_error = TRUE, expected_cache = original_cache)
  check(!inferential_visible(invalid_ordinal), "Ordinal NPN inputs exposed inference.")
  run("recovery", "return from ordinal NPN", list(useNpn = TRUE), expected_cache = original_cache)
  invalid_ordinal_fiml <- run("recovery", "ordinal with FIML",
                              list(measurementLevel = "ordinal", missingMethod = "fiml"),
                              expect_error = TRUE, expected_cache = original_cache)
  check(!inferential_visible(invalid_ordinal_fiml), "Ordinal FIML inputs exposed inference.")
  run("recovery", "return from ordinal FIML", list(useNpn = TRUE), expected_cache = original_cache)
  incomplete <- run("recovery", "temporarily two nodes",
                    list(useNpn = TRUE, nodes = names(data)[1:2]),
                    expected_cache = original_cache)
  check(!inferential_visible(incomplete), "Incomplete node selection exposed inference.")
  run("recovery", "return to four nodes", list(useNpn = TRUE), expected_cache = original_cache)

  changed_data <- data
  changed_data[1L, 1L] <- changed_data[1L, 1L] + 1
  hidden <- run("recovery", "changed data with execution off",
                list(useNpn = TRUE, runBootstrap = FALSE), input = changed_data,
                expected_cache = original_cache)
  check(!inferential_visible(hidden), "Different data exposed saved bootstrap inference.")
  check(hidden$results$bootstrapDetails$visible &&
        "Saved settings" %in% hidden$results$bootstrapDetails$asDF$Value,
        "Saved-result provenance was not identified.")
  run("recovery", "restore data with execution off",
      list(useNpn = TRUE, runBootstrap = FALSE), expected_cache = original_cache, render = TRUE)
  hidden_n <- run("recovery", "different requested resample count",
                  list(useNpn = TRUE, runBootstrap = FALSE, nBoot = "41"),
                  expected_cache = original_cache)
  check(!inferential_visible(hidden_n), "A different requested resample count exposed inference.")
  run("recovery", "restore resample count", list(useNpn = TRUE, runBootstrap = FALSE),
      expected_cache = original_cache)
  fewer <- run("recovery", "three-node model with execution off",
               list(useNpn = TRUE, nodes = names(data)[1:3], runBootstrap = FALSE),
               expected_cache = original_cache)
  check(!inferential_visible(fewer), "A different node set exposed saved inference.")
  run("recovery", "restore original node set",
      list(useNpn = TRUE, runBootstrap = FALSE), expected_cache = original_cache)

  # The main-model identity excludes only settings not consumed by that estimator.
  for (method in c("pcor", "ggmModSelect")) {
    scenario <- paste0("sensitivity-", method)
    first <- run(scenario, "baseline", list(estimationMethod = method),
                 load = FALSE, expected_calls = 2L)
    saved <- caches(first)
    core <- first$results$coreState$state$core
    changes <- list(estimationMethod = method, nLambda = 30L,
                    lambdaMinRatio = 0.05, theoreticalThreshold = TRUE)
    if (identical(method, "pcor")) changes$ebicGamma <- 0.25
    changed <- run(scenario, "sensitivity-only settings", changes, expected_cache = saved)
    next_core <- changed$results$coreState$state$core
    check(identical(core$R, next_core$R) && identical(core$W, next_core$W) &&
          identical(core$K, next_core$K), paste(method, "changed the main-network estimates"))
    check(!identical(first$results$coreState$state$key, changed$results$coreState$state$key),
          paste(method, "did not refresh the sensitivity-analysis core"))
    if (identical(method, "ggmModSelect")) {
      changes$ebicGamma <- 0.25
      changes$runBootstrap <- FALSE
      hidden_gamma <- run(scenario, "relevant gamma with execution off", changes, expected_cache = saved)
      check(!inferential_visible(hidden_gamma), "Stepwise gamma change reused incompatible inference.")
      changes$runBootstrap <- TRUE
      refreshed <- run(scenario, "relevant gamma with execution on", changes, expected_calls = 2L)
      check(!identical(caches(refreshed)$edge$core_key, saved$edge$core_key),
            "A relevant gamma change retained the old bootstrap identity.")
    }
  }

  # Native image scale options and style/visibility options must reuse both
  # numerical procedures and restored dynamic table cells.
  presentation <- run("presentation", "baseline", load = FALSE, expected_calls = 2L, render = TRUE)
  saved <- caches(presentation)
  numeric_tables <- lapply(c("edgeAccuracy", "centralityStability", "pairwiseDifferences"),
                           function(id) presentation$results$get(id)$asDF)
  scales <- list()
  for (path in c("plots/plotNetworkImg", "plots/plotEdgeAccuracyImg", "plots/plotStabilityImg")) {
    scales[[paste("results", path, "widthScale", sep = "/")]] <- 1.2
    scales[[paste("results", path, "heightScale", sep = "/")]] <- 0.9
    resized <- run("presentation", paste("resize", path), image_options = scales,
                   expected_cache = saved, render = TRUE)
    check(records[[length(records)]]$restored_edge_rows > 0L,
          "Dynamic edge table was not restored before rerunning the controller.")
    tables <- lapply(c("edgeAccuracy", "centralityStability", "pairwiseDifferences"),
                     function(id) resized$results$get(id)$asDF)
    check(identical(tables, numeric_tables), "An image scale changed numerical table values.")
  }
  run("presentation", "node edge label sizes and colour",
      list(nodeSize = 11, edgeSize = 20, edgeLabelCex = 1.1, labelCex = 1.4,
           nodeColor = "#387EA1"), image_options = scales,
      expected_cache = saved, render = TRUE)
  run("presentation", "hide tables and image with execution off",
      list(runBootstrap = FALSE, tableNodeMetrics = FALSE, tableEdgeAccuracy = FALSE,
           plotEdgeAccuracy = FALSE), image_options = scales, expected_cache = saved, render = TRUE)
  shown <- run("presentation", "restore tables and image with execution off",
               list(runBootstrap = FALSE), image_options = scales,
               expected_cache = saved, render = TRUE)
  check(shown$results$edgeAccuracy$visible && shown$results$plots$plotEdgeAccuracyImg$visible,
        "Turning execution off prevented display of compatible results.")

  # Exercise every selected-metric table shape after native restoration,
  # including restoration from a state with no centrality selected.
  metric_options <- c("computeStrength", "computeExpectedInfluence", "computeCloseness", "computeBetweenness")
  metric_names <- c("strength", "expectedInfluence", "closeness", "betweenness")
  all_flags <- stats::setNames(as.list(rep(TRUE, length(metric_options))), metric_options)
  full <- run("metric-table-schema", "all metrics baseline", all_flags,
              load = FALSE, expected_calls = 2L)
  saved <- caches(full)
  full_nodes <- full$results$nodeMetrics$asDF
  for (mask in 0:15) {
    selected <- as.logical(intToBits(mask)[1:4])
    requested <- metric_names[selected]
    flags <- stats::setNames(as.list(selected), metric_options)
    changed <- run("metric-table-schema", paste("selection mask", mask),
                   c(list(runBootstrap = FALSE), flags), expected_cache = saved)
    node_table <- changed$results$nodeMetrics$asDF
    check(identical(node_table, full_nodes[, names(node_table), drop = FALSE]),
          paste("Selection mask", mask, "changed point estimates or restored table types."))
    check(identical(changed$results$centralityStability$visible, any(selected)),
          paste("Selection mask", mask, "has incorrect stability-table visibility."))
    if (any(selected)) {
      observed <- changed$results$centralityStability$asDF
      expected <- saved$case$res$cs_table[match(requested, saved$case$res$cs_table$Metric), , drop = FALSE]
      check(identical(as.character(observed$Metric), module$psynet_metric_display_name(requested)) &&
            identical(observed$CS_cor070, expected$CS_cor070) &&
            identical(observed$Max_Grid_Drop, expected$Max_Grid_Drop),
            paste("Selection mask", mask, "changed stored stability values."))
    }
    expected <- saved$edge$res$pairwise_differences
    keep <- expected$Metric %in% c("edge", requested)
    observed <- changed$results$pairwiseDifferences$asDF
    check(nrow(observed) == sum(keep) &&
          identical(observed$Difference_A_minus_B, expected$Difference_A_minus_B[keep]),
          paste("Selection mask", mask, "changed stored contrast values."))
  }

  settings <- list(node_names = names(data), measurement_level = "continuous",
                   missing_method = "listwise", use_npn = FALSE, estimation_method = "lasso",
                   ebic_gamma = 0.5, n_lambda = 20L, lambda_min_ratio = 0.01,
                   theoretical_threshold = FALSE, random_seed = 1234L)
  check(identical(module$psynet_model_settings(settings), settings),
        "LASSO model identity discarded an analytical setting.")
  result <- do.call(rbind, records)
  destination <- Sys.getenv("PSYNET_INTERFACE_RESULTS", "")
  if (nzchar(destination)) utils::write.csv(result, destination, row.names = FALSE)
  message("PASS ", nrow(result), " native input/presentation transitions and model-dependency checks.")
  invisible(result)
}

verify_interface_state()
