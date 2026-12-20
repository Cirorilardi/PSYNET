# ==============================================================================
# PSYNET: JAMOVI MODULE INTEGRATION CHECKS
# ==============================================================================

.verification_script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.verification_tools <- if (length(.verification_script)) dirname(normalizePath(
  sub("^--file=", "", .verification_script[[1L]]), mustWork = TRUE)) else file.path(getwd(), "tools")
source(file.path(.verification_tools, "verify-reference.R"), local = TRUE)


# Run with the jmvcore shipped in jamovi Solid 2.7.41 and with RProtoBuf
# available. Uses simulated data to verify incremental caching, default output
# visibility, bootstrap validation, per-variable colors, and state persistence.

verify_module <- function() {

  workspace <- tempfile("psynet-integration-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  dir.create(file.path(workspace, "resources"))
  state_file <- file.path(workspace, "state.pb")

  set.seed(491)
  common <- rnorm(96)
  data <- as.data.frame(replicate(4, 0.6 * common + rnorm(96)))
  selected <- names(data) <- c("Node", "Test_B", "Item C", "Item D")
  data[7, 2] <- NA_real_

  boot_calls <- new.env(parent = emptyenv())
  boot_calls$entries <- list()
  trace("bootnet", where = asNamespace("bootnet"), print = FALSE,
        tracer = substitute({
          boot_call_log <- LOG
          boot_call_log$entries[[length(boot_call_log$entries) + 1L]] <- list(
            type = type, statistics = statistics, n_boot = nBoots, n_core = nCores
          )
        }, list(LOG = boot_calls)))
  on.exit(untrace("bootnet", where = asNamespace("bootnet")), add = TRUE)
  call_count <- function() length(boot_calls$entries)

  # --- A. Public R interface and default visibility ---

  public <- do.call(PSYNET::psynet, list(
    data = data,
    nodes = selected,
    measurementLevel = "continuous",
    estimationMethod = "pcor",
    tableNodeMetrics = TRUE
  ))
  stopifnot(public$analysis$complete, nrow(public$nodeMetrics$asDF) == 4L)
  public_text <- c(public$asString(), capture.output(print(public)))
  stopifnot(!any(grepl("jmv-results-", public_text, fixed = TRUE)))

  base <- list(
    nodes = selected,
    measurementLevel = "continuous",
    estimationMethod = "pcor",
    nBoot = 1000L,
    runBootstrap = FALSE,
    nCore = 1L,
    randomSeed = 1234L
  )

  jmvcore:::initProtoBuf()
  as_option <- function(x) {
    pb <- RProtoBuf::new(jamovi.coms.AnalysisOption)
    if (is.null(x)) {
      pb$o <- 0L
    } else if (length(x) > 1L || is.list(x)) {
      values <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
      if (!is.null(names(x))) {
        values$names <- names(x)
        values$hasNames <- TRUE
      }
      for (item in x) values$add("options", as_option(item))
      pb$c <- values
    } else if (is.logical(x)) pb$o <- as.integer(x)
    else if (is.integer(x)) pb$i <- x
    else if (is.numeric(x)) pb$d <- x
    else if (is.character(x)) pb$s <- x
    else stop("Unexpected option type in test input.")
    pb
  }

  instance <- function(input = data, changes = list()) {
    args <- utils::modifyList(base, changes)
    options <- do.call(PSYNET::psynetOptions$new, args)
    packet <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
    packet$names <- names(options$options)
    packet$hasNames <- TRUE
    for (option in options$options) packet$add("options", as_option(option$value))
    options$fromProtoBuf(packet)
    res <- PSYNET::psynetClass$new(options, input, datasetId = "test", analysisId = 1L)
    res$.setStatePathSource(function() state_file)
    res$.setResourcesPathSource(function(name, suffix) {
      list(rootPath = file.path(workspace, "resources"), relPath = paste0(name, ".", suffix))
    })
    res$init()
    res
  }

  run_analysis <- function(analysis) {
    analysis$postInit()
    analysis$run()
  }

  ids <- c("coreState", "metricsState", "bootEdgeState", "bootCaseState")
  keys <- function(a) lapply(ids, function(id) a$results$get(id)$state$key)

  # 1. Default run: only Global Network Summary and Network Plot visible
  a <- instance()
  invisible(run_analysis(a))
  p <- a$results
  stopifnot(
    a$complete,
    !"psynetOutputStyle" %in% p$itemNames,
    p$networkSummary$visible,
    p$networkSummary$rowCount == 1L,
    identical(p$networkSummary$asDF[["value[Possible Edges]"]], 6L),
    is.double(p$networkSummary$asDF[["value[Density]"]]),
    identical(p$networkSummary$asDF[["value[Measurement Level]"]], "Continuous"),
    identical(p$networkSummary$asDF[["value[NPN Transformation]"]], "Not applied"),
    identical(p$networkSummary$asDF[["value[Network Connectivity]"]], "Connected"),
    !p$nodeDiagnostics$visible,
    !p$nodeMetrics$visible,
    !p$codingTable$visible,
    !p$bootstrapDetails$visible,
    !p$edgeAccuracy$visible,
    p$plots$plotNetworkImg$visible,
    !p$plots$plotDistributionsImg$visible
  )
  folded <- jmvcore:::fold(p$networkSummary)
  stopifnot(identical(names(folded$columns), c("section", "metric", "value")),
            folded$rowCount > 10L)

  # Node names may coincide with metric keys or the renderer's fold syntax.
  matrix_names <- c("Degree", "df", "CI95_Lower", "p_Kurt", "X[1]", "X[2]", "A & B")
  matrix_data <- as.data.frame(matrix(stats::rnorm(800L), ncol = 8L))
  names(matrix_data) <- c("Node", matrix_names)
  matrix_analysis <- instance(input = matrix_data, changes = list(nodes = names(matrix_data), tableCorrMatrixR = TRUE))
  invisible(run_analysis(matrix_analysis))
  matrix_table <- matrix_analysis$results$corrMatrixR
  matrix_values <- matrix_analysis$results$coreState$state$core$R
  stopifnot(identical(unname(as.matrix(matrix_table$asDF[, -1L])), unname(matrix_values)),
            identical(unname(vapply(matrix_table$columns[-1L], function(x) x$title, "")), names(matrix_data)),
            ncol(jmvcore:::fold(matrix_table)$asDF) == ncol(matrix_data) + 1L)
  a$.save()

  short <- instance(changes = list(nodes = selected[1:2], plotDistributions = TRUE,
                                   plotCentralityRaw = TRUE))
  short$.load()
  invisible(run_analysis(short))
  stopifnot(short$results$emptyState$visible, is.null(short$results$coreState$state),
            all(!vapply(short$results$plots$items, function(x) x$visible, logical(1L))))

  # Historical text requests are disarmed before validation; invalid typed counts are rejected.
  for (text in c("", "-10", "40", "01", "1.5", "NaN", "1e2", "2147483648")) {
    legacy <- instance(changes = list(runBootstrap = TRUE, nBoot = text))
    invisible(legacy$init())
    stopifnot(!legacy$options$runBootstrap, identical(legacy$options$nBoot, if (text == "40") 40L else 1000L))
  }
  for (invalid in list(Inf, 2^31)) {
    error <- tryCatch({
      invalid_analysis <- instance(changes = list(runBootstrap = TRUE, nBoot = invalid))
      run_analysis(invalid_analysis)
      NULL
    }, error = identity)
    if (!inherits(error, "error")) stop("Invalid resample value was accepted: ", as.character(invalid))
  }
  stopifnot(call_count() == 0L)

  # 3. Valid bootstrap execution with cached core and metrics reuse
  b <- instance(changes = list(
    runBootstrap = TRUE,
    nBoot = 40L,
    tableEdgeAccuracy = TRUE,
    tableCentralityStability = TRUE,
    tablePairwiseDifferences = TRUE,
    tableBootstrapDetails = TRUE,
    plotCentralityRaw = TRUE,
    plotCentralityZ = TRUE,
    plotCentralityStability = TRUE
  ))
  b$.load()
  invisible(run_analysis(b))
  stopifnot(
    b$complete,
    identical(keys(a)[1:2], keys(b)[1:2]),
    b$results$edgeAccuracy$visible,
    b$results$edgeAccuracy$rowCount == 6L,
    b$results$centralityStability$visible,
    b$results$bootstrapDetails$visible,
    is.finite(b$results$centralityStability$asDF$CS_cor070[1L]),
    call_count() == 2L,
    identical(boot_calls$entries[[1L]]$statistics, c("edge", "strength")),
    identical(boot_calls$entries[[2L]]$statistics, "strength"),
    identical(b$results$pairwiseDifferences$getColumn("CI_Excludes_Zero")$title, "Significant"),
    all(b$results$pairwiseDifferences$asDF$CI_Excludes_Zero %in% c("Yes", "No", "Unavailable")),
    is.logical(b$results$bootEdgeState$state$res$pairwise_differences$CI_Excludes_Zero)
  )
  stopifnot(identical(b$results$centralityStability$getColumn("At_Grid_Limit")$title, "CS Position"),
            all(b$results$centralityStability$asDF$At_Grid_Limit %in%
                c("At tested limit", "Below tested limit", "Unavailable")),
            is.logical(b$results$bootCaseState$state$res$cs_table$At_Grid_Limit),
            identical(b$results$bootEdgeState$state$available, "strength"),
            b$results$bootEdgeState$state$batches[[1L]]$run_metadata$completed_n_boot == 40L,
            b$results$bootCaseState$state$batches[[1L]]$run_metadata$completed_n_boot == 40L,
            b$results$bootEdgeState$state$batches[[1L]]$run_metadata$seed == 1234L,
            b$results$bootCaseState$state$batches[[1L]]$run_metadata$seed == 1235L)
  image_sizes <- function(analysis) {
    lapply(analysis$results$plots$items, function(item) {
      if (inherits(item, "Image")) as.integer(c(item$width, item$height)) else NULL
    })
  }
  stopifnot(identical(b$results$plots$plotNetworkImg$width, 600L),
            identical(b$results$plots$plotNetworkImg$height, 450L),
            identical(b$results$plots$plotCentralityRawImg$width, 600L),
            identical(b$results$plots$plotCentralityRawImg$height, 400L))
  invisible(b$.createImages())
  stopifnot(!is.null(b$results$plots$plotStabilityImg$filePath))
  b$.save()

  # 4. Post-bootstrap display and styling changes must NOT recompute cached stages
  c <- instance(changes = list(
    runBootstrap = TRUE,
    nBoot = 40L,
    tableNodeMetrics = TRUE,
    tableEdgeAccuracy = FALSE,
    plotDistributions = TRUE,
    plotNetwork = TRUE,
    nodeLabelMode = "numbered",
    customNetworkTitle = "Custom Title",
    nodeColors = list(
      list(var = "Node", color = "#1F77B4"),
      list(var = "Test_B", color = "#E64B35")
    ),
    plotCentralityStability = TRUE,
    nodeSize = 11
  ))
  c$.load()
  steps <- 0L
  c$.setCheckpoint(function(...) { steps <<- steps + 1L; NULL })
  invisible(run_analysis(c))
  stopifnot(
    c$complete,
    identical(keys(b), keys(c)),
    c$results$nodeMetrics$visible,
    !c$results$edgeAccuracy$visible,
    c$results$plots$plotDistributionsImg$visible,
    is.null(c$results$plots$plotNetworkImg$filePath),
    identical(c$results$plots$plotStabilityImg$filePath,
              b$results$plots$plotStabilityImg$filePath),
    identical(image_sizes(b), image_sizes(c)),
    call_count() == 2L,
    steps < 3L,
    length(c$serialize(final = TRUE)) < 4 * 1024^2
  )
  network_path <- file.path(workspace, "resources", b$results$plots$plotNetworkImg$filePath)
  previous_network_image <- unname(tools::md5sum(network_path))
  invisible(c$.createImages())
  stopifnot(call_count() == 2L,
            !is.null(c$results$plots$plotNetworkImg$filePath),
            !identical(unname(tools::md5sum(network_path)), previous_network_image))
  # Reconstruct options from the exact serialized analysis response and restore
  # cached results as the engine does when reopening a saved analysis.
  c$.save()
  restored <- instance(changes = list(runBootstrap = TRUE, nBoot = 40L))
  saved <- RProtoBuf::read(jamovi.coms.AnalysisResponse, state_file)
  restored$options$fromProtoBuf(saved$options)
  restored$.load()
  invisible(run_analysis(restored))
  stopifnot(restored$complete, identical(keys(c), keys(restored)),
            call_count() == 2L,
            !"psynetOutputStyle" %in% restored$results$itemNames,
            !any(grepl("jmv-results-", restored$results$asString(), fixed = TRUE)),
            identical(restored$options$nodeColors, c$options$nodeColors),
            identical(restored$results$plots$plotNetworkImg$state$style$nodeColors,
                      c$options$nodeColors))

  # 5. Every display switch reuses completed bootstrap draws.
  display_options <- names(c$options$options)
  display_options <- display_options[grepl("^(table|plot)", display_options)]
  for (option in display_options) {
    display <- instance(changes = stats::setNames(
      list(TRUE, 40L, !isTRUE(c$options$get(option))),
      c("runBootstrap", "nBoot", option)
    ))
    display$.load()
    invisible(run_analysis(display))
    stopifnot(display$complete, identical(keys(c), keys(display)),
              identical(image_sizes(c), image_sizes(display)), call_count() == 2L)
  }

  # 6. Run visibility and worker count do not invalidate completed draws.
  workers <- instance(changes = list(runBootstrap = TRUE, nBoot = 40L, nCore = 2L))
  workers$.load()
  invisible(run_analysis(workers))
  stopifnot(workers$complete, identical(keys(c), keys(workers)), call_count() == 2L)
  stopifnot(workers$results$bootEdgeState$state$batches[[1L]]$run_metadata$requested_cores == 1L)
  paused <- instance(changes = list(runBootstrap = FALSE, nBoot = 40L, nCore = 2L,
                                    tableEdgeAccuracy = TRUE, tableCentralityStability = TRUE,
                                    tableBootstrapDetails = TRUE, plotCentralityStability = TRUE))
  paused$.load()
  invisible(run_analysis(paused))
  stopifnot(paused$complete, identical(keys(c), keys(paused)),
            paused$results$edgeAccuracy$visible, paused$results$centralityStability$visible,
            paused$results$plots$plotStabilityImg$visible, call_count() == 2L)
  paused$.save()

  missing <- instance(changes = list(runBootstrap = FALSE, nBoot = 40L,
                                     computeExpectedInfluence = TRUE,
                                     tableCentralityStability = TRUE,
                                     tableBootstrapDetails = TRUE))
  missing$.load()
  invisible(run_analysis(missing))
  stopifnot(missing$complete, call_count() == 2L,
            identical(missing$results$bootCaseState$state$available, "strength"),
            "Not computed" %in% missing$results$centralityStability$asDF$At_Grid_Limit,
            "Not computed" %in% missing$results$bootstrapDetails$asDF$Value)

  invalid_colour <- instance(changes = list(runBootstrap = FALSE, nBoot = 40L,
    nodeColors = list(list(var = "Node", color = "#12345Z"))))
  invalid_colour$.load()
  invisible(run_analysis(invalid_colour))
  stopifnot(invalid_colour$complete, call_count() == 2L,
            any(grepl("Invalid color", psynet_verify_notice_text(invalid_colour$results), fixed = TRUE)))

  resumed <- instance(changes = list(runBootstrap = TRUE, nBoot = 40L, nCore = 2L,
                                     tableEdgeAccuracy = TRUE))
  resumed$.load()
  invisible(run_analysis(resumed))
  stopifnot(resumed$complete, identical(keys(c), keys(resumed)),
            resumed$results$edgeAccuracy$visible, call_count() == 2L)
  resumed$.save()

  # 7. Additional procedures request only selected metrics missing from the cache.
  metric_options <- c("computeStrength", "computeExpectedInfluence", "computeCloseness", "computeBetweenness")
  metric_names <- c("strength", "expectedInfluence", "closeness", "betweenness")
  previous <- resumed
  for (selected_metrics in list(1:2, 1:4, 1L, integer(), 1:2, 2:4, 1:4)) {
    flags <- stats::setNames(as.list(seq_along(metric_options) %in% selected_metrics), metric_options)
    requested <- instance(changes = c(list(runBootstrap = TRUE, nBoot = 40L), flags))
    requested$.load()
    before <- call_count()
    available <- previous$results$bootEdgeState$state$available
    invisible(run_analysis(requested))
    metrics <- requested$results$metricsState$state$metrics
    missing_indices <- setdiff(metric_names[selected_metrics], available)
    new_calls <- if (length(missing_indices)) 2L else 0L
    stopifnot(requested$complete, call_count() == before + new_calls,
              identical(keys(previous)[1L], keys(requested)[1L]),
              identical(as.character(metrics$bootstrap_indices), metric_names[selected_metrics]),
              setequal(requested$results$bootEdgeState$state$available,
                       union(available, metric_names[selected_metrics])),
              identical(as.integer(requested$results$plots$plotCentralityRawImg$width), 600L),
              identical(as.integer(requested$results$plots$plotCentralityRawImg$height), 400L))
    if (new_calls) {
      calls <- boot_calls$entries[seq.int(before + 1L, call_count())]
      eligible_missing <- intersect(metrics$eligible_indices, missing_indices)
      stopifnot(identical(calls[[1L]]$statistics, c("edge", eligible_missing)),
                identical(calls[[2L]]$statistics, eligible_missing))
    }
    requested$.save()
    previous <- requested
  }

  changed_data <- data
  changed_data[1L, 1L] <- changed_data[1L, 1L] + 0.25
  historical <- instance(input = changed_data, changes = list(
    runBootstrap = FALSE, nBoot = 40L, tableEdgeAccuracy = TRUE,
    tableBootstrapDetails = TRUE, plotEdgeAccuracy = TRUE
  ))
  historical$.load()
  before <- call_count()
  invisible(run_analysis(historical))
  stopifnot(historical$complete, call_count() == before,
            !historical$results$edgeAccuracy$visible,
            !historical$results$plots$plotEdgeAccuracyImg$visible,
            identical(historical$results$bootEdgeState$state$core_key,
                      previous$results$bootEdgeState$state$core_key),
            !identical(historical$results$coreState$state$key,
                       previous$results$coreState$state$key),
            "Saved settings" %in% historical$results$bootstrapDetails$asDF$Value,
            any(grepl("are hidden", psynet_verify_notice_text(historical$results), fixed = TRUE)))

  old_results <- instance(changes = list(runBootstrap = FALSE, nBoot = 41L,
                                        tableEdgeAccuracy = TRUE, tableBootstrapDetails = TRUE))
  old_results$.load()
  before <- call_count()
  invisible(run_analysis(old_results))
  stopifnot(old_results$complete, call_count() == before,
            !old_results$results$edgeAccuracy$visible,
            old_results$results$bootEdgeState$state$n_boot == 40L,
            "Saved settings" %in% old_results$results$bootstrapDetails$asDF$Value,
            any(grepl("are hidden", psynet_verify_notice_text(old_results$results), fixed = TRUE)))
  old_results$.save()

  changed_n <- instance(changes = list(runBootstrap = TRUE, nBoot = 41L))
  changed_n$.load()
  before <- call_count()
  invisible(run_analysis(changed_n))
  stopifnot(changed_n$complete, call_count() == before + 2L,
            changed_n$results$bootEdgeState$state$res$effective_n_boot == 41L,
            identical(keys(previous)[1L], keys(changed_n)[1L]),
            identical(changed_n$results$bootEdgeState$state$available, "strength"))
  message("PASS default visibility, bootstrap inputs and call counts, selected metrics, styling, and serialization.")
}

verify_module()
