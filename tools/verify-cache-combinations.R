# ==============================================================================
# PSYNET: EXHAUSTIVE CENTRALITY CACHE SELECTION CHECKS
# ==============================================================================

# Install PSYNET, then run this script from the source package. The short
# bootstraps below test software behavior, not the precision of inference.

verify_cache_combinations <- function() {
  stopifnot(requireNamespace("PSYNET", quietly = TRUE),
            requireNamespace("RProtoBuf", quietly = TRUE))
  module <- asNamespace("PSYNET")
  metric_names <- c("strength", "expectedInfluence", "closeness", "betweenness")
  metric_options <- c("computeStrength", "computeExpectedInfluence",
                      "computeCloseness", "computeBetweenness")
  subsets <- lapply(0:15, function(mask) metric_names[as.logical(intToBits(mask)[1:4])])
  flags <- function(selected) stats::setNames(as.list(metric_names %in% selected), metric_options)
  same_rows <- function(a, b) {
    rownames(a) <- rownames(b) <- NULL
    identical(a, b)
  }
  check <- function(ok, label) {
    if (!isTRUE(ok)) stop(label, call. = FALSE)
  }

  # Availability and requested display are independent dimensions. Distinct
  # sentinel values make replacement of an older result detectable.
  core <- list(node_names = c("A", "B", "C"), n_analyzed = 20L,
               measurement_level = "continuous", missing_method = "listwise",
               use_npn = FALSE, estimation_method = "pcor", ebic_gamma = 0.5,
               n_lambda = 100L, lambda_min_ratio = 0.01, theoretical_threshold = FALSE)
  fixture_result <- function(selected, procedure, marker = 1L) {
    value <- match(selected, metric_names) / 10
    metadata <- list(status = "Completed", seed = 913L, requested_n_boot = 40L,
                     completed_n_boot = 40L, marker = marker)
    if (identical(procedure, "nonparametric")) {
      metrics <- c("edge", selected)
      return(list(
        effective_n_boot = 40L,
        edge_accuracy_table = data.frame(Node_1 = "A", Node_2 = "B", Estimate = marker),
        pairwise_differences = data.frame(
          Metric = metrics, Item_A = "A", Item_B = "B",
          Difference_A_minus_B = c(marker, value),
          CI95_Lower = c(marker, value) - 0.1,
          CI95_Upper = c(marker, value) + 0.1,
          CI_Excludes_Zero = c(TRUE, rep(FALSE, length(selected)))
        ),
        plot_edges = list(marker = marker), plot_edge_diff = list(marker = marker),
        plot_centrality_diffs = stats::setNames(lapply(selected, function(x) list(metric = x)), selected),
        run_metadata = metadata, warnings = character()
      ))
    }
    curve <- data.frame(Metric = selected, Drop = rep(0.5, length(selected)),
                        Mean = value, Lower = value - 0.1, Upper = value + 0.1,
                        P_Above = rep(0.8, length(selected)))
    list(effective_n_boot = 40L,
         cs_table = data.frame(Metric = selected, CS_cor070 = value,
                               Max_Grid_Drop = rep(0.75, length(selected)),
                               At_Grid_Limit = rep(FALSE, length(selected))),
         stability_curve = curve,
         plot_stability = module$psynet_bootstrap_stability_plot(curve, selected),
         run_metadata = metadata, warnings = character())
  }
  fixture_cache <- function(selected, procedure) {
    plan <- module$psynet_bootstrap_plan(NULL, procedure, "fixture", 40L, selected, TRUE)
    module$psynet_bootstrap_merge(NULL, fixture_result(selected, procedure), plan,
                                 procedure, core, "fixture", 40L, selected)
  }

  plans_checked <- 0L
  for (procedure in c("nonparametric", "case")) {
    for (available in subsets) {
      saved <- fixture_cache(available, procedure)
      before <- serialize(saved, NULL)
      for (requested in subsets) {
        missing <- setdiff(requested, available)
        for (enabled in c(FALSE, TRUE)) {
          tag <- paste(procedure, paste(available, collapse = ","), "->",
                       paste(requested, collapse = ","), "enabled", enabled)
          plan <- module$psynet_bootstrap_plan(saved, procedure, "fixture", 40L, requested, enabled)
          check(plan$compatible && setequal(plan$available, available), paste(tag, "availability"))
          check(identical(plan$missing, missing), paste(tag, "missing statistics"))
          check(identical(plan$run, enabled && length(missing) > 0L), paste(tag, "execution"))
          if (plan$run) {
            extended <- module$psynet_bootstrap_merge(
              saved, fixture_result(missing, procedure, marker = 9L), plan,
              procedure, core, "fixture", 40L, missing
            )
            check(setequal(extended$available, union(available, requested)), paste(tag, "retention"))
            check(identical(extended$batches[[1L]], saved$batches[[1L]]), paste(tag, "provenance"))
            if (identical(procedure, "nonparametric")) {
              check(identical(extended$res$edge_accuracy_table, saved$res$edge_accuracy_table) &&
                    identical(extended$res$plot_edges, saved$res$plot_edges) &&
                    identical(extended$res$plot_edge_diff, saved$res$plot_edge_diff),
                    paste(tag, "original edge results"))
              previous <- extended$res$pairwise_differences[
                extended$res$pairwise_differences$Metric %in% c("edge", available), , drop = FALSE]
              check(same_rows(previous, saved$res$pairwise_differences), paste(tag, "previous contrasts"))
            } else {
              previous <- extended$res$cs_table[extended$res$cs_table$Metric %in% available, , drop = FALSE]
              check(same_rows(previous, saved$res$cs_table), paste(tag, "previous CS values"))
            }
          }
          view <- module$psynet_bootstrap_view(saved, requested)
          if (identical(procedure, "case") && length(requested)) {
            check(identical(as.character(view$cs_table$Metric), requested), paste(tag, "display ordering"))
            check(all(view$cs_table$At_Grid_Limit[view$cs_table$Metric %in% missing] == "Not computed"),
                  paste(tag, "missing label"))
          }
          check(identical(serialize(saved, NULL), before), paste(tag, "archive was modified by display"))
          plans_checked <- plans_checked + 1L
        }
      }
    }
  }
  for (procedure in c("nonparametric", "case")) {
    for (requested in subsets) {
      for (enabled in c(FALSE, TRUE)) {
        plan <- module$psynet_bootstrap_plan(NULL, procedure, "fixture", 40L, requested, enabled)
        expected <- enabled && (procedure == "nonparametric" || length(requested) > 0L)
        check(identical(plan$run, expected), "An empty cache started the wrong procedure.")
        old <- fixture_cache(metric_names, procedure)
        for (signature in list(list(core = "changed", n = 40L), list(core = "fixture", n = 41L))) {
          changed <- module$psynet_bootstrap_plan(old, procedure, signature$core, signature$n, requested, enabled)
          check(!changed$compatible && identical(changed$missing, requested) &&
                identical(changed$run, expected), "Changed analytical settings reused incompatible results.")
        }
      }
    }
  }
  unavailable <- fixture_cache("strength", "case")
  unavailable$res$cs_table$At_Grid_Limit <- NA
  view <- module$psynet_bootstrap_view(unavailable, c("strength", "expectedInfluence"))
  check(identical(view$cs_table$At_Grid_Limit, c("Unavailable", "Not computed")),
        "Unavailable and uncomputed statistics are not distinguished.")
  message("PASS ", plans_checked, " availability/request/permission plans, cache merges and filtered views.")

  # Native jamovi state restoration exercises YAML clearWith as well as the
  # R controller. Tracing bootnet distinguishes rendering from resampling.
  workspace <- tempfile("psynet-cache-combinations-")
  dir.create(workspace)
  dir.create(file.path(workspace, "resources"))
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  state_file <- file.path(workspace, "state.pb")
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  source_root <- normalizePath(file.path(dirname(script), ".."), mustWork = TRUE)
  data <- read.csv(file.path(source_root, "validation", "datasets", "continuous-200x10.csv"))[, 1:4]
  base <- list(nodes = names(data), measurementLevel = "continuous", estimationMethod = "pcor",
               nBoot = 40L, runBootstrap = TRUE, nCore = 1L, randomSeed = 814L,
               tableNodeMetrics = TRUE, tableCentralityStability = TRUE,
               tableEdgeAccuracy = TRUE, tablePairwiseDifferences = TRUE,
               tableBootstrapDetails = FALSE, plotCentralityRaw = TRUE,
               plotCentralityZ = TRUE, plotEdgeAccuracy = TRUE, plotEdgeDiff = TRUE,
               plotCentralityDiff = TRUE, plotCentralityStability = TRUE)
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
    else stop("Unexpected option type in the test input.")
    pb
  }
  instance <- function(selected, enabled = TRUE, path = state_file, changes = list()) {
    settings <- utils::modifyList(c(base, flags(selected)), changes)
    settings$runBootstrap <- enabled
    options <- do.call(PSYNET::psynetOptions$new, settings)
    packet <- RProtoBuf::new(jamovi.coms.AnalysisOptions)
    packet$names <- names(options$options)
    packet$hasNames <- TRUE
    for (option in options$options) packet$add("options", as_option(option$value))
    options$fromProtoBuf(packet)
    analysis <- PSYNET::psynetClass$new(options, data, datasetId = "cache-test", analysisId = 1L)
    analysis$.setStatePathSource(function() path)
    analysis$.setResourcesPathSource(function(name, suffix) {
      list(rootPath = file.path(workspace, "resources"), relPath = paste0(name, ".", suffix))
    })
    analysis
  }
  calls <- new.env(parent = emptyenv())
  calls$items <- list()
  trace("bootnet", where = asNamespace("bootnet"), print = FALSE,
        tracer = substitute({
          log <- LOG
          log$items[[length(log$items) + 1L]] <- list(type = type, statistics = statistics,
                                                   centrality = computeCentrality,
                                                   n_boot = nBoots, n_core = nCores)
        }, list(LOG = calls)))
  on.exit(untrace("bootnet", where = asNamespace("bootnet")), add = TRUE)
  count <- function() length(calls$items)
  caches <- function(a) list(edge = a$results$bootEdgeState$state, case = a$results$bootCaseState$state)
  run <- function(selected, enabled = TRUE, path = state_file, changes = list()) {
    analysis <- instance(selected, enabled, path, changes)
    analysis$init()
    analysis$.load()
    analysis$postInit()
    invisible(analysis$run())
    check(analysis$complete, paste("Analysis failed:", analysis$results$asString()))
    analysis
  }

  first <- run("strength")
  check(count() == 2L, "The first selected metric did not run both requested procedures.")
  check(identical(calls$items[[1L]]$statistics, c("edge", "strength")) &&
        identical(calls$items[[2L]]$statistics, "strength"),
        "Unselected centralities were requested in the first bootstrap.")
  first_cache <- caches(first)
  check(identical(first_cache$edge$available, "strength") &&
        identical(first_cache$case$available, "strength"), "First-bootstrap availability is incorrect.")
  first$.save()

  # A requested but uncomputed metric is marked while execution is disabled.
  paused <- run(c("strength", "expectedInfluence"), enabled = FALSE)
  check(count() == 2L && identical(caches(paused), first_cache), "Paused selection changed the bootstrap archive.")
  pause_cs <- paused$results$centralityStability$asDF
  check(any(pause_cs$At_Grid_Limit == "Not computed") && paused$results$edgeAccuracy$visible,
        "Paused output did not retain existing results and identify missing ones.")
  paused$.save()

  added <- run("expectedInfluence")
  check(count() == 4L && identical(calls$items[[3L]]$statistics, c("edge", "expectedInfluence")) &&
        identical(calls$items[[4L]]$statistics, "expectedInfluence"),
        "Adding one missing metric computed the wrong statistics.")
  check(identical(caches(added)$edge$res$edge_accuracy_table, first_cache$edge$res$edge_accuracy_table),
        "An additional metric replaced the original edge bootstrap.")
  check(all(vapply(caches(added), function(x) setequal(x$available, metric_names[1:2]), logical(1L))),
        "Adding a metric discarded the deselected metric.")
  added$.save()
  restored <- run(character())
  check(count() == 4L && identical(caches(restored), caches(added)), "Empty selection discarded or recomputed results.")
  restored$.save()
  restored <- run("strength")
  check(count() == 4L && identical(caches(restored), caches(added)), "Reselection did not reuse an earlier metric.")
  restored$.save()

  complete <- run(metric_names)
  check(count() == 6L && setequal(calls$items[[5L]]$statistics, c("edge", "closeness", "betweenness")) &&
        setequal(calls$items[[6L]]$statistics, c("closeness", "betweenness")),
        "Completing the selection recomputed metrics that were already available.")
  complete_cache <- caches(complete)
  check(all(vapply(complete_cache, function(x) setequal(x$available, metric_names), logical(1L))),
        "The accumulated cache is incomplete.")
  check(identical(complete$results$metricsState$state$metrics$eligible_indices, metric_names),
        "The fixture does not exercise all four eligible metrics.")
  invisible(complete$.createImages())
  edge_image <- complete$results$plots$plotEdgeAccuracyImg$filePath
  edge_image_state <- complete$results$plots$plotEdgeAccuracyImg$state
  edge_image_hash <- unname(tools::md5sum(file.path(workspace, "resources", edge_image)))
  difference_states <- stats::setNames(lapply(metric_names, function(metric) {
    complete$results$plots$plotCentralityDiffImgs$get(key = metric)$state
  }), metric_names)
  difference_images <- stats::setNames(lapply(metric_names, function(metric) {
    complete$results$plots$plotCentralityDiffImgs$get(key = metric)$filePath
  }), metric_names)
  check(!is.null(edge_image) && all(vapply(difference_images, function(x) !is.null(x), logical(1L))),
        "The bootstrap image persistence fixture was not rendered.")
  complete$.save()
  full_file <- file.path(workspace, "complete.pb")
  file.copy(state_file, full_file)
  before_transitions <- count()
  transitioned <- 0L
  maximum_response <- 0L

  for (enabled in c(FALSE, TRUE)) {
    for (from in subsets) {
      source <- run(from, enabled, path = full_file)
      from_file <- file.path(workspace, "from.pb")
      source$.setStatePathSource(function() from_file)
      source$.save()
      for (to in subsets) {
        target <- run(to, enabled, path = from_file)
        tag <- paste(paste(from, collapse = ","), "->", paste(to, collapse = ","), enabled)
        check(count() == before_transitions, paste(tag, "restarted bootstrap"))
        check(identical(caches(target), complete_cache), paste(tag, "modified stored results"))
        output <- target$results
        check(output$edgeAccuracy$visible && output$plots$plotEdgeAccuracyImg$visible,
              paste(tag, "hid completed edge output"))
        check(identical(output$centralityStability$visible, length(to) > 0L), paste(tag, "CS visibility"))
        if (length(to)) {
          cs <- output$centralityStability$asDF
          expected <- complete_cache$case$res$cs_table[match(to, complete_cache$case$res$cs_table$Metric), , drop = FALSE]
          check(identical(as.character(cs$Metric), module$psynet_metric_display_name(to)) &&
                identical(cs$CS_cor070, expected$CS_cor070) &&
                identical(cs$Max_Grid_Drop, expected$Max_Grid_Drop), paste(tag, "CS values/order"))
        }
        contrasts <- output$pairwiseDifferences$asDF
        expected <- complete_cache$edge$res$pairwise_differences
        keep <- expected$Metric %in% c("edge", to)
        check(nrow(contrasts) == sum(keep) &&
              identical(contrasts$Difference_A_minus_B, expected$Difference_A_minus_B[keep]) &&
              all(as.character(contrasts$Metric) %in% module$psynet_metric_display_name(c("edge", to))),
              paste(tag, "pairwise values/filtering"))
        check(identical(as.integer(c(output$plots$plotCentralityRawImg$width,
                                      output$plots$plotCentralityRawImg$height)), c(600L, 400L)),
              paste(tag, "fixed figure dimensions"))
        check(identical(output$plots$plotEdgeAccuracyImg$state, edge_image_state),
              paste(tag, "changed the edge figure's numerical source"))
        difference_items <- output$plots$plotCentralityDiffImgs
        check(setequal(as.character(difference_items$itemKeys), metric_names),
              paste(tag, "changed the stable metric image containers"))
        for (metric in metric_names) {
          item <- difference_items$get(key = metric)
          check(identical(item$visible, metric %in% to),
                paste(tag, "displayed the wrong metric image:", metric))
          if (metric %in% to) check(identical(item$state, difference_states[[metric]]),
                paste(tag, "changed the metric figure's numerical source:", metric))
        }
        if (!length(from) && length(to) %in% c(0L, length(metric_names))) {
          invisible(target$.createImages())
          rendered_path <- target$results$plots$plotEdgeAccuracyImg$filePath
          check(!is.null(rendered_path) &&
                identical(unname(tools::md5sum(file.path(workspace, "resources", rendered_path))), edge_image_hash),
                paste(tag, "changed the regenerated edge image"))
          check(count() == before_transitions, paste(tag, "rendering restarted bootstrap"))
        }
        if (!length(from)) {
          size <- length(target$serialize(final = TRUE))
          check(size < 4 * 1024^2 && target$complete, paste(tag, "serialized response limit"))
          maximum_response <- max(maximum_response, size)
        }
        transitioned <- transitioned + 1L
      }
      message("Checked ", transitioned, " of 512 native metric transitions.")
    }
  }
  check(transitioned == 512L, "Not all selection transitions were exercised.")

  # Separate batches must give the same serial-seeded numerical results as
  # requesting all four statistics in one procedure.
  together <- run(metric_names, path = file.path(workspace, "together.pb"))
  check(count() == before_transitions + 2L, "The independent full-selection comparison did not run.")
  comparable <- function(a, b, keys) {
    arrange <- function(x) {
      x <- x[do.call(order, x[keys]), , drop = FALSE]
      rownames(x) <- NULL
      x
    }
    identical(arrange(a), arrange(b))
  }
  together_cache <- caches(together)
  check(comparable(complete_cache$edge$res$pairwise_differences,
                   together_cache$edge$res$pairwise_differences, c("Metric", "Item_A", "Item_B")),
        "Incremental metric batches changed the pointwise differences.")
  check(comparable(complete_cache$case$res$cs_table, together_cache$case$res$cs_table, "Metric") &&
        comparable(complete_cache$case$res$stability_curve, together_cache$case$res$stability_curve,
                   c("Metric", "Drop")), "Incremental metric batches changed stability estimates.")
  check(identical(complete_cache$edge$res$edge_accuracy_table, together_cache$edge$res$edge_accuracy_table),
        "Incremental metric batches changed edge accuracy.")

  # A fresh analysis with no centrality selected performs the edge procedure only.
  empty <- run(character(), path = file.path(workspace, "empty.pb"))
  check(count() == before_transitions + 3L &&
        identical(calls$items[[count()]]$statistics, "edge") &&
        identical(calls$items[[count()]]$centrality, FALSE),
        "An initially empty selection requested centrality statistics.")
  check(is.null(empty$results$bootCaseState$state), "Empty selection created a case-dropping run.")

  message("PASS ", transitioned, " native metric transitions (16 x 16 x Run bootstrap ON/OFF).")
  message("PASS incremental real bootstraps, disabled execution, empty selection, provenance and serialization.")
  message("Largest complete four-node serialized response: ", maximum_response, " bytes.")
}

verify_cache_combinations()
