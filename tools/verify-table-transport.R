# From the source directory, run Rscript tools/verify-table-transport.R [nodes] [padding].
# An optional node-label padding length exercises the size of the full
# response without changing any input value or dropping any contrast.
args <- commandArgs(trailingOnly = TRUE)
nodes <- if (length(args)) as.integer(args[1L]) else 8L
padding <- if (length(args) > 1L) as.integer(args[2L]) else 0L
stopifnot(nodes %in% 3:10, padding >= 0L)
file_arg <- grep("^--file=", commandArgs(), value = TRUE)
root <- normalizePath(file.path(dirname(sub("^--file=", "", file_arg)), ".."))
source(file.path(root, "tests", "testthat", "helper-native.R"))
input <- utils::read.csv(file.path(root, "validation", "datasets", "continuous-200x10.csv"))
input <- input[, seq_len(nodes), drop = FALSE]
names(input) <- paste0(names(input), strrep("x", padding))
fixture <- list(data = input, core = list(node_names = names(input)), metric_settings = list())
flags <- as.list(rep(FALSE, length(PSYNET:::psynet_metric_options)))
names(flags) <- unname(PSYNET:::psynet_metric_options)
changes <- c(list(measurementLevel = "continuous", missingMethod = "listwise",
                  useNpn = FALSE, estimationMethod = "pcor", randomSeed = 814L,
                  nBoot = 40L, nCore = 1L, runBootstrap = TRUE), flags)
elapsed <- function(expression) unname(system.time(force(expression))[["elapsed"]])
verify <- function() {
  directory <- tempfile("psynet-table-transport-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  a <- native_instance(directory, fixture, changes)$analysis
  a$init()
  a$postInit()
  analysis_seconds <- elapsed(a$run())
  stopifnot(a$complete)
  rows <- a$results$pairwiseDifferences$asDF
  edges <- choose(nodes, 2L)
  stopifnot(nrow(rows) == choose(edges, 2L))
  archive <- a$results$bootEdgeState$state
  second_seconds <- elapsed(a$postInit())
  stopifnot(identical(rows, a$results$pairwiseDifferences$asDF),
            identical(archive, a$results$bootEdgeState$state))
  wire_seconds <- elapsed(packet <- a$serialize(final = TRUE, createErrorOnFailure = FALSE))
  stopifnot(length(packet) > 0L)
  read <- RProtoBuf::read(jamovi.coms.AnalysisResponse, packet)
  stopifnot(read$status == jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE,
            !nzchar(read$error$message))
  for (item in read$results$group$elements) {
    if (item$name == "pairwiseDifferences") {
      stopifnot(length(item$table$rowNames) == nrow(rows))
      break
    }
  }
  stopifnot(item$name == "pairwiseDifferences")
  a$.save()
  restored <- native_instance(directory, fixture, utils::modifyList(changes, list(nodeColor = "steelblue")))$analysis
  restored$init()
  restored$.load()
  restore_seconds <- elapsed(restored$postInit())
  stopifnot(identical(rows, restored$results$pairwiseDifferences$asDF),
            identical(archive, restored$results$bootEdgeState$state))
  without_state <- a$serialize(final = TRUE, createErrorOnFailure = FALSE, includeState = FALSE)
  stopifnot(length(without_state) > 0L)
  hidden <- native_instance(directory, fixture, utils::modifyList(changes, list(tablePairwiseDifferences = FALSE)))$analysis
  hidden$init()
  hidden$.load()
  hidden$postInit()
  hidden$run()
  stopifnot(hidden$complete, !hidden$results$pairwiseDifferences$visible,
            identical(archive, hidden$results$bootEdgeState$state))
  hidden_packet <- hidden$serialize(final = TRUE, createErrorOnFailure = FALSE)
  stopifnot(length(hidden_packet) > 0L)
  cat(sprintf("PSYNET %s, R %s, jmvcore %s; %d nodes, %d edge contrasts, %d padding characters per label\n",
              as.character(utils::packageVersion("PSYNET")), getRversion(),
              as.character(utils::packageVersion("jmvcore")), nodes, nrow(rows), padding))
  cat(sprintf("Analysis %.3f s; repeat postInit %.3f s; reopened postInit %.3f s; serialize %.3f s\n",
              analysis_seconds, second_seconds, restore_seconds, wire_seconds))
  cat(sprintf("Without opaque state %d bytes; with Pairwise differences hidden and state retained %d bytes\n",
              length(without_state), length(hidden_packet)))
  cat(sprintf("Complete AnalysisResponse (including state) %d bytes; 4 MiB = %d bytes; %s\n",
              length(packet), 4L * 1024L^2L,
              if (length(packet) < 4L * 1024L^2L) "below limit" else "at or above limit"))
}
verify()
