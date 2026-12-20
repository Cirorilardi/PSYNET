# Measure native protobuf sizes using real pcor bootstrap results, while
# avoiding the quadratic initial Table$addRow path for the full contrast table.
# Run from a source checkout with its PSYNET package installed.
args <- commandArgs(trailingOnly = TRUE)
nodes <- if (length(args)) as.integer(args[1L]) else 20L
stopifnot(nodes >= 4L, nodes <= 30L)
file_arg <- grep("^--file=", commandArgs(), value = TRUE)
root <- normalizePath(file.path(dirname(sub("^--file=", "", file_arg)), ".."))
source(file.path(root, "tests", "testthat", "helper-native.R"))

measure <- function() {
  set.seed(1403)
  input <- as.data.frame(matrix(stats::rnorm(200L * nodes), nrow = 200L))
  names(input) <- sprintf("item%02d", seq_len(nodes))
  fixture <- list(data = input, core = list(node_names = names(input)), metric_settings = list())
  flags <- stats::setNames(as.list(rep(FALSE, length(PSYNET:::psynet_metric_options))),
                           unname(PSYNET:::psynet_metric_options))
  changes <- c(list(measurementLevel = "continuous", missingMethod = "listwise",
                    useNpn = FALSE, estimationMethod = "pcor", randomSeed = 814L,
                    nBoot = 40L, nCore = 1L, runBootstrap = TRUE,
                    tablePairwiseDifferences = FALSE), flags)
  directory <- tempfile("psynet-large-wire-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  a <- native_instance(directory, fixture, changes)$analysis
  a$init()
  a$postInit()
  a$run()
  stopifnot(a$complete)
  native <- a$serialize(final = TRUE, createErrorOnFailure = FALSE)
  stopifnot(length(native) > 0L)
  a$.save()
  results <- a$results
  rows <- PSYNET:::psynet_format_metric_column(results$bootEdgeState$state$res$pairwise_differences)
  stopifnot(nrow(rows) == choose(choose(nodes, 2L), 2L))
  cat(sprintf("Actual native response with contrast table off: %d bytes; %d computed contrasts\n",
              length(native), nrow(rows)))

  # Each cell is written by PSYNET's normal table writer and serialized by
  # Solid. Concatenate its native column messages and give rows the same
  # positional JSON keys created by Table$addRow for a single large table.
  starts <- seq.int(1L, nrow(rows), by = 64L)
  blocks <- vector("list", length(starts))
  table <- results$pairwiseDifferences
  for (j in seq_along(starts)) {
    block <- rows[starts[j]:min(nrow(rows), starts[j] + 63L), , drop = FALSE]
    PSYNET:::psynet_fill_table(results, "pairwiseDifferences", block, note_key = "significance",
      note_text = "Significant indicates that the pointwise 95% bootstrap interval for the difference excludes zero. No adjustment for multiple comparisons is applied.")
    template <- table$asProtoBuf(incAsText = TRUE, status = jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE)
    blocks[[j]] <- lapply(template$table$columns, function(column) column$cells)
  }
  tab <- template$table
  cols <- tab$columns
  for (i in seq_along(cols)) {
    col <- cols[[i]]
    col$cells <- do.call(c, lapply(blocks, `[[`, i))
    cols[[i]] <- col
  }
  tab$rowNames <- as.character(seq_len(nrow(rows)))
  tab$columns <- cols
  template$table <- tab
  response <- RProtoBuf::read(jamovi.coms.AnalysisResponse, native)
  options <- response$options
  opts <- options$options
  index <- match("tablePairwiseDifferences", options$names)
  opts[[index]]$o <- 1L
  options$options <- opts
  response$options <- options
  element <- response$results
  group <- element$group
  elements <- group$elements
  index <- match("pairwiseDifferences", vapply(elements, function(item) item$name, character(1)))
  elements[[index]] <- template
  group$elements <- elements
  element$group <- group
  response$results <- element
  packet <- response$serialize(NULL)
  decoded <- RProtoBuf::read(jamovi.coms.AnalysisResponse, packet)
  final_table <- decoded$results$group$elements[[index]]$table
  counts <- vapply(final_table$columns, function(col) col$size("cells"), integer(1L))
  stopifnot(decoded$status == jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE,
            all(counts == nrow(rows)), length(final_table$rowNames) == nrow(rows))
  if (nodes <= 6L) {
    visible <- native_instance(directory, fixture, utils::modifyList(changes, list(tablePairwiseDifferences = TRUE)))$analysis
    visible$init()
    visible$.load()
    visible$postInit()
    visible$run()
    full <- RProtoBuf::read(jamovi.coms.AnalysisResponse, visible$serialize(final = TRUE, createErrorOnFailure = FALSE))
    check <- full$results$group$elements[[index]]
    stopifnot(identical(check$table$serialize(NULL), final_table$serialize(NULL)))
    cat("Confirmed byte-for-byte table equality with one ordinary native table.\n")
  }
  cat(sprintf("All %d rows, %d native columns: %d table bytes, %d composed AnalysisResponse bytes; target %d\n",
              nrow(rows), length(counts), length(tab$serialize(NULL)), length(packet), 4L * 1024L^2L))
  cat("These sizes measure the serialized response. Table construction time is not measured.\n")
}
measure()
