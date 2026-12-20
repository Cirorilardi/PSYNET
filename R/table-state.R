psynet_matrix_keys <- function(nodes) {
  # 0.21.33 exposed these keys in $asDF. Square brackets denote jamovi
  # column folds; object prototype properties cannot be renderer keys.
  keys <- c("Node", as.character(nodes))
  js_properties <- c("__proto__", "constructor", "toString", "valueOf", "hasOwnProperty",
                     "isPrototypeOf", "propertyIsEnumerable", "toLocaleString",
                     "__defineGetter__", "__defineSetter__", "__lookupGetter__", "__lookupSetter__")
  reserved <- which(grepl("[", keys, fixed = TRUE) | keys %in% js_properties)
  keys[reserved] <- paste0(".psynet_node_", reserved)
  make.unique(keys)
}

psynet_prepare_tables <- function(results, options) {
  nodes <- options$nodes
  matrix_keys <- psynet_matrix_keys(nodes)[-1L]
  for (id in c("corrMatrixR", "partialCorrW", "precisionK")) {
    table <- results$get(id)
    for (i in seq_along(nodes)) {
      name <- matrix_keys[i]
      column <- table$columns[[name]]
      if (is.null(column))
        column <- table$addColumn(name = name, title = "", type = "number")
      # User-supplied names are literal. addColumn() translates bracketed context.
      column$setTitle(nodes[i])
    }
  }

  metric_columns <- list(
    computeDegree = "Degree", computeNodeMeanWeight = "Node_Mean_Weight",
    computeStrength = c("Strength_Raw", "Strength_Z"),
    computeExpectedInfluence = c("ExpectedInf_Raw", "ExpectedInf_Z"),
    computeCloseness = c("Closeness_Raw", "Closeness_Z"),
    computeBetweenness = c("Betweenness_Raw", "Betweenness_Z"),
    computePredictability = "R2_Apparent_Exact"
  )
  table <- results$nodeMetrics
  for (option in names(metric_columns)) {
    if (!isTRUE(options$get(option))) next
    if (identical(option, "computePredictability") &&
        !identical(options$measurementLevel, "continuous")) next
    for (name in metric_columns[[option]]) {
      if (is.null(table$columns[[name]])) {
        table$addColumn(name = name, title = unname(psynet_col_titles[[name]]),
                        type = if (identical(name, "Degree")) "integer" else "number")
      }
    }
  }

  invisible(NULL)
}

psynet_fill_table <- function(results, id, data, preserve_col_names = FALSE,
                              note_key = NULL, note_text = NULL) {
  table <- results$get(id)
  if (is.null(data) || !nrow(data)) {
    table$setVisible(FALSE)
    return(invisible(NULL))
  }
  if (identical(id, "pairwiseDifferences") && "CI_Excludes_Zero" %in% names(data)) {
    significant <- data$CI_Excludes_Zero
    data$CI_Excludes_Zero <- ifelse(is.na(significant), "Unavailable", ifelse(significant, "Yes", "No"))
  }
  if (identical(id, "codingTable")) {
    code <- data$Code
    whole <- is.numeric(code) && all(is.na(code) | (is.finite(code) & abs(code - round(code)) < 1e-12))
    type <- if (whole) "integer" else "number"
    if (!identical(table$columns$Code$type, type))
      table$addColumn(name = "Code", title = "Code", type = type)
  }

  labels <- names(data)
  keys <- if (preserve_col_names) psynet_matrix_keys(labels[-1L]) else labels
  if (!all(keys %in% names(table$columns))) {
    stop("The output table schema does not match the available results: ", id, call. = FALSE)
  }
  for (name in names(table$columns)) table$columns[[name]]$setVisible(name %in% keys)
  for (j in seq_along(data)) {
    x <- data[[j]]
    type <- table$columns[[keys[j]]]$type
    if (identical(type, "integer") && is.numeric(x)) {
      data[[j]] <- as.integer(round(x))
    } else if (identical(type, "text")) {
      data[[j]] <- as.character(x)
    }
  }
  names(data) <- keys

  if (preserve_col_names) {
    for (i in seq_len(nrow(data))) {
      table$setRow(rowNo = i, values = as.list(data[i, , drop = FALSE]))
    }
  } else if (id %in% c("nodeDiagnostics", "nodeMetrics")) {
    for (i in seq_len(nrow(data))) {
      table$setRow(rowKey = as.character(data$Node[i]), values = as.list(data[i, , drop = FALSE]))
    }
  } else {
    # Solid has no public delete-one-row or bulk append. Reuse positional
    # native rows when updated results have the same size or grow.
    if (table$rowCount > nrow(data)) table$deleteRows()
    existing <- as.integer(table$rowCount)
    for (i in seq_len(existing)) table$setRow(rowNo = i, values = lapply(data, `[[`, i))
    for (offset in seq_len(nrow(data) - existing)) {
      i <- existing + offset
      table$addRow(rowKey = i, values = lapply(data, `[[`, i))
    }
  }
  table$setVisible(TRUE)
  if (!is.null(note_key)) {
    table$setNote(note_key, if (length(note_text) && nzchar(note_text)) note_text else NULL, init = FALSE)
  }
  invisible(NULL)
}

psynet_sync_notices <- function(group, options, info = character(), warnings = character(), errors = character()) {
  group$clear()
  messages <- list(INFO = unique(info), WARNING = unique(warnings), ERROR = unique(errors))
  for (level in names(messages)) {
    for (message in messages[[level]]) {
      if (is.na(message) || !nzchar(message)) next
      group$add(jmvcore::Notice$new(
        options = options, name = paste0("notice_", psynet_hash(level, message)),
        title = "", type = jmvcore::NoticeType[[level]],
        content = psynet_escape_html(message), clearWith = character()
      ))
    }
  }
  group$setVisible(length(group$items) > 0L)
  invisible(NULL)
}
