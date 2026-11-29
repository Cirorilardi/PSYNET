psynetTable <- R6::R6Class(
  "psynetTable",
  inherit = jmvcore::Table,
  public = list(
    initialize = function(...) {
      super$initialize(...)
      self$.update()
    },

    addRow = function(rowKey, values = list()) {
      valid_values <- all(vapply(values, function(value) {
        is.null(value) || (is.atomic(value) && length(value) == 1L)
      }, logical(1)))
      if (!identical(rowKey, as.integer(private$.rowCount + 1L)) || !valid_values) {
        return(super$addRow(rowKey, values))
      }

      private$.rowKeys[[length(private$.rowKeys) + 1L]] <- rowKey
      private$.rowCount <- private$.rowCount + 1
      private$.rowNames <- if (private$.rowCount == 1) as.character(rowKey) else
        c(private$.rowNames, as.character(rowKey))
      for (column in private$.columns) {
        if (column$name %in% names(values)) {
          column$addCell(values[[column$name]], .key = rowKey, .index = private$.rowCount)
        } else {
          column$addCell(.key = rowKey, .index = private$.rowCount)
        }
      }
      invisible(NULL)
    },

    fromProtoBuf = function(element, oChanges, vChanges) {
      changed <- length(oChanges) > 0L || length(vChanges) > 0L
      if (changed && identical(private$.clearWith, "*")) return(invisible(NULL))
      if (any(oChanges %in% private$.clearWith)) return(invisible(NULL))
      for (name in private$.clearWith) {
        option <- private$.options$option(name)
        if (!is.null(option) && any(vChanges %in% option$vars)) return(invisible(NULL))
      }

      saved <- element$table
      columns <- saved$columns
      row_names <- saved$rowNames
      row_count <- length(row_names)
      column_names <- vapply(columns, function(column) column$name, character(1))
      valid_rows <- identical(row_names, as.character(seq_len(row_count)))
      valid_columns <- !anyDuplicated(column_names) &&
        all(vapply(columns, function(column) length(column$cells) == row_count, logical(1)))

      if (!length(private$.columns) && length(columns) && valid_rows && valid_columns) {
        # PSYNET tables use sequential integer row keys. Restore their existing
        # wire schema before native cell loading, without duplicating table data.
        private$.rowKeys <- as.list(seq_len(row_count))
        private$.rowNames <- row_names
        private$.rowCount <- as.numeric(row_count)
        private$.swapRowsColumns <- saved$swapRowsColumns
        for (column in columns) {
          visible <- column$visible %in% c(0L, 2L)
          restored <- self$addColumn(
            name = column$name,
            title = column$title,
            superTitle = if (nzchar(column$superTitle)) column$superTitle else NULL,
            visible = visible,
            type = column$type,
            format = column$format,
            combineBelow = column$combineBelow,
            sortable = column$sortable
          )
          if (identical(column$visible, 2L)) restored$setVisible(TRUE)
        }
      }

      same_schema <- valid_rows && valid_columns && identical(private$.rowsExpr, "0") &&
        identical(names(private$.columns), column_names) &&
        identical(private$.rowNames, row_names)

      if (same_schema) {
        # Matching schemas allow positional cell loading without a row-name search.
        private$.rowNames <- character()
        tryCatch(
          super$fromProtoBuf(element, oChanges, vChanges),
          finally = { private$.rowNames <- row_names }
        )
      } else {
        super$fromProtoBuf(element, oChanges, vChanges)
      }

      if (same_schema) {
        for (i in seq_along(columns)) {
          column <- columns[[i]]
          cells <- column$cells
          restored <- private$.columns[[i]]
          for (j in seq_len(row_count)) {
            cell <- restored$getCell(j)
            cell$fromProtoBuf(cells[[j]])
            cell$format <- cells[[j]]$format
            if (identical(cell$value, NA)) {
              if (identical(restored$type, "integer")) cell$value <- NA_integer_
              if (identical(restored$type, "text")) cell$value <- NA_character_
            }
          }
          if (isTRUE(column$hasSortKeys)) {
            restored$setSortKeys(vapply(restored$cells, function(cell) cell$sortKey, numeric(1)))
          }
        }
        private$.footnotesUpdated <- FALSE
        for (note in saved$notes) self$setNote(note$key, note$note, init = note$init)
        note_keys <- vapply(saved$notes, function(note) note$key, character(1))
        private$.notes <- private$.notes[unique(c(note_keys, names(private$.notes)))]
      }
      invisible(NULL)
    }
  )
)

psynet_prepare_tables <- function(results, clear_with) {
  for (id in names(clear_with)) {
    table <- results$get(id)
    if (is.null(table) || inherits(table, "psynetTable")) next
    results$add(psynetTable$new(
      options = table$options,
      name = id,
      title = table$title,
      visible = table$visible,
      clearWith = as.list(clear_with[[id]]),
      refs = table$getRefs()
    ))
  }
  invisible(NULL)
}
