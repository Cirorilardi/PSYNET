# Shared verification paths and result inspection.
psynet_verify_source_root <- function() {
  script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(script)) return(dirname(dirname(normalizePath(sub("^--file=", "", script[[1L]]), mustWork = TRUE))))
  normalizePath(getwd(), mustWork = TRUE)
}

psynet_verify_reference <- function(root = psynet_verify_source_root()) {
  configured <- Sys.getenv("PSYNET_ORACLE_DIR", "")
  directory <- if (nzchar(configured)) configured else
    file.path(root, "tests", "testthat", "fixtures", "oracle-0.21.33")
  directory <- normalizePath(directory, mustWork = TRUE)
  expected <- c(PSYNET_main.R = "ba6171f31381805ecde54e5264d177de6e08d151924eae1dd50b1e5e7d243742",
    PSYNET_functions.R = "82e5f0549002c9a19762f6bdf2c6deccdafda6197fad9286093dfc029c1d7d0b")
  actual <- vapply(names(expected), function(name)
    digest::digest(file = file.path(directory, name), algo = "sha256"), character(1))
  stopifnot(identical(actual, expected))
  directory
}

psynet_verify_notice_text <- function(element) {
  if (inherits(element, "Notice")) return(element$content)
  if (inherits(element, "Group") || inherits(element, "Array")) {
    return(unlist(lapply(element$items, psynet_verify_notice_text), use.names = FALSE))
  }
  character()
}
