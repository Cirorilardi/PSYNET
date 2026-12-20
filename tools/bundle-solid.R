# Run using the Rscript supplied by the selected jamovi desktop.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L, .Platform$OS.type == "windows", getRversion() == "4.5.0")
home_dir <- args[1L]
project <- args[2L]
module <- args[3L]
output <- args[4L]
library_dir <- file.path(module, "R")
host_libs <- file.path(home_dir, "Resources", "modules", c("base", "jmv"), "R")
.libPaths(c(library_dir, host_libs), include.site = FALSE)
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = ";"),
           R_LIBS_SITE = paste(host_libs, collapse = ";"), R_LIBS_USER = "")
stopifnot(packageVersion("bootnet") == "1.8", packageVersion("jmvcore") == "2.7.35")

# Install in a child process because the R installation entry point exits on completion.
exe <- file.path(R.home("bin"), "R.exe")
status <- system2(exe, c("CMD", "INSTALL", shQuote(paste0("--library=", library_dir)),
                        "--no-help", "--no-demo", "--no-html", "--no-docs", "--no-multiarch", shQuote(project)))
if (status != 0L) stop("The Windows R package installation failed.")
stopifnot(packageVersion("PSYNET", lib.loc = library_dir) == read.dcf(file.path(project, "DESCRIPTION"))[1, "Version"])
archive <- tempfile("psynet-", dirname(output), ".zip")
zip::zipr(archive, "PSYNET", root = dirname(module), mode = "mirror", include_directories = FALSE)
contents <- utils::unzip(archive, list = TRUE)$Name
stopifnot(all(c("PSYNET/jamovi.yaml", "PSYNET/ui/psynet.js", "PSYNET/R/PSYNET/R/PSYNET.rdb") %in% contents))
if (!file.copy(archive, output, overwrite = TRUE)) stop("Could not write ", output)
unlink(archive)
