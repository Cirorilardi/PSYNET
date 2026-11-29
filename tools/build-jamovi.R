# ==============================================================================
# PSYNET: BUILD THE WINDOWS X64 MODULE FOR JAMOVI SOLID 2.7.41
# ==============================================================================

# Developer build from PSYNET's source directory using R >= 4.5 and Node.js 22
# with npm. To install a released module, use jamovi's built-in Side-load.
# For a custom desktop installation set options(jamovi_home = "C:/path/to/jamovi").

build_solid_module <- function() {

  if (.Platform$OS.type != "windows" || getRversion() < "4.5.0")
    stop("For this Windows x64 developer build, use R 4.5 or later on Windows.")
  project <- normalizePath(".", winslash = "/")
  if (!file.exists(file.path(project, "jamovi", "psynet.a.yaml")))
    stop("Open the PSYNET source directory before running this script.")
  node <- Sys.which("node.exe")
  npm <- file.path(dirname(Sys.which("npm.cmd")), "node_modules", "npm", "bin", "npm-cli.js")
  if (!nzchar(node) || !file.exists(npm)) stop("Install Node.js 22 with npm for the developer build.")

  # Select the exact target even when Windows also has a Current installation.
  home <- getOption("jamovi_home")
  if (is.null(home)) {
    roots <- c(Sys.getenv("ProgramFiles"), Sys.getenv("LOCALAPPDATA"),
               file.path(Sys.getenv("LOCALAPPDATA"), "Programs"))
    homes <- unique(unlist(lapply(roots[dir.exists(roots)], list.files,
                                 pattern = "^jamovi", full.names = TRUE, ignore.case = TRUE)))
    # An open Store installation is discoverable without browsing WindowsApps.
    command <- "(Get-Process -Name jamovi -ErrorAction SilentlyContinue | Select-Object -First 1).Path"
    if (nzchar(Sys.which("powershell.exe"))) {
      running <- suppressWarnings(system2("powershell.exe", c("-NoProfile", "-Command", shQuote(command)),
                                          stdout = TRUE, stderr = FALSE))
      running <- trimws(running[nzchar(trimws(running))])
      if (length(running)) homes <- unique(c(homes, dirname(dirname(running))))
    }
  } else homes <- home
  target <- vapply(homes, function(folder) {
    version <- file.path(folder, "Resources", "version")
    file.exists(file.path(folder, "bin", "jamovi.exe")) && file.exists(version) &&
      identical(trimws(readLines(version, n = 1L, warn = FALSE)), "2.7.41.0")
  }, logical(1L))
  if (sum(target) != 1L)
    stop("Select the Solid 2.7.41 .exe installation with options(jamovi_home = 'C:/path/to/jamovi').")
  home <- normalizePath(homes[target], winslash = "/")

  work <- tempfile("psynet-solid-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  old <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old), add = TRUE)

  fetch <- function(url, path, hash) {
    utils::download.file(url, path, mode = "wb", quiet = TRUE)
    if (!identical(unname(tools::sha256sum(path)), hash)) stop("Checksum mismatch for ", basename(path))
  }

  # Use the compiler in the same jamovi commit as the target, with its npm lockfile.
  revision <- "deefb75c60befa610e2995603a5bf268ef20a484"
  archive <- file.path(work, "jamovi-solid.tar.gz")
  fetch(paste0("https://codeload.github.com/jamovi/jamovi/tar.gz/", revision), archive,
        "3f859e53e703ae29358d52cdc05b0452b5c5585489bb5e9acc8b233508398930")
  compiler_folder <- paste0("jamovi-", revision, "/jamovi-compiler")
  members <- utils::untar(archive, list = TRUE)
  utils::untar(archive, files = members[startsWith(members, paste0(compiler_folder, "/"))], exdir = work)
  compiler <- file.path(work, compiler_folder)
  oldwd <- setwd(compiler)
  on.exit(setwd(oldwd), add = TRUE, after = FALSE)
  if (system2(node, c(shQuote(npm), "ci", "--omit=dev", "--ignore-scripts", "--no-audit", "--no-fund")) != 0L)
    stop("Could not install the pinned Solid compiler dependencies.")
  setwd(project)

  # Stage a clean project so previous Windows builds cannot contaminate the JMO.
  stage <- file.path(work, "PSYNET")
  dir.create(stage)
  source_files <- c("DESCRIPTION", "LICENSE", "NAMESPACE", ".Rbuildignore", "R", "man", "inst", "data", "jamovi")
  if (!all(file.copy(file.path(project, source_files), stage, recursive = TRUE)))
    stop("Could not copy the module source into the build directory.")
  generated <- file.path(work, "generated")
  module <- file.path(work, "module", "PSYNET")
  for (helper in c("prepare-psynet.mjs", "make-stage.mjs")) {
    if (!file.copy(file.path(project, "tools", helper), compiler)) stop("Could not stage the compiler helper.")
  }
  run <- function(executable, arguments) {
    code <- system2(executable, vapply(arguments, shQuote, character(1)))
    if (code != 0L) stop("Build command failed (exit ", code, "): ", basename(executable))
  }
  run(node, c(file.path(compiler, "prepare-psynet.mjs"), stage, generated))
  for (header in c("00jmv.R", "psynet.h.R"))
    if (!file.copy(file.path(generated, header), file.path(stage, "R", header), overwrite = TRUE))
      stop("Could not stage the generated R header.")
  run(node, c(file.path(compiler, "make-stage.mjs"), stage, generated, module))
  library <- file.path(module, "R")
  dir.create(library, recursive = TRUE)
  packages <- utils::read.delim(file.path(project, "tools", "windows-solid-packages.tsv"),
                                colClasses = "character", check.names = FALSE)
  for (i in seq_len(nrow(packages))) {
    p <- packages[i, ]
    filename <- paste0(p$package, "_", p$version, ".zip")
    url <- paste("https://packagemanager.posit.co/cran", p$snapshot, "bin/windows/contrib/4.5", filename,
                 sep = "/")
    binary <- file.path(work, filename)
    fetch(url, binary, p$sha256)
    utils::unzip(binary, exdir = library)
  }

  version <- read.dcf(file.path(project, "DESCRIPTION"), fields = "Version")[1L]
  destination <- file.path(project, paste0("PSYNET_", version, "_Windows_x64_Solid_2.7.41.jmo"))
  host_r <- file.path(home, "Frameworks", "R", "bin", "x64", "Rscript.exe")
  run(host_r, c("--vanilla", file.path(project, "tools", "bundle-solid.R"),
                home, stage, module, destination))
  message("Windows Solid module: ", destination)
}

build_solid_module()
