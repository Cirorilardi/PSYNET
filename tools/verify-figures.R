# ==============================================================================
# PSYNET: NATIVE FIGURE RENDERING VERIFICATION
# ==============================================================================

.verification_script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
.verification_tools <- if (length(.verification_script)) dirname(normalizePath(
  sub("^--file=", "", .verification_script[[1L]]), mustWork = TRUE)) else file.path(getwd(), "tools")
source(file.path(.verification_tools, "verify-reference.R"), local = TRUE)


# Install PSYNET, then run: Rscript tools/verify-figures.R
# Exercises unified variable distributions, network plot modes (Variable Names
# vs Numbered Nodes with Legend, per-variable colors, opt-in title, layouts),
# compact side-by-side centrality profiles, and bootstrap plots.

verify_figures <- function() {

  module <- asNamespace("PSYNET")
  work <- tempfile("psynet-figure-tests-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  render_check <- function(state, id, filename, style = list()) {
    before <- .Random.seed
    path <- file.path(work, filename)
    height <- if (id %in% c("centralityRaw", "centralityZ")) 400L else 450L
    grDevices::png(path, width = 600L, height = height, res = 96, bg = "white")
    tryCatch(module$psynet_draw_figure(state, id, style), finally = grDevices::dev.off())
    stopifnot(file.exists(path), file.size(path) > 1000, identical(before, .Random.seed))
  }

  distribution_parity <- function(data, level, npn = FALSE) {
    reference <- new.env(parent = globalenv())
    sys.source(file.path(psynet_verify_reference(), "PSYNET_functions.R"), envir = reference)
    reference$measurement_level <- level
    record <- new.env(parent = emptyenv())
    reset <- function() record$hist <- record$bars <- record$density <- record$lines <- list()
    reset()
    invisible(suppressMessages(trace("hist.default", where = asNamespace("graphics"),
      exit = bquote({ r <- .(record); r$hist[[length(r$hist) + 1L]] <-
        list(histogram = returnValue(), fill = col, title = main, ylab = ylab) }), print = FALSE)))
    invisible(suppressMessages(trace("barplot.default", where = asNamespace("graphics"),
      tracer = bquote({ r <- .(record); r$bars[[length(r$bars) + 1L]] <-
        list(counts = height, fill = col, border = border, title = main, ylab = ylab) }), print = FALSE)))
    invisible(suppressMessages(trace("density.default", where = asNamespace("stats"),
      exit = bquote({ r <- .(record); r$density[[length(r$density) + 1L]] <-
        returnValue()[c("x", "y")] }), print = FALSE)))
    invisible(suppressMessages(trace("lines.default", where = asNamespace("graphics"),
      tracer = bquote({ r <- .(record); r$lines[[length(r$lines) + 1L]] <-
        list(...)[c("col", "lwd")] }), print = FALSE)))
    on.exit({
      for (fun in c("hist.default", "barplot.default", "lines.default"))
        suppressMessages(untrace(fun, where = asNamespace("graphics")))
      suppressMessages(untrace("density.default", where = asNamespace("stats")))
    }, add = TRUE)
    grDevices::pdf(NULL, width = 600 / 96, height = 450 / 96)
    on.exit(grDevices::dev.off(), add = TRUE)
    reference$plot_distributions(data, "Variable Distributions")
    expected <- as.list(record)
    reset()
    module$psynet_draw_distributions(data, level, use_npn = npn)
    stopifnot(identical(expected, as.list(record)),
              length(if (level == "ordinal") record$bars else record$hist) == ncol(data))
  }

  # --- A. Continuous data with NPN and apparent predictability ---

  set.seed(42)
  latent <- rnorm(110L)
  continuous <- data.frame(
    Var_A = latent + rnorm(110L),
    Var_B = latent + rnorm(110L),
    Var_C = -latent + rnorm(110L),
    Var_D = latent / 3 + rnorm(110L)
  )
  fit_cont <- module$psynet_fit(continuous, list(
    node_names = names(continuous),
    estimation_method = "pcor",
    measurement_level = "continuous",
    use_npn = TRUE,
    compute_expected_influence = TRUE,
    compute_closeness = TRUE,
    compute_betweenness = TRUE,
    compute_predictability = TRUE,
    n_boot = 0L
  ))

  render_check(fit_cont, "distributions", "cont_npn_dist.png")
  render_check(fit_cont, "centralityRaw", "cont_cent_raw.png")
  render_check(fit_cont, "centralityZ", "cont_cent_z.png")
  distribution_parity(fit_cont$analysis_data, "continuous")
  distribution_parity(fit_cont$transformed_data, "continuous", npn = TRUE)

  # Compare the actual standalone profile AST, including all 16 metric selections.
  script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  tools_dir <- if (length(script)) dirname(normalizePath(sub("^--file=", "", script[[1L]]))) else "tools"
  profile_checks <- new.env(parent = globalenv())
  sys.source(file.path(tools_dir, "verify-centrality-profiles.R"), envir = profile_checks)
  profile_checks$verify_centrality_profiles(states = list(continuous = fit_cont), include_fixtures = FALSE)

  for (layout in c("circle", "spring", "mds")) {
    for (mode in c("names", "numbered")) {
      style <- list(
        netLayout = layout,
        nodeLabelMode = mode,
        customNetworkTitle = if (mode == "numbered") "Neuropsychological Network" else "",
        nodeColors = list(
          list(var = "Var_A", color = "#1F77B4"),
          list(var = "Var_B", color = "#E64B35")
        ),
        posEdgeColor = "#008080",
        negEdgeColor = "#CC3311",
        nodeShape = "circle",
        nodeSize = 8,
        bgColor = "#FFFFFF",
        pieColor = "#228B22",
        edgeMinimum = 0.05,
        curvedEdges = FALSE,
        showPredictabilityRings = TRUE
      )
      render_check(fit_cont, "network", paste0("cont_", layout, "_", mode, ".png"), style)
    }
  }
  message("PASS continuous figures (NPN distributions, network modes/colors, centrality profiles).")

  # Partial color overrides preserve the default fill for unselected nodes.
  for (background in c("white", "gray", "#FFF8DC")) {
    colors <- module$psynet_resolve_node_colors(
      c("A", "B", "C"), list(list(var = "B", color = "#1F77B4")), "theme", background
    )
    stopifnot(identical(colors, c(background, "#1F77B4", background)))
  }
  colour_warning <- character()
  invalid_colour <- withCallingHandlers(module$psynet_color("#12345Z"), warning = function(w) {
    colour_warning <<- c(colour_warning, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  stopifnot(is.null(module$psynet_color("")), is.null(module$psynet_color("theme")),
            identical(module$psynet_color("#3477AE"), "#3477AE"),
            is.null(invalid_colour), length(colour_warning) == 1L,
            grepl("default color", colour_warning, fixed = TRUE))

  # --- B. Ordinal data with bootstrap figures ---

  set.seed(4234)
  latent <- rnorm(220L)
  ordinal <- as.data.frame(replicate(4L, as.integer(cut(
    0.9 * latent + rnorm(220L),
    c(-Inf, -0.8, 0, 0.8, Inf)
  ))))
  names(ordinal) <- paste0("Item_", seq_len(4L))
  fit_ord <- module$psynet_fit(ordinal, list(
    node_names = names(ordinal),
    estimation_method = "lasso",
    measurement_level = "ordinal",
    compute_expected_influence = TRUE,
    n_boot = 40L
  ))
  distribution_parity(fit_ord$analysis_data, "ordinal")

  for (id in module$psynet_figure_ids(fit_ord)) {
    render_check(fit_ord, id, paste0("ord_", id, ".png"))
  }
  message("PASS ordinal and bootstrap figures.")
}

verify_figures()
