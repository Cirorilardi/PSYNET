\name{psynet}
\alias{psynet}
\alias{psynetClass}
\alias{psynetOptions}
\alias{psynetResults}
\title{Psychometric Network Analysis}
\description{
Estimates a cross-sectional Gaussian graphical model for independent
observations using the PSYNET analytical workflow. In jamovi, select at least
three variables in Network nodes and configure the measurement level, estimator,
node metrics, tables, plots, and optional bootstrap procedures.
}
\details{
The default analysis estimates an EBICglasso network from polychoric
correlations using listwise deletion, EBIC gamma 0.50, and point estimates
only. Initial outputs display Global Network Summary and the Network Plot.
Ordinal Category Coding and all other tables and figures are
individually selectable via independent checkboxes without recomputing cached
stages.

To run nonparametric edge-weight accuracy and case-dropping centrality
stability bootstraps, set the positive integer \code{nBoot} (default 1000)
and enable \code{runBootstrap}. Bootstrap is disabled by default. Opening or exporting
an earlier analysis converts its saved text count before option validation.
Valid positive integers are preserved and an empty or invalid count becomes
1000. Either migration switches off \code{runBootstrap}. Enable it again to
request new samples. Continuous data
additionally support rank-based normal scores (NPN), two-stage FIML,
apparent predictability (\eqn{R^2}), Shapiro--Wilk tests, and Mardia's
multivariate normality diagnostics.

Completed bootstrap statistics remain cached when their metrics are deselected.
Reselecting compatible statistics reuses their results. Disabling
\code{runBootstrap} prevents new resampling while keeping completed results
available. The optional Bootstrap Details table records the settings and software
used for each completed procedure. Inferential tables and figures whose saved
settings are incompatible with the current analysis are hidden. The cached
results remain available when matching settings are restored. Temporary input
errors preserve completed bootstrap results. Contextual notes describe the
applied transformation, apparent predictability scale, polychoric model,
one-step expected influence, and interpretation of the SD--Strength diagnostic.
}
\value{
An analysis results group containing native jamovi tables and figures. For
example, \code{results$networkSummary$asDF} returns one row with native typed fields such as
\code{value[Possible Edges]}. The jamovi results viewer folds these fields into
Section, Metric and Value columns. The expression \code{results$nodeMetrics$asDF} returns the Node Metrics table when
enabled.
}
\examples{
\dontrun{
x <- read.csv(system.file("extdata", "ordinal-example.csv", package = "PSYNET"))
results <- psynet(
    data = x,
    nodes = c("item1", "item2", "item3", "item4", "item5", "item6", "item7"),
    tableNodeMetrics = TRUE
)
results$nodeMetrics$asDF
}
}
