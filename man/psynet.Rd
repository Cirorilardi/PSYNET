\name{psynet}
\alias{psynet}
\alias{psynetClass}
\alias{psynetOptions}
\alias{psynetResults}
\title{Psychometric Network Analysis}
\description{
Estimates and visualizes cross-sectional Gaussian graphical models for
ordinal or continuous variables.
}
\details{
PSYNET estimates networks using EBICglasso, unregularized partial
correlations, or stepwise EBIC model selection. It uses polychoric
correlations for ordinal variables and Pearson correlations for continuous
variables. For continuous data, PSYNET also supports rank-based normal
scores (NPN) and two-stage full information maximum likelihood (FIML)
estimation for missing data.

Additional features include network diagnostics, centrality measures,
regularization sensitivity analysis, and apparent node predictability
for continuous variables.

Nonparametric and case-dropping bootstrap procedures assess edge-weight
accuracy and centrality stability, respectively.
}
\value{
A jamovi results object containing the requested tables and figures.
}
\examples{
x <- read.csv(system.file("extdata", "ordinal-example.csv", package = "PSYNET"))
results <- psynet(data = x, nodes = names(x), tableNodeMetrics = TRUE)
results$nodeMetrics$asDF
}
