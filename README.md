# PSYNET

Psychometric network analysis for jamovi.

PSYNET estimates a cross-sectional Gaussian graphical model from a set of ordinal items or continuous scores. An edge represents the association between two nodes after accounting for the other nodes in the network. Bootstrap analyses help assess the precision of edge weights and the stability of node centrality.

## Getting started

Open **Simulated ordinal items** from the jamovi Data Library after installing PSYNET. The same example is available as [ordinal-example.csv](data/ordinal-example.csv).

1. Open **PSYNET → Psychometric Network Analysis**.
2. Move `item1` through `item7` into **Network Nodes** and keep **Variable Type** set to **Ordinal**.
3. Inspect **Global Network Summary** and the network plot. With the default EBICglasso estimator, the network retains 19 of 21 possible edges across 240 simulated observations.
4. Open **Tables** and select **Node Metrics**. Item 1 has the largest strength (.872), the sum of the absolute weights of its incident edges.

Use one row per independent observation. Select a single measurement level for all nodes in an analysis. Short, distinct variable names improve readability across tables, matrices, and plots.

## Analyses

| Question | PSYNET output |
| --- | --- |
| Which items or scores are conditionally associated? | Estimated network and partial correlation weight matrix |
| Which nodes have the largest total connection weights? | Node strength and centrality profiles on raw and standardized scales |
| How precisely are edge weights estimated? | Nonparametric bootstrap estimates and percentile intervals |
| How stable is the centrality profile when participants are removed? | Case-dropping bootstrap curve and correlation stability coefficient |

Ordinal analyses use polychoric correlations. Continuous analyses support Pearson correlations, optional rank-based normal scores with complete cases, and two-stage FIML for missing data. Estimation options include EBICglasso, unregularized partial correlations, and stepwise model selection. Apparent node predictability is available for continuous data.

## Installation

The development target is **jamovi Solid 2.7.41**. To install a compatible Windows build, open the jamovi module library, choose **Side-load**, and select the compiled `.jmo` file.

To build the Windows x64 module from these sources, install jamovi Solid 2.7.41, R 4.5 or later, and Node.js 22 with npm. Open R in the directory containing `DESCRIPTION` and run:

```r
source("tools/build-jamovi.R")
```

The build writes the `.jmo` beside `DESCRIPTION`. A [step-by-step Windows guide](GUIDA_WINDOWS.md) is available in Italian.

## Source and verification

The [standalone R scripts](inst/standalone) are included. The [validation datasets](validation/datasets) contain 200 simulated observations and ten nodes each, one dataset ordinal and one continuous. With this version of PSYNET installed in R, run the following command from the repository root to compare the jamovi and standalone results on both datasets:

```sh
Rscript tools/verify-parity.R --datasets
```

## Methodological references

- Borsboom et al. (2021). Network analysis of multivariate data in psychological science. [Nature Reviews Methods Primers](https://doi.org/10.1038/s43586-021-00055-w).
- Epskamp, Borsboom, and Fried (2018). Estimating psychological networks and their accuracy. [Behavior Research Methods](https://doi.org/10.3758/s13428-017-0862-1).
- Tosi and Romano (2026). Estimating and interpreting psychometric networks in neuropsychology. [Journal of Neuropsychology](https://doi.org/10.1111/jnp.70076).

## Author and license

Ciro Rosario Ilardi. PSYNET is distributed under the [GNU General Public License v3.0](LICENSE) (`GPL-3.0-only`).
