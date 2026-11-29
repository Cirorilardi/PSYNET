# PSYNET · Psychometric Network Analysis for jamovi

Ciro Rosario Ilardi · Version 0.21.33 · jamovi Solid 2.7.41

[Install on Windows](#install-on-windows) · [Quick start](#quick-start) · [Data and models](#data-and-models) · [Tables](#tables) · [Plots](#plots) · [Network appearance](#network-appearance)

PSYNET estimates an undirected, cross-sectional **Gaussian graphical model** from ordinal questionnaire items or continuous test scores. Each edge represents the association between two nodes after accounting for the other nodes in the network.

**How does an association change after accounting for the other variables?** Follow the same pair of nodes from its zero-order correlation to its fitted edge weight, compare estimates across regularization settings, and inspect its bootstrap interval. At the node level, examine which items or scores are most strongly connected and how well their centrality profile holds up as participants are removed.

## Install on Windows

**With a compiled module**, open **jamovi Solid 2.7.41 (Windows x64)**. Choose **Modules (+) → jamovi library → Side-load** and select `PSYNET_0.21.33_Windows_x64_Solid_2.7.41.jmo`.

<details>
<summary><strong>Build from the GitHub source</strong></summary>

1. Install jamovi Solid 2.7.41 (Windows x64), R 4.5 or later, and Node.js 22 with npm. The build requires an internet connection.
2. Choose **Code → Download ZIP** on GitHub and extract the archive. Leave jamovi open. In R or RStudio, run the lines below and select the extracted `DESCRIPTION` file when prompted.

   ```r
   setwd(dirname(file.choose()))
   source("tools/build-jamovi.R")
   ```

3. When R prints `Windows Solid module:`, the compiled file is ready beside `DESCRIPTION`. Install it using **Side-load**.

</details>

## Quick start

1. Open **Simulated ordinal items** in the jamovi Data Library or use the [example CSV](data/ordinal-example.csv). It contains seven five-category items from 240 simulated participants.
2. Choose **Analyses → PSYNET → Psychometric Network Analysis**. Move `item1` through `item7` into **Network Nodes** and keep the ordinal defaults.
3. The **Global Network Summary** and **Network Plot** appear first. The model retains **19 of 21 possible edges**. Select **Tables → Node Metrics** to see that `item1` has the highest strength (**0.872**).
4. Select the centrality measures of interest. Enter `1000` in **Bootstrap → Resamples per Procedure**, enable **Run Bootstrap: Accuracy and Stability**, and choose your tables and plots. Changing their visibility or styling reuses compatible bootstrap results. Adding a new centrality measure may require further resampling.

## Data and models

Use one row per independent participant and at least three distinct nodes of the same measurement type. For ordinal items, check the order and scoring direction of the response categories.

| Selected data | How PSYNET estimates the correlation matrix |
| --- | --- |
| **Ordinal items** | Polychoric correlations from complete cases. Network edges refer to the latent continuous responses underlying the observed categories. |
| **Continuous scores** | Pearson correlations from complete cases on the original score scale. |
| **Continuous + rank-based normal scores (NPN)** | Pearson correlations after transforming each variable to normal scores, using complete cases. |
| **Continuous + two-stage FIML** | With incomplete data, full-information maximum likelihood estimates the covariance matrix, which is converted to correlations. Rows missing all selected scores are excluded. With complete data, PSYNET uses Pearson correlations. |

Choose **EBICglasso** (default), **unregularized partial correlations**, or **stepwise EBIC model selection** (`ggmModSelect`). For EBICglasso, λ controls shrinkage and γ controls the EBIC penalty for model complexity. The defaults are γ = .50 and 100 candidate λ values, with the smallest set to 1% of the largest. The grid and γ are configurable. The optional theoretical threshold for LASSO fits is off by default.

> [!NOTE]
> A separate module is planned for networks that combine ordinal and continuous variables.

## Tables

### Data and fitted network

| Output | What it tells you |
| --- | --- |
| **Ordinal Category Coding** | Category labels, numeric codes, and the source of the mapping for factor-coded ordinal items. |
| **Node Diagnostics** | Observed and missing counts, distinct values, location, spread, range, skewness, and excess kurtosis. Shapiro–Wilk tests are available for eligible continuous raw scores. |
| **Mardia’s Test (Raw Scores)** · **Mardia’s Descriptive Moments (Normal Scores)** | Multivariate skewness and kurtosis tests for continuous raw scores. After NPN, the corresponding moments are descriptive. |
| **Global Network Summary** | Cases analysed and excluded, possible and retained edges, positive and negative weights, density, sparsity, connected components, and estimation diagnostics. |
| **Zero-order correlation matrix (R)** · **Partial correlation weight matrix (W)** · **Precision matrix (K)** | **R** gives marginal correlations. **W** gives the fitted partial correlations drawn as edges, with zeros on the diagonal. **K** is the fitted precision matrix from which **W** is derived. |
| **Edge Weights and Regularization Sensitivity** | For any selected estimator, compare each fitted edge with its zero-order correlation, its unregularized partial correlation, and EBICglasso weights at γ = 0, .25, and .50. A flag identifies opposite signs for the marginal correlation and fitted edge. |
| **Node Metrics** | Degree counts neighbours. Node mean weight averages the absolute weights of retained connections. Strength sums absolute weights and one-step expected influence sums signed weights. Options include betweenness, closeness for connected networks, and apparent node predictability (R²) for continuous scores. |
| **Association Between Node Variability and Strength** | Pearson and Spearman correlations across nodes between raw-score standard deviation and strength. This descriptive comparison depends on score units and coding. |

Read the three default metrics together: the same strength can reflect many weak edges or a few strong ones. Apparent R² describes how well a continuous node is predicted by its neighbours in the fitted network. With NPN it refers to normal scores. With incomplete-data FIML it is calculated from the estimated covariance matrix.

### Bootstrap results

The **nonparametric bootstrap** samples participants with replacement to assess edge-weight precision and pairwise differences. The **case-dropping bootstrap** samples participants without replacement to assess the stability of centrality profiles. Each resample repeats the applicable preprocessing and refits the network.

| Output | What it tells you |
| --- | --- |
| **Edge Accuracy** | Sample weight, bootstrap mean and standard deviation, 95% percentile interval, and proportion of resamples with a zero weight. The interval describes estimation uncertainty. |
| **Pairwise Differences** | Differences between retained edges or between nodes on the same centrality measure. **Significant** means the pointwise 95% interval for the **difference** excludes zero. These exploratory comparisons are unadjusted for multiplicity. This output requires at least 40 resamples per procedure. |
| **Centrality Stability** | The CS-coefficient gives the largest tested fraction of cases that can be dropped while more than 95% of evaluable subsample profiles correlate above .70 with the full-sample profile. The table also reports whether the tested ceiling was reached. |
| **Bootstrap Details** | Requested and completed resamples, usable estimates and contrasts, seed, processing settings, and package versions. For the CS-coefficient, check how many subsamples yielded a valid correlation at the relevant drop level. |

## Plots

| Plot | How to read it |
| --- | --- |
| **Network Plot** | Edge colour indicates sign. Wider edges represent larger absolute partial correlations. |
| **Variable Distributions** | Category frequencies for ordinal items, or histograms of raw or NPN-transformed continuous scores. |
| **Centrality Profiles (Raw Values)** · **Centrality Profiles (Standardized z-Scores)** | Raw profiles use a separate scale for each measure. Standardized profiles share a scale and show how far each node lies from the network mean for that measure. |
| **Edge Accuracy** | Sample weights and bootstrap means are plotted together. The shaded band gives the 95% percentile interval for each edge weight. |
| **Edge Difference Test** · **Centrality Difference Test** | Off-diagonal cells show whether the interval for a pairwise difference includes zero. Each eligible centrality measure has its own comparison matrix. |
| **Centrality Stability** | Mean correlation with the full-sample centrality profile at each percentage of cases retained. Shading spans the 2.5th to 97.5th percentiles across evaluable subsamples. |

## Network appearance

- **Layout and labels.** Choose automatic, spring (Fruchterman–Reingold), circle, or classical multidimensional scaling. Display variable names on nodes or switch to numbered nodes with a legend. Adjust label sizes and add an optional title.
- **Nodes and colours.** Choose a theme, node size and shape, and per-variable fills. Set border, label, ring, and background colours using R colour names or hex codes. For continuous networks, display apparent R² as rings on circular or square nodes.
- **Edges.** Set colours by sign, show weight labels, curve edges, dash negative edges, or fade weak ones. Adjust maximum width, the width transition, the weight scale, and the minimum absolute weight displayed. Raising this display minimum can hide a weak edge in the figure while its fitted weight remains visible in **W**.

## Methods and reproducibility

The [standalone R scripts](inst/standalone/) provide the analysis outside jamovi. Two [validation datasets](validation/datasets/) contain 200 simulated observations and ten nodes each, one ordinal and one continuous. With PSYNET installed in R, run the [module-to-standalone comparison](tools/verify-parity.R) from the repository root:

```sh
Rscript tools/verify-parity.R --datasets
```

[Network modelling · Borsboom et al. (2021)](https://doi.org/10.1038/s43586-021-00055-w) · [Accuracy and stability · Epskamp et al. (2018)](https://doi.org/10.3758/s13428-017-0862-1) · [Neuropsychological applications · Tosi & Romano (2026)](https://doi.org/10.1111/jnp.70076)

[GNU General Public License v3.0 only](LICENSE)
