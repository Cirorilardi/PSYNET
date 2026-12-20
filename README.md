# PSYNET · Psychometric Network Analysis for jamovi

Ciro Rosario Ilardi · Version 1.8.8 · jamovi Solid 2.7.41

[Install on Windows](#install-on-windows) · [Quick start](#quick-start) · [Data and models](#data-and-models) · [Tables](#tables) · [Plots](#plots) · [Network appearance](#network-appearance)

PSYNET estimates an undirected, cross-sectional **Gaussian graphical model** from ordinal questionnaire items or continuous test scores. Each edge represents the association between two nodes after accounting for the other nodes in the network.

## Install on Windows

**With a compiled module**, open **jamovi Solid 2.7.41 (Windows x64)**. Choose **Modules (+) → jamovi library → Side-load** and select `PSYNET_1.8.8_Windows_x64_Solid_2.7.41.jmo`.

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
2. Choose **Analyses → PSYNET → Psychometric Network Analysis**. Move `item1` through `item7` into **Network nodes** and keep the ordinal defaults.
3. The **Global Network Summary** and **Network Plot** appear first. The model retains **19 of 21 possible edges**. Select **Tables → Node metrics** to see that `item1` has the highest strength (**0.872**).
4. Select the centrality measures of interest. Keep the default `1000` in **Bootstrap → Resamples per procedure**, enable **Run bootstrap: accuracy and stability**, and choose your tables and plots. Changing their visibility or styling reuses compatible bootstrap results. Adding a new centrality measure may require further resampling.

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
| **Zero-Order Correlation Matrix (R)** · **Partial Correlation Weight Matrix (W)** · **Precision Matrix (K)** | **R** gives marginal correlations. **W** gives the fitted partial correlations drawn as edges, with zeros on the diagonal. **K** is the fitted precision matrix from which **W** is derived. |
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

With dense networks, the full pairwise edge table can exceed the 4 MiB message limit in Solid 2.7.41. For example, 25 fully connected nodes yield 44,850 comparisons. If the results pane cannot display the table, deselect **Pairwise differences** under **Tables → Bootstrap Tables**. The bootstrap stays in the analysis. The standalone workbook exports the complete table.

## Plots

| Plot | How to read it |
| --- | --- |
| **Network Plot** | Edge color indicates sign. Wider edges represent larger absolute partial correlations. |
| **Variable Distributions** | Category frequencies for ordinal items, or histograms of raw or NPN-transformed continuous scores. |
| **Centrality Profiles (Raw Values)** · **Centrality Profiles (Standardized z-Scores)** | Raw profiles use a separate scale for each measure. Standardized profiles share a scale and show how far each node lies from the network mean for that measure. |
| **Edge Accuracy** | Sample weights and bootstrap means are plotted together. The shaded band gives the 95% percentile interval for each edge weight. |
| **Edge Difference Test** · **Centrality Difference Test** | Off-diagonal cells show whether the interval for a pairwise difference includes zero. Each eligible centrality measure has its own comparison matrix. |
| **Centrality Stability** | Mean correlation with the full-sample centrality profile at each percentage of cases retained. Shading spans the 2.5th to 97.5th percentiles across evaluable subsamples. |

## Network appearance

- **Layout and labels.** Choose automatic, spring (Fruchterman–Reingold), circle, or classical multidimensional scaling. Display variable names on nodes or switch to numbered nodes with a legend. Adjust label sizes and add an optional title.
- **Nodes and colors.** Choose a theme, node size and shape, and per-variable fills. Set border, label, ring, and background colors using R color names or hex codes. For continuous networks, display apparent R² as rings on circular or square nodes.
- **Edges.** Set colors by sign, show weight labels, curve edges, dash negative edges, or fade weak ones. Adjust maximum width, the width transition, the weight scale, and the minimum absolute weight displayed. Raising this display minimum can hide a weak edge in the figure while its fitted weight remains visible in **W**.

## Methods and reproducibility

The module and the [standalone R scripts](inst/standalone/) call the same scientific functions in [R/kernel.R](R/kernel.R). The standalone scripts handle file input, console output and export. Keep the source archive structure intact when running `PSYNET_main.R`; alternatively, install PSYNET in R so that the scripts can load the shared functions from its namespace. The original standalone defaults and statistical calculations are unchanged.

Two [validation datasets](validation/datasets/) contain 200 simulated observations and ten nodes each, one ordinal and one continuous. Numerical regression tests compare the shared kernel with a frozen copy of the preceding standalone implementation. The reference scripts are identified by SHA-256 checksums in `tests/testthat/fixtures/oracle-0.21.33/manifest.json`.

With the package and its suggested dependencies installed, run the standard R checks from the source directory that contains `DESCRIPTION`.

```sh
R CMD build .
R CMD check --no-manual PSYNET_1.8.8.tar.gz
```

The extended parity, cache, interface and figure checks remain in [tools](tools/). From the source directory, run:

```sh
Rscript tools/verify-parity.R --datasets
Rscript tools/verify-parity.R --extended
Rscript tools/verify-cache-combinations.R
Rscript tools/verify-interface-state.R
node tests/ui-bootstrap-migration.js
```

The Solid 2.7.41 dependency snapshot predates bootnet 1.8. The standard jamovi build uses the CRAN mirror revisions of mantar 0.2.0 and bootnet 1.8 listed in `DESCRIPTION`. The Windows build uses the corresponding versioned binaries and verifies their SHA-256 checksums.

Use the same R and dependency versions when comparing numerical results. Serial bootstrap runs use the configured seed; bootnet 1.8 does not guarantee identical resamples across fresh parallel runs. Bootstrap Details records the versions and processing settings used for each completed batch.

## Opening earlier analyses

When version 1.8.8 runs an analysis, it saves the extracted results and plot data. Opening, exporting and saving an older document can preserve its historical core until this first analysis cycle. From the first redraw, the renderer ignores stored plotting expressions. A new bootstrap reconstructs the fitted model from the current data and settings.

Opening or exporting a saved analysis converts a text resample count to an integer before jamovi validates the options. A valid positive count is preserved. An empty or invalid count becomes 1000. In both cases **Run bootstrap** is turned off. Enable it when you want to request new resamples. Opening the options panel and saving the document stores the updated controls.

For a 0.21.33 network, PSYNET checks the saved fingerprint against the current data, model settings, R version, RNG configuration and dependency versions. Matching bootstrap results retain their original estimates and batch details. When the fingerprint differs, recalculate the network to display current results.

[Network modelling · Borsboom et al. (2021)](https://doi.org/10.1038/s43586-021-00055-w) · [Accuracy and stability · Epskamp et al. (2018)](https://doi.org/10.3758/s13428-017-0862-1) · [Neuropsychological applications · Tosi & Romano (2026)](https://doi.org/10.1111/jnp.70076)

[GNU General Public License v3.0 only](LICENSE)
