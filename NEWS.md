# PSYNET 1.8.8

## Analysis and reproducibility

- The jamovi analysis and standalone scripts now use a shared R kernel. Estimators, preprocessing, statistical definitions, bootstrap settings and standalone defaults are unchanged.
- Each analysis run saves extracted results and compact figure data. The first run of an older analysis replaces its historical core. A new bootstrap reconstructs the fitted model from the current data.
- Regression tests compare numerical output with the preceding standalone implementation, including serial bootstrap intervals, paired contrasts and centrality stability.

## jamovi integration

- Network plots are drawn by installed package functions. The renderer ignores legacy drawing expressions and validates restored plot data before use.
- Tables, notices, image invalidation and serialization use native jamovi components. Fixed columns are declared in the result schema; node and metric columns are prepared during initialization.
- Completed core estimates remain available if a bootstrap procedure fails. A separate notice describes the failure.
- Removed the custom table, HTML and serialization overrides, along with the stylesheet that changed native result formatting.

## Interface

- Bootstrap tables and plots share one notice area. Notices update as each requested procedure finishes. Bootstrap Details updates the batch settings and counts at the same stage. Direct figure exports check that the requested bootstrap result is current.
- Hidden tables defer content preparation until selected. Changing degree, node mean weight or apparent predictability preserves the edge-accuracy image.

- Opening or exporting a saved analysis converts text resample counts before option validation. Valid positive counts are preserved and empty or invalid counts become 1000. Run bootstrap is turned off for each migration. Enable it to request fresh resamples.
- Saved 0.21.33 networks and bootstrap summaries are reused when their input and software fingerprints match. Bootstrap estimates and batch records retain their original values.
- Estimation, metrics, bootstrap, table and plot sections are initially collapsed. Network appearance controls are grouped by purpose.
- Control labels use sentence case, result titles are consistent, and color fields identify both HEX codes and R color names.
- Matrix headers and distribution plots retain literal variable names, including bracketed text and names containing punctuation.
- In a partial-correlation network, density and minimum-lambda notices from EBICglasso identify the edge sensitivity analysis.
- Added software references, an explicit menu title and a module description.
