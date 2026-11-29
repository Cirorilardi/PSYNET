# PSYNET 0.21.33 — Interface text verification

Verification date: 29 November 2026. Target: jamovi Solid 2.7.41.

## Scope

The preprocessing help control displays plain text. Three literal HTML line
breaks were replaced with ordinary spaces in `jamovi/js/psynet.js`.
All other characters in that file remain unchanged. The module version and
its generated header are 0.21.33.

## Checks performed

- All eight combinations of variable type, missing-data method and NPN were
  evaluated through both the initial update and preprocessing-change handlers:
  16 handler checks passed.
- Each message equals its protected reference text with only the three HTML
  line breaks replaced by spaces. No HTML tag remains in the help messages.
- No analytical option was modified by either handler during these checks.
- All 69 analytical option definitions, types, defaults and other metadata are
  unchanged; the analysis definition differs only in its version.
- The official Solid compiler regenerated the header, UI and stage metadata.
  The compiled UI differs from the protected reference by exactly the same
  three text substitutions. The generated R header differs only in its version.
- All other R files, including the numerical engine, analysis controller,
  centrality profiles, other graphics, table state and method notes, are
  byte-identical. Both bundled standalone scripts, result/UI schemas, CSS and
  the Windows build script are also byte-identical.

The compiler source commit is
`deefb75c60befa610e2995603a5bf268ef20a484`. Generation and handler checks used
Node.js 24.22.3. Stage metadata reports 0.21.33 and R 4.5.0-x64.

## Corrected messages

- Turn off NPN to change variable type or use two-stage FIML.
- Select complete cases to change variable type or apply NPN.
- For ordinal variables, select complete cases and turn off NPN.

## Limits

This verification is limited to text handling, generated interface contents,
version metadata and source preservation. Numerical/bootstrap and graphical
regression suites were not rerun for these plain-text substitutions; their
implementation files are unchanged. No Windows desktop session, Windows
`.jmo` compilation or manual side-load was executed. Build instructions are
provided in `GUIDA_WINDOWS.md`.

See `verification-results.json` for the check counts and source hashes.
