# agriGLMflow 1.0.0 quick reference

97 exported functions; verbatim signatures in `agriGLMflow-cheatsheet-EN.pdf` (same directory).

## Count and grouped-binomial factorials

Keep the denominator. Each alphabet compares one factor within the others. Global Holm applies to the declared family, not every analysis.

`inst/examples/factorial_workflow_05d.R`

## Planned contrasts

Coefficient orthogonality does not imply independence. Tukey is for all pairs; Holm or Bonferroni can adjust arbitrary planned contrasts.

`inst/examples/planned_contrasts_06a.R`

## Distributions and quantiles

GAMLSS2 is experimental and restricted to fixed effects. Conditional quantiles are not confidence intervals. GAIC is descriptive.

`inst/examples/distribution_03b.R`

## DHARMa diagnostics

Inspect simulations, residuals and temporal/spatial alignment; P values do not select a family.

`inst/examples/distribution_diagnostics_03d.R`

## Bootstrap and stability

Percentile intervals are pointwise. Letter-sharing frequencies are not P values. BCa and wild cluster have explicit restrictions.

`inst/examples/bootstrap_workflow_09e.R`

## Multiple responses

Each response has its own model. Across-response adjustments use prespecified hypotheses and raw P values; they do not change letters or intervals.

`inst/examples/multiresponse_10d.R`

## Publication export

Four formats reuse the same table, notes and ledger. Execute locally to inspect glyphs and pagination.

`inst/examples/publication_batch_08d.R`

## Look up

`agri_dependencies()` / `agri_families()` / `agri_engines()` / `agri_audit()`

`agri_anova()` / `agri_factorial_cld()` / `agri_planned_contrasts()` / `agri_simultaneous_contrasts()`

`agri_bootstrap_intervals()` / `agri_distribution_bootstrap()` / `agri_bootstrap_cld()`

`agri_publication_tables()` / `agri_export_table_batch()` / `agri_save_plots()`

`agri_multiresponse()` / `agri_adjust_responses()` / `agri_multiresponse_tables()`
