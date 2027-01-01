> Current candidate 0.99.0.9004. See SUBFASE_11D.md for the current static audit. No runtime gate has been approved. Earlier records below are historical.

> Current candidate 0.99.0.9001. See VALIDACAO_WINDOWS_11.md and SUBFASE_11A.md for the current procedure. All runtime gates remain pending. The historical records below are not release evidence.

> Current candidate 0.10.0.9004. See SUBFASE_10D.md for static evidence and outstanding local gates. All R runtime checks, simulations and renderings remain pending. Older claims below are historical.

> Current candidate 0.9.0.9004. See SUBFASE_09D.md and agriGLMflow_static_validation.txt for current static evidence. All R runtime checks, simulations and renderings remain pending locally. Older claims below are historical.

> Current candidate 0.8.0.9003. See SUBFASE_08C.md and agriGLMflow_static_validation.txt for current static evidence. R execution and file rendering remain pending on the local PC.

> Current candidate 0.8.0.9001. See SUBFASE_08A.md and agriGLMflow_static_validation.txt for current static evidence. R execution remains pending on the local PC.

> Current candidate 0.1.0.9005: see SUBFASE_01E.md for current static evidence. R execution remains pending on the local PC. The historical maintainer placeholder described below is no longer in DESCRIPTION; verify the current maintainer metadata before release.

> Historical record for version 0.1.0. Runtime validation has not been reproduced in the current environment. See the accompanying audit evidence for actual command results.

# agriGLMflow validation status

## Status of this source snapshot

**Static source validation: PASS**

The project-level checker `tools/static_check.py` verifies, independently of an
R runtime:

- balanced delimiters in R-like source files;
- exported symbols have corresponding function definitions;
- documentation aliases exist for exported functions;
- dataset scripts and vignette files are discoverable;
- key package files are present;
- the dedicated state-of-the-art vignette is present;
- every DOI cited in `vignettes/references.bib` has a double-verification record;
- every citation key used by the state-of-the-art vignette resolves to the package bibliography.

At the time this snapshot was assembled it reported:

- 68 R-like files checked;
- 66 exported functions;
- 146 function definitions in `R/`;
- 83 Rd aliases;
- 18 dataset generators;
- 23 vignettes;
- PASS, with one intentional warning about the maintainer e-mail.

## What was not executable in the build environment

A real R runtime was not available in the execution container. An attempt to
install it through the operating-system package manager failed because the
container could not resolve the Debian package host. Therefore the following
checks **have not been claimed as completed** for this snapshot:

- parsing every R file with R itself;
- installing all optional statistical backends;
- `testthat` execution;
- vignette rendering;
- `R CMD build`;
- `R CMD check --as-cran`;
- compiled-backend numerical tests for `glmmTMB`, VGAM and other packages.

The `.tar.gz` and `.zip` supplied with this snapshot are therefore source
snapshots, not artifacts produced by `R CMD build`.

## Intentional CRAN blocker

`DESCRIPTION` contains the placeholder maintainer address:

`REPLACE_WITH_MAINTAINER_EMAIL@example.invalid`

Replace it with the real maintainer e-mail before any CRAN submission. No
contact address was invented during implementation.

## Required local validation sequence

Run on a clean Windows PC and, ideally, also through Linux/macOS CI.

```r
install.packages(c(
  "devtools", "testthat", "roxygen2", "pkgdown", "covr",
  "ggplot2", "glmmTMB", "lme4", "GLMMadaptive",
  "gamlss", "gamlss.dist", "gamlss.inf", "VGAM",
  "ordinal", "betareg", "brglm2", "emmeans", "DHARMa",
  "performance", "marginaleffects", "ggeffects", "mgcv",
  "MASS", "minpack.lm", "segmented", "drc", "agridat"
))

setwd("<parent-directory-containing-agriGLMflow>")
devtools::document("agriGLMflow")
devtools::test("agriGLMflow")
devtools::build_vignettes("agriGLMflow")
devtools::check("agriGLMflow", cran = TRUE)
```

Then run the base R commands from a terminal:

```text
R CMD build agriGLMflow
R CMD check --as-cran agriGLMflow_0.1.0.tar.gz
```

## High-priority runtime validation matrix

The first local run should prioritize:

1. CRD/RCBD formula equivalence against direct backend fits.
2. Split-plot, split-split and strip-plot random strata.
3. Repeated-measures covariance structures.
4. Mandatory `environment` enforcement and block-within-environment handling.
5. `glmmTMB` families, zero-inflation, hurdle and dispersion models.
6. GAMLSS `mu`, `sigma`, `nu`, `tau` formulas and Tier-2 family constructors.
7. VGAM multinomial, cumulative/PPO, adjacent-category, continuation/stopping,
   Dirichlet, Dirichlet-multinomial and simplex models.
8. Hard blocking of VGAM for random-effect designs.
9. GLMMadaptive single-grouping-factor restrictions.
10. `emmeans` Tukey/Dunnett/Holm and response-scale transformations.
11. Bootstrap-standardized VGAM/GLMMadaptive comparisons.
12. Quantitative-treatment regression and curve-derived quantities.
13. Group-aware cross-validation and cluster bootstrap.
14. All graphics and report formats.
15. Frozen simulation battery A-L.

## Release criterion

Do not label version 0.1.0 as CRAN-ready until the full runtime matrix passes and
all warnings from `R CMD check --as-cran` have been resolved or documented.

## Gate 04D

Run `tests/testthat/test-anodev-04d.R` and the example `inst/examples/anodev_04d.R` locally. Confirm same Poisson likelihood constants, original matrices, boundary solutions and reproducibility. Calibrate null rejection rates for 3, 4, 6, 10 and 20 balanced blocks and alternatives with nonzero variance; record all numerical failures and Monte Carlo uncertainty. The optional mixture is disabled for fewer than ten groups. The bootstrap must report failure bounds, suppress P above 5% failures, and never change the original model. No calibration is claimed from static inspection.
For a separate local simulation runner, source `inst/simulation/variance_boundary_04d.R`, then call `run_variance_boundary_04d(nsim = 10L, B = 99L)` for a smoke test, not scientific validation. Use `nsim = 2000L, B = 999L` for the proposed full calibration. This nested bootstrap can be computationally expensive; run on the PC, and retain the output CSV and session information. The existing frozen scenarios are unchanged.

## Gate 04E

Run `tests/testthat/test-anodev-04e.R` and all earlier Anodev reference tests, plus `inst/examples/anodev_04e.R`. Check `inst/metadata/anodev_gates_04E.csv` and the frozen simulation protocols. Verify Gaussian reference equality, method-specific notes, and no invalid P values. No gate requiring R has been executed here.

## Gate 06B

Run `tests/testthat/test-simultaneous-contrasts-06b.R` and `inst/examples/simultaneous_contrasts_06b.R` locally. Inspect `inst/metadata/simultaneous_contrast_gates_06B.csv`. Check correspondence of native contrast rows and grouping, actual adjustment and interval annotations, numerical multivariate integration, and preservation of the RNG state. For mixed factorial models repeat the benchmark with the original plot-level covariance. Simultaneous coverage and multiplicity calibration are not demonstrated by the static checker.

## Gate 09B

Run `tests/testthat/test-bootstrap-intervals-09b.R` and `inst/examples/bootstrap_intervals_09B.R`. Compare BCa endpoints with `boot::boot.ci()` on identical draws and influences, allowing for the documented quantile interpolation difference. Inspect `inst/metadata/bootstrap_gates_09B.csv`. For a preliminary coverage smoke test, source `inst/simulation/bootstrap_coverage_09b.R` and call `run_bootstrap_coverage_09b(nsim = 2L, B = 500L, blocks = 6L)`. Full validation uses at least 2000 outer replicates and 2000 inner replicates per scenario and retains the complete ledger and session. The runner currently covers fixed-block Poisson and grouped binomial percentile intervals only; BCa and mixed-model coverage need additional calibration scenarios. No statistical gate has been run here.

## Phase 09E local bootstrap consolidation

Install the candidate and run all testthat tests, including test-workflow-bootstrap-09e.R. Source `system.file("simulation", "bootstrap_validation_09e.R", package="agriGLMflow")`. Call `run_bootstrap_validation_09e(c("reference","distribution","emmeans","factorial"), "boot_smoke_09e", mode="smoke")` first. The smoke run uses two outer replicates and 500 inner draws where applicable; it is not calibration. Run the same selected tasks with a new output directory and `mode="full"` for the prospective full protocols. Factorial validation uses the known-null or partial-null scenarios, not fitted-model letter stability. Full mode is expensive (nested simulations); run individual tasks separately if needed. Preserve RDS evidence, manifests, per-scenario CSV files and session information. Inspect all existing gate criteria and Monte Carlo bounds before judging acceptance. BCa coverage and mixed-model calibration still require dedicated protocols. Measure peak process memory and wall time for representative serial and PSOCK jobs on Windows 11; batch processing does not eliminate storage of the final draw matrix or legacy values list. No numerical or visual validation was performed in this environment.

## Phase 10A independent multiple-response workflow

Run `tests/testthat/test-multiresponse-10a.R` with all previous tests and source `inst/examples/multiresponse_10a.R`. After installing the exact candidate version, set `Sys.setenv(AGRI_TEST_PSOCK="true", NOT_CRAN="true")` to enable the opt-in PSOCK comparison. Verify the native Poisson and grouped binomial coefficients, retained block terms, unchanged input rows, ordered results, seeds and failed-response entries. Review `inst/metadata/multiresponse_gates_10A.csv`. A backend observation count is not proof of row identity; verify the model frame or equivalent for each optional engine. The batch does not perform across-response multiplicity adjustment. No runtime gate has been executed here.

## Phase 10B across-response multiplicity

Run test-multiresponse-adjust-10b.R and the 10B example. Source the installed simulation script multiresponse_fdr_10b.R. First call run_multiresponse_fdr_10b(nsim=2L, blocks=6L, rho=.5) as a smoke test, then use the full defaults for calibration. Save the returned ledger, summary, seed and session information. Review FDR for BH/BY and FWER for Holm/Bonferroni, under both truth configurations; examine failure rates and Monte Carlo bounds, and do not treat conditional rates alone as validation. The prospective tolerance is 0.075 for target 0.05 and failure rate at most 0.05; review uncertainty and dependence assumptions. No R execution took place here.
