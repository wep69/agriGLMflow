# Frozen validation battery

This directory implements the pre-specified simulation program for the future
software-validation manuscript.

Experiments A-L cover count-family screening, proportional responses, positive
continuous distributions, GAMLSS location-scale regression, design
misspecification, dose-response recovery, multiplicity, diagnostics, VGAM ordinal,
multinomial and compositional models, and cross-backend parameterization checks.

`scenario_grid.csv` and `seeds.csv` are frozen text registries. On a machine with R
and a writable development checkout, `00_freeze_scenarios.R` materializes the
corresponding RDS files. Text registries remain canonical so scenarios can be
inspected without executing R.

Recommended Monte Carlo repetitions are 1,000 for ordinary estimation scenarios,
2,000 or more for Type-I error and FWER experiments, and at least 500 for
computationally intensive GAMLSS/VGAM scenarios. Final counts should additionally
be justified using Monte Carlo standard errors.

## Battery orchestrator

`13_run_battery.R` dispatches the frozen A-L scenario rows to their corresponding
simulation runners and writes one `.rds` result per scenario plus a manifest.
Experiment L maps backend parameters to common estimands before numerical agreement is assessed.

The runner manifest distinguishes completed runner calls, failures and missing dependencies. Completion of a runner is not evidence that its results meet statistical acceptance criteria. Frozen seeds are assigned before filtering so a scenario has the same seed when run alone or in the full battery.

## Cross-backend runner 02B

Experiment L now has a paired numerical runner for all six frozen scenarios.
The `dispersion` column is interpreted as NB size or beta precision, not as a
shared raw backend coefficient. Grouped binomial data use 20 trials per unit.
Only ZINB scenarios use `zero_probability`; the other scenarios ignore this
legacy column. All L scenarios use independent units and two treatment levels.
The same generated data are fitted by the two explicit agriGLMflow adapters.
No automatic retries, family selection or engine substitution occur.

The output contains per-replicate seed, convergence/audit information when
available, common-scale predictions, tolerances, discrepancies, status and
warnings. The default 100 replicates are a smoke/engineering run, not final
calibration. Use 500 or more for the final L assessment and justify precision.
Rates and binomial Monte Carlo standard errors use ALL requested replicates
when the dependencies are present. A rate of zero has zero plug-in MCSE, not
certainty; use binomial confidence limits for rare failure rates. An absent
backend is recorded as missing_dependency, not as a successful benchmark.
The tolerance (absolute 1e-5 plus relative 1e-3) is a predeclared engineering
screen, not a statistical equivalence test. Inspect disagreement and boundary
fits; do not change tolerances after observing results without recording why.

```r
library(agriGLMflow)
source(system.file("simulation", "13_run_battery.R", package = "agriGLMflow"))
agri_run_battery(experiments = "L_backends", reps = 2L,
                 output_dir = "benchmark_smoke")
agri_run_battery(experiments = "L_backends", reps = 500L,
                 output_dir = "benchmark_final")
```

See `metadata/benchmark_protocol_02B.csv` for additional prospective tests.
The protocol rows are not implemented numerical evidence. No R tests or
simulations were run in the development environment.

## Scientific validation supplement 02C

`scientific_grid_02C.csv` adds 46 prospective scenarios without changing the
188 frozen A-L scenarios or their seed registry. The separate runner tests
four treatments in randomized complete blocks, with 3, 4, 6, 10 or 20 blocks,
Poisson or grouped binomial data (20 trials), fixed or random block models,
and a global null or a single nonzero treatment coefficient of 0.5 on the link
scale. Fixed and random block fits are different inferential specifications;
no substitution or selection is made. Each simulated block shares a normal
intercept with SD 0.5. The six diagnostic scenarios use Poisson GLMM fits with
6 or 20 blocks, correctly specified counts, NB2 overdispersion, or structural
zeros. Both DHARMa modes are requested explicitly. Length and finite residual
checks do not establish row-level alignment; that remains a later gate.

```r
library(agriGLMflow)
source(system.file("simulation", "14_scientific_validation.R", package="agriGLMflow"))
agri_run_scientific_validation(reps=2L, nsim=50L,
  ids=c("M02C_001", "M02C_041"), output_dir="validation_smoke")
agri_run_scientific_validation(reps=2000L, nsim=500L,
  output_dir="validation_final_02c")
```

Run in a clean R session with default emmeans confidence level of 0.95. Each
scenario records replicate seeds, warnings, failure messages, results and R
session information. The smoke run cannot pass a gate. Keep both the RDS files
and CSV metrics. Use a fresh output directory for each run. A complete runner
call is not an acceptance decision. The 2,000-replicate design is a minimum;
increase repetitions in a separately recorded run if uncertainty prevents a
decision. The proposed ceilings are 0.075 for FWER/FDR and conditional diagnostic
false positives, 0.05 for inadmissible or failed fits and 0.005 for CLD mismatch;
the pointwise coverage floor is 0.925. These are practical tolerances around
nominal 0.05/0.95, not theoretical guarantees. Gates use conservative bounds
for missing outcomes and exact binomial intervals for binary metrics, or
Hoeffding bounds for FDP. Bounds are per metric, not joint 95% certification.
For BH/BY under alternatives the metric is mean FDP; under the global null FDR
reduces to FWER. Power and alternative diagnostic sensitivity are descriptive.
Holm, BH and BY use stats::p.adjust applied to the full unadjusted wrapper
family, so these are reference pipelines, not validation of future wrapper
adjustment support. Tukey and Dunnett call the wrapper directly; the latter
uses its current dunnettx approximation. CLD consistency checks four levels
with single-character symbols, not the planned three-alphabet factorial CLD.
The coverage metric is a single prespecified link-scale Wald interval, not a
bootstrap interval. Bootstrap, Anodev and across-response FDR have separate
prospective gates. See `metadata/scientific_gates_02C.csv`.

Methodology: Morris, White and Crowther (2019), DOI 10.1002/sim.8086;
DHARMa official vignette, https://cran.r-project.org/web/packages/DHARMa/vignettes/DHARMa.html;
emmeans official documentation, https://rvlenth.github.io/emmeans/articles/confidence-intervals.html.

## Factorial letter validation 05C

After installing the candidate, source `system.file("simulation", "factorial_cld_05c.R", package="agriGLMflow")` and run `run_factorial_cld_05c(reps=2000L)`. For a preliminary check use `reps=10L, ids="CLD05C_001"`; this cannot pass scientific gates. The 60 supplemental scenarios cross two responses, five block counts, two effect settings and three global adjustment methods. Fixed-block models are used; mixed-model calibration remains a separate gate. All planned pairs (24 per replicate) are checked against the known conditional link-scale truth. The runner retains failed replicates, seed, warnings, session information, FWER or FDP, and logical membership inconsistencies. The original frozen grid and seeds are unchanged. No numerical results are supplied with the candidate.
