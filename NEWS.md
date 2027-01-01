# agriGLMflow 1.0.0.9001

* Eight further executed, self-contained README examples (Examples
  9-16, basic to advanced, English, with tables, figures and
  interpretation), including the 1.0.0 additions: TOST equivalence,
  estimand/AME, wild cluster bootstrap and cluster-robust inference,
  CRPS predictive scoring, and the opt-in `brms` engine with prior
  governance. Identical scripts are kept in `tools/readme-ex09.R` to
  `tools/readme-ex16.R`.

* Defect fix (found while elaborating the post-1.0.0 README examples):
  cluster-robust CR0/CR1 covariance and the wild cluster score bootstrap
  paired `stats::vcov(fit)` -- which already carries the dispersion phi --
  with the unscaled score, so standard errors were inflated by phi itself
  (sigma^2 for Gaussian fits; the estimated dispersion for quasi/Gamma
  families). Poisson/binomial (phi = 1) were unaffected. Both paths now
  use the unscaled inverse Fisher information `(X'WX)^-1`, where phi
  cancels against the score scaling, and regression tests check the
  Gaussian, Gamma and quasi-Poisson sandwiches against manual references.

# agriGLMflow 1.0.0

* Defect fixes recorded during the Phase H closing (before publication):
  `agri_censored()` now requires an explicit censoring declaration
  (`status`/`left`/`right`/`lower`/`upper`, also accepted via
  `family_args`) -- the Poisson branch fits through VGAM `SurvS4` and the
  normal branch passes left/right indicators to `cens.normal` instead of
  silently fitting uncensored data; `agri_variance_test()` internally
  rescales badly scaled fixed-effect columns (declared in the audit) so
  boundary fits return a result instead of an optimizer-screen error;
  grouped-binomial `agri_power()` consumes simulated successes/failures,
  and grouped-binomial `agri_cv()` scores proportions with a binomial
  plug-in CRPS on the proportion scale; `agri_plot_means()` plots
  observed proportions for grouped binomial data and accepts formula
  `specs`; stacked category probabilities keep labels inside their own
  segment/colour; `agri_plot_regression()` works with blocked designs
  (reference levels declared); transformed bootstrap intervals use the
  log scale for positive means above one; and a spurious
  `grepl(ignore.case = TRUE, fixed = TRUE)` warning on the lme4 path is
  removed.
* Consolidation of the audit-driven modernisation (Phases A-H): executed
  validation and defect correction (anodev, VGAM, factorial workflow),
  dataset renames (`agri_ordinal_data`, `agri_composition_data`,
  `agri_censored_data`; breaking change, functions unchanged), estimand
  objects travelling with every number (typical-unit versus
  population-marginal prediction, experimental-unit counting,
  `few_blocks` flag), TOST equivalence and average marginal effects,
  uncertainty safeguards (wild cluster bootstrap, cluster-robust and
  denominator-df options, transformed/t intervals with declared
  calibration), opt-in `brms` engine with prior governance and MCMC
  gates, binomial separation screen, CRPS in cross-validation, and the
  mixedFlowR presentation standard (safeguarded colour, alt text and
  provenance, journal tables, `tidy()`/`glance()`/`agri_plot_info()`).
* Documentation closing: three discrepant self-contained examples for
  every exported function (97/97) in the manual, methodological
  references on every help page, eight executed self-contained README
  examples, and a PDF cheatsheet with the verbatim signatures of all
  97 exports.
* Declared limitations: absent optional engines are not run
  (`gamlss2`, `brglm2`, `detectseparation`, `flextable`, `officer`,
  `openxlsx`, `clubSandwich`); frontier engines (`mclogit`, `coxme`,
  `drcte`, `gllvm`) are registered but not implemented; Bayesian
  post-hoc letters are not enabled; bootstrap calibration evidence is
  scenario-specific, not a universal guarantee.

# agriGLMflow 0.99.0.9011

* Fase G (presentation, mixedFlowR standard): colour safeguards.
  `agri_palette()` gains named classic/modern palettes (`dark2`, `set2`,
  `viridis`, `cividis`, `plasma`, `blues`, `greens`, `oranges`), diverging
  palettes with near-white centre (`blue_white_vermillion`, `rdbu`, `brbg`),
  a single-colour argument (`colour = "blue"`/hex, refused for multiple
  categories) and user palettes; short palettes are refused, never recycled
  silently; sequential luminance monotonicity and diverging centre/symmetry
  are checked. Plot producers gain `palette=`/`colour=`; categories are
  encoded redundantly (shape/linetype/direct labels/cell values), never by
  colour alone.
* Every plot producer records provenance and alternative text
  (`agri_plot_info()`, `attr(p, "agri_alt_text")`, ggplot `alt` label);
  `agri_save_plot()` writes a `.alt.txt` sidecar and `agri_save_plots()`
  ledgers record alt text and colour choice.
* Legacy graphics (`plotting.R`) revested: theme, palette, captions with
  scale/interval declarations, observed (open grey) versus adjusted
  (diamond) means, log axis for ratios, 95% mean band declared in
  regression, conditional intervals for random effects where recorded,
  delta-AIC/BIC family scan, declared histogram bins/simulation seeds.
* Publication tables gain `style = "journal"` (`Estimate [CI]`, SE and
  separate limits omitted from display only) and `style = "compact"`,
  English headers, and adaptive magnitude rounding (tiny nonzero values
  never display as 0.000). Original data are never modified.
* New exports `tidy()`, `glance()` (methods for `agri_model` and
  `agri_posthoc`, uncertainty labelled, no recalculation of recorded
  tables) and `agri_plot_info()`; print methods for publication tables,
  bootstrap, CV and multiresponse objects. Exports 94 -> 97.

# agriGLMflow 0.99.0.9010

* Fase F (engines): `brms` is an explicit opt-in Bayesian engine
  (`agri_model(engine = "brms")`, never auto-routed) for declared families
  (gaussian, student_t, poisson, binomial, nbinom2, Gamma, beta,
  betabinomial, zip, hurdle_poisson) with prior governance: user priors
  recorded verbatim, otherwise declared weakly-informative defaults are
  used, recorded in the audit and in `object$prior_governance` -- never
  hidden backend defaults. MCMC admissibility gates on max Rhat <= 1.01,
  min bulk ESS >= 400 and zero divergences. `agri_predict()` returns
  posterior expected values (typical = random effects zero;
  population_marginal = new-unit population draw). Frequentist post-hoc
  operations refuse brms fits instead of relabelling posterior summaries
  as P values or letters. Bayesian fits carry PSIS-LOO and are never
  ranked against AIC/BIC (`agri_compare_models()` refuses the mix).
* Binomial GLMM separation screen (glmmTMB/lme4/GLMMadaptive/brms:
  boundary fitted probabilities plus large coefficients) with a declared
  remedy: `engine_args$separation_prior = "weakly_informative"` (or a
  prior scale) for glmmTMB binomial GLMMs, or explicit
  `engine_args$priors`. Priors never transfer silently between engines;
  the penalised estimand is declared in the audit.
* `agri_cv()` reports CRPS with a declared plug-in predictive
  distribution per family (Poisson and normal closed forms, Bernoulli
  CRPS = Brier, NB2 ensemble); families without a declared predictive
  distribution return NA with the reason, never a point-forecast
  substitute.
* Frontier engines `mclogit`, `coxme`, `drcte` and `gllvm` are registered
  in `agri_engines()` as `frontier_opt_in_not_implemented`: each enters
  one at a time behind its own validation gate; installing the backend
  does not enable it and no substitute engine is used.

# agriGLMflow 0.99.0.9009

* Fase E (uncertainty/calibration): wild cluster bootstrap
  (`agri_bootstrap(type = "wild_cluster")`, Webb six-point weights by
  default, Rademacher optional; stats GLMs only, cluster scores reweighted at
  the highest independent unit (Kline-Santos one-step estimator), at least four clusters); cluster-robust
  covariance in `agri_means()`/`agri_contrasts()` via `cluster` /
  `cluster_type` (CR2 through optional clubSandwich, CR1/CR0 from cluster
  score sums; positive-definiteness screened, denominator df = G - 1);
  denominator-df methods via `df_method` (Satterthwaite / Kenward-Roger
  for lme4 fits, refused elsewhere instead of silently reverting to z;
  df screened finite and positive).
* Bootstrap intervals gain `method = "transformed"` (Wald on log/logit
  scale by estimand domain) and `method = "t"` (t critical value with
  independent-units-minus-one df, the few-blocks inflation); the
  few-blocks flag and calibration note travel in the interval metadata.
  An internal coverage-calibration harness
  (`tools/calibration-harness.R`) measures coverage by number of blocks
  for declared RCBD scenarios; coverage is scenario evidence, not a
  universal guarantee.
* VGAM half-stepping warnings alone no longer block admissibility when
  the criterion is finite and the iteration ceiling was not hit
  (step-halving during IRLS, e.g. Dirichlet composition fits); the
  warnings are recorded in the convergence messages.

# agriGLMflow 0.99.0.9008

* Fase D (interpretation/estimand): every post-model result now carries
  an estimand contract (`$inference$estimand`, also in the audit trail
  and printed footnote): target (typical-unit vs population-marginal vs
  reference-grid vs standardized vs category probability), scale,
  averaging, population, experimental unit with counted units/blocks
  and a descriptive few-blocks flag, and the zero-process mechanism.
* `agri_predict()` gains explicit `type = "typical"` (random effects
  zero) and `type = "population_marginal"` (integrated over the fitted
  random-effects distribution; Gauss-Hermite over a single random
  intercept for glmmTMB/lme4, including the unconditional
  zero-inflated/hurdle mean; backend marginal for GLMMadaptive).
  Richer random structures/undeclared families are refused, never
  approximated silently. Legacy `type = "marginal"` keeps its previous
  numeric meaning.
* `agri_effects()` is now average marginal effects by standardization
  over the observed rows (pairwise differences/ratios for categorical
  variables, average slope for numeric), with declared typical vs
  population target, delta-method SEs where supported, and the
  unconditional mean (zero process included) for zero-inflated/hurdle
  fits. It returns an `agri_posthoc` object instead of a raw
  marginaleffects object; extra backend arguments are refused.
* TOST equivalence in `agri_contrasts()` and
  `agri_planned_contrasts()` via `equivalence_margin` /
  `equivalence_bounds` / `equivalence_alpha`, on the displayed scale
  (ratio bounds tested on the log scale), with the (1 - 2 alpha)
  interval. Tukey/Dunnett do not adjust TOST P values (declared).
* Reference-grid means/contrasts for glmmTMB zero-inflated/hurdle fits
  now warn that they are conditional-component quantities excluding
  the zero process. Compact letters carry the exact Piepho (2018)
  legend: means that do not share a letter differ significantly;
  shared letters do not prove equivalence.
* Reports gain an estimand/experimental-unit section and per-table
  estimand footnotes. Maintainer e-mail kept unchanged (Walter's
  decision). No new exports; publication/tag/site/CRAN remain separate
  gates.

# agriGLMflow 0.99.0.9007

* Breaking change (Fase C, Walter's decision): rename the three example
  datasets that collided with exported modelling functions --
  `agri_ordinal` -> `agri_ordinal_data`, `agri_composition` ->
  `agri_composition_data` and `agri_censored` -> `agri_censored_data` --
  so `data()` / `agri_example_data()` can no longer mask
  `agri_ordinal()`, `agri_composition()` or `agri_censored()`. The
  functions, their signatures and the dataset contents (same seeds,
  rows and columns) are unchanged; `agri_example_data()` now accepts
  the three new names and no longer accepts the old dataset names.
  Historical records (`inst/metadata/`, `tools/source_sha256.csv`,
  validation summaries) are left intact as integrity records.
* Maintainer e-mail in DESCRIPTION is kept unchanged, per Walter's
  decision. No scientific or runtime certification is claimed by this
  snapshot.

# agriGLMflow 0.99.0.9006

* Package hygiene (Fase B): prune `Suggests` entries with no use in `R/`,
  `tests/`, `vignettes/` or `man/` (cli, gamlss.inf, performance, ggeffects,
  MASS, segmented, drc, broom, broom.mixed, modelsummary, spaMM, agridat,
  patchwork, ggdist, covr, withr). Declared engines and packages used by
  tests, vignettes, `inst/simulation/` (statmod) or `tools/` (pkgdown) are
  kept. No version floor was invented: only the existing
  `testthat (>= 3.0.0)` (edition 3) is declared, and the DHARMa code already
  branches on both sides of 0.5.0.
* Add `reformulas` to `Suggests` and an internal `.nobars_fixed()` helper
  preferring `reformulas::nobars()` with an `lme4::nobars()` fallback and a
  clear install error. The two direct `lme4::nobars()` call sites in
  `R/anodev-mixed.R` and `R/anodev-variance.R` are owned by the anodev front
  and still need to switch to the helper.
* `.Rbuildignore` now uses generic patterns (`SUBFASE_*.md`, `HANDOFF*`,
  `FIXES*`, `IMPLEMENTATION*`, `VALIDATION*`/`VALIDACAO*`, `documentation/`,
  `tools/`) instead of an enumerated list that missed `SUBFASE_05D.md`;
  `README.md` now ships in the tarball. `inst/simulation/` and
  `inst/metadata/` stay in the tarball because tests, vignettes and tools
  read them via `system.file()` / source paths.
* README: correct the claim that `Suggests` backends install automatically,
  fix tutorial file names, remove references to rendered HTML/PDF/PNG
  artifacts that are not in the source, and state the 94 exports.
* `agri_predict(type = "marginal")` documentation and prediction attribute
  now declare explicitly that, for glmmTMB/lme4, this legacy value means
  random effects set to zero (typical block), not population integration.
  The argument value and API are unchanged; GLMMadaptive marginal
  prediction remains the backend population-marginal prediction.
* Maintainer e-mail in DESCRIPTION is unchanged pending Walter's decision.
  No scientific or runtime certification is claimed by this snapshot.

# agriGLMflow 0.99.0.9005

* Add a two-stage local release mechanism with explicit gate reviews, evidence hashes and version-only staging.
* Require a fresh full core validation of the staged 1.0.0 artifact before local release.
* No scientific or runtime certification is claimed by this development snapshot.

# agriGLMflow 0.99.0.9004

* Add source SHA-256 verification and local environment provenance.
* Declare statmod and pkgdown as optional validation dependencies.
* Consolidate release restrictions and gate review ledger. No statistical engine changes or runtime certification.

# agriGLMflow 0.99.0.9003

Development candidate. Local validation pending.

* Add bilingual integrated vignettes, current tutorial sources, quick references and a static API documentation inventory.
* Organize pkgdown topics and articles. Identify historical rendered materials and separate local documentation evidence from certification.

# agriGLMflow 0.99.0.9002

Development candidate. Local validation pending.

* Harden the local runner against failed nested execution manifests and changes to source files during validation.
* Add prospective contrast calibration and whole-block bootstrap coverage protocols with explicit failure bounds.
* Add a gate evidence crosswalk and correction log template; no automatic release.

# agriGLMflow 0.99.0.9001

Development candidate. Local validation pending.

* Consolidate the gate and API inventory and provide a local evidence runner.
* Keep NEWS in the build, correct the README image reference and update citation metadata.
* Add pkgdown configuration and portable Unicode escapes in Anodev messages.

# agriGLMflow 0.10.0.9004

Development candidate. Local validation pending.

* Add optional prespecified across-response adjustment within the batch and reuse the stored family in consolidated views.
* Distinguish unverified engine row identity from verified row counts; block consolidated inference when row identity is not verified.
* Add local multiresponse validation runner and Markdown summary.

# agriGLMflow 0.10.0.9003

Development candidate. Local validation pending.

* Add consolidated response-specific publication views, cell-keyed scalar estimates and original letter sets, Anodev and explicit across-response adjustment records.
* Add response-specific Excel workbooks and significance maps distinguishing unavailable decisions from non-rejection. Keep forest plots on separate scales.

# agriGLMflow 0.10.0.9002

Development candidate. Local validation pending.

* Add explicit across-response adjustment of stored raw Anodev or contrast P values with Holm, Bonferroni, BH and BY.
* Preserve planned hypothesis counts, missing-test states and within-response results; add correlated-response simulation protocol.

# agriGLMflow 0.10.0.9001

Development candidate. Local validation pending.

* Add independent multiple-response workflows with common design, response-specific families and binomial denominators, per-response screening, warnings and failure ledgers.
* Add optional PSOCK execution with preassigned seeds and no nested bootstrap workers.
* Block incomplete analysis rows and incompatible design changes. Across-response multiplicity remains pending.

# agriGLMflow 0.9.0.9005

Development candidate. Local validation pending.

* Add explicit independent bootstrap jobs to the workflow, with publication tables and audit records.
* Process replicate wrappers in bounded batches without changing seed allocation or the legacy result matrix and values list.
* Add stored bootstrap empirical distributions and compact-letter sharing heatmaps.
* Consolidate local simulation execution and evidence recording; no new calibration is claimed.

# agriGLMflow 0.9.0.9004

Development candidate. Local validation pending.

* Repeat supported scalar emmeans means and pairwise or control contrasts in fixed-design parametric bootstrap refits. Pointwise percentile intervals only; no bootstrap tests.
* Add descriptive pairwise compact-letter decision stability, including failure bounds and Monte Carlo uncertainty, without changing the original letters.
* Add publication tables for stability; preserve previous restrictions for unsupported engines and wild cluster resampling.

# agriGLMflow 0.9.0.9003

Development candidate. Local validation pending.

* Add restricted parametric bootstrap for registered fixed GAMLSS/gamlss2 distributions, individual VGAM categories and selected scalar counts, and log-Poisson GLMMadaptive with one declared random block intercept.
* Add fixed-reference pointwise scalar means and differences without adjusted tests.
* Retain replicate ledgers and block unsupported designs and estimands.

# agriGLMflow 0.9.0.9002

Development candidate. Local validation pending.

* Add pointwise percentile and restricted independent-unit BCa intervals.
* Reuse fixed-reference predictions for weighted means, differences, ratios and odds ratios.
* Record transformed replicate failures, jackknife failures and effective tail-size gates.

# agriGLMflow 0.9.0.9001

Development candidate. Local validation pending.

* Replace bootstrap sampling fallback with explicit independent-unit contracts.
* Preserve original binomial denominators and prediction reference rows; use zero-random-effect predictions in mixed models.
* Record failures, target identities, seeds and optional PSOCK workers. Restrict unsupported engines and sampling plans without fallback.
* Prepare interval gates without claiming interval coverage.

# agriGLMflow 0.8.0.9004

Development candidate. Local validation pending.

* Prepare publication snapshots explicitly through publication_args, without new inference or file writes.
* Add agri_export_table_batch() with per-format isolation and a common availability ledger.
* Record table formatting failures without discarding other tables; flag nonfinite P values as invalid.

# agriGLMflow 0.8.0.9003

Development candidate. Local validation pending.

* Extend publication export to XLSX with separate numerical and formatted worksheets and a notes ledger.
* Add standalone Unicode LaTeX source with booktabs, longtable and escaped cell content.
* Preserve existing API, overwrite protection and per-file manifest.

# agriGLMflow 0.8.0.9002

Development candidate. Local validation pending.

* Add agri_export_tables() and an opt-in publication mode of agri_export() for editable Word and self-contained HTML tables.
* Preserve row identifiers, formatted values, Greek letters, recorded notes and availability; export combined or separate documents with per-file manifests.
* Guard existing destinations and stage files before copying. Word requires flextable and officer; HTML requires no optional package.

# agriGLMflow 0.8.0.9001

Development candidate. Local validation pending.

* Add agri_publication_tables() for recorded Anodev, inference, diagnostics and distributional outputs, retaining raw data and separately formatted views.
* Preserve source metadata, letters, row names and availability; provide bilingual generated notes and an availability ledger.
* Prepare publication export contract without changing legacy exporters or recalculating inference.

# agriGLMflow 0.7.0.9003

Development candidate. Local numerical and visual validation remain pending.

* Assemble workflow graphics after explicit comparisons, using recorded tables and stored diagnostics without new inferential requests.
* Add optional figure_args and auditable figure ledger, including failures and warnings.
* Add agri_save_plots() for explicit batch export with portable names, collision protection and per-file status.
* Preserve recorded adjustments in factorial captions and guard raster device availability.

# agriGLMflow 0.7.0.9002

Development candidate. Local numerical and visual validation remain pending.

* Add forest plots of recorded contrasts with explicit null reference, log axes for ratios, recorded strata, interval provenance and no new inference.
* Add faceted and stacked VGAM category probability or expected-share plots; never attach compact letters or display marginal intervals on stacks.
* Add controlled-grid parameter, centile and CDF graphics, distinguishing distribution centiles from estimation uncertainty.
* Add stored DHARMa graphics for scalar and category diagnostics, with common publication theme and bilingual labels. Add local structural and visual tests.

# agriGLMflow 0.7.0.9001

Development candidate. Local numerical and visual validation remain pending.

* Add opt-in factorial graphics with pointwise intervals, observed fitted-row responses, seeded horizontal jitter, three alphabets, accessible palette and bilingual notes.
* Add publication theme and explicit PDF, SVG, PNG and TIFF export at configurable physical dimensions and raster DPI.
* Add structural and visual regression tests for local review; no reference images generated here.

# agriGLMflow 0.6.0.9003

Development candidate. Local numerical validation remains pending.

* Add explicit contrast_args to the workflow, preserving separate hypothesis families, full tables and failure audit. No omnibus P selects contrasts.
* Temporarily disable legacy GLMMadaptive standardized bootstrap; retain finite aligned point predictions. Record applied VGAM category adjustment and interval adjustment explicitly.
* Fix two-sided zero-null planned tests and align the strict rejection threshold with the simultaneous interface. Add local integration tests and gates.

# agriGLMflow 0.6.0.9002

Development candidate. Local numerical validation remains pending.

* Add opt-in grouped pairwise, control and planned contrasts with explicit family or global adjustment; preserve fitted covariance and verify observed cells. Support seeded mvt, Tukey and Dunnett-type approximations, general adjustments and separate simultaneous or pointwise intervals. Reject incompatible pooled Tukey or Dunnett-type adjustments, and withhold adjusted inference for incomplete requests.
* Tighten legacy Dunnett control index validation. No automatic letters or hypothesis selection.

# agriGLMflow 0.6.0.9001

Development candidate. Local numerical validation remains pending.

* Add explicit planned contrasts with named coefficients, complete-family Holm, Bonferroni, BH, BY, Sidak or unadjusted tests, separate pointwise intervals, alpha and model covariance diagnostics. Orthogonal coefficient vectors do not imply independent tests. No automatic contrast selection.
* Route coefficient lists from agri_contrasts to the planned interface. Reject explicit Tukey for non-pairwise methods; retain the omitted-adjustment Dunnett route. Record unavailable families without adjusted decisions.
* Add reference tests, bilingual teaching notes and local examples. Grouped planned contrasts and additional simultaneous procedures remain pending.

# agriGLMflow 0.5.0.9004

Development candidate. Local numerical validation remains pending.

* Integrate explicit factorial requests into the workflow with separate Anodev arguments. Neither an omnibus P value nor the legacy posthoc switch triggers factorial letters.
* Preserve complete family and pair ledgers, membership matrices and inference metadata; record failures and requests without a selected model. Include explicit Anodev and factorial sections in Markdown reports, preserving multi-character letter separators.
* Add integration tests, bilingual documentation, and local count and grouped-binomial examples. No new exports.

# agriGLMflow 0.5.0.9003

Development candidate. Local numerical validation remains pending.

* Preserve every planned pair in a separate ledger. For blocked families, retain eligible observed-cell unadjusted tests as exploratory audit evidence only; never release adjusted P or partial letters. Global model admissibility is unchanged.
* Preserve logical letter-membership matrices and use a separator for multi-character symbols; resolve ties by declared level order. Extend Greek symbols with alpha-number tokens following the sibling alphabet sequence.
* Add local tests for incomplete families, individual contrast availability and multi-character symbols, and a fixed-block factorial simulation supplement covering 60 count and grouped binomial scenarios.

# agriGLMflow 0.5.0.9002

Development candidate. Local R validation remains pending.

* Record observed block and nested plot counts for explicit factorial comparisons without refitting. Require all treatment factors for declared split-plot and split-split designs; select comparisons with `focal`.
* Add optional `scope = "global"` to pool all planned pairwise tests once using Holm, Bonferroni, BH or BY. Retain raw P and withhold adjusted P and letters when any planned family is incomplete. The default within-family behavior remains.
* Add local reference tests for mixed count and grouped binomial models, nested plot identifiers and pooled multiplicity.

# agriGLMflow 0.5.0.9001

Development candidate. Local numerical validation remains pending.

* Add explicit factorial compact letters for one to three treatment factors, with lowercase, uppercase and Greek alphabets, complete pairwise families within the remaining factor combinations and independently recorded alpha and pointwise mean confidence level.
* Map tests through contrast coefficients instead of splitting level labels. Withhold whole incomplete families, retain cell counts, status, individual P values and audit metadata. No omnibus P value triggers a comparison.
* Retain the single-factor `agri_cld()` formula and character interface and `.cld` column. The default display is now response scale; `scale = "link"` restores the link display. Scalar stats, brglm2, glmmTMB, lme4 and betareg are the initial scope; other engines and unsupported grid options are explicitly blocked. Distributional and category letters remain outside this candidate scope.

# agriGLMflow 0.4.0.9005

Development candidate. Local numerical validation remains pending.

* Consolidate explicit Anodev row validation, method-specific bilingual notes, schema metadata and status counts. Invalid or unavailable inference cannot report P. Mean deviance is not presented for non-stats adapters; percent deviance is restricted to sequential GLM treatment reductions.
* Add balanced and unbalanced Gaussian reference tests and a local teaching example. Preserve the legacy native call and existing columns.
* Restrict explicit stats Anodev to families with declared dispersion contracts. Record fixed blocks and residual descriptions as information rather than warnings.

# agriGLMflow 0.4.0.9004

Development candidate. Local numerical validation remains pending.

* Add explicit `agri_variance_test()` for a single random intercept in unweighted Poisson log-link lme4 GLMMs using Laplace likelihood. Null parametric bootstrap and optional asymptotic 0/1 df mixture; no automatic model selection or change in experimental design.
* Keep boundary solutions in the bootstrap when numerical screens pass; retain failed replicates in the denominator, report conservative P bounds and suppress P above 5% failures. Record Monte Carlo uncertainty, grouping levels, likelihoods and seed.
* Block complex random structures and other families/engines in this adapter. Fixed-effect Anodev remains unchanged.

# agriGLMflow 0.4.0.9003

Development candidate. Local numerical validation remains pending.

* Add explicit distributional and categorical Anodev adapters for regular fixed GAMLSS/GAMLSS2 families, individual-category VGLM, ordinary CLM and ML beta regression. Types I/II use nested LR; type III uses verified joint covariance or coefficient restrictions. No automatic engine, family or hypothesis changes.
* Verify native likelihoods against observed densities or probabilities, integer parameter counts, fixed blocks, nuisance predictors and realized constrained spaces. Block unsupported configurations or failed checks without P values.
* Keep mixed ordinal, grouped/compositional VGAM, extended beta, boundary/shape families and distributional random terms outside this candidate scope. Add native-reference test cases and bilingual notes.

# agriGLMflow 0.4.0.9002

Development candidate. Local R validation remains pending.

* Add conditional type-I and type-II marginal-likelihood ratio tests and type-III coefficient-block Wald tests for glmmTMB, lme4 and GLMMadaptive. Refit LR models with fixed blocks, random terms, nuisance designs and identical analysis rows; check the realized model spaces and likelihood parameter counts.
* Add type-III Wald for glmmTMB zero and dispersion components. Reject REML fixed-effect LR, unimplemented mixed F tests, incompatible component requests and mapped or penalized fits.
* Record retained random structures without ordinary boundary tests or invented P values. Mixed likelihood reductions do not have deviance percentages. Warn descriptively about few identified grouping levels.

# agriGLMflow 0.4.0.9001

Development candidate. Local R validation remains pending.

* Add explicit Anodev types I, II and III for ordinary stats GLMs, with a common schema, hypothesis and audit metadata, bilingual notes and preserved analysis rows, weights, offsets and fixed blocks.
* Support known-dispersion deviance LR, estimated-dispersion F and initial type-III Wald; reject incompatible requests, aliasing and unimplemented interaction coding.
* For other engines, explicit Anodev reports unavailable hypotheses without fabricated P values; variance-component tests remain blocked. Legacy native calls remain available.

# agriGLMflow 0.3.0.9005

Development candidate. Local R validation remains pending.

* Consolidate feature-level capabilities of GAMLSS, gamlss2 and VGAM, including explicitly blocked random units and experimental diagnostic paths.
* Reject subset and missing-row overrides, incomplete model rows and invalid aligned weights in distributional adapters.
* Check the natural-scale parameter schema and support for the eight harmonized families before centiles, probabilities or external diagnostics.
* Temporarily disable legacy noncategorical VGAM bootstrap rather than silently changing the reference population; point estimates remain available.
* Add family-specific native-reference tests and a readiness matrix for the next Anodev phase.

# agriGLMflow 0.3.0.9004

Development candidate. Local R validation remains pending.

* Add conditional external DHARMa simulations for eight fixed GAMLSS and gamlss2 families, including boundary masses for BEINF. No random-unit fallback.
* Add analytical randomized PIT, normalized quantile residuals, detrended QQ data and descriptive residuals against each fitted distribution parameter.
* Add optional spatial and temporal DHARMa checks with strict alignment and single-series restrictions; reuse simulations for descriptive zero rates and retain test warnings.
* Add worm and distribution-parameter plot code; no figures rendered.

# agriGLMflow 0.3.0.9003

Development candidate. Local R validation remains pending.

* Check named probability and composition matrices, reference levels, empty interaction cells and complete model rows.
* Replace categorical factor-response row bootstrap by fixed-design parametric refits with fixed reference rows; report failed replicates and suppress inference when fewer than 95 percent succeed.
* Add centered bootstrap probability contrasts, joint-category adjustment, explicit controls, pointwise percentile intervals and approximate simultaneous max-t intervals. No exact Tukey/Dunnett claim or letters for categories.
* Keep grouped and compositional bootstrap blocked until validated. Add descriptive category calibration, ordinal PIT and experimental category-specific DHARMa diagnostics; add observed-zero probability for supported Poisson mixture families.
* Preserve faceted plots and include available intervals; no plots rendered in this subphase.

# agriGLMflow 0.3.0.9002

Development candidate. Local R validation remains pending.

* Add natural-scale distribution parameters, conditional centiles and cumulative probabilities for eight registered GAMLSS families.
* Add experimental joint-coefficient draw intervals for gamlss2 centiles and CDF, with no independent-parameter fallback.
* Add descriptive GAIC for same-engine, same-family fixed models under identical data, design, links and mean formula. No model is selected.
* Add internal conditional distribution simulation for future DHARMa integration. Random effects remain blocked.

# agriGLMflow 0.3.0.9001

Development candidate. Local R validation remains pending.

* Add an explicitly selected experimental gamlss2 adapter for ordinary fixed effects and eight registered GAMLSS families; default routing is unchanged.
* Map distributional formulas in canonical parameter order and reject unsupported options, random effects and rank-deficient predictors.
* Provide parameter point predictions, selected response means and seeded native quantile residuals, without silently substituting residual types or estimands.
* Keep posthoc, bootstrap and random-effect inference disabled for gamlss2 pending numerical validation.

# agriGLMflow 0.2.0.9003

Development candidate. Local R validation remains pending.

* Add a separate 46-scenario scientific validation supplement for small blocks, multiplicity, pointwise coverage, CLD consistency and DHARMa diagnostics.
* Bound missing outcomes and report Monte Carlo uncertainty before assigning proposed scientific gates; smoke runs cannot pass.
* Reject incomplete contrast results in the original G runner. No new inference method or engine is certified.

# agriGLMflow 0.2.0.9002

Development candidate. Local R validation remains pending.

* Dispatch all six frozen L scenarios to a paired NB2, beta-binomial and ZINB benchmark runner.
* Compare harmonized natural-scale moments with predeclared engineering tolerances; record failures, inadmissible fits, disagreements, seeds and Monte Carlo uncertainty.
* Add native-reference regression tests and a prospective benchmark matrix. No new backend is enabled and no numerical benchmark is certified.

# agriGLMflow 0.2.0.9001

Development candidate. Documentation and validation specifications only; local R validation remains pending.

* Refresh evidence for deviance tests, small-block interaction inference, simultaneous contrasts, bootstrap and bounded continuous responses.
* Record 18 software version observations and four additional verified DOI references.
* Define local acceptance targets for gamlss2, VGAM, extended beta, Anodev, multiplicity, bootstrap and DHARMa. No new engine is enabled.

# agriGLMflow 0.1.0.9005

Development candidate. Local R validation remains pending.

* Distinguish installed engines from implemented adapters in the engine registry; gamlss2, mgcv and brms are not enabled model adapters.
* Guard against unmapped random-effect constructors and unsupported random terms in additional distributional formulas.
* Check GAMLSS parameter formula names, formula shape and active parameters declared by the family constructor; audit those parameters.
* Screen the GLMMadaptive single-group formula before fitting and reject duplicate GAMLSS parameter specifications.
* New capability columns describe adapter scope, not runtime certification.

# agriGLMflow 0.1.0.9004

Development candidate. Local R validation remains pending.

* Record reference-grid and standardized estimands, requested and reported adjustments, grouping, degrees of freedom, confidence levels and backend annotations in post-hoc results.
* Label prediction targets without silently changing the legacy prediction type. Zero random effects are not population integration.
* Reject unsupported standardized link-scale, custom-weight and nonpairwise requests; require explicit treatment-versus-control methods for Dunnett adjustments.
* Preserve inference failures and successful post-hoc audit rows in workflows.

# agriGLMflow 0.1.0.9003

Development candidate. Local R validation remains pending.

* Separate optimizer, Hessian, random covariance, coefficient estimability and separation screens; preserve the legacy admissibility flag.
* Use optional detectseparation for supported binomial GLMs; do not replace the estimator or change engines.
* Preserve backend fit errors and warnings in an auditable condition; retain screening failures.
* Block public inference and bootstrap for numerically inadmissible fits. Reject incomplete or ambiguous pairwise families for compact letters.
* Retain failed fits for diagnostics and reject inadmissible bootstrap replicates. Zero off-diagonal covariances no longer trigger the near-zero variance screen.

# agriGLMflow 0.1.0.9002

Development candidate. Local R validation remains pending.

* Check observed response support in explicit fits and screening, including truncation and beta boundaries.
* Revalidate data-bound response and design objects; require the declared response and grouped denominator in the formula.
* Require declared fixed blocking terms and reject missing experimental-unit identifiers. Preserve fixed blocks in polynomial regressions.
* Reject unsupported engine/family combinations and unused component arguments instead of dropping them. Audit the engine request and resolved engine.
* Restrict refits on changed data when row-dependent weights, offset or subset are supplied. Use a new explicit fit for those cases.
* Safety changes intentionally reject ambiguous response expressions, unspecified expert response domains and custom automatic selection settings. Existing exported signatures remain unchanged.

# agriGLMflow 0.1.0.9001

Development candidate. Runtime checks are pending.

* Preserve grouped binomial denominators and validate success counts.
* Refuse formulas that omit declared random terms; preserve refit settings.
* Retain admissible families without automatic AIC-based selection. Ambiguous automatic requests now require an explicit family; workflow screening can return no selected model. This is a deliberate safety change to the previous behavior.
* Add recorded DHARMa simulation mode, version and exploratory tests. Treat mixed-model Pearson dispersion as descriptive.
* Remove the premature CRAN badge. Historical validation claims are not current evidence.

# agriGLMflow 0.1.0

## Vignette code is now runnable

`R CMD check` (R >= 4.6.1) added the step "checking running R code from
vignettes", which extracts the R code from every vignette and runs it in a
clean process, ignoring `eval = FALSE`. Only 3 of the 23 vignettes passed:
none of them attached the package, so `agri_design()` and `data(agri_insects)`
were both unavailable.

* Every vignette now attaches the package in its setup chunk, which makes the
  displayed code copy-pasteable and makes that check step pass.
* Six vignettes had code that could not run at all because it referenced
  objects that were never created or datasets that were never loaded:
  `v08-ordinal` (a covariate that does not exist in `agri_ordstage`),
  `v10-multiple-comparisons` (`des`), `v11-diagnostics` and
  `v15-simulation-power` (`fit`), `v14-graphics` and `v17-reproducible`
  (`agri_insects`). The missing definitions and data loads were added in an
  earlier chunk of each file.
* `v15-simulation-power` displayed `agri_bootstrap(R = 500)` and
  `agri_power(nsim = 1000)`, which alone took 236 s in that check step. The
  counts are now 25, with an explicit note that they are a speed resource and
  that a real analysis needs a much larger bootstrap and at least 1000 power
  replicates per scenario. The step dropped from about 390 s to about 160 s.

Verified by reproducing the check step with `tools:::.run_one_vignette()`, the
same function `R CMD check` uses: 23 OK / 0 FAIL.

## Fixes from the API audit report

The items below come from an audit of the public API against its own
documentation. Items 1-3 and 10 share one root cause: `as.character()` applied
to a two-sided formula returns one element per deparsed term (`"~"`, LHS, RHS),
never the column name. Every fix is pinned by a test in
`tests/testthat/test-report-items.R`.

* **The integrated workflow failed with factory arguments.**
  `agri_workflow(family = "auto", fit_scan = TRUE)` - both defaults - aborted in
  `agri_compare_models()`, which built a design signature with
  `paste(design, formula, sep = "::")`. The formula is now collapsed with
  `deparse()` before pasting, and the design signature, previously computed and
  discarded, now raises a warning when the compared models come from different
  designs, because information criteria are not comparable across
  experimental-unit structures.

* **`agri_cld()` never filled the `.cld` column.** Two chained causes: the
  predictor name came from `as.character(specs)`, which yields `c("~",
  "treatment")`; and `multcompView::multcompLetters()` splits emmeans pair
  labels (`"A - B"`) on `-` while keeping the surrounding spaces, so the
  resulting names (`"BioA "`, `" BioB"`) never matched the factor levels. The
  name now comes from `all.vars()`, only the separator is collapsed (level
  names that legitimately contain spaces survive), and an all-`NA` letter
  column now raises a warning instead of passing as a valid table.

* **Dunnett contrasts could not resolve a control level by name, and chose one
  silently when omitted.** Same root cause. The error now lists the available
  levels, and omitting `control` warns that the first level was adopted.

* **`seed` re-seeded the caller's session.** `agri_bootstrap()`, `agri_cv()`,
  `agri_diagnose()`, `agri_power()` and `agri_simulate()` called `set.seed()`
  without restoring `.Random.seed`. A simulation loop passing a fixed seed
  silently collapsed every replicate onto one realisation. All five now draw
  under a private seed through the internal `.with_seed()` helper.

* **Quadratic targets were wrong for mixed engines and single-valued under
  `by`.** `stats::coef()` on a glmmTMB fit returns a list, and `unlist()`ing it
  yields the random-effect entries (`block.(Intercept)1`, `block.dose1`, ...),
  so a positional read returned a meaningless optimum; the same positional read
  ignored the interaction terms created by `by`. Terms are now located by name,
  coefficients are read through `.reg_coef()`/`.reg_vcov()`, and `by` returns
  one target set per group with a `group` column.

* **`agri_bootstrap(statistic = "coef")` returned an all-`NA` matrix on a mixed
  fit** while `successful` reported every replicate as fine. It now reads fixed
  effects through the same uniform extractor and aborts with a pointer to
  `statistic = "prediction"` if the matrix still cannot be assembled.

* **Convergence was declared for fits that stopped at the iteration ceiling.**
  The gate read only exit codes, while `VGAM` reports the stop through `@iter`
  and several engines report it through a warning. Fits now run inside a
  warning collector, the VGAM iteration counter is compared with its ceiling,
  and `object$warnings` is populated.

* **`delta` was accepted and discarded** on the `emmeans` branch of
  `agri_trends()`, which serves stats, glmmTMB, gamlss and ordinal. It is now
  passed as `delta.var`.

* **`bootstrap` was accepted and discarded** outside the VGAM and GLMMadaptive
  paths of `agri_means()` and `agri_contrasts()`. Both now warn that the engine
  returns analytic intervals and point to `agri_bootstrap()`.

* **`weights` was passed in place of `method`** in `agri_contrasts()`, so every
  legitimate weighting specification failed with
  `Contrast function 'equal.emmc' not found`.

* **`agri_workflow(make_figures = TRUE)` returned two figures instead of four.**
  `agri_plot_means()` and `agri_plot_contrasts()` required an `agri_model` while
  the workflow held `agri_posthoc` objects. Both plot helpers now accept either
  form, and the workflow returns all four figures.

* **`agri_regression()` objects carried no convergence field**, so a non-linear
  fit that stopped at `maxiter` still produced plausible-looking targets. The
  object now has `convergence`, `warnings` and `note` fields, and a failed fit
  raises a warning.

* **`agri_workflow()` did not say where the blocking column goes.**
  `RCBD requires 'treatment' and 'block'.` now continues with
  `Pass the blocking column through design_args, for example
  design_args = list(block = "block").` The CRD and Latin-square messages were
  extended the same way.

* **`agri_engines()` and `agri_dependencies()` returned different columns.**
  Only the latter carried `feature`. Both now return the same registry with the
  same columns.

* **Arguments named `response` that required an object.**
  `agri_response_info()`, `agri_distribution_map()` and
  `agri_family_candidates()` now accept a bare response vector and promote it,
  in addition to the `agri_response` object.

* **`model_args = list(family = ...)` collided with the family the workflow
  already passes**, aborting with a base-R message about a formal argument
  matched by multiple values that never mentioned `model_args`. The user's
  value now wins, and reserved keys (`data`, `response`, `design`, `formula`)
  are refused with an explicit message.

* An absent target table is now explained through the `note` field rather than
  returned as `NULL` in silence, and the unregistered-family message lists
  where the accepted identifiers are.

* `gamlss` printed its deviance trace with `cat()` rather than through a
  message condition, so `message = FALSE` did not intercept it. The backend
  call is now wrapped so the argument behaves as documented.

## Features

* Initial CRAN submission.
* Design-aware workflows for GLM, GLMM, GAMLSS, VGAM, ordinal, and regression models.
* 10 experimental design types (CRD, RCBD, factorial, split-plot, etc.).
* 80+ registered distribution families across 9 statistical engines.
* Automatic family screening with convergence and diagnostic gates.
* Full post-hoc inference (means, contrasts, trends, CLD).
* Quantitative-dose regression with agronomic targets.
* Design-aware cross-validation and cluster bootstrap.
* Comprehensive diagnostics (DHARMa, influence, dependence).
* 18 bundled datasets for agricultural experiments.
* 23 bilingual vignettes (PT/EN).

## Fixes

* `agri_workflow(family = "auto")` aborted before producing any result.
  Root cause: `agri_compare_models()` built its design signature with
  `paste(design, formula, sep = "::")`. Because `paste()` coerces a formula
  through `as.character()`, which yields one element per term (`"~"`, LHS,
  RHS), the surrounding `vapply(..., character(1))` failed with
  "values must be length 1, but FUN(X[[1]]) result is length 3". The formula
  is now collapsed with `deparse()` before pasting. Verified by
  `test-auto-workflow.R`, which covers the automatic path that
  `test-workflow-contract.R` did not exercise because it always passes an
  explicit family.

* `agri_cld()` aborted with "subscript out of bounds". Root cause: the
  predictor name was derived with `as.character(specs)`, which for
  `~ treatment` returns `c("~", "treatment")`, and that length-2 vector was
  used to index a data frame. The name is now extracted with `all.vars()`.

* `agri_cld()` returned `NA` for every letter. Root cause: emmeans labels
  pairs as `"A - B"`; `multcompView::multcompLetters()` splits on `-` and
  keeps the surrounding spaces, so the resulting names (`"BioA "`, `" BioB"`)
  never matched the factor levels. Only the `" - "` separator is now
  collapsed, which preserves levels that legitimately contain spaces, and the
  comparison trims whitespace on both sides.

* The Dunnett branch of `agri_contrasts()` read `"~"` instead of the
  predictor name when resolving the control level, because it used the same
  `as.character(specs)[1L]` pattern. It now uses `all.vars()`.

* `agri_compare_models()` now warns when the compared models were fitted
  under different experimental designs. Information criteria are not
  comparable across designs because the experimental-unit structure changes
  the likelihood. The design signature was previously computed and then
  discarded, so this guard never ran.

* Data objects in `data/` called `stats` random-number generators
  (`rnorm`, `rgamma`, `rbinom`, `rlnorm`, `rlogis`, `rpois`, `rbeta`,
  `rnbinom`, `runif`, `rmultinom`) and `plogis()` without the `stats::`
  qualifier, which broke `devtools::load_all()` and generated a check NOTE.
  All calls are now namespace-qualified.

* `tools/static_check.py` read source files with the platform default
  encoding and failed on UTF-8 vignettes. Reads are now explicitly UTF-8.

## Documentation

* Added `\value` sections to all exported-function help pages, documenting
  the returned object structure with field names verified against live
  `str()` output. `agri_diagnose()` reports its top-level status in the
  `overall` component; the tutorials previously referred to a non-existent
  `status` field.

* Added `\value` documentation for the engine limitation of `agri_anova()`,
  which raises an informative error for engines that cannot produce a
  deviance table (for example `glmmTMB`).

- Integration: `.nobars_fixed()` adopted at both anodev call sites;
  GAMLSS fits no longer embed the data.frame in `fit$call$data` (native
  `vcov(type="all")` works); `LazyData: true` so the 18 datasets are
  available bare (function x dataset collision itself remains the Phase C
  decision); GLMMadaptive marginal prediction is serial by default
  (`cores=1`, no PSOCK cluster unless requested); singleton-family CLD
  adjustment label reports the requested adjustment; VGAM residuals use
  the exported S4 generic. Test-fixture defects fixed without weakening
  assertions (tapply dim, error-message text, missing `VGAM::rpospois`
  replaced by zero-truncated Poisson rejection sampling, composition
  dataset loaded into a separate environment).
- Known remaining failure (1): Dirichlet composition fit on
  `agri_composition` stops with VGAM half-step warnings; coefficients are
  stable across epsilon 1e-7..1e-10, but admissibility conservatively
  blocks `agri_means()`. Declared for Phase E calibration/admissibility
  review; not silenced.
