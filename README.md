# agriGLMflow

<!-- badges: start -->
[![R-CMD-check](https://github.com/wep69/agriGLMflow/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wep69/agriGLMflow/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`agriGLMflow` is a design-aware R framework for generalized, mixed,
distributional, vector, categorical and compositional modelling in agricultural
experiments.

The package is built around four rules:

1. the experimental design is defined before the statistical model;
2. the support and scientific meaning of the response restrict admissible families;
3. an engine is never selected if it cannot preserve the experimental-unit structure;
4. automated decisions are recorded and can be audited.

## Installation

### Development version (from GitHub)

The version is recorded in DESCRIPTION. The development candidate is not certified by this source snapshot alone. Local release requires the evidence receipt described in `VALIDACAO_WINDOWS_11.md`; CRAN publication is independent.

```r
# install.packages("remotes")
remotes::install_github("wep69/agriGLMflow")
```

This installs the package **without** building vignettes (fast).

### With vignettes

```r
remotes::install_github("wep69/agriGLMflow", build_vignettes = TRUE)
```

This rebuilds all 25 vignettes during installation. It takes longer but gives
you access to `vignette("v01-introduction", package = "agriGLMflow")`.

### Quick install with pak

```r
# install.packages("pak")
pak::pak("wep69/agriGLMflow")
```

### Dependencies

Most backends are in `Suggests`. Packages in `Suggests` are **not** installed
automatically by `install_github()`/`pak` default settings in every setup, and
each engine is loaded only when a workflow needs it, with a clear error naming
the missing package. Install the engines you need explicitly, for example:

```r
install.packages(c(
  "glmmTMB", "lme4", "reformulas", "GLMMadaptive", "gamlss", "gamlss.dist",
  "VGAM", "ordinal", "betareg", "brglm2", "emmeans", "DHARMa",
  "mgcv", "minpack.lm"
))
```

The package exports 97 functions (see `NAMESPACE`).

## Minimal workflow

```r
library(agriGLMflow)
data(agri_insects)

des <- agri_design(
  agri_insects,
  design = "rcbd",
  treatment = "treatment",
  block = "block"
)

scan <- agri_family_scan(
  data = agri_insects,
  response = "insects",
  design = des,
  fit = FALSE
)

fit <- agri_model(
  data = agri_insects,
  response = "insects",
  design = des,
  family = "nbinom2"
)

agri_diagnose(fit)
agri_means(fit, specs = "treatment")
agri_plot(fit, type = "diagnostics")
```

With `family = "auto"`, the workflow screens candidates and does not select among multiple admissible families. Use an explicit family after scientific review. The development version changes the former automatic selection behavior for scientific safety.

See the vignettes for complete workflows.

## Examples

The sixteen examples below go from a first count model to an opt-in
Bayesian fit. Each one is self-contained: it runs alone in a clean R
session (`library(agriGLMflow)`, its own seed, and either a package
dataset or a declared simulation), prints the tables reproduced here,
and saves its figure under `figs/`; the identical scripts are kept in
`tools/readme-ex01.R` to `tools/readme-ex16.R`. Run them from the
directory that contains this README so the figure paths resolve. All
datasets used here are simulated for documentation; no empirical result
is claimed. Optional engines are loaded only when an example needs them
(`glmmTMB`, `gamlss`, `VGAM`, `emmeans`, `ggplot2`, `betareg`, `brms`,
`loo`); a missing engine produces an error naming the package to
install, never a silent substitution. Examples marked ★ (10, 11, 14, 15
and 16) use functionality added in the 1.0.0 update: TOST equivalence,
the estimand/AME contract, wild cluster bootstrap and cluster-robust
inference, CRPS predictive scoring, and the opt-in `brms` engine with
prior governance.


### Example 1 — Counts in a randomized complete block design

Design first, family screening second, explicit model third. The scan
reports information criteria descriptively and does not choose a family;
with `family = "auto"` the workflow likewise refuses to select among
multiple admissible families.

```r
# Example 1 -- Count response in a randomized complete block design (RCBD):
# design first, family screening, explicit negative-binomial model,
# diagnostics, adjusted means with compact letters, and a figure.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270101)
data(agri_insects)  # simulated package data: 4 treatments x 6 blocks

# 1. Declare the experimental design before choosing a distribution.
des <- agri_design(agri_insects, design = "rcbd",
                   treatment = "treatment", block = "block")
agri_design_formula(des, "insects")  # insects ~ treatment + (1 | block)

# 2. Screen admissible count families. AIC is descriptive only:
#    the scan does not select a family for you.
scan <- agri_family_scan(data = agri_insects, response = "insects",
                         design = des,
                         candidates = c("poisson", "nbinom2", "zinb2"),
                         fit = TRUE)
print(scan$table[, c("family", "engine", "status", "AIC", "delta_AIC")],
      row.names = FALSE)

# 3. Fit the explicitly chosen model. The zero-inflated fit adds a
#    parameter without improving the log-likelihood here, so the plain
#    negative-binomial (NB2) model is retained on parsimony grounds.
fit <- agri_model(data = agri_insects, response = "insects",
                  design = des, family = "nbinom2")
print(fit)
cat("AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# 4. Diagnostics, including simulation-based checks (seeded).
dg <- agri_diagnose(fit, simulate = TRUE, nsim = 250, seed = 123)
print(dg)
cat("Observed zero fraction =", round(dg$zeros$observed_fraction, 3),
    " expected under the model =", round(dg$zeros$expected_fraction, 3), "\n")

# 5. Treatment test (type-II likelihood-ratio; random block retained)
#    and adjusted means with Tukey compact letters on the response scale.
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)
cld <- agri_cld(fit, specs = "treatment", adjust = "tukey")
tab <- as.data.frame(cld)
print(tab[, c("treatment", "response", "SE", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# 6. Figure: adjusted means with pointwise 95% intervals and letters.
#    Letters are placed from the computed table, never typed by hand.
p <- agri_plot_means(agri_means(fit, specs = "treatment")) +
  ggplot2::geom_text(data = tab,
                     ggplot2::aes(x = treatment, y = asymp.UCL * 1.12,
                                  label = .cld),
                     inherit.aes = FALSE, size = 4) +
  ggplot2::labs(
    title = "Adjusted insect counts by treatment (NB2 GLMM, RCBD)",
    caption = paste(strwrap(paste("Points: adjusted means on the response (count) scale;",
                    "bars: pointwise 95% intervals back-transformed from",
                    "the log scale. Means sharing a letter were not detected",
                    "as different (Tukey, alpha = 0.05); that is not proof",
                    "of equivalence."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex01-count-rcbd.png", p, width = 7, height = 4.5,
                dpi = 300)
```

Family screening (AIC is descriptive only):

| Family | Engine | Status | AIC |
|---|---|---|---:|
| poisson | glmmTMB | admissible | 147.40 |
| nbinom2 | glmmTMB | admissible | 136.73 |
| zinb2 | glmmTMB | admissible | 138.73 |

The zero-inflated fit adds a parameter without improving the
log-likelihood over plain NB2 (both −62.37), so NB2 is retained.
Diagnostics report `Overall: review` with a descriptive Pearson
dispersion ratio of 1.102; the observed zero fraction (0.083) is close
to the model-expected fraction (0.091), so there is no zero-inflation
signal to chase. The type-II likelihood-ratio test does not detect a
treatment effect (χ² = 1.36, df = 3, P = 0.715; the random block term is
retained, not tested by this table).

Adjusted means (response scale; pointwise 95% intervals back-transformed
from the log scale; Tukey letters, α = 0.05):

| Treatment | Mean count | SE | 95% CI | Letter |
|---|---:|---:|---|---|
| BioA | 5.09 | 1.90 | [2.45, 10.58] | a |
| BioB | 3.94 | 1.53 | [1.84, 8.45] | a |
| Control | 5.37 | 1.98 | [2.61, 11.05] | a |
| Standard | 3.39 | 1.33 | [1.56, 7.33] | a |

![Adjusted insect counts by treatment: four means between 3.4 and 5.4 with wide overlapping 95% intervals, all sharing the letter a; observed plot counts are shown as open points.](figs/ex01-count-rcbd.png)

**Interpretation.** The Control mean (5.37) is numerically about 1.6×
the Standard mean (3.39), but with six blocks and overdispersed counts
the intervals are wide and every treatment shares the letter `a`: no
difference was detected. Shared letters are not proof of equivalence —
that would require a TOST procedure with a declared agronomic margin.
With fewer than ten blocks, the asymptotic (z) intervals themselves
deserve caution, as the package warns.

### Example 2 — Binomial germination with a known denominator

```r
# Example 2 -- Binomial germination: successes out of a known denominator,
# probabilities with confidence intervals, and odds-ratio contrasts.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270102)
data(agri_germination)  # simulated: germinated out of total = 50 seeds,
                        # 4 treatments x 5 blocks

des <- agri_design(agri_germination, design = "rcbd",
                   treatment = "treatment", block = "block")

# The denominator is declared explicitly; modelling the raw percentage
# as Gaussian would discard the binomial sampling variance.
fit <- agri_model(data = agri_germination, response = "germinated",
                  denominator = "total", design = des, family = "binomial")
print(fit)

print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)

# Adjusted probabilities (response scale) with Tukey letters.
# Tests are performed on the logit scale; intervals are back-transformed.
cld <- agri_cld(fit, specs = "treatment", adjust = "tukey")
tab <- as.data.frame(cld)
tab$percent <- 100 * tab$prob
print(tab[, c("treatment", "prob", "percent", "asymp.LCL", "asymp.UCL",
              ".cld")], row.names = FALSE)

# Pairwise contrasts on the response scale are odds ratios here.
ct <- agri_contrasts(fit, specs = "treatment", adjust = "tukey")$table
ct <- as.data.frame(ct)
print(ct[, intersect(c("contrast", "odds.ratio", "ratio", "asymp.LCL",
                       "asymp.UCL", "p.value"), names(ct))],
      row.names = FALSE)

# Figure built from the computed table: adjusted probabilities, pointwise
# intervals, letters, and observed plot proportions (germinated / total).
obs <- agri_germination
obs$proportion <- obs$germinated / obs$total
p <- ggplot2::ggplot(tab, ggplot2::aes(x = treatment, y = prob)) +
  ggplot2::geom_jitter(data = obs,
                       ggplot2::aes(x = treatment, y = proportion),
                       inherit.aes = FALSE, width = 0.08, height = 0,
                       shape = 1, colour = "grey55") +
  ggplot2::geom_pointrange(ggplot2::aes(ymin = asymp.LCL, ymax = asymp.UCL),
                           colour = agri_palette(1), linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(y = asymp.UCL + 0.03, label = .cld),
                     size = 4) +
  ggplot2::ylim(0.45, 0.92) +
  agri_theme() +
  ggplot2::labs(
    title = "Adjusted germination probability by treatment (binomial GLMM)",
    x = "Treatment", y = "Germination probability",
    caption = paste(strwrap(paste("Points: adjusted probabilities; bars: pointwise 95%",
                    "intervals back-transformed from the logit scale.",
                    "Means sharing a letter were not detected as different",
                    "(Tukey, alpha = 0.05)."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex02-germination-binomial.png", p, width = 7,
                height = 4.5, dpi = 300)
```

Treatment test: χ² = 20.78, df = 3, P = 0.00012 (type-II LR, random
block retained). Adjusted germination probabilities:

| Treatment | Probability | % | 95% CI | Letter |
|---|---:|---:|---|---|
| Bio | 0.616 | 61.6 | [0.554, 0.674] | b |
| Chemical | 0.752 | 75.2 | [0.695, 0.802] | a |
| Control | 0.712 | 71.2 | [0.653, 0.765] | ab |
| Priming | 0.792 | 79.2 | [0.737, 0.838] | a |

Pairwise odds ratios (Tukey-adjusted; tests on the logit scale):

| Contrast | Odds ratio | 95% CI | P |
|---|---:|---|---:|
| Bio / Chemical | 0.53 | [0.32, 0.88] | 0.0063 |
| Bio / Control | 0.65 | [0.40, 1.06] | 0.106 |
| Bio / Priming | 0.42 | [0.25, 0.71] | 0.00012 |
| Chemical / Control | 1.23 | [0.73, 2.06] | 0.744 |
| Chemical / Priming | 0.80 | [0.46, 1.38] | 0.711 |
| Control / Priming | 0.65 | [0.38, 1.11] | 0.165 |

![Adjusted germination probabilities from 0.62 (Bio, letter b) to 0.79 (Priming, letter a), with pointwise 95% intervals and observed plot proportions.](figs/ex02-germination-binomial.png)

**Interpretation.** Priming (79.2%) and Chemical (75.2%) germinate
better than Bio (61.6%): the Bio/Priming odds ratio is 0.42
[0.25, 0.71]. Bio is also numerically below the Control (71.2%), but
that contrast was not detected (OR 0.65, P = 0.106) — the `ab` letter
for Control records exactly this ambiguity. Modelling the percentage
as Gaussian would have discarded the denominator (50 seeds per plot)
and its binomial variance.

### Example 3 — Factorial interaction with lowercase/UPPERCASE letters

Simulated pods per plant for 3 cultivars × 3 nitrogen levels in 6
blocks, with a planted interaction.

```r
# Example 3 -- Two-factor factorial (cultivar x nitrogen) with interaction:
# lowercase letters compare cultivars within each nitrogen level and
# UPPERCASE letters compare nitrogen levels within each cultivar.
# Simulated data with a declared generating mechanism; run from the
# README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270103)

d <- expand.grid(block = factor(1:6),
                 cultivar = factor(c("C1", "C2", "C3")),
                 nitrogen = factor(c("N0", "N60", "N120"),
                                   levels = c("N0", "N60", "N120")))
eta <- 2.0 + c(C1 = 0, C2 = 0.25, C3 = 0.10)[as.character(d$cultivar)] +
  c(N0 = 0, N60 = 0.45, N120 = 0.55)[as.character(d$nitrogen)] +
  ifelse(d$cultivar == "C2" & d$nitrogen == "N120", 0.35, 0) +
  ifelse(d$cultivar == "C3" & d$nitrogen == "N60", 0.30, 0) +
  rnorm(6, 0, 0.18)[d$block]
d$pods <- rnbinom(nrow(d), mu = exp(eta), size = 6)

des <- agri_design(d, design = "factorial",
                   treatment = c("cultivar", "nitrogen"), block = "block")
agri_design_formula(des, "pods")  # pods ~ cultivar * nitrogen + (1 | block)

fit <- agri_model(data = d, response = "pods", design = des,
                  family = "nbinom2")
print(fit)
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)

# Factorial compact letters. The first factor uses lowercase letters,
# the second UPPERCASE; letters from different families (rows/columns
# of the display) are not comparable with each other.
fcld <- agri_factorial_cld(fit, c("cultivar", "nitrogen"), adjust = "tukey")
tab <- as.data.frame(fcld)
tab <- tab[order(tab$nitrogen, tab$cultivar), ]
print(tab[, c("cultivar", "nitrogen", "response", "asymp.LCL", "asymp.UCL",
              ".cld_lower", ".cld_upper", ".cld")], row.names = FALSE)

# Simple effects behind the lowercase letters: cultivar ratios within
# each nitrogen level (Tukey-adjusted within each family).
se <- agri_simple_effects(fit, focal = "cultivar", by = "nitrogen")
print(se$table)

p <- agri_plot_factorial(fit, c("cultivar", "nitrogen"), style = "points") +
  ggplot2::labs(
    title = "Pods per plant: cultivar x nitrogen interaction (NB2 GLMM)",
    caption = paste(strwrap(paste("Adjusted cell means on the response (count) scale with",
                    "pointwise 95% intervals; observed plot values are shown",
                    "as smaller points. See the table for the lowercase /",
                    "UPPERCASE compact letters."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex03-factorial-cld.png", p, width = 7, height = 4.5,
                dpi = 300)
```

Type-II LR tests: cultivar χ² = 6.30 (df = 2, P = 0.043), nitrogen
χ² = 16.31 (df = 2, P = 0.00029), cultivar × nitrogen χ² = 13.30
(df = 4, P = 0.0099). Because the interaction is present, main-effect
letters alone would mislead; the factorial display compares each factor
within the levels of the other.

Adjusted cell means (count scale, pointwise 95% CI). **Lowercase**
letters compare cultivars within a nitrogen level; **UPPERCASE**
letters compare nitrogen levels within a cultivar. Letters from
different families are not comparable.

| Cultivar | Nitrogen | Mean | 95% CI | Lower | Upper |
|---|---|---:|---|---|---|
| C1 | N0 | 6.33 | [4.15, 9.67] | b | B |
| C2 | N0 | 14.50 | [10.23, 20.56] | a | B |
| C3 | N0 | 11.00 | [7.61, 15.90] | ab | B |
| C1 | N60 | 15.17 | [10.73, 21.44] | ab | A |
| C2 | N60 | 12.00 | [8.36, 17.23] | b | B |
| C3 | N60 | 22.83 | [16.50, 31.61] | a | A |
| C1 | N120 | 16.83 | [11.98, 23.65] | b | A |
| C2 | N120 | 30.33 | [22.15, 41.53] | a | A |
| C3 | N120 | 18.00 | [12.86, 25.20] | ab | AB |

![Pods per plant by cultivar within each nitrogen level, with adjusted means, 95% intervals, observed values, and lowercase/UPPERCASE compact letters.](figs/ex03-factorial-cld.png)

**Interpretation.** Read a row of the table as: at N120, C2 (30.33,
`a A`) out-yields C1 (16.83, `b A`) — simple-effect ratio C1/C2 = 0.55,
P = 0.034 — while C3 (`ab AB`) is not separated from either. Read a
column as: C2 responds to nitrogen only at N120 (`B, B, A`), whereas C1
already responds at N60 (`B, A, A`). No omnibus P value decides this
decomposition automatically; it is requested explicitly.

### Example 4 — Distributional regression (GAMLSS): location and scale

```r
# Example 4 -- Distributional regression (GAMLSS): model the location (mu)
# and the scale (sigma) of biomass as functions of dose, instead of
# assuming constant variance. Run from the README directory.
library(agriGLMflow)
set.seed(20270104)
data(agri_distreg)  # simulated: biomass at 20 doses x 4 treatments;
                    # spread increases with dose by construction

# Gamma family (positive response). Two nested scale models are compared
# descriptively by GAIC; no model is selected automatically.
constant <- agri_gamlss(data = agri_distreg, formula = biomass ~ dose + treatment,
                        family = "gamlss_GA")
varying  <- agri_gamlss(data = agri_distreg, formula = biomass ~ dose + treatment,
                        sigma = ~ dose, family = "gamlss_GA")
print(agri_gaic(constant_sigma = constant, dose_sigma = varying),
      row.names = FALSE)

# Explicit tests per distributional parameter. The sigma test asks
# whether variability changes with dose -- a question a plain GLM
# cannot even state.
print(agri_anova(varying, type = "II", test = "LR", component = "mu")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)
print(agri_anova(varying, type = "II", test = "LR", component = "sigma")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# Natural-scale parameters and conditional centiles for the Control
# treatment. The 10th/90th centiles describe plant-to-plant variability
# of the fitted distribution; they are not confidence limits.
nd <- data.frame(dose = c(0, 100, 200),
                 treatment = factor("Control",
                                    levels = levels(agri_distreg$treatment)))
print(agri_distribution_predict(varying, newdata = nd, type = "parameter"),
      row.names = FALSE)
print(agri_distribution_predict(varying, newdata = nd, type = "quantile",
                                probs = c(0.1, 0.5, 0.9)), row.names = FALSE)

grid <- expand.grid(dose = seq(0, 200, by = 5),
                    treatment = factor(levels(agri_distreg$treatment),
                                       levels = levels(agri_distreg$treatment)))
centiles <- agri_distribution_predict(varying, newdata = grid,
                                      type = "quantile",
                                      probs = c(0.1, 0.5, 0.9))
p <- agri_plot_distributional(centiles, x = "dose", by = "treatment",
                              style = "curves") +
  ggplot2::guides(shape = "none", linetype = "none") +
  ggplot2::labs(
    title = "Conditional biomass centiles by dose and treatment (GAMLSS-GA)",
    caption = paste(strwrap(paste("Curves: fitted 10th, 50th and 90th centiles of the",
                    "conditional distribution (response scale). The widening",
                    "band reflects sigma increasing with dose; centiles are",
                    "not confidence intervals for the mean."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex04-gamlss-distributional.png", p, width = 7,
                height = 4.5, dpi = 300)
```

Descriptive GAIC comparison (identical mean formula; only the scale
model differs; no model is selected automatically):

| Model | df | logLik | GAIC | ΔGAIC |
|---|---:|---:|---:|---:|
| constant sigma | 6 | −230.00 | 472.01 | 12.42 |
| sigma ~ dose | 7 | −222.79 | 459.58 | 0.00 |

Explicit parameter tests (type-II LR): for μ, dose χ² = 111.94
(df = 1, P = 3.7×10⁻²⁶) and treatment χ² = 40.76 (df = 3,
P = 7.4×10⁻⁹); for σ, dose χ² = 14.42 (df = 1, P = 0.00015).

Control treatment, natural-scale parameters and conditional centiles.
For the Gamma family σ is a coefficient-of-variation parameter:

| Dose | μ | σ | 10th centile | Median | 90th centile |
|---:|---:|---:|---:|---:|---:|
| 0 | 41.94 | 0.046 | 39.50 | 41.91 | 44.41 |
| 100 | 53.13 | 0.077 | 47.96 | 53.03 | 58.44 |
| 200 | 67.32 | 0.130 | 56.40 | 66.94 | 78.72 |

![Conditional biomass centiles (10th, 50th, 90th) increasing and widening with dose in each of the four treatments.](figs/ex04-gamlss-distributional.png)

**Interpretation.** Dose raises the mean (μ from 41.94 to 67.32 in the
Control) *and* the relative variability (σ from 0.046 to 0.130, about
2.8×): the 10th–90th centile band widens from roughly [39.5, 44.4] to
[56.4, 78.7]. A constant-variance GLM would average this away and
misstate prediction uncertainty at high doses. The centiles describe
plant-to-plant variability of the fitted distribution; they are not
confidence limits for μ, and the location parameter of a GAMLSS family
is not automatically the response mean in general.

### Example 5 — Ordinal stages (cumulative logit, VGAM)

```r
# Example 5 -- Ordinal phenological stage with a cumulative-link model
# (VGAM): category probabilities instead of treating stages as numbers.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270105)
data(agri_ordstage)  # simulated: vegetative < flowering < fruiting <
                     # maturity; 3 treatments x 70 plants, completely
                     # randomized
print(table(agri_ordstage$treatment, agri_ordstage$stage))

des <- agri_design(agri_ordstage, design = "crd", treatment = "treatment")
fit <- agri_ordinal(agri_ordstage, stage ~ treatment, design = des,
                    model = "cumulative", link = "logit")
print(fit)

# Is the proportional-odds (parallel) assumption tenable? The check
# refits a non-parallel model and compares by likelihood ratio.
chk <- agri_check_parallel(fit)
print(chk$test, row.names = FALSE)
cat(chk$note, "\n")

print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# Standardized category probabilities per treatment (response scale).
# Compact letters are intentionally not produced for VGAM categorical
# models; the probabilities themselves are the estimand.
probs <- agri_means(fit, specs = "treatment")$table
wide <- reshape(as.data.frame(probs)[, c("treatment", "outcome", "estimate")],
                idvar = "treatment", timevar = "outcome", direction = "wide")
names(wide) <- sub("estimate.", "", names(wide), fixed = TRUE)
print(wide, row.names = FALSE)
cat("Row sums:", round(rowSums(wide[, -1]), 6), "\n")

# Figure built from the computed probability table, stages in their
# natural order from the bottom of each bar.
long <- as.data.frame(probs)[, c("treatment", "outcome", "estimate")]
long$outcome <- factor(long$outcome,
                       levels = c("vegetative", "flowering", "fruiting",
                                  "maturity"))
long <- long[order(long$treatment, long$outcome), ]
long$mid <- ave(long$estimate, long$treatment,
                FUN = function(z) cumsum(z) - z / 2)
p <- ggplot2::ggplot(long, ggplot2::aes(x = treatment, y = estimate,
                                        fill = outcome)) +
  ggplot2::geom_col(width = 0.62, colour = "grey30",
                    position = ggplot2::position_stack(reverse = TRUE)) +
  ggplot2::geom_text(ggplot2::aes(y = mid, label = outcome), size = 3.5) +
  ggplot2::scale_fill_manual(values = agri_palette(4)) +
  agri_theme() +
  ggplot2::labs(
    title = "Predicted phenological-stage probabilities by treatment",
    x = "Treatment", y = "Probability", fill = "Stage",
    caption = paste(strwrap(paste("Stacked standardized probabilities (response scale,",
                    "rows sum to 1) from a cumulative-logit model. No compact",
                    "letters are assigned to VGAM categorical models."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex05-ordinal-vgam.png", p, width = 7, height = 4.5,
                dpi = 300)
```

Proportional-odds check: LR statistic 4.92, df = 4, P = 0.296 — no
evidence against the parallel (proportional-odds) model in these data,
subject to sparse-category caution. Treatment test: χ² = 19.77,
df = 2, P = 5.1×10⁻⁵.

Standardized category probabilities (rows sum to 1):

| Treatment | Vegetative | Flowering | Fruiting | Maturity |
|---|---:|---:|---:|---:|
| Bio | 0.373 | 0.226 | 0.177 | 0.224 |
| Control | 0.164 | 0.166 | 0.203 | 0.467 |
| Standard | 0.143 | 0.153 | 0.198 | 0.507 |

![Stacked stage probabilities: Bio plants are mostly vegetative/flowering, while about half of Control and Standard plants reach maturity.](figs/ex05-ordinal-vgam.png)

**Interpretation.** Bio delays development: 37.3% of plants are still
vegetative and only 22.4% reach maturity, against 50.7% maturity under
Standard. The estimand is the whole probability distribution over
ordered stages — no arbitrary numeric scores are invented. Compact
letters are intentionally not produced for VGAM categorical models.
Limitation: VGAM is a fixed-effects engine here; a design requiring
random experimental-unit effects is refused by the router rather than
silently simplified, so blocked ordinal trials need an explicit
fixed-block decision or a different engine.

### Example 6 — Dose-response regression and the optimum dose

```r
# Example 6 -- Quantitative dose-response: quadratic curve with random
# blocks, estimated optimum dose and plateau response with intervals.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270106)
data(agri_dose)  # simulated: yield at doses 0-200 in 5 blocks (RCBD)

des <- agri_design(agri_dose, design = "rcbd",
                   treatment = "dose", block = "block")

# The dose stays quantitative; it is never silently converted to a factor.
quad <- agri_regression(agri_dose, response = "yield", x = "dose",
                        model = "quadratic", design = des)
print(quad)
print(quad$targets, row.names = FALSE)

# A plateau model answers a different agronomic question (where does the
# response stop increasing?) and is fitted for comparison of targets,
# not selected by an automatic criterion.
plateau <- agri_regression(agri_dose, response = "yield", x = "dose",
                           model = "linear_plateau")
print(plateau$targets, row.names = FALSE)

# Fitted curve for a typical block (random effect = 0), predicted through
# the underlying agri_model on a dose grid.
grid <- data.frame(dose = seq(0, 200, by = 2),
                   block = factor(1, levels = levels(agri_dose$block)))
grid$yield <- as.numeric(agri_predict(quad$agri_model, newdata = grid,
                                      type = "typical"))
opt <- quad$targets[quad$targets$target == "x_optimum", ]
p <- ggplot2::ggplot(agri_dose, ggplot2::aes(x = dose, y = yield)) +
  ggplot2::geom_point(colour = agri_palette(1), size = 2) +
  ggplot2::geom_line(data = grid, colour = agri_palette(2)[2],
                     linewidth = 1) +
  ggplot2::geom_vline(xintercept = opt$estimate, linetype = "dashed",
                      colour = "grey40") +
  ggplot2::annotate("rect", xmin = opt$lower, xmax = opt$upper,
                    ymin = -Inf, ymax = Inf, alpha = 0.12,
                    fill = agri_palette(2)[2]) +
  agri_theme() +
  ggplot2::labs(
    title = "Yield dose-response: quadratic curve with random blocks",
    x = "Dose", y = "Yield",
    caption = paste(strwrap(paste("Observed plot yields and the fitted quadratic mean curve",
                    "for a typical block (response scale); dashed line and",
                    "shaded band: optimum dose and its pointwise 95% interval",
                    "from the target table. Do not extrapolate the downturn",
                    "beyond the observed dose range without agronomic",
                    "justification."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex06-dose-response.png", p, width = 7, height = 4.5,
                dpi = 300)
```

Quadratic model with random blocks (glmmTMB) — dose-response targets
with pointwise 95% intervals:

| Target | Estimate | SE | 95% CI |
|---|---:|---:|---|
| Optimum dose | 133.68 | 7.54 | [118.90, 148.46] |
| Response at optimum | 76.69 | 1.29 | [74.17, 79.22] |

For comparison, a fixed-effects linear-plateau fit gives breakpoint
88.57 [59.87, 117.27] and plateau 75.00 [72.48, 77.52]; it answers a
different question (where the response stops increasing) and, being
fitted without blocks, its interval is not directly comparable with the
mixed-model targets above.

![Yield against dose with the fitted quadratic curve for a typical block, the optimum dose marked by a dashed line and its 95% interval shaded.](figs/ex06-dose-response.png)

**Interpretation.** Yield rises from about 58 at dose 0 to a maximum of
about 76.7 near dose 134, with the optimum located only within
[118.9, 148.5] — a 30-unit-wide interval that should temper any
single-value fertilizer recommendation. The downturn after the optimum
is a property of the quadratic form inside the observed range; do not
extrapolate it beyond dose 200 without agronomic justification.

### Example 7 — Few blocks and bootstrap interval calibration

Simulated seedling survival, 3 treatments × 4 blocks × 20 plants. The
independent unit is the block, not the plant.

```r
# Example 7 -- Few blocks (4) and bootstrap calibration: wild cluster
# bootstrap by whole block, with percentile, transformed and t intervals
# compared side by side. Simulated data; run from the README directory.
library(agriGLMflow)
set.seed(20270107)

# Seedling survival (0/1) for 20 plants per plot, 3 treatments, 4 blocks.
d <- expand.grid(plant = 1:20,
                 treatment = factor(c("Control", "Bio", "Standard"),
                                    levels = c("Control", "Bio", "Standard")),
                 block = factor(1:4))
eta <- qlogis(c(Control = 0.55, Bio = 0.72, Standard = 0.80)[
                as.character(d$treatment)]) +
  c(-0.50, -0.15, 0.20, 0.45)[d$block]
d$survived <- rbinom(nrow(d), 1, plogis(eta))

des <- agri_design(d, design = "rcbd", treatment = "treatment",
                   block = "block", block_effect = "fixed")
fit <- agri_model(data = d, response = "survived", design = des,
                  family = "binomial", engine = "stats")
print(fit)
cld <- as.data.frame(agri_cld(fit, specs = "treatment"))
print(cld[, c("treatment", "prob", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# Wild cluster bootstrap: the independent unit is the block (4 clusters),
# not the plant. Reference means average response predictions over the
# observed rows of each treatment.
nd <- d
rownames(nd) <- paste0("row", seq_len(nrow(nd)))
boot <- agri_bootstrap(fit, R = 2000, type = "wild_cluster", unit = "block",
                       statistic = "prediction", newdata = nd, seed = 123)
cat("Successful replicates:", boot$successful, "of", boot$R,
    "| independent units (blocks):", boot$n_units, "\n")

W <- t(sapply(levels(d$treatment),
              function(tr) as.numeric(nd$treatment == tr) /
                sum(nd$treatment == tr)))
colnames(W) <- rownames(nd)

tabs <- lapply(c(percentile = "percentile", transformed = "transformed",
                 t = "t"),
               function(m) agri_bootstrap_intervals(
                 boot, method = m, means = W,
                 contrasts = rbind(Bio_minus_Control =
                                     c(Control = -1, Bio = 1, Standard = 0)),
                 odds_ratios = rbind(Bio_vs_Control = c("Bio", "Control"))))
for (nm in names(tabs)) {
  cat("\nMethod:", nm,
      "| few_blocks flag:", attr(tabs[[nm]], "agri_inference")$few_blocks, "\n")
  print(tabs[[nm]][, c("estimand", "kind", "estimate", "lower.CL",
                       "upper.CL", "SE", "status")], row.names = FALSE)
}
cat(attr(tabs$t, "agri_inference")$calibration, "\n")

# Figure: the Bio - Control difference and odds ratio under the three
# interval methods, built from the computed tables.
fig <- do.call(rbind, lapply(names(tabs), function(nm) {
  z <- tabs[[nm]][tabs[[nm]]$estimand %in%
                    c("Bio_minus_Control", "Bio_vs_Control"), ]
  data.frame(method = nm, estimand = z$estimand, estimate = z$estimate,
             lower = z$lower.CL, upper = z$upper.CL)
}))
fig$method <- factor(fig$method, levels = c("percentile", "transformed", "t"))
p <- ggplot2::ggplot(fig, ggplot2::aes(x = estimate, y = method,
                                       colour = method)) +
  ggplot2::geom_vline(data = data.frame(
                        estimand = c("Bio_minus_Control", "Bio_vs_Control"),
                        x = c(0, 1)),
                      ggplot2::aes(xintercept = x), inherit.aes = FALSE,
                      linetype = "dashed", colour = "grey40") +
  ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper)) +
  ggplot2::facet_wrap(~ estimand, scales = "free_x") +
  ggplot2::scale_colour_manual(values = agri_palette(3)) +
  agri_theme() +
  ggplot2::labs(
    title = "Wild cluster bootstrap intervals with only 4 blocks",
    x = "Estimate and pointwise 95% interval", y = NULL, colour = "Method",
    caption = paste(strwrap(paste("Difference is on the probability scale (null 0); odds",
                    "ratio is on the ratio scale (null 1). The t interval uses",
                    "df = blocks - 1 = 3 and is much wider; on the ratio scale",
                    "it can cross below zero, where the transformed (log)",
                    "interval is the coherent choice. All intervals are",
                    "pointwise and carry the few_blocks flag."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex07-bootstrap-few-blocks.png", p, width = 7,
                height = 4.5, dpi = 300)
```

Asymptotic adjusted probabilities give Control 0.405 (`b`), Bio 0.622
(`a`) and Standard 0.766 (`a`) — but with four blocks those z-intervals
are exactly what the package warns about. The wild cluster bootstrap
(2000/2000 successful replicates, 4 independent units,
`few_blocks = TRUE`) gives reference means 0.413 / 0.613 / 0.750 and:

| Estimand | Estimate | Percentile 95% CI | Transformed 95% CI | t 95% CI (df = 3) |
|---|---:|---|---|---|
| Bio − Control (probability) | 0.200 | [0.041, 0.348] | [0.030, 0.370] | [−0.075, 0.475] |
| Bio vs Control (odds ratio) | 2.25 | [1.18, 4.27] | [1.11, 4.58] | [−0.48, 4.98] |

![Bootstrap intervals for the Bio-Control survival difference and odds ratio under percentile, transformed and t methods; the t intervals are much wider and cross the null.](figs/ex07-bootstrap-few-blocks.png)

**Interpretation.** Percentile and transformed (logit/log) intervals
exclude the null, but the t interval with df = blocks − 1 = 3 — the
few-blocks inflation — includes it for the difference and even crosses
below zero for the odds ratio, where the transformed interval is the
coherent choice. Every interval carries status `pending_calibration`
and the `few_blocks` flag: the package's internal calibration harness
for declared RCBD scenarios finds that fewer than five independent
units undercover for every method (scenario evidence, not a universal
guarantee). The honest conclusion is that four blocks cannot firmly
establish this effect, whatever the asymptotic letters say. Note also
the implausibly narrow bootstrap SE for Standard (0.006): with four
clusters the score information is coarse, and such a value is a warning
sign, not precision.

### Example 8 — Multiresponse analysis, across-response adjustment, and prediction estimands

Simulated trial with three responses under one RCBD: insect counts
(NB2), germination (binomial) and biomass (Gaussian).

```r
# Example 8 -- Capstone: three responses under one design (multiresponse),
# a prespecified across-response adjustment, a journal-style table, and
# typical-block versus population-marginal prediction.
# Simulated data; run from the README directory.
library(agriGLMflow)
set.seed(20270108)

d <- expand.grid(block = factor(1:6),
                 treatment = factor(c("Control", "Bio", "Standard"),
                                    levels = c("Control", "Bio", "Standard")))
d$insects <- rnbinom(nrow(d),
                     mu = c(Control = 12, Bio = 7, Standard = 5)[
                            as.character(d$treatment)] *
                       exp(rnorm(6, 0, 0.15)[d$block]), size = 4)
d$total <- 50L
d$germinated <- rbinom(nrow(d), d$total,
                       c(Control = 0.64, Bio = 0.76, Standard = 0.82)[
                         as.character(d$treatment)])
d$biomass <- rnorm(nrow(d),
                   c(Control = 42, Bio = 51, Standard = 56)[
                     as.character(d$treatment)] + rnorm(6, 0, 2)[d$block], 4)

# One declared design, three response-specific families. This is not
# joint multivariate inference and no across-response adjustment is
# applied automatically.
w <- agri_multiresponse(
  d, c("insects", "germinated", "biomass"), treatment = "treatment",
  design = "rcbd", design_args = list(block = "block"),
  response_args = list(
    insects    = list(family = "nbinom2",
                      anova_args = list(type = "II", test = "LR")),
    germinated = list(family = "binomial", denominator = "total",
                      anova_args = list(type = "II", test = "LR")),
    biomass    = list(family = "gaussian",
                      anova_args = list(type = "II", test = "LR"))),
  workflow_args = list(posthoc = TRUE), seed = 123)
print(w$ledger[, c("response", "selected_family", "engine", "status")],
      row.names = FALSE)
for (nm in names(w$results)) {
  cat("\n--", nm, "\n")
  print(w$results[[nm]]$anova[, c("source", "df", "statistic", "p.value",
                                  "status")], row.names = FALSE)
  print(as.data.frame(w$results[[nm]]$means$table), row.names = FALSE)
}

# Prespecified family of three treatment hypotheses, Holm-adjusted
# across responses. Letters and intervals do not inherit this adjustment.
hyp <- list(
  insects    = list(response = "insects", source = "anova",
                    keys = c(source = "treatment", component = "conditional")),
  germinated = list(response = "germinated", source = "anova",
                    keys = c(source = "treatment", component = "conditional")),
  biomass    = list(response = "biomass", source = "anova",
                    keys = c(source = "treatment", component = "conditional")))
adj <- agri_adjust_responses(w, hyp, adjust = "holm")
print(adj$table[, c("hypothesis", "p.value.raw", "p.value.across",
                    "reject_across")], row.names = FALSE)

# Journal-style consolidated tables (formatting only; no refitting).
tabs <- agri_multiresponse_tables(w, adjustment = adj, style = "journal")
print(tabs$tables$means_side_by_side$display, row.names = FALSE)

# Typical block (random effect = 0) versus population-marginal
# (integrated over the block distribution) prediction for insect counts.
# These are different estimands; the legacy type = "marginal" is the
# typical-block quantity for glmmTMB and must not be read as population.
fit <- w$results$insects$selected_model
nd <- data.frame(treatment = factor(levels(d$treatment),
                                    levels = levels(d$treatment)),
                 block = factor(1, levels = levels(d$block)))
pred <- data.frame(
  treatment = nd$treatment,
  typical = as.numeric(agri_predict(fit, newdata = nd, type = "typical")),
  population_marginal = as.numeric(
    agri_predict(fit, newdata = nd, type = "population_marginal")))
pred$ratio_population_typical <- pred$population_marginal / pred$typical
print(pred, row.names = FALSE)

p <- agri_plot_multiresponse(w, adjustment = adj) +
  ggplot2::labs(
    title = "Treatment tests across three responses (Holm-adjusted)",
    caption = paste(strwrap(paste("One prespecified hypothesis per response; raw and",
                    "across-response Holm-adjusted P values. Adjustment",
                    "covers only this family of three tests."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex08-multiresponse.png", p, width = 7, height = 4.5,
                dpi = 300)
```

All three workflows return with verified row mapping. Treatment tests
(type-II LR) and the prespecified Holm adjustment across the family of
three hypotheses:

| Response | Family | χ² (df = 2) | Raw P | Holm P across responses |
|---|---|---:|---:|---:|
| insects | nbinom2 | 10.12 | 0.0063 | 0.0127 |
| germinated | binomial | 8.51 | 0.0142 | 0.0142 |
| biomass | gaussian | 17.35 | 0.00017 | 0.00051 |

Adjusted means side by side (journal-style consolidated table;
formatting only, no refitting; each response keeps its own scale and
pointwise 95% interval):

| Treatment | Insects (count) | Germination (prob.) | Biomass |
|---|---|---|---|
| Control | 14.55 [9.66, 21.91] | 0.691 [0.629, 0.746] | 46.37 [44.31, 48.44] |
| Bio | 6.35 [3.96, 10.20] | 0.751 [0.693, 0.801] | 49.88 [47.82, 51.95] |
| Standard | 5.41 [3.31, 8.86] | 0.794 [0.740, 0.840] | 53.85 [51.79, 55.92] |

Typical-block versus population-marginal prediction for insect counts:

| Treatment | Typical block (RE = 0) | Population-marginal | Ratio |
|---|---:|---:|---:|
| Control | 14.55 | 15.04 | 1.034 |
| Bio | 6.35 | 6.57 | 1.034 |
| Standard | 5.41 | 5.60 | 1.034 |

![Tile plot of the three prespecified treatment hypotheses, all rejected after Holm adjustment across responses, with adjusted P values printed in the cells.](figs/ex08-multiresponse.png)

**Interpretation.** Bio and Standard reduce insects and raise
germination and biomass relative to Control, and all three treatment
hypotheses survive Holm adjustment across responses. That adjustment
covers only this prespecified family of three tests: letters and
intervals do not inherit it, and this is not joint multivariate
inference. Finally, the two predictions differ by design, not by
error: the typical-block value sets the block effect to zero, while the
population-marginal value integrates over the fitted block distribution
(here 3.4% higher on the count scale). The legacy
`type = "marginal"` is the typical-block quantity for glmmTMB fits and
must not be read as population-marginal.

### Example 9 — Basic: grain yield in an RCBD, journal table

```r
# Example 9 -- Basic workflow: grain yield of four cultivars in a
# randomized complete block design (RCBD), Gaussian mixed model with
# random blocks, adjusted means with Tukey compact letters, tidy/glance
# summaries, a journal-style Estimate [95% CI] table, and a single-colour
# figure whose alternative text is recorded by the package.
# Simulated data with a declared generating mechanism; run from the
# README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270111)

# 1. Declared simulation: 4 cultivars x 8 blocks. True cultivar means are
#    5200, 5650, 6100 and 5800 kg/ha; block effects have SD 180 kg/ha and
#    plot residuals SD 260 kg/ha. No empirical result is claimed.
cultivar <- factor(rep(c("Alpha", "Beta", "Gamma", "Delta"), times = 8),
                   levels = c("Alpha", "Beta", "Gamma", "Delta"))
block <- factor(rep(1:8, each = 4))
true_mean <- c(Alpha = 5200, Beta = 5650, Gamma = 6100, Delta = 5800)
block_effect <- rnorm(8, mean = 0, sd = 180)
dat <- data.frame(
  block = block,
  cultivar = cultivar,
  yield = round(true_mean[as.character(cultivar)] +
                  block_effect[as.integer(block)] +
                  rnorm(32, mean = 0, sd = 260), 1)
)
print(aggregate(yield ~ cultivar, data = dat, mean), row.names = FALSE)

# 2. One auditable workflow call: design declaration, response check,
#    explicit Gaussian family (identity link, so means and contrasts are
#    differences in kg/ha), glmmTMB fit with random blocks, diagnostics
#    and post-hoc inference. Nothing is selected automatically.
wf <- agri_workflow(dat, response = "yield", treatment = "cultivar",
                    design = "rcbd", design_args = list(block = "block"),
                    family = "gaussian")
fit <- wf$selected_model
print(fit)
print(glance(fit)[, c("engine", "family", "nobs", "logLik", "AIC", "BIC",
                      "admissible")], row.names = FALSE)

# 3. Simulation-based diagnostics (seeded). Diagnostic P values are
#    exploratory; they do not select a family. The Pearson dispersion
#    ratio of a Gaussian mixed model is on the variance scale and is
#    descriptive only, so the simulated-residual tests are reported.
dg <- agri_diagnose(fit, simulate = TRUE, nsim = 250, seed = 123)
cat("Diagnostics overall:", dg$overall,
    "| convergence:", dg$convergence$status, "\n")
print(dg$DHARMa_details$tests[, c("test", "statistic", "p.value", "status")],
      row.names = FALSE)

# 4. Cultivar test: type-II likelihood-ratio test with the random block
#    term retained (it is not tested by this table). With eight blocks
#    the asymptotic (z / chi-square) inference deserves caution, as the
#    package warns.
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# 5. Adjusted means in tidy form (recorded table, renamed only) and
#    Tukey compact letters. Letters come from adjusted pairwise tests,
#    never from overlap of the pointwise mean intervals, and shared
#    letters mean "no difference detected", not equivalence.
print(tidy(wf$means)[, c("cultivar", "estimate", "std.error",
                         "conf.low", "conf.high")], row.names = FALSE)
cld <- agri_cld(fit, specs = "cultivar", adjust = "tukey")
tab <- as.data.frame(cld)
print(tab[, c("cultivar", "emmean", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# 6. Journal-style tables from the recorded workflow results: each
#    estimate is shown as Estimate [95% CI], with the standard error and
#    the separate limits omitted from the display only (the recorded
#    data keep full precision). Formatting performs no new calculation.
tabs <- agri_publication_tables(wf, language = "en", style = "journal",
                                digits = 1L)
journal_means <- tabs$tables$means$display[, c("cultivar", "emmean")]
names(journal_means) <- c("Cultivar", "Estimate [95% CI] (kg/ha)")
print(journal_means, row.names = FALSE)
journal_contrasts <- tabs$tables$contrasts$display[,
  c("contrast", "estimate", "p.value")]
names(journal_contrasts) <- c("Contrast", "Estimate [95% CI] (kg/ha)", "P")
print(journal_contrasts, row.names = FALSE)
cat(tail(tabs$tables$means$notes, 1), "\n")

# 7. Figure in a single declared colour (colour = "blue", resolved to
#    #0072B2): adjusted means, pointwise 95% intervals, observed plot
#    yields, and letters placed from the computed table. The package
#    records provenance and alternative text on the plot; retrieve them
#    with agri_plot_info() for the figure's alt text in a manuscript or
#    README (the letters added here come from the table in step 5).
p <- agri_plot_means(wf$means, colour = "blue") +
  ggplot2::geom_text(data = tab,
                     ggplot2::aes(x = cultivar, y = asymp.UCL * 1.05,
                                  label = .cld),
                     inherit.aes = FALSE, size = 4.5) +
  ggplot2::labs(title = "Adjusted grain yield by cultivar (Gaussian LMM, RCBD)",
                subtitle = paste("Letters: Tukey, alpha = 0.05; shared letter =\n",
                                 "no difference detected, not equivalence."),
                x = "Cultivar", y = "Adjusted mean yield (kg/ha)")
info <- agri_plot_info(p)
cat("Colour choice:", info$colour_choice, "\n")
cat("Alt text:", info$alt_text, "\n")
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex09-yield-journal.png", p, width = 7, height = 4.5,
                dpi = 300)

stopifnot(identical(tab$.cld[match(c("Gamma", "Delta", "Beta", "Alpha"),
                                  tab$cultivar)],
                    c("a", "a", "b", "c")),
          file.exists("figs/ex09-yield-journal.png"))
cat("PASS example 9\n")
```

Four cultivars × 8 blocks, Gaussian mixed model
(`yield ~ cultivar + (1 | block)`, glmmTMB). Cultivar
χ² = 33.36, df = 3, P = 2.7×10⁻⁷ (type-II LR; random block retained).
Adjusted means with Tukey letters, formatted as a journal table
(`agri_publication_tables(style = "journal")`, formatting only):

| Cultivar | Estimate [95% CI] (kg/ha) | Letter |
|---|---|---|
| Alpha | 5064.6 [4878.5; 5250.7] | c |
| Beta | 5440.2 [5254.1; 5626.3] | b |
| Gamma | 6016.0 [5829.9; 6202.2] | a |
| Delta | 5813.3 [5627.2; 5999.4] | a |

![Adjusted yield means by cultivar with pointwise 95% intervals and Tukey letters; Gamma and Delta share the top letter.](figs/ex09-yield-journal.png)

**Interpretation.** Gamma and Delta form the top group and were not
detected as different (difference 202.8 kg/ha, 95% CI includes 0);
Beta is intermediate and Alpha lowest. A shared letter is not proof of
equivalence — that is Example 10. With 8 blocks the intervals are
asymptotic (z), as the package warns.

### Example 10 — ★ Practical equivalence with TOST: bioinput vs fungicide

```r
# Example 10 -- Equivalence (TOST): is a bioinput equivalent to a
# standard fungicide for disease severity, within a pre-declared margin
# of +/-5 percentage points? A non-significant difference test cannot
# answer that question; two one-sided tests (TOST) with a declared
# agronomic margin can. Simulated data with a declared generating
# mechanism; run from the README directory so that figs/ is created
# beside it.
library(agriGLMflow)
set.seed(20270112)

# 1. Declared simulation: 3 treatments x 10 blocks (RCBD). True mean
#    severity is 38% untreated, 18% under the fungicide and 19% under
#    the bioinput (a true difference of +1 percentage point); block
#    effects have SD 2.5 and plot residuals SD 3.5 percentage points.
#    No empirical result is claimed.
treatment <- factor(rep(c("Untreated", "Fungicide", "Bioinput"), times = 10),
                    levels = c("Untreated", "Fungicide", "Bioinput"))
block <- factor(rep(1:10, each = 3))
true_mean <- c(Untreated = 38, Fungicide = 18, Bioinput = 19)
block_effect <- rnorm(10, mean = 0, sd = 2.5)
dat <- data.frame(
  block = block,
  treatment = treatment,
  severity = round(true_mean[as.character(treatment)] +
                     block_effect[as.integer(block)] +
                     rnorm(30, mean = 0, sd = 3.5), 1)
)
print(aggregate(severity ~ treatment, data = dat, mean), row.names = FALSE)

# 2. Model and scale. Severity is modelled here as a Gaussian response
#    in percent (values stay well inside 0-100), so the identity link
#    makes the Bioinput - Fungicide contrast a difference in percentage
#    points and a symmetric margin of +/-5 percentage points applies to
#    it directly. This choice of scale is the point: with a binomial or
#    beta model the response-scale contrast would be an odds ratio or a
#    ratio, a symmetric percentage-point margin would be ambiguous, and
#    agri_contrasts() would refuse equivalence_margin and require
#    explicit ratio bounds instead, e.g. equivalence_bounds =
#    c(1 / 1.10, 1.10) for +/-10% on the ratio scale.
des <- agri_design(dat, design = "rcbd", treatment = "treatment",
                   block = "block")
fit <- agri_model(data = dat, response = "severity", design = des,
                  family = "gaussian")
print(fit)
means <- agri_means(fit, specs = "treatment")
print(means$table[, c("treatment", "emmean", "SE", "asymp.LCL",
                      "asymp.UCL")], row.names = FALSE)

# 3. The single pre-planned contrast with TOST. The margin (+/-5
#    percentage points) is an agronomic decision that must be declared
#    before seeing the data in a real trial; 5 points is illustrative
#    here. Equivalence at one-sided alpha = 0.05 is declared only when
#    both one-sided tests reject, equivalently when the 90% interval
#    (level 1 - 2 * alpha) lies entirely inside [-5, +5]. One planned
#    contrast needs no multiplicity adjustment (adjust = "none"), so
#    p_tost_adj equals p_tost; Tukey/Dunnett adjust equality tests, not
#    TOST, and would leave p_tost_adj as NA rather than fake it.
ct <- agri_contrasts(fit, specs = "treatment",
                     method = list("Bioinput - Fungicide" = c(0, -1, 1)),
                     adjust = "none",
                     equivalence_margin = 5, equivalence_alpha = 0.05)
tab <- ct$table
print(tab[, c("contrast", "estimate", "SE", "p.value", "equiv_lower",
              "equiv_upper", "equiv_ci_lower", "equiv_ci_upper",
              "equiv_ci_level", "p_tost", "equivalent")],
      row.names = FALSE)
cat(ct$inference$tost$note, "\n")
cat(sprintf(paste0("Decision: difference test P = %.3f (no difference ",
                   "detected); TOST P = %.4f, 90%% CI [%.2f, %.2f] ",
                   "percentage points inside [-5, +5], so equivalence ",
                   "within +/-5 percentage points is declared.\n"),
            tab$p.value, tab$p_tost, tab$equiv_ci_lower,
            tab$equiv_ci_upper))

# 4. Figure built from the computed contrast table: the shaded band is
#    the declared equivalence region, the thick interval is the 90%
#    TOST interval that must lie inside it, and the thin interval is
#    the usual 95% interval for the difference test. Single declared
#    colour, resolved through agri_palette().
blue <- agri_palette(1, colour = "blue")
p <- ggplot2::ggplot(tab, ggplot2::aes(x = estimate, y = contrast)) +
  ggplot2::annotate("rect", xmin = -5, xmax = 5, ymin = -Inf, ymax = Inf,
                    fill = blue, alpha = 0.10) +
  ggplot2::geom_vline(xintercept = c(-5, 5), linetype = 2, colour = blue) +
  ggplot2::geom_vline(xintercept = 0, linetype = 3, colour = "grey45") +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = asymp.LCL, xmax = asymp.UCL),
                         orientation = "y", width = 0.08, colour = "grey45",
                         linewidth = 0.5) +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = equiv_ci_lower,
                                      xmax = equiv_ci_upper),
                         orientation = "y", width = 0.16, colour = blue,
                         linewidth = 1.1) +
  ggplot2::geom_point(colour = blue, size = 3) +
  ggplot2::annotate("text", x = 0, y = 1.32,
                    label = "declared equivalence region [-5, +5]",
                    colour = blue, size = 3.5) +
  ggplot2::coord_cartesian(xlim = c(-7, 7), ylim = c(0.6, 1.45)) +
  ggplot2::labs(
    title = "Bioinput vs fungicide: TOST equivalence for disease severity",
    x = "Difference in severity (percentage points)",
    y = NULL,
    caption = paste(strwrap(paste(
      "Point: adjusted Bioinput - Fungicide difference. Thick blue",
      "interval: 90% TOST interval; thin grey interval: 95% interval.",
      "Equivalence within the pre-declared +/-5 percentage-point margin",
      "is declared because the 90% interval lies entirely inside the",
      "shaded region (TOST, alpha = 0.05). A non-significant difference",
      "test alone would not prove equivalence."), width = 92),
      collapse = "\n"),
    alt = sprintf(paste0("One contrast, Bioinput minus Fungicide severity, ",
                         "estimated at %+.1f percentage points with a 90%% ",
                         "TOST interval from %+.1f to %+.1f, entirely inside ",
                         "the shaded declared equivalence region from -5 to ",
                         "+5 percentage points; equivalence is declared."),
                  tab$estimate, tab$equiv_ci_lower, tab$equiv_ci_upper))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex10-tost-equivalence.png", p, width = 7, height = 3.8,
                dpi = 300)

stopifnot(isTRUE(tab$equivalent),
          tab$equiv_ci_lower > -5, tab$equiv_ci_upper < 5,
          file.exists("figs/ex10-tost-equivalence.png"))
cat("PASS example 10\n")
```

Disease severity (%), three treatments × 10 blocks, Gaussian identity
model, so contrasts are differences in percentage points and a declared
margin of ±5 pp applies directly (`equivalence_margin = 5`). Adjusted
means: Untreated 37.56, Fungicide 16.39, Bioinput 17.77.

| Contrast | Estimate (pp) | SE | P (difference) | 90% CI (TOST) | P (TOST) | Equivalent |
|---|---:|---:|---:|---|---:|---|
| Bioinput − Fungicide | 1.380 | 1.471 | 0.348 | [−1.040; 3.800] | 0.0069 | TRUE |

![Bioinput minus fungicide difference with 90% and 95% intervals inside the shaded ±5 percentage-point equivalence band.](figs/ex10-tost-equivalence.png)

**Interpretation.** The difference test detects nothing (P = 0.348),
which alone proves nothing. TOST declares equivalence within ±5 pp
because the whole 90% CI lies inside the margin. The margin is
illustrative: in a real trial it must be declared before seeing the
data, and equivalence within a margin is not equality. On a ratio scale
(binomial/beta) bounds such as `c(1/1.10, 1.10)` are required instead.

### Example 11 — ★ Estimand and average marginal effects: pests with many zeros

```r
# Example 11 -- Estimands with many zeros: conditional mean versus
# unconditional mean in a zero-inflated Poisson (ZIP) model, RCBD.
# Self-contained; simulated data with a declared generating mechanism.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270120)

# 1. Declared simulation. Pest counts per plot, 4 control treatments x
#    12 blocks. Each treatment acts on BOTH parts of the ZIP process:
#    pi = probability of a structural zero (plot free of the pest) and
#    mu = Poisson mean when the pest is present. The chemical treatment
#    keeps most plots pest-free (pi = 0.70) but, where the pest does
#    occur, its conditional mean (11) is almost as high as the
#    untreated one (12). That contrast is what makes the estimand
#    choice matter. Block effects act on log(mu) with SD 0.35.
trt <- factor(c("Untreated", "BioA", "BioB", "Chemical"),
              levels = c("Untreated", "BioA", "BioB", "Chemical"))
d <- expand.grid(block = factor(1:12), treatment = trt)
pi_true <- c(Untreated = 0.05, BioA = 0.40, BioB = 0.55, Chemical = 0.70)
mu_true <- c(Untreated = 12, BioA = 9, BioB = 8, Chemical = 11)
pi_i <- pi_true[as.character(d$treatment)]
mu_i <- mu_true[as.character(d$treatment)] *
  exp(rnorm(12, 0, 0.35)[d$block])
d$pests <- ifelse(runif(nrow(d)) < pi_i, 0L, rpois(nrow(d), mu_i))

obs <- do.call(rbind, lapply(split(d, d$treatment), function(x)
  data.frame(treatment = x$treatment[1L], n = nrow(x),
             observed_mean = mean(x$pests),
             zero_fraction = mean(x$pests == 0))))
print(obs, row.names = FALSE, digits = 3)

# 2. Design first, then the explicit ZIP model. The zero process gets
#    its own treatment formula: pi is allowed to differ by treatment.
des <- agri_design(d, design = "rcbd",
                   treatment = "treatment", block = "block")
agri_design_formula(des, "pests")  # pests ~ treatment + (1 | block)
fit <- agri_model(data = d, response = "pests", design = des,
                  family = "zip", ziformula = ~ treatment)
print(fit)
cat("ZIP AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# A hurdle-Poisson fit is a sensitivity check, not a competitor chosen
# by AIC: the two mechanisms (structural zeros plus Poisson zeros,
# versus a single zero/non-zero hurdle with a truncated count part)
# are scientific assumptions, and here their AICs are practically
# identical, so the data alone cannot choose between them.
fit_h <- agri_model(data = d, response = "pests", design = des,
                    family = "hurdle_poisson", ziformula = ~ treatment)
cat("Hurdle-Poisson AIC =", round(fit_h$model_metrics$AIC, 2),
    " (descriptive only; the ZIP generating mechanism is retained)\n")

# 3. Conditional means. agri_means() on a zero-inflated fit summarizes
#    the conditional (count) component only and says so in a warning:
#    these are expected counts where the pest process is active, with
#    the structural-zero process excluded. They are NOT the expected
#    pest load per plot.
cond <- withCallingHandlers(
  agri_means(fit, specs = "treatment"),
  warning = function(w) {
    cat("Package warning (expected):", conditionMessage(w), "\n")
    invokeRestart("muffleWarning")
  })
cond_tab <- cond$table
print(cond_tab[, c("treatment", "rate", "SE", "asymp.LCL", "asymp.UCL")],
      row.names = FALSE, digits = 3)

# 4. Unconditional means: (1 - pi) * mu, zero process included.
#    type = "typical" is a typical block (random effect = 0);
#    type = "population_marginal" integrates over the fitted block
#    distribution, i.e. a new block drawn from that population. With a
#    log link the population mean exceeds the typical-block mean
#    (Jensen); the two are different estimands, not approximations of
#    each other.
grid <- data.frame(treatment = trt,
                   block = factor(1, levels = levels(d$block)))
typical <- as.numeric(agri_predict(fit, newdata = grid, type = "typical"))
popul <- as.numeric(agri_predict(fit, newdata = grid,
                                 type = "population_marginal"))

estimands <- data.frame(
  treatment = trt,
  observed_mean = obs$observed_mean[match(trt, obs$treatment)],
  conditional_mean = cond_tab$rate[match(trt, cond_tab$treatment)],
  unconditional_typical = typical,
  unconditional_population = popul)
# Implied structural-zero probability at a typical block.
estimands$pi_typical <- 1 - estimands$unconditional_typical /
  estimands$conditional_mean
print(estimands, row.names = FALSE, digits = 3)
stopifnot(all(estimands$unconditional_population >
              estimands$unconditional_typical),
          all(estimands$conditional_mean >
              estimands$unconditional_typical))

# 5. Average marginal effects (AMEs) on the unconditional mean:
#    every observed row is set counterfactually to each treatment and
#    predictions are averaged (standardization). The target declares
#    the estimand: "typical" (block effect zero) or "population"
#    (integrated over blocks). No multiplicity adjustment is applied.
for (tg in c("typical", "population")) {
  eff <- agri_effects(fit, variables = "treatment",
                      type = "difference", target = tg)
  cat("\nAME differences, unconditional mean, target =", tg, "\n")
  print(eff$table[, c("contrast", "estimate", "SE", "lower.CL",
                      "upper.CL", "p.value")],
        row.names = FALSE, digits = 3)
}

# 6. Figure: the same treatments under three estimands. Ranking by
#    the conditional mean alone would put Chemical second-worst;
#    on the unconditional scale it is clearly better than Untreated
#    because most of its plots are pest-free.
long <- rbind(
  data.frame(treatment = estimands$treatment,
             estimand = "Conditional mean\n(count part only)",
             value = estimands$conditional_mean),
  data.frame(treatment = estimands$treatment,
             estimand = "Unconditional, typical block",
             value = estimands$unconditional_typical),
  data.frame(treatment = estimands$treatment,
             estimand = "Unconditional, population of blocks",
             value = estimands$unconditional_population))
long$estimand <- factor(long$estimand, levels = unique(long$estimand))
p <- ggplot2::ggplot(long, ggplot2::aes(x = treatment, y = value,
                                        fill = estimand)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8),
                    width = 0.72) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", value)),
                     position = ggplot2::position_dodge(width = 0.8),
                     vjust = -0.4, size = 3.2) +
  ggplot2::scale_fill_manual(values = c("#B2182B", "#2166AC", "#67A9CF")) +
  ggplot2::labs(
    x = NULL, y = "Expected pests per plot", fill = "Estimand",
    title = "Conditional versus unconditional means (ZIP, RCBD)",
    caption = paste(strwrap(paste(
      "Simulated data. Conditional bars exclude the structural-zero",
      "process and are not expected pest loads; unconditional bars",
      "include it, for a typical block (random effect zero) or",
      "integrated over the fitted block distribution."), width = 92),
      collapse = "\n")) +
  ggplot2::theme_bw() +
  ggplot2::theme(legend.position = "bottom")
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex11-estimands-ame.png", p, width = 7.5, height = 4.8,
                dpi = 300)
stopifnot(file.exists("figs/ex11-estimands-ame.png"))
cat("PASS example 11\n")
```

Zero-inflated Poisson in an RCBD (4 treatments × 12 blocks,
`ziformula = ~ treatment`); hurdle-Poisson as sensitivity
(AIC 222.01 vs 222.00 — the mechanism is not identifiable from these
data; the choice is scientific). `agri_means()` warns that its means
summarize the conditional component only. The estimands differ:

| Treatment | Observed mean | Conditional mean | Unconditional, typical | Unconditional, population |
|---|---:|---:|---:|---:|
| Untreated | 9.42 | 10.23 | 9.38 | 9.82 |
| BioA | 4.58 | 9.63 | 4.81 | 5.04 |
| BioB | 4.25 | 7.91 | 3.96 | 4.15 |
| Chemical | 5.17 | 12.85 | 4.28 | 4.49 |

Average marginal effects vs Untreated (typical target): BioA −4.56
(P = 0.024), BioB −5.42 (P = 0.003), Chemical −5.10 (P = 0.027);
population-target effects are slightly larger in magnitude.

![Grouped bars comparing conditional, typical unconditional and population unconditional means by treatment; Chemical reverses rank between conditional and unconditional.](figs/ex11-estimands-ame.png)

**Interpretation.** Chemical has the highest conditional mean (12.85):
where the pest occurs it is abundant. But two thirds of its plots are
pest-free, so the expected load per plot is low (4.28 typical, 4.49
population). Each number answers a different question, and the estimand
travels declared with the table. Population means exceed typical-block
means (log link, Jensen). The zero and count components separately are
weakly identified; the unconditional mean is far more stable.

### Example 12 — Intermediate: beta regression for severity proportions

```r
# Example 12 -- Beta regression for disease severity as a
# proportion in (0, 1): cultivar x management factorial in blocks.
# Self-contained; simulated data with a declared generating mechanism.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270114)

# 1. Declared simulation. Severity = proportion of leaf area affected,
#    3 cultivars x 3 managements x 8 blocks. The mean follows a logit
#    model with a cultivar x management interaction (C1 responds
#    extra strongly to Organic management); observations are beta
#    with precision phi = 25, so variance is mu(1-mu)/(1+phi) and
#    shrinks near the boundaries -- the behaviour a Gaussian model on
#    raw percentages cannot represent. Block effects act on the logit
#    scale with SD 0.20.
d <- expand.grid(block = factor(1:8),
                 cultivar = factor(c("C1", "C2", "C3")),
                 management = factor(c("Conventional", "Integrated",
                                       "Organic"),
                                     levels = c("Conventional",
                                                "Integrated", "Organic")))
eta <- -0.60 +
  c(C1 = 0.35, C2 = 0, C3 = -0.30)[as.character(d$cultivar)] +
  c(Conventional = 0.45, Integrated = 0,
    Organic = -0.35)[as.character(d$management)] +
  ifelse(d$cultivar == "C1" & d$management == "Organic", -0.50, 0) +
  rnorm(8, 0, 0.20)[d$block]
mu <- plogis(eta)
phi <- 25
d$severity <- rbeta(nrow(d), mu * phi, (1 - mu) * phi)
# Beta support is the OPEN interval (0, 1): exact zeros or ones (no
# disease at all, or a fully destroyed leaf) are not beta data and
# would need a zero/one-inflated extension, never a silent nudge.
stopifnot(all(d$severity > 0 & d$severity < 1))
cat("Severity range:", round(range(d$severity), 3), "\n")

# 2. Factorial design in blocks, explicit beta family (logit link).
des <- agri_design(d, design = "factorial",
                   treatment = c("cultivar", "management"),
                   block = "block")
agri_design_formula(des, "severity")
# severity ~ cultivar * management + (1 | block)
fit <- agri_model(data = d, response = "severity", design = des,
                  family = "beta")
print(fit)
cat("AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# 3. Type-II likelihood-ratio tests (random block retained, not
#    tested by this table). With an interaction present, management
#    effects are read within cultivars below, not from main-effect
#    letters alone.
anov <- agri_anova(fit, type = "II", test = "LR")
print(anov[, c("source", "df", "statistic", "p.value", "status")],
      row.names = FALSE, digits = 3)

# 4. Adjusted cell means on the proportion scale (tests and intervals
#    are computed on the logit scale and back-transformed, so the
#    intervals stay inside (0, 1) and are asymmetric).
means <- agri_means(fit, specs = c("cultivar", "management"))
tab <- means$table
tab <- tab[order(tab$cultivar, tab$management), ]
out <- data.frame(cultivar = tab$cultivar, management = tab$management,
                  mean_proportion = tab$response,
                  mean_percent = 100 * tab$response,
                  SE = tab$SE,
                  lower = tab$asymp.LCL, upper = tab$asymp.UCL)
print(out, row.names = FALSE, digits = 3)

# 5. Contrasts as simple effects: management odds ratios within each
#    cultivar (Tukey-adjusted within each cultivar family). An odds
#    ratio above 1 means higher severity odds for the first
#    management; read it together with the proportion differences in
#    the table above, since odds ratios exaggerate differences when
#    proportions are not small.
se <- agri_simple_effects(fit, focal = "management", by = "cultivar",
                          adjust = "tukey")
print(se$table[, c("cultivar", "contrast", "odds.ratio", "asymp.LCL",
                   "asymp.UCL", "p.value")],
      row.names = FALSE, digits = 3)

# 6. Figure: observed plot severities with adjusted cell means and
#    pointwise 95% intervals, by management within cultivar.
plot_tab <- out
p <- ggplot2::ggplot() +
  ggplot2::geom_jitter(data = d,
                       ggplot2::aes(x = management, y = severity),
                       width = 0.12, height = 0, size = 1.6,
                       alpha = 0.55, colour = "grey40") +
  ggplot2::geom_errorbar(
    data = plot_tab,
    ggplot2::aes(x = management, ymin = lower, ymax = upper),
    width = 0.12, colour = "#2166AC", linewidth = 0.7) +
  ggplot2::geom_point(
    data = plot_tab,
    ggplot2::aes(x = management, y = mean_proportion),
    size = 3, colour = "#2166AC") +
  ggplot2::facet_wrap(~ cultivar) +
  ggplot2::scale_y_continuous(limits = c(0, 0.75),
                              labels = function(z) paste0(100 * z, "%")) +
  ggplot2::labs(
    x = NULL, y = "Disease severity (proportion of leaf area)",
    title = "Beta model: severity by cultivar x management (factorial, blocks)",
    caption = paste(strwrap(paste(
      "Simulated data. Grey points: observed plot severities;",
      "blue points: adjusted cell means on the proportion scale;",
      "bars: pointwise 95% intervals back-transformed from the",
      "logit scale."), width = 92), collapse = "\n")) +
  ggplot2::theme_bw() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20,
                                                     hjust = 1))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex12-beta-severity.png", p, width = 7.5, height = 4.8,
                dpi = 300)
stopifnot(file.exists("figs/ex12-beta-severity.png"))
cat("PASS example 12\n")
```

Leaf-area severity in (0, 1), 3 cultivars × 3 managements × 8 blocks,
`family = "beta"`. Type-II LR: cultivar P = 0.003, management
P = 2.3×10⁻⁹, interaction P = 0.034.

| Cultivar | Conventional | Integrated | Organic |
|---|---:|---:|---:|
| C1 | 0.523 [0.457–0.589] | 0.371 [0.309–0.437] | 0.259 [0.206–0.321] |
| C2 | 0.506 [0.439–0.572] | 0.350 [0.290–0.416] | 0.276 [0.222–0.339] |
| C3 | 0.326 [0.267–0.391] | 0.360 [0.299–0.426] | 0.209 [0.161–0.267] |

![Observed severity points and adjusted beta-regression means with 95% intervals, faceted by cultivar.](figs/ex12-beta-severity.png)

**Interpretation.** Organic management reduces severity in all three
cultivars, but the gradient depends on cultivar: C1/C2 improve at each
step, whereas in C3 Conventional ≈ Integrated and only Organic
separates. A continuous proportion without a known denominator is
neither binomial nor Gaussian. Beta regression excludes exact 0/1
values; those need a zero/one-inflated model, never a silent nudge.

### Example 13 — Intermediate–advanced: declared censoring at a detection limit

```r
# Example 13 -- Declared censoring at a detection / counting limit
# ---------------------------------------------------------------------------
# Question: what happens when the instrument, not biology, truncates the
# response -- counts capped at 12 by the counting protocol, and residue
# concentrations below a limit of detection (LOD) recorded at the LOD?
# Treating capped values as exact ("naive") compresses treatment differences
# exactly where censoring is heaviest. agri_censored() requires the censoring
# to be declared explicitly (upper = , left = , ...) and puts the censored
# contribution P(Y >= cap) / P(Y <= LOD) in the likelihood instead.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex13.R
library(agriGLMflow)

## ---- Scenario A: Poisson counts capped at 12 (right-censoring) ----------
set.seed(505)
trt_levels <- c("Control", "Biocontrol", "Chemical")
n_per <- 40L
trt <- factor(rep(trt_levels, each = n_per), levels = trt_levels)
true_lambda <- c(Control = 18, Biocontrol = 11, Chemical = 6)
cap <- 12L
count_true <- rpois(length(trt), lambda = true_lambda[trt])
pests <- data.frame(trt = trt, count = pmin(count_true, cap))  # recorded data

capped_share <- tapply(pests$count >= cap, pests$trt, mean)
cat("Share of records at the cap of", cap, "by treatment:\n")
print(round(capped_share, 3))

# Naive: capped counts analysed as if exact.
m_naive <- agri_model(pests, formula = count ~ trt,
                      family = "poisson", engine = "stats")
# Declared: rows at the cap are right-censored, contributing P(Y >= 12).
m_cens <- agri_censored(pests, count ~ trt, family = "poisson", upper = cap)
cat("\nCensoring declaration recorded by the fit:\n")
print(m_cens$censoring$counts)          # exact / left / right / interval
cat(m_cens$censoring$semantics, "\n")

coef_table <- function(fit, label) {
  b <- coef(fit); se <- sqrt(diag(vcov(fit)))
  data.frame(model = label, term = names(b), estimate = unname(b),
             SE = unname(se), row.names = NULL)
}
cat("\nTable 1. Log-scale coefficients, naive vs declared-censored (Poisson)\n")
tab_coef <- rbind(coef_table(m_naive$engine_fit, "Naive Poisson"),
                  coef_table(m_cens$engine_fit, "Censored Poisson"))
print(transform(tab_coef, estimate = round(estimate, 3), SE = round(SE, 3)),
      row.names = FALSE)

means_naive <- agri_means(m_naive, "trt")$table
means_cens  <- agri_means(m_cens, "trt")$table   # point estimates (see note)
tab_means <- data.frame(
  treatment = trt_levels,
  true_mean = unname(true_lambda),
  capped_share = round(unname(capped_share[trt_levels]), 3),
  naive_mean = means_naive$rate[match(trt_levels, means_naive$trt)],
  naive_LCL  = means_naive$asymp.LCL[match(trt_levels, means_naive$trt)],
  naive_UCL  = means_naive$asymp.UCL[match(trt_levels, means_naive$trt)],
  censored_mean = means_cens$estimate[match(trt_levels, means_cens$trt)])
cat("\nTable 2. Treatment means vs known truth (Poisson, cap = 12)\n")
print(transform(tab_means, naive_mean = round(naive_mean, 2),
                naive_LCL = round(naive_LCL, 2), naive_UCL = round(naive_UCL, 2),
                censored_mean = round(censored_mean, 2)), row.names = FALSE)
cat("Note: agri_means() on the VGAM censored fit returns standardized point\n",
    "estimates without SEs/intervals in this version; uncertainty for the\n",
    "censored model is read from the coefficient table above.\n", sep = "")

## ---- Scenario B: normal concentrations below an LOD (left-censoring) ----
set.seed(506)
dose_levels <- c("Low", "Medium", "High")
dose <- factor(rep(dose_levels, each = n_per), levels = dose_levels)
true_mu <- c(Low = 0.18, Medium = 0.45, High = 0.85); lod <- 0.15
conc_true <- rnorm(length(dose), mean = true_mu[dose], sd = 0.22)
residue <- data.frame(dose = dose,
                      conc = pmax(conc_true, lod),          # recorded at LOD
                      left_censored = conc_true <= lod)     # declared flag
cat("\nShare below the LOD of", lod, "by dose:\n")
print(round(tapply(residue$left_censored, residue$dose, mean), 3))

m_naive_n <- agri_glm(data = residue, formula = conc ~ dose)
m_cens_n  <- agri_censored(residue, conc ~ dose, family = "normal",
                           left = "left_censored")
cat("\nCensoring counts (normal):\n"); print(m_cens_n$censoring$counts)

# The censored-normal fit also estimates log(sigma) as "(Intercept):2".
cat("\nTable 3. Coefficients, naive vs declared-censored (normal, LOD = 0.15)\n")
tab_coef_n <- rbind(coef_table(m_naive_n$engine_fit, "Naive Gaussian"),
                    coef_table(m_cens_n$engine_fit, "Censored normal"))
print(transform(tab_coef_n, estimate = round(estimate, 3), SE = round(SE, 3)),
      row.names = FALSE)

means_naive_n <- agri_means(m_naive_n, "dose")$table
means_cens_n  <- agri_means(m_cens_n, "dose")$table
tab_means_n <- data.frame(
  dose = dose_levels, true_mean = unname(true_mu),
  below_LOD_share = round(unname(tapply(residue$left_censored,
                                        residue$dose, mean)[dose_levels]), 3),
  naive_mean = means_naive_n$emmean[match(dose_levels, means_naive_n$dose)],
  censored_mean = means_cens_n$estimate[match(dose_levels, means_cens_n$dose)])
cat("\nTable 4. Dose means vs known truth (normal, LOD = 0.15)\n")
print(transform(tab_means_n, naive_mean = round(naive_mean, 3),
                censored_mean = round(censored_mean, 3)), row.names = FALSE)

## ---- Figure --------------------------------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex13-censoring.png", width = 1800, height = 850, res = 200)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 3, 1))
plot_panel <- function(tab, group, naive, cens, truth, share, ylab, main) {
  x <- seq_len(nrow(tab)); w <- 0.18
  plot(x, tab[[truth]], ylim = range(c(tab[[naive]], tab[[cens]],
                                       tab[[truth]])) * c(0.92, 1.08),
       xaxt = "n", xlim = c(0.55, 3.45), xlab = "", ylab = ylab, main = main, pch = 4, cex = 1.4,
       lwd = 2, col = "grey30")
  axis(1, at = x, labels = tab[[group]])
  points(x - w, tab[[naive]], pch = 16, col = "#C0392B", cex = 1.2)
  points(x + w, tab[[cens]],  pch = 17, col = "#1A6B54", cex = 1.2)
  text(x, par("usr")[3] + 0.04 * diff(par("usr")[3:4]),
       sprintf("%.0f%% censored", 100 * tab[[share]]), cex = 0.75,
       col = "grey30")
  legend("topright", c("Known truth", "Naive (capped = exact)",
                      "Declared censored"),
         pch = c(4, 16, 17), col = c("grey30", "#C0392B", "#1A6B54"),
         bty = "n", cex = 0.8)
}
plot_panel(tab_means, "treatment", "naive_mean", "censored_mean", "true_mean",
           "capped_share", "Mean pests per plant",
           "A. Poisson counts capped at 12")
abline(h = cap, lty = 3, col = "grey50")
plot_panel(tab_means_n, "dose", "naive_mean", "censored_mean", "true_mean",
           "below_LOD_share", "Mean concentration (mg/kg)",
           "B. Normal residue, LOD = 0.15")
abline(h = lod, lty = 3, col = "grey50")
dev.off()
cat("\nFigure written to figs/ex13-censoring.png\n")
cat("PASS example 13\n")
```

Naive analysis (limit treated as an exact value) versus declared
censoring (`agri_censored()`), with known simulation truth.

Poisson counts capped at 12 (`upper = 12`; censored 92.5%/35%/0%):

| Treatment | Truth | Naive | Censored |
|---|---:|---:|---:|
| Control | 18 | 11.83 | 17.22 |
| Biocontrol | 11 | 9.88 | 10.56 |
| Chemical | 6 | 5.60 | 5.60 |

Normal concentration with a detection limit of 0.15 (`left =` indicator;
means truth 0.18/0.45/0.85): naive 0.293/0.431/0.828 vs censored
0.250/0.412/0.828.

![Naive versus censored estimates against the simulation truth for capped Poisson counts and left-censored concentrations.](figs/ex13-censoring.png)

**Interpretation.** Ignoring censoring attenuates exactly where
censoring is heaviest — and still reports a narrow interval around the
wrong value. Censoring must be declared; without a declaration the
package refuses to fit. Validity rests on the family and on the
declared mechanism being correct.

### Example 14 — ★ Few independent units: wild cluster bootstrap and robust covariance

```r
# Example 14 -- Few independent units: wild cluster bootstrap, cluster-robust
# covariance and denominator df
# ---------------------------------------------------------------------------
# Question: a treatment is applied to whole benches -- only 6 benches
# (3 per treatment), 10 plants each. The 60 plants are NOT 60 independent
# replicates of the treatment. A model-based GLM interval pretends they are;
# cluster-robust CR1, the wild cluster bootstrap (Webb weights) and a mixed
# model with a random bench intercept all price the bench-level replication
# instead. CR2 needs the optional clubSandwich package: when it is absent
# the request errors explicitly (no silent downgrade) -- captured below as
# NOT RUN. Satterthwaite / Kenward-Roger df are likewise captured where
# they are not viable (Poisson GLMM) and shown where they are (Gaussian
# LMM companion).
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex14.R
library(agriGLMflow)

## ---- Cluster-randomized benches, Poisson counts ---------------------------
set.seed(606)
G <- 6L; plants <- 10L                       # 6 benches, 10 plants each
bench <- factor(rep(seq_len(G), each = plants))
trt <- factor(rep(rep(c("Control", "Treated"), each = G / 2), each = plants),
              levels = c("Control", "Treated"))
bench_effect <- rnorm(G, mean = 0, sd = 0.45)  # bench variation, log scale
true_log_rr <- log(1.6)
dat <- data.frame(
  bench = bench, trt = trt,
  count = rpois(G * plants,
                exp(log(8) + true_log_rr * (trt == "Treated") +
                    rep(bench_effect, each = plants))))
cat("Benches per treatment:\n"); print(table(unique(dat[c("bench", "trt")])$trt))
cat("Bench mean counts:\n")
print(round(tapply(dat$count, dat$bench, mean), 2))

## ---- Same contrast (log rate ratio), four uncertainty statements ---------
# Contrast tables report Control/Treated ratios; convert to log(Treated/
# Control) so every row shares the wild-bootstrap coefficient scale.
log_rr_row <- function(tab) {
  r <- tab[1, ]
  lo <- if ("asymp.LCL" %in% names(r)) r$asymp.LCL else r$lower.CL
  hi <- if ("asymp.UCL" %in% names(r)) r$asymp.UCL else r$upper.CL
  c(estimate = -log(r$ratio), SE = r$SE / r$ratio, df = r$df,
    lower = -log(hi), upper = -log(lo), p = r$p.value)
}

# (a) Model-based stats GLM: ignores bench clustering (the naive interval).
m_glm <- agri_model(dat, formula = count ~ trt,
                    family = "poisson", engine = "stats")
asymp <- log_rr_row(agri_contrasts(m_glm, "trt", adjust = "none")$table)

# (b) Cluster-robust CR1 at the bench (stats GLM only), df = G - 1.
cr1 <- log_rr_row(agri_contrasts(m_glm, "trt", adjust = "none",
                                 cluster = "bench",
                                 cluster_type = "CR1")$table)

# (c) CR2: delegated to optional clubSandwich; absent here -> explicit error.
cr2_msg <- tryCatch({
  agri_contrasts(m_glm, "trt", adjust = "none",
                 cluster = "bench", cluster_type = "CR2")
  "CR2 ran (clubSandwich installed)"
}, error = function(e) paste("NOT RUN --", conditionMessage(e)))
cat("\nCR2:", cr2_msg, "\n")

# (d) Wild cluster bootstrap: stats GLMs only, >= 4 clusters, Webb weights
#     (six-point, preferred with few clusters). R = 1999 so the interval is
#     not flagged preliminary (< 1000 replicates would be).
boot <- agri_bootstrap(m_glm, R = 1999, type = "wild_cluster",
                       unit = "bench", weights = "webb", seed = 606)
wild_tab <- agri_bootstrap_intervals(boot, method = "percentile")
wild <- wild_tab[wild_tab$estimand == "trtTreated", ]
cat(sprintf("Wild cluster: %d/%d replicates ok, %d clusters, status = %s\n",
            boot$successful, boot$R, boot$n_units, boot$interval_status))
inf <- attr(wild_tab, "agri_inference")
cat(sprintf("few_blocks flag = %s (flag threshold: < 5 units; the < 10-cluster\n",
            inf$few_blocks),
    "warning still applies -- report the cluster count with the interval)\n",
    sep = "")

# (e) Mixed model with random bench intercept (lme4, Poisson GLMM).
design <- agri_design(dat, "rcbd", treatment = "trt", block = "bench",
                      block_effect = "random")
m_lme <- agri_model(dat, response = "count", design = design,
                    family = "poisson", engine = "lme4")
lme_asymp <- log_rr_row(agri_contrasts(m_lme, "trt", adjust = "none")$table)
# Satterthwaite / Kenward-Roger are lme4-LMM df methods; on this GLMM the
# approximation returns infinite df and the package blocks it explicitly.
for (dfm in c("satterthwaite", "kenward-roger")) {
  msg <- tryCatch({
    agri_contrasts(m_lme, "trt", adjust = "none", df_method = dfm)
    "ran"
  }, error = function(e) paste("NOT RUN --", conditionMessage(e)))
  cat(sprintf("%s df (Poisson GLMM): %s\n", dfm, msg))
}

tab <- data.frame(
  method = c("GLM model-based (ignores benches)",
             "Cluster-robust CR1 (bench, df = G-1)",
             "Wild cluster bootstrap, Webb (percentile)",
             "lme4 random bench, asymptotic df"),
  estimate = c(asymp["estimate"], cr1["estimate"], wild$estimate,
               lme_asymp["estimate"]),
  SE = c(asymp["SE"], cr1["SE"], wild$SE, lme_asymp["SE"]),
  df = c(asymp["df"], cr1["df"], NA, lme_asymp["df"]),
  lower = c(asymp["lower"], cr1["lower"], wild$lower.CL, lme_asymp["lower"]),
  upper = c(asymp["upper"], cr1["upper"], wild$upper.CL, lme_asymp["upper"]),
  p_value = c(asymp["p"], cr1["p"], NA, lme_asymp["p"]),
  row.names = NULL)
tab$width <- tab$upper - tab$lower
cat("\nTable 1. log rate ratio, Treated vs Control (true log RR =",
    round(true_log_rr, 3), "; 6 benches, 60 plants)\n")
print(transform(tab, estimate = round(estimate, 3), SE = round(SE, 3),
                df = round(df, 1), lower = round(lower, 3),
                upper = round(upper, 3), width = round(width, 3),
                p_value = signif(p_value, 3)), row.names = FALSE)
cat("CR2 row: NOT RUN in this environment (clubSandwich absent; see message\n",
    "above). No interval is faked for it.\n", sep = "")

## ---- Companion: denominator df where they are viable (Gaussian LMM) ------
set.seed(606)
yield_dat <- data.frame(
  bench = bench, trt = trt,
  yield = 20 + 3 * (trt == "Treated") +
          rep(rnorm(G, 0, 2.5), each = plants) + rnorm(G * plants, 0, 2))
m_gauss <- agri_model(yield_dat, response = "yield",
                      design = agri_design(yield_dat, "rcbd",
                                           treatment = "trt", block = "bench",
                                           block_effect = "random"),
                      family = "gaussian", engine = "lme4")
diff_row <- function(tab) {
  r <- tab[1, ]; s <- if (grepl("^Control", r$contrast)) -1 else 1
  c(estimate = s * r$estimate, SE = r$SE, df = r$df,
    lower = if (s < 0) -r$upper.CL else r$lower.CL,
    upper = if (s < 0) -r$lower.CL else r$upper.CL, p = r$p.value)
}
df_tab <- do.call(rbind, lapply(
  c("asymptotic", "satterthwaite", "kenward-roger"),
  function(dfm) data.frame(
    df_method = dfm,
    t(diff_row(agri_contrasts(m_gauss, "trt", adjust = "none",
                              df_method = dfm)$table)),
    row.names = NULL)))
cat("\nTable 2. Gaussian LMM companion, Treated - Control yield (true +3):\n")
cat("Note: emmeans applies Kenward-Roger df by default for lme4 LMMs, so the\n",
    "\"asymptotic\" row already carries df = 4 here, not z; all three agree\n",
    "in this balanced design.\n", sep = "")
print(transform(df_tab, estimate = round(estimate, 2), SE = round(SE, 2),
                df = round(df, 1), lower = round(lower, 2),
                upper = round(upper, 2), p = signif(p, 3)),
      row.names = FALSE)

## ---- Figure --------------------------------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex14-few-units-wild-cluster.png", width = 1800, height = 900, res = 200)
par(mar = c(4.2, 16, 3, 1))
y <- rev(seq_len(nrow(tab)))
plot(tab$estimate, y, xlim = range(c(tab$lower, tab$upper, 0, true_log_rr)),
     yaxt = "n", ylab = "",
     xlab = "log rate ratio, Treated vs Control (95% interval)",
     main = "Few benches: the interval must price 6 units, not 60 plants",
     pch = 16, cex = 1.1)
axis(2, at = y, labels = tab$method, las = 1, cex.axis = 0.8)
segments(tab$lower, y, tab$upper, y, lwd = 2,
         col = ifelse(grepl("model-based", tab$method), "#C0392B", "#1A6B54"))
points(tab$estimate, y, pch = 16, cex = 1.1)
abline(v = 0, lty = 3, col = "grey50")
abline(v = true_log_rr, lty = 2, col = "grey30")
legend("topright", c("No effect", "Known true log RR = log(1.6)"),
       lty = c(3, 2), col = c("grey50", "grey30"), bty = "n", cex = 0.8)
dev.off()
cat("\nFigure written to figs/ex14-few-units-wild-cluster.png\n")
cat("PASS example 14\n")
```

Treatment applied to whole benches: 6 benches × 10 plants, Poisson
counts, true log rate ratio log(1.6) = 0.470.

| Method | Estimate | SE | df | 95% CI | P |
|---|---:|---:|---:|---|---:|
| GLM, model-based (ignores benches) | 0.539 | 0.092 | Inf | 0.359–0.720 | 5.0×10⁻⁹ |
| Cluster-robust CR1 (bench, df = G−1) | 0.539 | 0.173 | 5 | 0.094–0.985 | 0.026 |
| Wild cluster bootstrap, Webb (R = 1999) | 0.539 | 0.159 | — | 0.236–0.840 | — |
| lme4 random bench, asymptotic | 0.545 | 0.149 | Inf | 0.253–0.837 | 2.6×10⁻⁴ |

CR2 is declared NOT RUN here (`clubSandwich` absent; explicit error, no
silent downgrade), as are Satterthwaite/Kenward–Roger df for the Poisson
GLMM; both are exercised on a Gaussian companion LMM in the script.

![Forest plot of the treatment log rate ratio under model-based, cluster-robust, wild-bootstrap and random-effects inference.](figs/ex14-few-units-wild-cluster.png)

**Interpretation.** The estimate does not move; the price of real
replication does (interval width 0.36 naive vs 0.89 CR1). Plants are
not independent replicates — the experimental unit governs the
uncertainty. With six clusters every robust/wild interval remains
approximate, and the package says so.

### Example 15 — ★ Predictive validation with CRPS: which family predicts new blocks?

```r
# Example 15 -- Predictive validation with CRPS: grouped (block) cross-validation
# ---------------------------------------------------------------------------
# Question: which count distribution predicts counts in NEW blocks best --
# Poisson, negative binomial (NB2) or zero-inflated Poisson (ZIP)? In-sample
# criteria reward fit to the observed blocks; the experimental unit here is
# the block, so agri_cv(unit = "block") holds out whole blocks (never single
# plots from a block that also appears in training, which would leak the
# block effect). RMSE/MAE score only the predicted mean; CRPS scores the
# whole plug-in predictive distribution (lower is better for all three), so
# it penalises a Poisson predictive that is far too narrow for overdispersed,
# zero-heavy counts even when its mean prediction is competitive.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex15.R
library(agriGLMflow)

## ---- Simulated RCBD: 30 blocks x 4 treatments, zero-inflated NB truth ----
set.seed(20270101)
n_block <- 30L
trt_levels <- c("Control", "BioA", "BioB", "Standard")
dat <- expand.grid(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor(seq_len(n_block)))
dat <- dat[order(dat$block, dat$treatment), ]
block_sd <- 0.45
block_eff <- rnorm(n_block, mean = 0, sd = block_sd)
true_log_eff <- c(Control = 0, BioA = -0.55, BioB = -0.95, Standard = -0.35)
mu <- exp(1.9 + true_log_eff[dat$treatment] + block_eff[dat$block])
structural_zero <- rbinom(nrow(dat), size = 1, prob = 0.22)
dat$insects <- ifelse(structural_zero == 1L, 0L,
                      rnbinom(nrow(dat), size = 2.2, mu = mu))
cat(sprintf("n = %d plots in %d blocks; mean = %.2f, variance = %.2f, zeros = %.1f%%\n",
            nrow(dat), n_block, mean(dat$insects), var(dat$insects),
            100 * mean(dat$insects == 0)))
cat("Generating truth: 22% structural zeros + NB2(size = 2.2) counts,\n",
    "block SD = 0.45 on the log scale -- overdispersed and zero-heavy,\n",
    "so a Poisson predictive distribution should be too narrow.\n", sep = "")

design <- agri_design(dat, design = "rcbd",
                      treatment = "treatment", block = "block")

## ---- Same formula, three families, grouped 5-fold CV by block ------------
# The same seed for every model gives identical fold assignments (paired
# folds: 6 whole blocks, 24 plots, held out per fold), so differences are
# attributable to the family, not to different splits. Fold predictions are
# typical-unit predictions (random effect = 0): the held-out blocks are new.
families <- c(poisson = "Poisson", nbinom2 = "NB2", zip = "ZIP")
cv_list <- list()
for (fam in names(families)) {
  fit <- agri_model(data = dat, design = design,
                    formula = insects ~ treatment + (1 | block),
                    family = fam, engine = "glmmTMB")
  cv_list[[fam]] <- agri_cv(fit, v = 5L, unit = "block", seed = 42L)
}
stopifnot(all(vapply(cv_list, function(x) all(x$table$success), logical(1))))

fold_tab <- do.call(rbind, lapply(names(cv_list), function(fam) {
  t <- cv_list[[fam]]$table
  data.frame(model = families[[fam]], fold = t$fold, n_test = t$n_test,
             RMSE = t$RMSE, MAE = t$MAE, CRPS = t$CRPS,
             crps_note = t$crps_note, row.names = NULL)
}))
cat("\nTable 1. Per-fold predictive scores (whole blocks held out; lower = better)\n")
print(transform(fold_tab[, c("model", "fold", "n_test", "RMSE", "MAE", "CRPS")],
                RMSE = round(RMSE, 3), MAE = round(MAE, 3),
                CRPS = round(CRPS, 3)), row.names = FALSE)
cat("CRPS notes declared by agri_cv(), one per model:\n")
for (fam in names(families))
  cat(sprintf("  %-8s %s\n", families[[fam]],
              unique(cv_list[[fam]]$table$crps_note)))

summ_tab <- do.call(rbind, lapply(names(cv_list), function(fam) {
  t <- cv_list[[fam]]$table
  data.frame(model = families[[fam]],
             RMSE_mean = mean(t$RMSE), RMSE_sd = sd(t$RMSE),
             MAE_mean = mean(t$MAE), MAE_sd = sd(t$MAE),
             CRPS_mean = if (all(is.na(t$CRPS))) NA_real_ else mean(t$CRPS, na.rm = TRUE),
             CRPS_sd = if (all(is.na(t$CRPS))) NA_real_ else sd(t$CRPS, na.rm = TRUE),
             row.names = NULL)
}))
cat("\nTable 2. Mean (SD across the 5 folds) predictive scores\n")
print(transform(summ_tab, RMSE_mean = round(RMSE_mean, 3),
                RMSE_sd = round(RMSE_sd, 3), MAE_mean = round(MAE_mean, 3),
                MAE_sd = round(MAE_sd, 3), CRPS_mean = round(CRPS_mean, 3),
                CRPS_sd = round(CRPS_sd, 3)), row.names = FALSE)
cat("Plug-in predictive CRPS, declared: Poisson = exact Poisson plug-in at\n",
    "the fold predicted mean; NB2 = ensemble CRPS from 200 NB2 draws at the\n",
    "fold mean and fold dispersion (seed 123 inside agri_cv()). For ZIP no\n",
    "plug-in predictive distribution is declared in this version, so CRPS\n",
    "is NA with the reason recorded per fold -- it is not approximated by a\n",
    "Poisson or NB substitute, and ZIP is compared on RMSE/MAE only.\n",
    sep = "")

## ---- Interpretation (computed from the tables above) ----------------------
best <- function(col) summ_tab$model[which.min(summ_tab[[col]])]
crps_gain <- 100 * (summ_tab$CRPS_mean[summ_tab$model == "Poisson"] -
                    summ_tab$CRPS_mean[summ_tab$model == "NB2"]) /
             summ_tab$CRPS_mean[summ_tab$model == "Poisson"]
cat(sprintf(paste0("\nInterpretation: fold-to-fold variation (SD ~ %.2f RMSE units) ",
                   "dwarfs the between-model RMSE/MAE gaps, and the point-score ",
                   "winners (RMSE: %s; MAE: %s) are effectively tied. CRPS ",
                   "separates the predictive distributions clearly: NB2 scores ",
                   "%.1f%% lower than Poisson, because the Poisson plug-in ",
                   "predictive is too narrow for these overdispersed, ",
                   "zero-heavy counts. ZIP cannot be ranked on CRPS here ",
                   "(NA, declared above) -- a limitation of the current ",
                   "plug-in registry, not evidence about ZIP itself.\n"),
            mean(summ_tab$RMSE_sd), best("RMSE_mean"), best("MAE_mean"),
            crps_gain))
cat("Limits: one 5-fold split of 30 blocks (repeat with other seeds before\n",
    "deciding); plug-in CRPS uses fold point estimates, ignoring parameter\n",
    "uncertainty; typical-unit predictions target new blocks, not the\n",
    "observed ones. Predictive scores complement, and do not replace,\n",
    "diagnostics and the design-based estimand.\n", sep = "")

## ---- Figure: per-fold scores by metric ------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex15-crps-cv.png", width = 2100, height = 800, res = 200)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 3, 1))
cols <- c(Poisson = "#C0392B", NB2 = "#1A6B54", ZIP = "#2E5A88")
pchs <- c(Poisson = 16, NB2 = 17, ZIP = 15)
for (metric in c("RMSE", "MAE", "CRPS")) {
  sub <- fold_tab[is.finite(fold_tab[[metric]]), ]
  plot(NA, xlim = c(0.8, 5.2), ylim = range(sub[[metric]]) * c(0.94, 1.06),
       xaxt = "n", xlab = "Held-out fold (6 whole blocks)",
       ylab = paste(metric, "(lower = better)"),
       main = paste0(metric, " by fold"))
  axis(1, at = 1:5)
  for (m in unique(sub$model)) {
    s <- sub[sub$model == m, ]
    lines(s$fold, s[[metric]], col = cols[[m]], lwd = 1.6)
    points(s$fold, s[[metric]], col = cols[[m]], pch = pchs[[m]], cex = 1.1)
  }
  if (metric == "CRPS")
    text(3, par("usr")[3] + 0.06 * diff(par("usr")[3:4]),
         "ZIP: CRPS = NA (declared,\nno plug-in predictive)", cex = 0.8,
         col = cols[["ZIP"]])
  legend("topright", names(cols), col = cols, pch = pchs, lty = 1,
         bty = "n", cex = 0.85)
}
dev.off()
cat("\nFigure written to figs/ex15-crps-cv.png\n")
cat("PASS example 15\n")
```

Grouped 5-fold cross-validation leaving whole blocks out
(`agri_cv(unit = "block")`, paired folds), Poisson vs NB2 vs ZIP,
typical-unit prediction for new blocks. Means (SD across folds):

| Family | RMSE | MAE | CRPS |
|---|---:|---:|---:|
| Poisson | 4.751 (1.313) | 3.153 (0.419) | 2.451 (0.407) |
| NB2 | 4.700 (1.281) | 3.215 (0.434) | 2.209 (0.364) |
| ZIP | 4.730 (1.305) | 3.142 (0.351) | NA, declared |

![RMSE, MAE and CRPS by fold for Poisson, NB2 and ZIP; ZIP CRPS is annotated as not declared.](figs/ex15-crps-cv.png)

**Interpretation.** Fold-to-fold variation dwarfs RMSE/MAE differences
(a practical tie), but CRPS separates the predictive distributions:
NB2 is 9.9% below Poisson, whose predictive distribution is too narrow.
ZIP CRPS is NA by declaration — no plug-in predictive distribution is
registered for that family, and none is approximated silently. CRPS
here is plug-in (parameter uncertainty ignored) from a single split.

### Example 16 — ★ Advanced: opt-in Bayesian fit with `brms` and prior governance

```r
# Example 16 -- Bayesian NB2 GLMM through the opt-in brms engine
# ---------------------------------------------------------------------------
# Question: what does the Bayesian route add for an overdispersed count RCBD,
# and what does it cost? brms is never auto-routed: it runs only when
# engine = "brms" is requested explicitly, with priors supplied by the user
# (or the package's declared weakly-informative defaults) and recorded in
# object$prior_governance. Summaries are posterior estimates with credible
# intervals, Rhat/ESS/divergence diagnostics and PSIS-LOO -- there are no
# P values and no compact letters for a Bayesian fit, and frequentist
# operations (agri_means(), agri_cld(), ...) refuse brms fits rather than
# relabelling posterior summaries.
# Dependencies/time: brms (+ rstan, loo) are Suggests, not Imports; install
# them explicitly. The first fit also compiles the Stan model, so expect
# minutes, not seconds (elapsed time is printed below); later fits with the
# same model structure reuse the compiled model within the session.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex16.R
library(agriGLMflow)
if (!requireNamespace("brms", quietly = TRUE) ||
    !requireNamespace("loo", quietly = TRUE))
  stop("Example 16 needs the optional brms and loo packages (Suggests).")
cat(sprintf("agriGLMflow %s | brms %s | loo %s\n",
            as.character(packageVersion("agriGLMflow")),
            as.character(packageVersion("brms")),
            as.character(packageVersion("loo"))))

## ---- Simulated RCBD: 24 blocks x 4 treatments, NB2 truth -----------------
set.seed(20270108)
n_block <- 24L
trt_levels <- c("Control", "BioA", "BioB", "Standard")
dat <- expand.grid(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor(seq_len(n_block)))
dat <- dat[order(dat$block, dat$treatment), ]
block_sd <- 0.40
block_eff <- rnorm(n_block, mean = 0, sd = block_sd)
true_log_eff <- c(Control = 0, BioA = -0.55, BioB = -0.95, Standard = -0.35)
mu <- exp(1.9 + true_log_eff[dat$treatment] + block_eff[dat$block])
dat$insects <- rnbinom(nrow(dat), size = 3, mu = mu)
cat(sprintf("n = %d plots in %d blocks; mean = %.2f, variance = %.2f, zeros = %.1f%%\n",
            nrow(dat), n_block, mean(dat$insects), var(dat$insects),
            100 * mean(dat$insects == 0)))
cat("Generating truth: NB2(size = 3), block SD = 0.40 (log scale),\n",
    "log rate ratios vs Control: BioA -0.55, BioB -0.95, Standard -0.35.\n",
    sep = "")

design <- agri_design(dat, design = "rcbd",
                      treatment = "treatment", block = "block")

## ---- User priors, declared and governed -----------------------------------
# Weakly informative on the log scale: normal(0, 2) on treatment contrasts
# allows rate ratios roughly between exp(-4) and exp(4) while regularising
# separation; exponential(1) on the block SD favours small-to-moderate
# block variation; gamma(2, 1) on the NB2 shape (mean 2) keeps the
# dispersion away from both the Poisson limit and extreme overdispersion.
# User priors replace the declared defaults wholesale and are recorded
# verbatim; prior sensitivity remains the analyst's responsibility.
user_prior <- c(
  brms::set_prior("normal(0, 2)", class = "b"),
  brms::set_prior("normal(0, 5)", class = "Intercept"),
  brms::set_prior("exponential(1)", class = "sd"),
  brms::set_prior("gamma(2, 1)", class = "shape"))

t0 <- proc.time()[["elapsed"]]
fit <- agri_model(data = dat, design = design,
                  formula = insects ~ treatment + (1 | block),
                  family = "nbinom2", engine = "brms",
                  engine_args = list(prior = user_prior, chains = 2L,
                                     iter = 2000L, warmup = 1000L,
                                     cores = 2L, seed = 808L))
elapsed <- proc.time()[["elapsed"]] - t0
cat(sprintf("\nFit elapsed: %.1f s (2 chains x 2000 iter, 1000 warmup; includes Stan compilation on first use)\n",
            elapsed))

gov <- fit$prior_governance
cat(sprintf("Prior governance: source = %s, family = %s\n", gov$source, gov$family))
priors_df <- as.data.frame(gov$priors)
print(priors_df[, intersect(c("prior", "class", "coef"), names(priors_df))],
      row.names = FALSE)
cat(gov$note, "\n")

## ---- Posterior summaries and MCMC diagnostics (from engine_fit) -----------
sm <- summary(fit$engine_fit)
mk_row <- function(parameter, x)
  data.frame(parameter = parameter, as.data.frame(x),
             row.names = NULL, check.names = FALSE)
post_tab <- rbind(
  mk_row(rownames(sm$fixed), sm$fixed),
  mk_row("sd(block Intercept)", sm$random$block["sd(Intercept)", ]),
  mk_row("shape (NB2 size)", sm$spec_pars["shape", ]))
keep <- c("parameter", "Estimate", "Est.Error", "l-95% CI", "u-95% CI",
          "Rhat", "Bulk_ESS", "Tail_ESS")
post_print <- post_tab[, keep]
for (cl in setdiff(keep, "parameter"))
  post_print[[cl]] <- round(post_print[[cl]],
                             if (grepl("ESS", cl)) 0 else 3)
cat("\nTable 1. Posterior summaries (log scale) and MCMC diagnostics\n")
print(post_print, row.names = FALSE)
np <- brms::nuts_params(fit$engine_fit)
divergences <- sum(np$Value[np$Parameter == "divergent__"] > 0)
cat(sprintf("Max Rhat = %.3f | min Bulk_ESS = %.0f | divergences = %d | convergence screen: %s\n",
            max(post_tab$Rhat), min(post_tab$Bulk_ESS), divergences,
            if (isTRUE(fit$convergence$admissible)) "passed (Rhat <= 1.01, Bulk_ESS >= 400, no divergences)"
            else paste("NOT passed:", paste(fit$convergence$messages, collapse = " "))))

# Rate ratios vs Control from the posterior draws (no P value, no letters).
draws <- brms::as_draws_matrix(fit$engine_fit)
ratio_tab <- do.call(rbind, lapply(trt_levels[-1], function(tr) {
  r <- exp(draws[, paste0("b_treatment", tr)])
  data.frame(treatment = tr, true_ratio = exp(true_log_eff[[tr]]),
             posterior_median = median(r),
             l95 = unname(quantile(r, 0.025)), u95 = unname(quantile(r, 0.975)),
             row.names = NULL)
}))
cat("\nTable 2. Posterior rate ratios vs Control (typical block)\n")
print(transform(ratio_tab, true_ratio = round(true_ratio, 3),
                posterior_median = round(posterior_median, 3),
                l95 = round(l95, 3), u95 = round(u95, 3)), row.names = FALSE)

## ---- Typical vs population-marginal predictions ---------------------------
# typical: random effect = 0 (a typical block). population_marginal: block
# effects drawn from their fitted population distribution (new block),
# averaged over posterior draws -- on the log link this exceeds the typical
# mean by about exp(sd_block^2 / 2). The two estimands are not
# interchangeable; declare which one a reported mean refers to.
grid <- data.frame(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor("new_block",
                                  levels = c(levels(dat$block), "new_block")))
typical <- agri_predict(fit, newdata = grid, type = "typical")
set.seed(808L)  # population-marginal prediction samples new block effects
population <- agri_predict(fit, newdata = grid, type = "population_marginal")
epred_typ <- brms::posterior_epred(fit$engine_fit, newdata = grid,
                                   re_formula = NA)
pred_tab <- data.frame(
  treatment = trt_levels,
  true_typical = exp(1.9 + true_log_eff),
  typical = as.numeric(typical),
  typical_l95 = apply(epred_typ, 2, quantile, probs = 0.025),
  typical_u95 = apply(epred_typ, 2, quantile, probs = 0.975),
  population_marginal = as.numeric(population),
  ratio_pop_typ = as.numeric(population) / as.numeric(typical),
  row.names = NULL)
cat("\nTable 3. Expected insects per plot: typical block vs population-marginal (new block)\n")
print(transform(pred_tab, true_typical = round(true_typical, 2),
                typical = round(typical, 2),
                typical_l95 = round(typical_l95, 2),
                typical_u95 = round(typical_u95, 2),
                population_marginal = round(population_marginal, 2),
                ratio_pop_typ = round(ratio_pop_typ, 3)), row.names = FALSE)
cat("Intervals are 95% credible intervals for the typical-block expected\n",
    "value (posterior_epred on engine_fit); agri_predict() itself returns\n",
    "posterior means. Population-marginal values additionally average over\n",
    "new-block variation, so they are not directly comparable as treatment\n",
    "means for the observed blocks.\n", sep = "")

## ---- PSIS-LOO (never mixed with AIC/BIC) ----------------------------------
loo_fit <- loo::loo(fit$engine_fit)
k <- loo_fit$diagnostics$pareto_k
cat(sprintf(paste0("\nPSIS-LOO: elpd_loo = %.2f (SE %.2f), p_loo = %.2f, ",
                   "looic = %.2f; Pareto k: max = %.3f, %d of %d observations ",
                   "with k > 0.7.\n"),
            loo_fit$estimates["elpd_loo", "Estimate"],
            loo_fit$estimates["elpd_loo", "SE"],
            loo_fit$estimates["p_loo", "Estimate"],
            loo_fit$estimates["looic", "Estimate"],
            max(k), sum(k > 0.7), length(k)))
cat(sprintf("Recorded at fit time in model_metrics: elpd_loo = %.2f (SE %.2f); AIC/BIC = NA by design.\n",
            fit$model_metrics$loo$elpd_loo, fit$model_metrics$loo$se))
cat(fit$model_metrics$note, "\n")
if (any(k > 0.7))
  cat("Caution: Pareto k > 0.7 for the observation(s) above means the\n",
      "PSIS approximation is unreliable there; loo suggests moment\n",
      "matching (moment_match = TRUE) or exact refits before comparing.\n",
      sep = "")
cat("Use elpd_loo (with its SE, and Pareto-k diagnostics) to compare\n",
    "Bayesian candidates fitted to the same data; do not rank a brms fit\n",
    "against frequentist fits by mixing LOO with AIC/BIC.\n", sep = "")

## ---- Interpretation and limits ---------------------------------------------
cat(sprintf(paste0("\nInterpretation: posterior rate ratios recover the generating ",
                   "effects (Table 2) with credible intervals that need no ",
                   "P-value or letter translation; population-marginal means ",
                   "sit about %.0f%% above typical-block means, the price of ",
                   "averaging over block heterogeneity on the log link. ",
                   "Diagnostics above, not the point estimates, decide ",
                   "whether these numbers may be reported.\n"),
            100 * (mean(pred_tab$ratio_pop_typ) - 1)))
cat("Limits: 2 chains x 1000 post-warmup draws is a moderate, example-grade\n",
    "run -- use more chains/iterations and a prior-sensitivity check for\n",
    "publication; results are conditional on the declared priors; brms,\n",
    "rstan and loo are optional dependencies and compilation time is real.\n",
    sep = "")

## ---- Figure: typical (with CrI) vs population-marginal means --------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex16-brms-prior-governance.png", width = 1600, height = 950, res = 200)
par(mar = c(4.2, 4.2, 3, 1))
x <- seq_len(nrow(pred_tab)); w <- 0.18
plot(x, pred_tab$true_typical, xlim = c(0.6, nrow(pred_tab) + 0.4),
     ylim = range(c(pred_tab$typical_l95, pred_tab$typical_u95,
                    pred_tab$population_marginal, pred_tab$true_typical)) *
            c(0.9, 1.08),
     xaxt = "n", xlab = "", ylab = "Expected insects per plot",
     main = "Bayesian NB2 GLMM: typical vs population-marginal means",
     pch = 4, cex = 1.4, lwd = 2, col = "grey30")
axis(1, at = x, labels = pred_tab$treatment)
segments(x - w, pred_tab$typical_l95, x - w, pred_tab$typical_u95,
         col = "#1A6B54", lwd = 2)
points(x - w, pred_tab$typical, pch = 16, col = "#1A6B54", cex = 1.2)
points(x + w, pred_tab$population_marginal, pch = 17, col = "#2E5A88",
       cex = 1.2)
legend("topright",
       c("Known truth (typical block)",
         "Typical block, posterior mean + 95% CrI",
         "Population-marginal (new block)"),
       pch = c(4, 16, 17), col = c("grey30", "#1A6B54", "#2E5A88"),
       bty = "n", cex = 0.85)
dev.off()
cat("\nFigure written to figs/ex16-brms-prior-governance.png\n")
cat("PASS example 16\n")
```

NB2 counts in an RCBD (24 blocks × 4 treatments), `engine = "brms"`
(explicit opt-in, never auto-routed), user priors declared and recorded
verbatim (`prior_governance$source = "user_supplied"`). MCMC gates:
max Rhat 1.005, min bulk ESS 489, zero divergences. Median rate ratios
vs Control: BioA 0.672 [0.420; 1.056], BioB 0.355 [0.223; 0.573],
Standard 0.659 [0.417; 1.018]. Typical vs population-marginal expected
counts: Control 6.40 → 7.03, BioA 4.33 → 4.74, BioB 2.30 → 2.53,
Standard 4.22 → 4.62 (about +10%).

| Treatment | Median rate ratio vs Control [95% CrI] | Typical expected count | Population-marginal expected count |
|---|---|---:|---:|
| Control | 1 (reference) | 6.40 | 7.03 |
| BioA | 0.672 [0.420; 1.056] | 4.33 | 4.74 |
| BioB | 0.355 [0.223; 0.573] | 2.30 | 2.53 |
| Standard | 0.659 [0.417; 1.018] | 4.22 | 4.62 |

PSIS-LOO elpd = −241.01 (SE 8.42);
AIC/BIC are NA by design and never mixed with LOO. One Pareto k = 0.702
is declared: moment matching or exact refits before comparing models.

![Posterior typical-block expected counts with 95% credible intervals, population-marginal means and simulation truth by treatment.](figs/ex16-brms-prior-governance.png)

**Interpretation.** Bayes enters by explicit choice, with an auditable
prior and its own comparison criterion; the posterior is never turned
into a p-value or frequentist letters (the package refuses). Results
are conditional on the declared priors, and two chains are an example
grade — more chains and prior-sensitivity checks for publication.
Runtime is about two minutes in a clean session, including Stan
compilation; `brms`/`rstan`/`loo` are optional Suggests.

## Cheatsheets and tutorials

Current candidate guides are available with `vignette("pt-05-guia-integrado", package = "agriGLMflow")` and `vignette("v20-integrated-guide", package = "agriGLMflow")`. The tutorial sources `inst/cheatsheet/agriGLMflow-tutorial-PT.qmd` and `inst/cheatsheet/agriGLMflow-tutorial-EN.qmd`, plus `inst/cheatsheet/quick-reference-PT.md` and `inst/cheatsheet/quick-reference-EN.md`, are available without running R. The guides display example code rather than computed results.

A PDF cheatsheet with the verbatim signatures of all 97 exported functions is shipped at `inst/cheatsheet/agriGLMflow-cheatsheet-EN.pdf`. `documentation/API_INDEX.md` and `VALIDACAO_WINDOWS_11.md` exist only in the source repository and are excluded from the built tarball.

## Statistical engines

The package routes compatible models to `stats`, `glmmTMB`, `lme4`, `GLMMadaptive`, `gamlss`, experimental fixed-effect `gamlss2`, `VGAM`, `ordinal`, `betareg`, and `brglm2`; `agri_regression()` also uses `mgcv` and `minpack.lm`. In `agri_predict()`, the legacy `type = "marginal"` value is kept for API compatibility: for `glmmTMB`/`lme4` fits it sets random effects to zero (typical block / typical experimental unit, `re.form = NA`) and is not a population-marginal prediction; for `GLMMadaptive` it is the backend population-marginal prediction. `glmmTMB` is preferred for advanced mixed models. `VGAM` is restricted to fixed-effects workflows. `GLMMadaptive` is restricted to a single grouping factor. Engine changes never silently remove random experimental-unit terms or substitute a different probability family.

## Capability registry

The current source snapshot contains 81 registered family-capability entries across
base GLMs, `glmmTMB`, GAMLSS, `betareg`, `ordinal`, and VGAM. Registration does not
mean that every family participates in automatic selection. Tier 1 contains the
main workflow targets (runtime validation pending); Tier 2 exposes advanced candidates that require
explicit opt-in; Tier 3 is an expert escape hatch through `agri_family_spec()`.

```r
agri_families()
agri_family_candidates(resp, design = des, tier = 1)
agri_family_candidates(resp, design = des, tier = 2)
```

VGAM contributes fixed-effects multinomial, ordinal, compositional, vector and
specialized distributional models. Because the current VGAM implementation is
fixed-effects only, the engine router rejects VGAM whenever the declared
experimental design requires random experimental-unit effects.

## Validation status

This repository includes unit tests, golden-test scaffolding, frozen simulation
scenarios A-L, and a static integrity checker. `VALIDATION.md` exists only in
the source repository (excluded from the built tarball); consult it there before
treating the source snapshot as a release candidate. Verify the current maintainer metadata before any submission. The repository CI badge, if shown, refers to GitHub, not this archive.
