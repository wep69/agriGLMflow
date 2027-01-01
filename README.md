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

The eight examples below go from a first count model to multiresponse
inference. Each one is self-contained: it runs alone in a clean R session
(`library(agriGLMflow)`, its own seed, and either a package dataset or a
declared simulation), prints the tables reproduced here, and saves its
figure under `figs/`. Run them from the directory that contains this
README so the figure paths resolve. All datasets used here are simulated
for documentation; no empirical result is claimed. Optional engines are
loaded only when an example needs them (`glmmTMB`, `gamlss`, `VGAM`,
`emmeans`, `ggplot2`); a missing engine produces an error naming the
package to install, never a silent substitution.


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
