\name{agri_means}
\alias{agri_anova}
\alias{agri_means}
\alias{agri_contrasts}
\alias{agri_trends}
\alias{agri_simple_effects}
\alias{agri_interaction_contrast}
\alias{agri_effects}
\alias{agri_predict}
\alias{agri_cld}
\title{Post-model inference, contrasts, trends and predictions}
\usage{
agri_anova(object, ..., type = NULL, test = NULL,
  component = NULL, language = "en")
agri_means(object, specs, scale = c("response", "link"),
  adjust = "tukey", at = list(), level = 0.95,
  bootstrap = 0L, ..., bootstrap_seed = 123L, bootstrap_workers = 1L,
  df_method = c("asymptotic", "satterthwaite", "kenward-roger"),
  cluster = NULL, cluster_type = c("CR2", "CR1", "CR0"))
agri_contrasts(object, specs = NULL, method = "pairwise",
  adjust = "tukey", scale = c("response", "link"),
  weights = NULL, control = NULL, bootstrap = 0L, ...,
  bootstrap_seed = 123L, bootstrap_workers = 1L,
  equivalence_margin = NULL, equivalence_bounds = NULL,
  equivalence_alpha = 0.05,
  df_method = c("asymptotic", "satterthwaite", "kenward-roger"),
  cluster = NULL, cluster_type = c("CR2", "CR1", "CR0"))
agri_trends(object, variable, by = NULL, delta = NULL, ...)
agri_simple_effects(object, focal, by, adjust = "tukey",
  scale = c("response", "link"), bootstrap = 0L, ...)
agri_interaction_contrast(object, factors,
  interaction = "pairwise", adjust = "holm",
  scale = c("response", "link"), ...)
agri_effects(object, variables = NULL,
  type = c("difference", "ratio"),
  target = c("typical", "population"), level = 0.95, ...)
agri_predict(object, newdata = NULL,
  type = c("response", "link", "conditional", "marginal",
           "typical", "population_marginal", "parameter"), ...)
agri_cld(object, specs, adjust = "tukey", ...,
  alpha = 0.05, scale = c("response", "link"), level = 0.95,
  language = c("en", "pt"))
}
\description{Provides adjusted means, planned contrasts, trends, marginal effects and predictions while recording the interpretation scale.}
\details{For model classes natively supported by emmeans,
agriGLMflow delegates reference-grid inference to that package.
Public inference is blocked for numerically inadmissible fits; predictions
and diagnostics remain available for investigation. A complete uniquely
labelled family of finite pairwise tests is required for compact letters.
For VGAM multi-outcome models, the package computes standardized
response or category probabilities. GLMMadaptive objects use
explicit standardized predictions rather than assuming native
emmeans support. For zero-inflated or hurdle GLMMadaptive fits,
mean-subject response predictions are labelled as such because
population-marginal prediction of the extra-zero process is not
silently approximated. Optional bootstrap intervals and bootstrap
multiplicity adjustments are available for supported individual categorical VGAM models. Selected scalar VGAM and GLMMadaptive models now offer experimental fixed-reference percentile intervals via the extended parametric adapter. No adjusted tests are returned.
Dunnett treatment-versus-control contrasts are requested with
\code{method = "dunnett"} and an optional \code{control} level;
emmeans-supported engines use the \code{trt.vs.ctrl} contrast
family and supported categorical VGAM summaries use a
bootstrap simultaneous max-|t| procedure when bootstrap draws
are requested. Compact-letter displays are intentionally not
used for VGAM or GLMMadaptive standardized predictions. Ordinal
predictions are returned as category probabilities on the
response scale. With \code{type = NULL}, \code{agri_anova()} retains the native backend behaviour and may fail when no method exists. With an explicit type I, II or III, the standardized Anodev interface uses the original model matrix, response, weights and offsets for ordinary full-rank stats GLMs. Declared fixed blocks are retained in each hypothesis and are not tested. Type II omits higher-order relatives; type III requires supported centered factor contrasts for interactions and does not yet support quantitative interactions. LR uses known unit dispersion (Poisson or binomial); F uses full-model estimated Pearson dispersion, including quasi families; Wald is initially type III with known dispersion only. For glmmTMB, lme4 and GLMMadaptive, conditional types I and II use nested ML likelihood-ratio tests with the same integration settings and retained random structure; type III uses asymptotic Wald tests of the coefficient block. glmmTMB also supports type-III Wald for zero and dispersion components. REML fixed-effect LR, mixed F tests, and LR for nonconditional components are blocked. No mixed deviance percentages are reported. For ordinary fixed GAMLSS and gamlss2 models with NO, GA, LOGNO, NBI, NBII or BE families, the explicit interface tests an active distributional predictor, retaining the other parameter formulas. For VGAM individual ordinal or multinomial outcomes with supported constraints it tests the joint vector predictor, not category probabilities separately. Ordinary ordinal CLM and ML beta regression with constant precision are also supported. Types I and II use nested likelihood-ratio tests with integer parameter counts; type III uses Wald tests only after the joint covariance and restriction mapping pass. No deviance percentages are given for these adapters. Mixed ordinal, extended-support beta, grouped or compositional VGAM, BEINF, BCPE, smooths and unsupported options return blocked or failed rows without P values. Other engines return rows with explicit unavailable or blocked status and missing P values. No random variance component is tested by ordinary chi-square. See \code{agri_variance_test()} for the separate restricted boundary test. Percentages are sequential reductions relative to the fixed-block baseline deviance, not R-squared. Explicit tables retain the common columns and record schema version, row status counts and method-specific notes. Invalid or unavailable rows have missing P; mean deviance is omitted for non-stats adapters. No automatic model selection or simple effects are performed. The explicit interface is a development candidate pending local numerical validation. A Dunnett \code{control} that is omitted warns that the first
level was adopted; a \code{control} that is not found raises an error
that lists the available levels. \code{weights} is a weighting
specification passed to \code{emmeans::contrast()} alongside
\code{method}, not a contrast family. \code{delta} is forwarded to
\code{emmeans::emtrends()} as \code{delta.var}. For supported stats, lme4 and glmmTMB models, a positive bootstrap request for one declared factor repeats the same emmeans estimand with parametric refits on fixed rows. It returns pointwise percentile intervals, no bootstrap P values, and requires explicit adjust = "none" for contrasts. Extra grid options are blocked. For eligible scalar VGAM and GLMMadaptive models, pointwise intervals are available with explicit no-adjustment requests for contrasts. Unsupported emmeans adapters retain analytic inference with a warning.
Post-hoc results include an \code{inference} contract and audit trail, also attached to the table as \code{agri_inference}. The contract records requested scales, backend annotations, comparison groups and adjustment information when reported. Back-transformed contrasts can be ratios or odds ratios, and do not automatically become response differences. For glmmTMB and lme4, the legacy marginal prediction type sets random effects to zero (typical block / typical experimental unit); it does not integrate over their distribution and is not a population-marginal prediction. Use type = \"typical\" for that estimand by name and type = \"population_marginal\" for integration over a single random intercept (Gauss-Hermite), including the unconditional zero-inflated/hurdle mean; richer random structures are refused. Every post-model result carries an estimand contract (target, scale, averaging, population, experimental unit with counted units/blocks, zero-process mechanism) in the inference contract, audit trail and printed footnote. Reference-grid means/contrasts for glmmTMB zero-inflated/hurdle fits are conditional-component quantities and warn as such; agri_effects() reports unconditional average marginal effects standardized over the observed rows. TOST equivalence bounds (equivalence_margin/equivalence_bounds) are on the displayed scale, ratio bounds tested on the log scale, with the (1 - 2 alpha) interval; shared letters or a non-significant difference never prove equivalence. GAMLSS mu is not necessarily a response mean. Standardized VGAM and GLMMadaptive inference rejects link-scale requests, unsupported extra arguments and custom contrast weights. Dunnett adjustment requires an explicit treatment-versus-control method. Explicit Tukey adjustment requires a complete pairwise method. For a non-pairwise method other than Dunnett, the omitted adjustment defaults to Holm with a warning. Named coefficient lists are routed to \code{agri_planned_contrasts()}, with Holm when adjustment is omitted.
For registered VGAM category models, factor-response bootstrap uses fixed-design parametric refits and fixed reference rows. Grouped responses and compositions return point estimates only. The complete-replicate gate requires at least 95 percent successful refits; fewer than 199 replicates are exploratory. Category tests pool outcomes and contrasts within each requested stratum. Holm, Bonferroni, BH and BY adjust P values; percentile intervals remain pointwise. Bootstrap max-t is approximate and not an exact Tukey or Dunnett test. A treatment-versus-control category contrast requires an explicit control. Category letters remain blocked. The inference contract records the applied adjustment separately from the requested label and the interval adjustment. Selected scalar VGAM count families support experimental parametric intervals; the legacy row-resampling routine remains disabled.

\code{agri_cld()} accepts a single-factor formula or character vector of one to three factors and delegates to \code{agri_factorial_cld()}. The default display is on the response scale, and pairwise tests remain on the backend reference-grid scale. A complete estimable family is required; incomplete families receive missing letters and a recorded reason. See \code{agri_factorial_cld()} for the supported engines and options.}
\arguments{
  \item{object}{An object of class \code{agri_model}.}
  \item{specs}{A character string or formula specifying the variables for
which to compute means or contrasts. Both forms are accepted by
\code{agri_cld()}.}
  \item{scale}{A character string specifying the scale for predictions ("response" or "link").}
  \item{alpha}{Significance threshold for compact letters.}
  \item{adjust}{A character string specifying the p-value adjustment method.}
  \item{at}{A list of values at which to evaluate the predictions.}
  \item{level}{A numeric value specifying the confidence level.}
  \item{bootstrap}{An integer specifying the number of bootstrap samples. Intervals
are computed by resampling for supported individual categorical VGAM models and selected scalar adapters. Eligible scalar VGAM and GLMMadaptive standardized bootstrap requests return pointwise intervals only; supported stats, lme4 and glmmTMB models use fixed-design parametric percentile intervals for one declared factor. Unsupported engines warn or reject the request.}
  \item{method}{A character contrast method or a named list of planned coefficients for a single ungrouped treatment family. See \code{agri_planned_contrasts()}.}
  \item{weights}{A weighting specification for contrasts, passed to
\code{emmeans::contrast()} alongside \code{method}.}
  \item{control}{Optional control level for Dunnett contrasts. When omitted,
the first level is used and a warning names it; a control level that is
not present in the predictor raises an error listing the available levels.}
  \item{variable}{A character string specifying the variable for trends.}
  \item{by}{An optional character string specifying the grouping variable.}
  \item{delta}{An optional numeric value for the finite-difference step size. On
the \code{emmeans} branch of \code{agri_trends()} it is forwarded to
\code{emmeans::emtrends()} as \code{delta.var}.}
  \item{focal}{A character string specifying the focal variable for simple effects.}
  \item{factors}{A character vector specifying factors for interaction contrasts.}
  \item{interaction}{A character string specifying the interaction contrast method.}
  \item{variables}{An optional character vector specifying variables for average marginal effects; NULL uses declared treatments and numeric covariates.}
\item{target}{Average-effect target: \code{"typical"} (random effects zero) or \code{"population"} (integrated over random effects).}
\item{equivalence_margin, equivalence_bounds, equivalence_alpha}{Optional TOST equivalence bounds on the displayed estimate scale (ratio bounds for ratio displays) and one-sided alpha.}
  \item{newdata}{An optional data frame for predictions.}
  \item{type}{For Anodev, NULL for native behaviour or explicitly "I", "II" or "III". For predictions, the prediction type. \code{"typical"} sets random effects to zero; \code{"population_marginal"} integrates over the random-effects distribution (single random intercept for glmmTMB/lme4). The legacy \code{"marginal"} value keeps its previous numeric meaning: typical-unit for glmmTMB/lme4, backend population-marginal for GLMMadaptive.}
  \item{test}{Anodev test: "auto", "LR", "F", or "Wald" for the explicit interface. Passed to native ANOVA otherwise.}
  \item{component}{Explicit model component: conditional, mu, sigma, nu, tau, zero, dispersion or category, as supported by the selected adapter.}
  \item{df_method}{Denominator-df method: "asymptotic" (z, default), "satterthwaite" or "kenward-roger" (lme4 fits only; refused elsewhere rather than silently reverting to z).}
  \item{cluster, cluster_type}{Optional highest-independent-unit column for cluster-robust covariance (stats GLMs; CR2 via optional clubSandwich, CR1/CR0 from cluster score sums; denominator df = clusters - 1).}
  \item{bootstrap_seed,bootstrap_workers}{Seed and PSOCK worker count for the supported parametric emmeans bootstrap only.}
  \item{language}{Language of Anodev explanatory notes: "en" or "pt".}
  \item{...}{Additional arguments passed to methods.}
}
\value{
\code{agri_anova()} returns a native ANOVA table when type is NULL, if the backend supports it. With explicit type it returns a standardized data frame with source, scope, component, degrees of freedom, deviance reduction, mean deviance, statistic, denominator degrees of freedom, P value, percentage, test, status, reason and hypothesis labels. The \code{agri_anodev} and \code{audit} attributes record notes and decisions. Unsupported hypotheses do not receive P values.

\code{agri_means()} returns a list of class \code{agri_posthoc} with
components \code{method}, \code{table}, \code{emmeans}, \code{scale},
\code{adjust} and \code{object}.

\code{agri_contrasts()} returns a list of class \code{agri_posthoc} with
components \code{method}, \code{table}, \code{contrasts}, \code{scale},
\code{adjust}, \code{control} and \code{object}.

For gamlss2, \code{type = "parameter", what = "sigma"} requests an active distribution parameter; \code{type = "link"} defaults to mu and can also specify what. Response means are enabled only for families with known mu equal to the mean. No standard errors or posthoc inference are enabled in this legacy prediction interface. See \code{agri_distribution_predict()} for experimental joint intervals for centiles and cumulative probabilities. For ordinary fixed-effects GAMLSS models, \code{type = "parameter"} also accepts an explicit active \code{what} within the supported family scope. \code{agri_predict()} returns backend predictions, which may be a vector, matrix or list, with an \code{agri_prediction} attribute identifying the target.

\code{agri_trends()} returns a list of class \code{agri_posthoc} with
components \code{method}, \code{table}, \code{trends} and \code{object}.
That structure is produced by the \code{emmeans::emtrends()} branch,
which serves the stats, glmmTMB, gamlss and ordinal engines; the VGAM
and GLMMadaptive finite-difference branches return \code{method},
\code{table} and \code{object}. \code{agri_simple_effects()} and
\code{agri_interaction_contrast()} return post-hoc summaries for trends,
simple effects and interaction contrasts respectively.
\code{agri_effects()} returns an \code{agri_posthoc} object with average marginal effects standardized over the observed rows (difference/ratio/slope), delta-method SEs where supported (otherwise SE = NA, declared), and the estimand contract. \code{agri_cld()} returns a data frame with the original \code{.cld} column, separate alphabet columns, cell counts and inferential attributes. See \code{agri_factorial_cld()}.}
\examples{
# Scenario 1: Poisson factorial (cultivar x nitrogen source) plus a numeric
# dose covariate, stats engine; every post-hoc tool on one fitted model.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(111)
  d <- expand.grid(cultivar = factor(c("A", "B", "C")),
                   source = factor(c("urea", "nitrate")), rep = 1:8)
  d$dose <- rep(seq(0, 140, length.out = 8), each = 6)
  d$pods <- rpois(nrow(d), exp(2.2 + 0.3 * (d$cultivar == "B") +
                                 0.6 * (d$cultivar == "C") +
                                 0.25 * (d$source == "nitrate") +
                                 0.004 * d$dose +
                                 0.3 * (d$cultivar == "C") *
                                   (d$source == "nitrate")))
  m <- agri_model(d, formula = pods ~ cultivar * source + dose,
                  family = "poisson", engine = "stats")
  print(agri_anova(m, type = "II", test = "LR"))
  print(agri_means(m, specs = "cultivar")$table)
  print(agri_contrasts(m, specs = "cultivar", adjust = "holm")$table)
  print(agri_trends(m, variable = "dose", by = "source")$table)
  print(agri_simple_effects(m, focal = "cultivar", by = "source",
                      adjust = "holm")$table)
  print(agri_interaction_contrast(m, factors = c("cultivar", "source"))$table)
  print(agri_effects(m, variables = c("cultivar", "dose"))$table)
  nd <- data.frame(cultivar = factor(c("A", "C"), levels = levels(d$cultivar)),
                   source = factor("nitrate", levels = levels(d$source)),
                   dose = c(0, 140))
  print(agri_predict(m, newdata = nd, type = "response"))
  print(agri_cld(m, specs = "cultivar"))
}

# Scenario 2: Gaussian linear mixed model in randomized complete blocks
# (lme4), with typical-unit and population-marginal predictions.
if (requireNamespace("lme4", quietly = TRUE) &&
    requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(222)
  d <- expand.grid(block = factor(1:10),
                   genotype = factor(c("G1", "G2", "G3")),
                   irrigation = factor(c("rainfed", "drip")))
  d$rain <- rnorm(nrow(d), mean = 500, sd = 60)
  d$yield <- 3200 + 350 * (d$genotype == "G2") + 700 * (d$genotype == "G3") +
    900 * (d$irrigation == "drip") +
    450 * (d$genotype == "G3") * (d$irrigation == "drip") +
    1.2 * (d$rain - 500) + rnorm(10, sd = 350)[d$block] +
    rnorm(nrow(d), sd = 180)
  m <- agri_model(d, formula = yield ~ genotype * irrigation + rain +
                    (1 | block),
                  family = "gaussian", engine = "lme4",
                  engine_args = list(contrasts = list(
                    genotype = "contr.sum", irrigation = "contr.sum")))
  print(agri_anova(m, type = "III", test = "Wald"))
  print(agri_means(m, specs = "genotype")$table)
  print(agri_contrasts(m, specs = "genotype", method = "dunnett",
                 control = "G1")$table)
  print(agri_trends(m, variable = "rain", by = "irrigation")$table)
  print(agri_simple_effects(m, focal = "genotype", by = "irrigation")$table)
  print(agri_interaction_contrast(
    m, factors = c("genotype", "irrigation"))$table)
  print(agri_effects(m, variables = c("genotype", "rain"),
               target = "population")$table)
  nd <- data.frame(genotype = factor(c("G1", "G3"),
                                     levels = levels(d$genotype)),
                   irrigation = factor("drip",
                                       levels = levels(d$irrigation)),
                   rain = 500, block = factor(1, levels = levels(d$block)))
  print(agri_predict(m, newdata = nd, type = "typical"))
  print(agri_predict(m, newdata = nd, type = "population_marginal"))
  print(agri_cld(m, specs = "genotype", language = "pt"))
}

# Scenario 3: grouped binomial germination (stats engine) with a declared
# denominator; ratio-scale average effects and response-scale letters.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(333)
  d <- expand.grid(priming = factor(c("none", "hydro", "osmo")),
                   temp = factor(c("20C", "30C")), rep = 1:10)
  d$hours <- rep(seq(0, 48, length.out = 10), each = 6)
  eta <- -0.8 + 0.7 * (d$priming == "hydro") + 1.3 * (d$priming == "osmo") -
    0.5 * (d$temp == "30C") + 0.02 * d$hours +
    0.6 * (d$priming == "osmo") * (d$temp == "30C")
  d$sown <- 50L
  d$germinated <- rbinom(nrow(d), size = d$sown, prob = plogis(eta))
  m <- agri_model(d, response = "germinated", denominator = "sown",
                  formula = cbind(germinated, sown - germinated) ~
                    priming * temp + hours,
                  family = "binomial", engine = "stats")
  print(agri_anova(m, type = "II", test = "LR"))
  print(agri_means(m, specs = "priming", scale = "response")$table)
  print(agri_contrasts(m, specs = "priming", scale = "response",
                 adjust = "holm")$table)
  print(agri_trends(m, variable = "hours", by = "temp")$table)
  print(agri_simple_effects(m, focal = "priming", by = "temp",
                      scale = "response")$table)
  print(agri_interaction_contrast(m, factors = c("priming", "temp"),
                            scale = "link")$table)
  print(agri_effects(m, variables = "priming", type = "ratio")$table)
  nd <- data.frame(priming = factor(c("none", "osmo"),
                                    levels = levels(d$priming)),
                   temp = factor("20C", levels = levels(d$temp)),
                   hours = 24, sown = 50L, germinated = 25L)
  print(agri_predict(m, newdata = nd, type = "response"))
  print(agri_cld(m, specs = "priming", scale = "response"))
}
}
\references{
Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}

Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Arel-Bundock, V., Greifer, N., Heiss, A. (2024). How to Interpret Statistical Models Using marginaleffects for R and Python. \emph{Journal of Statistical Software}, 111, 1-32. \doi{10.18637/jss.v111.i09}
}
