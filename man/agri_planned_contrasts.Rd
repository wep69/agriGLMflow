\name{agri_planned_contrasts}
\alias{agri_planned_contrasts}
\title{Planned contrasts with explicit multiplicity control}
\usage{
agri_planned_contrasts(object, specs, coefficients, adjust = "holm",
  alpha = 0.05, scale = c("link", "response"), level = 1 - alpha, ...,
  equivalence_margin = NULL, equivalence_bounds = NULL,
  equivalence_alpha = 0.05)
}
\arguments{
\item{object}{An admissible agri_model.}
\item{specs}{One treatment factor, as a name or one-sided formula.}
\item{coefficients}{Named list of nonzero, finite, zero-sum numeric vectors. Named vectors must match every treatment level; unnamed vectors follow the recorded reference-grid order.}
\item{adjust}{Holm, Bonferroni, BH, BY, Sidak or none, as a character string. The alias fdr means BH.}
\item{alpha}{Threshold for adjusted P values.}
\item{scale}{Link or response display scale. Tests use the original reference-grid scale.}
\item{level}{Pointwise confidence level.}
\item{equivalence_margin, equivalence_bounds, equivalence_alpha}{Optional TOST equivalence bounds on the displayed scale and one-sided alpha; see \code{agri_contrasts()}.}
\item{...}{Supported reference-grid options at, weights, cov.reduce, offset, lmer.df, pbkrtest.limit and lmerTest.limit.}
}
\description{Evaluates a complete, explicitly specified family of planned contrasts without selecting hypotheses from omnibus tests.}
\details{Initially supports a single ungrouped treatment reference grid for stats, brglm2, lme4, glmmTMB (conditional component) and betareg. All declared levels must be observed in the fitted model frame. The original fit and covariance are retained. Coefficient cosines and contrast rank describe algebraic orthogonality, whereas correlations computed from the fitted contrast covariance describe model-based dependence. Neither guarantees independence of tests. Holm is the default even for orthogonal coefficients. Sidak requires defensible dependence assumptions; BH requires suitable dependence; BY controls FDR under arbitrary dependence given valid marginal P values. Unadjusted tests do not claim multiplicity control. Tukey and Dunnett are not generic planned-contrast adjustments. If any test is unavailable, all adjusted P values and decisions are withheld, retaining available raw P values for audit. Intervals are pointwise and may not agree with adjusted decisions. A response display may represent a ratio instead of an additive difference. Mixed model estimates are not population integrated and small-sample calibration is not guaranteed. Grouped planned families, distributional and categorical engines are outside the initial scope. Numerical validation remains pending.}
\value{An agri_posthoc object with table, contrasts, coefficients, orthogonality, family status and inference audit. The table includes raw and adjusted P values, alpha, family size and interval level.}
\examples{
# Scenario 1: orthogonal planned contrasts for Poisson counts (stats
# engine): control versus fertilized, then organic versus mineral.
if (requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(121)
  d <- data.frame(trt = factor(rep(c("control", "organic", "mineral"),
                                   each = 12)))
  d$tillers <- rpois(nrow(d), lambda = exp(2 + 0.45 * (d$trt == "organic") +
                                             0.8 * (d$trt == "mineral")))
  m <- agri_model(d, formula = tillers ~ trt, family = "poisson",
                  engine = "stats")
  C <- list(fertilized_vs_control = c(control = -2, organic = 1, mineral = 1),
            mineral_vs_organic = c(control = 0, organic = -1, mineral = 1))
  out <- agri_planned_contrasts(m, specs = "trt", coefficients = C,
                                adjust = "holm")
  print(out$table)
  print(out$orthogonality)
}

# Scenario 2: grouped binomial germination in randomized complete blocks
# with fixed block effects; response-scale (odds ratio) display, BY
# adjustment, and a TOST equivalence margin on the odds-ratio scale.
if (requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(232)
  d <- expand.grid(block = factor(1:10),
                   priming = factor(c("none", "hydro", "osmo")))
  eta <- -0.6 + 0.8 * (d$priming == "hydro") + 1.0 * (d$priming == "osmo") +
    rnorm(10, sd = 0.3)[d$block]
  d$sown <- 40L
  d$germinated <- rbinom(nrow(d), size = d$sown, prob = plogis(eta))
  des <- agri_design(d, "rcbd", treatment = "priming", block = "block",
                     block_effect = "fixed")
  m <- agri_model(d, response = "germinated", denominator = "sown",
                  design = des, family = "binomial", engine = "stats")
  C <- list(primed_vs_none = c(-2, 1, 1), osmo_vs_hydro = c(0, -1, 1))
  out <- agri_planned_contrasts(m, specs = ~priming, coefficients = C,
                                adjust = "BY", scale = "response",
                                equivalence_bounds = c(1 / 1.5, 1.5))
  print(out$table)
}

# Scenario 3: polynomial dose contrasts (linear, quadratic, cubic) for a
# Gaussian linear mixed model in randomized complete blocks (glmmTMB).
if (requireNamespace("glmmTMB", quietly = TRUE) &&
    requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(343)
  d <- expand.grid(block = factor(1:10),
                   dose = factor(c("0", "50", "100", "150")))
  dose_num <- as.numeric(as.character(d$dose))
  d$yield <- 2800 + 14 * dose_num - 0.045 * dose_num^2 +
    rnorm(10, sd = 150)[d$block] + rnorm(nrow(d), sd = 180)
  m <- agri_model(d, formula = yield ~ dose + (1 | block),
                  family = "gaussian", engine = "glmmTMB")
  C <- list(linear = c(-3, -1, 1, 3), quadratic = c(1, -1, -1, 1),
            cubic = c(-1, 3, -3, 1))
  out <- agri_planned_contrasts(m, specs = "dose", coefficients = C,
                                adjust = "holm", alpha = 0.05)
  print(out$table)
  print(out$orthogonality)
}
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{agri_contrasts()}, \code{agri_factorial_cld()}, \code{stats::p.adjust()}}
