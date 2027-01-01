\name{agri_simultaneous_contrasts}
\alias{agri_simultaneous_contrasts}
\title{Explicit simultaneous contrast families}
\usage{
agri_simultaneous_contrasts(object, focal, by = NULL,
  method = c("pairwise", "dunnett", "planned"), coefficients = NULL,
  control = NULL, adjust = NULL, scope = c("family", "global"),
  alpha = 0.05, level = 1 - alpha,
  intervals = c("auto", "pointwise", "bonferroni", "mvt"),
  scale = c("response", "link"), seed = 123L, ...)
}
\arguments{
\item{object}{Admissible fitted agri_model from a supported scalar engine.}
\item{focal}{One treatment factor to compare.}
\item{by}{Up to two additional factors specifying simple-effect strata.}
\item{method}{Pairwise, Dunnett or planned comparisons.}
\item{coefficients}{Named list of zero-sum vectors for planned contrasts, used in every stratum. Named vectors must match the treatment levels.}
\item{control}{Explicit control level name for Dunnett.}
\item{adjust}{Tukey (pairwise only), dunnettx (control only), mvt, Holm, Bonferroni, BH, BY, Sidak or none. Default is Tukey for separate pairwise families, Holm for pooled pairwise or planned contrasts, and mvt for control contrasts.}
\item{scope}{Adjust separately in each family or globally across the requested strata.}
\item{alpha}{Strict rejection threshold for adjusted P values.}
\item{level}{Confidence level.}
\item{intervals}{Auto uses the same adjustment when supported (Tukey, dunnettx, mvt, Bonferroni, Sidak) and pointwise intervals otherwise. Explicit pointwise, Bonferroni and mvt intervals are available.}
\item{scale}{Display scale; tests remain on the original reference-grid scale.}
\item{seed}{Nonnegative integer seed for numerical multivariate integration, restored on exit.}
\item{...}{Named reference-grid options at, weights, cov.reduce, offset, lmer.df, pbkrtest.limit and lmerTest.limit.}
}
\description{Compute explicitly requested comparisons with separate control of multiplicity and interval coverage, using the original fitted model.}
\details{Supported scalar engines are stats, brglm2, lme4, glmmTMB (conditional component) and betareg. All requested cells must be observed and all declared treatment factors must be specified in hierarchical designs. No refitting is performed. Tukey and dunnettx are not permitted for pooled sets across strata. The latter is an approximation; mvt uses numerical integration based on the fitted covariance and degrees of freedom, with heterogeneous degrees of freedom blocked. Results are approximate for nonnormal models. No procedure repairs poorly calibrated marginal tests with few independent units. BH requires suitable dependence; BY allows arbitrary dependence with valid marginal tests. Sidak requires defensible dependence assumptions. Pointwise intervals need not agree with adjusted P values. Response-scale display may represent ratios or odds ratios. Missing or invalid tests block the whole request's adjusted inference and intervals. No automatic compact-letter display is generated from arbitrary contrast families. Local numerical validation remains pending.}
\value{An agri_posthoc object with table, native contrasts, planned coefficient matrix when applicable, status and inference audit.}
\examples{
# Scenario 1: all pairwise comparisons with Tukey simultaneous tests and
# intervals for Poisson counts (stats engine).
if (requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(141)
  d <- data.frame(trt = factor(rep(c("control", "low", "high"), each = 12)))
  d$insects <- rpois(nrow(d), lambda = exp(2.4 - 0.5 * (d$trt == "low") -
                                             1.0 * (d$trt == "high")))
  m <- agri_model(d, formula = insects ~ trt, family = "poisson",
                  engine = "stats")
  out <- agri_simultaneous_contrasts(m, focal = "trt", method = "pairwise",
                                     scale = "link")
  print(out$table)
}

# Scenario 2: Dunnett comparisons against an explicit control within each
# irrigation stratum, adjusted globally across strata (Gaussian, stats).
if (requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(252)
  d <- expand.grid(cultivar = factor(c("check", "C2", "C3")),
                   irrigation = factor(c("rainfed", "drip")), rep = 1:10)
  d$yield <- 3000 + 400 * (d$cultivar == "C2") + 750 * (d$cultivar == "C3") +
    950 * (d$irrigation == "drip") + rnorm(nrow(d), sd = 240)
  m <- agri_model(d, formula = yield ~ cultivar * irrigation,
                  family = "gaussian", engine = "stats")
  out <- agri_simultaneous_contrasts(m, focal = "cultivar",
                                     by = "irrigation", method = "dunnett",
                                     control = "check", adjust = "bonferroni",
                                     scope = "global")
  print(out$table)
}

# Scenario 3: planned contrasts repeated in every soil stratum of a
# Poisson GLMM with random blocks (glmmTMB), family-wise scope per stratum
# and Bonferroni simultaneous intervals.
if (requireNamespace("glmmTMB", quietly = TRUE) &&
    requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(363)
  d <- expand.grid(block = factor(1:10),
                   amendment = factor(c("none", "lime", "gypsum")),
                   soil = factor(c("sandy", "clay")), rep = 1:2)
  mu <- exp(1.8 + 0.4 * (d$amendment == "lime") +
              0.75 * (d$amendment == "gypsum") +
              0.3 * (d$soil == "clay") + rnorm(10, sd = 0.35)[d$block])
  d$roots <- rpois(nrow(d), mu)
  m <- agri_model(d, formula = roots ~ amendment * soil + (1 | block),
                  family = "poisson", engine = "glmmTMB")
  C <- list(amended_vs_none = c(none = -2, lime = 1, gypsum = 1),
            gypsum_vs_lime = c(none = 0, lime = -1, gypsum = 1))
  out <- agri_simultaneous_contrasts(m, focal = "amendment", by = "soil",
                                     method = "planned", coefficients = C,
                                     adjust = "holm",
                                     intervals = "bonferroni")
  print(out$table)
}
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{agri_planned_contrasts()}, \code{agri_factorial_cld()}, \code{agri_contrasts()}}
