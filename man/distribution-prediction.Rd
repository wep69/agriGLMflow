\name{agri_distribution_predict}
\alias{agri_distribution_predict}
\alias{agri_gaic}
\title{Conditional distribution predictions and descriptive GAIC}
\usage{
agri_distribution_predict(object, newdata = NULL,
  type = c("parameter", "quantile", "cdf"),
  probs = c(0.025, 0.5, 0.975), threshold = NULL,
  draws = 0L, level = 0.95, seed = 123L)
agri_gaic(..., models = NULL, k = 2)
}
\arguments{
\item{object}{Fitted GAMLSS or gamlss2 agri_model.}
\item{newdata}{Complete prediction grid with all distributional predictors.}
\item{type}{Natural-scale parameters, conditional centiles or cumulative probabilities.}
\item{probs}{Unique probabilities strictly inside (0, 1).}
\item{threshold}{Unique finite thresholds for the cumulative probability P(Y <= threshold).}
\item{draws}{Zero for point predictions, or 200 to 100000 joint coefficient draws.}
\item{level}{Pointwise confidence level strictly inside (0, 1).}
\item{seed}{Nonnegative integer random seed.}
\item{...}{Named fitted models, when models is not provided.}
\item{models}{List of at least two compatible fitted models.}
\item{k}{Nonnegative finite GAIC penalty per effective degree of freedom.}
}
\description{Predicts conditional distributions and describes information criteria without selecting a model.}
\details{Restricted to complete, ordinary full-rank fixed-effect predictors with the eight registered families NO, GA, LOGNO, NBI, NBII, BE, BEINF and BCPE. Random effects, smooths, offsets, custom weights and fixed distribution parameters are excluded. Fixed blocks remain at their specified levels; there is no averaging across blocks. The location parameter need not equal the response mean. The two outer centiles of a fitted distribution are not confidence limits for the estimated centiles.

Experimental uncertainty intervals for gamlss2 quantiles and CDF use native joint coefficient draws from a version supporting FUN = identity. They quantify approximate pointwise estimation uncertainty, not prediction intervals or simultaneous inference. Native and registered distribution evaluations must agree at the fitted parameters. Invalid draws block the output; no independent-parameter approximation or silent omission is allowed. Joint intervals for GAMLSS and for individual parameters remain unsupported.

GAIC is calculated as minus twice the log likelihood plus k times the backend degrees of freedom. The comparison requires identical engine, family, links, data, design and mean formula; only distributional formulas may differ. The output preserves input order and selects no model. Cross-engine and penalized model comparisons are not certified.}
\value{Data frame with row identifiers and estimates, optionally lower and upper pointwise bounds, with an agri_distribution attribute containing prediction-grid and method metadata. agri_gaic returns a descriptive table with an agri_gaic attribute.}
\examples{
# Scenario 1: Gamma GAMLSS for positive biomass with treatment-specific
# scale; natural parameters, centiles, a threshold probability, and GAIC
# comparing constant versus varying sigma on identical data and design.
if (requireNamespace("gamlss", quietly = TRUE) &&
    requireNamespace("gamlss.dist", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(171)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b", "c")),
                   rep = 1:8)
  d$biomass <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt) / 8)
  constant <- agri_gamlss(data = d, formula = biomass ~ trt + block,
                          family = "gamlss_GA")
  varying <- agri_gamlss(data = d, formula = biomass ~ trt + block,
                         family = "gamlss_GA", sigma = ~trt)
  nd <- data.frame(block = factor(1, levels = levels(d$block)),
                   trt = factor(c("a", "b", "c"), levels = levels(d$trt)))
  print(agri_distribution_predict(varying, newdata = nd, type = "parameter"))
  print(agri_distribution_predict(varying, newdata = nd, type = "quantile",
                            probs = c(0.1, 0.5, 0.9)))
  print(agri_distribution_predict(varying, newdata = nd, type = "cdf",
                            threshold = 1))
  print(agri_gaic(constant = constant, varying = varying))
}

# Scenario 2: negative-binomial GAMLSS for overdispersed counts along a
# dose gradient; count centiles, P(Y <= 2), and GAIC with a BIC-like
# penalty k = log(n) supplied explicitly.
if (requireNamespace("gamlss", quietly = TRUE) &&
    requireNamespace("gamlss.dist", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(282)
  d <- expand.grid(trt = factor(c("control", "treated")), rep = 1:60)
  d$dose <- rep(seq(0, 100, length.out = 60), each = 2)
  mu <- exp(1.4 + 0.5 * (d$trt == "treated") + 0.006 * d$dose)
  d$insects <- rnbinom(nrow(d), mu = mu, size = 2.5)
  constant <- agri_gamlss(data = d, formula = insects ~ trt + dose,
                          family = "gamlss_NBI")
  varying <- agri_gamlss(data = d, formula = insects ~ trt + dose,
                         family = "gamlss_NBI", sigma = ~trt)
  nd <- data.frame(trt = factor(c("control", "treated"),
                                levels = levels(d$trt)),
                   dose = c(0, 100))
  print(agri_distribution_predict(varying, newdata = nd, type = "parameter"))
  print(agri_distribution_predict(varying, newdata = nd, type = "quantile",
                            probs = c(0.25, 0.5, 0.75, 0.95)))
  print(agri_distribution_predict(varying, newdata = nd, type = "cdf",
                            threshold = c(0, 2, 10)))
  print(agri_gaic(models = list(constant = constant, varying = varying),
            k = log(nrow(d))))
}

# Scenario 3: beta GAMLSS for a proportion strictly inside (0, 1), canopy
# cover; centiles stay inside the unit interval and the CDF gives the
# probability of cover at or below 50 percent.
if (requireNamespace("gamlss", quietly = TRUE) &&
    requireNamespace("gamlss.dist", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(393)
  d <- data.frame(mulch = factor(rep(c("bare", "straw", "plastic"),
                                     each = 50)))
  mu <- plogis(-0.4 + 0.7 * (d$mulch == "straw") +
                 1.2 * (d$mulch == "plastic"))
  phi <- 18
  d$cover <- rbeta(nrow(d), shape1 = mu * phi, shape2 = (1 - mu) * phi)
  constant <- agri_gamlss(data = d, formula = cover ~ mulch,
                          family = "gamlss_BE")
  varying <- agri_gamlss(data = d, formula = cover ~ mulch,
                         family = "gamlss_BE", sigma = ~mulch)
  nd <- data.frame(mulch = factor(c("bare", "straw", "plastic"),
                                  levels = levels(d$mulch)))
  print(agri_distribution_predict(varying, newdata = nd, type = "parameter"))
  print(agri_distribution_predict(varying, newdata = nd, type = "quantile",
                            probs = c(0.05, 0.5, 0.95)))
  print(agri_distribution_predict(varying, newdata = nd, type = "cdf",
                            threshold = 0.5))
  print(agri_gaic(constant = constant, varying = varying))
}
}
% Parameter support is checked before evaluation; no invalid parameters are silently clipped.
\references{
Rigby, R. A., Stasinopoulos, D. M. (2005). Generalized Additive Models for Location, Scale and Shape. \emph{Journal of the Royal Statistical Society: Series C (Applied Statistics)}, 54, 507-554. \doi{10.1111/j.1467-9876.2005.00510.x}

Stasinopoulos, M. D., Rigby, R. A., De Bastiani, F. (2018). GAMLSS: A distributional regression approach. \emph{Statistical Modelling}, 18, 248-273. \doi{10.1177/1471082X18759144}

Merder, J., Rigby, R. A., Mayr, A., Heller, G. Z., Kneib, T., Umlauf, N., et al. (2026). Distributional regression using generalized additive models for location, scale and shape. \emph{Nature Reviews Methods Primers}, 6, 49. \doi{10.1038/s43586-026-00498-z}
}
