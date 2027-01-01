\name{agri_distribution_bootstrap}
\alias{agri_distribution_bootstrap}
\title{Parametric bootstrap for distributional and category predictions}
\usage{
agri_distribution_bootstrap(object, newdata = NULL,
  type = c("parameter", "quantile", "cdf", "category", "response"),
  probs = c(.05, .5, .95), threshold = NULL, R = 1000L,
  seed = 123L, workers = 1L)
}
\arguments{
\item{object}{An admissible fitted agri_model.}
\item{newdata}{Fixed complete reference data frame.}
\item{type}{Natural parameters, conditional centiles, cumulative or category probabilities, or scalar response means.}
\item{probs}{Centile probabilities strictly between zero and one.}
\item{threshold}{Finite CDF thresholds.}
\item{R}{Requested number of replicates.}
\item{seed}{Positive integer RNG seed.}
\item{workers}{Number of PSOCK workers.}
}
\description{Experimental fixed-design parametric resampling with identical reference rows and one ledger entry per requested replicate.}
\details{GAMLSS and gamlss2 require registered fixed linear distributional models whose native likelihood and predictor spaces can be verified. VGAM supports individual factor categories and selected scalar Poisson variants, subject to the row contract. GLMMadaptive is restricted to log-Poisson with a declared random block intercept. No grouped categories, compositions, random distributional effects, or BCa. Natural parameters need not be means. Category identifiers use the stored category order. Pointwise percentile intervals can be obtained using \code{agri_bootstrap_intervals()}. No automatic model selection or recalculation of hypotheses. All paths require local numerical validation.}
\value{An agri_bootstrap object including the fixed reference, estimand request, named draws, category labels where applicable and failure ledger.}
\examples{
# Scenario 1: GAMLSS Gamma centiles at a fixed two-row reference.
# Small R is declared for a fast example; use larger R in practice.
if (requireNamespace("gamlss", quietly = TRUE) &&
    requireNamespace("gamlss.dist", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(41)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 40)))
  d$y <- gamlss.dist::rGA(nrow(d), mu = ifelse(d$trt == "A", 2, 3),
                          sigma = 0.25)
  m <- agri_gamlss(data = d, response = "y",
                   design = agri_design(d, "crd", treatment = "trt"),
                   family = "gamlss_GA", engine = "gamlss")
  b <- suppressWarnings(agri_distribution_bootstrap(
    m, d[c(1, 41), , drop = FALSE], type = "quantile",
    probs = c(0.25, 0.75), R = 12L, seed = 12L))
  print(c(successful = b$successful, requested = b$R))
  print(round(b$target, 3))
  print(round(colMeans(b$matrix), 3))
}
# Scenario 2: VGAM multinomial category probabilities.
if (requireNamespace("VGAM", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(42)
  d <- data.frame(
    trt = factor(rep(c("A", "B"), each = 60)),
    y = factor(c(rep(c("low", "mid", "high"), c(30, 20, 10)),
                 rep(c("low", "mid", "high"), c(10, 20, 30))),
               levels = c("low", "mid", "high")))
  m <- agri_model(d, response = "y",
                  design = agri_design(d, "crd", treatment = "trt"),
                  family = "vgam_multinomial", engine = "VGAM")
  b <- suppressWarnings(agri_distribution_bootstrap(
    m, d[c(1, 61), , drop = FALSE], type = "category", R = 12L, seed = 12L))
  print(b$category_labels)
  print(round(matrix(b$target, nrow = 2, byrow = TRUE), 3))
  print(c(successful = b$successful, requested = b$R))
}
# Scenario 3: VGAM zero-truncated Poisson response means.
if (requireNamespace("VGAM", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(43)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 80)))
  lam <- ifelse(d$trt == "A", 3, 5)
  d$y <- rpois(nrow(d), lam)
  while (any(d$y == 0L)) {
    z <- d$y == 0L
    d$y[z] <- rpois(sum(z), lam[z])
  }
  m <- agri_model(d, response = "y",
                  design = agri_design(d, "crd", treatment = "trt"),
                  family = "vgam_pospoisson", engine = "VGAM")
  b <- suppressWarnings(agri_distribution_bootstrap(
    m, d[c(1, 81), , drop = FALSE], type = "response", R = 12L, seed = 12L))
  print(round(b$target, 3))
  print(round(colMeans(b$matrix), 3))
  print(c(successful = b$successful, requested = b$R))
}
}
\references{
Golzarri-Arroyo, L., Dickinson, S. L., Jamshidi-Naeini, Y., Zoh, R. S., Brown, A. W., Owora, A. H., et al. (2022). Evaluation of the type I error rate when using parametric bootstrap analysis of a cluster randomized controlled trial with binary outcomes and a small number of clusters. \emph{Computer Methods and Programs in Biomedicine}, 215, 106654. \doi{10.1016/j.cmpb.2022.106654}

Rigby, R. A., Stasinopoulos, D. M. (2005). Generalized Additive Models for Location, Scale and Shape. \emph{Journal of the Royal Statistical Society: Series C (Applied Statistics)}, 54, 507-554. \doi{10.1111/j.1467-9876.2005.00510.x}
}
\seealso{\code{\link{agri_bootstrap_intervals}}, \code{\link{agri_distribution_predict}}}
