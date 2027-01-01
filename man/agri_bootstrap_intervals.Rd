\name{agri_bootstrap_intervals}
\alias{agri_bootstrap_intervals}
\title{Pointwise bootstrap intervals for fixed-reference estimands}
\usage{
agri_bootstrap_intervals(object, method = c("percentile", "bca", "transformed", "t"),
  level = 0.95, means = NULL, contrasts = NULL, ratios = NULL,
  odds_ratios = NULL)
}
\arguments{
\item{object}{An object returned by \code{agri_bootstrap()} or \code{agri_distribution_bootstrap()}.}
\item{method}{Percentile, bias-corrected and accelerated (BCa), transformed (Wald on a log/logit scale chosen by the estimand domain) or t (t critical value with independent-units-minus-one df times the bootstrap SE).}
\item{level}{Confidence level between zero and one.}
\item{means}{Optional numeric matrix with named rows and columns matching all prediction reference row names. Rows contain nonnegative weights summing to one.}
\item{contrasts}{Optional named matrix with columns matching all mean identifiers. Rows are nonzero zero-sum contrast coefficients.}
\item{ratios, odds_ratios}{Optional two-column character matrices with unique row identifiers. Columns identify numerator and denominator means. Odds ratios require binomial probability predictions.}
}
\description{Compute pointwise intervals from stored bootstrap draws without refitting for each contrast. The BCa method additionally refits once per independent deletion unit.}
\details{Reference means average response predictions. The original mixed-model adapter sets random effects to zero. The extended GLMMadaptive adapter uses native marginal predictions. Extended distribution parameters and centiles retain their original estimand. Odds ratios compare odds of averaged probabilities, not necessarily ratios from link-scale contrasts. Positive means are required for ratios; interior probabilities are required for odds ratios. Invalid transformed replicates invalidate the entire replicate for the specified set of targets. Percentile intervals require at least 95 percent successful replicates. BCa requires all replicates successful, an ordinary independent-unit nonparametric sampling plan (whole random blocks or a single row stratum), and at least ten deletion units. It is not enabled for parametric or multistratum bootstrap. Failed jackknife refits, degenerate distributions and inadequate tail counts block intervals. Quantiles use type 6 interpolation. Fewer than 1000 requested replicates are preliminary, even if other gates pass. All intervals are pointwise; coverage is measured by an internal calibration harness for declared RCBD scenarios (scenario evidence, not a universal guarantee) and the few-blocks flag travels in the interval metadata; no hypothesis test or letter is computed.}
\value{A data frame with estimates, pointwise bounds, bootstrap standard errors, bias, acceleration, bias correction, success counts and status. Attributes retain inference metadata, functional definitions and replicate and jackknife ledgers.}
\examples{
# Scenario 1: percentile intervals from a wild cluster bootstrap (Gaussian).
# R = 500 is used because percentile tails need enough effective replicates;
# results below 1000 replicates are still flagged preliminary.
library(agriGLMflow)
set.seed(31)
d <- data.frame(bench = factor(rep(1:8, each = 4)),
                trt = factor(rep(c("A", "B"), 16)))
d$y <- 10 + 2 * (d$trt == "B") + rep(rnorm(8, 0, 1), each = 4) +
  rnorm(32, 0, 1.5)
m <- agri_model(d, response = "y",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "gaussian", engine = "stats")
nd <- data.frame(trt = factor(c("A", "B"), levels = c("A", "B")),
                 bench = factor(1, levels = levels(d$bench)),
                 row.names = c("a", "b"))
b <- suppressWarnings(agri_bootstrap(m, R = 500, type = "wild_cluster",
                                     unit = "bench", statistic = "prediction",
                                     newdata = nd, seed = 2))
W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
z <- agri_bootstrap_intervals(b, method = "percentile", means = W,
                              contrasts = rbind(B_A = c(A = -1, B = 1)),
                              ratios = rbind(B_over_A = c("B", "A")))
z[, c("estimand", "estimate", "lower.CL", "upper.CL", "status")]
# Scenario 2: transformed intervals and an odds ratio (grouped binomial).
library(agriGLMflow)
set.seed(32)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 12)), n = 20L,
                y = c(5, 7, 8, 6, 4, 7, 6, 5, 8, 7, 6, 5,
                      11, 12, 13, 10, 9, 12, 11, 13, 12, 10, 11, 12))
m <- agri_model(d, response = "y", denominator = "n",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "binomial", engine = "stats")
nd <- data.frame(trt = factor(c("A", "B"), levels = c("A", "B")), n = 20L,
                 row.names = c("a", "b"))
b <- suppressWarnings(agri_bootstrap(m, R = 55, type = "parametric",
                                     statistic = "prediction", newdata = nd,
                                     seed = 2))
W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
z <- agri_bootstrap_intervals(b, method = "transformed", means = W,
                              odds_ratios = rbind(OR_B_A = c("B", "A")))
z[, c("estimand", "estimate", "lower.CL", "upper.CL", "status")]
# Scenario 3: t intervals with few clusters (Poisson counts, wild cluster).
# The t critical value uses clusters minus one degrees of freedom.
library(agriGLMflow)
set.seed(33)
d <- data.frame(block = factor(rep(1:6, each = 6)),
                trt = factor(rep(c("A", "B"), 18)))
d$y <- rpois(nrow(d), exp(1.5 + 0.5 * (d$trt == "B") +
                            rep(rnorm(6, 0, 0.3), each = 6)))
m <- agri_model(d, response = "y",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "poisson", engine = "stats")
nd <- data.frame(trt = factor(c("A", "B"), levels = c("A", "B")),
                 block = factor(1, levels = levels(d$block)),
                 row.names = c("a", "b"))
b <- suppressWarnings(agri_bootstrap(m, R = 200, type = "wild_cluster",
                                     unit = "block", statistic = "prediction",
                                     newdata = nd, seed = 2))
W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
z <- agri_bootstrap_intervals(b, method = "t", level = 0.90, means = W,
                              contrasts = rbind(B_A = c(A = -1, B = 1)))
z[, c("estimand", "estimate", "lower.CL", "upper.CL", "status")]
attr(z, "agri_inference")$few_blocks
}
\references{
Golzarri-Arroyo, L., Dickinson, S. L., Jamshidi-Naeini, Y., Zoh, R. S., Brown, A. W., Owora, A. H., et al. (2022). Evaluation of the type I error rate when using parametric bootstrap analysis of a cluster randomized controlled trial with binary outcomes and a small number of clusters. \emph{Computer Methods and Programs in Biomedicine}, 215, 106654. \doi{10.1016/j.cmpb.2022.106654}

Morris, T. P., White, I. R., Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. \emph{Statistics in Medicine}, 38, 2074-2102. \doi{10.1002/sim.8086}
}
\seealso{\code{\link{agri_bootstrap}}, \code{\link{agri_publication_tables}}}
