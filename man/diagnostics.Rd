\name{agri_diagnose}
\alias{agri_diagnose}
\alias{agri_check_convergence}
\alias{agri_check_dispersion}
\alias{agri_check_zeros}
\alias{agri_check_residuals}
\alias{agri_check_random}
\alias{agri_check_influence}
\alias{agri_check_dependence}
\title{Unified diagnostics for generalized agricultural models}
\usage{
agri_diagnose(object, simulate = FALSE, nsim = 250L, time = NULL, cluster = NULL, seed = 123, ...,
  dharma_mode = c("conditional", "unconditional", "backend_default"), spatial = NULL)
agri_check_convergence(object, ...)
agri_check_dispersion(object, ...)
agri_check_zeros(object, ...)
agri_check_residuals(object, ...)
agri_check_random(object, ...)
agri_check_influence(object, ...)
agri_check_dependence(object, ...)
}
\description{Checks convergence, residual dispersion, zeros, random-effect boundaries, influence and dependence, with optional simulation-based diagnostics.}
\details{Excess zeros and overdispersion are evaluated as distinct phenomena. DHARMa is used when requested, installed and supported by the fitted model. VGAM and GAMLSS retain engine-specific diagnostic information.
\code{agri_check_convergence()} returns the stored numerical screen without
recomputing residual diagnostics. Zero off-diagonal covariances do not imply
zero random-effect variances. For eight harmonized fixed GAMLSS and gamlss2 families, DHARMa uses external conditional response simulations without refitting. BEINF includes point masses at zero and one. Quantile residuals, detrended normal QQ data and residuals versus each fitted parameter are descriptive. Infinite quantiles are reported without clipping. Pearson dispersion thresholds are not used for distributional models. Pooled DHARMa dependence tests require verified row alignment, no declared random or cluster structure, unique coordinates or equally spaced unique times. No automatic aggregation or family selection.}
\arguments{
  \item{object}{An object of class \code{agri_model}.}
  \item{simulate}{Logical; if \code{TRUE}, use simulation-based diagnostics.}
  \item{nsim}{An integer specifying the number of simulations.}
  \item{time}{An optional character string specifying the time variable for repeated measures.}
  \item{spatial}{Two column names for finite, unique planar coordinates in common distance units. Requires scalar DHARMa residuals.}
  \item{cluster}{An optional character string specifying the cluster variable.}
  \item{seed}{An integer specifying the random seed for reproducibility.}
  \item{...}{Additional arguments passed to methods.}
  \item{dharma_mode}{Simulation mode for mixed models. Explicit conditional or unconditional simulation requires DHARMa 0.5.0 or later.}
}
\value{
An object of class \code{agri_diagnostics}, a list with the following
components:

\item{overall}{Character status of the whole diagnostic set: \code{"acceptable"},
\code{"review"} or \code{"problem"}. This is the component to report; it is
\emph{not} named \code{status}.}
\item{convergence}{List with \code{status} (\code{"acceptable"} or
\code{"problem"}) and engine-specific \code{details}.}
\item{dispersion}{List with \code{status} (\code{"acceptable"},
\code{"possible_overdispersion"}, \code{"possible_underdispersion"} or
\code{"not_available"}, or \code{"descriptive_only"} for mixed models), \code{ratio} (Pearson dispersion) and
\code{pearson_residuals}.}
\item{zeros}{List with \code{status}, \code{observed_fraction},
\code{expected_fraction} and the simulated \code{simulated_interval} when
available.}
\item{residuals}{List with \code{pearson}, \code{skewness},
\code{excess_kurtosis}, \code{shape_status} and available \code{randomized_quantile} residuals.}
\item{random}{Random-effect variance components and near-boundary flags, or
\code{status = "not_applicable"} when the model has no random effects.}
\item{influence}{Influence measures and flagged observations, or
\code{status = "not_available"}.}
\item{dependence}{List with \code{temporal} (autocorrelation) and
\code{cluster} (intra-class correlation), \code{DHARMa_temporal} and \code{DHARMa_spatial} sub-diagnostics.}
\item{DHARMa}{Simulated quantile residual diagnostics when \code{simulate = TRUE}
and the backend is supported; otherwise \code{NULL}.}
\item{DHARMa_details}{Simulation settings, version, status and a table of diagnostic tests. Diagnostic P values do not select families.}
\item{VGAM, GAMLSS}{Engine-specific residual information, or \code{NULL}.}
\item{messages}{Character vector of human-readable notes explaining any
non-acceptable component.}
\item{model}{The fitted \code{agri_model} object.}

The extractor functions \code{agri_check_*} return the corresponding single
component.
}
\examples{
# Scenario 1: Poisson counts in a completely randomized design (stats
# engine), with simulation-based DHARMa diagnostics when available and a
# declared cluster column for the dependence check.
library(agriGLMflow)
set.seed(101)
d <- expand.grid(trt = factor(c("control", "low", "high")),
                 plot = factor(1:10), rep = 1:2)
d$insects <- rpois(nrow(d), lambda = exp(1.2 + 0.35 * (d$trt == "low") +
                                         0.7 * (d$trt == "high")))
m <- agri_model(d, formula = insects ~ trt, family = "poisson",
                engine = "stats")
dg <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 101)
dg$overall
agri_check_convergence(m)$status
agri_check_dispersion(m)$ratio
agri_check_zeros(m, simulate = TRUE, nsim = 50L, seed = 101)$status
agri_check_residuals(m)$shape_status
agri_check_random(m)$status
agri_check_influence(m)$status
agri_check_dependence(m, cluster = "plot")$cluster$status

# Scenario 2: binomial GLMM in randomized complete blocks (glmmTMB), so the
# random-effect boundary check and conditional simulation are exercised.
if (requireNamespace("glmmTMB", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(202)
  d <- expand.grid(block = factor(1:12),
                   cultivar = factor(c("A", "B", "C")), rep = 1:2)
  block_eff <- rnorm(12, sd = 0.5)
  eta <- -0.4 + 0.6 * (d$cultivar == "B") + 1.1 * (d$cultivar == "C") +
    block_eff[d$block]
  d$germinated <- rbinom(nrow(d), size = 20L, prob = plogis(eta))
  d$sown <- 20L
  m <- agri_model(d, response = "germinated", denominator = "sown",
                  formula = cbind(germinated, sown - germinated) ~
                    cultivar + (1 | block),
                  family = "binomial", engine = "glmmTMB")
  dg <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 202,
                      cluster = "block")
  print(dg$overall)
  print(agri_check_convergence(m)$status)
  print(agri_check_dispersion(m)$status)
  print(agri_check_zeros(m)$observed_fraction)
  print(agri_check_residuals(m)$skewness)
  print(agri_check_random(m))
  print(agri_check_influence(m)$status)
  print(agri_check_dependence(m, cluster = "block")$cluster$status)
}

# Scenario 3: zero-inflated counts with many zeros (glmmTMB ZIP), where the
# zero check must separate structural zeros from overdispersion, plus a
# time column for the temporal dependence check.
if (requireNamespace("glmmTMB", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(303)
  d <- expand.grid(block = factor(1:10),
                   spray = factor(c("none", "bio", "chem")), day = 1:3)
  d$day <- as.integer(d$day)
  mu <- exp(1.6 - 0.5 * (d$spray == "bio") - 1.0 * (d$spray == "chem") +
              rnorm(10, sd = 0.4)[d$block])
  d$larvae <- ifelse(runif(nrow(d)) < 0.35, 0L, rpois(nrow(d), mu))
  m <- agri_model(d, formula = larvae ~ spray + (1 | block),
                  family = "zip", engine = "glmmTMB", ziformula = ~spray)
  dg <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 303,
                      time = "day", cluster = "block")
  print(dg$overall)
  print(agri_check_convergence(m)$status)
  print(agri_check_dispersion(m)$status)
  print(agri_check_zeros(m)$status)
  print(agri_check_residuals(m)$excess_kurtosis)
  print(agri_check_random(m))
  print(agri_check_influence(m)$status)
  print(agri_check_dependence(m, time = "day",
                              cluster = "block")$temporal$status)
}
}
\references{
Moral, R. A., Hinde, J., Demetrio, C. G. B. (2017). Half-Normal Plots and Overdispersed Models in R: The hnp Package. \emph{Journal of Statistical Software}, 81, 1-23. \doi{10.18637/jss.v081.i10}

Leite, M. S., Rettelbach, D., Hartig, F. (2025). Dispersion tests in generalised linear mixed-effects models: a methods comparison and practical guide for ecologists. EcoEvoRxiv preprint. \doi{10.32942/X23M14}

Ludecke, D., Ben-Shachar, M. S., Patil, I., Waggoner, P., Makowski, D. (2021). performance: An R Package for Assessment, Comparison and Testing of Statistical Models. \emph{Journal of Open Source Software}, 6, 3139. \doi{10.21105/joss.03139}
}
