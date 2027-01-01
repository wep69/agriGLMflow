\name{agri_simulate}
\alias{agri_simulate}
\alias{agri_bootstrap}
\alias{agri_cv}
\alias{agri_power}
\title{Simulation, bootstrap, design-aware cross-validation and power}
\usage{
agri_simulate(object, nsim = 1L, seed = NULL, ...)
agri_bootstrap(object, R = 500L, unit = NULL, type = c("cluster", "parametric", "wild_cluster"), seed = 123, statistic = c("coef", "prediction"), newdata = NULL, ..., workers = 1L, weights = c("webb", "rademacher"))
agri_cv(object, v = 5L, unit = NULL, scheme = c("grouped_kfold", "leave_one_environment_out"), seed = 123, ...)
agri_power(object, term, nsim = 500L, alpha = 0.05, seed = 123, ...)
}
\description{Resampling and simulation utilities that preserve experimental units and avoid random observation-level leakage when clustered validation is required. Cluster bootstrap replicates are relabelled as distinct resampled units. Leave-one-environment-out validation requires environment to be modelled as random because a fixed unseen environment level cannot be extrapolated. Cross-validation reports RMSE, MAE and CRPS (declared plug-in predictive distribution per family; NA with reason where none is declared) for numeric responses, adds log-loss, Brier score and accuracy for categorical probability predictions, and uses cross-entropy/Brier summaries for compositional or multivariate-count probability matrices. Every function that takes \code{seed} draws under a private seed and restores the caller's random-number state on exit, so a simulation loop that passes a fixed seed does not collapse its replicates onto one realisation.}
\arguments{
  \item{object}{An object of class \code{agri_model}.}
  \item{nsim}{An integer specifying the number of simulations.}
  \item{seed}{An integer specifying the random seed for reproducibility.
The draws are taken under a private seed: the caller's \code{.Random.seed}
is restored when the call returns, so the function never re-seeds the
session. \code{agri_simulate()} accepts \code{NULL} to draw from the
caller's stream instead.}
  \item{R}{An integer specifying the number of bootstrap replicates.}
  \item{unit}{An optional character string naming the highest independent random block. Arbitrary overrides are rejected.}
  \item{type}{A character string specifying the bootstrap type ("cluster", "parametric" or "wild_cluster"). Wild cluster reweights residuals at the highest independent unit and is implemented for stats GLMs only.}
  \item{weights}{Wild cluster weight distribution: "webb" (six-point, default, preferred with few clusters) or "rademacher".}
  \item{statistic}{A character string specifying the statistic to bootstrap ("coef" or "prediction").}
  \item{newdata}{A fixed prediction reference; defaults to the original data. Mixed predictions use zero random effects, not population integration.}
  \item{workers}{Number of PSOCK workers. One runs serially; parallel execution requires the package installed on the workers.}
  \item{v}{An integer specifying the number of cross-validation folds.}
  \item{scheme}{A character string specifying the cross-validation scheme.}
  \item{term}{A character string specifying the term for power analysis.}
  \item{alpha}{A numeric value specifying the significance level.}
  \item{...}{Additional arguments passed to methods.}
}
\value{
\code{agri_cv()} returns a list of class \code{agri_cv} with components:
\describe{
  \item{\code{table}}{Per-fold performance table.}
  \item{\code{summary}}{Named numeric summary of the resampling metric.}
  \item{\code{predictions}}{List of held-out predictions.}
  \item{\code{scheme}}{Character string naming the validation scheme.}
  \item{\code{unit}}{Character string naming the resampling unit.}
  \item{\code{seed}}{Seed used for the resampling.}
  \item{\code{model}}{The fitted \code{agri_model} object.}
}

\code{agri_bootstrap()} returns a list of class \code{agri_bootstrap} with
components:
\describe{
  \item{\code{type}}{Character string giving the bootstrap type.}
  \item{\code{R}}{Number of requested bootstrap replicates.}
  \item{\code{successful}}{Number of replicates that succeeded.}
  \item{\code{unit}}{Character string naming the resampled unit.}
  \item{\code{statistic}}{Character string naming the bootstrapped
    statistic.}
  \item{\code{values}}{List of per-replicate results.}
  \item{\code{matrix}}{Matrix of replicate results, one row per
    successful replicate, with original replicate IDs.}
  \item{\code{seed}}{Seed used for the resampling.}
  \item{\code{model}}{The fitted \code{agri_model} object.}
}

The initial bootstrap adapter supports numeric scalar responses in stats, lme4 and glmmTMB. Cluster sampling uses independent treatment-stratified rows or entire random blocks, including nested plots. Fixed blocks, repeated and crossed designs, formula-only cluster sampling and unsupported weights or offsets are blocked. Formula offsets with complete stored covariates are preserved. The parametric adapter retains original rows and checks grouped binomial success/failure totals. Other engines and estimands require separate validated adapters.

The result also includes \code{target}, \code{reference}, \code{ledger}, \code{failed}, \code{success_rate}, \code{sampling}, \code{prediction_contract}, \code{workers} and \code{interval_status}. Failed replicates remain in the ledger and denominator. A failure rate above 5 percent blocks confirmatory interval use; fewer than 1000 requested replicates are preliminary. These are engineering thresholds, not guarantees of coverage. The separate function \code{agri_bootstrap_intervals()} computes restricted pointwise intervals from stored draws. Replicate result wrappers are processed in batches; the recorded matrix and legacy values list are both retained. Per-replicate seeds are recorded; parallel and serial runs use the same seed allocation. The bootstrap rejects unused additional arguments.

\code{agri_simulate()} returns simulated response values generated by the
fitted backend model. \code{agri_power()} returns the result of the
simulation-based power assessment for \code{term}.
}
\examples{
# Scenario 1: RCBD with random blocks, Poisson GLMM (cluster bootstrap).
# Small R/nsim are declared for a fast example; use larger values in practice.
if (requireNamespace("glmmTMB", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(21)
  d <- expand.grid(trt = factor(c("A", "B", "C")), block = factor(1:8))
  d$y <- rpois(nrow(d), exp(1.4 + c(A = 0, B = 0.4, C = 0.8)[d$trt] +
                              rep(rnorm(8, 0, 0.25), each = 3)))
  m <- agri_model(d, response = "y",
                  design = agri_design(d, "rcbd", treatment = "trt",
                                       block = "block", block_effect = "random"),
                  family = "poisson", engine = "glmmTMB")
  print(head(agri_simulate(m, nsim = 2, seed = 1)))
  b <- suppressWarnings(agri_bootstrap(m, R = 8, type = "cluster", seed = 2))
  print(c(successful = b$successful, unit = b$unit))
  print(round(colMeans(b$matrix), 3))
  cv <- agri_cv(m, v = 3, seed = 3)
  print(cv$table[, c("fold", "success", "RMSE", "CRPS")])
  pw <- agri_power(m, term = "trt", nsim = 4, seed = 4)
  print(c(power = pw$power, successful = pw$successful))
}
# Scenario 2: CRD Poisson counts, parametric bootstrap, grouped CV by bench.
library(agriGLMflow)
set.seed(22)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 10)),
                bench = factor(rep(1:5, 6)))
d$y <- rpois(nrow(d), rep(c(4, 6, 9), each = 10))
m <- agri_model(d, response = "y",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "poisson", engine = "stats")
head(agri_simulate(m, nsim = 2, seed = 1))
nd <- data.frame(trt = factor(c("A", "B", "C"), levels = c("A", "B", "C")),
                 bench = factor(1, levels = levels(d$bench)),
                 row.names = c("a", "b", "c"))
b <- suppressWarnings(agri_bootstrap(m, R = 12, type = "parametric",
                                     statistic = "prediction", newdata = nd,
                                     seed = 2))
round(colMeans(b$matrix), 2)
cv <- agri_cv(m, v = 3, unit = "bench", seed = 3)
cv$table[, c("fold", "success", "RMSE", "CRPS")]
pw <- agri_power(m, term = "trt", nsim = 8, seed = 4)
c(power = pw$power, successful = pw$successful)
# Scenario 3: Gaussian response clustered by bench, wild cluster bootstrap.
library(agriGLMflow)
set.seed(23)
d <- data.frame(bench = factor(rep(1:8, each = 4)),
                trt = factor(rep(c("A", "B"), 16)))
d$y <- 10 + 2 * (d$trt == "B") + rep(rnorm(8, 0, 1), each = 4) +
  rnorm(32, 0, 1.5)
m <- agri_model(d, response = "y",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "gaussian", engine = "stats")
head(agri_simulate(m, nsim = 2, seed = 1))
b <- suppressWarnings(agri_bootstrap(m, R = 50, type = "wild_cluster",
                                     unit = "bench", weights = "rademacher",
                                     seed = 2))
c(successful = b$successful, clusters = b$n_units)
round(apply(b$matrix, 2, sd), 3)
cv <- agri_cv(m, v = 4, unit = "bench", seed = 3)
cv$table[, c("fold", "success", "RMSE", "CRPS")]
pw <- agri_power(m, term = "trt", nsim = 10, seed = 4)
c(power = pw$power, successful = pw$successful)
}
\references{
Morris, T. P., White, I. R., Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. \emph{Statistics in Medicine}, 38, 2074-2102. \doi{10.1002/sim.8086}

Golzarri-Arroyo, L., Dickinson, S. L., Jamshidi-Naeini, Y., Zoh, R. S., Brown, A. W., Owora, A. H., et al. (2022). Evaluation of the type I error rate when using parametric bootstrap analysis of a cluster randomized controlled trial with binary outcomes and a small number of clusters. \emph{Computer Methods and Programs in Biomedicine}, 215, 106654. \doi{10.1016/j.cmpb.2022.106654}

Qiu, H., Cook, A. J., Bobb, J. F. (2024). Evaluating tests for cluster-randomized trials with few clusters under generalized linear mixed models with covariate adjustment: A simulation study. \emph{Statistics in Medicine}, 43, 201-215. \doi{10.1002/sim.9950}
}
