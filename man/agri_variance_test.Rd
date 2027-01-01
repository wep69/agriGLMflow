\name{agri_variance_test}
\alias{agri_variance_test}
\title{Boundary test for one random intercept variance}
\usage{
agri_variance_test(object, method = c("bootstrap", "mixture"),
  B = 999L, seed = 123L, language = "en")
}
\arguments{
\item{object}{Fitted agri_model using lme4 Poisson log-link GLMM.}
\item{method}{Explicit parametric null bootstrap or asymptotic mixture.}
\item{B}{Number of bootstrap replicates, at least 99.}
\item{seed}{Integer random seed.}
\item{language}{Language of notes, en or pt.}
}
\description{Tests a single variance equal to zero without modifying the original experimental design or selecting a model.}
\details{Development adapter restricted to one simple random intercept, unweighted Poisson counts, original complete rows and Laplace likelihood. The null uses the same fixed matrix and offset. The alternative is refitted with the original fixed and random matrices. Singular boundary solutions may be accepted in this test only if the numerical checks pass. The parametric bootstrap simulates from the fitted null; the reported P value is the conservative upper bound over failed replicates, and is suppressed above five percent failures. Both bounds and a conservative binomial Monte Carlo interval are returned. The optional asymptotic mixture assigns equal probability to chi-square distributions with zero and one degree of freedom; it is blocked with fewer than ten groups, a descriptive precaution rather than a theoretical cutoff. No mixed deviance percentage is defined. Other families, engines and complex random structures are blocked. Numerical calibration remains pending.}
\value{Standardized Anodev-style data frame with audit, agri_anodev and variance_test attributes. The latter includes group counts, likelihoods, bootstrap bounds and per-replicate statistics and failures.}
\examples{
# Scenario 1: strong block variance in a Poisson GLMM (lme4); the
# asymptotic 50:50 mixture test for the single random-intercept variance.
if (requireNamespace("lme4", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(161)
  d <- expand.grid(trt = factor(c("control", "low", "high")),
                   block = factor(1:20), rep = 1:2)
  d$insects <- rpois(nrow(d), exp(2 + 0.25 * (d$trt == "low") +
                                    0.5 * (d$trt == "high") +
                                    rnorm(20, sd = 0.6)[d$block]))
  m <- agri_model(d, formula = insects ~ trt + (1 | block),
                  family = "poisson", engine = "lme4")
  tab <- agri_variance_test(m, method = "mixture")
  print(tab[, c("source", "statistic", "p.value", "status")])
}

# Scenario 2: moderate block variance with fewer blocks; the explicit
# parametric null bootstrap (B = 99) instead of the asymptotic mixture.
if (requireNamespace("lme4", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(272)
  d <- expand.grid(spray = factor(c("none", "bio")), block = factor(1:10),
                   rep = 1:2)
  d$larvae <- rpois(nrow(d), exp(1.8 - 0.6 * (d$spray == "bio") +
                                   rnorm(10, sd = 0.35)[d$block]))
  m <- agri_model(d, formula = larvae ~ spray + (1 | block),
                  family = "poisson", engine = "lme4")
  tab <- agri_variance_test(m, method = "bootstrap", B = 99L, seed = 272L)
  print(tab[, c("source", "statistic", "p.value", "status")])
  print(attr(tab, "variance_test")$bootstrap)
}

# Scenario 3: weak bench variance in a greenhouse trial with a scaled
# numeric dose covariate (dose30 is dose in units of 30 kg/ha, balanced
# within benches); mixture test with notes in Portuguese.
if (requireNamespace("lme4", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(383)
  d <- expand.grid(cultivar = factor(c("A", "B", "C")), bench = factor(1:16),
                   rep = 1:2)
  d$dose30 <- c(0, 1.5, 3, 1.5, 3, 0)[as.integer(d$cultivar) +
                                       3 * (d$rep - 1)]
  d$pods <- rpois(nrow(d), exp(2.1 + 0.3 * (d$cultivar == "B") +
                                 0.55 * (d$cultivar == "C") +
                                 0.12 * d$dose30 +
                                 rnorm(16, sd = 0.15)[d$bench]))
  m <- agri_model(d, formula = pods ~ cultivar + dose30 + (1 | bench),
                  family = "poisson", engine = "lme4")
  tab <- agri_variance_test(m, method = "mixture", language = "pt")
  print(tab[, c("source", "statistic", "p.value", "status")])
}
}
\references{
Qiu, H., Cook, A. J., Bobb, J. F. (2024). Evaluating tests for cluster-randomized trials with few clusters under generalized linear mixed models with covariate adjustment: A simulation study. \emph{Statistics in Medicine}, 43, 201-215. \doi{10.1002/sim.9950}

Hyun, N., Idu, A. E., Cook, A. J., Bobb, J. F. (2026). Increased risk of type I errors for detecting heterogeneity of treatment effects in cluster-randomized trials using mixed-effect models. \emph{BMC Medical Research Methodology}, 26, 30. \doi{10.1186/s12874-025-02744-6}
}
\seealso{\code{\link{agri_anova}}}
