\name{agri_bootstrap_cld}
\alias{agri_bootstrap_cld}
\title{Descriptive parametric stability of factorial compact-letter decisions}
\usage{
agri_bootstrap_cld(object, factors, focal = factors, adjust = "tukey",
  scope = c("family", "global"), alpha = 0.05, R = 1000L,
  seed = 123L, workers = 1L, language = c("en", "pt"))
}
\arguments{
\item{object}{Fitted agri_model supported by the parametric bootstrap.}
\item{factors}{Ordered treatment factors, one to three.}
\item{focal}{Factors to compare, by default all specified factors.}
\item{adjust}{Pairwise multiplicity adjustment.}
\item{scope}{Family or global adjustment scope.}
\item{alpha}{Pairwise decision threshold.}
\item{R}{Number of parametric replicates.}
\item{seed}{Integer seed or NULL.}
\item{workers}{Number of PSOCK workers.}
\item{language}{Language of interpretation notes.}
}
\description{Repeats the complete factorial comparison procedure in fixed-design parametric refits.}
\details{Uses pair identities and logical letter membership rather than literal symbols. All requested families must be complete. Conditional frequencies and their Monte Carlo standard errors are withheld if fewer than 95 percent of refits succeed. Minimum and maximum rejection frequencies treat failed replicates as nonrejections and rejections respectively, and are not confidence intervals. The fitted model is the generator; the frequencies are not P values, power under a specified alternative, tests of equivalence, or evidence of FWER or FDR calibration. No original letter is changed. Only stats, lme4 and glmmTMB configurations supported by the parametric sampling adapter are eligible. Numerical validation is pending.}
\value{An agri_cld_stability object with pair table, shared-letter matrices, original letters, replicate ledger, bootstrap draws and inference metadata.}
\examples{
# Scenario 1: two-factor factorial, Poisson counts, Tukey within families.
# Small R is declared for a fast example; frequencies are descriptive
# stability under the fitted model, not P values.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(51)
  d <- expand.grid(A = factor(c("a1", "a2")), B = factor(c("b1", "b2")),
                   rep = 1:10)
  d$y <- rpois(nrow(d), exp(1.6 + 0.5 * (d$A == "a2") + 0.3 * (d$B == "b2")))
  m <- agri_model(d, response = "y",
                  design = agri_design(d, "factorial", treatment = c("A", "B")),
                  family = "poisson", engine = "stats")
  z <- suppressWarnings(agri_bootstrap_cld(m, c("A", "B"), adjust = "tukey",
                                           scope = "family", R = 10L,
                                           seed = 91L))
  print(z$original[, c("A", "B", ".cld")])
  print(head(z$table[, c("focal", "level_1", "level_2", "original_reject",
                   "rejection_frequency", "status")]))
  print(c(successful = sum(z$ledger$status == "ok"), requested = nrow(z$ledger)))
}
# Scenario 2: three cultivars, grouped binomial, Holm with global scope.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(52)
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 10)), n = 25L)
  d$y <- rbinom(nrow(d), d$n, rep(c(0.35, 0.55, 0.75), each = 10))
  m <- agri_model(d, response = "y", denominator = "n",
                  design = agri_design(d, "crd", treatment = "trt"),
                  family = "binomial", engine = "stats")
  z <- suppressWarnings(agri_bootstrap_cld(m, "trt", adjust = "holm",
                                           scope = "global", R = 10L,
                                           seed = 92L, language = "pt"))
  print(z$original[, c("trt", ".cld")])
  print(z$table[, c("focal", "level_1", "level_2", "original_reject",
              "rejection_frequency", "status")])
}
# Scenario 3: RCBD with random blocks, Poisson GLMM, one focal factor.
if (requireNamespace("glmmTMB", quietly = TRUE) &&
    requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(53)
  d <- expand.grid(trt = factor(c("A", "B", "C")), block = factor(1:8))
  d$y <- rpois(nrow(d), exp(1.4 + c(A = 0, B = 0.5, C = 1)[d$trt] +
                              rep(rnorm(8, 0, 0.25), each = 3)))
  m <- agri_model(d, response = "y",
                  design = agri_design(d, "rcbd", treatment = "trt",
                                       block = "block", block_effect = "random"),
                  family = "poisson", engine = "glmmTMB")
  z <- suppressWarnings(agri_bootstrap_cld(m, "trt", adjust = "tukey",
                                           R = 10L, seed = 93L))
  print(z$original[, c("trt", ".cld")])
  print(z$table[, c("focal", "level_1", "level_2", "original_reject",
              "rejection_frequency", "status")])
}
}
\references{
Golzarri-Arroyo, L., Dickinson, S. L., Jamshidi-Naeini, Y., Zoh, R. S., Brown, A. W., Owora, A. H., et al. (2022). Evaluation of the type I error rate when using parametric bootstrap analysis of a cluster randomized controlled trial with binary outcomes and a small number of clusters. \emph{Computer Methods and Programs in Biomedicine}, 215, 106654. \doi{10.1016/j.cmpb.2022.106654}

Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_factorial_cld}}, \code{\link{agri_bootstrap}}, \code{\link{agri_publication_tables}}}
