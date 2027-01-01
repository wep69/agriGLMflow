\name{agri_multiresponse}
\alias{agri_multiresponse}
\title{Independent response workflows under a common experimental design}
\usage{
agri_multiresponse(data, responses, treatment = NULL,
  design = c("crd", "rcbd", "factorial", "split_plot", "split_split",
    "strip_plot", "repeated", "multi_environment"),
  design_args = list(), response_args = list(), workflow_args = list(),
  seed = 123L, workers = 1L, adjustment_args = NULL)
}
\arguments{
\item{data}{Nonempty data frame with the original experimental rows and unique column names.}
\item{responses}{Unique names of scalar response columns, in analysis order.}
\item{treatment}{Common treatment columns.}
\item{design}{Common experimental design supported by \code{agri_workflow}.}
\item{design_args}{Named common design options.}
\item{response_args}{Named list indexed by response. Each entry accepts workflow options including family, denominator, model_args, anova_args, factorial_args and contrast_args. Set family directly, not in model_args.}
\item{workflow_args}{Common workflow options. Response-specific options replace whole values, not nested lists. Denominators must be response-specific. File output is not accepted.}
\item{seed}{Positive integer seed for preassigned response-specific streams.}
\item{workers}{Positive integer number of PSOCK workers, at most the number of responses. One runs serially.}
\item{adjustment_args}{Optional named list containing hypotheses and optionally adjust, alpha, missing and family_id, validated before fitting.}
}
\description{Runs separate generalized modelling workflows with the same declared experimental design and retains one result and status per response.}
\details{The common design is validated before any fit. Missing response or denominator rows block the affected response; missing common design rows block the batch. No rows are removed or imputed by this wrapper. A selected model with a discrepant reported observation count is blocked; an unavailable count is marked unverified. The original data and design terms are compared. Engines without verified model frame row identity are marked row_mapping_unverified and excluded from consolidated inference; the fit is retained for review. The existing workflow rules for explicit families and unique admissible candidates are maintained. On a fitting error, support-only screening is attempted without refitting. Warnings and failures are retained; an invalid common configuration or PSOCK infrastructure failure stops the batch. Parallel execution requires the same installed package version and disallows nested bootstrap workers. Seeds depend on response order, and reproducibility across workers is pending local validation. This is not joint multivariate inference and no across-response multiplicity adjustment is performed automatically. Use adjustment_args to prespecify one family before fitting, or \code{\link{agri_adjust_responses}} for a separately defined family. The stored adjustment does not change the within-response tests.}
\value{An object of class \code{agri_multiresponse} containing the common design, responses, requests, named results (NULL when unavailable), ledger, screening tables, consolidated audit, seeds, worker count and multiplicity scope.}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Ludecke, D., Ben-Shachar, M. S., Patil, I., Waggoner, P., Makowski, D. (2021). performance: An R Package for Assessment, Comparison and Testing of Statistical Models. \emph{Journal of Open Source Software}, 6, 3139. \doi{10.21105/joss.03139}
}
\seealso{\code{\link{agri_workflow}}, \code{\link{agri_family_scan}}, \code{\link{agri_audit}}}
\examples{
# Scenario 1: CRD with a Poisson count and a grouped binomial response.
library(agriGLMflow)
set.seed(101)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)),
                count = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
                successes = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
                total = rep(c(10L, 12L), 8))
w <- agri_multiresponse(
  d, c("count", "successes"), treatment = "trt",
  response_args = list(count = list(family = "poisson"),
                       successes = list(family = "binomial",
                                        denominator = "total")),
  workflow_args = list(posthoc = FALSE))
w$ledger[, c("response", "status", "selected_family", "n_engine")]
w$multiplicity
# Scenario 2: RCBD with random blocks, two Poisson responses via glmmTMB.
if (requireNamespace("glmmTMB", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(102)
  d <- expand.grid(trt = factor(c("A", "B")), block = factor(1:12))
  d$count <- rep(c(3, 6, 9, 17, 22, 30, 4, 8, 12, 19, 27, 35), each = 2) +
    rep(c(0, 2), 12)
  d$other <- d$count + rep(c(1, 3, 0), length.out = nrow(d))
  w <- agri_multiresponse(
    d, c("count", "other"), treatment = "trt", design = "rcbd",
    design_args = list(block = "block", block_effect = "random"),
    workflow_args = list(family = "poisson",
                         model_args = list(engine = "glmmTMB"),
                         posthoc = FALSE,
                         anova_args = list(type = "I", test = "LR")))
  print(w$ledger[, c("response", "status", "engine", "n_engine")])
}
# Scenario 3: factorial design; one response with a missing value is blocked
# while the other responses are still fitted and retained.
library(agriGLMflow)
set.seed(103)
d <- expand.grid(A = factor(c("a1", "a2")), B = factor(c("b1", "b2")),
                 rep = 1:6)
d$yield <- 20 + 3 * (d$A == "a2") + 2 * (d$B == "b2") + rnorm(nrow(d), 0, 2)
d$count <- rpois(nrow(d), exp(1.5 + 0.4 * (d$A == "a2")))
d$broken <- d$count
d$broken[2] <- NA
w <- agri_multiresponse(
  d, c("yield", "count", "broken"), treatment = c("A", "B"),
  design = "factorial",
  response_args = list(yield = list(family = "gaussian"),
                       count = list(family = "poisson"),
                       broken = list(family = "poisson")),
  workflow_args = list(posthoc = FALSE))
w$ledger[, c("response", "status", "selected_family")]
is.null(w$results$broken)
}
