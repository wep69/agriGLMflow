\name{agri_adjust_responses}
\alias{agri_adjust_responses}
\title{Adjust a prespecified family of hypotheses across responses}
\usage{
agri_adjust_responses(object, hypotheses,
  adjust = c("holm", "bonferroni", "BH", "BY"), alpha = 0.05,
  missing = c("block", "conservative"), family_id = "across_responses")
}
\arguments{
\item{object}{An \code{agri_multiresponse} result.}
\item{hypotheses}{Named list of planned hypotheses spanning at least two responses. Each entry is a list with response, source (anova or contrast), and a named character vector keys. For Anodev specify source and component. For explicit contrasts specify contrast and every declared by variable.}
\item{adjust}{Across-response adjustment method.}
\item{alpha}{Decision threshold strictly between zero and one.}
\item{missing}{Block the complete family (default) or use one internally for unavailable tests, keeping their reported probabilities and decisions missing.}
\item{family_id}{Identifier of the prespecified family.}
}
\description{Adjusts stored unadjusted probabilities for a prespecified family spanning response variables without refitting or altering original results.}
\details{Only computed fixed-effect explicit Anodev hypotheses and complete explicit contrast requests are eligible. Define the family before looking at data-dependent decisions. Selectors must be unique and identify one row. No fallback to adjusted or exploratory probabilities is permitted. Holm and Bonferroni control FWER, and BY controls FDR, under arbitrary dependence given valid marginal tests. BH requires independence or suitable positive dependence. No procedure repairs invalid marginal tests or unaccounted model selection. Missing tests are not interpreted as null effects. Conservative substitution is not enabled for BH because the missingness mechanism can alter dependence. Existing letters and intervals do not inherit the across-response adjustment. Separate calls define separate families.}
\value{An agri_response_adjustment object with table, original hypotheses, family identifier, method, alpha, missing policy, status, notes and audit. The table distinguishes raw, within-response and across-response probabilities.}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_multiresponse}}, \code{\link[stats]{p.adjust}}, \code{\link{agri_audit}}}
\examples{
# Scenario 1: prespecified Anodev family across Poisson and binomial fits.
library(agriGLMflow)
set.seed(111)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
                y = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8,
                      9, 10, 8, 11, 12, 9, 10, 8),
                z = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7,
                      7, 8, 9, 8, 7, 9, 6, 8),
                n = 12L)
w <- agri_multiresponse(
  d, c("y", "z"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       z = list(family = "binomial", denominator = "n")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR")))
h <- list(H1 = list(response = "y", source = "anova",
                    keys = c(source = "trt", component = "conditional")),
          H2 = list(response = "z", source = "anova",
                    keys = c(source = "trt", component = "conditional")))
a <- agri_adjust_responses(w, h, adjust = "holm")
a$status
a$table[, c("hypothesis", "response", "p.value.raw", "p.value.across",
            "reject_across")]
# Scenario 2: explicit A - B contrasts across two Poisson responses.
if (requireNamespace("emmeans", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(112)
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
                  y = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8,
                        9, 10, 8, 11, 12, 9, 10, 8))
  d$z <- d$y + rep(c(0, 2, 1), length.out = nrow(d))
  w <- agri_multiresponse(
    d, c("y", "z"), treatment = "trt",
    workflow_args = list(family = "poisson", posthoc = FALSE,
                         contrast_args = list(focal = "trt",
                                              method = "pairwise",
                                              adjust = "holm")))
  h <- list(H1 = list(response = "y", source = "contrast",
                      keys = c(contrast = "A - B")),
            H2 = list(response = "z", source = "contrast",
                      keys = c(contrast = "A - B")))
  a <- agri_adjust_responses(w, h, adjust = "bonferroni")
  print(a$status)
  print(a$table[, c("hypothesis", "response", "p.value.raw", "p.value.across",
              "within_adjustment")])
}
# Scenario 3: an unavailable response stays in the planned family size.
# Conservative substitution keeps its reported probability and decision NA.
library(agriGLMflow)
set.seed(113)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
                y = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8,
                      9, 10, 8, 11, 12, 9, 10, 8),
                z = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7,
                      7, 8, 9, 8, 7, 9, 6, 8),
                n = 12L)
d$z[1] <- NA
w <- agri_multiresponse(
  d, c("y", "z"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       z = list(family = "binomial", denominator = "n")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR")))
h <- list(H1 = list(response = "y", source = "anova",
                    keys = c(source = "trt", component = "conditional")),
          H2 = list(response = "z", source = "anova",
                    keys = c(source = "trt", component = "conditional")))
a <- agri_adjust_responses(w, h, adjust = "BY", missing = "conservative")
a$status
a$table[, c("hypothesis", "response", "family_size", "p.value.across",
            "reject_across", "status")]
}
