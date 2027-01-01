\name{agri_multiresponse_tables}
\alias{agri_multiresponse_tables}
\title{Consolidate publication tables for multiple responses}
\usage{
agri_multiresponse_tables(object, adjustment = NULL, factors = NULL,
  language = c("en", "pt"), digits = 3L, p_digits = 4L,
  style = c("full", "journal", "compact"))
}
\arguments{
\item{object}{Recorded agri_multiresponse object.}
\item{adjustment}{Optional recorded agri_response_adjustment for this batch. Defaults to the stored adjustment, if present.}
\item{factors}{Ordered common treatment cell keys; defaults to declared treatments.}
\item{language}{Language of display.}
\item{style}{Full, journal or compact display; see \code{\link{agri_publication_tables}}.}
\item{digits,p_digits}{Decimal places for display only.}
}
\description{Consolidates response-specific publication views and aligned scalar cell estimates without fitting models or recalculating model tests.}
\details{The response index maps portable response identifiers to original names. Wide views use unique matching factor tuples, not row order. Explicit factorial tables must use the same ordered factors; scalar single-factor means are also eligible. Missing or incompatible results are recorded, not imputed. Original scale and alphabet metadata remain in individual tables and cell availability. Inadmissible responses retain audit and screening, but no inferential view. An optional across-response adjustment is checked against the batch by reconstructing its deterministic adjustment; original within-response results are not modified. The wide view does not compare responses or imply simultaneous coverage.}
\value{An agri_publication_tables object with additional response_index and adjustment fields.}
\examples{
# Scenario 1: factorial letters and contrasts consolidated side by side.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(121)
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
                         anova_args = list(type = "I", test = "LR"),
                         factorial_args = list(factors = "trt",
                                               adjust = "holm"),
                         contrast_args = list(focal = "trt",
                                              method = "pairwise",
                                              adjust = "holm")))
  p <- agri_multiresponse_tables(w, language = "pt")
  print(p$response_index)
  print(names(p$tables))
  print(p$tables$means_side_by_side$display[, c("trt", "r001__rate",
  "r001__.cld", "r002__prob", "r002__.cld")])
}
# Scenario 2: supplied adjustment with one unavailable response (journal).
library(agriGLMflow)
set.seed(122)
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
a <- agri_adjust_responses(w, h)
p <- agri_multiresponse_tables(w, adjustment = a, language = "en",
                               style = "journal")
p$tables$across_response_tests$display[, c("hypothesis", "response",
  "p.value.raw", "p.value.across", "reject_across", "status")]
p$ledger[p$ledger$status != "recorded", c("table", "status")]
# Scenario 3: adjustment prespecified in the batch, compact display.
library(agriGLMflow)
set.seed(123)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)),
                y = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
                z = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
                n = 12L)
h <- list(H1 = list(response = "y", source = "anova",
                    keys = c(source = "trt", component = "conditional")),
          H2 = list(response = "z", source = "anova",
                    keys = c(source = "trt", component = "conditional")))
w <- agri_multiresponse(
  d, c("y", "z"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       z = list(family = "binomial", denominator = "n")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR")),
  adjustment_args = list(hypotheses = h, adjust = "BY"))
p <- agri_multiresponse_tables(w, factors = "trt", style = "compact",
                               digits = 2L)
p$response_index
p$tables$across_response_tests$display[, c("hypothesis", "response",
  "p.value.raw", "p.value.across", "reject_across", "status")]
p$tables$anodev_combined$display[, c("response_name", "source", "p.value",
                                     "status")]
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{\link{agri_multiresponse}}, \code{\link{agri_adjust_responses}}, \code{\link{agri_export_responses}}}
