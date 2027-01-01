\name{agri_publication_tables}
\alias{agri_publication_tables}
\title{Prepare scientific publication tables from recorded results}
\usage{
agri_publication_tables(object, language = c("en", "pt"),
  digits = 3L, p_digits = 4L,
  style = c("full", "journal", "compact"))
}
\arguments{
\item{object}{An agri_multiresponse, agri_response_adjustment, agri_workflow, agri_cld_stability, agri_posthoc, agri_diagnostics, agri_model_set, agri_family_scan or recorded data frame with optional metadata.}
\item{language}{Language of generated notes and selected column labels. Backend messages retain their original language.}
\item{digits}{Decimal places for recognized numeric statistics, from 1 to 12.}
\item{p_digits}{Decimal places for recognized P-value columns, from 1 to 12.}
\item{style}{Full display, journal (Estimate [CI]; SE and separate limits omitted from display only) or compact.}
}
\description{Prepares tables for publication from stored results. No new model fit, contrast, diagnostic or multiplicity correction is performed.}
\details{The data component preserves the original recorded table, including numerical precision and attributes. The display component is character data with localized formatting for recognized statistical columns. Small P values are displayed below a threshold, not as zero. Missing values remain missing in the original data. Native ANOVA row names must be retained by renderers. Letters and contrast statuses are preserved. The metadata and notes distinguish test adjustment from interval adjustment where documented. Generic data frames are accepted without inferring missing inferential metadata. Some legacy or engine-specific column labels and messages may remain in English. Individual table formatting failures are recorded in the availability ledger; original results remain in the supplied object. No file is written.}
\value{An object of class agri_publication_tables containing a named list of tables (data, display, headers, notes, metadata and kind), a ledger of recorded, unavailable or failed results and display settings.}
\examples{
# Scenario 1: recorded data frame in Portuguese, missing and tiny P values.
library(agriGLMflow)
set.seed(71)
res <- data.frame(treatment = c("A", "B", "C"),
                  estimate = c(1.234567, 2.345678, NA),
                  p.value = c(0.00001, 0.0321, NA),
                  .group = c("b", "a", NA))
tabs <- agri_publication_tables(res, language = "pt", digits = 3L)
tabs$tables$recorded$display
tabs$ledger[, c("table", "status")]
# Scenario 2: workflow with an explicit Anodev, journal style in English.
library(agriGLMflow)
set.seed(72)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8,
         9, 10, 8, 11, 12, 9, 10, 8)
w <- agri_workflow(d, "y", treatment = "trt", family = "poisson",
                   posthoc = FALSE,
                   anova_args = list(type = "I", test = "LR"))
tabs <- agri_publication_tables(w, language = "en", style = "journal")
names(tabs$tables)
tabs$tables$anodev$display[, c("source", "df", "statistic", "p.value",
                               "status")]
tabs$ledger[tabs$ledger$status != "recorded", c("table", "status")]
# Scenario 3: across-response adjustment object, compact style, two digits.
library(agriGLMflow)
set.seed(73)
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
tabs <- agri_publication_tables(a, language = "en", style = "compact",
                                digits = 2L)
names(tabs$tables)
tabs$tables$across_response_tests$display[, c("hypothesis", "response",
  "p.value.raw", "p.value.across", "reject_across", "status")]
}
\references{
Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}

Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_workflow}}, \code{\link{agri_anova}}, \code{\link{agri_export}}}
