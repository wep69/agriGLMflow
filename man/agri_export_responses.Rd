\name{agri_export_responses}
\alias{agri_export_responses}
\title{Export individual response workbooks}
\usage{
agri_export_responses(object, directory, language = NULL,
  digits = 3L, p_digits = 4L, overwrite = FALSE)
}
\arguments{
\item{object}{An agri_multiresponse object or consolidated publication snapshot.}
\item{directory}{Existing output directory.}
\item{language,digits,p_digits}{Formatting options for a new snapshot.}
\item{overwrite}{Allow replacement of existing files.}
}
\description{Writes an Excel workbook for each response using the existing publication exporter. Portable names refer to the response index. Unavailable responses receive status and audit tables when available. Across-response tests, if supplied in the snapshot, retain full-family adjustments. Requires openxlsx.}
\value{A manifest with response identifier, response name, path and status for each workbook.}
\examples{
# Scenario 1: one Excel workbook per response (Poisson and binomial).
# Writing workbooks requires the optional openxlsx package.
library(agriGLMflow)
set.seed(131)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)),
                count = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
                successes = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
                total = 12L)
w <- agri_multiresponse(
  d, c("count", "successes"), treatment = "trt",
  response_args = list(count = list(family = "poisson"),
                       successes = list(family = "binomial",
                                        denominator = "total")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR")))
w$ledger[, c("response", "status", "selected_family")]
out <- file.path(tempdir(), "agri-export-responses-1")
dir.create(out, showWarnings = FALSE)
if (requireNamespace("openxlsx", quietly = TRUE)) {
  manifest <- agri_export_responses(w, out, overwrite = TRUE)
  print(manifest[, c("response_id", "response", "status")])
}
# Scenario 2: consolidated snapshot in Portuguese, supplied directly.
library(agriGLMflow)
set.seed(132)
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
p <- agri_multiresponse_tables(w, language = "pt", digits = 2L)
p$response_index
out <- file.path(tempdir(), "agri-export-responses-2")
dir.create(out, showWarnings = FALSE)
if (requireNamespace("openxlsx", quietly = TRUE)) {
  manifest <- agri_export_responses(p, out, overwrite = TRUE)
  print(manifest[, c("response_id", "response", "status")])
}
# Scenario 3: an unavailable response and a pre-existing workbook file.
# The existing file is recorded as blocked; it is not overwritten.
library(agriGLMflow)
set.seed(133)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)),
                y = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
                z = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
                n = 12L)
d$z[1] <- NA
w <- agri_multiresponse(
  d, c("y", "z"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       z = list(family = "binomial", denominator = "n")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR")))
w$ledger[, c("response", "status")]
out <- file.path(tempdir(), "agri-export-responses-3")
dir.create(out, showWarnings = FALSE)
writeLines("keep", file.path(out, "r001.xlsx"))
if (requireNamespace("openxlsx", quietly = TRUE)) {
  manifest <- agri_export_responses(w, out)
  print(manifest[, c("response_id", "response", "status")])
}
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_multiresponse_tables}}, \code{\link{agri_export_table_batch}}}
