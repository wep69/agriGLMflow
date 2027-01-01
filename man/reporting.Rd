\name{agri_report}
\alias{agri_report}
\alias{agri_audit}
\alias{agri_export}
\title{Audit and export reproducible analyses}
\usage{
agri_report(object, file = NULL, format = c("markdown", "quarto", "html", "docx", "pdf"), title = "agriGLMflow statistical report", ...)
agri_audit(object)
agri_export(object, path, what = c("audit", "model_table", "report", "publication"), ...)
}
\description{Generates a human-readable audit trail and reproducible model report.}
\details{Markdown and Quarto-source output require no rendering package. HTML, Word and PDF rendering use rmarkdown when installed. The audit function also accepts post-hoc results and compact-letter tables carrying audit metadata. Workflow audits include successful post-hoc inference and captured failures. Reports state the experimental design, response type, distribution, engine, convergence status, diagnostics and model-selection caveats. Explicit workflow Anodev and factorial requests are reported with notes, family statuses and planned-pair audit ledgers. Exploratory unadjusted P values are labelled as audit only. Multiple-response reports summarize stored response ledgers, available consolidated tables and any explicitly planned adjustment without refitting.}
\arguments{
  \item{object}{An object of class \code{agri_workflow}, \code{agri_model} or \code{agri_multiresponse} (for reports, publication exports and audit).}
  \item{file}{An optional character string specifying the output file path.}
  \item{format}{A character string specifying the output format ("markdown", "quarto", "html", "docx", "pdf").}
  \item{title}{A character string specifying the report title.}
  \item{path}{A character string specifying the export directory path.}
  \item{what}{A character string specifying what to export ("audit", "model_table", "report", "publication").}
  \item{...}{Additional arguments passed to methods.}
}
\value{
\code{agri_report()} returns a character string giving the path to the
generated report file.

\code{agri_audit()} returns a data frame with columns \code{time},
\code{step}, \code{decision}, \code{reason} and \code{status}.

\code{agri_export()} returns the path to the exported file for legacy modes. With \code{what = "publication"}, it forwards arguments to \code{agri_export_tables()} and returns its manifest.
}
\examples{
# Scenario 1: workflow object, Markdown report and CSV audit/model exports.
library(agriGLMflow)
set.seed(61)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- rpois(nrow(d), rep(c(4, 6, 9), each = 8))
w <- agri_workflow(d, "y", treatment = "trt", family = "poisson",
                   posthoc = FALSE)
out <- file.path(tempdir(), "agri-reporting-1")
dir.create(out, showWarnings = FALSE)
report <- agri_report(w, file = file.path(out, "report.md"),
                      format = "markdown", title = "Poisson CRD report")
head(readLines(report), 5)
head(agri_audit(w)[, c("step", "decision", "status")])
agri_export(w, file.path(out, "audit.csv"), what = "audit")
agri_export(w, file.path(out, "model.csv"), what = "model_table")
read.csv(file.path(out, "model.csv"))
# Scenario 2: fitted grouped-binomial model, Quarto source and report export.
library(agriGLMflow)
set.seed(62)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 10)), n = 20L,
                y = c(5, 7, 8, 6, 4, 7, 6, 5, 8, 7,
                      11, 12, 13, 10, 9, 12, 11, 13, 12, 10))
m <- agri_model(d, response = "y", denominator = "n",
                design = agri_design(d, "crd", treatment = "trt"),
                family = "binomial", engine = "stats")
out <- file.path(tempdir(), "agri-reporting-2")
dir.create(out, showWarnings = FALSE)
qmd <- agri_report(m, file = file.path(out, "report.qmd"),
                   format = "quarto", title = "Germination report")
head(readLines(qmd), 6)
head(agri_audit(m)[, c("step", "decision", "status")])
agri_export(m, file.path(out, "report.md"), what = "report",
            format = "markdown")
file.exists(file.path(out, "report.md"))
# Scenario 3: multiple responses, consolidated report and publication export.
library(agriGLMflow)
set.seed(63)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 8)),
                count = c(2, 3, 5, 4, 3, 6, 7, 5, 5, 8, 7, 4, 6, 9, 6, 8),
                successes = c(3, 5, 4, 6, 5, 4, 3, 6, 7, 8, 6, 7, 8, 9, 5, 7),
                total = 12L)
w <- agri_multiresponse(
  d, c("count", "successes"), treatment = "trt",
  response_args = list(count = list(family = "poisson"),
                       successes = list(family = "binomial",
                                        denominator = "total")),
  workflow_args = list(posthoc = FALSE))
out <- file.path(tempdir(), "agri-reporting-3")
dir.create(out, showWarnings = FALSE)
report <- agri_report(w, file = file.path(out, "report.md"))
head(readLines(report), 5)
unique(agri_audit(w)$response)
manifest <- agri_export(w, file.path(out, "tables.html"),
                        what = "publication", format = "html")
manifest[, c("table", "format", "status")]
}
\references{
Madden, L. V., Ojiambo, P. S. (2024). The value of generalized linear mixed models for data analysis in the plant sciences. \emph{Frontiers in Horticulture}, 3, 1423462. \doi{10.3389/fhort.2024.1423462}

Shimizu, G. D., Marubayashi, R. Y. P., Goncalves, L. S. A. (2025). AgroR: An R package and a Shiny interface for agricultural experiment analysis. \emph{Acta Scientiarum. Agronomy}, 47, e73889. \doi{10.4025/actasciagron.v47i1.73889}
}
