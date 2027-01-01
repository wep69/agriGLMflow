\name{agri_export_table_batch}
\alias{agri_export_table_batch}
\title{Export a common publication snapshot in multiple formats}
\usage{
agri_export_table_batch(object, directory,
  formats = c("docx", "html", "xlsx", "tex"), stem = "tables",
  tables = NULL, language = NULL, digits = 3L, p_digits = 4L,
  title = NULL, overwrite = FALSE, landscape = TRUE)
}
\arguments{
\item{object}{Recorded results or a publication snapshot.}
\item{directory}{Existing output directory.}
\item{formats}{Unique supported format names.}
\item{stem}{Portable base file name without extension.}
\item{tables}{Optional table identifiers.}
\item{language,digits,p_digits}{Options used only when preparing a new snapshot.}
\item{title}{Optional document title.}
\item{overwrite,landscape}{Options passed to \code{agri_export_tables}.}
}
\description{Exports the same recorded publication snapshot to the selected formats. No tests or estimands are recalculated.}
\details{Each format is attempted independently. Missing dependencies and writer errors are recorded without suppressing other formats. The existing per-file overwrite policy applies. Replacement is not transactional.}
\value{A data frame with one row per format and an availability ledger attribute.}
\references{
Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{\link{agri_export_tables}}, \code{\link{agri_publication_tables}}}
\examples{
# Scenario 1: same recorded snapshot exported as HTML and LaTeX.
library(agriGLMflow)
set.seed(91)
x <- data.frame(treatment = c("A", "B"), estimate = c(1.234567, 2.345678),
                p.value = c(0.00001, 0.0321), .group = c("b", "a"))
out <- file.path(tempdir(), "agri-export-batch-1")
dir.create(out, showWarnings = FALSE)
manifest <- agri_export_table_batch(x, out, formats = c("html", "tex"),
                                    stem = "means", overwrite = TRUE)
manifest[, c("format", "status", "bytes")]
attr(manifest, "availability")[, c("table", "status")]
# Scenario 2: Portuguese snapshot; a pre-existing HTML file stays blocked.
library(agriGLMflow)
set.seed(92)
pub <- agri_publication_tables(
  data.frame(estimate = 1.23456789, p.value = 1e-8), language = "pt")
out <- file.path(tempdir(), "agri-export-batch-2")
dir.create(out, showWarnings = FALSE)
writeLines("keep", file.path(out, "tables.html"))
manifest <- agri_export_table_batch(pub, out, formats = c("html", "tex"))
manifest[, c("format", "status")]
readLines(file.path(out, "tables.html"))
# Scenario 3: all four formats attempted; missing writers are recorded.
# Word needs flextable and officer, Excel needs openxlsx; HTML and LaTeX
# need no optional writer, and one failed format does not stop the others.
library(agriGLMflow)
set.seed(93)
x <- data.frame(treatment = c("A", "B"), estimate = c(1.23, 2.34),
                p.value = c(0.12, 0.01))
out <- file.path(tempdir(), "agri-export-batch-3")
dir.create(out, showWarnings = FALSE)
manifest <- agri_export_table_batch(x, out, stem = "all-formats",
                                    overwrite = TRUE)
manifest[, c("format", "status")]
}
