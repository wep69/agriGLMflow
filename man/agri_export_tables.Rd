\name{agri_export_tables}
\alias{agri_export_tables}
\title{Export recorded publication tables to Word, HTML, Excel or LaTeX}
\usage{
agri_export_tables(object, path, format = c("docx", "html", "xlsx", "tex"),
  tables = NULL, separate = FALSE, language = NULL, digits = 3L,
  p_digits = 4L, title = NULL, overwrite = FALSE, landscape = TRUE)
}
\arguments{
\item{object}{Recorded results or an object from \code{agri_publication_tables()}.}
\item{path}{File path for a combined document or existing directory for separate documents.}
\item{format}{Explicit output format, docx, html, xlsx or tex.}
\item{tables}{Table identifiers to include, or NULL for all recorded identifiers including unavailable outputs.}
\item{separate}{Write one file per available table and a separate availability ledger.}
\item{language}{Language when preparing a new view; NULL preserves existing language or defaults to English.}
\item{digits, p_digits}{Formatting precision for a new view. Existing views retain their precision.}
\item{title}{Document title or localized default.}
\item{overwrite}{Allow replacing existing files, default FALSE.}
\item{landscape}{Use landscape A4 in Word and LaTeX, default TRUE.}
}
\description{Export recorded publication views without computing new estimates, tests or intervals.}
\details{Word requires flextable and officer and produces editable tables. HTML uses escaped UTF-8 text and embedded styles, without an optional dependency. Non-default row names are displayed as identifiers. Statistical notes follow the tables. The availability ledger retains requested but unavailable outputs. Existing targets are blocked by default and recorded in the manifest. Files are staged before copying; replacement is not transactional. Extremely wide tables may require manual layout review. Excel requires openxlsx and provides raw numeric and formatted text worksheets, plus a notes worksheet mapping table identifiers to sheets. Raw sheets include an explicit row-position column. Excel precision is limited to about 15 significant digits; numeric missing values are blank and nonfinite values are text. Special classes are represented as text. LaTeX produces standalone UTF-8 source using booktabs and longtable; compile with LuaLaTeX or XeLaTeX and inspect the font and table widths locally. The original numerical tables are not modified.}
\value{A data frame of intended files, including status (written, blocked or failed), size in bytes, warnings and message. The requested availability ledger is attached as attribute \code{availability}. Successful file creation does not certify layout quality.}
\examples{
# Scenario 1: one combined HTML document from a recorded data frame.
library(agriGLMflow)
set.seed(81)
x <- data.frame(treatment = c("A", "B"), estimate = c(1.2345, 2.3456),
                p.value = c(0.00001, 0.0321), .group = c("b", "a"))
p <- tempfile(fileext = ".html")
manifest <- agri_export_tables(x, p, format = "html", title = "Means")
manifest[, c("table", "format", "status", "bytes")]
file.exists(p)
unlink(p)
# Scenario 2: Portuguese snapshot as LaTeX, then separate HTML documents.
library(agriGLMflow)
set.seed(82)
x <- data.frame(treatment = c("A", "B"), estimate = c(1.2345, NA),
                p.value = c(0.00001, NA))
pub <- agri_publication_tables(x, language = "pt")
out <- file.path(tempdir(), "agri-export-tables-2")
dir.create(out, showWarnings = FALSE)
tex <- agri_export_tables(pub, file.path(out, "tables.tex"), format = "tex",
                          overwrite = TRUE)
tex[, c("table", "format", "status")]
sep <- agri_export_tables(pub, out, format = "html", separate = TRUE,
                          overwrite = TRUE)
sep[, c("table", "format", "status")]
attr(sep, "availability")[, c("table", "status")]
# Scenario 3: overwrite policy, plus Word/Excel only when writers exist.
library(agriGLMflow)
set.seed(83)
x <- data.frame(treatment = c("A", "B"), estimate = c(1.23, 2.34))
out <- file.path(tempdir(), "agri-export-tables-3")
dir.create(out, showWarnings = FALSE)
p <- file.path(out, "tables.html")
writeLines("keep", p)
blocked <- agri_export_tables(x, p, format = "html")
blocked[, c("table", "format", "status")]
readLines(p)
written <- agri_export_tables(x, p, format = "html", overwrite = TRUE)
written[, c("table", "format", "status")]
if (requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)) {
  print(agri_export_tables(x, file.path(out, "tables.docx"), format = "docx",
                     overwrite = TRUE)[, c("table", "format", "status")])
}
if (requireNamespace("openxlsx", quietly = TRUE)) {
  print(agri_export_tables(x, file.path(out, "tables.xlsx"), format = "xlsx",
                     overwrite = TRUE)[, c("table", "format", "status")])
}
}
\references{
Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{\link{agri_publication_tables}}, \code{\link{agri_export}}}
