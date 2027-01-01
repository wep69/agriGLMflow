\name{agri_save_plots}
\alias{agri_save_plots}
\title{Export a collection of scientific figures}
\usage{
agri_save_plots(object, directory, formats = c("pdf", "svg", "png", "tiff"),
  width = 18, height = 16, dpi = 600, overwrite = FALSE)
}
\arguments{
\item{object}{A named list of ggplots, or a workflow with stored figures.}
\item{directory}{Existing output directory.}
\item{formats}{Unique file formats: pdf, svg, png or tiff (tif is an alias).}
\item{width,height}{Dimensions in centimetres.}
\item{dpi}{Raster resolution.}
\item{overwrite}{Allow replacing existing files. Defaults to false.}
}
\description{Exports already constructed figures. It does not fit models or recompute inference.}
\details{Names must be portable and unique ignoring case. Existing targets are checked before writing any file unless overwrite is explicitly permitted. Device failures are recorded independently, so some files may be written while others fail. A successful write does not certify appearance or font coverage. No directory is created automatically. PDF uses Cairo and SVG requires svglite.}
\value{A data frame with one row per figure and format, including file path, status, error reason, warnings, bytes and requested dimensions and raster DPI.}
\examples{
# Scenario 1: two Poisson figures exported as PNG to a temporary folder
library(agriGLMflow)
set.seed(161)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- rpois(nrow(d), rep(c(4, 7, 11), each = 8))
m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
figs <- list(means = agri_plot_means(m, specs = "trt"),
             fit = agri_plot_fit(m))
dir <- tempfile("agri-figs-")
dir.create(dir)
ledger <- agri_save_plots(figs, dir, formats = "png",
                          width = 12, height = 10, dpi = 96)
ledger[, c("figure", "format", "status")]
list.files(dir)
unlink(dir, recursive = TRUE)

# Scenario 2: grouped-binomial figures in Portuguese, PDF plus SVG
library(agriGLMflow)
set.seed(272)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)), n = 20L)
d$s <- rbinom(nrow(d), d$n, rep(c(0.25, 0.45, 0.65), each = 8))
m <- agri_model(d, formula = cbind(s, n - s) ~ trt,
                family = "binomial", engine = "stats")
figs <- list(means = agri_plot_means(m, specs = "trt", palette = "dark2",
                                     language = "pt"),
             contrasts = agri_plot_contrasts(m, specs = "trt",
                                             palette = "dark2",
                                             language = "pt"))
dir <- tempfile("agri-figs-")
dir.create(dir)
ledger <- agri_save_plots(figs, dir, formats = c("pdf", "svg"),
                          width = 14, height = 11)
ledger[, c("figure", "format", "status")]
unlink(dir, recursive = TRUE)

# Scenario 3: Gaussian figures with a user palette, TIFF plus PNG,
# explicitly allowing replacement of files from a first export
library(agriGLMflow)
set.seed(383)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$z <- rnorm(nrow(d), rep(c(10, 12, 15), each = 8), 1.4)
m <- agri_model(d, formula = z ~ trt, family = "gaussian", engine = "stats")
pal <- c("#0072B2", "#D55E00", "#009E73")
figs <- list(data = agri_plot_data(d, "z", treatment = "trt",
                                   type = "boxplot", palette = pal),
             distribution = agri_plot_distribution(m, palette = pal))
dir <- tempfile("agri-figs-")
dir.create(dir)
agri_save_plots(figs, dir, formats = c("tiff", "png"),
                width = 12, height = 10, dpi = 96)
ledger <- agri_save_plots(figs, dir, formats = c("tiff", "png"),
                          width = 12, height = 10, dpi = 96,
                          overwrite = TRUE)
ledger[, c("figure", "format", "status")]
unlink(dir, recursive = TRUE)
}
\references{
Madden, L. V., Ojiambo, P. S. (2024). The value of generalized linear mixed models for data analysis in the plant sciences. \emph{Frontiers in Horticulture}, 3, 1423462. \doi{10.3389/fhort.2024.1423462}
}
\seealso{\code{\link{agri_save_plot}}, \code{\link{agri_workflow}}}
