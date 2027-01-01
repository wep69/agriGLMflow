\name{agri_plot_factorial}
\alias{agri_plot_factorial}
\alias{agri_theme}
\alias{agri_palette}
\alias{agri_save_plot}
\title{Publication graphics for explicit factorial comparisons}
\description{Builds factorial displays of estimated responses, pointwise confidence intervals, and compact letters using explicitly requested comparisons. Supplies a publication theme, discrete palette and file export.}
\usage{
agri_theme(base_size = 11, base_family = "")
agri_palette(n = 8L, palette = "okabe_ito", colour = NULL,
  type = c("discrete", "sequential", "diverging"))
agri_plot_factorial(object, factors, focal = factors,
  style = c("points", "bars", "boxplot", "violin"),
  show_data = TRUE, language = c("en", "pt"), seed = 123L,
  palette = "okabe_ito", colour = NULL, ...)
agri_save_plot(plot, path, width = 18, height = 16,
  dpi = 600, overwrite = FALSE, alt_text = NULL)
}
\arguments{
\item{object}{An admissible fitted agri_model.}
\item{factors}{Ordered vector of one to three treatment factors.}
\item{focal}{Subset of factors whose simple effects are requested.}
\item{style}{Points, bars, boxplots or violins. Distribution layers summarize observed data, not model uncertainty.}
\item{show_data}{Include observed responses from fitted rows. Must be false for unsupported overlays, such as offsets or a zero-inflated conditional mean.}
\item{language}{Language of explanatory labels. Factor and level names are not translated.}
\item{seed}{Nonnegative integer for horizontal jitter.}
\item{...}{Arguments forwarded to \code{agri_factorial_cld()}; the response scale is fixed.}
\item{base_size}{Base font size in points.}
\item{base_family}{Font family available on the graphics device.}
\item{n}{Number of palette colours.}
\item{palette}{Named palette (okabe_ito, dark2, set2, viridis, cividis, plasma, blues, greens, oranges, blue_white_vermillion, rdbu, brbg) or a vector of colours; short palettes are refused, never recycled.}
\item{colour}{Single colour name or hex code for single-series graphics; refused for multiple categories.}
\item{type}{Discrete, sequential (monotonic luminance checked) or diverging (near-white centre, symmetric luminance).}
\item{alt_text}{Alternative text written to a .alt.txt sidecar; defaults to the plot's recorded alt text.}
\item{plot}{Explicit ggplot object.}
\item{path}{File path in an existing directory ending in pdf, svg, png, tif or tiff.}
\item{width,height}{Physical dimensions in centimetres.}
\item{dpi}{Raster resolution. Not applicable to vector devices.}
\item{overwrite}{Whether an existing file may be replaced.}
}
\details{The first factor defines the x axis, the second defines columns or wrapped panels, and the third defines rows. Letters are shown in factor order, above the upper confidence bound and observed values, with additional annotation space. Very long symbols or crowded panels may require larger output dimensions. Missing or non-estimable cells do not receive estimated points or letters. Intervals are pointwise; letters are computed from adjusted pairwise tests on the backend reference-grid scale. Shared letters do not establish equivalence. For grouped binomial responses the observed overlay is the proportion of successes in the fitted row. Raw data are descriptive and may differ from adjusted reference-grid means. No omnibus test triggers comparisons. PDF export requires Cairo; SVG export requires svglite. Font coverage and output appearance must be reviewed locally.}
\value{The factorial function returns a ggplot with the original inferential table attached as \code{agri_graphics_table}. The theme function returns a ggplot2 theme, the palette function a character vector, and the save function invisibly returns the normalized output path.}
\examples{
# Scenario 1: Poisson two-factor points, default palette, PNG export
library(agriGLMflow)
set.seed(121)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 rep = 1:8)
d$y <- rpois(nrow(d), exp(1.5 + 0.4 * (d$A == "a2") + 0.8 * (d$A == "a3") +
                            0.3 * (d$B == "b2")))
m <- agri_model(d, formula = y ~ A * B, family = "poisson", engine = "stats")
agri_palette(4)
p <- agri_plot_factorial(m, c("A", "B"), style = "points") + agri_theme()
pdf(NULL)
print(p)
dev.off()
path <- tempfile(fileext = ".png")
agri_save_plot(p, path, width = 12, height = 10, dpi = 96)
file.exists(path)
unlink(c(path, paste0(path, ".alt.txt")))

# Scenario 2: grouped-binomial bars in Portuguese, sequential palette,
# larger theme and PDF export
library(agriGLMflow)
set.seed(232)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 rep = 1:8)
d$n <- 30L
d$s <- rbinom(nrow(d), d$n, plogis(-0.5 + 0.6 * (d$A == "a2") +
                                     1.2 * (d$A == "a3") + 0.4 * (d$B == "b2")))
m <- agri_model(d, formula = cbind(s, n - s) ~ A * B,
                family = "binomial", engine = "stats")
agri_palette(5, palette = "blues", type = "sequential")
p <- agri_plot_factorial(m, c("A", "B"), style = "bars", language = "pt",
                         palette = "dark2", seed = 9L) +
  agri_theme(base_size = 13)
pdf(NULL)
print(p)
dev.off()
path <- tempfile(fileext = ".pdf")
agri_save_plot(p, path, width = 14, height = 11,
               alt_text = "Factorial binomial means with compact letters.")
file.exists(path)
unlink(c(path, paste0(path, ".alt.txt")))

# Scenario 3: Gaussian single factor, violin with observed data, user
# palette plus diverging and single-colour choices, SVG export
library(agriGLMflow)
set.seed(343)
d <- data.frame(trt = factor(rep(c("control", "low", "high"), each = 15)))
d$z <- rnorm(nrow(d), rep(c(10, 12, 15), each = 15), 1.4)
m <- agri_model(d, formula = z ~ trt, family = "gaussian", engine = "stats")
pal <- c("#0072B2", "#D55E00", "#009E73")
agri_palette(3, palette = pal)
agri_palette(5, palette = "blue_white_vermillion", type = "diverging")
agri_palette(1, colour = "#123456")
p <- agri_plot_factorial(m, "trt", style = "violin", palette = pal,
                         seed = 4L) + agri_theme(base_size = 10)
pdf(NULL)
print(p)
dev.off()
path <- tempfile(fileext = ".svg")
agri_save_plot(p, path, width = 12, height = 10)
file.exists(path)
unlink(c(path, paste0(path, ".alt.txt")))
}
\references{
Madden, L. V., Ojiambo, P. S. (2024). The value of generalized linear mixed models for data analysis in the plant sciences. \emph{Frontiers in Horticulture}, 3, 1423462. \doi{10.3389/fhort.2024.1423462}
}
\seealso{\code{\link{agri_factorial_cld}}, \code{\link{agri_plot}}}
