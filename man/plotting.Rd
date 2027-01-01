\name{agri_plot}
\alias{agri_plot}
\alias{agri_plot_data}
\alias{agri_plot_fit}
\alias{agri_plot_diagnostics}
\alias{agri_plot_means}
\alias{agri_plot_contrasts}
\alias{agri_plot_regression}
\alias{agri_plot_interaction}
\alias{agri_plot_distribution}
\alias{agri_plot_random}
\alias{agri_plot_family_scan}
\title{Scientific graphics for agriGLMflow analyses}
\description{Creates ggplot2 objects for observed data, fitted values, residual diagnostics, means, contrasts, regressions, interactions, distributions, random effects and family comparisons.}
\details{For supported models, diagnostic panels \code{dharma_qq} and
\code{dharma_fitted} use simulated uniform residuals. Additional arguments
are passed to \code{agri_diagnose()}; simulation failures are reported. The DHARMa panels can also display supported category diagnostics. Use \code{agri_plot_dharma()} to reuse stored simulations. The dispatcher supports bootstrap, cld_stability, forest, probabilities, distributional and dharma using the recorded result. Panels \code{worm} and \code{distribution_parameter} use normalized quantile residuals for supported fixed distributional models. They show descriptive deviations, not parameter-specific hypothesis tests.
The graphical philosophy is to show observed data together with
model estimates and uncertainty whenever the response and model class make
that scientifically meaningful. Bar charts of continuous means are not the
default. \code{agri_plot_means()} and \code{agri_plot_contrasts()} accept
either an \code{agri_model}, from which they compute the means or the
contrasts, or the \code{agri_posthoc} object returned by
\code{agri_means()} and \code{agri_contrasts()}, which already carries the
table and the fitted model. When an \code{agri_posthoc} object is supplied,
\code{specs} may be omitted; \code{agri_plot_means()} then reads the
grouping column from the stored table. The figure step of the integrated
workflow relies on this, because the workflow holds \code{agri_posthoc}
objects.}
\usage{
agri_plot_data(data, response, treatment = NULL,
                           type = c("auto", "points", "boxplot", "violin", "count", "time"),
                           time = NULL, group = NULL, palette = "okabe_ito",
                           colour = NULL, language = c("en", "pt"), ...)
agri_plot_fit(object, palette = "okabe_ito", colour = NULL,
                           language = c("en", "pt"), ...)
agri_plot_diagnostics(object, panel = c("residual_fitted", "qq", "rootogram", "zero", "calibration", "dharma_qq", "dharma_fitted", "worm", "distribution_parameter"), ..., language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
agri_plot_means(object, specs = NULL, palette = "okabe_ito",
                           colour = NULL, language = c("en", "pt"), ...)
agri_plot_contrasts(object, specs = NULL, palette = "okabe_ito",
                           colour = NULL, language = c("en", "pt"), ...)
agri_plot_regression(object, n = 200L, palette = "okabe_ito",
                           colour = NULL, language = c("en", "pt"), ...)
agri_plot_interaction(object, x, trace, palette = "okabe_ito",
                           colour = NULL, language = c("en", "pt"), ...)
agri_plot_distribution(object, palette = "okabe_ito", colour = NULL,
                           language = c("en", "pt"), ...)
agri_plot_random(object, palette = "okabe_ito", colour = NULL,
                           language = c("en", "pt"), ...)
agri_plot_family_scan(object, metric = c("AIC", "BIC"),
                           palette = "okabe_ito", colour = NULL,
                           language = c("en", "pt"), ...)
agri_plot(object,
                      type = c("diagnostics", "fit", "means", "contrasts", "regression",
                               "interaction", "distribution", "random", "family_scan",
                               "rootogram", "zero", "calibration", "factorial", "forest", "probabilities", "distributional", "dharma", "bootstrap", "cld_stability"), ...)
}
\arguments{
  \item{object}{An object of class \code{agri_model},
\code{agri_regression}, \code{agri_family_scan}, or an \code{agri_posthoc}
object for \code{agri_plot_means()} and \code{agri_plot_contrasts()}.}
  \item{data}{A data frame containing the data to plot.}
  \item{response}{A character string or expression specifying the response variable.}
  \item{treatment}{An optional character string or expression specifying the treatment variable.}
  \item{type}{A character string specifying the plot type.}
  \item{time}{An optional character string or expression specifying the time variable.}
  \item{group}{An optional character string or expression specifying the grouping variable.}
  \item{specs}{A character string or formula specifying the variables for
means or contrasts. Required when an \code{agri_model} is supplied; may be
omitted when an \code{agri_posthoc} object is supplied.}
  \item{language}{Language of graphical labels, English or Portuguese.}
\item{palette, colour}{Colour choice with safeguards; see \code{\link{agri_palette}}. Observed and adjusted values differ by shape as well as colour.}
  \item{panel}{A character string specifying the diagnostic panel type.}
  \item{n}{An integer specifying the number of prediction points.}
  \item{x}{A character string or expression specifying the x-axis variable.}
  \item{trace}{A character string or expression specifying the trace variable for interactions.}
  \item{metric}{A character string specifying the metric for family scan plots.}
  \item{...}{Additional arguments passed to methods.}
}
\value{
Every plotting function documented here returns an object of class
\code{ggplot}, which is drawn when it is printed. Creating these objects
requires the \pkg{ggplot2} package. Because the returned value is a
\code{ggplot} object, it can be extended with further \pkg{ggplot2} layers
before it is printed.
}
\examples{
# Scenario 1: Poisson counts, two-factor design, default palette
library(agriGLMflow)
set.seed(101)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 block = factor(1:6))
d$y <- rpois(nrow(d), exp(1.5 + 0.4 * (d$A == "a2") + 0.8 * (d$A == "a3") +
                            0.3 * (d$B == "b2")))
d$dose <- rep(c(0, 50, 100, 150, 200, 250), each = 6)
d$yield <- 20 + 0.3 * d$dose - 0.0006 * d$dose^2 + rnorm(nrow(d), 0, 2)
m <- agri_model(d, formula = y ~ A * B, family = "poisson", engine = "stats")
mixed <- agri_model(d, formula = y ~ A * B + (1 | block),
                    family = "poisson", engine = "glmmTMB")
reg <- agri_regression(d, "yield", "dose", model = "quadratic")
scan <- agri_family_scan(d, "y", candidates = "poisson",
                         formula = y ~ A * B)
pdf(NULL)
print(agri_plot_data(d, "y", treatment = "A", type = "boxplot"))
print(agri_plot_fit(m))
print(agri_plot_diagnostics(m, panel = "zero"))
print(agri_plot_means(m, specs = "A"))
print(agri_plot_contrasts(m, specs = "A"))
print(agri_plot_regression(reg))
print(agri_plot_interaction(m, "A", "B"))
print(agri_plot_distribution(m))
print(agri_plot_random(mixed))
print(agri_plot_family_scan(scan, metric = "AIC"))
print(agri_plot(m, type = "diagnostics", panel = "residual_fitted"))
dev.off()

# Scenario 2: grouped binomial, named palette, Portuguese labels
library(agriGLMflow)
set.seed(202)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 block = factor(1:6))
d$n <- 20L
d$s <- rbinom(nrow(d), d$n, plogis(-0.5 + 0.5 * (d$A == "a2") +
                                     1.0 * (d$A == "a3") + 0.4 * (d$B == "b2")))
d$dose <- rep(c(0, 50, 100, 150, 200, 250), each = 6)
d$count <- rpois(nrow(d), exp(1 + 0.005 * d$dose))
m <- agri_model(d, formula = cbind(s, n - s) ~ A * B,
                family = "binomial", engine = "stats")
mixed <- agri_model(d, formula = cbind(s, n - s) ~ A * B + (1 | block),
                    family = "binomial", engine = "glmmTMB")
reg <- agri_regression(d, "count", "dose", model = "linear",
                       family = "poisson")
scan <- agri_family_scan(d, agri_response(d, "s", denominator = "n"),
                         candidates = "binomial",
                         formula = cbind(s, n - s) ~ A * B)
pdf(NULL)
print(agri_plot_data(d, "s", treatment = "A", type = "violin",
                     palette = "dark2", language = "pt"))
print(agri_plot_fit(m, palette = "dark2", language = "pt"))
print(agri_plot_diagnostics(m, panel = "calibration",
                            palette = "dark2", language = "pt"))
print(agri_plot_means(agri_means(m, specs = ~ A),
                      palette = "dark2", language = "pt"))
print(agri_plot_contrasts(agri_contrasts(m, specs = ~ A),
                          palette = "dark2", language = "pt"))
print(agri_plot_regression(reg, palette = "dark2", language = "pt"))
print(agri_plot_interaction(m, "A", "B", palette = "dark2", language = "pt"))
print(agri_plot_distribution(m, palette = "dark2", language = "pt"))
print(agri_plot_random(mixed, palette = "dark2", language = "pt"))
print(agri_plot_family_scan(scan, metric = "BIC",
                            palette = "dark2", language = "pt"))
print(agri_plot(m, type = "contrasts", specs = "A",
                palette = "dark2", language = "pt"))
dev.off()

# Scenario 3: Gaussian response, user palette, time series of raw data
library(agriGLMflow)
set.seed(303)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 block = factor(1:6))
d$z <- rnorm(nrow(d), 10 + 1.5 * (d$A == "a2") + 3 * (d$A == "a3") +
               1 * (d$B == "b2") + rep(rnorm(6, 0, 0.8), each = 6), 1.2)
d$week <- rep(1:6, each = 6)
d$dose <- rep(c(0, 50, 100, 150, 200, 250), each = 6)
d$yield <- 5 + 30 * (1 - exp(-0.01 * d$dose)) + rnorm(nrow(d), 0, 1.5)
pal <- c("#0072B2", "#D55E00", "#009E73")
m <- agri_model(d, formula = z ~ A * B, family = "gaussian", engine = "stats")
mixed <- agri_model(d, formula = z ~ A * B + (1 | block),
                    family = "gaussian", engine = "lme4")
reg <- agri_regression(d, "yield", "dose", model = "mitscherlich")
scan <- agri_family_scan(d, "z",
                         candidates = c("gaussian", "Gamma"),
                         formula = z ~ A * B)
pdf(NULL)
print(agri_plot_data(d, "z", type = "time", time = "week", group = "B",
                     palette = pal))
print(agri_plot_fit(m, palette = pal))
print(agri_plot_diagnostics(m, panel = "qq", palette = pal))
print(agri_plot_means(m, specs = "A", palette = pal))
print(agri_plot_contrasts(m, specs = "B", palette = pal))
print(agri_plot_regression(reg, palette = pal))
print(agri_plot_interaction(m, "A", "B", palette = pal))
print(agri_plot_distribution(m, palette = pal))
print(agri_plot_random(mixed, palette = pal))
print(agri_plot_family_scan(scan, metric = "BIC", palette = pal))
print(agri_plot(m, type = "means", specs = "B", palette = pal))
dev.off()
}
\references{
Moral, R. A., Hinde, J., Demetrio, C. G. B. (2017). Half-Normal Plots and Overdispersed Models in R: The hnp Package. \emph{Journal of Statistical Software}, 81, 1-23. \doi{10.18637/jss.v081.i10}

Ludecke, D., Ben-Shachar, M. S., Patil, I., Waggoner, P., Makowski, D. (2021). performance: An R Package for Assessment, Comparison and Testing of Statistical Models. \emph{Journal of Open Source Software}, 6, 3139. \doi{10.21105/joss.03139}
}
