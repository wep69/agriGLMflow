\name{tidy}
\alias{tidy}
\alias{glance}
\alias{tidy.agri_model}
\alias{tidy.agri_posthoc}
\alias{glance.agri_model}
\alias{glance.agri_posthoc}
\alias{agri_plot_info}
\title{Tidy, glance and plot provenance}
\usage{
tidy(x, ...)
glance(x, ...)
\method{tidy}{agri_model}(x, conf.level = 0.95, ...)
\method{tidy}{agri_posthoc}(x, ...)
\method{glance}{agri_model}(x, ...)
\method{glance}{agri_posthoc}(x, ...)
agri_plot_info(plot)
}
\arguments{
\item{x}{An agri_model or agri_posthoc object.}
\item{conf.level}{Confidence level for Wald coefficient intervals.}
\item{plot}{A ggplot produced by agriGLMflow.}
\item{...}{Unused; refused if supplied.}
}
\description{
\code{tidy()} returns coefficients (link scale, Wald intervals labelled in
the \code{uncertainty} attribute) for models, and the recorded table with
standardised column names (estimate, std.error, conf.low, conf.high) for
posthoc results, without recalculation. \code{glance()} returns a one-row
summary. \code{agri_plot_info()} returns recorded plot provenance: kind,
alternative text, palette, colour choice, colours and caption.
}
\value{A data frame, or for \code{agri_plot_info()} a list.}
\examples{
# Scenario 1: Poisson model and estimated means
library(agriGLMflow)
set.seed(171)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- rpois(nrow(d), rep(c(4, 7, 11), each = 8))
m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
ph <- agri_means(m, specs = ~ trt)
tidy(m)
glance(m)
tidy(ph)
glance(ph)
agri_plot_info(agri_plot_means(ph))

# Scenario 2: grouped binomial, contrasts, narrower Wald intervals and
# provenance of a forest plot
library(agriGLMflow)
set.seed(282)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)), n = 20L)
d$s <- rbinom(nrow(d), d$n, rep(c(0.25, 0.45, 0.65), each = 8))
m <- agri_model(d, formula = cbind(s, n - s) ~ trt,
                family = "binomial", engine = "stats")
ph <- agri_contrasts(m, specs = ~ trt)
tidy(m, conf.level = 0.90)
glance(m)
tidy(ph)
glance(ph)
agri_plot_info(agri_plot_forest(ph, palette = "viridis"))

# Scenario 3: Gaussian model, single-colour means plot in Portuguese
library(agriGLMflow)
set.seed(393)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$z <- rnorm(nrow(d), rep(c(10, 12, 15), each = 8), 1.4)
m <- agri_model(d, formula = z ~ trt, family = "gaussian", engine = "stats")
ph <- agri_means(m, specs = ~ trt)
tidy(m)
glance(m)
tidy(ph)
glance(ph)
info <- agri_plot_info(agri_plot_means(ph, colour = "red", language = "pt"))
info$kind
info$colour_choice
info$alt_text
}
\references{
Arel-Bundock, V., Greifer, N., Heiss, A. (2024). How to Interpret Statistical Models Using marginaleffects for R and Python. \emph{Journal of Statistical Software}, 111, 1-32. \doi{10.18637/jss.v111.i09}

Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{\link{agri_palette}}, \code{\link{agri_means}}, \code{\link{agri_contrasts}}}
