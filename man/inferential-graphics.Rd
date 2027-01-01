\name{agri_plot_forest}
\alias{agri_plot_forest}
\alias{agri_plot_probabilities}
\alias{agri_plot_distributional}
\alias{agri_plot_dharma}
\title{Graphics of recorded inferential and diagnostic results}
\description{Plots existing estimates, intervals and simulated residuals without new model fits or hypothesis tests.}
\usage{
agri_plot_forest(result, language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
agri_plot_probabilities(result, specs, style = c("facets", "stacked"),
  language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
agri_plot_distributional(result, x, by = NULL,
  style = c("points", "curves"), language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
agri_plot_dharma(result, panel = c("qq", "fitted"),
  language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
}
\arguments{
\item{result}{For forest and probability graphics, a recorded agri_posthoc result; for distributional graphics, a table returned by \code{agri_distribution_predict()}; for DHARMa graphics, an agri_diagnostics result obtained with simulation enabled.}
\item{specs}{Name of the treatment column in the VGAM category means table.}
\item{style}{For probabilities, faceted points or stacked shares. For distributional predictions, points or curves.}
\item{x}{Predictor name in the recorded prediction grid.}
\item{by}{Optional grouping predictors in that grid, used for facets.}
\item{panel}{Uniform QQ or scaled residuals against fitted values.}
\item{language}{Language of the graphical labels, English or Portuguese. Recorded backend metadata remain verbatim.}
\item{palette, colour}{Colour choice with safeguards; see \code{\link{agri_palette}}. Categories are also encoded by shape, linetype, labels or facets, never by colour alone.}
}
\details{Forest graphics retain the recorded estimate scale and use a null line at zero for additive contrasts and one for ratios or odds ratios. Ratios use a logarithmic axis; nonstandard nulls and incomplete planned families are rejected. Interval and test adjustments are distinct. Legacy interval adjustment may be unrecorded. Strata are identified from the inference metadata. No P values or intervals are recomputed.
Category plots require a complete simplex. Facets show available pointwise intervals; stacks display only point estimates and support at most eight categories. No letters are used. Components are expected shares, not necessarily probabilities for individual observations.
Distribution parameters occupy separate panels with their own scales. Mu need not be the response mean. Curves require numeric x, at least two x values per group and a controlled grid with unique coordinates and all other varying columns explicitly grouped. Centiles describe the conditional response distribution; displayed confidence intervals, when supplied by the prediction routine, describe pointwise estimation uncertainty, not prediction bands. No uncertainty is invented for unavailable parameters.
DHARMa graphics reuse stored simulations and preserve the simulation settings in metadata. Nominal category panels share simulated categorical draws and are not independent. Invalid or missing residual panels are rejected. Diagnostics are exploratory and do not select models.}
\value{A ggplot object with attributes \code{agri_graphics_table} and \code{agri_graphics_inference}. The table is the recorded result, or the plotted diagnostic rows for DHARMa.}
\examples{
# Scenario 1: Poisson contrasts on the link scale, category facets,
# distributional centile curves and a DHARMa QQ panel
library(agriGLMflow)
set.seed(111)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 rep = 1:8)
d$y <- rpois(nrow(d), exp(1.4 + 0.4 * (d$A == "a2") + 0.8 * (d$A == "a3") +
                            0.3 * (d$B == "b2")))
m <- agri_model(d, formula = y ~ A * B, family = "poisson", engine = "stats")
forest <- agri_simultaneous_contrasts(m, "A", by = "B", adjust = "holm",
                                      scale = "link")
dc <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 90)),
                 y = factor(c(rep(c("x", "y", "z"), c(40, 30, 20)),
                              rep(c("x", "y", "z"), c(20, 35, 35)),
                              rep(c("x", "y", "z"), c(30, 30, 30)))))
probs <- agri_means(agri_multinomial(dc, y ~ trt), "trt")
dg <- data.frame(dose = rep(1:5, each = 30))
dg$y <- rgamma(nrow(dg), shape = 8, scale = dg$dose / 4)
g <- agri_gamlss(data = dg, formula = y ~ dose, family = "gamlss_GA")
tab <- agri_distribution_predict(g, newdata = data.frame(dose = 1:5),
                                 type = "quantile", probs = c(0.1, 0.5, 0.9))
diag <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 7L)
pdf(NULL)
print(agri_plot_forest(forest))
print(agri_plot_probabilities(probs, "trt", style = "facets"))
print(agri_plot_distributional(tab, "dose", style = "curves"))
print(agri_plot_dharma(diag, panel = "qq"))
dev.off()

# Scenario 2: response-scale ratios, stacked shares, distribution
# parameters as points, DHARMa fitted panel, Portuguese labels
library(agriGLMflow)
set.seed(222)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 rep = 1:8)
d$y <- rpois(nrow(d), exp(1.2 + 0.6 * (d$A == "a2") + 1.1 * (d$A == "a3")))
m <- agri_model(d, formula = y ~ A + B, family = "poisson", engine = "stats")
forest <- agri_simultaneous_contrasts(m, "A", adjust = "bonferroni",
                                      scale = "response")
dc <- data.frame(trt = factor(rep(c("A", "B"), each = 90)),
                 y = factor(c(rep(c("low", "mid", "high"), c(50, 25, 15)),
                              rep(c("low", "mid", "high"), c(15, 30, 45)))))
probs <- agri_means(agri_multinomial(dc, y ~ trt), "trt")
dg <- data.frame(dose = rep(1:5, each = 30))
dg$y <- rgamma(nrow(dg), shape = 6, scale = dg$dose / 3)
g <- agri_gamlss(data = dg, formula = y ~ dose, family = "gamlss_GA",
                 sigma = ~ dose)
tab <- agri_distribution_predict(g, newdata = data.frame(dose = 1:5),
                                 type = "parameter")
diag <- agri_diagnose(m, simulate = TRUE, nsim = 50L, seed = 8L)
pdf(NULL)
print(agri_plot_forest(forest, language = "pt", palette = "dark2"))
print(agri_plot_probabilities(probs, "trt", style = "stacked",
                              language = "pt", palette = "dark2"))
print(agri_plot_distributional(tab, "dose", style = "points",
                               language = "pt", palette = "dark2"))
print(agri_plot_dharma(diag, panel = "fitted",
                       language = "pt", palette = "dark2"))
dev.off()

# Scenario 3: grouped-binomial odds ratios, user palette, cumulative
# probabilities as points and DHARMa diagnostics of a Gaussian model
library(agriGLMflow)
set.seed(333)
d <- expand.grid(A = factor(c("a1", "a2", "a3")), B = factor(c("b1", "b2")),
                 rep = 1:8)
d$n <- 30L
d$s <- rbinom(nrow(d), d$n, plogis(-0.6 + 0.7 * (d$A == "a2") +
                                     1.3 * (d$A == "a3") + 0.4 * (d$B == "b2")))
d$z <- rnorm(nrow(d), 10 + 2 * (d$A == "a3"), 1.3)
m <- agri_model(d, formula = cbind(s, n - s) ~ A * B,
                family = "binomial", engine = "stats")
forest <- agri_simultaneous_contrasts(m, "A", by = "B", adjust = "holm",
                                      scale = "response")
dc <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 120)),
                 y = factor(c(rep(c("none", "mild", "severe"), c(70, 35, 15)),
                              rep(c("none", "mild", "severe"), c(45, 45, 30)),
                              rep(c("none", "mild", "severe"), c(25, 40, 55)))))
probs <- agri_means(agri_multinomial(dc, y ~ trt), "trt")
dg <- data.frame(dose = rep(1:5, each = 30))
dg$y <- rgamma(nrow(dg), shape = 10, scale = dg$dose / 5)
g <- agri_gamlss(data = dg, formula = y ~ dose, family = "gamlss_GA")
tab <- agri_distribution_predict(g, newdata = data.frame(dose = 1:5),
                                 type = "cdf", threshold = c(0.5, 1))
mg <- agri_model(d, formula = z ~ A * B, family = "gaussian", engine = "stats")
diag <- agri_diagnose(mg, simulate = TRUE, nsim = 50L, seed = 9L)
pal <- c("#0072B2", "#D55E00", "#009E73")
pdf(NULL)
print(agri_plot_forest(forest, palette = pal))
print(agri_plot_probabilities(probs, "trt", style = "facets", palette = pal))
print(agri_plot_distributional(tab, "dose", style = "points", palette = pal))
print(agri_plot_dharma(diag, panel = "qq", palette = pal))
dev.off()
}
\references{
Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}

Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_simultaneous_contrasts}}, \code{\link{agri_distribution_predict}}, \code{\link{agri_diagnose}}, \code{\link{agri_save_plot}}}
