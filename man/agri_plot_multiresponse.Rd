\name{agri_plot_multiresponse}
\alias{agri_plot_multiresponse}
\title{Plot recorded inference for multiple responses}
\usage{
agri_plot_multiresponse(object, type = c("significance", "forest"),
  adjustment = NULL, language = c("en", "pt"),
  palette = "okabe_ito", colour = NULL)
}
\arguments{
\item{object}{Recorded agri_multiresponse object.}
\item{type}{Significance map or response-specific forest plots.}
\item{adjustment}{Recorded across-response adjustment, required for the map unless stored in the batch.}
\item{language}{Language of display.}
\item{palette, colour}{Colour choice with safeguards; see \code{\link{agri_palette}}.}
}
\description{Displays recorded decisions, or builds separate forest plots for complete explicit contrast families. No new model tests are performed.}
\details{The map checks the deterministic adjustment against the batch. Unavailable decisions are distinct from non-rejection. Blank tiles denote unplanned response-hypothesis combinations. Forest plots retain original within-response intervals and axes, without applying across-response adjustment to intervals.}
\value{A ggplot for significance, or a list of plots and availability ledger for forest.}
\examples{
# Scenario 1: Poisson count plus grouped binomial, BY adjustment
library(agriGLMflow)
set.seed(151)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)), n = 12L)
d$y <- rpois(nrow(d), rep(c(4, 6, 9), each = 8))
d$s <- rbinom(nrow(d), d$n, rep(c(0.3, 0.45, 0.65), each = 8))
w <- agri_multiresponse(
  d, c("y", "s"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       s = list(family = "binomial", denominator = "n")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR"),
                       factorial_args = list(factors = "trt", adjust = "holm"),
                       contrast_args = list(focal = "trt", method = "pairwise",
                                            adjust = "holm")))
h <- setNames(lapply(c("y", "s"), function(nm)
  list(response = nm, source = "anova",
       keys = c(source = "trt", component = "conditional"))), c("H1", "H2"))
a <- agri_adjust_responses(w, h, adjust = "BY")
pdf(NULL)
print(agri_plot_multiresponse(w, type = "significance", adjustment = a))
forests <- agri_plot_multiresponse(w, type = "forest")
print(forests$plots$y)
print(forests$plots$s)
dev.off()
forests$ledger

# Scenario 2: Gaussian plus Poisson responses, Holm adjustment,
# Portuguese labels and a named palette
library(agriGLMflow)
set.seed(262)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- rpois(nrow(d), rep(c(5, 8, 12), each = 8))
d$z <- rnorm(nrow(d), rep(c(10, 12, 15), each = 8), 1.4)
w <- agri_multiresponse(
  d, c("y", "z"), treatment = "trt",
  response_args = list(y = list(family = "poisson"),
                       z = list(family = "gaussian")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR"),
                       factorial_args = list(factors = "trt", adjust = "holm"),
                       contrast_args = list(focal = "trt", method = "pairwise",
                                            adjust = "holm")))
h <- setNames(lapply(c("y", "z"), function(nm)
  list(response = nm, source = "anova",
       keys = c(source = "trt", component = "conditional"))), c("H1", "H2"))
a <- agri_adjust_responses(w, h, adjust = "holm")
pdf(NULL)
print(agri_plot_multiresponse(w, type = "significance", adjustment = a,
                              language = "pt", palette = "dark2"))
forests <- agri_plot_multiresponse(w, type = "forest",
                                   language = "pt", palette = "dark2")
print(forests$plots$y)
print(forests$plots$z)
dev.off()
forests$ledger

# Scenario 3: two counts with different means, Bonferroni adjustment, user palette
library(agriGLMflow)
set.seed(373)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$insects <- rpois(nrow(d), rep(c(12, 8, 5), each = 8))
d$lesions <- rpois(nrow(d), rep(c(3, 6, 10), each = 8))
w <- agri_multiresponse(
  d, c("insects", "lesions"), treatment = "trt",
  response_args = list(insects = list(family = "poisson"),
                       lesions = list(family = "poisson")),
  workflow_args = list(posthoc = FALSE,
                       anova_args = list(type = "I", test = "LR"),
                       factorial_args = list(factors = "trt", adjust = "holm"),
                       contrast_args = list(focal = "trt", method = "pairwise",
                                            adjust = "holm")))
h <- setNames(lapply(c("insects", "lesions"), function(nm)
  list(response = nm, source = "anova",
       keys = c(source = "trt", component = "conditional"))), c("H1", "H2"))
a <- agri_adjust_responses(w, h, adjust = "bonferroni")
pal <- c("#0072B2", "#D55E00", "#009E73")
pdf(NULL)
print(agri_plot_multiresponse(w, type = "significance", adjustment = a,
                              palette = pal))
forests <- agri_plot_multiresponse(w, type = "forest", palette = pal)
print(forests$plots$insects)
print(forests$plots$lesions)
dev.off()
forests$ledger
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}
}
\seealso{\code{\link{agri_plot_forest}}, \code{\link{agri_adjust_responses}}}
