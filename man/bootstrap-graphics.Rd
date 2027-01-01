\name{agri_plot_bootstrap}
\alias{agri_plot_bootstrap}
\alias{agri_plot_cld_stability}
\title{Graphics for stored bootstrap results}
\usage{
agri_plot_bootstrap(object, estimands = NULL, language = c("en", "pt"), palette = "okabe_ito", colour = NULL)
agri_plot_cld_stability(object, families = NULL, language = c("en", "pt"), palette = "blues", colour = NULL)
}
\arguments{
\item{object}{A stored agri_bootstrap or agri_cld_stability result, respectively.}
\item{estimands}{Optional vector of one to twelve column identifiers.}
\item{families}{Optional vector of one to twelve comparison family identifiers.}
\item{language}{English or Portuguese labels.}
\item{palette, colour}{Colour choice with safeguards; see \code{\link{agri_palette}}. Sharing frequencies are printed in cells, not encoded by colour alone.}
}
\description{Display the empirical distribution of successful draws or descriptive pairwise sharing frequencies. No new models or statistical tests are computed.}
\details{Select identifiers explicitly when the stored result contains more than twelve targets or families. The original target is indicated by a line in the empirical distribution. Failed replicates are counted in the caption; distributions are conditional on success. A sharing frequency is neither a P value nor a test of equivalence. Grey tiles indicate unavailable frequencies.}
\value{A ggplot object.}
\examples{
# Scenario 1: Poisson coefficients and letter stability. Few replicates
# keep the example fast; such results are preliminary, not confirmatory.
library(agriGLMflow)
set.seed(141)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$y <- rpois(nrow(d), rep(c(4, 7, 11), each = 8))
m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
b <- agri_bootstrap(m, R = 6L, type = "parametric",
                    statistic = "coef", seed = 3L)
z <- agri_bootstrap_cld(m, "trt", R = 6L, seed = 3L)
pdf(NULL)
print(agri_plot_bootstrap(b))
print(agri_plot_cld_stability(z))
dev.off()

# Scenario 2: Gaussian response, Portuguese labels, named palettes
library(agriGLMflow)
set.seed(252)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)))
d$z <- rnorm(nrow(d), rep(c(10, 12, 15), each = 8), 1.4)
m <- agri_model(d, formula = z ~ trt, family = "gaussian", engine = "stats")
b <- agri_bootstrap(m, R = 6L, type = "parametric",
                    statistic = "coef", seed = 5L)
z <- agri_bootstrap_cld(m, "trt", R = 6L, seed = 5L, language = "pt")
pdf(NULL)
print(agri_plot_bootstrap(b, language = "pt", palette = "dark2"))
print(agri_plot_cld_stability(z, language = "pt", palette = "greens"))
dev.off()

# Scenario 3: grouped binomial, explicit estimand and family selection
library(agriGLMflow)
set.seed(363)
d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)), n = 20L)
d$s <- rbinom(nrow(d), d$n, rep(c(0.25, 0.45, 0.65), each = 8))
m <- agri_model(d, formula = cbind(s, n - s) ~ trt,
                family = "binomial", engine = "stats")
b <- agri_bootstrap(m, R = 6L, type = "parametric",
                    statistic = "coef", seed = 7L)
z <- agri_bootstrap_cld(m, "trt", R = 6L, seed = 7L)
pdf(NULL)
print(agri_plot_bootstrap(b, estimands = colnames(b$matrix)[1:2],
                          palette = c("#0072B2", "#D55E00")))
print(agri_plot_cld_stability(z, families = names(z$shared_matrices)[1],
                              palette = "oranges"))
dev.off()
}
\references{
Golzarri-Arroyo, L., Dickinson, S. L., Jamshidi-Naeini, Y., Zoh, R. S., Brown, A. W., Owora, A. H., et al. (2022). Evaluation of the type I error rate when using parametric bootstrap analysis of a cluster randomized controlled trial with binary outcomes and a small number of clusters. \emph{Computer Methods and Programs in Biomedicine}, 215, 106654. \doi{10.1016/j.cmpb.2022.106654}

Morris, T. P., White, I. R., Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. \emph{Statistics in Medicine}, 38, 2074-2102. \doi{10.1002/sim.8086}
}
