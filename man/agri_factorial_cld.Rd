\name{agri_factorial_cld}
\alias{agri_factorial_cld}
\title{Compact letters for factorial simple effects}
\usage{
agri_factorial_cld(object, factors, focal = factors, adjust = "tukey",
  alpha = 0.05, scale = c("response", "link"), level = 0.95,
  language = c("en", "pt"), ..., scope = c("family", "global"))
}
\arguments{
\item{object}{A numerically admissible fitted agri_model.}
\item{factors}{Ordered character vector of one to three categorical treatment factors.}
\item{focal}{Nonempty subset of factors to compare. Default compares all specified factors.}
\item{adjust}{One of tukey, holm, bonferroni, sidak, none, BH or BY. Applied according to scope.}
\item{alpha}{Significance threshold, strictly between zero and one.}
\item{scale}{Display scale. Tests remain on the backend reference-grid scale.}
\item{level}{Pointwise confidence level for means, separate from alpha.}
\item{language}{Language for interpretation notes, en or pt.}
\item{scope}{Within-family adjustment (default), or joint adjustment of all explicitly requested pairwise tests. Global scope accepts holm, bonferroni, BH and BY only.}
\item{...}{Named reference-grid options: at (non-treatment covariates only), weights, cov.reduce, offset, lmer.df, pbkrtest.limit and lmerTest.limit. No regridding or hypothesis overrides.}
}
\description{Constructs separate compact displays of complete pairwise tests for each explicitly requested factor within the combinations of the other specified factors.}
\details{The first, second and third factors use lowercase, uppercase and Greek letters, respectively. Letters in different families are not comparable. The largest displayed estimate is ordered first within each family. Legend (Piepho, 2018): means that do not share a letter differ significantly (adjusted pairwise tests); means sharing a letter were not detected as different, which does not prove equivalence -- equivalence requires TOST with a declared agronomic margin. The exact legend travels in the inference contract (letter_legend/notes) with alpha and adjustment. The procedure uses two-sided equality tests, not overlap of mean confidence intervals. No omnibus significance test automatically determines the decomposition.

The reference grid uses equal weights unless explicitly specified. Cell counts are computed from the fitted model frame, excluding zero-weight rows where prior weights are exposed. All declared levels must be present in the reference grid. If a cell is empty or not estimable, the entire affected family is withheld; the global admissibility gate may block the complete model before constructing the grid. Unbalanced counts trigger a warning. The initial adapter supports scalar stats, brglm2, glmmTMB, lme4 and betareg fits that provide a compatible emmeans grid. For glmmTMB the conditional component is used, not the unconditional zero-inflated mean. Mixed-model reference predictions are not certified as integrated over random effects. Ordinal, VGAM, GLMMadaptive, GAMLSS and gamlss2 letters are blocked pending appropriate estimand-specific validation.

By default adjustments apply within families. Global scope applies one adjustment to raw P values across all planned pairs for this response, retaining raw P and withholding all adjusted tests and letters if any planned family fails. No adjustment across responses. For declared split-plot and split-split designs all treatment factors must be included; use focal to select comparisons. The fitted row identifiers and declared random and fixed blocking terms are checked. Distinct parent tuples count recorded blocks and plots, not independent residual degrees of freedom. No model refit or omnibus P-based selection is performed. BH and BY control FDR under their respective assumptions; they do not provide a familywise guarantee. Tukey is restricted to full pairwise families. The backend must report the requested adjustment. Mean intervals are pointwise. All numerical validation is pending. The planned-pair ledger contains one row per planned comparison. In blocked families, unadjusted P values for observed-cell contrasts may be retained in a separate exploratory column when the backend reports finite valid results. They do not support confirmatory conclusions or partial letters. P values for empty-cell pairs are suppressed even if extrapolation is algebraically possible. No model admissibility gate is bypassed. Ties in estimates use declared factor order. Multi-character group symbols are delimited by a vertical bar and their logical membership matrices are retained; never split group strings into individual characters.}
\value{Data frame with estimates, SE and pointwise intervals, \code{.cell_n}, \code{.cell_status}, separate \code{.cld_lower}, \code{.cld_upper} and \code{.cld_greek} columns as applicable, and combined \code{.cld}. Uncomputed letters are NA. Attributes \code{agri_cld_families}, \code{agri_cld_tests}, \code{agri_cld_alphabets}, \code{agri_inference}, \code{agri_cld_pair_ledger}, \code{agri_cld_membership} and \code{agri_audit} preserve family scope, comparisons, failures and provenance.}
\examples{
# Scenario 1: three-factor Poisson experiment; lowercase, uppercase and
# Greek letters compare the first, second and third factors within the
# levels of the remaining factors (Holm adjustment per family).
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(151)
  d <- expand.grid(cultivar = factor(c("A", "B")),
                   nitrogen = factor(c("low", "high")),
                   density = factor(c("sparse", "dense")), rep = 1:10)
  d$pods <- rpois(nrow(d), exp(2.6 + 0.45 * (d$cultivar == "B") +
                                 0.55 * (d$nitrogen == "high") -
                                 0.3 * (d$density == "dense") +
                                 0.35 * (d$cultivar == "B") *
                                   (d$nitrogen == "high")))
  m <- agri_model(d, formula = pods ~ cultivar * nitrogen * density,
                  family = "poisson", engine = "stats")
  tab <- agri_factorial_cld(m, factors = c("cultivar", "nitrogen", "density"),
                            adjust = "holm")
  print(tab[, c("cultivar", "nitrogen", "density", ".cld")])
}

# Scenario 2: grouped binomial germination, letters only for the focal
# priming factor within each temperature (uppercase alphabet), with the
# fitted denominator preserved on the response scale.
if (requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(262)
  d <- expand.grid(temp = factor(c("20C", "30C")),
                   priming = factor(c("none", "hydro", "osmo")), rep = 1:10)
  eta <- -0.7 + 0.8 * (d$priming == "hydro") + 1.4 * (d$priming == "osmo") -
    0.6 * (d$temp == "30C") +
    0.7 * (d$priming == "osmo") * (d$temp == "30C")
  d$sown <- 50L
  d$germinated <- rbinom(nrow(d), size = d$sown, prob = plogis(eta))
  m <- agri_model(d, response = "germinated", denominator = "sown",
                  formula = cbind(germinated, sown - germinated) ~
                    temp * priming,
                  family = "binomial", engine = "stats")
  tab <- agri_factorial_cld(m, factors = c("temp", "priming"),
                            focal = "priming", adjust = "tukey")
  print(tab[, c("temp", "priming", "prob", ".cld")])
}

# Scenario 3: Gaussian linear mixed model in randomized complete blocks
# (glmmTMB); global Holm adjustment across both focal factors and
# Portuguese interpretation notes.
if (requireNamespace("glmmTMB", quietly = TRUE) &&
    requireNamespace("emmeans", quietly = TRUE) &&
    requireNamespace("multcompView", quietly = TRUE)) {
  library(agriGLMflow)
  set.seed(373)
  d <- expand.grid(block = factor(1:10),
                   genotype = factor(c("G1", "G2", "G3")),
                   irrigation = factor(c("rainfed", "drip")))
  d$yield <- 3100 + 380 * (d$genotype == "G2") + 720 * (d$genotype == "G3") +
    880 * (d$irrigation == "drip") +
    420 * (d$genotype == "G3") * (d$irrigation == "drip") +
    rnorm(10, sd = 170)[d$block] + rnorm(nrow(d), sd = 210)
  m <- agri_model(d, formula = yield ~ genotype * irrigation + (1 | block),
                  family = "gaussian", engine = "glmmTMB")
  tab <- agri_factorial_cld(m, factors = c("genotype", "irrigation"),
                            adjust = "holm", scope = "global",
                            language = "pt")
  print(tab[, c("genotype", "irrigation", ".cld_lower", ".cld_upper", ".cld")])
}
}
\references{
Hothorn, T., Bretz, F., Westfall, P. (2008). Simultaneous inference in general parametric models. \emph{Biometrical Journal}, 50, 346-363. \doi{10.1002/bimj.200810425}

Lenth, R. V. (2016). Least-Squares Means: The R Package lsmeans. \emph{Journal of Statistical Software}, 69, 1-33. \doi{10.18637/jss.v069.i01}
}
\seealso{\code{agri_cld()}, \code{agri_means()}, \code{agri_anova()}}
