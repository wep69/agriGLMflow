\name{agri_model}
\alias{agri_model}
\alias{agri_glm}
\alias{agri_glmm}
\alias{agri_gamlss}
\alias{agri_vglm}
\alias{agri_multinomial}
\alias{agri_composition}
\alias{agri_censored}
\alias{agri_ordinal}
\alias{agri_check_parallel}
\alias{agri_refit}
\alias{agri_sensitivity}
\title{Fit generalized, mixed, distributional, vector and ordinal models}
\usage{
agri_model(data = NULL, response = NULL, denominator = NULL, design = NULL,
  formula = NULL, family = "auto", engine = "auto", link = NULL,
  ziformula = NULL, dispformula = NULL, family_args = list(),
  engine_args = list(), additive = FALSE, ...)
agri_glm(..., family = "gaussian", engine = "stats")
agri_glmm(..., family = "nbinom2", engine = "glmmTMB")
agri_gamlss(..., family = "gamlss_GA", sigma = NULL,
  nu = NULL, tau = NULL, engine_args = list(), engine = "gamlss")
agri_vglm(..., family, additive = FALSE)
agri_multinomial(data, formula, ref_level = NULL,
  parallel = FALSE, additive = FALSE, engine_args = list())
agri_composition(data, formula,
  family = c("dirichlet", "dirmultinomial"),
  additive = FALSE, family_args = list(),
  engine_args = list())
agri_censored(data, formula,
  family = c("normal", "poisson"),
  family_args = list(), engine_args = list(),
  status = NULL, left = NULL, right = NULL,
  lower = NULL, upper = NULL)
agri_check_parallel(object, refit_nonparallel = TRUE)
agri_ordinal(data, formula, design = NULL,
  model = c("auto", "cumulative", "partial_proportional",
    "adjacent", "continuation", "stopping"),
  link = "logit", parallel = NULL, family_args = list(), ...)
agri_refit(object, family = object$family_spec \%||\% object$family,
  engine = object$engine, formula = object$formula, data = object$data, ...)
agri_sensitivity(object, families = NULL, deep = FALSE, ...)
}
\description{Unified model-fitting interface that routes a design-compatible statistical problem to a registered engine.}
\details{Censored families (\code{agri_censored()}, or
\code{family = "vgam_cens_normal"}/\code{"vgam_cens_poisson"} in
\code{agri_model()}) require an explicit censoring declaration through
\code{status}, \code{left}, \code{right}, \code{lower} or \code{upper}
(each a column name, a scalar, or a row-aligned vector), migrated through
\code{family_args} (for example \code{family_args = list(upper = 12)}), or
through \code{engine_args$extra$leftcensored}/\code{rightcensored} for the
normal family. Without a declaration the fit is refused rather than
silently treating recorded values as exact observations. The resolved
declaration, exact/left/right/interval counts and semantics are recorded
in the \code{censoring} component and in the audit trail. Status codes are
1 = observed/exact, 0 = right-censored, 2 = left-censored and 3 =
interval-censored within inclusive \code{lower}/\code{upper} bounds
(Poisson only; VGAM::cens.normal handles left/right censoring only). For
Poisson, a left row recorded at \code{y} contributes \eqn{P(Y < y)}, a
right row \eqn{P(Y \ge y)} and an interval row
\eqn{P(lower \le Y \le upper)}, fitted through VGAM::SurvS4. A
\code{lower}/\code{upper} threshold supplied without an indicator derives
the indicator from the capped response: rows at the threshold are censored
(for Poisson contributing \eqn{P(Y \le lower)} below the threshold, since
capped data cannot separate an exact boundary count), and values beyond
the threshold are refused. VGAM requests are rejected when random effects are
required. lme4 supports the conventional mixed-model subset
without changing family definitions. GLMMadaptive is restricted
to models that can be represented with one grouping factor in
this workflow. For GAMLSS, \code{sigma}, \code{nu} and \code{tau}
accept parameter-specific formulas directly; additional backend
settings remain available through \code{engine_args}. The experimental gamlss2 adapter is explicitly selected with \code{engine = "gamlss2"}; it accepts ordinary fixed effects and selected registered GAMLSS families only. Random effects, smooths, offsets, weights and posthoc inference are not enabled. For VGAM
multi-parameter families, family-specific constraints and options
are passed explicitly through \code{family_args}. The original
backend fit is retained in \code{engine_fit}. The backend call is
wrapped in a warning collector: the messages the backend emits are
captured in \code{warnings} and inspected by the convergence gate, so
a fit that stopped early through a warning is not reported as
converged, and a failure is recorded in the audit trail rather than
passing silently. Explicit families are checked against the observed support. The formula must use the declared response, including both success and failure counts for grouped binomial observations. Supply a named column or a supported \code{cbind} expression. Fixed blocks must remain as categorical model terms and required random strata must be preserved. Unsupported component arguments are rejected. With custom engine or model settings, choose a family explicitly. Refits on changed data with row-dependent weights, offset or subset require a new explicit fit. GAMLSS, gamlss2 and VGAM require complete formula variables in the analysis data; subset and na.action overrides are blocked. Supplied weights must be positive, finite and aligned with analysis rows.}
\arguments{
  \item{data}{A data frame containing the response and predictor variables.}
  \item{response}{A response column name or an \code{agri_response} object.}
  \item{denominator}{Optional character string or expression specifying the denominator column for binomial responses.}
  \item{design}{An agri_design object specifying the experimental design.}
  \item{formula}{A formula specifying the model.}
  \item{family}{A character string or family object specifying the distribution family.}
  \item{engine}{A character string specifying the statistical engine.
\code{"brms"} is explicit opt-in only (never auto-routed) for declared
families, with prior governance through \code{engine_args$prior}:
user priors are recorded verbatim, otherwise declared
weakly-informative defaults are used and recorded in the audit and
\code{prior_governance}. Frontier engines (\code{"mclogit"},
\code{"coxme"}, \code{"drcte"}, \code{"gllvm"}) are registered but
not implemented and are refused explicitly.}
  \item{link}{A character string specifying the link function.}
  \item{ziformula}{A formula for the zero-inflation component.}
  \item{dispformula}{A formula for the dispersion component.}
  \item{family_args}{A named list of family constructor arguments for the GAMLSS, gamlss2 and VGAM adapters. For censored families, censoring keys (\code{status}, \code{left}, \code{right}, \code{lower}, \code{upper}, \code{leftcensored}, \code{rightcensored}) are migrated to the censoring declaration and never passed to the constructor.}
  \item{engine_args}{A list of additional arguments passed to the engine.}
  \item{status}{Censoring codes for \code{agri_censored()}: 1 = observed/exact, 0 = right-censored, 2 = left-censored, 3 = interval-censored within inclusive \code{lower}/\code{upper} bounds (Poisson only); character values \code{"exact"}, \code{"right"}, \code{"left"}, \code{"interval"} are also accepted. A column name, a scalar, or a row-aligned vector.}
  \item{left}{Logical indicator of left-censored rows for \code{agri_censored()}, which must record the censoring point as the response; for example \code{left = "left_censored"}. A column name or a row-aligned vector.}
  \item{right}{Logical indicator of right-censored rows for \code{agri_censored()}, which must record the censoring point as the response. A column name or a row-aligned vector.}
  \item{lower}{Lower censoring threshold for \code{agri_censored()}. Without \code{left}/\code{status} it derives the left indicator from the capped response (rows at the threshold are left-censored). A column name, a scalar, or a row-aligned vector.}
  \item{upper}{Upper censoring threshold for \code{agri_censored()}. Without \code{right}/\code{status} it derives the right indicator from the capped response (rows at the threshold are right-censored). A column name, a scalar, or a row-aligned vector.}
  \item{additive}{Logical; if \code{TRUE}, use additive model formulation.}
  \item{object}{An object of class \code{agri_model}.}
  \item{refit_nonparallel}{Logical; if \code{TRUE}, refit non-parallel model.}
  \item{ref_level}{Reference level for multinomial model.}
  \item{parallel}{Logical; if \code{TRUE}, fit parallel model.}
  \item{sigma}{Formula for the sigma parameter in GAMLSS.}
  \item{nu}{Formula for the nu parameter in GAMLSS.}
  \item{tau}{Formula for the tau parameter in GAMLSS.}
  \item{model}{Character string specifying the ordinal model type.}
  \item{families}{A character vector of family names for sensitivity analysis.}
  \item{deep}{Logical; if \code{TRUE}, perform deep sensitivity analysis.}
  \item{...}{Additional arguments passed to methods.}
}
\value{
The fitting functions in this topic return a list of class
\code{agri_model} with components:
\describe{
  \item{\code{call}}{The matched call.}
  \item{\code{data}}{The data frame used for fitting.}
  \item{\code{design}}{The \code{agri_design} object used.}
  \item{\code{response}}{The \code{agri_response} object used.}
  \item{\code{formula}}{The fitted model formula.}
  \item{\code{family}}{Character string naming the fitted family.}
  \item{\code{family_spec}}{Expert family specification, or \code{NULL}.}
  \item{\code{family_info}}{One-row data frame of family capability
    metadata; see \code{agri_families()}.}
  \item{\code{link}}{Link function used, or \code{NULL} when the family
    implies it.}
  \item{\code{engine}}{Character string naming the engine that fitted the
    model.}
  \item{\code{engine_fit}}{The original backend fit object.}
  \item{\code{convergence}}{Numerical screening record. The legacy
    \code{ok} field is the conservative inferential admissibility verdict,
    also returned as \code{admissible}. Separate fields report optimizer,
    Hessian, singularity, coefficient estimability and separation screens.
    A missing check is not evidence of adequacy. Inadmissible fits are retained
    for diagnosis, but public post-hoc procedures and bootstrap are blocked.
    Optional \pkg{detectseparation} checks supported binomial GLMs using the
    fitted rows and weights. Without it, only backend warning and boundary
    screening is available. No automatic change of engine or random structure
    occurs. Backend fitting errors have class \code{agri_fit_error} and
    contain the audit, original condition and collected warnings.}
  \item{\code{ziformula}}{Zero-inflation formula, or \code{NULL}.}
  \item{\code{dispformula}}{Dispersion formula, or \code{NULL}.}
  \item{\code{family_args}}{List of family-constructor arguments used.}
  \item{\code{engine_args}}{List of engine arguments used.}
  \item{\code{censoring}}{Resolved censoring declaration for censored
    families (family, response, row-aligned status/indicators/bounds,
    exact/left/right/interval counts, declaration sources and semantics),
    or \code{NULL} for uncensored families.}
  \item{\code{diagnostics}}{Diagnostics object, or \code{NULL} until
    computed by \code{agri_diagnose()}.}
  \item{\code{inference}}{Stored post-hoc inference results, or
    \code{NULL}.}
  \item{\code{predictions}}{Stored predictions, or \code{NULL}.}
  \item{\code{model_metrics}}{List of model fit metrics.}
  \item{\code{warnings}}{Character vector of the warnings captured from
    the backend fit, combined with the messages recorded by the
    convergence gate.}
  \item{\code{audit}}{Data frame with columns \code{time}, \code{step},
    \code{decision}, \code{reason} and \code{status}.}
  \item{\code{session}}{List recording session and package version
    information.}
}
}
\examples{
# Scenario 1: bundled datasets (blocked counts, biomass, categories, composition)
## agri_glmm() below uses engine = "lme4"; its default engine is "glmmTMB"
library(agriGLMflow)
set.seed(401)
des <- agri_design(agri_insects, "rcbd", treatment = "treatment", block = "block")
m_model <- agri_model(agri_insects, formula = insects ~ treatment + block,
                      family = "poisson", engine = "stats")
m_glm <- agri_glm(data = agri_biomass, formula = biomass ~ treatment + block)
m_glmm <- agri_glmm(data = agri_insects, response = "insects", design = des,
                    family = "poisson", engine = "lme4")
m_gamlss <- agri_gamlss(data = agri_distreg, formula = biomass ~ treatment + dose,
                        sigma = ~ treatment)
m_vglm <- agri_vglm(data = agri_multiclass, formula = status ~ treatment,
                    family = "vgam_multinomial")
m_multi <- agri_multinomial(agri_multiclass, status ~ treatment,
                            ref_level = "healthy")
m_comp <- agri_composition(agri_composition_data,
                           cbind(root, stem, leaf) ~ treatment)
m_cens <- agri_censored(agri_censored_data, concentration ~ treatment,
                        left = "left_censored")
m_ord <- agri_ordinal(agri_ordstage, stage ~ treatment,
                      model = "cumulative", parallel = TRUE)
agri_check_parallel(m_ord)$status
agri_refit(m_glm, family = "Gamma")$family
agri_sensitivity(m_glm, families = "Gamma")

# Scenario 2: simulated completely randomized trial (all response types)
library(agriGLMflow)
set.seed(402)
n <- 60
trt <- factor(rep(c("Control", "Low", "High"), each = n / 3))
blk <- factor(rep(1:6, length.out = n))
sim <- data.frame(
  trt = trt, blk = blk,
  count = rpois(n, lambda = rep(c(6, 4, 2.5), each = n / 3)),
  yield = rnorm(n, mean = rep(c(40, 48, 55), each = n / 3), sd = 5),
  status = factor(sample(c("healthy", "mild", "severe"), n, replace = TRUE,
                         prob = c(0.6, 0.3, 0.1))),
  stage = ordered(sample(c("low", "mid", "high"), n, replace = TRUE),
                  levels = c("low", "mid", "high")))
g <- matrix(rgamma(n * 3, shape = rep(c(6, 4, 3), each = n)), ncol = 3)
sim$root <- g[, 1] / rowSums(g); sim$stem <- g[, 2] / rowSums(g)
sim$leaf <- g[, 3] / rowSums(g)
sim$conc <- pmax(rnorm(n, mean = rep(c(0.2, 0.5, 0.9), each = n / 3), sd = 0.25),
                 0.15)
des <- agri_design(sim, "rcbd", treatment = "trt", block = "blk")
m_model <- agri_model(sim, formula = count ~ trt + blk,
                      family = "poisson", engine = "stats")
m_glm <- agri_glm(data = sim, formula = yield ~ trt)
m_glmm <- agri_glmm(data = sim, response = "count", design = des,
                    family = "poisson", engine = "lme4")
m_gamlss <- agri_gamlss(data = sim, formula = yield ~ trt, sigma = ~ trt)
m_vglm <- agri_vglm(data = sim, formula = stage ~ trt,
                    family = "vgam_cumulative",
                    family_args = list(parallel = TRUE))
m_multi <- agri_multinomial(sim, status ~ trt)
m_comp <- agri_composition(sim, cbind(root, stem, leaf) ~ trt)
m_cens <- agri_censored(sim, conc ~ trt, lower = 0.15)
m_ord <- agri_ordinal(sim, stage ~ trt, model = "cumulative", parallel = TRUE)
agri_check_parallel(m_ord, refit_nonparallel = FALSE)$status
agri_refit(m_glm, family = "Gamma")$family
agri_sensitivity(m_glm, families = "lognormal")

# Scenario 3: binomial and overdispersed edge cases, non-parallel ordinal model
library(agriGLMflow)
set.seed(403)
des <- agri_design(agri_germination, "rcbd", treatment = "treatment",
                   block = "block")
m_model <- agri_model(agri_germination,
                      formula = cbind(germinated, total - germinated) ~
                        treatment + block,
                      family = "binomial", engine = "stats")
m_glm <- agri_glm(data = agri_insects, formula = insects ~ treatment + block,
                  family = "quasipoisson")
des_i <- agri_design(agri_insects, "rcbd", treatment = "treatment",
                     block = "block")
m_glmm <- agri_glmm(data = agri_germination,
                    formula = cbind(germinated, total - germinated) ~
                      treatment + (1 | block),
                    family = "binomial", engine = "lme4")
m_gamlss <- agri_gamlss(data = agri_biomass,
                        formula = biomass ~ treatment + block, sigma = ~ 1)
m_vglm <- agri_vglm(data = agri_ordstage, formula = stage ~ treatment,
                    family = "vgam_cumulative",
                    family_args = list(parallel = FALSE))
m_multi <- agri_multinomial(agri_multiclass[1:120, ], status ~ treatment,
                            ref_level = "severe")
counts <- agri_multicounts
tot <- rowSums(counts[, c("healthy", "mild", "moderate", "severe")])
## Dirichlet support is the open simplex: add-half smoothing removes zeros
for (v in c("healthy", "mild", "moderate", "severe"))
  counts[[v]] <- (counts[[v]] + 0.5) / (tot + 2)
m_comp <- agri_composition(counts,
                           cbind(healthy, mild, moderate, severe) ~ treatment)
set.seed(404)
cens <- data.frame(trt = factor(rep(c("Control", "T1"), each = 50)))
cens$conc <- pmax(rnorm(100, mean = rep(c(0.3, 0.8), each = 50), sd = 0.3), 0.15)
m_cens <- agri_censored(cens, conc ~ trt, lower = 0.15)
m_ord <- agri_ordinal(agri_ordstage, stage ~ treatment,
                      model = "cumulative", parallel = FALSE)
agri_check_parallel(m_ord)$status
agri_refit(m_glm, family = "poisson")$family
agri_sensitivity(m_glm, families = "poisson")
}
\references{
Bates, D., Machler, M., Bolker, B., Walker, S. (2015). Fitting Linear Mixed-Effects Models Using lme4. \emph{Journal of Statistical Software}, 67, 1-48. \doi{10.18637/jss.v067.i01}

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., et al. (2017). glmmTMB Balances Speed and Flexibility Among Packages for Zero-inflated Generalized Linear Mixed Modeling. \emph{The R Journal}, 9, 378-400. \doi{10.32614/RJ-2017-066}

Rigby, R. A., Stasinopoulos, D. M. (2005). Generalized Additive Models for Location, Scale and Shape. \emph{Journal of the Royal Statistical Society: Series C (Applied Statistics)}, 54, 507-554. \doi{10.1111/j.1467-9876.2005.00510.x}

Stasinopoulos, M. D., Rigby, R. A., De Bastiani, F. (2018). GAMLSS: A distributional regression approach. \emph{Statistical Modelling}, 18, 248-273. \doi{10.1177/1471082X18759144}

Yee, T. W. (2015). \emph{Vector Generalized Linear and Additive Models: With an Implementation in R}. Springer. \doi{10.1007/978-1-4939-2818-7}

Cribari-Neto, F., Zeileis, A. (2010). Beta Regression in R. \emph{Journal of Statistical Software}, 34, 1-24. \doi{10.18637/jss.v034.i02}

Pujol-Rigol, S., Fern\'andez, D., Casals, M. (2025). A Systematic Review and Comparative Study of R Packages for Ordinal Response Regression Models. \emph{WIREs Computational Statistics}, 17, e70025. \doi{10.1002/wics.70025}

Burkner, P. C. (2017). brms: An R Package for Bayesian Multilevel Models Using Stan. \emph{Journal of Statistical Software}, 80, 1-28. \doi{10.18637/jss.v080.i01}
}
