\name{agri_compare_models}
\alias{agri_compare_models}
\title{Compare structurally compatible models}
\usage{
agri_compare_models(..., models = NULL, strategy = c("admissibility", "AIC", "BIC"), diagnostics = FALSE)
}
\description{Compares candidate agriGLMflow models after convergence and optional diagnostic gates.}
\details{The default strategy prioritizes admissibility. AIC and BIC can order the display only, not decide among multiple admissible models. A warning is issued when formulas differ because family and structural changes would then be confounded.}
\arguments{
  \item{...}{An optional sequence of agri_model objects to compare.}
  \item{models}{An optional list of agri_model objects to compare.}
  \item{strategy}{A character string specifying the comparison strategy ("admissibility", "AIC", "BIC").}
  \item{diagnostics}{Logical; if \code{TRUE}, include diagnostic information in comparison.}
}
\value{
An object of class \code{agri_model_set} with a comparison table and model list.
The selected component is non-null only when exactly one model is admissible.
Raw information criteria are descriptive; delta AIC is left missing until a
common likelihood reference and observation set have been established.
}
\examples{
# Scenario 1: Poisson versus negative binomial for blocked insect counts
library(agriGLMflow)
set.seed(601)
des <- agri_design(agri_insects, "rcbd", treatment = "treatment", block = "block")
m_pois <- agri_model(agri_insects, response = "insects", design = des,
                     family = "poisson")
m_nb <- agri_model(agri_insects, response = "insects", design = des,
                   family = "nbinom2")
agri_compare_models(poisson = m_pois, nbinom2 = m_nb)

# Scenario 2: Gaussian versus Gamma for biomass, with diagnostics
library(agriGLMflow)
set.seed(602)
m_gauss <- agri_glm(data = agri_biomass, formula = biomass ~ treatment + block)
m_gamma <- agri_glm(data = agri_biomass, formula = biomass ~ treatment + block,
                    family = "Gamma")
agri_compare_models(gaussian = m_gauss, Gamma = m_gamma,
                    strategy = "AIC", diagnostics = TRUE)

# Scenario 3: ignoring versus modelling blocks (design comparison by BIC)
library(agriGLMflow)
set.seed(603)
m_crd <- agri_glm(data = agri_insects, formula = insects ~ treatment,
                  family = "poisson")
des <- agri_design(agri_insects, "rcbd", treatment = "treatment", block = "block")
m_rcbd <- agri_model(agri_insects, response = "insects", design = des,
                     family = "poisson")
agri_compare_models(models = list(crd = m_crd, rcbd = m_rcbd),
                    strategy = "BIC")
}
\references{
Ludecke, D., Ben-Shachar, M. S., Patil, I., Waggoner, P., Makowski, D. (2021). performance: An R Package for Assessment, Comparison and Testing of Statistical Models. \emph{Journal of Open Source Software}, 6, 3139. \doi{10.21105/joss.03139}

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., et al. (2017). glmmTMB Balances Speed and Flexibility Among Packages for Zero-inflated Generalized Linear Mixed Modeling. \emph{The R Journal}, 9, 378-400. \doi{10.32614/RJ-2017-066}
}
