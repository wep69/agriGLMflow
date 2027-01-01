\name{agri_engines}
\alias{agri_engines}
\alias{agri_dependencies}
\title{Inspect modelling engines and optional dependencies}
\usage{
agri_engines()
agri_dependencies()
}
\description{Reports availability and versions of statistical engines used by agriGLMflow.}
\details{VGAM is treated as a fixed-effects engine. glmmTMB
is the primary advanced GLMM backend. lme4 is a reference and
fallback backend for conventional mixed models, and GLMMadaptive
is available for compatible single-grouping-factor models fitted
by adaptive quadrature. GAMLSS provides distributional regression.
Optional engines remain isolated so missing packages cause
informative feature-level errors rather than namespace failures.
\code{brms} is an explicit opt-in Bayesian engine (never auto-routed)
with declared prior governance; see \code{agri_model()}. Frontier
engines (\code{mclogit}, \code{coxme}, \code{drcte}, \code{gllvm})
are registered as \code{frontier_opt_in_not_implemented}: each enters
one at a time behind its own validation gate, and installing the
backend does not enable an adapter.}
\value{
\code{agri_engines()} and \code{agri_dependencies()} return the same
registry with the same columns, a data frame with one row per engine:
\describe{
  \item{\code{engine}}{Character string naming the engine.}
  \item{\code{package}}{Character string naming the package that provides
    it.}
  \item{\code{available}}{Logical; \code{TRUE} when the package can be
    loaded in the current session.}
  \item{\code{version}}{Character string giving the installed package
    version, or an empty string when the package is absent.}
  \item{\code{feature}}{Character string naming the modelling feature the
    engine provides, for example \code{"base GLM"} for \code{"stats"}.}
}
The additional columns \code{adapter_status}, \code{fixed_effects},
\code{random_effects}, \code{distributional}, \code{category_output} and
\code{structured_covariance} describe the scope of the current adapter.
These are broad flags, not guarantees for each family or formula.
Installed packages without an adapter cannot be used
for model fitting. Implemented adapters still require local validation.
Additional character columns describe distribution parameter, centile/CDF, joint interval, category inference, external DHARMa and random-unit scope. They report implementation status, not evidence of numerical validation.
The two functions differ only in emphasis, not in content: columns such as
\code{feature} are available from either.
}
\examples{
# Scenario 1: which engines are available in this installation
library(agriGLMflow)
set.seed(301)
eng <- agri_engines()
eng[eng$available, c("engine", "version", "feature")]
dep <- agri_dependencies()
dep[!dep$available, c("engine", "package")]

# Scenario 2: engines that support random effects, checked before use
library(agriGLMflow)
set.seed(302)
eng <- agri_engines()
eng[eng$random_effects & eng$available, c("engine", "adapter_status")]
dep <- agri_dependencies()
## Guard pattern: only use an optional engine when it is reported available
"brms" \%in\% dep$engine[dep$available]

# Scenario 3: distributional and category-output engine capabilities
library(agriGLMflow)
set.seed(303)
eng <- agri_engines()
eng[eng$distributional, c("engine", "available", "distribution_parameters")]
dep <- agri_dependencies()
dep[dep$category_output, c("engine", "available")]
}
\references{
Bates, D., Machler, M., Bolker, B., Walker, S. (2015). Fitting Linear Mixed-Effects Models Using lme4. \emph{Journal of Statistical Software}, 67, 1-48. \doi{10.18637/jss.v067.i01}

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., et al. (2017). glmmTMB Balances Speed and Flexibility Among Packages for Zero-inflated Generalized Linear Mixed Modeling. \emph{The R Journal}, 9, 378-400. \doi{10.32614/RJ-2017-066}

Burkner, P. C. (2017). brms: An R Package for Bayesian Multilevel Models Using Stan. \emph{Journal of Statistical Software}, 80, 1-28. \doi{10.18637/jss.v080.i01}

Yee, T. W. (2010). The VGAM Package for Categorical Data Analysis. \emph{Journal of Statistical Software}, 32, 1-34. \doi{10.18637/jss.v032.i10}
}
