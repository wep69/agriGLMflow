\name{agri_workflow}
\alias{agri_workflow}
\alias{agri_example_data}
\title{Run the unified agronomic modelling workflow}
\usage{
agri_workflow(data, response, denominator = NULL, treatment = NULL,
  design = c("crd", "rcbd", "factorial", "split_plot", "split_split",
    "strip_plot", "repeated", "multi_environment"),
  family = "auto", tier = 1L, deep_scan = FALSE, fit_scan = TRUE,
  select = TRUE, design_args = list(), model_args = list(),
  posthoc = TRUE, make_figures = FALSE, report_file = NULL,
  report_format = "markdown", ..., factorial_args = NULL, anova_args = NULL, contrast_args = NULL, figure_args = NULL,
  publication_args = NULL, bootstrap_args = NULL)
agri_example_data(name = c("agri_insects", "agri_disease",
  "agri_germination", "agri_cover", "agri_biomass", "agri_ordinal_data",
  "agri_dose", "agri_splitplot", "agri_split_split", "agri_stripplot",
  "agri_repeated", "agri_multienv", "agri_distreg", "agri_multiclass",
  "agri_multicounts", "agri_composition_data", "agri_ordstage", "agri_censored_data"))
}
\description{Orchestrates design declaration, response characterization, family screening, compatible fitting, diagnostics, post-model inference, optional graphics/reporting and auditing.}
\arguments{
  \item{data}{A data frame containing the experimental data.}
  \item{response}{A character string, expression, or vector specifying the response variable(s).}
  \item{denominator}{An optional character string or expression specifying the denominator for binomial responses.}
  \item{treatment}{An optional character string or expression specifying the treatment factor(s).}
  \item{design}{A character string specifying the experimental design type.}
  \item{family}{A character string specifying the distribution family ("auto" for screening).}
  \item{tier}{An integer specifying the family tier (1-3).}
  \item{deep_scan}{Logical; if \code{TRUE}, perform deep family scanning with diagnostics.}
  \item{fit_scan}{Logical; if \code{TRUE}, fit models during family scanning.}
  \item{select}{Logical; if \code{TRUE}, fit the specified family or select a uniquely admissible fitted candidate. When several candidates remain, no model is selected.}
  \item{design_args}{A list of additional arguments passed to \code{agri_design}.}
  \item{model_args}{A list of additional arguments passed to
\code{agri_model}. A \code{family} element here overrides the family the
workflow would otherwise use, both on the automatic path and when
\code{family} was named explicitly. The reserved keys \code{data},
\code{response}, \code{design} and \code{formula} are supplied by the
workflow itself and are refused with an error naming them, instead of
failing later with a base-R message about a formal argument matched by
multiple values.}
  \item{posthoc}{Logical; controls legacy single-treatment inference, not explicit factorial requests.}
  \item{factorial_args}{NULL (default), or a named list of arguments for \code{agri_factorial_cld}, with explicit \code{factors}. The request is independent of \code{posthoc} and Anodev results.}
  \item{contrast_args}{NULL or a named list for \code{agri_simultaneous_contrasts}, requiring explicit \code{focal}. Independent of legacy posthoc, factorial requests and Anodev.}
  \item{anova_args}{NULL for the legacy native ANOVA, or a named list of \code{type}, \code{test}, \code{component} and \code{language} for \code{agri_anova}.}
  \item{make_figures}{Logical; if \code{TRUE}, render available stored outputs after inference.}
  \item{figure_args}{NULL or a named list of language, style, show_data and seed options. Requires make_figures = TRUE. Does not request new comparisons.}
  \item{bootstrap_args}{NULL or a named list of independent jobs. Each job has operation (resample, distribution, means, contrasts or cld), args with explicit replicate count, and optional interval_args for resample or distribution. No automatic tests or model changes.}
  \item{publication_args}{NULL or a named list of language, digits and p_digits. Prepares recorded publication views after inference without writing files.}
  \item{report_file}{An optional character string specifying the report file path.}
  \item{report_format}{A character string specifying the report format.}
  \item{name}{A character string specifying the example dataset name.}
  \item{...}{Additional arguments passed to methods.}
}
\value{
\code{agri_workflow()} returns the assembled workflow result as an object
of class \code{agri_workflow}, retaining the outputs of every step the
workflow carried out: design declaration, response characterization,
family screening, model fitting and selection, diagnostics, the requested
post-hoc inference, predictions, optional figures, the audit trail and,
when \code{report_file} is supplied, the generated report path.

The additional \code{factorial} element is NULL unless explicitly requested.
It contains status (computed, partial, blocked, failed or not_run), reason,
request, table, families, pair_ledger, tests, membership, alphabets, inference
and audit. No omnibus P value selects a comparison. The pair ledger is
complete; exploratory P values are not confirmatory inference. Failed or
unavailable requests do not remove the selected model. The additional
\code{anodev_audit} element retains explicit Anodev decisions.

The additional \code{explicit_contrasts} element contains the request, status, reason, complete contrast table, result, inference contract and audit. Separate requests do not imply joint multiplicity control.

The optional graphics are assembled after inference. The \code{figures} list
contains successfully constructed plots; \code{figure_ledger} and \code{figure_audit}
record attempted, unavailable and failed outputs. Explicit factorial and contrast
plots reuse the stored tables; DHARMa plots reuse existing simulations. The
factorial figure requires response-scale estimates. Legacy scalar mean plots
omit observed overlays in the workflow to avoid mixing incompatible scales.
A created plot has not necessarily been rendered on a graphics device.

The optional \code{publication} element contains status, reason and tables. Formatting failures are audited without changing fitted results.

\code{agri_example_data()} returns the requested bundled example dataset.
}
\examples{
# Scenario 1: blocked insect counts with an explicit Poisson family
library(agriGLMflow)
set.seed(701)
dat <- agri_example_data("agri_insects")
wf <- agri_workflow(dat, response = "insects", treatment = "treatment",
                    design = "rcbd", design_args = list(block = "block"),
                    family = "poisson", select = FALSE)
names(wf)

# Scenario 2: germination proportions with an explicit denominator
library(agriGLMflow)
set.seed(702)
dat <- agri_example_data("agri_germination")
wf <- agri_workflow(dat, response = "germinated", denominator = "total",
                    treatment = "treatment", design = "rcbd",
                    design_args = list(block = "block"),
                    family = "binomial", select = FALSE)
names(wf)

# Scenario 3: split-plot trial (irrigation whole plots, nitrogen subplots)
library(agriGLMflow)
set.seed(703)
dat <- agri_example_data("agri_splitplot")
wf <- agri_workflow(dat, response = "tillers", design = "split_plot",
                    design_args = list(block = "block",
                                       whole_plot_factor = "irrigation",
                                       subplot_factor = "nitrogen",
                                       whole_plot_id = "whole_plot_id"),
                    family = "poisson", select = FALSE)
names(wf)
}
\references{
Madden, L. V., Ojiambo, P. S. (2024). The value of generalized linear mixed models for data analysis in the plant sciences. \emph{Frontiers in Horticulture}, 3, 1423462. \doi{10.3389/fhort.2024.1423462}

Shimizu, G. D., Marubayashi, R. Y. P., Goncalves, L. S. A. (2025). AgroR: An R package and a Shiny interface for agricultural experiment analysis. \emph{Acta Scientiarum. Agronomy}, 47, e73889. \doi{10.4025/actasciagron.v47i1.73889}

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., et al. (2017). glmmTMB Balances Speed and Flexibility Among Packages for Zero-inflated Generalized Linear Mixed Modeling. \emph{The R Journal}, 9, 378-400. \doi{10.32614/RJ-2017-066}
}
