\name{agri_datasets}
\alias{agri_insects}
\alias{agri_disease}
\alias{agri_germination}
\alias{agri_cover}
\alias{agri_biomass}
\alias{agri_dose}
\alias{agri_splitplot}
\alias{agri_split_split}
\alias{agri_stripplot}
\alias{agri_repeated}
\alias{agri_multienv}
\alias{agri_distreg}
\alias{agri_multiclass}
\alias{agri_multicounts}
\alias{agri_ordstage}
\alias{agri_ordinal_data}
\alias{agri_composition_data}
\alias{agri_censored_data}
\title{Simulated agronomic example datasets}
\description{Small reproducible datasets illustrating counts, binomial outcomes, proportions, positive continuous responses, ordinal responses, dose-response regression, hierarchical plot designs, repeated measurements, multi-environment experiments, distributional regression, multinomial responses, compositions and censoring.}
\usage{data(agri_insects)}
\details{The ordinal, composition and censored example datasets are named
\code{agri_ordinal_data}, \code{agri_composition_data} and
\code{agri_censored_data} so that loading them never masks the modelling
functions \code{agri_ordinal()}, \code{agri_composition()} and
\code{agri_censored()}.}
\format{Each object is a data frame. See the package vignettes for variable-level descriptions and complete analyses.}
\source{Simulated specifically for agriGLMflow documentation. No empirical results are claimed.}
\references{
Madden, L. V., Ojiambo, P. S. (2024). The value of generalized linear mixed models for data analysis in the plant sciences. \emph{Frontiers in Horticulture}, 3, 1423462. \doi{10.3389/fhort.2024.1423462}

Morris, T. P., White, I. R., Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. \emph{Statistics in Medicine}, 38, 2074-2102. \doi{10.1002/sim.8086}
}
\docType{data}
