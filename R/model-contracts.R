# Internal contracts shared by direct fits and screening. No backend is invoked
# until the declared support and experimental-unit representation are checked.
.response_lhs <- function(resp) {
  if (length(resp$name) > 1L) return(as.call(c(list(as.name("cbind")), lapply(resp$name, as.name))))
  y <- as.name(resp$name)
  if (identical(resp$type, "binomial_count") && length(resp$denominator)) {
    return(call("cbind", y, call("-", as.name(resp$denominator), y)))
  }
  y
}

.grouped_lhs <- function(formula) {
  x <- formula[[2L]]
  if (!is.call(x) || length(x) != 3L || !identical(x[[1L]], as.name("cbind")) || !is.symbol(x[[2L]])) return(NULL)
  z <- x[[3L]]
  if (!is.call(z) || length(z) != 3L || !identical(z[[1L]], as.name("-")) || !is.symbol(z[[2L]]) || !identical(z[[3L]], x[[2L]])) return(NULL)
  c(as.character(x[[2L]]), as.character(z[[2L]]))
}

.validate_response_process <- function(type, y, denominator = NULL) {
  num <- is.numeric(y) && all(is.finite(y))
  counts <- num && all(y >= 0 & abs(y - round(y)) < sqrt(.Machine$double.eps))
  good <- switch(type,
    count = counts,
    binary = (num && all(y %in% c(0, 1))) || is.logical(y) || (is.factor(y) && !is.ordered(y) && nlevels(y) == 2L),
    binomial_count = counts && length(denominator) == 1L,
    proportion_open = num && all(y > 0 & y < 1),
    proportion_closed = num && all(y >= 0 & y <= 1),
    continuous_positive = num && all(y > 0),
    continuous = num,
    semicontinuous = num && all(y >= 0),
    ordinal = is.ordered(y) && nlevels(y) >= 2L,
    categorical_nominal = is.factor(y) && !is.ordered(y) && nlevels(y) >= 2L,
    censored_continuous = num,
    censored_count = counts,
    extreme = num,
    FALSE)
  if (!isTRUE(good)) .agri_abort(sprintf("Observed response support is incompatible with process '%s'.", type))
  invisible(TRUE)
}

.check_family_support <- function(response, info) {
  type <- response$type
  allowed <- strsplit(info$response_type[1L], "|", fixed = TRUE)[[1L]]
  # Two-column counts can explicitly represent successes and failures; the
  # multinomial interpretation remains available, never selected by this rule.
  paired <- identical(type, "categorical_counts") && length(response$name) == 2L && "binomial_count" %in% allowed
  expert <- identical(info$domain[1L], "expert") && "expert" %in% allowed
  if (expert) .agri_abort("Expert families must declare a concrete response_type before fitting.")
  if (!(type %in% allowed || paired)) .agri_abort(sprintf("Family '%s' is incompatible with response support '%s'. Declare the scientific response process explicitly if appropriate.", info$id[1L], type))
  if (isTRUE(info$truncation[1L]) && any(response$min <= 0)) .agri_abort("Zero-truncated families require strictly positive counts.")
  if (info$id[1L] == "gamlss_BEZI" && isTRUE(response$one_fraction > 0)) .agri_abort("BEZI cannot represent observations at one.")
  if (info$id[1L] == "gamlss_BEOI" && isTRUE(response$zero_fraction > 0)) .agri_abort("BEOI cannot represent observations at zero.")
  if (info$id[1L] == "vgam_gpd" && any(response$min < 0)) .agri_abort("GPD requires nonnegative threshold exceedances.")
  invisible(TRUE)
}

.fixed_block_terms <- function(design) {
  if (is.null(design)) return(character())
  fixed <- attr(stats::terms(stats::as.formula(paste("~", design$fixed_terms))), "term.labels")
  intersect(gsub("`", "", fixed, fixed = TRUE), design$blocking)
}

.check_fixed_blocks <- function(design, formula, data) {
  req <- .fixed_block_terms(design)
  if (!length(req)) return(invisible(TRUE))
  labels <- gsub("`", "", attr(stats::terms(formula, data = data), "term.labels"), fixed = TRUE)
  if (!all(req %in% labels)) .agri_abort("Formula omits declared fixed blocking terms. Retain them explicitly or revise the design.")
  if (any(!vapply(data[req], function(x) is.factor(x) || is.character(x), logical(1)))) .agri_abort("Fixed blocking identifiers must be categorical, not quantitative covariates. Convert them explicitly before fitting.")
  invisible(TRUE)
}

.check_engine_contract <- function(info, engine, formula, link = NULL, ziformula = NULL,
                                   dispformula = NULL, family_args = list(), engine_args = list(), additive = FALSE) {
  .require_engine_adapter(engine)
  caps <- .engine_capabilities(engine)
  if (.check_random_syntax(formula) && !caps$random_effects)
    .agri_abort(sprintf("Engine '%s' cannot preserve random effects.", engine))
  id <- info$id[1L]
  base <- c("gaussian", "poisson", "binomial", "Gamma", "inverse.gaussian")
  adaptive <- c("poisson", "binomial", "Gamma", "nbinom2", "beta", "betabinomial", "zip", "zinb2", "hurdle_poisson", "hurdle_nbinom2")
  permitted <- switch(engine,
    stats = id %in% c(base, "quasipoisson", "quasibinomial"),
    brglm2 = id %in% c("gaussian", "poisson", "binomial", "Gamma", "inverse.gaussian"),
    glmmTMB = info$engine[1L] == "glmmTMB" || id %in% setdiff(base, "inverse.gaussian"),
    lme4 = id %in% c(base, "nbinom2") && .check_random_syntax(formula),
    GLMMadaptive = id %in% adaptive && .check_random_syntax(formula),
    gamlss = info$engine[1L] == "gamlss",
    gamlss2 = info$id[1L] %in% .gamlss2_ids(),
    VGAM = info$engine[1L] == "VGAM",
    ordinal = info$engine[1L] == "ordinal" && identical(id == "ordinal_clmm", .check_random_syntax(formula)),
    betareg = info$engine[1L] == "betareg" || id == "beta",
    brms = id %in% .brms_families,
    FALSE)
  if (!isTRUE(permitted)) .agri_abort(sprintf("Engine '%s' has no compatible implemented adapter for family '%s' and formula.", engine, id))
  if (.check_random_syntax(formula) && grepl("\\b(ar1|cs|toep|us)\\s*\\(", paste(deparse(formula), collapse = " "), perl = TRUE) && engine != "glmmTMB") .agri_abort("Structured covariance is implemented only through glmmTMB.")
  if (length(family_args) && !engine %in% c("gamlss", "gamlss2", "VGAM")) .agri_abort("family_args is not implemented for this engine; use supported explicit arguments.")
  if (!is.null(link) && (engine %in% c("gamlss", "gamlss2", "VGAM") || (engine == "GLMMadaptive" && !id %in% c("poisson", "binomial")))) .agri_abort("Explicit link is not implemented through this adapter; use a supported family constructor argument where available.")
  if (!is.null(link) && engine == "lme4" && ((id == "gaussian" && link != "identity") || (id == "nbinom2" && link != "log"))) .agri_abort("The lme4 adapter cannot represent this explicit link.")
  if (!is.null(ziformula) && !(engine == "glmmTMB" || (engine == "GLMMadaptive" && id %in% c("zip", "zinb2", "hurdle_poisson", "hurdle_nbinom2")))) .agri_abort("ziformula is not implemented for this engine/family (for brms the zero process is part of the declared family; supply zi priors through engine_args$prior).")
  if (!is.null(ziformula)) {
    if (!inherits(ziformula, "formula") || length(ziformula) != 2L) .agri_abort("ziformula must be a one-sided formula.")
    zero <- is.numeric(ziformula[[2L]]) && isTRUE(ziformula[[2L]] == 0)
    mixture <- isTRUE(info$zero_inflation[1L]) || isTRUE(info$hurdle[1L])
    if (mixture && zero) .agri_abort("A zero-inflated or hurdle family cannot disable its extra-zero component.")
    if (!mixture && !zero) .agri_abort("Choose a registered zero-inflated or hurdle family for a nonzero ziformula.")
  }
  if (!is.null(dispformula) && engine != "glmmTMB") .agri_abort("dispformula is implemented only through glmmTMB.")
  if (!is.null(dispformula) && (!inherits(dispformula, "formula") || length(dispformula) != 2L)) .agri_abort("dispformula must be a one-sided formula.")
  if (isTRUE(additive) && engine != "VGAM") .agri_abort("additive is implemented only through the VGAM adapter.")
  for (x in list(family_args, engine_args)) if (!is.list(x) || (length(x) && (is.null(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x))))) .agri_abort("Backend argument lists must contain uniquely named arguments.")
  reserved <- intersect(names(engine_args), c("formula", "data", "family", "fixed", "random", "ziformula", "dispformula", "zi_fixed", "link", "method", "dist"))
  if (length(reserved)) .agri_abort(sprintf("engine_args cannot override adapter-owned arguments: %s.", paste(reserved, collapse = ", ")))
  if (engine == "gamlss2") {
    allowed <- c("sigma.formula", "nu.formula", "tau.formula", "maxit", "eps")
    if (any(!names(engine_args) %in% allowed)) .agri_abort("gamlss2 engine_args currently allow only parameter formulas, maxit and eps; other options are not validated.")
    if (any(!names(family_args) %in% paste0(c("mu", "sigma", "nu", "tau"), ".link"))) .agri_abort("gamlss2 family_args currently allow explicit parameter links only.")
  }
  .check_distribution_formulas(engine, formula, engine_args)
  if (!is.null(ziformula) && .has_unmapped_random(ziformula))
    .agri_abort("Unmapped random-effect constructor in zero formula.")
  if (engine == "GLMMadaptive") {
    .split_single_random_formula(formula)
    if (!is.null(ziformula) && (.check_random_syntax(ziformula) || .has_unmapped_random(ziformula)))
      .agri_abort("GLMMadaptive zero formula must be fixed-effects only in this adapter.")
  }
  if (engine == "glmmTMB" && !is.null(dispformula) && (.check_random_syntax(dispformula) || .has_unmapped_random(dispformula)))
    .agri_abort("Random effects in dispersion formulas are not enabled in this adapter.")
  # Phase F prior governance: priors are explicit, engine-specific, and
  # never silently dropped or transferred between engines.
  if ("prior" %in% names(engine_args) && engine != "brms")
    .agri_abort("engine_args$prior is the brms prior argument; for glmmTMB use engine_args$priors or separation_prior. Priors are not transferred between engines silently.")
  if ("priors" %in% names(engine_args)) {
    if (engine != "glmmTMB") .agri_abort("engine_args$priors is implemented only through glmmTMB.")
    .validate_glmmtmb_priors(engine_args$priors)
  }
  if ("separation_prior" %in% names(engine_args)) {
    if (engine != "glmmTMB" || id != "binomial")
      .agri_abort("separation_prior is implemented only for glmmTMB binomial GLMMs; for fixed-effects separation use brglm2, for Bayesian regularisation use engine = 'brms' with declared priors.")
    if ("priors" %in% names(engine_args))
      .agri_abort("Supply either engine_args$priors or separation_prior, not both.")
    sp <- engine_args$separation_prior
    if (!identical(sp, "weakly_informative") && !is.numeric(sp))
      .agri_abort("separation_prior must be 'weakly_informative' (normal(0, 2.5) on fixed effects) or a single positive prior scale.")
    if (is.numeric(sp)) .glmmtmb_separation_priors(sp)
  }
  if (engine == "brms") {
    allowed <- c("prior", "chains", "iter", "warmup", "cores", "seed",
                 "control", "backend", "refresh", "silent", "sample_prior",
                 "save_pars", "threads", "opencl", "normalize", "init")
    bad <- setdiff(names(engine_args), allowed)
    if (length(bad)) .agri_abort(sprintf("brms engine_args allow only declared MCMC/prior options (%s); refused: %s.",
      paste(allowed, collapse = ", "), paste(bad, collapse = ", ")))
    .brms_prior_governance(id, engine_args)
  }
  invisible(TRUE)
}

.check_random_terms <- function(design, formula) {
  if (.design_has_random(design)) {
    # Compare parsed expressions instead of stripping characters from names.
    actual <- lapply(.split_top_level_plus(paste(deparse(formula[[3L]]), collapse = " ")), str2lang)
    required <- lapply(design$random_terms, str2lang)
    if (!all(vapply(required, function(x) any(vapply(actual, identical, logical(1), y = x)), logical(1)))) {
      .agri_abort("Formula omits or changes declared experimental-unit random terms. Use agri_design_formula() or revise the design explicitly.")
    }
  }
  invisible(TRUE)
}
