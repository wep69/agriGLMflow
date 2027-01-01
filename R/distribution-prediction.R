# Scope shared by distribution predictions, GAIC and future simulation diagnostics.
# Do not treat penalized random-effect fits as independent fixed-effect models.
.distribution_scope <- function(object) {
  if (!inherits(object, "agri_model") || !object$engine %in% c("gamlss", "gamlss2"))
    .agri_abort("A GAMLSS or gamlss2 agri_model is required.")
  if (!.model_admissible(object)) .agri_abort("Distribution output blocked for a numerically inadmissible fit.")
  if (!object$family %in% .gamlss2_ids()) .agri_abort("Distribution output is currently restricted to the eight harmonized families.")
  if (.design_has_random(object$design) || .check_random_syntax(object$formula))
    .agri_abort("Distribution output for random experimental units is not validated.")
  allowed <- c("sigma.formula", "nu.formula", "tau.formula", "control", "maxit", "eps")
  if (any(!names(object$engine_args) %in% allowed))
    .agri_abort("Distribution output does not yet support custom weights, offsets, fixed parameters or other backend options.")
  pars <- attr(object$engine_fit, "agri_distribution_parameters")
  if (!length(pars)) .agri_abort("Distribution parameter metadata is missing; refit with this package version.")
  if (!identical(as.character(pars), .distribution_schema(object$family)))
    .agri_abort("Distribution parameter metadata does not match the registered family schema.")
  fs <- .gamlss2_formulas(object$formula, pars, object$engine_args, object$data)$formulas
  list(parameters = pars, formulas = fs)
}

.distribution_newdata <- function(object, scope, newdata) {
  if (is.null(newdata)) return(object$data)
  vars <- unique(unlist(lapply(scope$formulas, function(f) all.vars(f[[length(f)]]))))
  if (!is.data.frame(newdata) || !nrow(newdata) || any(!vars %in% names(newdata)) ||
      (length(vars) && anyNA(newdata[vars]))) .agri_abort("newdata must contain all distributional predictors and complete rows.")
  for (v in vars) {
    old <- object$data[[v]]
    x <- newdata[[v]]
    if (is.factor(old) || is.character(old)) {
      lev <- if (is.factor(old)) levels(old) else unique(old)
      if (any(!as.character(x) %in% lev)) .agri_abort(sprintf("Unknown level in predictor '%s'.", v))
      if (is.factor(old)) newdata[[v]] <- factor(as.character(x), levels = lev, ordered = is.ordered(old))
    } else if (is.numeric(old) && (!is.numeric(x) || any(!is.finite(x)))) {
      .agri_abort(sprintf("Predictor '%s' must contain finite numeric values.", v))
    }
  }
  newdata
}

.distribution_parameters <- function(object, scope, newdata = NULL) {
  nd <- .distribution_newdata(object, scope, newdata)
  vals <- lapply(scope$parameters, function(p) {
    z <- if (object$engine == "gamlss2") {
      .predict_gamlss2(object, if (is.null(newdata)) NULL else nd, "parameter", list(what = p))
    } else if (is.null(newdata)) {
      stats::fitted(object$engine_fit, what = p)
    } else {
      stats::predict(object$engine_fit, what = p, type = "response", newdata = nd, data = object$data)
    }
    if (!is.numeric(z) || length(z) != nrow(nd) || any(!is.finite(z)))
      .agri_abort(sprintf("Invalid distribution parameter prediction for '%s'.", p))
    as.numeric(z)
  })
  names(vals) <- scope$parameters
  out <- as.data.frame(vals)
  .validate_distribution_parameters(object$family, out)
  out
}

.distribution_eval <- function(family, parameters, kind, x) {
  .validate_distribution_parameters(family, parameters)
  .require_pkg("gamlss.dist", "distribution quantiles and probabilities")
  prefix <- switch(kind, quantile = "q", cdf = "p", random = "r")
  fn <- getExportedValue("gamlss.dist", paste0(prefix, sub("^gamlss_", "", family)))
  n <- nrow(parameters)
  if (kind == "cdf") {
    if (family %in% paste0("gamlss_", c("GA", "LOGNO", "BCPE", "BE")) && x <= 0) return(rep(0, n))
    if (family %in% paste0("gamlss_", c("NBI", "NBII", "BEINF")) && x < 0) return(rep(0, n))
    if (family %in% paste0("gamlss_", c("BE", "BEINF")) && x >= 1) return(rep(1, n))
  }
  args <- c(setNames(list(if (kind == "random") n else rep(x, n)), switch(kind, quantile = "p", cdf = "q", random = "n")), as.list(parameters))
  z <- do.call(fn, args)
  if (!is.numeric(z) || length(z) != n || any(!is.finite(z)) ||
      (kind == "cdf" && any(z < 0 | z > 1))) .agri_abort("Distribution evaluation failed its finite-value or row-count contract.")
  as.numeric(z)
}

# The native gamlss2 API returns a list of predictive distribution objects,
# one per joint coefficient draw. Never draw parameters independently.
.distribution_joint_draws <- function(object, nd, kind, x, draws, seed) {
  if (object$engine != "gamlss2") .agri_abort("Joint uncertainty is currently implemented only through native gamlss2 coefficient draws.")
  .require_pkg("distributions3", "joint distribution-draw evaluation")
  sims <- .with_seed(seed, stats::predict(object$engine_fit, newdata = nd,
    type = "distribution", FUN = identity, R = draws, seed = seed))
  if (!is.list(sims) || length(sims) != draws)
    .agri_abort("Installed gamlss2 did not return the requested joint distribution draws; no independent-parameter fallback is used.")
  n <- if (is.null(nd)) nrow(object$data) else nrow(nd)
  vals <- vapply(sims, function(d) {
    if (!inherits(d, "distribution")) .agri_abort("Unexpected joint draw class from gamlss2.")
    z <- if (kind == "quantile") stats::quantile(d, probs = x) else distributions3::cdf(d, x)
    if (!is.numeric(z) || length(z) != n || any(!is.finite(z)) ||
        (kind == "cdf" && any(z < 0 | z > 1))) .agri_abort("A joint draw failed evaluation; intervals are not reported.")
    as.numeric(z)
  }, numeric(n))
  matrix(vals, nrow = n, ncol = draws)
}

#' Predict parameters, centiles or cumulative probabilities
#' @param object A fitted GAMLSS or gamlss2 agri_model.
#' @param newdata Optional complete prediction grid.
#' @param type Parameters, quantiles or cumulative probabilities.
#' @param probs Quantile probabilities strictly between zero and one.
#' @param threshold Finite response thresholds for P(Y <= threshold).
#' @param draws Number of joint coefficient draws, zero for plug-in predictions.
#' @param level Pointwise confidence level for estimation uncertainty.
#' @param seed Integer seed for joint draws.
#' @return A data frame with prediction row identifiers and an audit attribute.
#' @export
agri_distribution_predict <- function(object, newdata = NULL,
    type = c("parameter", "quantile", "cdf"), probs = c(0.025, 0.5, 0.975),
    threshold = NULL, draws = 0L, level = 0.95, seed = 123L) {
  type <- match.arg(type)
  scope <- .distribution_scope(object)
  if (!is.numeric(draws) || length(draws) != 1L || !is.finite(draws) || draws != floor(draws) ||
      draws < 0 || draws > 100000 || (draws > 0 && draws < 200)) .agri_abort("draws must be zero or an integer from 200 to 100000.")
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    .agri_abort("level must be strictly between zero and one.")
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed != floor(seed) || seed < 0 || seed > .Machine$integer.max)
    .agri_abort("seed must be a nonnegative integer within the R integer range.")
  if (draws > 0 && (type == "parameter" || object$engine != "gamlss2"))
    .agri_abort("Joint draw intervals currently support gamlss2 quantiles and CDF only.")
  if (draws > 0) .require_pkg("distributions3", "joint distribution-draw evaluation")
  nd <- .distribution_newdata(object, scope, newdata)
  p <- .distribution_parameters(object, scope, newdata)
  if (type == "parameter") {
    out <- do.call(rbind, lapply(names(p), function(nm) data.frame(row = seq_len(nrow(p)), parameter = nm, estimate = p[[nm]])))
  } else {
    x <- if (type == "quantile") probs else threshold
    if (!is.numeric(x) || !length(x) || any(!is.finite(x)) ||
        (type == "quantile" && any(x <= 0 | x >= 1))) .agri_abort("Supply finite thresholds or quantile probabilities strictly between zero and one.")
    if (anyDuplicated(x)) .agri_abort("Requested probabilities or thresholds must be unique.")
    out <- do.call(rbind, lapply(x, function(q) {
      a <- data.frame(row = seq_len(nrow(p)), value = q,
                      estimate = .distribution_eval(object$family, p, type, q))
      if (draws > 0) {
        native <- stats::predict(object$engine_fit, newdata = if (is.null(newdata)) NULL else nd, type = "distribution")
        check <- if (type == "quantile") stats::quantile(native, probs = q) else distributions3::cdf(native, q)
        if (!is.numeric(check) || length(check) != nrow(p) || any(!is.finite(check)) ||
            any(abs(as.numeric(check) - a$estimate) > 1e-7 + 1e-6 * abs(a$estimate)))
          .agri_abort("Native gamlss2 distribution and registered gamlss.dist estimands do not agree; joint intervals blocked.")
        mat <- .distribution_joint_draws(object, if (is.null(newdata)) NULL else nd, type, q, as.integer(draws), as.integer(seed))
        ci <- apply(mat, 1L, stats::quantile, probs = c((1-level)/2, (1+level)/2), names = FALSE)
        a$lower <- ci[1L, ]; a$upper <- ci[2L, ]
      }
      a
    }))
  }
  rownames(out) <- NULL
  attr(out, "agri_distribution") <- list(engine = object$engine, family = object$family, type = type,
    target = if (type == "cdf") "P(Y <= threshold) conditional on covariates" else if (type == "quantile") "Conditional response distribution centile" else "Natural-scale distribution parameter, not necessarily mean",
    uncertainty = if (draws > 0) "Pointwise approximate joint-coefficient draw intervals for estimation uncertainty, not prediction intervals" else "Plug-in point estimates only",
    draws = draws, level = if (draws > 0) level else NA_real_, seed = if (draws > 0) seed else NA_integer_,
    row_reference = nd, engine_version = object$session$engine_version)
  out
}

# Independent conditional response draws for a future DHARMa adapter. This
# is deliberately not a random-effects or unconditional GLMM simulator.
.distribution_simulations <- function(object, nsim = 250L, seed = 123L) {
  if (!is.numeric(nsim) || length(nsim) != 1L || !is.finite(nsim) || nsim < 2 || nsim != floor(nsim))
    .agri_abort("nsim must be an integer of at least two.")
  scope <- .distribution_scope(object)
  p <- .distribution_parameters(object, scope)
  .with_seed(seed, matrix(vapply(seq_len(nsim), function(i)
    .distribution_eval(object$family, p, "random", NULL), numeric(nrow(p))), nrow = nrow(p), ncol = nsim))
}

#' Describe GAIC for comparable fixed distributional models
#' @param ... Named fitted models, when models is not supplied.
#' @param models A list of fitted GAMLSS or gamlss2 agri_model objects.
#' @param k Nonnegative penalty per effective degree of freedom.
#' @return Data frame in input order with descriptive GAIC and no selected model.
#' @export
agri_gaic <- function(..., models = NULL, k = 2) {
  if (is.null(models)) models <- list(...) else if (length(list(...))) .agri_abort("Use models or ..., not both.")
  if (!is.list(models) || length(models) < 2L) .agri_abort("Provide at least two models.")
  if (!is.numeric(k) || length(k) != 1L || !is.finite(k) || k < 0) .agri_abort("k must be finite and nonnegative.")
  invisible(lapply(models, .distribution_scope))
  ref <- models[[1L]]
  nm <- names(models) %||% rep("", length(models))
  blank <- is.na(nm) | !nzchar(nm); nm[blank] <- paste0("model", which(blank)); nm <- make.unique(nm)
  tab <- do.call(rbind, lapply(seq_along(models), function(i) {
    m <- models[[i]]
    if (!identical(m$engine, ref$engine) || !identical(m$family, ref$family) ||
        !identical(m$data, ref$data) || !identical(m$design, ref$design) ||
        !identical(m$response$name, ref$response$name) || !identical(m$family_args, ref$family_args) ||
        !identical(deparse(m$formula), deparse(ref$formula)))
      .agri_abort("GAIC comparison requires identical engine, family, links, data, design and mean formula; vary distributional formulas explicitly.")
    ll <- stats::logLik(m$engine_fit)
    df <- attr(ll, "df"); n <- attr(ll, "nobs")
    if (is.null(n)) n <- stats::nobs(m$engine_fit)
    if (length(ll) != 1L || !is.finite(ll) || length(df) != 1L || !is.finite(df) || df < 0 ||
        length(n) != 1L || !is.finite(n) || n != nrow(m$data)) .agri_abort("Likelihood degrees of freedom or complete-row count could not be established.")
    data.frame(model = nm[i], engine = m$engine, family = m$family, n = n, df = df,
      logLik = as.numeric(ll), k = k, GAIC = -2 * as.numeric(ll) + k * df)
  }))
  tab$delta_GAIC <- tab$GAIC - min(tab$GAIC)
  attr(tab, "agri_gaic") <- list(note = "Descriptive only; no model selected. Same-engine fixed models and identical likelihood support required.", k = k)
  tab
}

# Natural-scale support of the eight harmonized families. A valid parameter
# vector is necessary, not sufficient, for a numerically admissible fit.
.distribution_schema <- function(family) {
  if (length(family) != 1L || is.na(family) || !family %in% .gamlss2_ids())
    .agri_abort("Unregistered harmonized distribution family.")
  if (family %in% c("gamlss_BEINF", "gamlss_BCPE")) c("mu", "sigma", "nu", "tau") else c("mu", "sigma")
}

.validate_distribution_parameters <- function(family, p) {
  pars <- .distribution_schema(family)
  if (!is.data.frame(p) || !nrow(p) || !identical(names(p), pars) ||
      !all(vapply(p, function(x) is.numeric(x) && all(is.finite(x)), logical(1))))
    .agri_abort("Invalid natural-scale distribution parameter schema or nonfinite values.")
  if (any(p$sigma <= 0)) .agri_abort("Distribution sigma must be strictly positive.")
  if (family %in% c("gamlss_GA", "gamlss_NBI", "gamlss_NBII", "gamlss_BCPE") && any(p$mu <= 0))
    .agri_abort("Distribution mu must be strictly positive.")
  if (family %in% c("gamlss_BE", "gamlss_BEINF") && any(p$mu <= 0 | p$mu >= 1 | p$sigma >= 1))
    .agri_abort("Beta mu and sigma must be strictly between zero and one.")
  if (family == "gamlss_BEINF" && any(p$nu <= 0 | p$tau <= 0))
    .agri_abort("BEINF boundary odds must be strictly positive.")
  if (family == "gamlss_BCPE" && any(p$tau <= 0)) .agri_abort("BCPE tau must be strictly positive.")
  invisible(TRUE)
}
