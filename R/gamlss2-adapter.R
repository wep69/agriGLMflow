# Explicit opt-in adapter. Keep registered family IDs and native GAMLSS routing.
.gamlss2_ids <- function() paste0("gamlss_", c("NO", "GA", "LOGNO", "NBI", "NBII", "BE", "BEINF", "BCPE"))

.gamlss2_fixed_rhs <- function(x, data) {
  if (is.symbol(x)) return(as.character(x) %in% names(data) && as.character(x) != ".")
  if (is.numeric(x)) return(length(x) == 1L && x %in% c(0, 1))
  if (!is.call(x) || !is.symbol(x[[1L]]) || !as.character(x[[1L]]) %in% c("+", "-", "*", ":", "(", "^")) return(FALSE)
  all(vapply(as.list(x)[-1L], .gamlss2_fixed_rhs, logical(1), data = data))
}

.gamlss2_formulas <- function(formula, parameters, engine_args, data) {
  fs <- setNames(vector("list", length(parameters)), parameters)
  fs$mu <- formula
  for (p in setdiff(parameters, "mu")) fs[[p]] <- engine_args[[paste0(p, ".formula")]] %||% stats::as.formula("~1", env = environment(formula))
  # Restrict initial adapter to plain linear predictors with complete data.
  # The identical row set and full-rank design matrices are prerequisites.
  ncoef <- 0L
  for (p in parameters) {
    f <- fs[[p]]
    rhs <- f[[length(f)]]
    if (!.gamlss2_fixed_rhs(rhs, data)) .agri_abort("gamlss2 currently accepts only explicit ordinary fixed-effect terms; no smooths, offsets, special terms or random effects.")
    if (any(!all.vars(f) %in% names(data))) .agri_abort("All gamlss2 variables must be columns in data.")
    mf <- stats::model.frame(f, data = data, na.action = stats::na.fail, drop.unused.levels = TRUE)
    X <- stats::model.matrix(f, mf)
    if (nrow(X) != nrow(data) || !ncol(X) || any(!is.finite(X)) || qr(X)$rank != ncol(X))
      .agri_abort(sprintf("gamlss2 %s predictor must have a complete, finite, full-rank design matrix.", p))
    ncoef <- ncoef + ncol(X)
  }
  if (ncoef >= nrow(data)) .agri_abort("gamlss2 requires more observations than total distributional coefficients in this adapter.")
  rhs <- Reduce(function(a, b) call("|", a, b), lapply(fs, function(f) f[[length(f)]]))
  combined <- stats::as.formula(call("~", formula[[2L]], rhs), env = environment(formula))
  list(formula = combined, formulas = fs)
}

.fit_gamlss2 <- function(formula, data, family, family_args = list(), engine_args = list()) {
  .require_pkg("gamlss2", "experimental fixed-effects distributional regression (install from the official gamlss-dev R-universe if needed)")
  .require_pkg("gamlss.dist", "registered GAMLSS family constructors")
  fam <- .make_gamlss_family(family, family_args)
  parameters <- .check_gamlss_parameters(fam, engine_args)
  if (length(setdiff(sub("[.]link$", "", names(family_args)), parameters)))
    .agri_abort("gamlss2 family_args specify a link for an inactive distribution parameter.")
  # Match the canonical order rather than the order of user arguments.
  parameters <- intersect(c("mu", "sigma", "nu", "tau"), parameters)
  fs <- .gamlss2_formulas(formula, parameters, engine_args, data)
  opts <- engine_args[intersect(names(engine_args), c("maxit", "eps"))]
  ctrl <- do.call(gamlss2::gamlss2_control, c(list(trace = FALSE), opts))
  fit <- gamlss2::gamlss2(formula = fs$formula, data = data, family = fam,
                          na.action = stats::na.fail, control = ctrl)
  if (!inherits(fit, "gamlss2")) .agri_abort("Unexpected gamlss2 fit class; no fallback is permitted.")
  pr <- stats::predict(fit, type = "parameter", drop = FALSE)
  if (nrow(as.data.frame(pr)) != nrow(data) || !identical(colnames(as.data.frame(pr)), parameters) ||
      any(!is.finite(as.matrix(pr)))) .agri_abort("gamlss2 parameter prediction schema or row correspondence failed.")
  attr(fit, "agri_distribution_parameters") <- parameters
  attr(fit, "agri_distribution_formulas") <- fs$formulas
  fit
}

.gamlss2_mu_is_mean <- function(id) id %in% paste0("gamlss_", c("NO", "GA", "NBI", "NBII", "BE"))

.predict_gamlss2 <- function(object, newdata, type, dots) {
  if (!type %in% c("response", "link", "parameter")) .agri_abort("gamlss2 supports response, link and parameter point predictions only.")
  if (length(dots) && (!identical(names(dots), "what"))) .agri_abort("Only the explicit 'what' parameter is supported for gamlss2 predictions.")
  pars <- attr(object$engine_fit, "agri_distribution_parameters")
  if (!is.null(newdata)) {
    fs <- attr(object$engine_fit, "agri_distribution_formulas")
    vars <- unique(unlist(lapply(fs, function(f) all.vars(f[[length(f)]]))))
    if (!is.data.frame(newdata) || any(!vars %in% names(newdata)) ||
        (length(vars) && anyNA(newdata[vars]))) .agri_abort("gamlss2 newdata must contain all distributional predictors with no missing values.")
  }
  what <- dots$what %||% "mu"
  if (!is.character(what) || length(what) != 1L || is.na(what) || !what %in% pars) .agri_abort("Requested gamlss2 parameter is not active.")
  if (type == "response" && (length(dots) || !.gamlss2_mu_is_mean(object$family)))
    .agri_abort("Response mean is not implemented for this family or parameter request; use type = 'parameter', what = explicitly.")
  pr <- stats::predict(object$engine_fit, newdata = newdata, parameter = what,
                        type = if (type == "link") "link" else "parameter", drop = TRUE)
  n <- if (is.null(newdata)) nrow(object$data) else nrow(newdata)
  if (!is.numeric(pr) || length(pr) != n || any(!is.finite(pr))) .agri_abort("gamlss2 prediction failed the numeric or row-count contract.")
  as.numeric(pr)
}

.gamlss2_quantile_residuals <- function(fit, n, seed) {
  ws <- character()
  r <- tryCatch(.with_seed(seed, withCallingHandlers(stats::residuals(fit, type = "quantile"),
    warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })), error = function(e) e)
  good <- !inherits(r, "error") && is.numeric(r) && length(r) == n && all(is.finite(r)) && !length(ws)
  list(status = if (good) "available" else "unavailable_or_review", seed = seed,
       randomized_quantile_residuals = if (good) as.numeric(r) else NULL,
       warnings = c(ws, if (inherits(r, "error")) conditionMessage(r)),
       note = "Native normalized quantile residuals; randomized for discrete or mixed responses. No fallback to response residuals.")
}
