# Numeric screening is not a proof of identifiability or model adequacy.
.fit_probe <- function(expr) {
  tryCatch(suppressWarnings(force(expr)), error = function(e) NULL)
}

.hessian_status <- function(H) {
  if (is.null(H)) return("not_assessed")
  if (!is.matrix(H) || !is.numeric(H) || !nrow(H) || nrow(H) != ncol(H) ||
      any(!is.finite(H))) return("invalid")
  ev <- .fit_probe(eigen((H + t(H))/2, symmetric = TRUE, only.values = TRUE)$values)
  if (is.null(ev)) return("invalid")
  if (min(ev) <= 0) return("non_positive_definite")
  if (min(ev) / max(ev) < sqrt(.Machine$double.eps)) return("ill_conditioned")
  "positive_definite"
}

.fit_coefficients <- function(fit, engine) {
  switch(engine,
    lme4 = .fit_probe(lme4::fixef(fit, add.dropped = TRUE)),
    glmmTMB = .fit_probe(unlist(glmmTMB::fixef(fit), use.names = TRUE)),
    GLMMadaptive = .fit_probe(c(GLMMadaptive::fixef(fit), fit$gammas)),
    brms = .fit_probe({ fx <- brms::fixef(fit); stats::setNames(fx[, "Estimate"], rownames(fx)) }),
    gamlss2 = .fit_probe(unlist(stats::coef(fit), use.names = TRUE)),
    gamlss = .fit_probe(unlist(lapply(fit$parameters, function(p) fit[[paste0(p, ".coefficients")]]), use.names = TRUE)),
    .fit_probe(stats::coef(fit)))
}

.fit_separation <- function(fit, engine, warnings) {
  # GLMM binomial separation screen (Phase F): fitted probabilities at the
  # boundary together with large fixed-effect estimates. This is a screen,
  # not the LP check; the remedy is a declared prior, never dropping the
  # separating term or the random structure.
  if (engine %in% c("glmmTMB", "lme4", "GLMMadaptive", "brms")) {
    fam <- .fit_probe(stats::family(fit)$family)
    if (!identical(fam, "binomial")) return(list(status = "not_applicable_or_not_assessed"))
    mu <- .fit_probe(as.numeric(stats::fitted(fit)))
    cf <- .fit_coefficients(fit, engine)
    boundary <- is.numeric(mu) && length(mu) && any(mu < 1e-6 | mu > 1 - 1e-6)
    large <- is.numeric(cf) && length(cf) && any(abs(cf) > 10, na.rm = TRUE)
    suspect <- boundary && (large || any(grepl("separat|numerically 0 or 1", warnings, ignore.case = TRUE)))
    return(list(status = if (suspect) "suspected" else "not_detected_by_screen",
      method = "GLMM boundary screen (fitted probabilities + coefficient magnitude)",
      note = if (suspect) paste("Binomial GLMM separation suspected: the unpenalised MLE may be",
        "non-finite. Declare a weakly-informative prior (glmmTMB engine_args$separation_prior,",
        "or engine = 'brms' with declared priors); do not drop the separating term or random structure.")
        else "Screen only; absence of boundary fits is not proof of overlap."))
  }
  if (!engine %in% c("stats", "brglm2") || !inherits(fit, "glm") ||
      !identical(fit$family$family, "binomial")) return(list(status = "not_applicable_or_not_assessed"))
  suspect <- isTRUE(fit$boundary) || any(grepl("numerically 0 or 1|separat", warnings, ignore.case = TRUE))
  ans <- list(status = if (suspect) "suspected" else "not_assessed", method = "backend warnings/boundary")
  if (!fit$family$link %in% c("logit", "probit", "cloglog")) return(ans)
  if (!requireNamespace("detectseparation", quietly = TRUE)) {
    ans$note <- "Install optional package 'detectseparation' for a linear-programming separation check. Absence of a warning is not evidence of overlap."
    return(ans)
  }
  ans$version <- .package_version_safe("detectseparation")
  # glm stores grouped responses as proportions with trial totals in prior.weights.
  # Use the actual fitted rows, offsets and weights, not the original raw data.
  ds <- .fit_probe({
    X <- stats::model.matrix(fit)
    if (is.null(fit$y) || !is.numeric(fit$y) || !is.null(dim(fit$y)) ||
        length(fit$y) != nrow(X) || fit$rank < ncol(X)) NULL else
      detectseparation::detect_separation(x = X, y = fit$y,
        weights = fit$prior.weights, offset = fit$offset,
        family = fit$family, intercept = isTRUE(attr(stats::terms(fit), "intercept") == 1L))
  })
  cf <- .fit_probe(stats::coef(ds))
  if (is.numeric(cf) && length(cf) && !anyNA(cf)) {
    ans$status <- if (any(is.infinite(cf))) "detected" else if (all(is.finite(cf))) "not_detected" else ans$status
    ans$method <- "detectseparation linear programming"
    ans$infinite_components <- names(cf)[is.infinite(cf)]
  } else ans$note <- "Formal separation check was unavailable or failed; inspect backend warnings."
  ans
}

.fit_with_audit <- function(expr, audit, engine, family) {
  ws <- character()
  fit <- tryCatch(withCallingHandlers(force(expr), warning = function(w) {
    ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning")
  }), error = function(e) {
    failed <- .audit_add(audit, "fit", "failed", conditionMessage(e), status = "error")
    for (w in ws) failed <- .audit_add(failed, "backend warning", "recorded", w, status = "warning")
    stop(structure(list(message = conditionMessage(e), call = NULL, parent = e,
                        engine = engine, family = family, warnings = ws, audit = failed),
                   class = c("agri_fit_error", "error", "condition")))
  })
  list(fit = fit, warnings = ws)
}

.model_admissible <- function(object) {
  isTRUE(object$convergence$admissible %||% object$convergence$ok)
}

.require_admissible <- function(object, operation) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  if (identical(object$engine, "gamlss2")) .agri_abort(sprintf("%s is not enabled for the experimental gamlss2 adapter; this operation remains blocked; use the dedicated distributional prediction or explicit Anodev interfaces where supported.", operation))
  if (identical(object$engine, "brms")) .agri_abort(sprintf(paste0("%s is a frequentist operation and is not enabled for Bayesian brms fits in this phase; ",
    "posterior summaries must not be relabelled as P values or compact letters. Use agri_predict() ",
    "(posterior expected values, typical vs population-marginal) and PSIS-LOO comparison instead."), operation))
  if (!.model_admissible(object)) {
    .agri_abort(sprintf("%s blocked: model is not admissible for inference. Inspect agri_check_convergence() and the audit; refit explicitly. %s",
                       operation, paste(object$convergence$messages, collapse = " ")))
  }
  invisible(TRUE)
}

# Only inspect variance blocks, never interpret a zero off-diagonal covariance
# as a variance at the boundary. Correlation rank is invariant to unit scaling.
.random_covariance_screen <- function(fit, engine) {
  blocks <- switch(engine,
    glmmTMB = .fit_probe({ v <- glmmTMB::VarCorr(fit); c(v$cond, v$zi, v$disp) }),
    lme4 = .fit_probe(as.list(lme4::VarCorr(fit))),
    GLMMadaptive = .fit_probe(list(fit$D)), NULL)
  blocks <- Filter(function(x) is.matrix(x) && nrow(x) > 0L && nrow(x) == ncol(x), blocks)
  if (!length(blocks)) return(list(status = "not_assessed", variances = numeric(), near_zero = FALSE))
  vars <- unlist(lapply(blocks, diag), use.names = FALSE)
  status <- vapply(blocks, function(V) {
    if (any(!is.finite(V)) || any(diag(V) < 0)) return("invalid")
    if (any(diag(V) == 0)) return("boundary_or_rank_warning")
    C <- .fit_probe(stats::cov2cor(V))
    if (is.null(C)) return("invalid")
    ev <- .fit_probe(eigen(C, symmetric = TRUE, only.values = TRUE)$values)
    if (is.null(ev) || any(!is.finite(ev))) return("invalid")
    if (min(ev) <= sqrt(.Machine$double.eps) * max(ev)) return("boundary_or_rank_warning")
    "no_rank_warning_detected"
  }, character(1))
  list(status = if (any(status == "invalid")) "invalid" else if (any(status == "boundary_or_rank_warning"))
       "boundary_or_rank_warning" else "no_rank_warning_detected", block_status = status,
       variances = vars, near_zero = any(is.finite(vars) & vars < 1e-8),
       note = "Absolute variance threshold 1e-8 is descriptive and scale dependent; zero covariances alone do not imply singularity.")
}
