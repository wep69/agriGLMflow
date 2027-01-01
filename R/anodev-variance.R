# Boundary tests are separate from fixed-effect Anodev and never select a model.
.variance_lr_stat <- function(ll0, ll1) {
  if (length(ll0) != 1L || length(ll1) != 1L || !all(is.finite(c(ll0, ll1))))
    stop("Nonfinite likelihood.")
  d <- 2 * (ll1 - ll0)
  if (d < -1e-7 * max(1, abs(ll0))) stop("Alternative likelihood is below the null beyond numerical tolerance.")
  max(0, d)
}

.variance_boot_summary <- function(stat, draws) {
  B <- length(draws)
  ok <- is.finite(draws)
  fail <- sum(!ok)
  k <- sum(draws[ok] >= stat - 1e-8)
  # Keep failed replicates in the denominator. Worst-case tail assignment
  # avoids pretending that a numerical failure is a non-rejection.
  lo <- (1 + k)/(B + 1)
  hi <- (1 + k + fail)/(B + 1)
  ci <- c(stats::binom.test(k, B)$conf.int[1L],
          stats::binom.test(k + fail, B)$conf.int[2L])
  list(B = B, successful = sum(ok), failed = fail, exceedances = k,
       p_lower = lo, p_upper = hi, mc_interval = ci,
       p = if (fail/B <= 0.05) hi else NA_real_)
}

.variance_fit_screen <- function(fit, X, Z, groups, y, offset) {
  opt <- fit@optinfo
  msg <- as.character(opt$conv$lme4$messages %||% character())
  singular <- lme4::isSingular(fit)
  other <- msg[!grepl("boundary (singular) fit", msg, fixed = TRUE)]
  if (!isTRUE(opt$conv$opt == 0) || length(other) ||
      any(!is.finite(lme4::fixef(fit, add.dropped = TRUE)))) stop("Alternative optimizer or estimability screen failed.")
  h <- .hessian_status(opt$derivs$Hessian)
  if (h %in% c("invalid", "non_positive_definite") || (!singular && h == "ill_conditioned"))
    stop("Alternative Hessian screen failed.")
  off <- as.numeric(lme4::getME(fit, "offset"))
  if (!length(off)) off <- rep(0, nrow(X))
  # Compare the realized design semantically: values, column order/names and
  # grouping levels/values. A column-rescaled refit (same model, see
  # agri_variance_test) legitimately differs in matrix attributes such as
  # 'assign' and in backticked column names, but not in these quantities.
  mm <- stats::model.matrix(fit)
  fl <- lme4::getME(fit, "flist")
  same_mm <- identical(dim(mm), dim(X)) &&
    identical(gsub("^`|`$", "", colnames(mm)), colnames(X)) &&
    isTRUE(all.equal(as.numeric(mm), as.numeric(X)))
  same_groups <- length(fl) == 1L &&
    identical(levels(fl[[1L]]), levels(groups[[1L]])) &&
    identical(as.character(fl[[1L]]), as.character(groups[[1L]]))
  if (!same_mm ||
      !isTRUE(all.equal(lme4::getME(fit, "Z"), Z)) ||
      !same_groups ||
      !isTRUE(all.equal(as.numeric(lme4::getME(fit, "y")), as.numeric(y))) ||
      !isTRUE(all.equal(off, offset)))
    stop("Alternative response, fixed or random design, or offset changed.")
  if (!isTRUE(lme4::getME(fit, "devcomp")$dims[["nAGQ"]] == 1L)) stop("Likelihood approximation changed.")
  ll <- stats::logLik(fit)
  if (!isTRUE(attr(ll, "df") == ncol(X) + 1L) || !is.finite(as.numeric(ll))) stop("Unexpected alternative likelihood parameter count.")
  list(ll = as.numeric(ll), singular = singular)
}

#' Test one random-intercept variance on the boundary
#' @param object Fitted agri_model using lme4 Poisson log-link GLMM.
#' @param method Explicit parametric null bootstrap or asymptotic mixture.
#' @param B Number of bootstrap replicates, at least 99.
#' @param seed Integer random seed.
#' @param language Language of notes, en or pt.
#' @return Standardized Anodev-style data frame with audit and variance_test attributes.
#' @details Development adapter for a single simple random intercept, unweighted
#' Poisson counts and Laplace likelihood. Null fixes variance to zero only for
#' hypothesis calibration; the original model and experimental grouping remain
#' unchanged. No model selection. Boundary fits are allowed only in this test.
#' Bootstrap failures are recorded and assigned to the tail conservatively;
#' more than five percent failures suppress the P value. The asymptotic mixture
#' is not a finite-sample guarantee. Other structures are blocked.
#' With an unscaled quantitative covariate (for example dose 0--90) and a weak
#' or boundary variance, lme4's convergence screen can fail on the realized
#' design ("nearly unidentifiable" / max|grad|) even though the model is
#' estimable. The alternative (variance >= 0) refit therefore also tries the
#' same fixed design with columns rescaled to unit root-mean-square, which is
#' a reparameterization with identical likelihood, fitted values and variance
#' component; the null GLM uses the rescaled design when rescaling is
#' indicated. Which attempt was used, the column scales and the original
#' fit's screen result are declared in the audit trail and in the
#' \code{variance_test} attribute, for the observed data and for every
#' bootstrap replicate. The optimizer screen itself is not relaxed.
#' @export
agri_variance_test <- function(object, method = c("bootstrap", "mixture"), B = 999L,
                               seed = 123L, language = "en") {
  method <- match.arg(method)
  language <- match.arg(language, c("en", "pt"))
  if (!inherits(object, "agri_model") || !identical(object$engine, "lme4") ||
      !inherits(object$engine_fit, "glmerMod")) .agri_abort("Variance test currently requires an lme4 Poisson GLMM.")
  .require_pkg("lme4", "boundary variance test")
  fit <- object$engine_fit
  fam <- stats::family(fit)
  if (fam$family != "poisson" || fam$link != "log") .agri_abort("Variance test currently supports Poisson with log link only.")
  if (length(setdiff(names(object$engine_args), c("nAGQ", "contrasts"))) || length(object$family_args))
    .agri_abort("Variance test does not support custom controls, weights, subsets, starts or other engine/family options.")
  if (!is.null(object$design) && !object$design$design %in% c("rcbd", "factorial", "generic", "crd"))
    .agri_abort("Variance test does not support hierarchical, crossed or repeated experimental designs.")
  cn <- lme4::getME(fit, "cnms"); groups <- lme4::getME(fit, "flist")
  if (length(cn) != 1L || length(groups) != 1L || !identical(unname(cn[[1L]]), "(Intercept)") ||
      length(lme4::getME(fit, "theta")) != 1L || !names(groups)[1L] %in% names(object$data))
    .agri_abort("Variance test requires one simple random intercept in a named grouping column.")
  group <- names(groups)[1L]
  if (!is.null(object$design) && length(object$design$blocking) &&
      !all(object$design$blocking %in% c(group, .fixed_block_terms(object$design))))
    .agri_abort("Declared block structure cannot be represented by this variance test.")
  if (!is.null(object$design) && length(object$design$experimental_units) &&
      !all(object$design$experimental_units %in% group))
    .agri_abort("Declared experimental units require a different variance test.")
  X <- stats::model.matrix(fit); Z <- lme4::getME(fit, "Z")
  mf <- stats::model.frame(fit); y <- stats::model.response(mf)
  offset <- as.numeric(lme4::getME(fit, "offset"))
  if (length(offset) == 0L) offset <- rep(0, nrow(X))
  w <- stats::model.weights(mf)
  if (nrow(X) != nrow(object$data) || !identical(rownames(mf), rownames(object$data)) ||
      !identical(as.character(groups[[1L]]), as.character(object$data[[group]])) ||
      !is.numeric(y) || !is.null(dim(y)) || any(!is.finite(y) | y < 0 | y != floor(y)) ||
      any(!is.finite(X)) || qr(X)$rank != ncol(X) || !is.null(attr(X, "col.dropped")) ||
      length(offset) != nrow(X) || any(!is.finite(offset)) || (!is.null(w) && any(w != 1)))
    .agri_abort("Variance test requires original complete rows, full rank, unweighted counts and aligned offsets.")
  .check_fixed_blocks(object$design, .nobars_fixed(stats::formula(fit)), object$data)
  ng <- nlevels(droplevels(groups[[1L]]))
  if (ng < 3L || sum(table(groups[[1L]]) >= 2L) < 3L) .agri_abort("At least three groups with replicated observations are required.")
  if (method == "mixture" && ng < 10L) .agri_abort("Asymptotic mixture blocked for fewer than 10 groups; request bootstrap.")
  if (method == "bootstrap" && (length(B) != 1L || !is.numeric(B) || !is.finite(B) || B < 99 || B != floor(B) || B > .Machine$integer.max ||
      length(seed) != 1L || !is.numeric(seed) || !is.finite(seed) || seed != floor(seed) || abs(seed) > .Machine$integer.max))
    .agri_abort("Bootstrap requires integer B >= 99 and an integer seed.")
  # Column rescaling of the realized fixed design. Dividing column j by its
  # root-mean-square (when that is far from 1) reparameterizes the same model:
  # likelihood, fitted values and the variance component are unchanged, but
  # the optimizer/Hessian screen is no longer dominated by covariate units
  # (e.g. dose 0-90 with a weak or boundary variance, where lme4 reports
  # "nearly unidentifiable" / max|grad| on the unscaled design). The screen
  # itself is not relaxed; both attempts must pass it in full.
  rms <- sqrt(colMeans(X^2))
  scales <- ifelse(is.finite(rms) & rms > 0 & (rms > 10 | rms < 0.1), rms, 1)
  names(scales) <- colnames(X)
  rescaling_indicated <- any(scales != 1)
  # Full equilibration as a fallback attempt when the primary attempt fails
  # its screen even though no column crossed the indication threshold.
  full_scales <- ifelse(is.finite(rms) & rms > 0, rms, 1)
  names(full_scales) <- colnames(X)
  scale_design <- function(s) sweep(X, 2L, s, "/")
  captured <- function(expr) {
    ws <- character()
    ans <- tryCatch(withCallingHandlers(force(expr), warning = function(w) {
      ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning")
    }, message = function(m) {
      if (grepl("boundary (singular) fit", conditionMessage(m), fixed = TRUE)) invokeRestart("muffleMessage")
    }), error = function(e) list(error = conditionMessage(e)))
    bad <- ws[!grepl("boundary (singular) fit", ws, fixed = TRUE)]
    if (length(bad)) ans$error <- paste(c(ans$error, bad), collapse = "; ")
    ans$warnings <- ws
    ans
  }
  # Null shares the realized fixed matrix and offset, with unit Poisson
  # dispersion; the rescaled design gives identical fitted values/likelihood.
  nullfit <- function(yy) {
    attempt <- function(Xa, rescaled) captured({
      z <- stats::glm.fit(Xa, yy, offset = offset, family = stats::poisson())
      if (!isTRUE(z$converged) || isTRUE(z$boundary) || z$rank != ncol(X) ||
          any(!is.finite(z$coefficients)) || any(!is.finite(z$fitted.values) | z$fitted.values <= 0))
        stop("Null GLM failed its convergence or estimability screen.")
      ll <- sum(stats::dpois(yy, z$fitted.values, log = TRUE))
      if (!is.finite(ll)) stop("Nonfinite null likelihood.")
      list(ll = ll, mu = z$fitted.values, rescaled = rescaled)
    })
    first <- if (rescaling_indicated) attempt(scale_design(scales), TRUE) else attempt(X, FALSE)
    if (is.null(first$error)) return(first)
    second <- if (rescaling_indicated) attempt(X, FALSE) else attempt(scale_design(full_scales), TRUE)
    if (is.null(second$error)) return(second)
    stop(paste("Null GLM failed its convergence or estimability screen.",
               first$error, second$error))
  }
  # Alternative refits reuse the native design matrices (or their declared
  # column rescaling), not a reconstructed or resampled data set.
  alternative_unscaled <- function(yy) {
    f <- lme4::refit(fit, newresp = yy)
    c(.variance_fit_screen(f, X, Z, groups, yy, offset), list(rescaled = FALSE))
  }
  alternative_scaled <- function(yy, s) {
    Xs <- scale_design(s)
    tmp <- c(y = ".agri_variance_y", offset = ".agri_variance_offset",
             group = ".agri_variance_group")
    taken <- c(colnames(X), group)
    while (any(tmp %in% taken)) tmp <- paste0(tmp, "_")
    d2 <- as.data.frame(Xs, check.names = FALSE)
    d2[[tmp[["y"]]]] <- yy
    d2[[tmp[["offset"]]]] <- offset
    d2[[tmp[["group"]]]] <- groups[[1L]]
    form <- stats::as.formula(sprintf(
      "%s ~ 0 + %s + offset(%s) + (1 | %s)", tmp[["y"]],
      paste(sprintf("`%s`", colnames(X)), collapse = " + "),
      tmp[["offset"]], tmp[["group"]]))
    beta0 <- lme4::fixef(fit, add.dropped = TRUE)
    theta0 <- lme4::getME(fit, "theta")
    starts <- list(NULL)
    if (length(beta0) == ncol(X) && all(is.finite(beta0)) && all(is.finite(theta0))) {
      starts <- list(list(theta = theta0, fixef = unname(beta0 * s)), NULL)
    }
    errors <- character()
    for (start in starts) {
      attempt <- captured({
        f <- if (is.null(start)) {
          lme4::glmer(form, data = d2, family = stats::poisson(), nAGQ = 1L)
        } else {
          lme4::glmer(form, data = d2, family = stats::poisson(), nAGQ = 1L,
                      start = start)
        }
        c(.variance_fit_screen(f, Xs, Z, groups, yy, offset),
          list(rescaled = TRUE))
      })
      if (is.null(attempt$error)) return(attempt)
      errors <- c(errors, attempt$error)
    }
    stop(paste(errors, collapse = "; "))
  }
  alternative <- function(yy) {
    attempts <- if (rescaling_indicated) {
      list(function() alternative_scaled(yy, scales), function() alternative_unscaled(yy))
    } else {
      list(function() alternative_unscaled(yy), function() alternative_scaled(yy, full_scales))
    }
    errors <- character()
    for (attempt_fn in attempts) {
      attempt <- captured(attempt_fn())
      if (is.null(attempt$error)) return(attempt)
      errors <- c(errors, attempt$error)
    }
    stop(paste("Alternative optimizer or estimability screen failed on both",
               "the realized and the column-rescaled design:",
               paste(errors, collapse = " | ")))
  }
  # The original fit's own screen is recorded, not used as a gate: with an
  # unscaled covariate it can fail on units alone while the rescaled refit of
  # the same model passes in full. The alternative likelihood must still not
  # fall materially below the original fit's likelihood.
  original_screen <- captured(.variance_fit_screen(fit, X, Z, groups, y, offset))
  original_ll <- suppressWarnings(as.numeric(stats::logLik(fit)))
  if (length(original_ll) != 1L || !is.finite(original_ll)) original_ll <- NA_real_
  observed <- captured({
    n <- nullfit(y); a <- alternative(y)
    if (is.finite(original_ll) &&
        a$ll < original_ll - 1e-6 * max(1, abs(original_ll)))
      stop("Alternative refit likelihood is below the original fit beyond numerical tolerance.")
    list(stat = .variance_lr_stat(n$ll, a$ll), null = n, alt = a)
  })
  if (!is.null(observed$error)) .agri_abort(paste("Observed variance hypothesis failed:", observed$error))
  D <- observed$stat
  reps <- NULL; summary <- NULL; bootstrap_rescaled <- NULL
  if (method == "bootstrap") {
    reps <- .with_seed(seed, lapply(seq_len(B), function(i) captured({
      yy <- stats::rpois(length(y), observed$null$mu)
      n <- nullfit(yy); a <- alternative(yy)
      list(stat = .variance_lr_stat(n$ll, a$ll), singular = a$singular,
           rescaled = isTRUE(a$rescaled), null_rescaled = isTRUE(n$rescaled))
    })))
    draws <- vapply(reps, function(z) if (!is.null(z$error)) NA_real_ else z$stat, numeric(1))
    summary <- .variance_boot_summary(D, draws)
    p <- summary$p
    bootstrap_rescaled <- sum(vapply(reps, function(z) isTRUE(z$rescaled), logical(1)))
    reps <- data.frame(rep = seq_len(B), statistic = draws,
      singular = vapply(reps, function(z) z$singular %||% NA, logical(1)),
      rescaled = vapply(reps, function(z) if (!is.null(z$error)) NA else isTRUE(z$rescaled), logical(1)),
      error = vapply(reps, function(z) z$error %||% "", character(1)),
      warnings = vapply(reps, function(z) paste(z$warnings, collapse = "; "), character(1)))
  } else p <- if (D <= 1e-8) 1 else 0.5 * stats::pchisq(D, 1, lower.tail = FALSE)
  rescaling <- list(
    indicated = rescaling_indicated, scales = scales,
    applied_observed = isTRUE(observed$alt$rescaled),
    null_rescaled_observed = isTRUE(observed$null$rescaled),
    bootstrap_rescaled_replicates = bootstrap_rescaled,
    original_screen = if (is.null(original_screen$error)) "passed" else "failed",
    original_screen_error = original_screen$error %||% "",
    original_loglik = original_ll,
    alternative_loglik = observed$alt$ll,
    note = paste("Alternative refit attempts the realized fixed design and the",
                 "same design with columns divided by the declared scales",
                 "(unit root-mean-square where indicated); both must pass the",
                 "full optimizer/Hessian/estimability screen. Rescaling is a",
                 "reparameterization: likelihood, fitted values and the",
                 "variance component are unchanged."))
  rescaled_any <- rescaling$applied_observed || rescaling$null_rescaled_observed ||
    isTRUE(bootstrap_rescaled > 0)
  row <- .anodev_row(paste0("(1 | ", group, ")"), component = "variance", scope = "random",
    status = if (is.finite(p)) "computed" else "failed", reason = if (is.finite(p)) "Boundary-specific test; random stratum retained in original fit." else "More than 5% bootstrap failures; P suppressed.",
    method = if (method == "bootstrap") "parametric_null_bootstrap" else "chi_square_mixture_0_1",
    df = 1, statistic = D, p = p, reduced = "variance = 0 (hypothesis only)", full = "variance >= 0")
  row <- .anodev_validate_rows(row, "boundary", object$engine)
  notes <- if (language == "pt") c("Hip\u00f3tese nula de vari\u00e2ncia zero na fronteira. O delineamento e o ajuste original n\u00e3o s\u00e3o alterados.",
    "Bootstrap param\u00e9trico sob a hip\u00f3tese nula, com matrizes fixas e aleat\u00f3rias originais. Falhas s\u00e3o atribu\u00eddas conservadoramente \u00e0 cauda; acima de 5% o valor de P \u00e9 omitido.",
    "A mistura assint\u00f3tica de massas qui-quadrado com 0 e 1 grau de liberdade \u00e9 uma aproxima\u00e7\u00e3o, n\u00e3o uma garantia para poucos blocos.") else c("Zero variance is a boundary null. The original design and model are unchanged.",
    "Parametric null bootstrap retains the original fixed and random matrices. Failures are assigned conservatively to the tail; P is suppressed above 5% failures.",
    "The asymptotic 0/1 df chi-square mixture is an approximation, not a guarantee with few groups.")
  if (rescaled_any) {
    notes <- c(notes, if (language == "pt")
      "Colunas do delineamento fixo foram reescaladas internamente (raiz quadrada m\\u00e9dia unit\\u00e1ria) para o reajuste alternativo; \\u00e9 uma reparametriza\\u00e7\\u00e3o com a mesma verossimilhan\\u00e7a e o mesmo componente de vari\\u00e2ncia, declarada na auditoria e no atributo variance_test."
      else
      "Fixed-design columns were rescaled internally (unit root-mean-square) for the alternative refit; this is a reparameterization with identical likelihood and variance component, declared in the audit trail and the variance_test attribute.")
  }
  warnings <- c(if (ng < 10L) "Few groups; null bootstrap calibration still requires caution.",
                if (method == "bootstrap" && B < 999L) "Fewer than 999 replicates; Monte Carlo precision is limited.")
  audit <- .audit_add(object$audit, "variance_test", method, paste("Group", group, "levels", ng, "P", p, "; no model selection."))
  audit <- .audit_add(audit, "variance_test/rescaling",
    if (rescaled_any) "applied" else "not_applied",
    sprintf("Column scales: %s. Observed alternative rescaled: %s; observed null rescaled: %s; bootstrap replicates rescaled: %s. Original fit screen: %s%s. %s",
            paste(sprintf("%s=%s", names(scales), format(scales, digits = 6)), collapse = ", "),
            rescaling$applied_observed, rescaling$null_rescaled_observed,
            if (is.null(bootstrap_rescaled)) "not applicable (mixture)" else sprintf("%d of %d", bootstrap_rescaled, B),
            rescaling$original_screen,
            if (nzchar(rescaling$original_screen_error)) paste0(" (", rescaling$original_screen_error, ")") else "",
            rescaling$note),
    status = if (rescaling$original_screen == "failed") "warning" else "info")
  if (!is.null(summary)) audit <- .audit_add(audit, "variance_test/bootstrap", "replicates", paste("B", B, "seed", seed, "failed", summary$failed, "p bounds", summary$p_lower, summary$p_upper), status = if (summary$failed) "warning" else "info")
  for (msg in warnings) audit <- .audit_add(audit, "variance_test/warning", "recorded", msg, status = "warning")
  attr(row, "audit") <- audit
  attr(row, "agri_anodev") <- list(type = "boundary", test = row$test, engine = object$engine, family = object$family,
    component = "variance", schema_version = "1.0", row_status_counts = table(row$status),
    deviance_definition = "boundary LR statistic; not a deviance partition", language = language, notes = notes, warnings = warnings, multiplicity = "single prespecified hypothesis", validation = "development; numerical validation pending")
  attr(row, "variance_test") <- list(group = group, groups = ng, seed = if (method == "bootstrap") seed else NULL,
    likelihood_null = observed$null$ll, likelihood_full = observed$alt$ll, boundary_full = observed$alt$singular,
    rescaling = rescaling,
    bootstrap = summary, replicates = reps, engine_version = .package_version_safe("lme4"))
  row
}
