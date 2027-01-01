# Fixed reference linear functionals and explicitly defined nonlinear contrasts.
.bootstrap_functionals <- function(x, means, contrasts, ratios, odds_ratios) {
  ids <- colnames(x$matrix)
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids) || any(!nzchar(ids)))
    .agri_abort("Bootstrap targets require unique identifiers.")
  matrix_check <- function(w, columns, label) {
    if (!is.matrix(w) || !is.numeric(w) || !nrow(w) || any(!is.finite(w)) ||
        is.null(rownames(w)) || anyNA(rownames(w)) || any(!nzchar(rownames(w))) || anyDuplicated(rownames(w)) ||
        is.null(colnames(w)) || anyDuplicated(colnames(w)) || !setequal(colnames(w), columns))
      .agri_abort(paste(label, "requires a finite numeric matrix with unique named rows and all target columns."))
    w[, columns, drop = FALSE]
  }
  if (is.null(means)) {
    if (!is.null(contrasts) || !is.null(ratios) || !is.null(odds_ratios))
      .agri_abort("Specify fixed reference means before requesting their contrasts or ratios.")
    return(list(ids = ids, kind = rep(x$statistic, length(ids)), apply = function(z) stats::setNames(as.numeric(z), ids)))
  }
  if (!identical(x$statistic, "prediction") && !(identical(x$statistic, "extended") && identical(x$estimand_request$type, "response"))) .agri_abort("Reference means require prediction bootstrap draws.")
  W <- matrix_check(means, ids, "means")
  if (any(W < 0) || any(abs(rowSums(W) - 1) > 1e-10))
    .agri_abort("Each mean requires nonnegative weights summing to one.")
  mn <- rownames(W)
  C <- if (is.null(contrasts)) NULL else matrix_check(contrasts, mn, "contrasts")
  if (!is.null(C) && (any(abs(rowSums(C)) > 1e-10) || any(rowSums(abs(C)) == 0)))
    .agri_abort("Contrast coefficients must sum to zero and cannot all be zero.")
  pair_check <- function(z) {
    if (is.null(z)) return(NULL)
    if (!is.matrix(z) || !is.character(z) || ncol(z) != 2L || !nrow(z) || anyNA(z) ||
        is.null(rownames(z)) || anyNA(rownames(z)) || any(!nzchar(rownames(z))) || anyDuplicated(rownames(z)) ||
        !all(z %in% mn) || any(z[, 1] == z[, 2]))
      .agri_abort("Ratios require a named two-column character matrix of numerator and denominator mean identifiers.")
    z
  }
  Q <- pair_check(ratios); O <- pair_check(odds_ratios)
  if (!is.null(O) && !isTRUE(x$model$response$type %in% c("binary", "binomial_count"))) {
    # Native family labels cover grouped binomial and beta-binomial models.
    if (!x$model$family %in% c("binomial", "betabinomial", "beta_binomial"))
      .agri_abort("Odds ratios require a supported binomial probability model.")
  }
  out_ids <- c(mn, rownames(C), rownames(Q), rownames(O))
  if (anyDuplicated(out_ids)) .agri_abort("Mean and contrast identifiers must be globally unique.")
  kinds <- c(rep("reference_mean", length(mn)), rep("difference", NROW(C)), rep("ratio", NROW(Q)), rep("odds_ratio", NROW(O)))
  f <- function(z) {
    m <- stats::setNames(as.numeric(W %*% as.numeric(z)), mn)
    dif <- if (is.null(C)) numeric() else as.numeric(C %*% m)
    rat <- if (is.null(Q)) numeric() else {
      a <- m[Q[, 1]]; b <- m[Q[, 2]]
      ifelse(a > 0 & b > 0, a / b, NA_real_)
    }
    odd <- if (is.null(O)) numeric() else {
      a <- m[O[, 1]]; b <- m[O[, 2]]
      ifelse(a > 0 & a < 1 & b > 0 & b < 1, (a / (1 - a)) / (b / (1 - b)), NA_real_)
    }
    stats::setNames(c(m, dif, rat, odd), out_ids)
  }
  list(ids = out_ids, kind = kinds, apply = f)
}

.bootstrap_jackknife <- function(x, fun) {
  if (!identical(x$type, "cluster")) .agri_abort("BCa is not enabled for parametric bootstrap.")
  plan <- .bootstrap_plan(x$model, "cluster", x$unit)
  groups <- plan$strata
  if (identical(plan$mode, "stratified_independent_rows")) {
    if (length(groups) != 1L) .agri_abort("BCa for multiple sampling strata requires a separate acceleration estimator.")
    groups <- as.list(groups[[1L]])
    names(groups) <- rownames(x$model$data)[unlist(groups, use.names = FALSE)]
  } else if (!identical(plan$mode, "whole_random_blocks")) .agri_abort("Unsupported BCa sampling plan.")
  if (length(groups) < 10L) .agri_abort("BCa requires at least ten independent deletion units in this implementation.")
  ledger <- data.frame(unit = names(groups) %||% as.character(seq_along(groups)), status = "ok", reason = "", warnings = "", stringsAsFactors = FALSE)
  ans <- matrix(NA_real_, length(groups), length(fun$ids), dimnames = list(NULL, fun$ids))
  for (i in seq_along(groups)) {
    d <- x$model$data[-groups[[i]], , drop = FALSE]
    if (identical(plan$mode, "whole_random_blocks")) d[[plan$unit]] <- droplevels(factor(d[[plan$unit]]))
    warns <- character()
    v <- tryCatch(withCallingHandlers({
      m <- agri_refit(x$model, data = d)
      mf <- stats::model.frame(m$engine_fit)
      if (!identical(m$engine, x$model$engine) || !identical(m$family, x$model$family) ||
          nrow(mf) != nrow(d) || !identical(rownames(mf), rownames(d)) || !.model_admissible(m))
        .agri_abort("Jackknife refit is inadmissible or changed row/model identity.")
      z <- .bootstrap_stat(m, x$statistic, x$reference, x$prediction_type)
      if (!identical(names(z), names(x$target)) || length(z) != length(x$target))
        .agri_abort("Jackknife target identity changed.")
      y <- fun$apply(z)
      if (any(!is.finite(y))) .agri_abort("Jackknife functional is nonfinite.")
      y
    }, warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }), error = identity)
    ledger$warnings[i] <- paste(unique(warns), collapse = " | ")
    if (inherits(v, "error")) { ledger$status[i] <- "failed"; ledger$reason[i] <- conditionMessage(v) } else ans[i, ] <- v
  }
  list(matrix = ans, ledger = ledger)
}

.bootstrap_interval_limits <- function(draws, target, level, method, jack = NULL) {
  probs <- c((1 - level) / 2, (1 + level) / 2)
  fail <- function(reason) list(ci = c(NA_real_, NA_real_), z0 = NA_real_, acceleration = NA_real_, reason = reason, tail_lower = NA_real_, tail_upper = NA_real_)
  z0 <- a <- NA_real_
  if (!length(draws) || any(!is.finite(draws)) || !is.finite(target) || length(unique(draws)) < 2L)
    return(fail("Degenerate or nonfinite bootstrap distribution."))
  if (method == "bca") {
    if (length(jack) < 10L || any(!is.finite(jack))) return(fail("Complete independent-unit jackknife required."))
    p <- mean(draws < target)
    if (p <= 0 || p >= 1) return(fail("BCa bias correction is infinite."))
    z0 <- stats::qnorm(p)
    u <- mean(jack) - jack
    s <- max(abs(u))
    if (!is.finite(s) || s == 0) return(fail("BCa acceleration is undefined."))
    u <- u / s
    a <- sum(u^3) / (6 * sum(u^2)^1.5)
    z <- z0 + stats::qnorm(probs)
    den <- 1 - a * z
    if (any(den <= 0)) return(fail("BCa transformation crosses a singularity."))
    probs <- stats::pnorm(z0 + z / den)
  }
  if (any(!is.finite(probs)) || probs[1] >= probs[2] || min(probs[1], 1 - probs[2]) * length(draws) < 10)
    return(fail("Insufficient effective replicates in the requested tails."))
  list(ci = unname(stats::quantile(draws, probs, type = 6)), z0 = z0, acceleration = a, reason = "",
       tail_lower = probs[1] * length(draws), tail_upper = (1 - probs[2]) * length(draws))
}


# Transformed / t intervals from stored draws.
# transformed: Wald on the logit scale only for a probability estimand
# whose target and draws all lie in (0, 1); on the log scale for ratios
# and for positive estimands reaching >= 1 (e.g. a reference mean of 45,
# which is not a probability and must never be sent through qlogis);
# identity for differences and for any estimand whose draws leave the
# log/logit domain (declared in the transform field). The transform is
# only ever evaluated inside its domain, so no NaN warning can arise.
# t: t critical value with df = independent
# units - 1, the few-blocks inflation; df = Inf is the normal limit and
# is only used when the unit count is unknown (parametric plans).
.bootstrap_interval_limits_wald <- function(draws, target, level, method, df = Inf, kind = "") {
  fail <- function(reason) list(ci = c(NA_real_, NA_real_), z0 = NA_real_,
    acceleration = NA_real_, reason = reason, tail_lower = NA_real_, tail_upper = NA_real_)
  if (!length(draws) || any(!is.finite(draws)) || !is.finite(target) ||
      length(unique(draws)) < 2L)
    return(fail("Degenerate or nonfinite bootstrap distribution."))
  if (length(draws) < 50L) return(fail("Wald-type intervals require at least 50 successful replicates."))
  alpha <- 1 - level
  if (method == "t") {
    if (is.finite(df) && df < 1L) return(fail("t interval requires at least two independent units."))
    crit <- if (is.finite(df)) stats::qt(1 - alpha / 2, df = df) else stats::qnorm(1 - alpha / 2)
    ci <- target + c(-1, 1) * crit * stats::sd(draws)
    return(list(ci = ci, z0 = NA_real_, acceleration = NA_real_,
      reason = "", tail_lower = NA_real_, tail_upper = NA_real_))
  }
  # transformed: choose by estimand domain, in this order.
  # 1. A difference stays on the identity scale even when positive.
  # 2. A ratio / odds ratio is positive by construction: log.
  # 3. A probability (reference mean with target and every draw in
  #    (0, 1)): logit. Draws escaping (0, 1) disqualify the logit.
  # 4. Any other positive estimand reaching >= 1 (target >= 1 or some
  #    draw >= 1), e.g. a count/continuous reference mean above one:
  #    log -- qlogis() there is outside its domain and produced NaNs.
  # Anything else (draws crossing zero, positive values confined below
  # one without a probability kind) keeps the identity scale.
  if (kind %in% c("ratio", "odds_ratio") && target > 0 && all(draws > 0)) {
    g <- log; inv <- exp; scale <- "log"
  } else if (kind == "reference_mean" && target > 0 && target < 1 &&
             all(draws > 0) && all(draws < 1)) {
    g <- stats::qlogis; inv <- stats::plogis; scale <- "logit"
  } else if (!kind %in% c("difference") && target > 0 && all(draws > 0) &&
             (target >= 1 || any(draws >= 1))) {
    g <- log; inv <- exp; scale <- "log"
  } else {
    g <- identity; inv <- identity; scale <- "identity (estimand domain admits no log/logit)"
  }
  gd <- g(draws); gt <- g(target)
  if (any(!is.finite(gd)) || !is.finite(gt)) return(fail("Transformed draws are nonfinite."))
  crit <- stats::qnorm(1 - alpha / 2)
  ci <- inv(gt + c(-1, 1) * crit * stats::sd(gd))
  list(ci = ci, z0 = NA_real_, acceleration = NA_real_, reason = "",
       tail_lower = NA_real_, tail_upper = NA_real_, transform = scale)
}

#' Pointwise bootstrap intervals for fixed-reference estimands
#' @param object An agri_bootstrap result.
#' @param method Percentile, BCa, transformed (Wald on a log/logit scale
#'   chosen by the estimand domain, using the bootstrap SE on that scale)
#'   or t (estimate plus/minus t critical value with independent-units
#'   minus one df times the bootstrap SE; normal when units are unknown).
#'   BCa requires a supported nonparametric plan.
#' @param level Confidence level strictly between zero and one.
#' @param means Optional matrix of named fixed reference weights, columns keyed by prediction row identifiers.
#' @param contrasts Optional named matrix of zero-sum coefficients on those means.
#' @param ratios,odds_ratios Optional two-column character matrices of numerator and denominator mean identifiers.
#' @return A recorded interval data frame with bootstrap metadata and failure ledgers in attributes.
#' @export
agri_bootstrap_intervals <- function(object, method = c("percentile", "bca", "transformed", "t"), level = 0.95,
                                     means = NULL, contrasts = NULL, ratios = NULL, odds_ratios = NULL) {
  if (!inherits(object, "agri_bootstrap")) .agri_abort("Supply an agri_bootstrap result.")
  method <- match.arg(method)
  if (identical(object$estimand_request$operation, "cld")) .agri_abort("Decision stability draws are not continuous estimands for bootstrap intervals.")
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    .agri_abort("level must be strictly between zero and one.")
  if (!is.matrix(object$matrix) || ncol(object$matrix) != length(object$target) ||
      nrow(object$matrix) != object$successful || nrow(object$ledger) != object$R ||
      !identical(rownames(object$matrix), as.character(object$ledger$replicate[object$ledger$status == "ok"])))
    .agri_abort("Bootstrap draws and replicate ledger are inconsistent.")
  f <- .bootstrap_functionals(object, means, contrasts, ratios, odds_ratios)
  target <- f$apply(object$target)
  if (any(!is.finite(target))) .agri_abort("Original estimand is outside its domain.")
  draws <- matrix(NA_real_, nrow(object$matrix), length(target), dimnames = list(rownames(object$matrix), f$ids))
  if (nrow(draws)) for (i in seq_len(nrow(draws))) draws[i, ] <- f$apply(object$matrix[i, ])
  ok <- if (nrow(draws)) apply(is.finite(draws), 1L, all) else logical()
  ledger <- object$ledger
  bad <- match(rownames(draws)[!ok], as.character(ledger$replicate))
  ledger$status[bad] <- "functional"; ledger$reason[bad] <- "At least one transformed estimand is outside its domain."
  draws <- draws[ok, , drop = FALSE]
  n <- nrow(draws); rate <- n / object$R
  jack <- NULL
  if (method == "bca") {
    if (!identical(object$type, "cluster")) .agri_abort("BCa is not enabled for parametric bootstrap.")
    if (n == object$R) jack <- .bootstrap_jackknife(object, f)
  }
  tab <- data.frame(estimand = f$ids, kind = f$kind, estimate = as.numeric(target),
    lower.CL = NA_real_, upper.CL = NA_real_, SE = NA_real_, bias = NA_real_, z0 = NA_real_, acceleration = NA_real_,
    tail_lower = NA_real_, tail_upper = NA_real_, successful = n, requested = object$R, success_rate = rate, status = "blocked", reason = "", stringsAsFactors = FALSE)
  for (j in seq_len(nrow(tab))) {
    if (rate < 0.95 || (method == "bca" && n != object$R)) {
      tab$reason[j] <- "Replicate success gate not met."; next
    }
    if (n > 1L) { tab$SE[j] <- stats::sd(draws[, j]); tab$bias[j] <- mean(draws[, j]) - target[j] }
    z <- if (method %in% c("transformed", "t"))
      .bootstrap_interval_limits_wald(draws[, j], target[j], level, method,
        df = if (is.finite(object$n_units %||% NA)) object$n_units - 1L else Inf,
        kind = f$kind[j])
    else .bootstrap_interval_limits(draws[, j], target[j], level, method, if (!is.null(jack)) jack$matrix[, j] else NULL)
    tab$lower.CL[j] <- z$ci[1]; tab$upper.CL[j] <- z$ci[2]; tab$z0[j] <- z$z0; tab$acceleration[j] <- z$acceleration
    tab$tail_lower[j] <- z$tail_lower; tab$tail_upper[j] <- z$tail_upper
    tab$reason[j] <- z$reason
    if (!nzchar(z$reason)) tab$status[j] <- if (object$R < 1000L) "preliminary" else "pending_calibration"
  }
  attr(tab, "agri_inference") <- list(method = method, confidence_level = level,
    n_units = object$n_units, few_blocks = is.finite(object$n_units %||% NA) && object$n_units < 5L,
    calibration = "Coverage measured by the internal calibration harness for declared RCBD scenarios; scenario evidence, not a universal guarantee. Few independent units (< 5) undercover for every method.",  interval_adjustment = "none (pointwise)",
    family = object$model$family, link = object$model$link, engine = object$model$engine,
    sampling = object$sampling, seed = object$seed, note = c("Intervals concern the specified estimand, not individual future observations. No P values or simultaneous coverage.",
    if (identical(object$statistic, "inference")) "The original emmeans estimand is repeated, not replaced by an arithmetic response mean." else "Reference means average response predictions; ratios of averages are not automatically emmeans link-scale contrasts.",
    if (identical(object$statistic, "inference")) "Refits repeat the original emmeans estimand on the fixed design. Quantile interpolation uses type 6. Coverage pending local calibration." else if (identical(object$model$engine, "GLMMadaptive")) "GLMMadaptive uses backend marginal prediction. Quantile interpolation uses type 6. Coverage pending local calibration." else if (identical(object$statistic, "extended")) "Natural distribution parameters, centiles or probabilities conditional on fixed covariates. Quantile interpolation uses type 6. Coverage pending local calibration." else "Mixed predictions set random effects to zero; no population integration. Quantile interpolation uses type 6. Coverage pending local calibration."))
  attr(tab, "agri_bootstrap_ledger") <- ledger
  if (!is.null(object$estimand_map)) attr(tab, "agri_bootstrap_estimand_map") <- object$estimand_map
  attr(tab, "agri_jackknife_ledger") <- if (!is.null(jack)) jack$ledger else NULL
  attr(tab, "agri_bootstrap_functionals") <- list(means = means, contrasts = contrasts, ratios = ratios, odds_ratios = odds_ratios)
  tab
}
