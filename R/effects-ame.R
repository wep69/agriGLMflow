# Average marginal effects by standardization over the observed rows
# (Fase D). The focal variable is set counterfactually for every observed
# row; all other covariates, blocks and units stay as observed. For
# zero-inflated/hurdle fits the prediction is the unconditional mean
# (zero process included), unlike conditional-component reference-grid
# means. Standard errors are delta-method, numeric gradient with respect
# to the fixed-effect coefficients (conditional and zero blocks treated
# as block-diagonal when the backend reports them separately); random
# effects are integrated (population) or set to zero (typical), never
# silently reinterpreted.

.ame_predict <- function(object, newdata, target) {
  type <- if (identical(target, "population")) "population_marginal" else "typical"
  as.numeric(agri_predict(object, newdata = newdata, type = type))
}

# Fixed-effect coefficient vector + covariance + design matrices for the
# supported engines/families; NULL when delta SEs are not available.
.ame_beta_setup <- function(object) {
  if (!object$family %in% .population_marginal_families) return(NULL)
  fit <- object$engine_fit
  data <- object$data
  if (object$engine == "stats") {
    beta <- stats::coef(fit)
    V <- try(stats::vcov(fit), silent = TRUE)
    if (inherits(V, "try-error") || any(!is.finite(beta))) return(NULL)
    tt <- stats::delete.response(stats::terms(fit))
    list(beta = beta, V = as.matrix(V), terms_cond = tt, terms_zi = NULL,
         beta_zi = NULL, contrasts = fit$contrasts)
  } else if (object$engine == "glmmTMB") {
    fe <- glmmTMB::fixef(fit)
    beta <- fe$cond
    V <- try(stats::vcov(fit)$cond, silent = TRUE)
    if (inherits(V, "try-error") || any(!is.finite(beta))) return(NULL)
    beta_zi <- fe$zi
    V_zi <- if (length(beta_zi)) try(stats::vcov(fit)$zi, silent = TRUE) else NULL
    if (length(beta_zi) && inherits(V_zi, "try-error")) return(NULL)
    terms_cond <- stats::delete.response(fit$modelInfo$terms$cond$fixed)
    terms_zi <- if (length(beta_zi)) stats::delete.response(fit$modelInfo$terms$zi$fixed) else NULL
    # Joint vector (cond, zi) with block-diagonal covariance: glmmTMB
    # reports the blocks separately; the approximation is declared.
    beta_all <- c(beta, beta_zi)
    V_all <- matrix(0, length(beta_all), length(beta_all))
    V_all[seq_along(beta), seq_along(beta)] <- as.matrix(V)
    if (length(beta_zi)) {
      idx <- length(beta) + seq_along(beta_zi)
      V_all[idx, idx] <- as.matrix(V_zi)
    }
    list(beta = beta_all, V = V_all, n_cond = length(beta),
         terms_cond = terms_cond, terms_zi = terms_zi, contrasts = NULL)
  } else if (object$engine == "lme4") {
    beta <- lme4::fixef(fit)
    V <- try(as.matrix(stats::vcov(fit)), silent = TRUE)
    if (inherits(V, "try-error") || any(!is.finite(beta))) return(NULL)
    tt <- stats::delete.response(stats::terms(fit))
    list(beta = beta, V = V, terms_cond = tt, terms_zi = NULL,
         beta_zi = NULL, contrasts = NULL)
  } else {
    NULL
  }
}

# Standardized mean prediction as a function of the fixed coefficients.
# eta(beta) = X beta + offset_residual, where the residual (offset and
# any backend constant) is recovered at the fitted coefficients so the
# function reproduces agri_predict() exactly at beta = beta_hat.
.ame_mean_function <- function(object, setup, newdata, target) {
  X <- stats::model.matrix(setup$terms_cond, newdata,
                           contrasts.arg = setup$contrasts)
  n_cond <- setup$n_cond %||% length(setup$beta)
  beta_cond <- setup$beta[seq_len(n_cond)]
  if (ncol(X) != n_cond || !identical(colnames(X), names(beta_cond))) {
    # Column order/names must match the fitted coefficients exactly;
    # otherwise the gradient would perturb the wrong parameters.
    if (ncol(X) == n_cond && setequal(colnames(X), names(beta_cond))) {
      X <- X[, names(beta_cond), drop = FALSE]
    } else {
      return(NULL)
    }
  }
  eta_hat <- as.numeric(stats::predict(object$engine_fit, newdata = newdata,
                                       type = "link", re.form = NA))
  if (object$engine == "stats") {
    eta_hat <- as.numeric(stats::predict(object$engine_fit, newdata = newdata, type = "link"))
  }
  offset_resid <- eta_hat - as.numeric(X %*% beta_cond)
  Xz <- NULL; offset_z <- NULL
  zero <- .zero_process_info(object)
  if (zero$mechanism != "none") {
    if (is.null(setup$terms_zi)) return(NULL)
    Xz <- stats::model.matrix(setup$terms_zi, newdata)
    beta_zi <- setup$beta[-seq_len(n_cond)]
    if (ncol(Xz) != length(beta_zi)) return(NULL)
    if (!identical(colnames(Xz), names(beta_zi))) {
      if (setequal(colnames(Xz), names(beta_zi))) Xz <- Xz[, names(beta_zi), drop = FALSE] else return(NULL)
    }
    zlink_hat <- as.numeric(stats::predict(object$engine_fit, newdata = newdata,
                                           type = "zlink", re.form = NA))
    offset_z <- zlink_hat - as.numeric(Xz %*% beta_zi)
  }
  ri <- if (identical(target, "population")) .random_intercept_sd(object) else NULL
  gh <- if (!is.null(ri) && ri$sd > 0) .gauss_hermite(61L) else NULL
  function(beta) {
    eta <- as.numeric(X %*% beta[seq_len(n_cond)]) + offset_resid
    zprob <- NULL
    if (!is.null(Xz)) {
      zprob <- stats::plogis(as.numeric(Xz %*% beta[-seq_len(n_cond)]) + offset_z)
    }
    if (is.null(gh)) {
      return(mean(.conditional_mean_from_eta(object, eta, zprob)))
    }
    M <- outer(eta, ri$sd * gh$x, "+")
    vals <- .conditional_mean_from_eta(object, M, zprob)
    mean(as.numeric(vals %*% gh$w))
  }
}

# Delta SE by central numeric gradient; NA (declared) when unavailable.
.ame_delta_se <- function(object, setup, mean_fns, combine) {
  if (is.null(setup) || any(vapply(mean_fns, is.null, logical(1)))) return(NA_real_)
  beta <- setup$beta
  est <- function(b) combine(vapply(mean_fns, function(f) f(b), numeric(1)))
  grad <- numeric(length(beta))
  for (j in seq_along(beta)) {
    h <- 1e-6 * max(1, abs(beta[j]))
    bp <- beta; bp[j] <- bp[j] + h
    bm <- beta; bm[j] <- bm[j] - h
    grad[j] <- (est(bp) - est(bm)) / (2 * h)
  }
  if (any(!is.finite(grad))) return(NA_real_)
  v <- as.numeric(t(grad) %*% setup$V %*% grad)
  if (!is.finite(v) || v < 0) return(NA_real_)
  sqrt(v)
}

.ame_variables_default <- function(object) {
  vars <- all.vars(object$formula)
  resp <- object$response$name %||% character()
  exclude <- unique(c(resp, object$design$blocking, object$design$experimental_units,
                      unlist(object$design$roles, use.names = FALSE)))
  vars <- setdiff(intersect(vars, names(object$data)), exclude)
  vars
}

# Standardized AME table for one or more variables.
.ame_table <- function(object, variables, type = c("difference", "ratio"),
                       target = c("typical", "population"), level = 0.95) {
  type <- match.arg(type); target <- match.arg(target)
  data <- object$data
  setup <- .ame_beta_setup(object)
  rows <- list(); k <- 0L
  for (variable in variables) {
    if (!variable %in% names(data))
      .agri_abort(sprintf("Variable '%s' is not a column of the model data.", variable))
    x <- data[[variable]]
    if (is.factor(x) || is.character(x) || is.logical(x)) {
      levs <- if (is.factor(x)) levels(x) else sort(unique(as.character(x)))
      if (length(levs) < 2L) .agri_abort(sprintf("Variable '%s' has fewer than two levels.", variable))
      means <- numeric(length(levs)); mean_fns <- list()
      for (i in seq_along(levs)) {
        nd <- data
        nd[[variable]] <- if (is.factor(x)) factor(levs[i], levels = levels(x)) else levs[i]
        if (is.logical(x)) nd[[variable]] <- as.logical(levs[i])
        pr <- .ame_predict(object, nd, target)
        if (length(pr) != nrow(nd) || any(!is.finite(pr)))
          .agri_abort("Standardized predictions must be finite and aligned with every observed row.")
        means[i] <- mean(pr)
        mean_fns[[i]] <- if (!is.null(setup)) .ame_mean_function(object, setup, nd, target) else NULL
      }
      names(means) <- levs
      pairs <- utils::combn(length(levs), 2L, simplify = FALSE)
      for (pr2 in pairs) {
        i <- pr2[1L]; j <- pr2[2L]
        combine <- if (type == "difference") function(m) m[j] - m[i] else function(m) m[j] / m[i]
        est <- combine(means)
        se <- .ame_delta_se(object, setup, mean_fns[c(i, j)],
                            function(m) if (type == "difference") m[2L] - m[1L] else m[2L] / m[1L])
        k <- k + 1L
        rows[[k]] <- data.frame(
          term = variable, contrast = paste(levs[j], "-", levs[i]),
          estimate = est, SE = se, stringsAsFactors = FALSE)
      }
    } else if (is.numeric(x)) {
      if (type == "ratio")
        .agri_abort("Ratio average effects are defined for categorical variables; use type = 'difference' (slope) for numeric variables.")
      h <- stats::sd(x, na.rm = TRUE) * 1e-4
      if (!is.finite(h) || h == 0) h <- 1e-4
      nd1 <- data; nd2 <- data
      nd1[[variable]] <- x - h / 2; nd2[[variable]] <- x + h / 2
      p1 <- .ame_predict(object, nd1, target); p2 <- .ame_predict(object, nd2, target)
      if (any(!is.finite(p1)) || any(!is.finite(p2)))
        .agri_abort("Standardized predictions must be finite for the numeric slope.")
      est <- mean((p2 - p1) / h)
      mean_fns <- if (!is.null(setup)) {
        list(.ame_mean_function(object, setup, nd1, target),
             .ame_mean_function(object, setup, nd2, target))
      } else list(NULL, NULL)
      se <- .ame_delta_se(object, setup, mean_fns, function(m) (m[2L] - m[1L]) / h)
      k <- k + 1L
      rows[[k]] <- data.frame(term = variable, contrast = "dY/dX (average slope)",
                              estimate = est, SE = se, stringsAsFactors = FALSE)
    } else {
      .agri_abort(sprintf("Variable '%s' has unsupported type for average marginal effects.", variable))
    }
  }
  tab <- do.call(rbind, rows)
  crit <- stats::qnorm(1 - (1 - level) / 2)
  tab$statistic <- ifelse(is.finite(tab$SE) & tab$SE > 0, tab$estimate / tab$SE, NA_real_)
  tab$p.value <- ifelse(is.finite(tab$statistic), 2 * stats::pnorm(-abs(tab$statistic)), NA_real_)
  tab$lower.CL <- tab$estimate - crit * tab$SE
  tab$upper.CL <- tab$estimate + crit * tab$SE
  tab$target <- target
  tab$effect_type <- type
  attr(tab, "se_method") <- if (any(is.finite(tab$SE))) {
    paste0("Delta method, numeric gradient in fixed-effect coefficients",
           if (object$engine == "glmmTMB") " (conditional/zero blocks block-diagonal, as reported by the backend)" else "",
           "; random-effect variance treated as fixed.")
  } else {
    "Standard errors not available for this engine/family/target in Fase D; point estimates only, declared."
  }
  tab
}
