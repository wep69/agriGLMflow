# Phase E: uncertainty and calibration.
# Wild cluster bootstrap (Webb weights), cluster-robust covariance with
# admissibility screening, denominator-df methods for lme4 fits, and a
# coverage-calibration harness. No new exports: these helpers are reached
# through agri_bootstrap(), agri_means()/agri_contrasts() arguments and
# agri_bootstrap_intervals() methods.

# Webb (2014) six-point weights: mean 0, variance 1, third moment 0.
# Preferred over Rademacher when the number of clusters is small, because
# the Rademacher distribution has only 2^G support points.
.webb_weights <- function(n) {
  vals <- c(-sqrt(3 / 2), -1, -sqrt(1 / 2), sqrt(1 / 2), 1, sqrt(3 / 2))
  sample(vals, n, replace = TRUE)
}

.rademacher_weights <- function(n) sample(c(-1, 1), n, replace = TRUE)

.wild_weights <- function(n, weights = c("webb", "rademacher")) {
  weights <- match.arg(weights)
  if (weights == "webb") .webb_weights(n) else .rademacher_weights(n)
}

# Unscaled inverse Fisher information (X'WX)^-1 for a stats GLM, with
# W = (dmu/deta)^2 / Var(mu). This is the bread that pairs with the
# unscaled score S = x (y - mu) (dmu/deta) / Var(mu): in the sandwich
# V = bread meat bread and in the wild one-step update the dispersion
# phi cancels (model covariance phi (X'WX)^-1 times score S/phi), so
# using stats::vcov(fit) here would inflate standard errors by phi
# (sigma^2 for Gaussian fits, the estimated dispersion for quasi/Gamma).
.unscaled_bread <- function(X, dmu, var_mu) {
  W <- dmu^2 / var_mu
  bread <- tryCatch(solve(crossprod(X * W, X)), error = function(e) NULL)
  if (is.null(bread) || any(!is.finite(bread)))
    .agri_abort("Fisher information is not invertible for this fit; cluster-robust/wild inference is blocked rather than repaired.")
  dimnames(bread) <- list(colnames(X), colnames(X))
  bread
}

# Wild cluster plan: residuals are reweighted at the highest independent
# unit; the design, covariates and cluster sizes stay fixed. Restricted to
# stats GLMs in this phase: for mixed models the residual decomposition
# (conditional vs marginal) changes the estimand, so no silent fallback.
# Wild cluster score bootstrap (Kline & Santos 2012): cluster score sums
# are reweighted and a one-step estimator is formed,
#   beta* = beta + V %*% sum_g w_g S_g,
# with V the unscaled inverse Fisher information (X'WX)^-1 and S_g the
# cluster score without the 1/phi factor: the dispersion cancels between
# the two, so V must NOT be stats::vcov(fit) (which already carries phi).
# Pairing vcov(fit) with the unscaled score inflates every standard error
# by phi itself (sigma^2 for Gaussian fits); Poisson/binomial (phi = 1)
# were unaffected. This avoids pseudo-responses
# outside the response support (non-integer/negative counts), which a
# residual wild bootstrap would produce for GLMs. Restricted to stats
# GLMs in this phase: for mixed models the residual/score decomposition
# changes the estimand, so no silent fallback.
.wild_cluster_plan <- function(object, unit = NULL, weights = "webb") {
  if (!identical(object$engine, "stats") || !inherits(object$engine_fit, "glm"))
    .agri_abort("Wild cluster bootstrap is implemented for stats GLMs only in this phase; mixed-model score decomposition changes the estimand and is not approximated silently. Use cluster or parametric bootstrap for other engines.")
  if (length(object$response$denominator))
    .agri_abort("Wild cluster bootstrap is not enabled for grouped-binomial denominators.")
  if (any(c("weights", "offset", "subset", "na.action") %in% names(object$engine_args)))
    .agri_abort("Wild cluster bootstrap with row-dependent engine arguments is not supported.")
  data <- object$data
  unit <- unit %||% .bootstrap_unit(object, NULL)
  if (is.null(unit) || !is.character(unit) || length(unit) != 1L || is.na(unit) ||
      !unit %in% names(data))
    .agri_abort("Wild cluster bootstrap requires 'unit' naming the highest independent cluster column.")
  mf <- stats::model.frame(object$engine_fit)
  if (nrow(mf) != nrow(data) || !identical(rownames(mf), rownames(data)))
    .agri_abort("Wild cluster bootstrap requires fitted rows aligned with the original data.")
  groups <- split(seq_len(nrow(data)), as.character(data[[unit]]))
  if (length(groups) < 4L)
    .agri_abort("Wild cluster bootstrap requires at least four independent clusters; with fewer, no resampling distribution is credible.")
  if (length(groups) < 10L)
    .agri_warn("Fewer than ten clusters: Webb weights are used by default, but wild cluster intervals remain approximate; report the cluster count with every interval.")
  fit <- object$engine_fit
  beta <- stats::coef(fit)
  if (any(!is.finite(beta)))
    .agri_abort("Wild cluster bootstrap requires finite, fully estimable coefficients.")
  X <- stats::model.matrix(fit)
  mu <- as.numeric(stats::fitted(fit))
  y <- as.numeric(data[[object$response$name]])
  fam <- fit$family
  eta <- as.numeric(stats::predict(fit, type = "link"))
  dmu <- fam$mu.eta(eta); var_mu <- fam$variance(mu)
  if (any(!is.finite(dmu)) || any(!is.finite(var_mu)) || any(var_mu <= 0) ||
      any(!is.finite(y)))
    .agri_abort("Wild cluster score is not finite for this fit.")
  S <- X * ((y - mu) * dmu / var_mu)
  cluster_scores <- t(vapply(groups, function(g) colSums(S[g, , drop = FALSE]),
                             numeric(ncol(X))))
  colnames(cluster_scores) <- colnames(X)
  list(unit = unit, mode = "wild_cluster", n_units = length(groups),
       strata = groups, weights = weights, beta = beta,
       bread = .unscaled_bread(X, dmu, var_mu),
       cluster_scores = cluster_scores,
       terms = stats::delete.response(stats::terms(fit)),
       xlevels = fit$xlevels, linkinv = fam$linkinv)
}

# One wild replicate statistic without refitting: coef is beta* itself;
# prediction applies the inverse link to the fixed reference design.
.wild_cluster_stat <- function(object, plan, statistic, reference) {
  w <- .wild_weights(plan$n_units, plan$weights)
  beta_star <- plan$beta + as.numeric(plan$bread %*% crossprod(plan$cluster_scores, w))
  names(beta_star) <- names(plan$beta)
  if (any(!is.finite(beta_star))) .agri_abort("Wild replicate coefficients are nonfinite.")
  if (statistic == "coef") return(beta_star)
  X <- stats::model.matrix(plan$terms, data = reference, xlev = plan$xlevels)
  if (!identical(colnames(X), names(plan$beta)))
    .agri_abort("Prediction reference design does not match the fitted coefficients.")
  mu <- as.numeric(plan$linkinv(X %*% beta_star))
  names(mu) <- rownames(reference)
  mu
}

# Cluster-robust covariance for stats GLMs.
# CR2 (bias-reduced linearization, Bell & McCaffrey 2002; Pustejovsky &
# Tipton 2018) is delegated to clubSandwich when installed; CR0/CR1 are
# computed from cluster score sums. Every result is screened: finite,
# symmetric, positive definite, or it is refused rather than repaired.
.cluster_robust_vcov <- function(object, cluster, type = c("CR2", "CR1", "CR0")) {
  type <- match.arg(type)
  if (!identical(object$engine, "stats") || !inherits(object$engine_fit, "glm"))
    .agri_abort("Cluster-robust covariance is implemented for stats GLMs only in this phase; no fallback is used for other engines.")
  data <- object$data
  if (!is.character(cluster) || length(cluster) != 1L || is.na(cluster) ||
      !cluster %in% names(data))
    .agri_abort("'cluster' must name one column of the model data.")
  cl <- as.character(data[[cluster]])
  G <- length(unique(cl))
  if (G < 4L)
    .agri_abort("Cluster-robust covariance requires at least four independent clusters.")
  fit <- object$engine_fit
  if (type == "CR2") {
    if (!requireNamespace("clubSandwich", quietly = TRUE))
      .agri_abort("CR2 requires the optional package 'clubSandwich'; install it or request CR1/CR0 explicitly. No silent downgrade is applied.")
    V <- clubSandwich::vcovCR(fit, cluster = cl, type = "CR2")
    V <- as.matrix(V)
  } else {
    X <- stats::model.matrix(fit)
    mu <- as.numeric(stats::fitted(fit))
    y <- as.numeric(data[[object$response$name]])
    fam <- fit$family
    eta <- as.numeric(stats::predict(fit, type = "link"))
    dmu <- fam$mu.eta(eta)
    var_mu <- fam$variance(mu)
    if (any(!is.finite(dmu)) || any(!is.finite(var_mu)) || any(var_mu <= 0))
      .agri_abort("Cluster-robust score is not finite for this fit.")
    # Score contributions: x_i * (y_i - mu_i) * dmu/deta / Var(mu_i),
    # paired with the unscaled bread so the dispersion cancels (see
    # .unscaled_bread); stats::vcov(fit) would inflate SEs by phi.
    S <- X * ((y - mu) * dmu / var_mu)
    bread <- .unscaled_bread(X, dmu, var_mu)
    meat <- matrix(0, ncol(X), ncol(X))
    for (g in split(seq_len(nrow(X)), cl)) {
      s <- colSums(S[g, , drop = FALSE])
      meat <- meat + tcrossprod(s)
    }
    V <- bread %*% meat %*% bread
    if (type == "CR1") {
      n <- nrow(X); p <- ncol(X)
      V <- V * (G / (G - 1)) * ((n - 1) / max(n - p, 1))
    }
    dimnames(V) <- list(colnames(X), colnames(X))
  }
  if (!is.matrix(V) || any(!is.finite(V)))
    .agri_abort("Cluster-robust covariance is nonfinite; inference is blocked rather than repaired.")
  V <- (V + t(V)) / 2
  ev <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
  if (min(ev) <= 0)
    .agri_abort("Cluster-robust covariance is not positive definite; inference is blocked rather than repaired.")
  attr(V, "agri_cluster_robust") <- list(type = type, cluster = cluster,
    n_clusters = G, few_clusters = G < 10L,
    note = "Cluster-robust covariance at the declared highest independent unit; denominator df use G - 1 unless a Satterthwaite approximation is requested from clubSandwich.")
  V
}

# Denominator-df admissibility for lme4 fits via emmeans.
# Kenward-Roger needs pbkrtest; Satterthwaite needs lmerTest/emmeans.
# Asymptotic (z) is the declared default for glmmTMB and others: asking
# for KR/Satterthwaite there is refused, never silently replaced by z.
.df_method_args <- function(object, df_method = c("asymptotic", "satterthwaite", "kenward-roger")) {
  df_method <- match.arg(df_method)
  if (df_method == "asymptotic") return(list(df_method = df_method, args = list()))
  if (!identical(object$engine, "lme4"))
    .agri_abort(sprintf("df_method = '%s' is implemented for lme4 fits only; engine '%s' uses asymptotic z intervals, declared as such. No silent substitution is applied.",
                        df_method, object$engine))
  if (df_method == "kenward-roger" && !requireNamespace("pbkrtest", quietly = TRUE))
    .agri_abort("Kenward-Roger denominator df require the optional package 'pbkrtest'.")
  list(df_method = df_method,
       args = list(lmer.df = if (df_method == "kenward-roger") "kenward-roger" else "satterthwaite"))
}

# Screen a finished emmeans summary table: df must be finite and positive
# whenever a t reference is claimed; Inf is only admissible as declared
# asymptotic z.
.check_df_admissible <- function(tab, df_method) {
  if (!"df" %in% names(tab)) return(invisible(TRUE))
  df <- suppressWarnings(as.numeric(tab$df))
  if (any(is.na(df)) || any(df <= 0))
    .agri_abort("Denominator degrees of freedom are missing or nonpositive; inference is blocked rather than repaired.")
  if (df_method != "asymptotic" && any(!is.finite(df)))
    .agri_abort(sprintf("df_method = '%s' returned infinite df; the approximation failed and inference is blocked rather than silently reverting to z.", df_method))
  invisible(TRUE)
}

# Coverage-calibration harness.
# Simulates a declared design with known truth and measures interval
# coverage for the bootstrap interval methods, by number of blocks.
# This is the evidence base for the few_blocks flag: coverage is reported
# with its Monte Carlo standard error, never as a universal guarantee.
.calibration_harness <- function(blocks = c(4L, 8L, 20L), nsim = 200L, R = 399L,
                                 level = 0.95, seed = 20270101L,
                                 family = c("poisson", "gaussian")) {
  family <- match.arg(family)
  methods <- c("percentile", "transformed", "t")
  rows <- list()
  .with_seed(seed, {
    for (G in blocks) {
      cover <- matrix(0, nsim, length(methods), dimnames = list(NULL, methods))
      width <- cover
      truth <- 1.5  # log rate ratio / mean difference planted below
      for (s in seq_len(nsim)) {
        block <- factor(rep(seq_len(G), each = 2L))
        trt <- factor(rep(c("A", "B"), G))
        b_eff <- stats::rnorm(G, 0, 0.4)[as.integer(block)]
        eta <- 1 + b_eff + ifelse(trt == "B", truth, 0)
        y <- if (family == "poisson") stats::rpois(length(eta), exp(eta)) else
          stats::rnorm(length(eta), eta, 0.5)
        d <- data.frame(y = y, trt = trt, block = block)
        fit <- tryCatch(
          if (family == "poisson") stats::glm(y ~ trt + block, data = d, family = stats::poisson())
          else stats::lm(y ~ trt + block, data = d),
          error = function(e) NULL)
        if (is.null(fit)) next
        est <- unname(stats::coef(fit)["trtB"])
        # Pairs cluster bootstrap over whole blocks, refitting the same model.
        draws <- replicate(R, {
          sel <- sample.int(G, G, replace = TRUE)
          bd <- do.call(rbind, lapply(seq_along(sel), function(j) {
            z <- d[d$block == levels(block)[sel[j]], , drop = FALSE]
            z$block <- factor(j, levels = seq_len(G)); z
          }))
          f2 <- tryCatch(
            if (family == "poisson") stats::glm(y ~ trt + block, data = bd, family = stats::poisson())
            else stats::lm(y ~ trt + block, data = bd),
            error = function(e) NULL)
          if (is.null(f2)) NA_real_ else unname(stats::coef(f2)["trtB"])
        })
        draws <- draws[is.finite(draws)]
        if (length(draws) < R / 2) next
        probs <- c((1 - level) / 2, (1 + level) / 2)
        ci_pct <- stats::quantile(draws, probs, type = 6, names = FALSE)
        # Transformed: Wald interval on the log-ratio scale using the
        # bootstrap SE of the log draws, back-transformed. (Percentile
        # intervals are transformation invariant, so a transformed
        # percentile would duplicate the percentile row exactly.)
        ci_tr <- est + c(-1, 1) * stats::qnorm((1 + level) / 2) * stats::sd(draws)
        se <- stats::sd(draws)
        crit <- stats::qt((1 + level) / 2, df = G - 1L)
        ci_t <- est + c(-1, 1) * crit * se
        cis <- list(percentile = ci_pct, transformed = ci_tr, t = ci_t)
        for (m in methods) {
          cover[s, m] <- cis[[m]][1L] <= truth && truth <= cis[[m]][2L]
          width[s, m] <- diff(cis[[m]])
        }
      }
      for (m in methods) {
        p <- mean(cover[, m])
        rows[[length(rows) + 1L]] <- data.frame(
          family = family, blocks = G, method = m, nsim = nsim, R = R,
          level = level, coverage = p,
          mc_se = sqrt(p * (1 - p) / nsim),
          mean_width = mean(width[, m]),
          few_blocks = G < 5L,
          stringsAsFactors = FALSE)
      }
    }
  })
  out <- do.call(rbind, rows)
  attr(out, "note") <- paste(
    "Declared simulation: RCBD, two treatments, block sd 0.4, planted effect 1.5",
    "on the link/identity scale, whole-block pairs bootstrap.",
    "Transformed is a Wald interval on the transformed (log-ratio) scale.",
    "Coverage is scenario evidence, not a universal calibration guarantee.")
  out
}
