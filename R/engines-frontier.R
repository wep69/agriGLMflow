# Phase F: opt-in engines, prior governance, separation priors, CRPS.
# No new exports: brms is reached only through agri_model(engine = "brms"),
# frontier engines are registered and refused, CRPS travels inside agri_cv()
# and agri_compare_models().

.brms_families <- c("gaussian", "student_t", "poisson", "binomial",
                    "nbinom2", "Gamma", "beta", "betabinomial",
                    "zip", "hurdle_poisson")

# Frontier engines enter one at a time, each behind its own validation
# gate. Registering them here makes the refusal explicit and auditable;
# installing the backend package never enables an adapter.
.frontier_engines <- c("mclogit", "coxme", "drcte", "gllvm")

# Declared weakly-informative default priors (Gelman et al. 2008 scale for
# logistic-type coefficients; wider for log/log-mean scales). They are
# recorded in the audit and in object$prior_governance, never hidden
# inside brms defaults: a Bayesian fit without a declared prior is not
# reproducible science. User priors replace them wholesale.
.brms_default_priors <- function(family) {
  b <- if (family %in% c("binomial", "betabinomial", "beta")) "normal(0, 2.5)" else "normal(0, 5)"
  rows <- list(
    c(b, "b", ""), c("normal(0, 5)", "Intercept", ""),
    c("exponential(1)", "sd", ""))
  if (family %in% c("gaussian", "student_t", "Gamma", "beta",
                    "betabinomial", "nbinom2", "hurdle_poisson"))
    rows[[length(rows) + 1L]] <- c("exponential(1)", "sigma", "")
  if (family == "student_t")
    rows[[length(rows) + 1L]] <- c("gamma(2, 0.1)", "nu", "")
  # Zero-inflation/hurdle linear predictors keep brms defaults unless the
  # user supplies priors: a second class-"b" row without a dpar would be
  # a duplicate, not a zi prior.
  m <- do.call(rbind, rows)
  data.frame(prior = m[, 1L], class = m[, 2L], coef = m[, 3L],
             stringsAsFactors = FALSE)
}

.brms_prior_governance <- function(family, engine_args) {
  user <- engine_args$prior
  if (!is.null(user)) {
    ok <- inherits(user, "brmsprior") || is.data.frame(user) ||
      (is.character(user) && length(user) >= 1L && all(nzchar(user)))
    if (!ok) .agri_abort("engine_args$prior for brms must be a brms prior object, a prior data frame, or non-empty prior strings; undeclared prior shapes are refused.")
    return(list(source = "user_supplied", family = family,
                priors = if (is.data.frame(user)) user else
                  data.frame(prior = as.character(user), stringsAsFactors = FALSE),
                note = "User-supplied priors recorded verbatim; prior sensitivity remains the analyst's responsibility."))
  }
  list(source = "declared_default_weakly_informative", family = family,
       priors = .brms_default_priors(family),
       note = paste("No user prior supplied: declared weakly-informative defaults",
                    "were used and recorded. They regularise separation but are",
                    "not uninformative; report them and check sensitivity."))
}

.make_brms_family <- function(id, link = NULL) {
  .require_pkg("brms", "Bayesian modelling through brms")
  # Base families come from stats; brms exports only its extensions.
  fn <- switch(id,
    gaussian = stats::gaussian, student_t = brms::student,
    poisson = stats::poisson, binomial = brms::bernoulli,
    nbinom2 = brms::negbinomial, Gamma = stats::Gamma,
    beta = brms::Beta, betabinomial = brms::beta_binomial,
    zip = brms::zero_inflated_poisson,
    hurdle_poisson = brms::hurdle_poisson,
    .agri_abort(sprintf("Family '%s' has no declared brms mapping; no silent substitution was made.", id)))
  # Grouped binomial (cbind successes/failures) needs binomial(), Bernoulli
  # is the binary special case; the caller decides from the formula LHS.
  if (is.null(link)) fn() else fn(link = link)
}

.fit_brms <- function(formula, data, family, link = NULL, engine_args = list()) {
  .require_pkg("brms", "Bayesian modelling through brms")
  gov <- .brms_prior_governance(family, engine_args)
  grouped <- !is.null(.grouped_lhs(formula))
  fam <- if (family == "binomial" && grouped) {
    if (is.null(link)) stats::binomial() else stats::binomial(link = link)
  } else .make_brms_family(family, link)
  prior <- if (identical(gov$source, "user_supplied")) engine_args$prior else {
    do.call(rbind, lapply(seq_len(nrow(gov$priors)), function(i) {
      p <- gov$priors[i, ]
      brms::set_prior(p$prior, class = p$class,
                      coef = p$coef)
    }))
  }
  args <- engine_args
  args$prior <- prior
  if (is.null(args$seed)) args$seed <- 123L
  if (is.null(args$chains)) args$chains <- 4L
  if (is.null(args$iter)) args$iter <- 2000L
  if (is.null(args$refresh)) args$refresh <- 0L
  fit <- do.call(brms::brm, c(list(formula = formula, data = data, family = fam), args))
  attr(fit, "agri_prior_governance") <- gov
  attr(fit, "agri_mcmc_settings") <- list(chains = args$chains, iter = args$iter,
                                          seed = args$seed)
  fit
}

# MCMC admissibility: Rhat and bulk ESS are gates, divergences are
# recorded. Thresholds declared here (Rhat <= 1.01, ESS_bulk >= 400),
# following current Stan practice; a fit failing them is blocked for
# inference, never silently accepted.
.brms_mcmc_screen <- function(fit) {
  out <- list(rhat_max = NA_real_, ess_bulk_min = NA_real_,
              divergences = NA_integer_, status = "not_assessed")
  sm <- .fit_probe(summary(fit))
  fx <- if (!is.null(sm)) sm$fixed else NULL
  if (is.data.frame(fx) && all(c("Rhat", "Bulk_ESS") %in% names(fx))) {
    out$rhat_max <- suppressWarnings(max(fx$Rhat, na.rm = TRUE))
    out$ess_bulk_min <- suppressWarnings(min(fx$Bulk_ESS, na.rm = TRUE))
  }
  np <- .fit_probe(brms::nuts_params(fit))
  if (is.data.frame(np) && "Parameter" %in% names(np))
    out$divergences <- as.integer(sum(np$Value[np$Parameter == "divergent__"] > 0))
  if (is.finite(out$rhat_max) && is.finite(out$ess_bulk_min)) {
    out$status <- if (out$rhat_max <= 1.01 && out$ess_bulk_min >= 400 &&
                      (is.na(out$divergences) || out$divergences == 0L))
      "screen_passed" else "failed"
  }
  out
}

# Weakly-informative separation prior for glmmTMB binomial GLMMs, in the
# brms-like prior data-frame format glmmTMB accepts. Explicit opt-in via
# engine_args$separation_prior = "weakly_informative"; the penalised fit
# is a different estimand from the MLE and is declared as such.
.glmmtmb_separation_priors <- function(scale = 2.5) {
  if (!is.numeric(scale) || length(scale) != 1L || !is.finite(scale) || scale <= 0)
    .agri_abort("Separation prior scale must be a single positive number.")
  data.frame(prior = sprintf("normal(0,%s)", format(scale, scientific = FALSE)),
             class = "fixef", coef = "", stringsAsFactors = FALSE)
}

.validate_glmmtmb_priors <- function(priors) {
  if (!is.data.frame(priors) || !all(c("prior", "class") %in% names(priors)) ||
      !nrow(priors) || any(!nzchar(as.character(priors$prior))))
    .agri_abort("engine_args$priors for glmmTMB must be a non-empty prior data frame with 'prior' and 'class' columns (brms-like format).")
  invisible(TRUE)
}

# ---- CRPS scoring -------------------------------------------------------
# Ensemble CRPS (Gneiting & Raftery 2007): mean absolute error of the
# predictive draws minus half their mean pairwise spread. Closed forms
# for normal and Poisson plug-in predictive distributions; NA with a
# declared reason where no predictive distribution is declared, never a
# point-forecast substitute dressed as CRPS.

.crps_ensemble <- function(y, draws) {
  draws <- as.matrix(draws)
  if (nrow(draws) != length(y) || ncol(draws) < 2L) return(NA_real_)
  mae <- rowMeans(abs(draws - y))
  spread <- vapply(seq_len(nrow(draws)), function(i) {
    d <- draws[i, ]; mean(abs(outer(d, d, "-")))
  }, numeric(1))
  mean(mae - 0.5 * spread)
}

.crps_normal <- function(y, mu, sigma) {
  if (any(!is.finite(sigma)) || any(sigma <= 0)) return(NA_real_)
  z <- (y - mu) / sigma
  mean(sigma * (z * (2 * stats::pnorm(z) - 1) +
                2 * stats::dnorm(z) - 1 / sqrt(pi)))
}

# Exact binomial plug-in CRPS on the proportion scale: for a grouped
# observation with s successes in n trials and predicted probability p,
# the predictive distribution is Binomial(n, p) rescaled to the support
# k/n (k = 0..n) and the observed value is the proportion s/n, so the
# score is in proportion units and comparable with RMSE/Brier -- never
# in count units. CRPS = E|X/n - s/n| - 0.5 E|X/n - X'/n| for iid
# X, X' ~ Binomial(n, p); E|X - X'| = 2 sum_k F(k) (1 - F(k)) keeps it
# O(n) per row instead of an (n + 1)^2 outer product. At n = 1 this
# reduces exactly to the Bernoulli CRPS (= Brier score).
.crps_binomial <- function(successes, trials, p) {
  if (length(successes) != length(trials) || length(trials) != length(p) ||
      !length(trials) || any(!is.finite(successes)) ||
      any(!is.finite(trials)) || any(trials < 1) ||
      any(trials != round(trials)) || any(successes < 0) ||
      any(successes > trials) || any(!is.finite(p)))
    return(NA_real_)
  p <- pmin(1, pmax(0, p))
  vals <- vapply(seq_along(trials), function(i) {
    n <- trials[i]; s <- successes[i]
    k <- 0:n
    exy <- sum(stats::dbinom(k, n, p[i]) * abs(k - s)) / n
    cdf <- stats::pbinom(0:(n - 1L), n, p[i])
    exx <- 2 * sum(cdf * (1 - cdf)) / n
    exy - 0.5 * exx
  }, numeric(1))
  mean(vals)
}

.crps_poisson <- function(y, lambda) {
  if (any(!is.finite(lambda)) || any(lambda < 0)) return(NA_real_)
  # CRPS = E|X - y| - 0.5 E|X - X'| for X, X' iid Poisson(lambda), summed
  # over a truncated support that carries essentially all mass.
  vals <- vapply(seq_along(y), function(i) {
    lam <- lambda[i]; hi <- max(y[i], stats::qpois(1 - 1e-10, lam)) + 1L
    k <- 0:hi; p <- stats::dpois(k, lam)
    exy <- sum(p * abs(k - y[i]))
    exx <- sum(outer(p, p) * abs(outer(k, k, "-")))
    exy - 0.5 * exx
  }, numeric(1))
  mean(vals)
}

# Plug-in predictive CRPS for a CV fold: predicted mean from the fold fit
# plus a dispersion estimate declared per family. Binomial/Bernoulli
# CRPS on {0,1} equals the Brier score and is reported as such. Grouped
# binomial folds pass their per-row denominators in `trials` with `y` on
# the proportion scale (s/n) and `mu` a probability: the plug-in
# predictive is Binomial(n, p) on the support k/n, using the fold
# denominators, and the note declares that scale. Quasi-binomial and
# beta-binomial grouped folds are not dressed up as a binomial plug-in
# (their dispersion/overdispersion would be silently dropped): CRPS is
# NA with the reason declared.
.cv_crps <- function(fit_model, y, mu, trials = NULL) {
  fam <- fit_model$family
  y <- as.numeric(y); mu <- as.numeric(mu)
  if (!is.null(trials)) {
    trials <- as.numeric(trials)
    if (length(trials) != length(y) || length(mu) != length(y))
      return(list(crps = NA_real_,
                  note = "grouped-binomial denominators do not align with fold rows; CRPS not approximated"))
    ok <- is.finite(y) & is.finite(mu) & is.finite(trials) & trials > 0
    if (!any(ok)) return(list(crps = NA_real_, note = "no finite predictions"))
    y <- y[ok]; mu <- mu[ok]; trials <- trials[ok]
    if (fam %in% c("quasibinomial", "betabinomial"))
      return(list(crps = NA_real_,
                  note = sprintf("%s grouped-binomial CRPS not approximated by a binomial plug-in predictive (dispersion/overdispersion not represented); CRPS NA declared", fam)))
    if (fam != "binomial")
      return(list(crps = NA_real_,
                  note = sprintf("no declared grouped-binomial plug-in predictive distribution for family '%s'; CRPS not approximated", fam)))
    successes <- round(y * trials)
    if (any(y < 0 | y > 1) || any(successes < 0 | successes > trials) ||
        any(abs(y - successes / trials) > 1e-8))
      return(list(crps = NA_real_,
                  note = "grouped-binomial observed values are not proportions s/n for the fold denominators; CRPS not approximated"))
    return(list(crps = .crps_binomial(successes, trials, mu),
                note = "Binomial plug-in predictive CRPS on proportion scale (support k/n, fold denominators)"))
  }
  ok <- is.finite(y) & is.finite(mu)
  if (!any(ok)) return(list(crps = NA_real_, note = "no finite predictions"))
  y <- y[ok]; mu <- mu[ok]
  if (fam == "poisson") return(list(crps = .crps_poisson(y, pmax(mu, 0)),
                                    note = "Poisson plug-in predictive"))
  if (fam %in% c("binomial", "betabinomial") && all(y %in% c(0, 1))) {
    p <- pmin(1, pmax(0, mu))
    return(list(crps = mean((y - p)^2), note = "Bernoulli CRPS (= Brier score)"))
  }
  if (fam == "gaussian") {
    sigma <- .fit_probe(stats::sigma(fit_model$engine_fit))
    if (is.null(sigma) || !is.finite(sigma))
      sigma <- sqrt(mean((y - mu)^2))
    return(list(crps = .crps_normal(y, mu, sigma),
                note = "normal plug-in predictive, sigma from fold fit"))
  }
  if (fam == "nbinom2") {
    theta <- .fit_probe({
      f <- fit_model$engine_fit
      if (fit_model$engine == "glmmTMB") glmmTMB::sigma(f) else
        if (fit_model$engine == "lme4") lme4::getME(f, "glmer.nb.theta") else NULL
    })
    if (is.null(theta) || !is.finite(theta) || theta <= 0)
      return(list(crps = NA_real_, note = "NB dispersion unavailable; CRPS not approximated"))
    set.seed(123L)
    draws <- replicate(200L, stats::rnbinom(length(y), size = theta, mu = pmax(mu, 1e-8)))
    return(list(crps = .crps_ensemble(y, draws),
                note = "NB2 plug-in predictive, 200 draws, seed 123"))
  }
  list(crps = NA_real_,
       note = sprintf("no declared plug-in predictive distribution for family '%s'; CRPS not approximated", fam))
}

# LOO for Bayesian fits; AIC/BIC are never mixed with LOO in one ranking.
.brms_loo <- function(fit) {
  if (!requireNamespace("loo", quietly = TRUE))
    return(list(elpd_loo = NA_real_, se = NA_real_, note = "loo package absent; LOO NOT RUN"))
  lo <- .fit_probe(loo::loo(fit))
  if (is.null(lo)) return(list(elpd_loo = NA_real_, se = NA_real_,
                               note = "loo computation failed; declared, not substituted by AIC"))
  est <- lo$estimates
  list(elpd_loo = unname(est["elpd_loo", "Estimate"]),
       se = unname(est["elpd_loo", "SE"]),
       note = "PSIS-LOO (loo package); compare only with other LOO values, never with AIC/BIC")
}
