.cluster_residual_diagnostic <- function(residuals, group) {
  ok <- is.finite(residuals) & !is.na(group)
  r <- residuals[ok]; g <- factor(group[ok])
  if (length(r) < 4L || nlevels(g) < 2L) return(list(status = "insufficient_data"))
  n_i <- as.numeric(table(g))
  if (any(n_i < 2L)) {
    # Singleton clusters do not contribute within-cluster variance but may still
    # be retained; require at least two clusters with replication.
    if (sum(n_i >= 2L) < 2L) return(list(status = "insufficient_replication"))
  }
  grand <- mean(r)
  means <- tapply(r, g, mean)
  ssb <- sum(n_i * (means - grand)^2)
  ssw <- sum(tapply(r, g, function(z) sum((z - mean(z))^2)))
  dfb <- nlevels(g) - 1L
  dfw <- length(r) - nlevels(g)
  msb <- if (dfb > 0) ssb / dfb else NA_real_
  msw <- if (dfw > 0) ssw / dfw else NA_real_
  n0 <- if (nlevels(g) > 1L) (sum(n_i) - sum(n_i^2) / sum(n_i)) / (nlevels(g) - 1L) else NA_real_
  icc <- if (is.finite(msb) && is.finite(msw) && is.finite(n0) && n0 > 1) {
    (msb - msw) / (msb + (n0 - 1) * msw)
  } else NA_real_
  Fval <- if (is.finite(msw) && msw > 0) msb / msw else NA_real_
  p <- if (is.finite(Fval) && dfb > 0 && dfw > 0) stats::pf(Fval, dfb, dfw, lower.tail = FALSE) else NA_real_
  list(status = "available", ICC_moment = icc, F = Fval, df1 = dfb, df2 = dfw,
       p.value = p, n_clusters = nlevels(g), harmonic_like_cluster_size = n0,
       note = "One-way moment diagnostic of residual clustering; use as a misspecification signal, not as a replacement for the declared experimental design.")
}

#' Unified model diagnostics
#' @export
agri_diagnose <- function(object, simulate = FALSE, nsim = 250L,
                          time = NULL, cluster = NULL, seed = 123, ...,
                          dharma_mode = c("conditional", "unconditional", "backend_default"),
                          spatial = NULL) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  dharma_mode <- match.arg(dharma_mode)
  if (isTRUE(simulate) && (!is.numeric(nsim) || length(nsim) != 1L || !is.finite(nsim) || nsim < 2 || nsim != floor(nsim) || nsim > .Machine$integer.max))
    .agri_abort("nsim must be an integer of at least two within the R integer range.")
  fit <- object$engine_fit
  conv <- object$convergence
  messages <- conv$messages %||% character()

  pear <- if (object$engine %in% c("gamlss", "gamlss2") || .vgam_category_family(object)) numeric() else .safe_residuals(fit, "pearson")
  rdf <- .safe_df_residual(fit)
  disp_ratio <- if (length(pear) && is.finite(rdf) && rdf > 0) sum(pear^2, na.rm = TRUE) / rdf else NA_real_
  disp_status <- if (!is.finite(disp_ratio)) "not_available" else if (disp_ratio > 1.5) "possible_overdispersion" else if (disp_ratio < 0.65) "possible_underdispersion" else "acceptable"
  if (object$engine %in% c("glmmTMB", "lme4", "GLMMadaptive") && is.finite(disp_ratio)) {
    disp_status <- "descriptive_only"
    messages <- c(messages, "Pearson dispersion in mixed models is descriptive; use simulation-based dispersion diagnostics.")
  }
  if (!disp_status %in% c("acceptable", "descriptive_only") && disp_status != "not_available") messages <- c(messages, sprintf("Dispersion diagnostic: %s (ratio %.3f).", disp_status, disp_ratio))
  res_skew <- if (length(pear)) .skewness_basic(pear) else NA_real_
  res_kurt <- if (length(pear)) .kurtosis_basic(pear) else NA_real_
  res_shape_status <- if (!is.finite(res_skew) || !is.finite(res_kurt)) "not_available" else if (abs(res_skew) > 1 || abs(res_kurt) > 2) "review_shape" else "acceptable"
  if (res_shape_status == "review_shape") messages <- c(messages, sprintf("Residual shape warrants review (skewness %.3f; excess kurtosis %.3f).", res_skew, res_kurt))

  y <- .response_vector(object)
  pred <- try(agri_predict(object, type = "response"), silent = TRUE)
  zero_obs <- if (!.vgam_category_family(object) && is.numeric(y)) mean(y == 0, na.rm = TRUE) else NA_real_
  zero_note <- "not_available"
  expected_zero <- NA_real_
  zero_interval <- c(NA_real_, NA_real_)
  if (is.numeric(y) && identical(object$family, "poisson") && !.design_has_random(object$design) && !.check_random_syntax(object$formula) && is.null(object$ziformula) && !inherits(pred, "try-error") && is.numeric(pred)) {
    mu <- as.numeric(pred)
    expected_zero <- mean(exp(-pmax(mu, 0)), na.rm = TRUE)
    zero_note <- if (is.finite(expected_zero) && zero_obs > expected_zero * 1.25) "more_zeros_than_poisson_expectation" else "compatible_with_poisson_zero_rate"
  }
  if (isTRUE(simulate) && object$engine == "VGAM" && !.vgam_category_family(object) && is.numeric(y) && grepl("count", object$family_info$domain[1L])) {
    # Draw under a private seed so the caller's RNG state survives the call.
    zs <- .with_seed(seed, try(stats::simulate(fit, nsim = nsim), silent = TRUE))
    if (!inherits(zs, "try-error")) {
      zm <- as.matrix(zs)
      zfrac <- colMeans(zm == 0, na.rm = TRUE)
      expected_zero <- mean(zfrac, na.rm = TRUE)
      zero_interval <- stats::quantile(zfrac, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
      zero_note <- if (is.finite(zero_obs) && zero_obs > zero_interval[2L]) "more_zeros_than_simulated_model" else if (is.finite(zero_obs) && zero_obs < zero_interval[1L]) "fewer_zeros_than_simulated_model" else "compatible_with_simulated_zero_rate"
    }
  }

  dharma_result <- .agri_dharma_diagnostics(object, simulate && !.vgam_category_family(object), nsim, seed, dharma_mode)
  if (isTRUE(simulate) && .vgam_category_family(object)) {
    dharma_result$status <- "category_specific"
    dharma_result$message <- "Category-specific DHARMa output is stored in VGAM$DHARMa, not a scalar residual object."
  }
  dharma <- dharma_result$residuals
  if (!is.null(dharma_result$message)) messages <- c(messages, dharma_result$message)
  if (!is.null(dharma) && is.matrix(dharma$simulatedResponse) && all(is.finite(dharma$simulatedResponse)) &&
      (grepl("count", object$family_info$domain[1L]) || identical(object$family, "gamlss_BEINF"))) {
    zfrac <- colMeans(dharma$simulatedResponse == 0)
    expected_zero <- mean(zfrac)
    zero_interval <- stats::quantile(zfrac, c(.025, .975), names = FALSE)
    zero_note <- "descriptive_simulated_zero_rate"
  }

  random <- list(status = "not_applicable", near_zero = FALSE)
  if (object$engine %in% c("glmmTMB", "lme4", "GLMMadaptive")) {
    rc <- conv$random_covariance %||% .random_covariance_screen(fit, object$engine)
    random <- list(status = rc$status, near_zero = rc$near_zero, values = rc$variances, details = rc)
    if (isTRUE(random$near_zero)) messages <- c(messages, "At least one random-effect variance is below the descriptive, scale-dependent threshold 1e-8.")
    if (object$engine == "lme4" && requireNamespace("lme4", quietly = TRUE)) {
      sing <- try(lme4::isSingular(fit, tol = 1e-5), silent = TRUE)
      if (!inherits(sing, "try-error") && isTRUE(sing)) {
        random$singular <- TRUE
        messages <- c(messages, "lme4 reports a singular random-effects fit.")
      }
    }
  }

  influence <- list(status = "not_available")
  if (inherits(fit, "glm")) {
    infl <- try(stats::influence.measures(fit), silent = TRUE)
    cd <- try(stats::cooks.distance(fit), silent = TRUE)
    if (!inherits(infl, "try-error")) {
      threshold <- if (nrow(object$data) > 0L) 4 / nrow(object$data) else NA_real_
      flagged <- if (!inherits(cd, "try-error") && is.finite(threshold)) which(cd > threshold) else integer()
      influence <- list(status = "available", object = infl,
                        cooks_distance = if (inherits(cd, "try-error")) NULL else as.numeric(cd),
                        cooks_threshold = threshold, flagged = flagged)
      if (length(flagged)) messages <- c(messages, sprintf("%d observation(s) exceed the conventional Cook's-distance screening threshold 4/n; investigate scientifically before any exclusion.", length(flagged)))
    }
  }

  dep <- list(temporal = list(status = "not_requested"), cluster = list(status = "not_requested"))
  if (!is.null(time)) {
    tname <- if (is.character(time)) time else paste(deparse(substitute(time)), collapse = "")
    if (length(tname) == 1L && tname %in% names(object$data) && length(pear) == nrow(object$data) &&
        is.numeric(object$data[[tname]]) && all(is.finite(object$data[[tname]])) &&
        !anyDuplicated(object$data[[tname]]) && is.null(cluster) && !.design_has_random(object$design) &&
        !.check_random_syntax(object$formula)) {
      ord <- order(object$data[[tname]])
      ac <- try(stats::acf(pear[ord], plot = FALSE, na.action = stats::na.pass), silent = TRUE)
      if (inherits(ac, "try-error")) {
        dep$temporal <- list(status = "failed")
      } else {
        lag1 <- if (length(ac$acf) >= 2L) as.numeric(ac$acf[2L]) else NA_real_
        bound <- if (length(pear) > 0L) 1.96 / sqrt(length(pear)) else NA_real_
        dep$temporal <- list(status = "available", acf = ac, lag1 = lag1,
                             approximate_95_bound = bound, variable = tname)
        if (is.finite(lag1) && is.finite(bound) && abs(lag1) > bound) {
          messages <- c(messages, sprintf("Residual lag-1 autocorrelation for '%s' exceeds the approximate white-noise bound (r=%.3f; bound=%.3f).", tname, lag1, bound))
        }
      }
    }
  }
  if (!is.null(cluster)) {
    cname <- if (is.character(cluster)) cluster[1L] else paste(deparse(substitute(cluster)), collapse = "")
    if (cname %in% names(object$data) && length(pear) == nrow(object$data)) {
      dep$cluster <- .cluster_residual_diagnostic(pear, object$data[[cname]])
      dep$cluster$variable <- cname
      if (identical(dep$cluster$status, "available") && is.finite(dep$cluster$p.value) && dep$cluster$p.value < 0.05 && is.finite(dep$cluster$ICC_moment) && dep$cluster$ICC_moment > 0.05) {
        messages <- c(messages, sprintf("Residual clustering remains associated with '%s' (moment ICC %.3f; F-test p=%.4g).", cname, dep$cluster$ICC_moment, dep$cluster$p.value))
      }
    } else {
      dep$cluster <- list(status = "unavailable", variable = cname,
                          note = "Cluster variable was not found or residual length did not match the original data.")
    }
  }

  dep$DHARMa_temporal <- .dharma_dependence(object, dharma, time, "temporal", cluster, seed)
  dep$DHARMa_spatial <- .dharma_dependence(object, dharma, spatial, "spatial", cluster, seed)

  vgam_extra <- NULL
  if (object$engine == "VGAM") {
    vres <- try(stats::residuals(fit, type = "response"), silent = TRUE)
    vfit <- try(stats::fitted(fit), silent = TRUE)
    vgam_extra <- list(
      residuals_available = !inherits(vres, "try-error"),
      fitted_available = !inherits(vfit, "try-error"),
      simulation_method = "simulate.vlm when implemented by the selected VGAM family"
    )
    if (.vgam_category_family(object)) {
      vgam_extra$category <- tryCatch(.vgam_category_diagnostic(object, seed),
        error = function(e) list(status = "failed", note = conditionMessage(e)))
    }
    if (isTRUE(simulate) && .vgam_category_family(object))
      vgam_extra$DHARMa <- tryCatch(.vgam_category_dharma(object, nsim, seed),
        error = function(e) list(status = "failed", note = conditionMessage(e)))
    if (object$family %in% c("vgam_zipoisson", "vgam_zapoisson")) {
      z <- tryCatch(stats::fitted(fit, type = "pobs0"), error = function(e) NULL)
      if (is.numeric(z) && length(z) == nrow(object$data) && all(is.finite(z) & z >= 0 & z <= 1))
        vgam_extra$observed_zero_probability <- list(status = "available", expected = mean(z), observed = zero_obs, per_row = as.numeric(z), note = "Descriptive fitted P(Y=0), not structural-zero probability.")
      else vgam_extra$observed_zero_probability <- list(status = "unavailable")
    }
  }

  gamlss_extra <- NULL
  if (object$engine %in% c("gamlss", "gamlss2")) {
    if (object$family %in% .gamlss2_ids()) {
      gamlss_extra <- .distribution_residual_summary(object, seed)
    } else if (object$engine == "gamlss") {
      rq <- tryCatch(.with_seed(seed, stats::residuals(fit, type = "quantile")), error = function(e) e)
      good <- !inherits(rq, "error") && is.numeric(rq) && length(rq) == nrow(object$data) && all(is.finite(rq))
      gamlss_extra <- list(status = if (good) "available" else "unavailable", seed = seed,
        randomized_quantile_residuals = if (good) as.numeric(rq) else NULL,
        note = "Native quantile residuals only; no external simulation for this family.")
    }
    if (!is.null(gamlss_extra) && !identical(gamlss_extra$status, "available"))
      messages <- c(messages, gamlss_extra$note, gamlss_extra$warnings)
  }

  if (nrow(dharma_result$tests) && any(dharma_result$tests$status != "available"))
    messages <- c(messages, "At least one DHARMa test is unavailable, failed or returned a warning; inspect DHARMa_details.")
  for (nm in c("DHARMa_temporal", "DHARMa_spatial")) {
    if (dep[[nm]]$status %in% c("unavailable", "failed", "review"))
      messages <- c(messages, dep[[nm]]$note, dep[[nm]]$warnings)
  }
  serious <- !.model_admissible(object) || disp_status %in% c("possible_overdispersion", "possible_underdispersion")
  overall <- if (serious) "problem" else if (length(messages)) "review" else "acceptable"

  out <- list(
    overall = overall,
    convergence = list(status = if (.model_admissible(object)) "acceptable" else "problem", details = conv),
    dispersion = list(status = disp_status, ratio = disp_ratio, pearson_residuals = pear),
    zeros = list(status = zero_note, observed_fraction = zero_obs,
                 expected_fraction = expected_zero, simulated_interval = zero_interval),
    residuals = list(pearson = pear, skewness = res_skew, excess_kurtosis = res_kurt, shape_status = res_shape_status,
                     randomized_quantile = gamlss_extra$randomized_quantile_residuals),
    random = random,
    influence = influence,
    dependence = dep,
    DHARMa = dharma,
    DHARMa_details = dharma_result[setdiff(names(dharma_result), "residuals")],
    VGAM = vgam_extra,
    GAMLSS = gamlss_extra,
    messages = unique(messages),
    model = object
  )
  class(out) <- "agri_diagnostics"
  out
}

#' Extract convergence diagnostics
#' @export
agri_check_convergence <- function(object, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  list(status = if (.model_admissible(object)) "acceptable" else "problem", details = object$convergence)
}
#' Extract dispersion diagnostics
#' @export
agri_check_dispersion <- function(object, ...) agri_diagnose(object, ...)$dispersion
#' Extract zero diagnostics
#' @export
agri_check_zeros <- function(object, ...) agri_diagnose(object, ...)$zeros
#' Extract residual diagnostics
#' @export
agri_check_residuals <- function(object, ...) agri_diagnose(object, ...)$residuals
#' Extract random-effect diagnostics
#' @export
agri_check_random <- function(object, ...) agri_diagnose(object, ...)$random
#' Extract influence diagnostics
#' @export
agri_check_influence <- function(object, ...) agri_diagnose(object, ...)$influence
#' Extract dependence diagnostics
#' @export
agri_check_dependence <- function(object, ...) agri_diagnose(object, ...)$dependence
