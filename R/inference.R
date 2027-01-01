#' Analysis-of-deviance / model ANOVA table
#' @param object An agri_model object.
#' @param ... Legacy native ANOVA arguments; not used with explicit type.
#' @param type Explicit hypothesis type I, II or III; NULL preserves native behaviour.
#' @param test auto, LR, Wald or F for the explicit interface; native argument otherwise.
#' @param component Model component for the explicit interface.
#' @param language Language of the explanatory notes (en or pt).
#' @details Explicit mixed Anodev supports conditional ML LR for types I and II and asymptotic type-III Wald. glmmTMB additionally supports type-III Wald for zero and dispersion components. Variance-component tests are separate (see agri_variance_test); mixed F tests are not enabled. Fixed distributional and categorical adapters support explicit nested LR (I/II) and covariance-verified Wald (III) for selected regular configurations; unsupported hypotheses return missing P values. Explicit tables retain the common columns and record schema version, row status counts and method-specific notes. Invalid or unavailable rows have missing P; mean deviance is omitted for non-stats adapters. No automatic model selection or simple effects are performed.
#' @return Native ANOVA or a standardized data frame with audit and notes attributes.
#' @export
agri_anova <- function(object, ..., type = NULL, test = NULL, component = NULL, language = "en") {
  if (!is.null(type)) {
    if (length(list(...))) .agri_abort("Extra native arguments are not supported with explicit Anodev type.")
    return(.anodev_explicit(object, type, test, component, language))
  }
  if (!is.null(component) || !identical(language, "en")) .agri_abort("Specify an explicit Anodev type to use component or language.")
  .require_admissible(object, "agri_anova")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  out <- if (missing(test)) try(stats::anova(object$engine_fit, ...), silent = TRUE) else
    try(stats::anova(object$engine_fit, ..., test = test), silent = TRUE)
  if (inherits(out, "try-error")) {
    .agri_abort(sprintf("ANOVA/deviance table is not available for engine '%s' with these arguments.", object$engine))
  }
  out
}

.vgam_standardized_predictions <- function(object, specs, at = list(), ci = FALSE,
                                           level = 0.95, bootstrap = 0L, seed = 123) {
  if (.vgam_category_family(object)) return(.vgam_category_predictions(object, specs, at, level, bootstrap, seed))
  data <- object$data
  if (bootstrap > 0L)
    .agri_abort("Noncategorical VGAM bootstrap is temporarily disabled: the legacy row bootstrap changes the reference design and has no validated failure accounting. Use point estimates until a compatible resampling method is implemented.")
  if (length(specs) != 1L || !specs %in% names(data)) {
    .agri_abort("VGAM marginal predictions currently require one observed predictor name in 'specs'.")
  }
  levs <- if (is.factor(data[[specs]])) levels(data[[specs]]) else sort(unique(data[[specs]]))
  pred_list <- lapply(levs, function(v) {
    nd <- data
    if (is.factor(nd[[specs]])) nd[[specs]] <- factor(v, levels = levels(data[[specs]])) else nd[[specs]] <- v
    for (nm in names(at)) nd[[nm]] <- at[[nm]]
    pr <- stats::predict(object$engine_fit, newdata = nd, type = "response")
    if (is.null(dim(pr))) pr <- matrix(pr, ncol = 1L)
    colMeans(pr, na.rm = TRUE)
  })
  mat <- do.call(rbind, pred_list)
  if (is.null(colnames(mat))) colnames(mat) <- "response"
  tab <- data.frame(level = rep(as.character(levs), each = ncol(mat)),
                    outcome = rep(colnames(mat), times = nrow(mat)),
                    estimate = as.vector(t(mat)), stringsAsFactors = FALSE)
  names(tab)[1L] <- specs

  attr(tab, "levels") <- levs
  attr(tab, "outcomes") <- colnames(mat)
  tab
}

.glmmadaptive_extra_zero <- function(object) {
  identical(object$engine, "GLMMadaptive") &&
    (isTRUE(object$family_info$zero_inflation[1L]) || isTRUE(object$family_info$hurdle[1L]))
}

.mixed_standardized_predictions <- function(object, specs, at = list(), level = 0.95, bootstrap = 0L, seed = 123) {
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || !is.finite(bootstrap) || bootstrap != 0)
    .agri_abort("GLMMadaptive standardized bootstrap is temporarily disabled: the legacy resampling did not preserve the fixed reference population and experimental hierarchy. Use bootstrap = 0 for point estimates.")
  data <- object$data
  if (length(specs) != 1L || !specs %in% names(data)) {
    .agri_abort("Standardized mixed-model predictions currently require one observed predictor name in 'specs'.")
  }
  levs <- if (is.factor(data[[specs]])) levels(data[[specs]]) else sort(unique(data[[specs]]))
  pred_mode <- if (.glmmadaptive_extra_zero(object)) "response" else "marginal"
  vals <- vapply(levs, function(v) {
    nd <- data
    if (is.factor(nd[[specs]])) nd[[specs]] <- factor(v, levels = levels(data[[specs]])) else nd[[specs]] <- v
    for (nm in names(at)) nd[[nm]] <- at[[nm]]
    pr <- as.numeric(agri_predict(object, newdata = nd, type = pred_mode))
    if (length(pr) != nrow(nd) || any(!is.finite(pr)))
      .agri_abort("Standardized predictions must be finite and aligned with every reference row.")
    mean(pr)
  }, numeric(1))
  tab <- data.frame(level = as.character(levs), estimate = vals, stringsAsFactors = FALSE)
  names(tab)[1L] <- specs
  attr(tab, "prediction_mode") <- pred_mode
  attr(tab, "levels") <- levs
  tab
}

.standardized_pairwise <- function(tab, specs, adjust = "tukey", level = 0.95,
                                   method = "pairwise", control = NULL) {
  if (!specs %in% names(tab)) .agri_abort("The standardized prediction table does not contain the requested predictor.")
  levels_all <- unique(as.character(tab[[specs]]))
  if (length(levels_all) < 2L) return(data.frame())
  method_key <- tolower(as.character(method)[1L])
  dunnett <- method_key %in% c("dunnett", "trt.vs.ctrl", "trt.vs.ctrl1", "trt.vs.ctrlk")
  if (!dunnett && tolower(adjust) %in% c("dunnett", "dunnettx")) .agri_abort("Specify a treatment-versus-control method explicitly for Dunnett adjustment.")
  if (dunnett) {
    if (is.null(control)) {
      control <- levels_all[1L]
      .agri_warn(sprintf("No control supplied; using first level %s.", control))
    }
    if (is.numeric(control)) {
      if (length(control) != 1L || !is.finite(control) || control != as.integer(control) || control < 1L || control > length(levels_all)) .agri_abort("Invalid control index.")
      control <- levels_all[as.integer(control)]
    }
    control <- as.character(control)[1L]
    if (!control %in% levels_all) .agri_abort(sprintf("Control level '%s' is not present in '%s'.", control, specs))
  }
  outcome_name <- if ("outcome" %in% names(tab)) "outcome" else NULL
  outcomes <- if (is.null(outcome_name)) "response" else unique(as.character(tab[[outcome_name]]))
  draws <- attr(tab, "bootstrap_draws")
  draw_cols <- list(); rows <- list(); kk <- 0L
  for (oi in seq_along(outcomes)) {
    oc <- outcomes[oi]
    tmp <- if (is.null(outcome_name)) tab else tab[as.character(tab[[outcome_name]]) == oc, , drop = FALSE]
    tmp <- tmp[match(levels_all, as.character(tmp[[specs]])), , drop = FALSE]
    pairs <- if (dunnett) {
      ci <- match(control, levels_all)
      cbind(setdiff(seq_along(levels_all), ci), ci)
    } else {
      do.call(rbind, lapply(seq_len(length(levels_all) - 1L), function(i) cbind(i, (i + 1L):length(levels_all))))
    }
    if (is.null(dim(pairs))) pairs <- matrix(pairs, ncol = 2L)
    for (pp in seq_len(nrow(pairs))) {
      i <- pairs[pp, 1L]; j <- pairs[pp, 2L]
      kk <- kk + 1L
      est <- tmp$estimate[i] - tmp$estimate[j]
      row <- data.frame(contrast = paste(levels_all[i], "-", levels_all[j]), estimate = est,
                        stringsAsFactors = FALSE)
      if (!is.null(outcome_name)) row$outcome <- oc
      if (!is.null(draws)) {
        dd <- if (length(dim(draws)) == 3L) draws[, i, oi] - draws[, j, oi] else draws[, i] - draws[, j]
        draw_cols[[kk]] <- dd
        se <- stats::sd(dd, na.rm = TRUE)
        alpha <- (1 - level) / 2
        row$SE <- se
        row$lower.CL <- stats::quantile(dd, alpha, na.rm = TRUE, names = FALSE)
        row$upper.CL <- stats::quantile(dd, 1 - alpha, na.rm = TRUE, names = FALSE)
        row$p.value <- 2 * min(mean(dd <= 0, na.rm = TRUE), mean(dd >= 0, na.rm = TRUE))
      }
      rows[[kk]] <- row
    }
  }
  out <- do.call(rbind, rows)
  attr(out, "contrast_family") <- if (dunnett) "treatment_vs_control" else "pairwise"
  attr(out, "control") <- if (dunnett) control else NULL
  if (!is.null(draws) && length(draw_cols)) {
    D <- do.call(cbind, draw_cols)
    ses <- vapply(draw_cols, stats::sd, numeric(1), na.rm = TRUE)
    if (tolower(adjust) %in% c("tukey", "dunnett", "dunnettx")) {
      obs <- out$estimate
      Z <- sweep(D, 2L, obs, "-")
      good <- is.finite(ses) & ses > 0
      Z[, good] <- sweep(Z[, good, drop = FALSE], 2L, ses[good], "/")
      Z[, !good] <- 0
      maxz <- apply(abs(Z), 1L, max, na.rm = TRUE)
      crit <- stats::quantile(maxz, level, na.rm = TRUE, names = FALSE)
      out$lower.CL <- out$estimate - crit * ses
      out$upper.CL <- out$estimate + crit * ses
      zobs <- abs(out$estimate / ses)
      out$p.value.adj <- vapply(zobs, function(z) mean(maxz >= z, na.rm = TRUE), numeric(1))
      attr(out, "adjustment_note") <- if (dunnett) {
        paste0("Bootstrap simultaneous max-|t| familywise adjustment for treatment-versus-control contrasts; control = '", control, "'.")
      } else {
        "Bootstrap simultaneous max-|t| adjustment used for Tukey-like familywise inference on standardized predictions."
      }
    } else {
      method <- tolower(adjust)
      if (method %in% c("none", "identity")) {
        out$p.value.adj <- out$p.value
      } else if (method == "sidak") {
        m <- sum(is.finite(out$p.value))
        out$p.value.adj <- pmin(1, 1 - (1 - out$p.value)^m)
      } else if (method == "scheffe") {
        .agri_abort("Scheffe adjustment is not approximated for bootstrap-standardized VGAM/GLMMadaptive contrasts; use an emmeans-supported engine or a validated planned-contrast adjustment.")
      } else {
        allowed <- c("holm", "hochberg", "hommel", "bonferroni", "BH", "BY", "fdr")
        canonical <- if (adjust %in% allowed) adjust else if (toupper(adjust) == "BH") "BH" else if (toupper(adjust) == "BY") "BY" else method
        if (!canonical %in% stats::p.adjust.methods) .agri_abort(sprintf("Multiplicity adjustment '%s' is not available for standardized bootstrap contrasts.", adjust))
        out$p.value.adj <- stats::p.adjust(out$p.value, method = canonical)
      }
      attr(out, "adjustment_note") <- paste("Bootstrap pairwise response/probability differences with", method, "multiplicity adjustment.")
    }
  } else {
    attr(out, "adjustment_note") <- "No inferential multiplicity adjustment was computed because bootstrap draws were not requested."
  }
  out
}

# Reference-grid means/contrasts for glmmTMB zero-inflated/hurdle fits
# are conditional-component quantities. Say so at the call site, not
# only in metadata: letters on the conditional part alone are the most
# common interpretation error with extra-zero models.
.warn_zero_component <- function(object, fn) {
  if (!identical(object$engine, "glmmTMB")) return(invisible(FALSE))
  zero <- .zero_process_info(object)
  if (identical(zero$mechanism, "none")) return(invisible(FALSE))
  .agri_warn(sprintf(
    "In %s(), this %s fit is summarized on the conditional component only; the zero process is excluded, so these are not unconditional expected values. Use agri_effects() or agri_predict(type = 'population_marginal') for the unconditional mean.",
    fn, zero$mechanism))
  invisible(TRUE)
}

# Attach TOST equivalence columns (when requested) to a finished
# contrast result and record them in the inference contract/audit.
.finish_contrasts_tost <- function(out, margin, bounds, alpha, adjust) {
  if (is.null(margin) && is.null(bounds)) return(out)
  out$table <- .add_tost(out$table, margin = margin, bounds = bounds,
                         alpha = alpha, adjust = adjust)
  if (!is.null(out$inference)) {
    out$inference$tost <- attr(out$table, "tost")
    out$inference$equivalence_alpha <- alpha
    out$audit <- .audit_add(out$audit, "contrasts/tost",
                            sprintf("bounds=[%s, %s]; alpha=%s",
                                    attr(out$table, "tost")$bounds[1L],
                                    attr(out$table, "tost")$bounds[2L], alpha),
                            attr(out$table, "tost")$note)
    attr(out$table, "agri_inference") <- out$inference
  }
  out
}

#' Estimated means or standardized category probabilities
#' @export
agri_means <- function(object, specs, scale = c("response", "link"), adjust = "tukey",
                       at = list(), level = 0.95, bootstrap = 0L, ..., bootstrap_seed = 123L, bootstrap_workers = 1L,
                       df_method = c("asymptotic", "satterthwaite", "kenward-roger"),
                       cluster = NULL, cluster_type = c("CR2", "CR1", "CR0")) {
  .require_admissible(object, "agri_means")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  scale <- match.arg(scale)
  df_method <- match.arg(df_method)
  if ((df_method != "asymptotic" || !is.null(cluster)) &&
      (bootstrap > 0L || object$engine %in% c("VGAM", "GLMMadaptive")))
    .agri_abort("df_method/cluster-robust covariance apply to the analytic emmeans path only; they are not combined with bootstrap or standardized VGAM/GLMMadaptive means.")
  if (df_method != "asymptotic") .df_method_args(object, df_method)
  if (!is.null(cluster) && !identical(object$engine, "stats"))
    .agri_abort("Cluster-robust covariance is implemented for stats GLMs only in this phase.")

  if ((!missing(bootstrap_seed) || !missing(bootstrap_workers)) &&
      (!object$engine %in% c("stats", "lme4", "glmmTMB") || !isTRUE(bootstrap > 0L)))
    .agri_abort("bootstrap_seed and bootstrap_workers require a supported positive parametric emmeans bootstrap request.")
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || !is.finite(bootstrap) || bootstrap < 0 || bootstrap != floor(bootstrap))
    .agri_abort("bootstrap must be a nonnegative integer.")
  if (object$engine %in% c("stats", "lme4", "glmmTMB") && bootstrap > 0L) {
    if (length(list(...)) || (!missing(adjust) && !identical(tolower(adjust), "none")))
      .agri_abort("Parametric emmeans bootstrap supplies pointwise intervals only; use adjust = 'none' and no extra grid options.")
    return(.bootstrap_emmeans_posthoc(object, "means", specs, scale, bootstrap, at = at, level = level, seed = bootstrap_seed, workers = bootstrap_workers))
  }
  if (object$engine %in% c("VGAM", "GLMMadaptive")) {
    .standardized_guard(scale, list(...))
    specs <- .standardized_spec(specs)
  }
  if (object$engine %in% c("VGAM", "GLMMadaptive") && !.vgam_category_family(object) && bootstrap > 0L) {
    if (!missing(adjust) && !identical(tolower(adjust), "none")) .agri_abort("Scalar bootstrap means provide pointwise intervals only; use adjust = 'none'.")
    tab <- .bootstrap_scalar_posthoc(object, specs, at = at, R = bootstrap, level = level)
    out <- structure(list(method = "fixed-reference parametric bootstrap means", table = tab, scale = "response", adjust = "not_applied", object = object), class = "agri_posthoc")
    return(.attach_inference(out, "means", specs, scale, "none", standardized = TRUE, bootstrap = bootstrap, at = at, confidence_level = level))
  }
  if (object$engine == "VGAM") {
    tab <- .vgam_standardized_predictions(object, specs, at = at,
                                          level = level, bootstrap = bootstrap)
    out <- list(method = "standardized VGAM predictions", table = tab,
                scale = "response", adjust = NA_character_, object = object,
                note = if (.vgam_category_family(object)) "Fixed reference category probabilities or expected component shares; see category bootstrap status." else "VGAM standardized response predictions; see bootstrap metadata.")
    class(out) <- "agri_posthoc"
    return(.attach_inference(out, "means", specs, scale, adjust, standardized = TRUE, bootstrap = bootstrap, at = at, confidence_level = if ("lower.CL" %in% names(tab)) level else NA_real_))
  }
  if (object$engine == "GLMMadaptive") {
    tab <- .mixed_standardized_predictions(object, specs, at = at, level = level, bootstrap = bootstrap)
    pmode <- attr(tab, "prediction_mode") %||% "marginal"
    out <- list(method = paste("standardized GLMMadaptive", pmode, "predictions"), table = tab,
                scale = "response", adjust = NA_character_, object = object,
                note = if (pmode == "marginal")
                  "GLMMadaptive is summarized by standardized marginal point predictions; standardized bootstrap is temporarily disabled." else
                  "For GLMMadaptive zero-inflated/hurdle models, population-marginal prediction is not exposed by the backend; standardized mean-subject response predictions are reported explicitly instead.")
    class(out) <- "agri_posthoc"
    return(.attach_inference(out, "means", specs, scale, adjust, standardized = TRUE, bootstrap = bootstrap, at = at, confidence_level = if (bootstrap > 1L) level else NA_real_))
  }
  .warn_zero_component(object, "agri_means")
  .require_pkg("emmeans", "estimated marginal means and contrasts")
  type <- if (scale == "response") "response" else "link"
  dfm <- .df_method_args(object, df_method)
  em_args <- c(list(object$engine_fit, specs = specs, at = at, type = type), dfm$args, list(...))
  V <- NULL
  if (!is.null(cluster)) {
    V <- .cluster_robust_vcov(object, cluster, match.arg(cluster_type))
    em_args$vcov. <- V
  }
  em <- do.call(emmeans::emmeans, em_args)
  if (!is.null(V)) em <- stats::update(em, df = attr(V, "agri_cluster_robust")$n_clusters - 1L)
  raw <- if (missing(adjust)) summary(em, infer = c(TRUE, TRUE), level = level) else
    summary(em, infer = c(TRUE, TRUE), level = level, adjust = adjust)
  sm <- as.data.frame(raw)
  .check_df_admissible(sm, dfm$df_method)
  out <- list(method = "emmeans", table = sm, emmeans = em,
              df_method = dfm$df_method, cluster_robust = attr(V, "agri_cluster_robust"),
              scale = scale, adjust = adjust, object = object)
  class(out) <- "agri_posthoc"
  # The emmeans path returns analytic intervals; a requested bootstrap count
  # was silently ignored here, so the two calls looked identical.
  .warn_bootstrap_not_honoured(bootstrap, object$engine, "agri_means")
  .attach_inference(out, "means", specs, scale, adjust, raw, em, bootstrap = bootstrap, at = at, dots = list(...), confidence_level = level)
}

# Bootstrapped intervals are implemented only for supported categorical VGAM
# paths. Everywhere else the argument used to be accepted and discarded with no
# trace, which made bootstrap = 200 indistinguishable from bootstrap = 0.
.warn_bootstrap_not_honoured <- function(bootstrap, engine, fn) {
  if (is.null(bootstrap) || !length(bootstrap)) return(invisible(FALSE))
  n <- suppressWarnings(as.integer(bootstrap)[1L])
  if (is.na(n) || n <= 1L) return(invisible(FALSE))
  if (engine %in% c("VGAM", "GLMMadaptive")) return(invisible(FALSE))
  .agri_warn(sprintf(
    "In %s(), 'bootstrap' is not supported by engine '%s' for this operation; analytic intervals are returned. Use agri_bootstrap() for resampling-based intervals here.",
    fn, engine))
  invisible(TRUE)
}

#' Contrasts among treatments or planned comparisons
#'
#' @param equivalence_margin,equivalence_bounds Optional TOST
#'   equivalence bounds on the displayed estimate scale: one symmetric
#'   margin for differences, or explicit lower/upper bounds (ratio
#'   bounds, e.g. c(1/1.10, 1.10), for ratio/odds-ratio displays).
#'   Equivalence is declared only when both one-sided tests reject;
#'   a non-significant difference or shared letters never prove it.
#' @param equivalence_alpha One-sided TOST alpha; the reported
#'   interval has level 1 - 2 * equivalence_alpha.
#' @export
agri_contrasts <- function(object, specs = NULL, method = "pairwise",
                           adjust = "tukey", scale = c("response", "link"),
                           weights = NULL, control = NULL, bootstrap = 0L, ..., bootstrap_seed = 123L, bootstrap_workers = 1L,
                           equivalence_margin = NULL, equivalence_bounds = NULL,
                           equivalence_alpha = 0.05,
                           df_method = c("asymptotic", "satterthwaite", "kenward-roger"),
                           cluster = NULL, cluster_type = c("CR2", "CR1", "CR0")) {
  .require_admissible(object, "agri_contrasts")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  scale <- match.arg(scale)
  df_method <- match.arg(df_method)
  if ((df_method != "asymptotic" || !is.null(cluster)) &&
      (bootstrap > 0L || object$engine %in% c("VGAM", "GLMMadaptive")))
    .agri_abort("df_method/cluster-robust covariance apply to the analytic emmeans path only; they are not combined with bootstrap or standardized VGAM/GLMMadaptive contrasts.")
  if (df_method != "asymptotic") .df_method_args(object, df_method)
  if (!is.null(cluster) && !identical(object$engine, "stats"))
    .agri_abort("Cluster-robust covariance is implemented for stats GLMs only in this phase.")

  if ((!missing(bootstrap_seed) || !missing(bootstrap_workers)) &&
      (!object$engine %in% c("stats", "lme4", "glmmTMB") || !isTRUE(bootstrap > 0L)))
    .agri_abort("bootstrap_seed and bootstrap_workers require a supported positive parametric emmeans bootstrap request.")
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || !is.finite(bootstrap) || bootstrap < 0 || bootstrap != floor(bootstrap))
    .agri_abort("bootstrap must be a nonnegative integer.")
  if (object$engine %in% c("stats", "lme4", "glmmTMB") && bootstrap > 0L) {
    if (!identical(tolower(adjust), "none") || length(list(...)) || !is.null(weights))
      .agri_abort("Parametric emmeans bootstrap supplies pointwise intervals only; use adjust = 'none' and no extra grid options.")
    if (!is.null(equivalence_margin) || !is.null(equivalence_bounds))
      .agri_abort("TOST equivalence is not combined with the parametric bootstrap contrast table (its estimate scale is recorded in estimate_column); use the analytic contrast interface for equivalence.")
    return(.bootstrap_emmeans_posthoc(object, "contrasts", specs, scale, bootstrap, method = method, control = control, seed = bootstrap_seed, workers = bootstrap_workers))
  }
  requested_adjust <- adjust
  if (is.list(method)) {
    if (df_method != "asymptotic" || !is.null(cluster))
      .agri_abort("df_method/cluster-robust covariance are not combined with planned-coefficient contrasts in this phase.")
    if (!is.null(weights) || !is.null(control)) .agri_abort("Use named planned coefficients without weights or control overrides.")
    .warn_bootstrap_not_honoured(bootstrap, object$engine, "agri_contrasts")
    return(agri_planned_contrasts(object, specs, coefficients = method,
      adjust = if (missing(adjust)) "holm" else adjust, scale = scale, ...,
      equivalence_margin = equivalence_margin,
      equivalence_bounds = equivalence_bounds,
      equivalence_alpha = equivalence_alpha))
  }
  if (is.character(method) && length(method) == 1L && !is.na(method)) {
    key <- tolower(method)
    control_method <- key %in% c("dunnett", "trt.vs.ctrl", "trt.vs.ctrl1", "trt.vs.ctrlk")
    pair_method <- key %in% c("pairwise", "revpairwise", "tukey")
    if (!pair_method && tolower(adjust) == "tukey" && !missing(adjust))
      .agri_abort("Tukey adjustment requires a complete pairwise contrast family; use Dunnett or a general adjustment for other contrasts.")
    if (!pair_method && !control_method && missing(adjust)) {
      adjust <- "holm"
      .agri_warn("Using Holm for a non-pairwise contrast family; Tukey is not appropriate.")
    }
  }
  if (object$engine %in% c("VGAM", "GLMMadaptive")) {
    .standardized_guard(scale, list(...), weights, method)
    specs <- .standardized_spec(specs)
  }
  if (object$engine %in% c("VGAM", "GLMMadaptive") && !.vgam_category_family(object) && bootstrap > 0L) {
    if (!identical(tolower(adjust), "none")) .agri_abort("Scalar bootstrap contrasts provide pointwise intervals only; explicitly use adjust = 'none' or use the analytic contrast interface.")
    tab <- .bootstrap_scalar_posthoc(object, specs, R = bootstrap, method = method, control = control)
    out <- structure(list(method = "fixed-reference parametric bootstrap differences", table = tab, scale = "response", adjust = "not_applied", object = object), class = "agri_posthoc")
    out <- .attach_inference(out, "contrasts", specs, scale, requested_adjust, standardized = TRUE, bootstrap = bootstrap)
    return(.finish_contrasts_tost(out, equivalence_margin, equivalence_bounds, equivalence_alpha, requested_adjust))
  }
  if (object$engine == "VGAM") {
    if (is.null(specs)) .agri_abort("For VGAM models, provide one predictor in 'specs'.")
    if (missing(adjust) && tolower(method) %in% c("dunnett", "trt.vs.ctrl")) adjust <- "dunnettx"
    means <- .vgam_standardized_predictions(object, specs, bootstrap = bootstrap)
    tab <- if (.vgam_category_family(object)) .vgam_category_contrasts(means, specs, adjust, method, control) else
      .standardized_pairwise(means, specs = specs, adjust = adjust, method = method, control = control)
    out <- list(method = "VGAM standardized response/category probability differences", table = tab,
                scale = "response", adjust = attr(tab, "adjustment_applied") %||% (if ("p.value.adj" %in% names(tab)) adjust else "not_applied"),
                adjustment_note = attr(tab, "adjustment_note"), object = object)
    class(out) <- "agri_posthoc"
    out <- .attach_inference(out, "contrasts", specs, scale, requested_adjust, standardized = TRUE, bootstrap = bootstrap)
    return(.finish_contrasts_tost(out, equivalence_margin, equivalence_bounds, equivalence_alpha, requested_adjust))
  }
  if (object$engine == "GLMMadaptive") {
    if (is.null(specs)) .agri_abort("For GLMMadaptive standardized contrasts, provide one predictor in 'specs'.")
    means <- .mixed_standardized_predictions(object, specs, bootstrap = bootstrap)
    tab <- .standardized_pairwise(means, specs = specs, adjust = adjust, method = method, control = control)
    out <- list(method = "GLMMadaptive standardized response differences", table = tab,
                scale = "response", adjust = if (bootstrap > 1L) adjust else "not_applied",
                adjustment_note = attr(tab, "adjustment_note"), object = object)
    class(out) <- "agri_posthoc"
    out <- .attach_inference(out, "contrasts", specs, scale, requested_adjust, standardized = TRUE, bootstrap = bootstrap)
    return(.finish_contrasts_tost(out, equivalence_margin, equivalence_bounds, equivalence_alpha, requested_adjust))
  }
  .warn_zero_component(object, "agri_contrasts")
  .require_pkg("emmeans", "multiple comparisons")
  dfm <- .df_method_args(object, df_method)
  em_args <- c(list(object$engine_fit, specs = specs,
                    type = if (scale == "response") "response" else "link"), dfm$args, list(...))
  V <- NULL
  if (!is.null(cluster)) {
    V <- .cluster_robust_vcov(object, cluster, match.arg(cluster_type))
    em_args$vcov. <- V
  }
  em <- do.call(emmeans::emmeans, em_args)
  if (!is.null(V)) em <- stats::update(em, df = attr(V, "agri_cluster_robust")$n_clusters - 1L)
  method_key <- tolower(as.character(method)[1L])
  dunnett <- method_key %in% c("dunnett", "trt.vs.ctrl", "trt.vs.ctrl1", "trt.vs.ctrlk")
  if (!dunnett && tolower(adjust) %in% c("dunnett", "dunnettx")) .agri_abort("Specify a treatment-versus-control method explicitly for Dunnett adjustment.")
  if (dunnett && !is.null(weights)) .agri_abort("Specify Dunnett control without custom contrast weights.")
  if (!is.null(weights)) {
    # `weights` is a weighting specification, not a contrast family. Passing it
    # as `method` produced "Contrast function 'equal.emmc' not found".
    ct <- emmeans::contrast(em, method = method, weights = weights, adjust = adjust)
  } else if (dunnett) {
    specs_var <- .spec_var(specs)
    levs <- if (is.null(specs_var)) NULL else try(levels(em)[[specs_var]], silent = TRUE)
    if (is.null(specs_var) || inherits(levs, "try-error") || is.null(levs)) {
      grd <- try(as.data.frame(em), silent = TRUE)
      levs <- if (!is.null(specs_var) && !inherits(grd, "try-error") &&
                  specs_var %in% names(grd)) {
        unique(as.character(grd[[specs_var]]))
      } else NULL
    }
    if (is.null(control)) {
      control <- if (length(levs)) levs[1L] else 1L
      # Adopting the first level silently compares everything against whatever
      # happens to be first, which is rarely the untreated check.
      .agri_warn(sprintf(
        "No 'control' level given for Dunnett contrasts; using the first level, '%s'. Pass 'control' explicitly when the untreated check is not the first level.",
        as.character(control)[1L]))
    }
    if (length(control) != 1L || is.na(control) ||
        (is.numeric(control) && (!is.finite(control) || control < 1 || control > .Machine$integer.max || control != floor(control))))
      .agri_abort("Invalid control index or level; specify one exact control.")
    ref <- if (is.numeric(control)) as.integer(control) else match(as.character(control), levs)
    if (!is.finite(ref) || ref < 1L || (length(levs) && ref > length(levs))) {
      .agri_abort(sprintf(
        "Control level '%s' was not found. Available levels: %s.",
        as.character(control)[1L],
        if (length(levs)) paste(levs, collapse = ", ") else "none resolved"))
    }
    # emmeans' trt.vs.ctrl family uses Dunnett-style adjustment by default.
    adj_use <- if (tolower(adjust) %in% c("dunnett", "dunnettx", "tukey")) "dunnettx" else adjust
    ct <- emmeans::contrast(em, method = "trt.vs.ctrl", ref = ref, adjust = adj_use)
    method <- "dunnett"
    adjust <- adj_use
  } else {
    ct <- emmeans::contrast(em, method = method, adjust = adjust)
  }
  raw <- summary(ct, infer = c(TRUE, TRUE))
  tab <- as.data.frame(raw)
  .check_df_admissible(tab, dfm$df_method)
  out <- list(method = method, table = tab, contrasts = ct, scale = scale,
              df_method = dfm$df_method, cluster_robust = attr(V, "agri_cluster_robust"),
              adjust = adjust, control = control, object = object)
  class(out) <- "agri_posthoc"
  .warn_bootstrap_not_honoured(bootstrap, object$engine, "agri_contrasts")
  out <- .attach_inference(out, "contrasts", specs, scale, requested_adjust, raw, ct, bootstrap = bootstrap, dots = list(...))
  .finish_contrasts_tost(out, equivalence_margin, equivalence_bounds, equivalence_alpha, requested_adjust)
}

#' Estimate or compare trends
#' @export
agri_trends <- function(object, variable, by = NULL, delta = NULL, ...) {
  .require_admissible(object, "agri_trends")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  if (object$engine %in% c("VGAM", "GLMMadaptive") && (!is.null(by) || length(list(...)))) .agri_abort("Grouped trends and additional arguments are not implemented for standardized numerical trends.")
  if (object$engine == "GLMMadaptive") {
    data <- object$data
    if (!variable %in% names(data) || !is.numeric(data[[variable]])) .agri_abort("GLMMadaptive numerical trends require a numeric predictor.")
    d <- delta %||% (diff(range(data[[variable]], na.rm = TRUE)) * 1e-4 + sqrt(.Machine$double.eps))
    nd1 <- data; nd2 <- data; nd1[[variable]] <- nd1[[variable]] - d / 2; nd2[[variable]] <- nd2[[variable]] + d / 2
    pred_mode <- if (.glmmadaptive_extra_zero(object)) "response" else "marginal"
    p1 <- agri_predict(object, newdata = nd1, type = pred_mode); p2 <- agri_predict(object, newdata = nd2, type = pred_mode)
    tab <- data.frame(trend = mean((as.numeric(p2) - as.numeric(p1)) / d, na.rm = TRUE))
    out <- list(method = "finite-difference standardized GLMMadaptive trend", table = tab, object = object)
    class(out) <- "agri_posthoc"; return(.attach_inference(out, "trends", variable, "response", standardized = TRUE))
  }
  if (object$engine != "VGAM") {
    .require_pkg("emmeans", "estimated marginal trends")
    # `delta` was previously accepted and discarded on this branch, which is
    # the branch that serves stats, glmmTMB, gamlss and ordinal. emtrends
    # exposes it as `delta.var`.
    if (is.null(delta)) {
      tr <- emmeans::emtrends(object$engine_fit, specs = by, var = variable, ...)
    } else {
      tr <- emmeans::emtrends(object$engine_fit, specs = by, var = variable,
                              delta.var = delta, ...)
    }
    raw <- summary(tr, infer = c(TRUE, TRUE))
    out <- list(method = "emtrends", table = as.data.frame(raw), trends = tr, object = object)
    class(out) <- "agri_posthoc"
    return(.attach_inference(out, "trends", variable, summary = raw, grid = tr, dots = list(...), by = by))
  }
  data <- object$data
  if (!variable %in% names(data) || !is.numeric(data[[variable]])) .agri_abort("VGAM numerical trends require a numeric predictor.")
  d <- delta %||% (diff(range(data[[variable]], na.rm = TRUE)) * 1e-4 + sqrt(.Machine$double.eps))
  nd1 <- data; nd2 <- data
  nd1[[variable]] <- nd1[[variable]] - d / 2
  nd2[[variable]] <- nd2[[variable]] + d / 2
  p1 <- stats::predict(object$engine_fit, newdata = nd1, type = "response")
  p2 <- stats::predict(object$engine_fit, newdata = nd2, type = "response")
  der <- (p2 - p1) / d
  if (is.null(dim(der))) der <- matrix(der, ncol = 1L)
  tab <- data.frame(outcome = colnames(der) %||% paste0("outcome", seq_len(ncol(der))),
                    trend = colMeans(der, na.rm = TRUE), stringsAsFactors = FALSE)
  out <- list(method = "finite-difference standardized VGAM trend", table = tab, object = object)
  class(out) <- "agri_posthoc"
  .attach_inference(out, "trends", variable, "response", standardized = TRUE)
}

#' Average marginal effects (standardized over the observed rows)
#'
#' @param object An admissible agri_model.
#' @param variables Variables to average over; NULL uses declared
#'   treatment factors and numeric covariates in the fixed formula,
#'   excluding response, blocking and experimental-unit columns.
#' @param type "difference" (pairwise differences for categorical
#'   variables, average slope for numeric variables) or "ratio"
#'   (categorical only), on the response scale.
#' @param target "typical" (random effects zero) or "population"
#'   (integrated over the random-effects distribution; single random
#'   intercept for glmmTMB/lme4, backend marginal for GLMMadaptive).
#'   The two are different estimands and are never interchanged silently.
#' @param level Confidence level for delta-method intervals.
#' @param ... Not used; extra arguments are refused so the estimand
#'   cannot be changed through backend options.
#' @details The focal variable is set counterfactually for every
#'   observed row and predictions are averaged (standardization).
#'   For zero-inflated/hurdle fits the prediction is the unconditional
#'   mean including the zero process, unlike conditional-component
#'   reference-grid means from agri_means(). Standard errors are
#'   delta-method in the fixed-effect coefficients where supported
#'   (stats/glmmTMB/lme4, declared families); otherwise point estimates
#'   are returned with SE = NA and the limitation recorded. VGAM and
#'   GLMMadaptive keep their standardized means/trends paths.
#' @return An agri_posthoc object whose table carries term, contrast,
#'   estimate, SE, statistic, P value, interval, target and effect type,
#'   with the estimand contract in $inference$estimand.
#' @export
agri_effects <- function(object, variables = NULL,
                         type = c("difference", "ratio"),
                         target = c("typical", "population"),
                         level = 0.95, ...) {
  .require_admissible(object, "agri_effects")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  type <- match.arg(type); target <- match.arg(target)
  if (length(list(...)))
    .agri_abort("Extra arguments are not supported in agri_effects(); the average-effect estimand is declared by type and target.")
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    .agri_abort("Confidence level must be strictly between zero and one.")
  if (object$engine == "VGAM") {
    if (is.null(variables) || length(variables) != 1L) .agri_abort("For VGAM, provide one variable; agri_trends() or agri_means() will be used according to its type.")
    if (is.numeric(object$data[[variables]])) return(agri_trends(object, variable = variables))
    return(agri_means(object, specs = variables))
  }
  if (is.null(variables)) variables <- .ame_variables_default(object)
  if (!is.character(variables) || !length(variables) || anyNA(variables) || anyDuplicated(variables))
    .agri_abort("Provide one or more distinct variable names for average marginal effects.")
  tab <- .ame_table(object, variables, type = type, target = target, level = level)
  out <- list(method = sprintf("average marginal effects (%s, %s target, standardized over observed rows)", type, target),
              table = tab, scale = "response", adjust = "not_applied",
              object = object, note = attr(tab, "se_method"))
  class(out) <- "agri_posthoc"
  out <- .attach_inference(out, "effects_ame", variables, "response", "none",
                           standardized = TRUE, confidence_level = level)
  # The generic standardized target is refined by the declared AME target.
  out$inference$estimand <- .estimand_contract(
    object, "effects_ame",
    target = if (identical(target, "population")) "population_marginal" else "typical_unit",
    scale = sprintf("response %s", type),
    averaging = "observed rows with focal variable set counterfactually (standardization)",
    comparison_family = "average marginal effects; no multiplicity adjustment")
  out$inference$estimand_component <- out$inference$estimand$target
  out$inference$se_method <- attr(tab, "se_method")
  out$audit <- .inference_audit(out$inference)
  attr(out$table, "agri_inference") <- out$inference
  out
}

#' Generate model predictions
#'
#' @details `type = "typical"` sets random effects to zero
#'   (`re.form = NA`): prediction for a typical block / typical
#'   experimental unit, with no integration over the random-effects
#'   distribution. `type = "population_marginal"` integrates the
#'   conditional mean over the fitted random-effects distribution
#'   (Gauss-Hermite over a single random intercept for glmmTMB/lme4,
#'   including the unconditional zero-inflated/hurdle mean; backend
#'   marginal prediction for GLMMadaptive; identical to response when
#'   there are no random effects). Richer random structures or
#'   undeclared families are refused, never approximated silently.
#'   The legacy `type = "marginal"` value is kept for API
#'   compatibility and keeps its previous numeric meaning: typical-unit
#'   for glmmTMB/lme4, backend population-marginal for GLMMadaptive.
#'   The attached `agri_prediction` attribute records the estimand.
#' @export
agri_predict <- function(object, newdata = NULL,
                         type = c("response", "link", "conditional", "marginal",
                                  "typical", "population_marginal", "parameter"), ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  type <- match.arg(type)
  value <- if (identical(type, "population_marginal")) {
    .population_marginal_predict(object, newdata, list(...))
  } else if (identical(type, "typical")) {
    # GLMMadaptive "marginal" is population-marginal; its typical /
    # mean-subject prediction is the response prediction.
    .predict_backend(object, newdata,
                     if (identical(object$engine, "GLMMadaptive")) "response" else "marginal", ...)
  } else {
    .predict_backend(object, newdata, type, ...)
  }
  .prediction_contract(value, object, type, list(...))
}

.predict_backend <- function(object, newdata, type, ...) {
  fit <- object$engine_fit
  nd <- newdata
  if (object$engine == "gamlss2") return(.predict_gamlss2(object, nd, type, list(...)))
  if (type == "parameter" && object$engine == "gamlss") {
    dots <- list(...)
    if (length(dots) && !identical(names(dots), "what")) .agri_abort("Only what is supported for GAMLSS parameter predictions.")
    scope <- .distribution_scope(object)
    what <- dots$what %||% "mu"
    if (!is.character(what) || length(what) != 1L || is.na(what) || !what %in% scope$parameters)
      .agri_abort("Requested GAMLSS parameter is not active.")
    return(.distribution_parameters(object, scope, nd)[[what]])
  }
  if (type == "parameter") .agri_abort("type = parameter is implemented only for GAMLSS and gamlss2.")
  if (object$engine == "gamlss") {
    what <- if (type == "response") "mu" else "mu"
    return(stats::predict(fit, newdata = nd, type = if (type == "link") "link" else "response", what = what, ...))
  }
  if (object$engine == "VGAM") {
    return(stats::predict(fit, newdata = nd, type = if (type == "link") "link" else "response", ...))
  }
  if (object$engine == "ordinal") {
    # ordinal::predict.clm/clmm returns a list; probabilities for all categories
    # require newdata without the response column.
    nd_ord <- nd
    if (is.null(nd_ord)) nd_ord <- object$data
    rname <- object$response$name
    if (length(rname) == 1L && rname %in% names(nd_ord)) nd_ord[[rname]] <- NULL
    ord_type <- if (type == "link") "linear.predictor" else "prob"
    pr <- stats::predict(fit, newdata = nd_ord, type = ord_type, ...)
    return(if (is.list(pr) && !is.null(pr$fit)) pr$fit else pr)
  }
  if (object$engine == "brms") {
    .require_pkg("brms", "Bayesian prediction through brms")
    # Posterior mean of the expected value; typical = random effects zero
    # (re_formula = NA), conditional/response keep fitted random effects.
    re <- if (type == "marginal") NA else NULL
    ep <- brms::posterior_epred(fit, newdata = nd, re_formula = re, ...)
    return(colMeans(ep))
  }
  if (object$engine == "glmmTMB") {
    if (type == "marginal") return(stats::predict(fit, newdata = nd, type = "response", re.form = NA, ...))
    if (type == "conditional") return(stats::predict(fit, newdata = nd, type = "response", re.form = NULL, ...))
    return(stats::predict(fit, newdata = nd, type = type, ...))
  }
  if (object$engine == "lme4") {
    pred_type <- if (type == "link") "link" else "response"
    if (type == "marginal") return(stats::predict(fit, newdata = nd, type = pred_type, re.form = NA, ...))
    if (type == "conditional") return(stats::predict(fit, newdata = nd, type = pred_type, re.form = NULL, ...))
    return(stats::predict(fit, newdata = nd, type = pred_type, ...))
  }
  if (object$engine == "GLMMadaptive") {
    if (type == "marginal" && .glmmadaptive_extra_zero(object)) {
      .agri_abort(paste0(
        "Population-marginal prediction for GLMMadaptive models with an additional zero/hurdle process is not available through the backend. ",
        "Use type = 'response' for explicitly labelled mean-subject predictions, or use a separately validated integration procedure when population-level marginalization is required."
      ))
    }
    pred_type <- if (type == "link") "link" else "response"
    mode <- if (type == "marginal") "marginal" else if (type == "conditional") "subject_specific" else "mean_subject"
    dots <- list(...)
    # marginal_coefs() behind marginal prediction spawns a PSOCK cluster by
    # default; keep prediction serial unless the caller explicitly asks.
    if (is.null(dots$cores)) dots$cores <- 1L
    return(do.call(stats::predict, c(list(fit, newdata = nd, type = mode, type_pred = pred_type), dots)))
  }
  stats::predict(fit, newdata = nd, type = if (type %in% c("conditional", "marginal")) "response" else type, ...)
}

#' Compact-letter display
#' @export
agri_cld <- function(object, specs, adjust = "tukey", ...,
                     alpha = 0.05, scale = c("response", "link"), level = 0.95,
                     language = c("en", "pt")) {
  if (inherits(specs, "formula")) {
    if (length(specs) != 2L || !is.symbol(specs[[2L]]))
      .agri_abort("For factorial letters supply a character vector of factors or use agri_factorial_cld().")
    specs <- as.character(specs[[2L]])
  }
  dots <- list(...)
  if ("type" %in% names(dots)) {
    if (!missing(scale)) .agri_abort("Specify either scale or the legacy type argument, not both.")
    scale <- dots$type; dots$type <- NULL
  }
  do.call(agri_factorial_cld, c(list(object = object, factors = specs, adjust = adjust,
    alpha = alpha, scale = match.arg(scale, c("response", "link")), level = level,
    language = match.arg(language)), dots))
}

#' Simple effects within levels of another experimental factor
#' @export
agri_simple_effects <- function(object, focal, by, adjust = "tukey",
                                scale = c("response", "link"), bootstrap = 0L, ...) {
  .require_admissible(object, "agri_simple_effects")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  scale <- match.arg(scale)
  focal <- as.character(focal)[1L]; by <- as.character(by)[1L]
  .assert_columns(object$data, c(focal, by), "simple effects")
  if (object$engine %in% c("VGAM", "GLMMadaptive")) {
    .standardized_guard(scale, list(...))
    bylev <- if (is.factor(object$data[[by]])) levels(object$data[[by]]) else unique(object$data[[by]])
    rows <- lapply(bylev, function(bv) {
      if (object$engine == "VGAM") {
        mm <- .vgam_standardized_predictions(object, focal, at = stats::setNames(list(bv), by), bootstrap = bootstrap)
      } else {
        mm <- .mixed_standardized_predictions(object, focal, at = stats::setNames(list(bv), by), bootstrap = bootstrap)
      }
      cc <- if (.vgam_category_family(object)) .vgam_category_contrasts(mm, focal, adjust) else
        .standardized_pairwise(mm, focal, adjust = adjust)
      cc[[by]] <- bv
      cc
    })
    if (.vgam_category_family(object)) {
      if (length(unique(vapply(rows, function(x) paste(names(x), collapse = ","), character(1)))) > 1L)
        .agri_abort("Category simple-effect strata have inconsistent inferential availability; inspect each stratum separately.")
    }
    tab <- do.call(rbind, rows)
    if (.vgam_category_family(object)) {
      attr(tab, "adjustment_applied") <- attr(rows[[1L]], "adjustment_applied")
      attr(tab, "interval_adjustment") <- attr(rows[[1L]], "interval_adjustment")
      attr(tab, "category_bootstrap") <- stats::setNames(lapply(rows, function(x) attr(x, "category_bootstrap")), as.character(bylev))
      attr(tab, "category_estimand") <- attr(rows[[1L]], "category_estimand")
      attr(tab, "category_reference") <- attr(rows[[1L]], "category_reference")
    }
    out <- list(method = "standardized simple-effect contrasts", table = tab,
                scale = "response", adjust = attr(tab, "adjustment_applied") %||% (if ("p.value.adj" %in% names(tab)) adjust else "not_applied"),
                object = object)
    class(out) <- "agri_posthoc"
    out$adjustment_note <- attr(rows[[1L]], "adjustment_note")
    return(.attach_inference(out, "simple_effects", focal, scale, adjust, standardized = TRUE, bootstrap = bootstrap, by = by))
  }
  .require_pkg("emmeans", "simple effects")
  type <- if (scale == "response") "response" else "link"
  spec <- stats::as.formula(sprintf("~ %s | %s", .bt(focal), .bt(by)))
  em <- emmeans::emmeans(object$engine_fit, specs = spec, type = type, ...)
  ct <- emmeans::contrast(em, method = "pairwise", by = by, adjust = adjust)
  raw <- summary(ct, infer = c(TRUE, TRUE))
  out <- list(method = "simple effects", table = as.data.frame(raw),
              emmeans = em, contrasts = ct, scale = scale, adjust = adjust, object = object)
  class(out) <- "agri_posthoc"
  .attach_inference(out, "simple_effects", spec, scale, adjust, raw, ct, dots = list(...), by = by)
}

#' Interaction contrasts for factorial effects
#' @export
agri_interaction_contrast <- function(object, factors, interaction = "pairwise",
                                      adjust = "holm", scale = c("response", "link"), ...) {
  .require_admissible(object, "agri_interaction_contrast")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  factors <- as.character(factors)
  if (length(factors) < 2L) .agri_abort("Provide at least two factor names for an interaction contrast.")
  .assert_columns(object$data, factors, "interaction contrast")
  if (object$engine %in% c("VGAM", "GLMMadaptive")) {
    .agri_abort("General interaction-contrast tensors are not silently approximated for VGAM/GLMMadaptive standardized predictions. Use agri_simple_effects() or explicit planned probability/response contrasts.")
  }
  scale <- match.arg(scale)
  .require_pkg("emmeans", "interaction contrasts")
  em <- emmeans::emmeans(object$engine_fit, specs = factors,
                         type = if (scale == "response") "response" else "link", ...)
  int_method <- if (length(interaction) == 1L) rep(interaction, length(factors)) else interaction
  ct <- emmeans::contrast(em, interaction = int_method, adjust = adjust)
  raw <- summary(ct, infer = c(TRUE, TRUE))
  out <- list(method = "interaction contrast", table = as.data.frame(raw),
              emmeans = em, contrasts = ct, scale = scale, adjust = adjust, object = object)
  class(out) <- "agri_posthoc"
  .attach_inference(out, "interaction_contrast", factors, scale, adjust, raw, ct, dots = list(...))
}
