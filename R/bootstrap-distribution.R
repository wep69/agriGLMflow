# Restricted parametric adapters. The design and reference rows never change.
.bootstrap_extended_rows <- function(object) {
  d <- object$data; fit <- object$engine_fit; e <- object$engine
  if (e %in% c("gamlss", "gamlss2")) {
    sc <- .distribution_scope(object)
    # Match native likelihood and predictor spaces to the declared analysis.
    .anodev_dist_ll(object, sc$formulas)
    return(invisible(TRUE))
  }
  if (e == "GLMMadaptive") {
    info <- .anodev_mixed_info(object, "conditional")
    parts <- .split_single_random_formula(object$formula)
    group_name <- as.character(parts$random[[2L]][[3L]])
    group <- d[[group_name]]
    # GLMMadaptive >= 0.9.9 stores id as a one-column data frame, not a vector.
    fit_id <- fit$id
    if (is.data.frame(fit_id)) {
      if (ncol(fit_id) != 1L || !identical(names(fit_id), group_name))
        .agri_abort("GLMMadaptive response or group row identity cannot be verified.")
      fit_id <- fit_id[[1L]]
    }
    if (length(fit_id) != nrow(d) || !identical(match(fit_id, unique(fit_id)), match(group, unique(group))) ||
        !identical(as.numeric(stats::model.response(info$frame)), as.numeric(d[[object$response$name]])))
      .agri_abort("GLMMadaptive response or group row identity cannot be verified.")
    return(invisible(TRUE))
  }
  X <- stats::model.matrix(fit, type = "lm")
  declared <- .anodev_dist_matrix(object$formula, d)$X
  if (!identical(rownames(X), rownames(d)) || !identical(dim(X), dim(declared)) ||
      !.anodev_dist_equal(X, declared)) .agri_abort("VGAM fitted predictor rows cannot be verified.")
  if (.vgam_category_family(object)) {
    .anodev_dist_ll(object)
  } else {
    y <- methods::slot(fit, "y")
    if (!is.numeric(y) || length(y) != nrow(d) || !identical(as.numeric(y), as.numeric(d[[object$response$name]])))
      .agri_abort("VGAM native response rows cannot be verified.")
  }
  invisible(TRUE)
}

.bootstrap_extended_plan <- function(object, type, unit) {
  e <- object$engine; d <- object$data; des <- object$design
  if (type != "parametric" || !is.null(unit)) .agri_abort("This engine currently supports only fixed-design parametric bootstrap.")
  if (is.null(des) || length(object$response$name) != 1L || length(object$response$denominator) ||
      !is.symbol(object$formula[[2L]]) || as.character(object$formula[[2L]]) != object$response$name ||
      anyNA(d) || isTRUE(object$additive)) .agri_abort("Extended bootstrap requires complete scalar-response data and an explicit linear experimental design.")
  if (e == "GLMMadaptive") {
    parts <- .split_single_random_formula(object$formula)
    rt <- parts$random[[2L]]
    group_name <- if (is.call(rt) && length(rt) == 3L && is.symbol(rt[[3L]])) as.character(rt[[3L]]) else ""
    if (object$family != "poisson" || .glmmadaptive_extra_zero(object) ||
        !identical(object$engine_fit$family$link, "log") || !is.call(rt) || !identical(rt[[1L]], as.name("|")) || !identical(rt[[2L]], 1) ||
        length(des$blocking) != 1L || !identical(group_name, des$blocking[[1L]]) ||
        !identical(des$options$block_effect, "random") || length(des$experimental_units) ||
        any(!names(object$engine_args) %in% "control") || !is.numeric(d[[object$response$name]]))
      .agri_abort("GLMMadaptive bootstrap is restricted to log-Poisson with one declared random block intercept.")
    if (length(unique(d[[group_name]])) < 10L) .agri_warn("Few independent blocks; parametric bootstrap calibration requires local review.")
  } else {
    if (.design_has_random(des) || .check_random_syntax(object$formula) || length(des$experimental_units) ||
        !des$design %in% c("crd", "rcbd", "factorial")) .agri_abort("Distribution bootstrap requires independent rows conditional on declared fixed effects.")
    if (e == "VGAM") {
      if (length(object$engine_args) || length(object$family_args)) .agri_abort("VGAM extended bootstrap requires default backend and family options.")
      if (.vgam_category_family(object)) {
        if (!is.factor(d[[object$response$name]])) .agri_abort("Grouped categories and compositions are not enabled.")
      } else if (!object$family %in% c("vgam_pospoisson", "vgam_zapoisson", "vgam_zipoisson") || !is.numeric(d[[object$response$name]]))
        .agri_abort("No verified scalar simulation adapter for this VGAM family.")
    } else {
      .distribution_scope(object)
      if (!is.numeric(d[[object$response$name]]) || any(!names(object$engine_args) %in% c("sigma.formula", "nu.formula", "tau.formula", "maxit", "eps")))
        .agri_abort("Distribution bootstrap requires scalar numeric responses and explicit ordinary parameter formulas.")
    }
  }
  .bootstrap_extended_rows(object)
  list(unit = NULL, mode = "fixed_design_parametric", n_units = if (e == "GLMMadaptive") length(unique(d[[group_name]])) else nrow(d), strata = NULL)
}

.bootstrap_extended_draw <- function(object) {
  e <- object$engine; d <- object$data; n <- nrow(d)
  if (e %in% c("gamlss", "gamlss2")) {
    a <- .distribution_diagnostic_data(object)
    return(.distribution_eval(object$family, a$parameters, "random", NULL))
  }
  if (e == "VGAM" && .vgam_category_family(object)) {
    a <- .vgam_category_schema(object)
    p <- .vgam_probability_matrix(.vgam_fitted(object$engine_fit), a$labels, n)
    y <- factor(a$labels[vapply(seq_len(n), function(i) sample.int(ncol(p), 1L, prob = p[i, ]), integer(1))], levels = a$labels, ordered = is.ordered(a$y))
    if (any(table(y) == 0L)) .agri_abort("Simulated category absent.")
    return(y)
  }
  z <- if (e == "GLMMadaptive") stats::simulate(object$engine_fit, nsim = 1L, new_RE = TRUE, acount_MLEs_var = FALSE) else stats::simulate(object$engine_fit, nsim = 1L)
  if (!(is.matrix(z) || is.data.frame(z)) || !identical(dim(z), c(n, 1L))) .agri_abort("Native simulation did not return one response per analysis row.")
  y <- z[, 1L]
  if (!is.numeric(y) || any(!is.finite(y) | y < 0 | y != floor(y)) ||
      (object$family == "vgam_pospoisson" && any(y == 0))) .agri_abort("Native simulation violated count support.")
  y
}

.bootstrap_extended_stat <- function(object, reference, request) {
  if (object$engine %in% c("gamlss", "gamlss2")) {
    a <- do.call(agri_distribution_predict, c(list(object = object, newdata = reference), request))
    key <- if ("parameter" %in% names(a)) a$parameter else sprintf("%.17g", a$value)
    ids <- paste0(request$type, "_", key, "_row", a$row)
    return(stats::setNames(a$estimate, ids))
  }
  if (object$engine == "VGAM" && .vgam_category_family(object)) {
    labels <- .vgam_category_schema(object)$labels
    p <- .vgam_probability_matrix(.vgam_predict_response(object$engine_fit, newdata = reference), labels, nrow(reference))
    return(stats::setNames(as.numeric(p), paste0("category", rep(seq_along(labels), each = nrow(reference)), "_row", rep(seq_len(nrow(reference)), length(labels)))))
  }
  z <- agri_predict(object, newdata = reference, type = if (object$engine == "GLMMadaptive") "marginal" else "response")
  if (!is.numeric(z) || length(z) != nrow(reference) || any(!is.finite(z) | z < 0)) .agri_abort("Scalar response predictions are not available on the fixed reference.")
  stats::setNames(as.numeric(z), paste0("row", seq_len(nrow(reference))))
}

#' Parametric bootstrap for distributional and category predictions
#' @param object A fitted agri_model with a supported extended adapter.
#' @param newdata Fixed prediction rows; defaults to the original data.
#' @param type Natural parameters, centiles, cumulative probabilities, category probabilities or response means.
#' @param probs Centile probabilities in (0,1).
#' @param threshold Finite thresholds for cumulative probabilities.
#' @param R Number of replicates.
#' @param seed Integer RNG seed.
#' @param workers Number of PSOCK workers.
#' @return An agri_bootstrap object with named estimands, reference, draws and ledger.
#' @export
agri_distribution_bootstrap <- function(object, newdata = NULL, type = c("parameter", "quantile", "cdf", "category", "response"),
                                        probs = c(.05, .5, .95), threshold = NULL, R = 1000L, seed = 123L, workers = 1L) {
  .require_admissible(object, "agri_distribution_bootstrap")
  type <- match.arg(type)
  e <- object$engine
  if (!e %in% c("gamlss", "gamlss2", "VGAM", "GLMMadaptive")) .agri_abort("Unsupported extended bootstrap engine.")
  allowed <- if (e %in% c("gamlss", "gamlss2")) c("parameter", "quantile", "cdf") else if (.vgam_category_family(object)) "category" else "response"
  if (!type %in% allowed) .agri_abort("Requested estimand is not supported by this extended adapter.")
  whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x <= .Machine$integer.max && x == floor(x)
  if (!whole(R) || !whole(workers) || workers > R || !whole(seed)) .agri_abort("R, workers and seed must be positive integers, with workers <= R.")
  plan <- .bootstrap_extended_plan(object, "parametric", NULL)
  reference <- newdata %||% object$data
  if (!is.data.frame(reference) || !nrow(reference) || anyNA(reference)) .agri_abort("Supply a complete nonempty fixed reference data frame.")
  req <- list(type = type)
  if (type == "quantile") req$probs <- probs
  if (type == "cdf") req$threshold <- threshold
  target <- .with_seed(seed, .bootstrap_extended_stat(object, reference, req))
  if (!length(target) || any(!is.finite(target)) || anyDuplicated(names(target))) .agri_abort("Invalid extended bootstrap target.")
  out <- .with_seed(seed, .agri_bootstrap_impl(object, as.integer(R), plan, "parametric", seed,
     "extended", reference, req, target, as.integer(workers)))
  out$estimand_request <- req
  out$category_labels <- if (type == "category") .vgam_category_schema(object)$labels else NULL
  if (e %in% c("gamlss", "gamlss2")) {
    key <- if (type == "parameter") .distribution_schema(object$family) else if (type == "quantile") probs else threshold
    out$estimand_map <- data.frame(estimand = names(target), row = rep(seq_len(nrow(reference)), times = length(key)), estimate = as.numeric(target), stringsAsFactors = FALSE)
    out$estimand_map[[if (type == "parameter") "parameter" else "value"]] <- rep(key, each = nrow(reference))
  } else {
    out$estimand_map <- data.frame(estimand = names(target), row = rep(seq_len(nrow(reference)), length.out = length(target)), estimate = as.numeric(target), stringsAsFactors = FALSE)
    if (type == "category") out$estimand_map$category <- rep(out$category_labels, each = nrow(reference))
  }
  out$prediction_contract <- list(engine = e, family = object$family, type = type,
    target = if (e == "GLMMadaptive") "backend marginal response prediction" else if (type == "parameter") "natural distribution parameter, not necessarily response mean" else "conditional on fixed covariates", row_reference = reference)
  out
}

# Equal-weight response means and differences on a fixed intervention grid.
# No P values are inferred from percentile intervals or uncentered draws.
.bootstrap_scalar_posthoc <- function(object, specs, at = list(), R, level = .95,
                                      method = NULL, control = NULL) {
  d <- object$data
  if (!specs %in% names(d) || !is.factor(d[[specs]]) || any(table(d[[specs]]) == 0L))
    .agri_abort("Extended standardized bootstrap requires an observed factor with no empty levels.")
  f <- if (object$engine == "GLMMadaptive") .split_single_random_formula(object$formula)$fixed else object$formula
  # Reuse the fixed-grid check with a fixed formula copy, not a modified fit.
  o <- object; o$formula <- f
  grid <- .vgam_category_grid(o, specs, at)
  lev <- grid$levels; k <- length(lev); n <- nrow(d)
  nd <- do.call(rbind, grid$grids); rownames(nd) <- NULL
  b <- agri_distribution_bootstrap(object, nd, type = "response", R = R)
  ids <- paste0("mean", seq_len(k))
  W <- matrix(0, k, nrow(nd), dimnames = list(ids, colnames(b$matrix)))
  for (i in seq_len(k)) W[i, (i-1L)*n + seq_len(n)] <- 1/n
  C <- NULL; labels <- NULL
  if (!is.null(method)) {
    if (k < 2L) .agri_abort("At least two levels required for comparisons.")
    if (tolower(method) %in% c("dunnett", "trt.vs.ctrl")) {
      if (is.null(control) || length(control) != 1L || is.na(control)) .agri_abort("Specify one explicit control level.")
      ci <- if (is.numeric(control) && is.finite(control) && control == floor(control) && control >= 1 && control <= k) as.integer(control) else match(as.character(control), lev)
      if (is.na(ci)) .agri_abort("Control level not found.")
      pairs <- cbind(setdiff(seq_len(k), ci), ci)
    } else pairs <- t(utils::combn(k, 2L))
    labels <- paste(lev[pairs[,1L]], "-", lev[pairs[,2L]])
    C <- matrix(0, nrow(pairs), k, dimnames = list(paste0("difference", seq_len(nrow(pairs))), ids))
    C[cbind(seq_len(nrow(C)), pairs[,1L])] <- 1
    C[cbind(seq_len(nrow(C)), pairs[,2L])] <- -1
  }
  z <- agri_bootstrap_intervals(b, means = W, contrasts = C, level = level)
  rows <- if (is.null(C)) seq_len(k) else k + seq_len(nrow(C))
  tab <- z[rows, c("estimate", "SE", "lower.CL", "upper.CL", "status", "reason", "successful", "requested", "success_rate"), drop = FALSE]
  tab <- cbind(data.frame(label = if (is.null(C)) lev else labels, stringsAsFactors = FALSE), tab)
  names(tab)[1L] <- if (is.null(C)) specs else "contrast"
  attr(tab, "interval_adjustment") <- "none (pointwise percentile)"
  attr(tab, "adjustment_applied") <- "not_applied"
  attr(tab, "category_reference") <- "equal weights over fixed original reference rows"
  attr(tab, "level") <- level
  attr(tab, "agri_bootstrap_ledger") <- attr(z, "agri_bootstrap_ledger")
  attr(tab, "adjustment_note") <- "Pointwise percentile intervals only; no tests or adjusted P values. Coverage pending calibration."
  if (!is.null(C)) {
    attr(tab, "contrast_family") <- if (tolower(method) == "pairwise") "pairwise" else "treatment_vs_control"
    if (tolower(method) != "pairwise") attr(tab, "control") <- lev[ci]
  }
  tab
}
