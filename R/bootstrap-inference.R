# Parametric resampling of the original inference procedure. No new tests
# are constructed from uncentered bootstrap draws.
.bootstrap_inference_stat <- function(object, request) {
  if (request$operation == "cld") {
    tab <- do.call(agri_factorial_cld, c(list(object = object), request$args))
    fam <- attr(tab, "agri_cld_families")
    p <- attr(tab, "agri_cld_pair_ledger")
    if (!nrow(p) || any(fam$status != "computed") || any(p$pair_status != "computed") ||
        any(!is.finite(p$p.value) | p$p.value < 0 | p$p.value > 1))
      .agri_abort("Complete factorial comparison families required in each stability replicate.")
    # Retain structured keys, including conditioning factors, instead of
    # comparing literal letters or parsing contrast labels.
    key <- cbind(p[c("family_id", "focal", "level_1", "level_2")],
      fam[match(p$family_id, fam$family_id), request$args$factors, drop = FALSE])
    rownames(key) <- NULL
    mem <- attr(tab, "agri_cld_membership")
    shared <- vapply(seq_len(nrow(p)), function(i) {
      L <- mem[[as.character(p$family_id[i])]]$matrix
      if (is.null(L) || !all(c(p$level_1[i], p$level_2[i]) %in% rownames(L)))
        .agri_abort("Missing compact-letter membership.")
      any(L[p$level_1[i], ] & L[p$level_2[i], ])
    }, logical(1))
    if (!identical(shared, p$p.value >= request$args$alpha))
      .agri_abort("Pair decisions disagree with compact-letter membership.")
    value <- stats::setNames(as.numeric(!shared), paste0("pair_", seq_len(nrow(p))))
    return(list(value = value, key = key, table = tab))
  }
  fun <- if (request$operation == "means") agri_means else agri_contrasts
  ans <- do.call(fun, c(list(object = object, bootstrap = 0L, adjust = "none"), request$args))
  tab <- ans$table
  keycol <- if (request$operation == "means") request$args$specs else "contrast"
  candidates <- intersect(c("emmean", "response", "rate", "prob", "estimate", "ratio", "odds.ratio"), names(tab))
  if (length(candidates) != 1L || !keycol %in% names(tab) || !nrow(tab) ||
      anyNA(tab[[keycol]]) || anyDuplicated(as.character(tab[[keycol]])) ||
      any(!is.finite(tab[[candidates]])))
    .agri_abort("Cannot identify a complete scalar emmeans target uniquely.")
  key <- data.frame(label = as.character(tab[[keycol]]), estimate_column = candidates, stringsAsFactors = FALSE)
  value <- stats::setNames(as.numeric(tab[[candidates]]), paste0("target_", seq_len(nrow(tab))))
  list(value = value, key = key, table = tab)
}

.bootstrap_inference_run <- function(object, request, R, seed, workers) {
  whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x <= .Machine$integer.max && x == floor(x)
  if (!whole(R) || !whole(workers) || workers > R) .agri_abort("R and workers must be positive integers, with workers <= R.")
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || abs(seed) > .Machine$integer.max || seed != floor(seed)))
    .agri_abort("seed must be an integer or NULL.")
  .require_admissible(object, "parametric inference bootstrap")
  plan <- .bootstrap_plan(object, "parametric")
  original <- .bootstrap_inference_stat(object, request)
  request$key <- original$key
  b <- .with_seed(seed, .agri_bootstrap_impl(object, as.integer(R), plan, "parametric", seed,
    "inference", object$data, request, original$value, as.integer(workers)))
  b$estimand_map <- cbind(data.frame(estimand = names(original$value)), original$key)
  b$estimand_request <- request
  b$original_table <- original$table
  b
}

.bootstrap_emmeans_posthoc <- function(object, operation, specs, scale, R, at = list(),
                                       level = .95, method = "pairwise", control = NULL, seed = 123L, workers = 1L) {
  if (inherits(specs, "formula")) {
    if (length(specs) != 2L || !is.symbol(specs[[2L]])) .agri_abort("Specify a single treatment factor, not grouped or multivariate specs.")
    specs <- as.character(specs[[2L]])
  }
  if (!is.character(specs) || length(specs) != 1L || is.na(specs))
    .agri_abort("Specify a single treatment factor, not grouped or multivariate specs.")
  if (is.null(specs) || length(specs) != 1L || !specs %in% object$design$treatment ||
      !is.factor(object$data[[specs]]) || any(table(object$data[[specs]]) == 0L))
    .agri_abort("Parametric emmeans bootstrap requires one declared, fully observed treatment factor.")
  if (!is.list(at) || (length(at) && (is.null(names(at)) || anyDuplicated(names(at)) || any(!nzchar(names(at))) || any(lengths(at) != 1L))) || any(names(at) %in% c(object$design$treatment, object$design$blocking, object$design$experimental_units)))
    .agri_abort("Do not restrict treatment or experimental strata with at in this bootstrap.")
  if (specs %in% c("estimate_column", "estimate", "SE", "lower.CL", "upper.CL", "status", "reason", "successful", "requested", "success_rate"))
    .agri_abort("Treatment name collides with bootstrap output columns.")
  args <- list(specs = specs, scale = scale)
  if (operation == "means") {
    args$at <- at; args$level <- level
  } else {
    if (!is.character(method) || length(method) != 1L || is.na(method) || !tolower(method) %in% c("pairwise", "dunnett", "trt.vs.ctrl"))
      .agri_abort("Parametric emmeans bootstrap supports pairwise or explicit treatment-versus-control contrasts.")
    if (tolower(method) != "pairwise" && is.null(control)) .agri_abort("Specify the control explicitly.")
    if (tolower(method) == "pairwise" && !is.null(control)) .agri_abort("Control is only applicable to treatment-versus-control contrasts.")
    args$method <- method; args$control <- control
  }
  b <- .bootstrap_inference_run(object, list(operation = operation, args = args), R, seed, workers)
  ci <- agri_bootstrap_intervals(b, level = level)
  tab <- cbind(b$estimand_map[c("label", "estimate_column")], ci[, c("estimate", "SE", "lower.CL", "upper.CL", "status", "reason", "successful", "requested", "success_rate")])
  names(tab)[1L] <- if (operation == "means") specs else "contrast"
  attr(tab, "adjustment_applied") <- "not_applied"
  attr(tab, "interval_adjustment") <- "none (pointwise percentile)"
  attr(tab, "agri_bootstrap_ledger") <- attr(ci, "agri_bootstrap_ledger")
  attr(tab, "level") <- level
  attr(tab, "adjustment_note") <- "Parametric refits of the same emmeans procedure and fixed design; no bootstrap P values. See estimate_column for the backend scale."
  out <- structure(list(method = "parametric emmeans percentile", table = tab, scale = scale, adjust = "not_applied", object = object, bootstrap = b), class = "agri_posthoc")
  out <- .attach_inference(out, operation, specs, scale, "none", bootstrap = R, at = at, confidence_level = level)
  out$inference$adjustment_reported <- "not_applied"
  out$inference$backend_annotations <- c(out$inference$backend_annotations, paste("Parametric bootstrap seed:", .inference_text(seed)), paste("Workers:", workers))
  out$inference$display_scale <- unique(tab$estimate_column)
  out$inference$interval_note <- attr(tab, "adjustment_note")
  out$audit <- .inference_audit(out$inference)
  attr(out$table, "agri_inference") <- out$inference
  out
}

#' Descriptive parametric stability of factorial compact-letter decisions
#' @param object Fitted agri_model supported by the parametric bootstrap.
#' @param factors Ordered treatment factors, one to three.
#' @param focal Factors to compare, by default all specified factors.
#' @param adjust Pairwise multiplicity adjustment.
#' @param scope Family-wise or global scope as in agri_factorial_cld.
#' @param alpha Pairwise decision threshold.
#' @param R Number of parametric replicates.
#' @param seed Integer seed or NULL.
#' @param workers Number of PSOCK workers.
#' @param language Interpretation language.
#' @return An agri_cld_stability object with original letters, pair stability,
#'   Monte Carlo standard errors, failure bounds and replicate ledger.
#' @details The fitted model is the simulation generator, not the global null.
#'   Frequencies are descriptive, not P values, power or equivalence tests.
#'   The original letter display is not modified.
#' @export
agri_bootstrap_cld <- function(object, factors, focal = factors, adjust = "tukey",
                               scope = c("family", "global"), alpha = .05,
                               R = 1000L, seed = 123L, workers = 1L,
                               language = c("en", "pt")) {
  scope <- match.arg(scope); language <- match.arg(language)
  if (any(factors %in% c("estimand", "original_reject", "rejection_frequency", "shared_frequency", "mcse", "rejection_min", "rejection_max", "successful", "requested", "success_rate")))
    .agri_abort("Treatment factor collides with stability output columns.")
  request <- list(operation = "cld", args = list(factors = factors, focal = focal, adjust = adjust,
    scope = scope, alpha = alpha, scale = "response", language = language))
  b <- .bootstrap_inference_run(object, request, R, seed, workers)
  n <- b$successful
  r <- colSums(b$matrix)
  p <- if (n > 0L) r/n else rep(NA_real_, length(r))
  display <- b$success_rate >= .95
  tab <- cbind(b$estimand_map, data.frame(original_reject = as.logical(b$target),
    rejection_frequency = if (display) p else NA_real_, shared_frequency = if (display) 1-p else NA_real_,
    mcse = if (display) sqrt(p*(1-p)/n) else NA_real_,
    rejection_min = r/b$R, rejection_max = (r+b$failed)/b$R,
    successful = n, requested = b$R, success_rate = b$success_rate,
    status = if (!display) "blocked_failures" else if (b$R < 1000L) "preliminary" else "descriptive_pending_calibration"))
  matrices <- lapply(split(seq_len(nrow(tab)), tab$family_id), function(idx) {
    lev <- unique(c(tab$level_1[idx], tab$level_2[idx]))
    S <- matrix(NA_real_, length(lev), length(lev), dimnames = list(lev, lev))
    if (display) diag(S) <- 1
    for (i in idx) S[tab$level_1[i], tab$level_2[i]] <- S[tab$level_2[i], tab$level_1[i]] <- tab$shared_frequency[i]
    S
  })
  meta <- list(method = "parametric fitted-model decision stability", alpha = alpha, adjustment_reported = adjust,
    family_scope = scope, engine = object$engine, family = object$family, seed = seed,
    note = if (language == "pt") "Frequencias descritivas de rejeicao e compartilhamento de letras, nao valores de P. Limites min/max incluem falhas, nao sao IC." else
      "Descriptive rejection and shared-letter frequencies, not P values. Min/max account for failures, not confidence intervals.")
  attr(tab, "agri_inference") <- meta
  structure(list(table = tab, shared_matrices = matrices, original = b$original_table, ledger = b$ledger, bootstrap = b, inference = meta, audit = .inference_audit(meta)), class = "agri_cld_stability")
}
