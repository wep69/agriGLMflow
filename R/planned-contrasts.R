#' Planned contrasts with explicit multiplicity control
#'
#' @param object Admissible agri_model.
#' @param specs One treatment factor, as a name or one-sided formula.
#' @param coefficients Named list of zero-sum numeric coefficient vectors.
#'   Named vectors must match all treatment levels. Unnamed vectors follow the
#'   recorded reference-grid order.
#' @param adjust Multiplicity adjustment: holm, bonferroni, BH, BY, sidak or none.
#' @param alpha Significance threshold for adjusted P values (strict inequality).
#' @param scale Display scale. Tests use the original reference-grid scale.
#' @param level Pointwise confidence level, independent of P adjustment.
#' @param equivalence_margin,equivalence_bounds,equivalence_alpha Optional
#'   TOST equivalence bounds on the displayed estimate scale (ratio bounds
#'   for ratio displays) and one-sided alpha; see agri_contrasts.
#' @param ... Reference-grid arguments at, weights, cov.reduce, offset, lmer.df,
#'   pbkrtest.limit or lmerTest.limit.
#' @return An agri_posthoc object with contrast tests, coefficient matrix,
#'   orthogonality diagnostics and audit metadata.
#' @export
agri_planned_contrasts <- function(object, specs, coefficients, adjust = "holm",
                                   alpha = 0.05, scale = c("link", "response"),
                                   level = 1 - alpha, ...,
                                   equivalence_margin = NULL,
                                   equivalence_bounds = NULL,
                                   equivalence_alpha = 0.05) {
  .require_admissible(object, "agri_planned_contrasts")
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  if (!object$engine %in% c("stats", "brglm2", "lme4", "glmmTMB", "betareg"))
    .agri_abort("Planned contrasts are not enabled for this engine or estimand.")
  .require_pkg("emmeans", "planned contrasts")
  scale <- match.arg(scale)
  specs <- .standardized_spec(specs)
  .assert_columns(object$data, specs, "planned contrasts")
  if (!is.factor(object$data[[specs]])) .agri_abort("Planned contrasts require a treatment factor.")
  if (length(object$design$treatment) && !specs %in% object$design$treatment)
    .agri_abort("The factor must be a declared treatment.")
  if (!.planned_probability(alpha) || !.planned_probability(level))
    .agri_abort("Alpha and confidence level must be strictly between zero and one.")
  adjust <- .planned_adjustment(adjust)
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || anyDuplicated(names(dots)) ||
      !all(names(dots) %in% c("at", "weights", "cov.reduce", "offset", "lmer.df", "pbkrtest.limit", "lmerTest.limit"))))
    .agri_abort("Unsupported reference-grid option for planned contrasts.")
  if (any(unique(c(specs, object$design$treatment, object$design$blocking,
                   object$design$experimental_units)) %in% names(dots$at)))
    .agri_abort("Do not restrict treatment or experimental-unit levels using at.")
  args <- c(list(object = object$engine_fit, specs = specs), dots)
  if (object$engine == "glmmTMB") args$component <- "cond"
  em <- do.call(emmeans::emmeans, args)
  if (!inherits(em, "emmGrid")) .agri_abort("A single reference grid is required.")
  grid <- methods::slot(em, "grid")
  misc <- methods::slot(em, "misc")
  if (length(misc$by.vars) || !specs %in% names(grid) || anyDuplicated(grid[[specs]]))
    .agri_abort("This interface requires exactly one ungrouped family of treatment means.")
  lev <- as.character(grid[[specs]])
  if (!setequal(lev, levels(object$data[[specs]]))) .agri_abort("The reference grid omits declared treatment levels.")
  mf <- tryCatch(stats::model.frame(object$engine_fit), error = function(e) NULL)
  if (is.null(mf) || !specs %in% names(mf) || !all(lev %in% as.character(mf[[specs]])))
    .agri_abort("Cannot verify every planned treatment level in the fitted model frame.")
  C <- .planned_coefficients(coefficients, lev)
  ct <- emmeans::contrast(em, method = stats::setNames(lapply(seq_len(nrow(C)), function(i) unname(C[i, ])), rownames(C)), adjust = "none")
  raw <- summary(ct, infer = c(TRUE, TRUE), adjust = "none", type = scale, level = level,
                 null = 0, side = "two-sided", delta = 0, cross.adjust = "none")
  tab <- as.data.frame(raw)
  if (!identical(as.character(tab$contrast), rownames(C)) || !"p.value" %in% names(tab) || !"SE" %in% names(tab))
    .agri_abort("Backend contrast rows do not match the planned family.")
  p <- tab$p.value
  valid <- is.finite(p) & p >= 0 & p <= 1 & is.finite(tab$SE) & tab$SE > 0
  tab$p.value.raw <- ifelse(valid, p, NA_real_)
  tab$p.value <- if (all(valid)) .planned_adjust_p(p, adjust) else rep(NA_real_, length(p))
  tab$p.value.adj <- tab$p.value
  tab$reject <- ifelse(is.na(tab$p.value), NA, tab$p.value < alpha)
  tab$alpha <- alpha
  tab$adjustment <- adjust
  tab$interval_level <- level
  tab$family_size <- nrow(C)
  tab$family_status <- if (all(valid)) "computed" else "blocked_incomplete"
  V <- tryCatch(stats::vcov(ct), error = function(e) NULL)
  ortho <- .planned_orthogonality(C, V)
  note <- c("Confidence intervals are pointwise; adjusted P values need not agree with interval exclusion.",
            "Coefficient orthogonality does not imply independent tests in a general model.",
            "Tests use the backend reference-grid scale; response display may be a ratio, not a difference.",
            if (adjust == "BH") "BH requires suitable dependence assumptions; use BY for arbitrary dependence.",
            if (adjust == "sidak") "Sidak is an independence-based adjustment; control is not guaranteed for arbitrary dependence.",
            if (adjust == "none") "No multiplicity control is claimed.",
            if (!all(valid)) "At least one planned test is unavailable; all adjusted P values and decisions are withheld.",
            if (.check_random_syntax(object$formula)) "Mixed-model contrasts use the original fitted covariance, not integrated population means; few blocks may impair calibration.")
  if (adjust == "sidak") .agri_warn("Sidak requires defensible dependence assumptions; coefficient orthogonality alone is insufficient.")
  attr(raw, "contrast_family") <- "planned"
  out <- list(method = "planned", table = tab, contrasts = ct, scale = scale,
              adjust = adjust, object = object, coefficients = C, orthogonality = ortho,
              adjustment_note = note, family_status = unique(tab$family_status))
  class(out) <- "agri_posthoc"
  out <- .attach_inference(out, "planned_contrasts", specs, scale, adjust, raw, ct,
                           dots = dots, confidence_level = level)
  out$inference$alpha <- alpha
  out$inference$adjustment_reported <- if (all(valid)) adjust else "not_applied_incomplete_family"
  out$inference$family_scope <- "one complete explicitly planned family"
  out$inference$interval_note <- "Pointwise intervals, separate from P adjustment."
  out$inference$coefficient_order <- lev
  out$inference$coefficients <- C
  out$inference$orthogonality <- ortho
  out$inference$family_status <- out$family_status
  out$audit <- .inference_audit(out$inference)
  out$audit <- .audit_add(out$audit, "planned_contrasts/coefficients", .inference_text(C))
  out$audit <- .audit_add(out$audit, "planned_contrasts/orthogonality", .inference_text(ortho$coefficient_orthogonal))
  out$audit <- .audit_add(out$audit, "planned_contrasts/family_status", out$family_status)
  attr(out$table, "agri_inference") <- out$inference
  .finish_contrasts_tost(out, equivalence_margin, equivalence_bounds,
                         equivalence_alpha, adjust)
}

.planned_probability <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0 && x < 1
}

.planned_adjustment <- function(adjust) {
  if (!is.character(adjust) || length(adjust) != 1L || is.na(adjust)) .agri_abort("Specify one adjustment.")
  key <- tolower(adjust)
  if (key == "fdr") key <- "bh"
  if (!key %in% c("holm", "bonferroni", "bh", "by", "sidak", "none"))
    .agri_abort("Planned contrasts require Holm, Bonferroni, BH, BY, Sidak or none; Tukey and Dunnett are not generic planned-contrast adjustments.")
  if (key %in% c("bh", "by")) toupper(key) else key
}

.planned_adjust_p <- function(p, adjust) {
  if (adjust == "sidak") return(pmin(1, -expm1(length(p) * log1p(-p))))
  stats::p.adjust(p, method = adjust)
}

.planned_coefficients <- function(coefficients, lev) {
  nm <- names(coefficients)
  if (!is.list(coefficients) || !length(coefficients) || is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm))
    .agri_abort("Supply a nonempty named list of contrast vectors with unique names.")
  C <- t(vapply(coefficients, function(v) {
    if (!is.numeric(v) || length(v) != length(lev) || any(!is.finite(v)) || !any(v != 0))
      .agri_abort("Each contrast requires one finite coefficient per level and must be nonzero.")
    if (!is.null(names(v))) {
      if (anyNA(names(v)) || anyDuplicated(names(v)) || !setequal(names(v), lev))
        .agri_abort("Named coefficients must match all reference-grid levels exactly.")
      v <- v[lev]
    }
    if (abs(sum(v / max(abs(v)))) > 1e-10 * sum(abs(v / max(abs(v)))))
      .agri_abort("Planned contrast coefficients must sum to zero.")
    unname(v)
  }, numeric(length(lev))))
  dimnames(C) <- list(nm, lev)
  C
}

.planned_orthogonality <- function(C, V = NULL, tolerance = 1e-8) {
  S <- C / apply(abs(C), 1L, max)
  U <- S / sqrt(rowSums(S^2))
  G <- tcrossprod(U)
  R <- if (is.matrix(V) && identical(dim(V), c(nrow(C), nrow(C))) && all(is.finite(V)) && all(diag(V) > 0)) stats::cov2cor(V) else NULL
  list(coefficient_cosines = G, coefficient_orthogonal = all(abs(G[upper.tri(G)]) <= tolerance),
       contrast_rank = qr(t(U), tol = tolerance)$rank,
       estimate_correlation = R,
       covariance_uncorrelated = if (is.null(R)) NA else all(abs(R[upper.tri(R)]) <= tolerance),
       tolerance = tolerance)
}
