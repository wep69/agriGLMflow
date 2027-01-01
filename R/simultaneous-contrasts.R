#' Explicit simultaneous contrast families
#'
#' @param object Admissible agri_model with a scalar reference grid.
#' @param focal Treatment factor to compare.
#' @param by Zero to two additional treatment factors defining simple effects.
#' @param method Pairwise, Dunnett or planned contrasts.
#' @param coefficients Named list of zero-sum vectors for planned contrasts.
#' @param control Explicit control level name for Dunnett contrasts.
#' @param adjust P adjustment. Defaults to Tukey (Holm for global scope), mvt or Holm, respectively.
#' @param scope Within-family or global adjustment across the specified strata.
#' @param alpha Rejection threshold for adjusted P values (strict inequality).
#' @param level Confidence level.
#' @param intervals Auto, pointwise, Bonferroni or mvt intervals.
#' @param scale Display scale; tests remain on the original grid scale.
#' @param seed Private seed for multivariate integration.
#' @param ... Reference-grid options at, weights, cov.reduce, offset, lmer.df,
#'   pbkrtest.limit and lmerTest.limit.
#' @return An agri_posthoc object with tests, intervals and family audit.
#' @export
agri_simultaneous_contrasts <- function(object, focal, by = NULL,
    method = c("pairwise", "dunnett", "planned"), coefficients = NULL,
    control = NULL, adjust = NULL, scope = c("family", "global"),
    alpha = 0.05, level = 1 - alpha,
    intervals = c("auto", "pointwise", "bonferroni", "mvt"),
    scale = c("response", "link"), seed = 123L, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  .require_admissible(object, "agri_simultaneous_contrasts")
  if (!object$engine %in% c("stats", "brglm2", "lme4", "glmmTMB", "betareg"))
    .agri_abort("Simultaneous contrasts require a supported scalar engine.")
  .require_pkg("emmeans", "simultaneous contrasts")
  focal <- .standardized_spec(focal)
  method <- match.arg(method); scope <- match.arg(scope)
  intervals <- match.arg(intervals); scale <- match.arg(scale)
  factors <- c(focal, by)
  if ((!is.null(by) && !is.character(by)) || length(factors) > 3L ||
      anyNA(factors) || any(!nzchar(factors)) || anyDuplicated(factors))
    .agri_abort("Specify one focal and at most two distinct by factors.")
  if (any(factors %in% c("contrast", "estimate", "ratio", "odds.ratio", "SE", "df", "p.value", "p.value.raw", "p.value.adj", "reject", "family_size", "family_status", "alpha", "adjustment", "interval_adjustment", "interval_level", "interval_status", "lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL", "null", "t.ratio", "z.ratio")))
    .agri_abort("Treatment names collide with contrast metadata.")
  if (!.planned_probability(alpha) || !.planned_probability(level))
    .agri_abort("Alpha and confidence level must be strictly between zero and one.")
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed))
    .agri_abort("Use a nonnegative integer seed.")
  if (is.null(adjust)) adjust <- switch(method, pairwise = if (scope == "global") "holm" else "tukey", dunnett = "mvt", planned = "holm")
  if (!is.character(adjust) || length(adjust) != 1L || is.na(adjust)) .agri_abort("Specify one adjustment.")
  adjust <- tolower(adjust)
  if (adjust == "dunnett") adjust <- "dunnettx"
  if (!adjust %in% c("tukey", "dunnettx", "mvt")) adjust <- .planned_adjustment(adjust)
  if (adjust == "tukey" && (method != "pairwise" || (scope == "global" && length(by))))
    .agri_abort("Tukey requires a single complete pairwise family per adjustment.")
  if (adjust == "dunnettx" && (method != "dunnett" || (scope == "global" && length(by))))
    .agri_abort("Dunnett approximation requires a single control-comparison family per adjustment.")
  if (method != "planned" && !is.null(coefficients)) .agri_abort("Coefficients require method = 'planned'.")
  if (method != "dunnett" && !is.null(control)) .agri_abort("Control requires method = 'dunnett'.")
  .assert_columns(object$data, factors, "simultaneous contrasts")
  if (any(!vapply(object$data[factors], is.factor, logical(1)))) .agri_abort("Treatment factors must be categorical factors.")
  declared <- object$design$treatment
  if (length(declared) && !all(factors %in% declared)) .agri_abort("Use declared treatment factors.")
  if (!all(factors %in% all.vars(object$formula[[3L]]))) .agri_abort("Requested factors must occur in the fitted predictor.")
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || anyDuplicated(names(dots)) ||
      !all(names(dots) %in% c("at", "weights", "cov.reduce", "offset", "lmer.df", "pbkrtest.limit", "lmerTest.limit"))))
    .agri_abort("Unsupported reference-grid option for simultaneous contrasts.")
  if (any(unique(c(factors, declared, object$design$blocking, object$design$experimental_units)) %in% names(dots$at)))
    .agri_abort("Do not restrict declared treatment or experimental-unit levels using at.")
  if (is.null(dots$weights)) dots$weights <- "equal"
  args <- c(list(object = object$engine_fit, specs = focal, by = by), dots)
  if (object$engine == "glmmTMB") args$component <- "cond"
  em <- do.call(emmeans::emmeans, args)
  if (!inherits(em, "emmGrid")) .agri_abort("A single scalar reference grid is required.")
  grid <- methods::slot(em, "grid")
  lev <- levels(object$data[[focal]])
  if (length(lev) < 2L || !all(factors %in% names(grid)) || anyDuplicated(grid[factors]) ||
      nrow(grid) != prod(vapply(object$data[factors], nlevels, integer(1))) ||
      !all(vapply(factors, function(f) setequal(as.character(grid[[f]]), levels(object$data[[f]])), logical(1))))
    .agri_abort("The reference grid must retain every declared cell.")
  gr <- .simultaneous_groups(grid, by)
  # Confirm identical coefficient order in all strata before generating contrasts.
  order_lev <- as.character(grid[[focal]][gr[[1L]]])
  if (!all(vapply(gr, function(i) identical(as.character(grid[[focal]][i]), order_lev), logical(1))))
    .agri_abort("Reference-grid treatment order differs between strata.")
  mf <- tryCatch(stats::model.frame(object$engine_fit), error = function(e) NULL)
  if (is.null(mf) || !all(factors %in% names(mf))) .agri_abort("Cannot verify the fitted experimental cells.")
  hierarchy <- .cld_design_frame(object, mf, factors)
  w <- stats::model.weights(mf)
  if (!is.null(w)) mf <- mf[is.finite(w) & w > 0, , drop = FALSE]
  cell_rows <- lapply(seq_len(nrow(grid)), function(i) {
    same <- rep(TRUE, nrow(mf))
    for (f in factors) same <- same & as.character(mf[[f]]) == as.character(grid[[f]][i])
    which(same %in% TRUE)
  })
  replication <- .cld_replication(mf, cell_rows, hierarchy)
  if (length(replication) && any(unlist(replication, use.names = FALSE) < 5L))
    .agri_warn("Some cells have fewer than five recorded blocks or plot identifiers; asymptotic inference may be unreliable.")
  if (any(lengths(cell_rows) == 0L)) .agri_abort("At least one planned cell is empty; no adjusted inference is released.")
  C <- NULL
  if (method == "planned") {
    C <- .planned_coefficients(coefficients, order_lev)
    ct <- emmeans::contrast(em, method = stats::setNames(lapply(seq_len(nrow(C)), function(i) unname(C[i, ])), rownames(C)), adjust = "none")
    n_expected <- nrow(C)
  } else if (method == "dunnett") {
    if (!is.character(control) || length(control) != 1L || is.na(control) || !control %in% order_lev)
      .agri_abort("Specify an explicit control level name in the reference grid.")
    ct <- emmeans::contrast(em, method = "trt.vs.ctrl", ref = match(control, order_lev), adjust = "none")
    n_expected <- length(order_lev) - 1L
  } else {
    ct <- emmeans::contrast(em, method = "pairwise", adjust = "none")
    n_expected <- choose(length(order_lev), 2)
  }
  by_test <- if (scope == "global") NULL else by
  # Explicit test settings prevent session defaults changing the hypotheses.
  summarise <- function(adj, infer) .with_seed(seed, summary(ct, by = by_test,
    type = scale, infer = infer, adjust = adj, level = level, null = 0,
    side = "two-sided", delta = 0, cross.adjust = "none"))
  raw <- summarise("none", c(TRUE, TRUE))
  tab <- as.data.frame(raw)
  keys <- c("contrast", by)
  ct_grid <- methods::slot(ct, "grid")
  # summary(by = ...) drops the by columns from the returned data frame, and
  # response-scale ratio display relabels contrasts ("A / B" for the recorded
  # "A - B"). Verify the row sequence against the contrast grid, restore the
  # by columns positionally from that grid, and keep the grid contrast label
  # as the canonical recorded identity on either display scale.
  if (!all(c("contrast", "p.value", "SE") %in% names(tab)) ||
      nrow(tab) != length(gr) * n_expected || nrow(ct_grid) != nrow(tab) ||
      !all(keys %in% names(ct_grid)) ||
      !identical(sub(" / ", " - ", as.character(tab$contrast), fixed = TRUE),
                 as.character(ct_grid$contrast)) ||
      (any(by %in% names(tab)) && !all(by %in% names(tab))) ||
      (all(by %in% names(tab)) &&
        !all(vapply(by, function(k) identical(as.character(ct_grid[[k]]), as.character(tab[[k]])), logical(1)))))
    .agri_abort("Backend contrast rows do not match the complete planned families.")
  tab$contrast <- as.character(ct_grid$contrast)
  if (length(by) && !all(by %in% names(tab))) {
    tab <- cbind(tab["contrast"], ct_grid[by], tab[setdiff(names(tab), "contrast")])
    rownames(tab) <- NULL
  }
  if (anyDuplicated(tab[keys]) ||
      !all(lengths(.simultaneous_groups(tab, by)) == n_expected))
    .agri_abort("Backend contrast rows do not match the complete planned families.")
  if (method == "planned" && !all(vapply(.simultaneous_groups(tab, by), function(i)
    identical(as.character(tab$contrast[i]), rownames(C)), logical(1))))
    .agri_abort("Backend contrast order differs from the planned coefficients.")
  groups <- .simultaneous_groups(tab, by_test)
  valid <- is.finite(tab$p.value) & tab$p.value >= 0 & tab$p.value <= 1 & is.finite(tab$SE) & tab$SE > 0
  tab$p.value.raw <- ifelse(valid, tab$p.value, NA_real_)
  if (all(valid) && (adjust == "mvt" || intervals == "mvt")) {
    if (!"df" %in% names(tab) || anyNA(tab$df) || any(tab$df <= 0))
      .agri_abort("Multivariate inference requires identifiable positive degrees of freedom.")
    if (any(vapply(groups, function(i) length(unique(tab$df[i])) > 1L, logical(1))))
      .agri_abort("Multivariate inference with heterogeneous degrees of freedom is not enabled; use Bonferroni or Holm.")
  }
  ci_adj <- if (intervals == "auto") {
    if (adjust %in% c("tukey", "dunnettx", "mvt", "bonferroni", "sidak")) adjust else "none"
  } else if (intervals == "pointwise") "none" else intervals
  native <- adjust %in% c("tukey", "dunnettx", "mvt")
  tab$p.value <- NA_real_
  ci_cols <- intersect(c("lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL"), names(tab))
  if (length(ci_cols) != 2L) .agri_abort("Cannot identify the backend confidence interval columns.")
  if (all(valid)) {
    if (native) {
      adj <- summarise(adjust, c(FALSE, TRUE))
      .simultaneous_check_summary(adj, tab, keys, adjust, groups)
      tab$p.value <- as.data.frame(adj)$p.value
    } else for (i in groups) tab$p.value[i] <- .planned_adjust_p(tab$p.value.raw[i], adjust)
    if (ci_adj != "none") {
      ci <- summarise(ci_adj, c(TRUE, FALSE))
      .simultaneous_check_summary(ci, tab, keys, ci_adj, groups)
      if (!all(ci_cols %in% names(ci))) .agri_abort("Confidence interval scale changed unexpectedly.")
      tab[ci_cols] <- as.data.frame(ci)[ci_cols]
    }
    if (any(!is.finite(tab$p.value) | tab$p.value < 0 | tab$p.value > 1)) .agri_abort("Invalid adjusted probabilities returned by backend.")
  } else tab[ci_cols] <- NA_real_
  tab$p.value.adj <- tab$p.value
  tab$reject <- ifelse(is.na(tab$p.value), NA, tab$p.value < alpha)
  tab$alpha <- alpha; tab$adjustment <- adjust; tab$interval_adjustment <- ci_adj
  tab$interval_level <- level
  tab$family_size <- 0L
  for (i in groups) tab$family_size[i] <- length(i)
  tab$family_status <- if (all(valid)) "computed" else "blocked_incomplete"
  tab$interval_status <- ifelse(is.finite(tab[[ci_cols[1L]]]) & is.finite(tab[[ci_cols[2L]]]), "computed", "unavailable")
  note <- c("Tests remain on the reference-grid scale; response display may be a ratio.",
    "Mixed reference-grid contrasts are not certified as population-integrated.",
    if (ci_adj == "none") "Pointwise intervals do not imply simultaneous coverage.",
    if (ci_adj != adjust) "Interval adjustment and test adjustment differ; decisions need not match interval exclusion.",
    if (adjust == "dunnettx" || ci_adj == "dunnettx") "Dunnett-type approximation, not an exact Dunnett test.",
    if (adjust == "mvt" || ci_adj == "mvt") "Multivariate t or normal integration is numerical and relies on fitted covariance and degrees of freedom.",
    if (adjust == "BH") "BH needs suitable dependence; BY permits arbitrary dependence given valid marginal tests.",
    if (adjust == "sidak") "Sidak requires appropriate dependence assumptions.",
    if (!all(valid)) "Incomplete family: adjusted tests and intervals withheld for the entire request.")
  if (adjust == "sidak") .agri_warn("Sidak requires defensible dependence assumptions.")
  out <- list(method = method, object = object, table = tab, contrasts = ct,
    coefficients = C, control = control, scale = scale, adjust = adjust, adjustment_note = note,
    family_status = unique(tab$family_status))
  class(out) <- "agri_posthoc"
  out <- .attach_inference(out, "simultaneous_contrasts", focal, scale, adjust, raw, ct,
    dots = dots, by = by, confidence_level = level)
  out$inference$alpha <- alpha
  out$inference$family_scope <- scope
  out$inference$family_by <- by_test
  out$inference$family_sizes <- data.frame(Freq = lengths(groups))
  out$inference$coefficients <- C
  out$inference$hierarchy <- hierarchy
  out$inference$replication <- replication
  out$inference$planned_by <- by
  out$inference$adjustment_reported <- if (all(valid)) adjust else "not_applied_incomplete_family"
  out$inference$interval_adjustment <- ci_adj
  out$inference$interval_note <- paste(note, collapse = " ")
  out$inference$coefficient_order <- order_lev
  out$inference$seed <- seed
  out$audit <- .inference_audit(out$inference)
  for (nm in c("interval_adjustment", "interval_note", "coefficient_order", "seed", "coefficients", "hierarchy", "replication", "planned_by"))
    out$audit <- .audit_add(out$audit, paste0("simultaneous_contrasts/", nm), .inference_text(out$inference[[nm]]))
  out$audit <- .audit_add(out$audit, "simultaneous_contrasts/family_status", out$family_status)
  attr(out$table, "agri_inference") <- out$inference
  out
}

.simultaneous_groups <- function(tab, by) {
  if (!length(by)) return(list(seq_len(nrow(tab))))
  split(seq_len(nrow(tab)), interaction(lapply(tab[by], function(z) as.integer(as.factor(z))), drop = TRUE, lex.order = TRUE))
}

.simultaneous_check_summary <- function(raw, tab, keys, adjust, groups) {
  x <- as.data.frame(raw)
  present <- intersect(keys, names(x))
  if (!"contrast" %in% present || nrow(x) != nrow(tab) ||
      !identical(sub(" / ", " - ", as.character(x$contrast), fixed = TRUE),
                 as.character(tab$contrast)) ||
      !all(vapply(setdiff(present, "contrast"), function(k)
        identical(as.character(x[[k]]), as.character(tab[[k]])), logical(1))))
    .agri_abort("Backend changed the planned contrast row order.")
  actual <- attr(raw, "adjust")
  if (length(actual) != 1L || is.na(actual) ||
      !(tolower(actual) == tolower(adjust) || (all(lengths(groups) == 1L) && tolower(actual) == "none")))
    .agri_abort("Backend did not confirm the requested multiplicity adjustment.")
  invisible(TRUE)
}
