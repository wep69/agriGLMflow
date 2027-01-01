# Common Anodev contract. Unsupported hypotheses must never receive a P value.
.anodev_row <- function(term, component = "conditional", scope = "fixed",
                        status = "not_implemented", reason = "", method = NA_character_,
                        df = NA_real_, deviance = NA_real_, statistic = NA_real_,
                        df_den = NA_real_, p = NA_real_, percent = NA_real_,
                        reduced = NA_character_, full = NA_character_) {
  data.frame(source = term, scope = scope, component = component, df = df,
    deviance = deviance, mean_deviance = if (is.finite(df) && df > 0) deviance / df else NA_real_,
    statistic = statistic, df_den = df_den, p.value = p, percent_deviance = percent,
    test = method, status = status, reason = reason, reduced = reduced, full = full,
    stringsAsFactors = FALSE)
}

# Final table safety contract. Preserve diagnostic statistics for failed tests,
# but never publish an inferential P value when the row is not computed.
.anodev_validate_rows <- function(tab, type, engine) {
  allowed <- c("computed", "retained", "descriptive", "blocked", "failed", "not_implemented")
  if (anyNA(tab$status) || any(!tab$status %in% allowed))
    .agri_abort("Invalid Anodev row status.")
  for (i in which(tab$status == "computed")) {
    valid <- is.finite(tab$df[i]) && tab$df[i] > 0 &&
      is.finite(tab$statistic[i]) && tab$statistic[i] >= 0 &&
      is.finite(tab$p.value[i]) && tab$p.value[i] >= 0 && tab$p.value[i] <= 1 &&
      !is.na(tab$test[i]) && tab$test[i] %in% c("LR", "F", "Wald", "parametric_null_bootstrap", "chi_square_mixture_0_1")
    if (valid && tab$test[i] == "F") valid <- is.finite(tab$df_den[i]) && tab$df_den[i] > 0
    if (valid && tab$test[i] %in% c("LR", "F")) valid <- is.finite(tab$deviance[i]) && tab$deviance[i] >= 0
    if (!valid) {
      tab$status[i] <- "failed"
      tab$reason[i] <- paste(c(tab$reason[i], "Invalid inferential row; P suppressed."), collapse = " ")
    }
  }
  tab$p.value[tab$status != "computed"] <- NA_real_
  # Percentages are defined only for the GLM sequential treatment partition.
  keep <- type == "I" & engine == "stats" & tab$status == "computed" &
    tab$scope == "fixed" & tab$test %in% c("LR", "F") &
    is.finite(tab$percent_deviance) & tab$percent_deviance >= 0 & tab$percent_deviance <= 100 + 1e-7
  tab$percent_deviance[!keep] <- NA_real_
  # The mean of a likelihood-ratio statistic per df is not a residual mean square.
  if (engine != "stats") tab$mean_deviance[] <- NA_real_
  tab
}

.anodev_notes <- function(type, method, language, engine = "stats") {
  pt <- identical(language, "pt")
  hypothesis <- if (pt) switch(type,
    I = "Tipo I: efeitos sequenciais na ordem dos termos, mantendo os blocos fixos como base.",
    II = "Tipo II: cada termo \u00e9 avaliado ap\u00f3s os demais, exceto intera\u00e7\u00f5es de ordem superior que o cont\u00eam.",
    III = "Tipo III: cada termo \u00e9 avaliado na presen\u00e7a dos demais, sob a codifica\u00e7\u00e3o declarada.") else switch(type,
    I = "Type I: sequential effects in term order, retaining fixed blocks as the baseline.",
    II = "Type II: each term follows all others except its higher-order relatives.",
    III = "Type III: each term is tested in the presence of all others under the declared coding.")
  test_note <- if (pt) switch(method,
    LR = if (engine == "stats") "LR: redu\u00e7\u00e3o da deviance com dispers\u00e3o unit\u00e1ria; refer\u00eancia qui-quadrado assint\u00f3tica." else "LR: duas vezes a diferen\u00e7a de log-verossimilhan\u00e7as aninhadas; refer\u00eancia qui-quadrado assint\u00f3tica.",
    F = "F: redu\u00e7\u00e3o da deviance por grau de liberdade dividida pela dispers\u00e3o estimada no modelo completo. Exato no modelo linear gaussiano usual; aproximado para outras fam\u00edlias.",
    Wald = "Wald: restri\u00e7\u00f5es conjuntas de coeficientes na escala da liga\u00e7\u00e3o, com sua covari\u00e2ncia; n\u00e3o \u00e9 redu\u00e7\u00e3o da deviance.",
    none = "Nenhum teste foi calculado neste adaptador.") else switch(method,
    LR = if (engine == "stats") "LR: deviance reduction with unit dispersion; asymptotic chi-square reference." else "LR: twice the difference of nested log likelihoods; asymptotic chi-square reference.",
    F = "F: deviance reduction per degree of freedom divided by full-model estimated dispersion. Exact for the usual Gaussian linear model; approximate for other families.",
    Wald = "Wald: joint link-scale coefficient restrictions with their covariance; not a deviance reduction.",
    none = "No test was computed in this adapter.")
  percent_note <- if (type == "I" && engine == "stats" && method %in% c("LR", "F")) {
    if (pt) "Percentuais relativos \u00e0 deviance de base com blocos fixos; n\u00e3o s\u00e3o R\u00b2 nem fra\u00e7\u00f5es de vari\u00e2ncia." else "Percentages refer to the fixed-block baseline deviance, not R-squared or variance fractions."
  } else if (pt) "Percentuais de deviance n\u00e3o se aplicam a este teste." else "Deviance percentages do not apply to this test."
  c(hypothesis,
    if (pt) "Em dados desbalanceados, as hip\u00f3teses podem diferir entre tipos; escolha o tipo e a codifica\u00e7\u00e3o antes de observar P." else "In unbalanced data hypotheses may differ by type; choose type and coding before inspecting P values.",
    test_note, percent_note,
    if (pt) "Testes assint\u00f3ticos exigem cautela com poucas unidades independentes. Nenhum P seleciona modelos ou dispara desdobramentos automaticamente." else "Asymptotic tests require caution with few independent units. No P value automatically selects models or triggers simple effects.",
    if (pt) "Blocos e estratos retidos n\u00e3o s\u00e3o hip\u00f3teses testadas. Valores ausentes n\u00e3o significam aus\u00eancia de efeito. Os testes de vari\u00e2ncia na fronteira s\u00e3o separados." else "Retained blocks and strata are not tested hypotheses. Missing values do not imply no effect. Boundary variance tests are separate.")
}

.anodev_finalize <- function(tab, object, type, requested, method, language, dispersion = NA_real_, warnings = character()) {
  tab <- .anodev_validate_rows(tab, type, object$engine)
  attr(tab, "agri_anodev") <- list(type = type, requested_test = requested,
    schema_version = "1.0",
    component = unique(tab$component[tab$scope != "random"]),
    deviance_definition = if (object$engine == "stats") "GLM deviance reduction; residual row is residual deviance" else "twice nested log-likelihood difference for LR only",
    row_status_counts = table(tab$status),
    test = method, engine = object$engine, family = object$family,
    # GAMLSS fits also inherit "glm" but store `family` as a character vector;
    # only a stats GLM carries a family list with a link element.
    link = if (identical(object$engine, "stats") && inherits(object$engine_fit, "glm") &&
               is.list(object$engine_fit$family)) object$engine_fit$family$link else object$link %||% NA_character_,
    dispersion = dispersion, language = language, notes = .anodev_notes(type, method, language, object$engine),
    warnings = warnings, validation = "development; numerical validation pending",
    multiplicity = "unadjusted omnibus hypotheses; no automatic selection")
  audit <- .audit_add(object$audit, "anodev", paste(type, method),
    paste("Explicit hypothesis type;", sum(tab$status == "computed"), "computed rows; no model selection."))
  for (i in seq_len(nrow(tab))) if (tab$status[i] != "computed")
    audit <- .audit_add(audit, "anodev/row", tab$status[i], paste(tab$source[i], tab$reason[i]), status = if (tab$status[i] %in% c("retained", "descriptive")) "info" else "warning")
  for (w in warnings) audit <- .audit_add(audit, "anodev/warning", "recorded", w, status = "warning")
  attr(tab, "audit") <- audit
  tab
}

# An explicit common table for unimplemented engines, with no inferential fallback.
.anodev_unavailable <- function(object, type, test, component, language) {
  term_names <- .fit_probe(attr(stats::terms(object$formula, data = object$data), "term.labels"))
  term_names <- term_names %||% character()
  random <- grepl("|", term_names, fixed = TRUE)
  fixed <- term_names[!random]
  if (!length(fixed)) fixed <- "(fixed component)"
  # Only the main formula is enumerated. Other parameter predictors have
  # distinct formula semantics and must not inherit the main term labels.
  if (!component %in% c("conditional", "mu")) fixed <- paste0("(", component, " component)")
  reason <- if (!.model_admissible(object)) "Numerical admissibility screen did not pass." else
    "No verified hypothesis adapter for this engine/component in the current explicit adapter."
  tab <- .anodev_row(fixed, component, reason = reason,
    status = if (.model_admissible(object)) "not_implemented" else "blocked")
  rterms <- unique(c(term_names[random], object$design$random_terms %||% character()))
  if (length(rterms)) tab <- rbind(tab, .anodev_row(rterms, "variance", "random",
    status = "blocked", reason = "Random components require a separate eligible boundary test."))
  .anodev_finalize(tab, object, type, test, "none", language)
}

# Plan column-space hypotheses using the original model matrix, never a
# formula re-evaluated on a potentially different set of observations.
.anodev_plan <- function(terms, assignment, blocks, type) {
  labels <- attr(terms, "term.labels")
  incidence <- attr(terms, "factors") > 0
  all_terms <- seq_along(labels)
  mandatory <- which(gsub("`", "", labels, fixed = TRUE) %in% blocks)
  cols <- function(ids) which(assignment %in% c(0L, ids))
  lapply(all_terms, function(i) {
    if (i %in% mandatory) return(list(source = labels[i], baseline = TRUE))
    higher <- which(vapply(all_terms, function(j) i != j &&
      all(!incidence[, i] | incidence[, j]) && sum(incidence[, j]) > sum(incidence[, i]), logical(1)))
    alt <- switch(type, I = union(mandatory, seq_len(i)),
      II = union(mandatory, setdiff(all_terms, higher)), III = all_terms)
    null <- setdiff(alt, i)
    list(source = labels[i], baseline = FALSE, null = cols(null), full = cols(alt),
      target = which(assignment == i), reduced = paste(labels[null], collapse = " + "),
      alternative = paste(labels[alt], collapse = " + "))
  })
}

.anodev_glm <- function(object, type, test, component, language) {
  .require_admissible(object, "agri_anova")
  if (component != "conditional") .agri_abort("The stats GLM adapter tests only the conditional predictor.")
  fit <- object$engine_fit
  fam <- stats::family(fit)
  if (!fam$family %in% c("gaussian", "poisson", "binomial", "Gamma", "inverse.gaussian", "quasipoisson", "quasibinomial", "quasi"))
    .agri_abort("This GLM family has no verified explicit Anodev dispersion contract.")
  known <- fam$family %in% c("poisson", "binomial")
  method <- if (test == "auto") if (known) "LR" else "F" else test
  if (method == "LR" && !known) .agri_abort("LR deviance tests require known unit dispersion in this adapter; use F for estimated dispersion, including quasi families.")
  if (method == "F" && known) .agri_abort("F is reserved for estimated dispersion in this adapter; use LR or type-III Wald for Poisson/binomial.")
  if (method == "Wald" && (type != "III" || !known)) .agri_abort("Wald is initially restricted to type III with known dispersion; other Wald hypotheses are not implemented.")
  mf <- fit$model
  if (is.null(mf)) .agri_abort("Anodev requires the retained GLM model frame; refit with model = TRUE.")
  X <- stats::model.matrix(fit)
  tt <- stats::terms(fit)
  assignment <- attr(X, "assign")
  y <- stats::model.response(mf)
  w <- stats::model.weights(mf) %||% rep(1, nrow(X))
  off <- stats::model.offset(mf) %||% rep(0, nrow(X))
  if (nrow(X) != nrow(object$data) || !identical(rownames(mf), rownames(object$data)) ||
      any(!is.finite(X)) || any(!is.finite(w) | w <= 0) || any(!is.finite(off)))
    .agri_abort("Anodev requires complete, identical analysis rows, positive weights and finite offsets. Refit explicitly on the declared analysis data.")
  if (known && any(abs(fit$prior.weights - round(fit$prior.weights)) > 1e-8))
    .agri_abort("Likelihood/Wald inference requires integer trial or frequency weights in this adapter.")
  if (fam$family == "binomial" && (is.null(fit$y) || any(abs(fit$y * fit$prior.weights - round(fit$y * fit$prior.weights)) > 1e-8)))
    .agri_abort("Binomial likelihood inference requires integer successes and trials.")
  if (attr(tt, "intercept") != 1L || is.null(assignment) || fit$rank != ncol(X) || qr(X)$rank != ncol(X))
    .agri_abort("Anodev requires an intercept and a full-rank model matrix; aliased hypotheses are not tested.")
  labels <- attr(tt, "term.labels")
  inc <- attr(tt, "factors")
  # Limit this first adapter to plain variables and ordinary hierarchical
  # interactions. Polynomial/spline or nonhierarchical hypotheses need review.
  if (length(labels)) {
    active <- rownames(inc)[rowSums(inc != 0) > 0]
    if (any(!gsub("`", "", active, fixed = TRUE) %in% names(object$data)))
      .agri_abort("Transformed predictor terms are not implemented for the explicit Anodev adapter.")
    # unname(): which() carries variable names, setdiff() strips them, and
    # identical() would then reject every genuinely hierarchical interaction.
    sets <- lapply(seq_along(labels), function(i) unname(which(inc[, i] != 0)))
    for (s in sets) if (length(s) > 1L) for (v in s)
      if (!any(vapply(sets, function(z) identical(z, setdiff(s, v)), logical(1))))
        .agri_abort("Nonhierarchical interaction models are not implemented for explicit Anodev.")
    if (type == "III" && any(lengths(sets) > 1L)) {
      inter_vars <- unique(unlist(lapply(sets[lengths(sets) > 1L], function(s) rownames(inc)[s])))
      inter_vars <- gsub("`", "", inter_vars, fixed = TRUE)
      if (any(!vapply(object$data[inter_vars], function(z) is.factor(z) || is.character(z), logical(1))))
        .agri_abort("Type III with quantitative interactions requires explicit centering/hypotheses and is not implemented.")
      cc <- attr(X, "contrasts")
      if (!all(inter_vars %in% names(cc)) || !all(vapply(cc[inter_vars], function(z)
        is.character(z) && length(z) == 1L && z %in% c("contr.sum", "contr.helmert", "contr.poly"), logical(1))))
        .agri_abort("Type III interactions require explicit sum-to-zero, Helmert or polynomial factor coding; refit explicitly.")
    }
  }
  dispersion <- if (known) 1 else summary(fit)$dispersion
  if (!is.finite(dispersion) || dispersion <= 0 || fit$df.residual <= 0)
    .agri_abort("Positive dispersion and residual degrees of freedom are required.")
  blocks <- .fixed_block_terms(object$design)
  plan <- .anodev_plan(tt, assignment, blocks, type)
  memo <- new.env(parent = emptyenv())
  refit <- function(cols) {
    key <- paste(cols, collapse = ",")
    if (exists(key, envir = memo, inherits = FALSE)) return(get(key, envir = memo))
    warnings <- character()
    ans <- tryCatch(withCallingHandlers(stats::glm.fit(X[, cols, drop = FALSE], y,
      weights = w, offset = off, family = fam, control = fit$control,
      intercept = TRUE, singular.ok = FALSE), warning = function(e) {
        warnings <<- c(warnings, conditionMessage(e)); invokeRestart("muffleWarning")
      }), error = function(e) list(error = conditionMessage(e)))
    if (length(warnings)) ans$error <- paste(warnings, collapse = "; ")
    if (is.null(ans$error) && (!isTRUE(ans$converged) || isTRUE(ans$boundary) ||
      ans$rank != length(cols) || any(!is.finite(ans$coefficients)) || !is.finite(ans$deviance)))
      ans$error <- "Reduced or alternative GLM failed the numerical screen."
    assign(key, ans, envir = memo)
    ans
  }
  # Verify that the common input really reproduces the original fitted model.
  original <- refit(seq_len(ncol(X)))
  if (!is.null(original$error) || abs(original$deviance - fit$deviance) > 1e-7 * max(1, abs(fit$deviance)) ||
      !isTRUE(all.equal(unname(original$coefficients), unname(stats::coef(fit)), tolerance = 1e-6)))
    .agri_abort("Anodev refit could not reproduce the original GLM with identical data, weights and offset.")
  base <- refit(which(assignment %in% c(0L, which(gsub("`", "", labels, fixed = TRUE) %in% blocks))))
  baseline_dev <- if (is.null(base$error)) base$deviance else NA_real_
  tab <- lapply(plan, function(h) {
    if (h$baseline) return(.anodev_row(h$source, scope = "fixed_block", status = "retained",
      reason = "Declared fixed block retained in every treatment hypothesis."))
    if (method == "Wald") {
      b <- stats::coef(fit)[h$target]; V <- stats::vcov(fit)[h$target, h$target, drop = FALSE]
      stat <- tryCatch(as.numeric(crossprod(b, solve(V, b))), error = function(e) NA_real_)
      if (!is.finite(stat) || stat < 0) return(.anodev_row(h$source, status = "failed", reason = "Wald covariance inversion failed.", method = method))
      df <- length(b)
      return(.anodev_row(h$source, status = "computed", method = method, df = df,
        statistic = stat, p = stats::pchisq(stat, df, lower.tail = FALSE), reduced = h$reduced, full = h$alternative))
    }
    a <- refit(h$null); b <- refit(h$full)
    errors <- c(a$error, b$error)
    if (length(errors)) return(.anodev_row(h$source, status = "failed", reason = paste(errors, collapse = "; "), method = method,
      reduced = h$reduced, full = h$alternative))
    df <- b$rank - a$rank; d <- a$deviance - b$deviance
    if (df <= 0 || d < -1e-8 * max(1, abs(a$deviance)))
      return(.anodev_row(h$source, status = "failed", reason = "Nonpositive rank difference or negative deviance reduction.", method = method))
    d <- max(d, 0)
    stat <- if (method == "F") d / df / dispersion else d
    p <- if (method == "F") stats::pf(stat, df, fit$df.residual, lower.tail = FALSE) else stats::pchisq(stat, df, lower.tail = FALSE)
    percent <- if (type == "I" && is.finite(baseline_dev) && baseline_dev > 0) 100 * d / baseline_dev else NA_real_
    .anodev_row(h$source, status = "computed", method = method, df = df, deviance = d,
      statistic = stat, df_den = if (method == "F") fit$df.residual else NA_real_, p = p,
      percent = percent, reduced = h$reduced, full = h$alternative)
  })
  tab <- do.call(rbind, c(tab, list(.anodev_row("Residual", scope = "residual", status = "descriptive",
    df = fit$df.residual, deviance = fit$deviance, reason = "Full-model residual deviance."))))
  notes <- character()
  factors <- intersect(names(object$data), all.vars(stats::delete.response(tt)))
  factors <- factors[vapply(object$data[factors], function(x) is.factor(x) || is.character(x), logical(1))]
  if (length(factors)) {
    cells <- do.call(paste, c(unname(lapply(object$data[factors], function(z) as.integer(factor(z)))), list(sep = "|")))
    counts <- table(cells)
    possible <- prod(vapply(object$data[factors], function(z) length(unique(z)), integer(1)))
    if (length(unique(counts)) > 1L || length(counts) < possible) {
      msg <- "Unequal or empty factor-cell counts: Anodev hypotheses can differ across types."
      .agri_warn(msg); notes <- c(notes, msg)
    }
  }
  .anodev_finalize(tab, object, type, test, method, language, dispersion, notes)
}

.anodev_explicit <- function(object, type, test, component, language) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  type <- match.arg(type, c("I", "II", "III"))
  test <- match.arg(test %||% "auto", c("auto", "LR", "Wald", "F"))
  language <- match.arg(language, c("en", "pt"))
  component <- component %||% if (object$engine %in% c("gamlss", "gamlss2")) "mu" else "conditional"
  component <- match.arg(component, c("conditional", "mu", "sigma", "nu", "tau", "zero", "dispersion", "category"))
  if (identical(object$engine, "stats") && inherits(object$engine_fit, "glm"))
    return(.anodev_glm(object, type, test, component, language))
  if ((object$engine == "glmmTMB" && inherits(object$engine_fit, "glmmTMB")) ||
      (object$engine == "lme4" && inherits(object$engine_fit, "merMod")) ||
      (object$engine == "GLMMadaptive" && inherits(object$engine_fit, "MixMod")))
    return(.anodev_mixed(object, type, test, component, language))
  if (object$engine %in% c("gamlss", "gamlss2", "VGAM", "ordinal", "betareg"))
    return(.anodev_distribution(object, type, test, component, language))
  .anodev_unavailable(object, type, test, component, language)
}
