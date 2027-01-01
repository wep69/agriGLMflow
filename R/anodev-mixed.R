# Mixed-model hypotheses are limited to the supported fixed predictor spaces.
# Never remove a random stratum or silently change the likelihood approximation.
.anodev_mixed_info <- function(object, component) {
  fit <- object$engine_fit
  engine <- object$engine
  if (engine == "glmmTMB") {
    key <- switch(component, conditional = "cond", zero = "zi", dispersion = "disp")
    if (is.null(key)) .agri_abort("Unsupported glmmTMB component.")
    f <- stats::formula(fit, fixed.only = TRUE, component = key)
    X <- stats::model.matrix(fit, component = key)
    b <- glmmTMB::fixef(fit)[[key]]
    V <- stats::vcov(fit)[[key]]
    mf <- stats::model.frame(fit)
  } else if (engine == "lme4") {
    if (component != "conditional") .agri_abort("lme4 tests only the conditional predictor.")
    f <- .nobars_fixed(stats::formula(fit))
    X <- stats::model.matrix(fit)
    b <- lme4::fixef(fit, add.dropped = TRUE)
    V <- stats::vcov(fit)
    mf <- stats::model.frame(fit)
  } else {
    if (component != "conditional") .agri_abort("GLMMadaptive currently tests only the conditional predictor.")
    f <- .split_single_random_formula(object$formula)$fixed
    mf <- fit$model_frames$mfX
    # GLMMadaptive sorts its model frame by grouping id, so the same analysis
    # rows arrive permuted. Restore the declared data order (verified as an
    # exact row-name permutation with identical shared columns) instead of
    # rejecting the fit; coefficients and covariance are order-invariant.
    if (!identical(rownames(mf), rownames(object$data))) {
      ord <- match(rownames(object$data), rownames(mf))
      shared <- intersect(names(mf), names(object$data))
      if (anyNA(ord) || anyDuplicated(rownames(mf)) ||
          !all(vapply(shared, function(nm)
            identical(mf[[nm]][ord], object$data[[nm]]), logical(1))))
        .agri_abort("Mixed Anodev requires identical analysis rows and a full-rank, named fixed-effect matrix.")
      mf <- mf[ord, , drop = FALSE]
    }
    X <- stats::model.matrix(fit$Terms$termsX, mf)
    b <- GLMMadaptive::fixef(fit)
    V <- stats::vcov(fit)
  }
  if (!length(b) || !length(X)) .agri_abort("The requested component has no estimated fixed coefficients.")
  if (!is.matrix(X) || nrow(X) != nrow(object$data) || !identical(rownames(mf), rownames(object$data)) ||
      any(!is.finite(X)) || qr(X)$rank != ncol(X) || !identical(colnames(X), names(b)) || any(!is.finite(b)))
    .agri_abort("Mixed Anodev requires identical analysis rows and a full-rank, named fixed-effect matrix.")
  # glmmTMB labels zero/dispersion covariance rows "zi~<coef>"/"disp~<coef>"
  # while fixef() uses the bare coefficient names. Strip only that exact
  # component prefix, and only when every label carries it.
  if (engine == "glmmTMB" && !is.null(rownames(V)) && !is.null(colnames(V))) {
    prefix <- paste0(key, "~")
    if (all(startsWith(rownames(V), prefix)) && all(startsWith(colnames(V), prefix))) {
      rownames(V) <- sub(prefix, "", rownames(V), fixed = TRUE)
      colnames(V) <- sub(prefix, "", colnames(V), fixed = TRUE)
    }
  }
  if (is.null(rownames(V)) || is.null(colnames(V)) || anyDuplicated(rownames(V)) || anyDuplicated(colnames(V)) ||
      !all(names(b) %in% rownames(V)) || !all(names(b) %in% colnames(V)))
    .agri_abort("Fixed-effect covariance cannot be matched by coefficient name.")
  V <- as.matrix(V[names(b), names(b), drop = FALSE])
  if (any(!is.finite(V)) || any(diag(V) <= 0)) .agri_abort("Invalid fixed-effect covariance.")
  tt <- stats::terms(f, data = object$data)
  aa <- attr(X, "assign")
  if (is.null(aa) || length(aa) != ncol(X) || attr(tt, "intercept") != 1L ||
      !setequal(unique(aa), seq.int(0L, length(attr(tt, "term.labels")))))
    .agri_abort("Unsupported fixed-predictor term assignment or intercept.")
  list(formula = f, X = X, b = b, V = V, frame = mf, terms = tt, assign = aa)
}

.anodev_mixed_plan <- function(info, object, type, component) {
  inc <- attr(info$terms, "factors")
  labels <- attr(info$terms, "term.labels")
  active <- if (length(labels)) rownames(inc)[rowSums(inc != 0) > 0] else character()
  if (any(!gsub("`", "", active, fixed = TRUE) %in% names(object$data)))
    .agri_abort("Transformed predictors are not supported by this mixed Anodev adapter.")
  # unname(): which() carries variable names, setdiff() strips them, and
  # identical() would then reject every genuinely hierarchical interaction.
  sets <- lapply(seq_along(labels), function(i) unname(which(inc[, i] != 0)))
  for (s in sets) if (length(s) > 1L) for (v in s)
    if (!any(vapply(sets, function(z) identical(z, setdiff(s, v)), logical(1))))
      .agri_abort("Nonhierarchical interaction models are not supported.")
  if (type == "III" && any(lengths(sets) > 1L)) {
    vars <- gsub("`", "", unique(unlist(lapply(sets[lengths(sets) > 1L], function(s) rownames(inc)[s]))), fixed = TRUE)
    cc <- attr(info$X, "contrasts")
    if (any(!vapply(object$data[vars], function(z) is.factor(z) || is.character(z), logical(1))) ||
        !all(vars %in% names(cc)) || !all(vapply(cc[vars], function(z)
          is.character(z) && length(z) == 1L && z %in% c("contr.sum", "contr.helmert", "contr.poly"), logical(1))))
      .agri_abort("Type III interactions require categorical variables with explicit sum-to-zero, Helmert or polynomial coding.")
  }
  blocks <- intersect(.fixed_block_terms(object$design), gsub("`", "", labels, fixed = TRUE))
  .anodev_plan(info$terms, info$assign, blocks, type)
}

.anodev_mixed_random <- function(object) {
  fs <- list(object$formula, object$ziformula, object$dispformula)
  out <- lapply(seq_along(fs), function(i) {
    f <- fs[[i]]
    if (is.null(f)) return(NULL)
    rhs <- .split_top_level_plus(paste(deparse(f[[length(f)]]), collapse = " "))
    rt <- rhs[grepl("|", rhs, fixed = TRUE)]
    if (!length(rt)) return(NULL)
    .anodev_row(rt, component = c("conditional", "zero", "dispersion")[i], scope = "random",
      status = "retained", reason = "Random structure retained; use agri_variance_test explicitly for eligible single-intercept Poisson lme4 models.")
  })
  do.call(rbind, out)
}

.anodev_mixed_wald <- function(info, plan, component) {
  lapply(plan, function(h) {
    if (h$baseline) return(.anodev_row(h$source, component, "fixed_block", "retained", "Declared fixed block retained."))
    b <- info$b[h$target]; V <- info$V[h$target, h$target, drop = FALSE]
    stat <- .fit_probe({ R <- chol(V); z <- forwardsolve(t(R), b); sum(z^2) })
    if (is.null(stat) || !is.finite(stat)) return(.anodev_row(h$source, component, status = "failed", reason = "Wald covariance factorization failed.", method = "Wald"))
    df <- length(b)
    .anodev_row(h$source, component, status = "computed", method = "Wald", df = df,
      statistic = stat, p = stats::pchisq(stat, df, lower.tail = FALSE), reduced = h$reduced, full = h$alternative)
  })
}

.anodev_mixed_lr <- function(object, info, plan, type) {
  engine <- object$engine; fit <- object$engine_fit
  if (type == "III") .agri_abort("Type III LR is not implemented for mixed models; request Wald explicitly.")
  reml <- if (engine == "lme4") lme4::isREML(fit) else if (engine == "glmmTMB") isTRUE(fit$modelInfo$REML) else FALSE
  if (reml || isTRUE(object$engine_args$REML)) .agri_abort("LR comparisons of different fixed effects require ML, not REML; refit explicitly with REML = FALSE.")
  # Limit refits to settings that are invariant to the number of fixed coefficients.
  allowed <- switch(engine, glmmTMB = c("control", "REML", "contrasts", "weights", "offset"),
    lme4 = c("control", "REML", "contrasts", "weights", "offset", "nAGQ"), GLMMadaptive = "control")
  if (any(!names(object$engine_args) %in% allowed)) .agri_abort("LR refits do not support the supplied engine_args (e.g. map, starts, subset or penalties).")
  if (engine == "lme4" && isTRUE(object$engine_args$nAGQ == 0)) .agri_abort("LR requires nAGQ >= 1.")
  if (engine == "GLMMadaptive" && .glmmadaptive_extra_zero(object)) .agri_abort("LR for GLMMadaptive extra-zero models is not enabled.")
  if (engine == "GLMMadaptive" && !is.null(stats::model.offset(info$frame))) .agri_abort("GLMMadaptive LR with offsets is not enabled.")
  w <- stats::model.weights(info$frame)
  if (!is.null(w) && (any(!is.finite(w) | w <= 0) || any(abs(w - round(w)) > 1e-8)))
    .agri_abort("LR requires positive integer frequency weights in this adapter.")
  fam <- if (engine == "GLMMadaptive") fit$family else stats::family(fit)
  yy <- stats::model.response(info$frame)
  if (identical(fam$family, "binomial")) {
    if (is.matrix(yy)) {
      if (any(!is.finite(yy) | yy < 0 | abs(yy - round(yy)) > 1e-8)) .agri_abort("Binomial LR requires integer successes and failures.")
    } else if (is.numeric(yy)) {
      ww <- w %||% rep(1, length(yy))
      if (any(abs(yy * ww - round(yy * ww)) > 1e-8)) .agri_abort("Binomial LR requires integer successes and trials.")
    }
  }
  # A shorthand zero/dispersion predictor could change as conditional terms are removed.
  for (f in list(object$ziformula, object$dispformula)) if (!is.null(f) && "." %in% all.vars(f))
    .agri_abort("Expand dot shorthand in other components before LR comparisons.")
  rhs <- .split_top_level_plus(paste(deparse(object$formula[[3L]]), collapse = " "))
  random <- rhs[grepl("|", rhs, fixed = TRUE)]
  if (!length(random)) .agri_abort("Mixed LR adapter requires explicit random terms.")
  # Retain offsets encoded in the formula separately from the term labels.
  off <- attr(info$terms, "offset")
  off_terms <- if (length(off)) vapply(as.list(attr(info$terms, "variables"))[-1L][off], function(x) paste(deparse(x), collapse = " "), character(1)) else character()
  labels <- attr(info$terms, "term.labels")
  memo <- new.env(parent = emptyenv())
  orig_ll <- stats::logLik(fit)
  if (!is.finite(as.numeric(orig_ll)) || !is.finite(attr(orig_ll, "df"))) .agri_abort("Finite likelihood and parameter count are required.")
  refit <- function(cols) {
    key <- paste(cols, collapse = ",")
    if (exists(key, memo, inherits = FALSE)) return(get(key, memo, inherits = FALSE))
    ids <- setdiff(unique(info$assign[cols]), 0L)
    rhs <- paste(c("1", labels[ids], off_terms, random), collapse = " + ")
    f <- object$formula; f[[3L]] <- str2lang(rhs)
    args <- object$engine_args
    # Drop contrasts for factors no longer present anywhere in the formula.
    # Preserve the exact coding for all retained factors.
    if (!is.null(args$contrasts)) {
      keep <- unique(c(all.vars(f), all.vars(object$ziformula), all.vars(object$dispformula)))
      args$contrasts <- args$contrasts[intersect(names(args$contrasts), keep)]
      if (!length(args$contrasts)) args$contrasts <- NULL
    }
    ans <- tryCatch({
      m <- agri_refit(object, formula = f, engine_args = args)
      if (!.model_admissible(m)) stop("Refit did not pass the numerical screen.")
      z <- .anodev_mixed_info(m, "conditional")
      wanted <- info$X[, cols, drop = FALSE]
      if (ncol(z$X) != ncol(wanted) || qr(cbind(wanted, z$X))$rank != ncol(wanted))
        stop("Refit fixed-effect space differs from the declared hypothesis.")
      for (fun in list(stats::model.response, stats::model.weights, stats::model.offset))
        if (!isTRUE(all.equal(fun(z$frame), fun(info$frame), check.attributes = TRUE))) stop("Response, weights or offsets changed.")
      # Check the realized random and nuisance designs, not just term names.
      if (engine == "glmmTMB") {
        for (k in c("Z", "Zzi", "Xzi", "Xdisp"))
          if (!isTRUE(all.equal(glmmTMB::getME(fit, k), glmmTMB::getME(m$engine_fit, k)))) stop(paste("Random or nuisance design changed:", k))
      } else if (engine == "lme4") {
        for (k in c("Z", "flist", "cnms"))
          if (!isTRUE(all.equal(lme4::getME(fit, k), lme4::getME(m$engine_fit, k)))) stop(paste("Random design changed:", k))
      } else {
        if (!identical(fit$id, m$engine_fit$id) || !isTRUE(all.equal(fit$model_frames$mfZ, m$engine_fit$model_frames$mfZ))) stop("Random design changed.")
      }
      ll <- stats::logLik(m$engine_fit)
      if (!is.finite(as.numeric(ll)) || !is.finite(attr(ll, "df")) ||
          attr(orig_ll, "df") - attr(ll, "df") != ncol(info$X) - ncol(z$X)) stop("Likelihood parameter count or nuisance structure changed.")
      list(ll = as.numeric(ll), df = attr(ll, "df"))
    }, error = function(e) list(error = conditionMessage(e)))
    assign(key, ans, memo); ans
  }
  original <- refit(seq_len(ncol(info$X)))
  if (!is.null(original$error) || abs(original$ll - as.numeric(orig_ll)) > 1e-6 * max(1, abs(as.numeric(orig_ll))))
    .agri_abort(paste("Original likelihood could not be reproduced under the same settings.", original$error %||% ""))
  lapply(plan, function(h) {
    if (h$baseline) return(.anodev_row(h$source, scope = "fixed_block", status = "retained", reason = "Declared fixed block retained."))
    a <- refit(h$null); b <- refit(h$full)
    if (length(c(a$error, b$error))) return(.anodev_row(h$source, status = "failed", method = "LR", reason = paste(c(a$error, b$error), collapse = "; "), reduced = h$reduced, full = h$alternative))
    df <- b$df - a$df; d <- 2 * (b$ll - a$ll)
    if (df <= 0 || d < -1e-7 * max(1, abs(a$ll))) return(.anodev_row(h$source, status = "failed", method = "LR", reason = "Invalid likelihood reduction or parameter difference."))
    d <- max(0, d)
    .anodev_row(h$source, status = "computed", method = "LR", df = df, deviance = d,
      statistic = d, p = stats::pchisq(d, df, lower.tail = FALSE), reduced = h$reduced, full = h$alternative)
  })
}

.anodev_mixed <- function(object, type, test, component, language) {
  .require_admissible(object, "agri_anova")
  if (any(names(object$engine_args) %in% c("map", "priors", "penalized", "penalty", "subset")))
    .agri_abort("Explicit mixed Anodev does not support mapped, penalized or subset fits in this adapter.")
  method <- if (test == "auto") if (type == "III") "Wald" else "LR" else test
  if (method == "F") .agri_abort("Mixed-model F tests require a separately justified denominator-df method and are not enabled.")
  if (method == "Wald" && type != "III") .agri_abort("Mixed Wald tests are currently type III only; use LR for type I or II.")
  if (method == "LR" && component != "conditional") .agri_abort("LR for nonconditional components is not enabled; use type III Wald.")
  info <- .anodev_mixed_info(object, component)
  plan <- .anodev_mixed_plan(info, object, type, component)
  rows <- if (method == "Wald") .anodev_mixed_wald(info, plan, component) else .anodev_mixed_lr(object, info, plan, type)
  random <- .anodev_mixed_random(object)
  tab <- do.call(rbind, c(rows, list(random)))
  if (is.null(tab)) tab <- .anodev_row("(intercept only)", component, status = "descriptive", reason = "No treatment terms.")
  # Absolute -2 log likelihood is deliberately not called residual deviance.
  notes <- if (language == "pt") c("GLMM: LR usa duas vezes a diferen\u00e7a de log-verossimilhan\u00e7as marginais; Wald testa os coeficientes na escala da liga\u00e7\u00e3o.", "Percentuais de deviance n\u00e3o s\u00e3o definidos neste adaptador misto. Poucos blocos podem comprometer os testes assint\u00f3ticos.") else c("GLMM: LR uses twice the marginal log-likelihood difference; Wald tests coefficients on the link scale.", "Deviance percentages are not defined for this mixed adapter. Few clusters can impair asymptotic tests.")
  out <- .anodev_finalize(tab, object, type, test, method, language)
  meta <- attr(out, "agri_anodev")
  meta$notes <- c(meta$notes, notes)
  meta$likelihood <- "native marginal likelihood; same engine and integration settings"
  meta$component <- component
  meta$asymptotic <- TRUE
  meta$random_terms <- random
  meta$engine_version <- object$session$engine_version
  groups <- if (object$engine == "GLMMadaptive") length(unique(object$engine_fit$id)) else {
    v <- if (object$engine == "lme4") .fit_probe(lme4::VarCorr(object$engine_fit)) else .fit_probe(glmmTMB::VarCorr(object$engine_fit)$cond)
    vars <- intersect(names(v), names(object$data))
    if (length(vars)) stats::setNames(vapply(object$data[vars], function(x) length(unique(x)), integer(1)), vars) else integer()
  }
  meta$group_counts <- groups
  if (length(groups) && any(groups < 10L)) {
    msg <- if (language == "pt") "Menos de 10 n\u00edveis em pelo menos um agrupamento identificado: infer\u00eancia assint\u00f3tica requer cautela; este limite \u00e9 descritivo." else "Fewer than 10 levels in at least one identified grouping factor: asymptotic inference requires caution; this threshold is descriptive."
    .agri_warn(msg)
    meta$warnings <- c(meta$warnings, msg)
    attr(out, "audit") <- .audit_add(attr(out, "audit"), "anodev/warning", "few groups", msg, status = "warning")
  }
  meta$link <- if (component == "zero") "logit" else if (component == "dispersion") "log" else if (object$engine == "GLMMadaptive") object$engine_fit$family$link else stats::family(object$engine_fit)$link
  attr(out, "agri_anodev") <- meta
  out
}
