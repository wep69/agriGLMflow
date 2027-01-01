# Fixed distributional likelihoods and categorical omnibus hypotheses.
# Never compare different likelihoods, response rows or constraint spaces.
.anodev_dist_matrix <- function(f, data) {
  if (!.gamlss2_fixed_rhs(f[[length(f)]], data))
    stop("Only ordinary explicit fixed predictors are supported.")
  mf <- stats::model.frame(f, data, na.action = stats::na.fail)
  X <- stats::model.matrix(f, mf)
  tt <- stats::terms(f, data = data)
  if (!identical(rownames(mf), rownames(data)) || attr(tt, "intercept") != 1L ||
      any(!is.finite(X)) || qr(X)$rank != ncol(X)) stop("Complete full-rank fixed predictors with intercept are required.")
  list(X = X, terms = tt, assign = attr(X, "assign"), formula = f)
}

.anodev_dist_equal <- function(x, y, tol = 1e-6) {
  isTRUE(all.equal(x, y, tolerance = tol, check.attributes = FALSE))
}

.anodev_dist_nested <- function(small, large) {
  nrow(small) == nrow(large) && ncol(small) <= ncol(large) &&
    all(is.finite(small)) && all(is.finite(large)) &&
    qr(small)$rank == ncol(small) && qr(large)$rank == ncol(large) &&
    qr(cbind(large, small))$rank == ncol(large)
}

.anodev_dist_formula <- function(info, cols) {
  ids <- setdiff(unique(info$assign[cols]), 0L)
  rhs <- paste(c("1", attr(info$terms, "term.labels")[ids]), collapse = " + ")
  f <- info$formula
  f[[length(f)]] <- str2lang(rhs)
  f
}

.anodev_dist_ll <- function(object, fs = NULL) {
  if (!.model_admissible(object)) stop("Numerical admissibility screen did not pass.")
  fit <- object$engine_fit; d <- object$data
  if (length(object$warnings) && length(.suspicious_warnings(object$warnings)))
    stop("Numerically suspicious backend warning.")
  ll <- stats::logLik(fit); df <- attr(ll, "df")
  # VGAM's logLik carries no df attribute. Its free-parameter count is the
  # constrained coefficient count, verified below against the native vlm
  # matrix rank and the reconstructed constraint pieces.
  if (is.null(df) && object$engine == "VGAM") df <- length(stats::coef(fit))
  if (length(ll) != 1L || !is.finite(ll) || length(df) != 1L || !is.finite(df) ||
      abs(df - round(df)) > 1e-5) stop("Finite native likelihood and integer parameter count required; effective degrees of freedom are not LR degrees of freedom.")
  if (object$engine %in% c("gamlss", "gamlss2")) {
    sc <- .distribution_scope(object)
    if (!identical(names(fs), sc$parameters)) stop("Distributional parameter schema changed.")
    mats <- lapply(fs, .anodev_dist_matrix, data = d)
    if (abs(df - sum(vapply(mats, function(z) ncol(z$X), integer(1)))) > 1e-5)
      stop("Native degrees of freedom differ from the total linear coefficient count.")
    for (p in names(mats)) {
      X <- mats[[p]]$X
      eta <- if (object$engine == "gamlss2") .predict_gamlss2(object, NULL, "link", list(what = p)) else fit[[paste0(p, ".lp")]]
      if (object$engine == "gamlss" && (!identical(dim(fit[[paste0(p, ".x")]]), dim(X)) || !.anodev_dist_equal(fit[[paste0(p, ".x")]], X))) stop("Native GAMLSS design matrix differs from the declared predictor.")
      if (!is.numeric(eta) || length(eta) != nrow(d) || any(!is.finite(eta)) ||
          !.anodev_dist_equal(as.numeric(qr.fitted(qr(X), eta)), as.numeric(eta))) stop("Native linear predictor does not agree with the declared fixed space.")
    }
    pp <- .distribution_parameters(object, sc)
    y <- d[[as.character(object$formula[[2L]])]]
    if (object$engine == "gamlss" && !.anodev_dist_equal(fit$y, y)) stop("Native GAMLSS response differs from the declared response.")
    fn <- getExportedValue("gamlss.dist", paste0("d", sub("^gamlss_", "", object$family)))
    ld <- do.call(fn, c(list(y), as.list(pp), list(log = TRUE)))
    if (length(ld) != nrow(d) || any(!is.finite(ld)) || !.anodev_dist_equal(sum(ld), as.numeric(ll)))
      stop("Native likelihood differs from the sum of registered log densities on the original rows.")
    return(list(ll = as.numeric(ll), df = round(df), matrices = lapply(mats, `[[`, "X")))
  }
  info <- .anodev_dist_matrix(object$formula, d)
  if (object$engine == "VGAM") {
    X <- stats::model.matrix(fit, type = "lm")
    Z <- stats::model.matrix(fit, type = "vlm")
    if (!identical(dim(X), dim(info$X)) || !.anodev_dist_equal(X, info$X) || !.anodev_dist_nested(Z, Z) || ncol(Z) != round(df))
      stop("Native VGAM matrices or constraint rank differ from the declared design.")
    # Reconstruct each ordinary predictor's constrained vector space. A
    # matching total rank alone would not identify the term-specific null.
    cs <- VGAM::constraints(fit, type = "lm")
    if (length(cs) != ncol(X) || !identical(names(cs), colnames(X)) ||
        any(!vapply(cs, function(k) is.matrix(k) && ncol(k) > 0L && all(is.finite(k)) && qr(k)$rank == ncol(k), logical(1))))
      stop("VGAM constraint matrices cannot be identified by predictor column.")
    pieces <- lapply(seq_len(ncol(X)), function(j) kronecker(X[, j, drop = FALSE], cs[[j]]))
    B <- do.call(cbind, pieces)
    if (ncol(B) != ncol(Z) || !.anodev_dist_nested(B, Z))
      stop("Reconstructed VGAM constraints do not match the native vector predictor space.")
    schema <- .vgam_category_schema(object)
    # VGAM registers fitted as an S4 method that stats::fitted does not
    # dispatch to unless VGAM is attached; call the VGAM generic directly.
    pr <- .vgam_probability_matrix(VGAM::fitted(fit), schema$labels, nrow(d))
    ld <- log(pr[cbind(seq_len(nrow(d)), match(as.character(schema$y), schema$labels))])
    if (any(!is.finite(ld)) || !.anodev_dist_equal(sum(ld), as.numeric(ll)))
      stop("VGAM likelihood does not match individual categorical log probabilities.")
    return(list(ll = as.numeric(ll), df = round(df), matrices = list(category = Z), levels = schema$labels, pieces = pieces))
  }
  mf <- stats::model.frame(fit)
  original <- stats::model.frame(object$formula, d, na.action = stats::na.fail)
  if (!identical(rownames(mf), rownames(d)) || !identical(stats::model.response(mf), stats::model.response(original)))
    stop("Native response or analysis rows changed.")
  if (object$engine == "ordinal") {
    if (length(fit$beta) != ncol(info$X) - 1L || !identical(names(fit$beta) %||% character(), colnames(info$X)[-1L]) ||
        round(df) != length(fit$alpha) + length(fit$beta)) stop("Unexpected threshold or coefficient count.")
    pr <- stats::fitted(fit)
    if (length(pr) != nrow(d) || any(!is.finite(pr) | pr <= 0) || !.anodev_dist_equal(sum(log(pr)), as.numeric(ll)))
      stop("Ordinal likelihood does not match observed-category probabilities.")
    return(list(ll = as.numeric(ll), df = round(df), matrices = list(conditional = info$X), thresholds = names(fit$alpha)))
  }
  # Ordinary ML beta, constant precision. The extended-support likelihood
  # and its extra nuisance parameter are deliberately not used here.
  X <- stats::model.matrix(fit, model = "mean")
  Z <- stats::model.matrix(fit, model = "precision")
  if (!identical(dim(X), dim(info$X)) || !.anodev_dist_equal(X, info$X) || ncol(Z) != 1L || nrow(Z) != nrow(d) ||
      any(Z != 1) || round(df) != ncol(X) + 1L) stop("Beta mean or constant-precision design differs from the declared model.")
  mu <- stats::predict(fit, type = "response"); phi <- stats::predict(fit, type = "precision")
  y <- stats::model.response(original)
  ld <- stats::dbeta(y, mu * phi, (1 - mu) * phi, log = TRUE)
  if (length(ld) != nrow(d) || any(!is.finite(ld)) || !.anodev_dist_equal(sum(ld), as.numeric(ll))) stop("Beta likelihood differs from the registered ordinary beta density.")
  list(ll = as.numeric(ll), df = round(df), matrices = list(conditional = X, precision = Z))
}

.anodev_distribution <- function(object, type, test, component, language) {
  engine <- object$engine; fit <- object$engine_fit; d <- object$data
  isdist <- engine %in% c("gamlss", "gamlss2")
  iscat <- engine == "VGAM"
  method <- if (test == "auto") if (type == "III") "Wald" else "LR" else test
  fail <- function(reason) {
    tab <- .anodev_unavailable(object, type, test, component, language)
    tab$reason[tab$scope != "random"] <- reason
    tab$status[tab$scope != "random"] <- "blocked"
    out <- .anodev_finalize(tab, object, type, test, "none", language, warnings = reason)
    meta <- attr(out, "agri_anodev")
    meta$notes <- if (language == "pt") "Hip\u00f3tese n\u00e3o calculada. Consulte a raz\u00e3o registrada; valores ausentes n\u00e3o indicam aus\u00eancia de efeito." else "Hypothesis not computed. Inspect the recorded reason; missing values do not indicate absence of effect."
    attr(out, "agri_anodev") <- meta
    out
  }
  if (!.model_admissible(object)) return(fail("Numerical admissibility screen did not pass."))
  if (.design_has_random(object$design) || .check_random_syntax(object$formula) || isTRUE(object$additive))
    return(fail("Random, smooth or multi-part predictors require a separately validated adapter."))
  if (!is.symbol(object$formula[[2L]]) || !as.character(object$formula[[2L]]) %in% names(d))
    return(fail("Only individual column responses are supported."))
  if (method == "F" || (method == "LR" && type == "III") || (method == "Wald" && type != "III"))
    return(fail("Use LR for types I and II, or Wald for type III where implemented; no F or type III LR fallback."))
  fs <- NULL
  if (isdist) {
    if (!is.null(object$family_spec)) return(fail("Custom distribution constructors are not enabled for explicit Anodev."))
    if (!object$family %in% paste0("gamlss_", c("NO", "GA", "LOGNO", "NBI", "NBII", "BE")))
      return(fail("This family requires additional regularity and likelihood validation."))
    sc <- tryCatch(.distribution_scope(object), error = function(e) e)
    if (inherits(sc, "error")) return(fail(conditionMessage(sc)))
    fs <- sc$formulas
    if (!component %in% names(fs)) return(fail("Requested distribution parameter is not active."))
    f <- fs[[component]]
  } else if (iscat) {
    if (!component %in% c("conditional", "category") || !object$family %in% c("vgam_multinomial", "vgam_cumulative", "vgam_acat", "vgam_cratio", "vgam_sratio") ||
        !is.factor(d[[as.character(object$formula[[2L]])]]) || length(object$engine_args) ||
        any(!names(object$family_args) %in% c("parallel", "refLevel", "reverse")) ||
        any(!vapply(object$family_args, function(z) is.atomic(z) && length(z) == 1L && !is.na(z), logical(1))))
      return(fail("VGAM adapter requires individual categories, standard fixed constraints and no custom backend options."))
    component <- "category"; f <- object$formula
  } else {
    if (component != "conditional") return(fail("Only the conditional predictor is enabled for this engine."))
    if (engine == "ordinal" && (!inherits(fit, "clm") || length(object$engine_args)))
      return(fail("Ordinal adapter requires ordinary fixed CLM without additional scale, nominal or backend options."))
    if (engine == "betareg" && (object$family != "beta" || length(object$engine_args) || !identical(fit$type, "ML")))
      return(fail("Beta adapter requires ordinary ML beta with default constant precision; extended-support and bias-reduced fits are not enabled."))
    f <- object$formula
  }
  info <- tryCatch(.anodev_dist_matrix(f, d), error = function(e) e)
  if (inherits(info, "error")) return(fail(conditionMessage(info)))
  plan <- tryCatch(.anodev_mixed_plan(info, object, type, component), error = function(e) e)
  if (inherits(plan, "error")) return(fail(conditionMessage(plan)))
  base <- tryCatch(.anodev_dist_ll(object, fs), error = function(e) e)
  if (inherits(base, "error")) return(fail(conditionMessage(base)))
  if (method == "Wald") {
    w <- tryCatch(withCallingHandlers({
      if (isdist) .anodev_distribution_wald(object, base, component, plan) else if (iscat) .anodev_vgam_wald(object, base, plan) else {
      b <- if (engine == "ordinal") fit$beta else stats::coef(fit, model = "mean")
      cols <- if (engine == "ordinal") colnames(info$X)[-1L] else colnames(info$X)
      V <- if (engine == "ordinal") stats::vcov(fit) else stats::vcov(fit, model = "mean")
      if (!identical(names(b), cols) || anyDuplicated(rownames(V)) || anyDuplicated(colnames(V)) ||
          !all(cols %in% rownames(V)) || !all(cols %in% colnames(V)) || any(!is.finite(b))) stop("Wald coefficient names could not be matched.")
      V <- as.matrix(V[cols, cols, drop = FALSE]); if (.hessian_status(V) != "positive_definite") stop("Wald covariance is not adequately positive definite.")
      # Thresholds take the place of an intercept in CLM; target columns
      # have their indices shifted by one, never test the thresholds.
      if (engine == "ordinal") for (i in seq_along(plan)) if (!plan[[i]]$baseline) plan[[i]]$target <- plan[[i]]$target - 1L
      .anodev_mixed_wald(list(b = b, V = V), plan, component)
      }
    }, warning = function(w) stop(conditionMessage(w))), error = function(e) e)
    if (inherits(w, "error")) return(fail(conditionMessage(w)))
    rows <- w
  } else {
    memo <- new.env(parent = emptyenv())
    refit <- function(cols) {
      key <- paste(cols, collapse = ",")
      if (exists(key, memo, inherits = FALSE)) return(get(key, memo, inherits = FALSE))
      ans <- tryCatch({
        newf <- .anodev_dist_formula(info, cols)
        args <- object$engine_args; main <- object$formula; newfs <- fs
        if (isdist && component != "mu") args[[paste0(component, ".formula")]] <- newf else main <- newf
        if (isdist) newfs[[component]] <- newf
        m <- agri_refit(object, formula = main, engine_args = args)
        if (!identical(m$data, d) || !identical(m$engine, engine) || !identical(m$family, object$family) ||
            !identical(m$family_args, object$family_args) || !identical(m$link, object$link)) stop("Refit changed the response, family, link or engine.")
        z <- .anodev_dist_ll(m, newfs)
        target <- if (iscat) "category" else component
        if (!identical(names(z$matrices), names(base$matrices))) stop("Parameter structure changed.")
        if (!.anodev_dist_nested(z$matrices[[target]], base$matrices[[target]])) stop("Refit predictor is not nested in the original native space.")
        for (p in setdiff(names(z$matrices), target)) if (!.anodev_dist_equal(z$matrices[[p]], base$matrices[[p]])) stop("Nuisance predictor changed.")
        if (!identical(z$levels, base$levels) || !identical(z$thresholds, base$thresholds)) stop("Category or threshold schema changed.")
        wanted <- if (iscat) do.call(cbind, base$pieces[cols]) else info$X[, cols, drop = FALSE]
        if (ncol(z$matrices[[target]]) != ncol(wanted) || !.anodev_dist_nested(z$matrices[[target]], wanted)) stop("Refit space differs from the declared hypothesis.")
        if (base$df - z$df != ncol(base$matrices[[target]]) - ncol(z$matrices[[target]])) stop("Likelihood parameter count changed outside the tested predictor.")
        z
      }, error = function(e) list(error = conditionMessage(e)))
      assign(key, ans, memo); ans
    }
    orig <- refit(seq_len(ncol(info$X)))
    if (!is.null(orig$error) || !.anodev_dist_equal(orig$ll, base$ll)) return(fail(paste("Original likelihood could not be reproduced.", orig$error %||% "")))
    rows <- lapply(plan, function(h) {
      if (h$baseline) return(.anodev_row(h$source, component, "fixed_block", "retained", "Declared fixed block retained."))
      a <- refit(h$null); b <- refit(h$full)
      errors <- c(a$error, b$error)
      if (length(errors)) return(.anodev_row(h$source, component, status = "failed", method = "LR", reason = paste(errors, collapse = "; "), reduced = h$reduced, full = h$alternative))
      target <- if (iscat) "category" else component
      df <- b$df - a$df; stat <- 2 * (b$ll - a$ll)
      if (df <= 0 || !.anodev_dist_nested(a$matrices[[target]], b$matrices[[target]]) || stat < -1e-7 * max(1, abs(a$ll)))
        return(.anodev_row(h$source, component, status = "failed", method = "LR", reason = "Invalid nested space, likelihood reduction or parameter difference."))
      stat <- max(0, stat)
      .anodev_row(h$source, component, status = "computed", method = "LR", df = df, deviance = stat,
        statistic = stat, p = stats::pchisq(stat, df, lower.tail = FALSE), reduced = h$reduced, full = h$alternative)
    })
  }
  tab <- do.call(rbind, rows)
  if (is.null(tab)) tab <- .anodev_row("(intercept only)", component, status = "descriptive", reason = "No treatment terms.")
  out <- .anodev_finalize(tab, object, type, test, method, language)
  meta <- attr(out, "agri_anodev")
  meta$notes <- c(meta$notes, if (language == "pt") c(
    "LR compara log-verossimilhan\u00e7as aninhadas no mesmo motor, mantendo os demais par\u00e2metros; Wald testa coeficientes na escala da liga\u00e7\u00e3o.",
    "Para VGAM, a hip\u00f3tese abrange conjuntamente os preditores de categoria; n\u00e3o testa cada probabilidade nem gera letras.",
    "N\u00e3o se calculam percentuais de deviance. Os testes s\u00e3o assint\u00f3ticos e exigem regularidade e identificabilidade.") else c(
    "LR compares nested log likelihoods in the same engine with other predictors retained; Wald tests link-scale coefficients.",
    "VGAM hypotheses jointly test category predictors, not individual probabilities or letters.",
    "No deviance percentages are reported. Asymptotic tests require regularity and identifiability."))
  meta$component <- component; meta$engine_version <- object$session$engine_version
  meta$likelihood <- "native likelihood verified against original response densities/probabilities"
  meta$link <- if (isdist) {
    fam <- .make_gamlss_family(object$family, object$family_args); fam[[paste0(component, ".link")]]
  } else if (iscat) "native category links; joint hypothesis" else object$link %||% if (engine == "ordinal") fit$link else "logit"
  meta$asymptotic <- TRUE
  # Cell counts are descriptive; do not use them to switch hypothesis types.
  vars <- intersect(all.vars(stats::delete.response(info$terms)), names(d))
  vars <- vars[vapply(d[vars], function(x) is.factor(x) || is.character(x), logical(1))]
  if (length(vars)) {
    counts <- table(do.call(paste, c(unname(lapply(d[vars], as.character)), list(sep = "|"))))
    if (length(unique(counts)) > 1L || length(counts) < prod(vapply(d[vars], function(x) length(unique(x)), integer(1)))) {
      msg <- if (language == "pt") "C\u00e9lulas desbalanceadas ou vazias: as hip\u00f3teses dos tipos I, II e III podem diferir." else "Unequal or empty cells: hypotheses can differ across Anodev types."
      .agri_warn(msg); meta$warnings <- c(meta$warnings, msg)
      attr(out, "audit") <- .audit_add(attr(out, "audit"), "anodev/warning", "unbalanced cells", msg, status = "warning")
    }
  }
  attr(out, "agri_anodev") <- meta
  out
}

# Map the joint covariance, not per-parameter working standard errors.
.anodev_distribution_wald <- function(object, base, component, plan) {
  fit <- object$engine_fit; mats <- base$matrices
  coefs <- lapply(names(mats), function(p) {
    X <- mats[[p]]
    eta <- if (object$engine == "gamlss2") .predict_gamlss2(object, NULL, "link", list(what = p)) else fit[[paste0(p, ".lp")]]
    b <- qr.coef(qr(X), eta)
    if (any(!is.finite(b)) || !.anodev_dist_equal(as.numeric(X %*% b), as.numeric(eta))) stop("Coefficient mapping does not reproduce the linked predictor.")
    stats::setNames(as.numeric(b), colnames(X))
  })
  names(coefs) <- names(mats)
  expected <- unlist(coefs, use.names = FALSE)
  if (object$engine == "gamlss") {
    # Fits created via do.call() embed the data frame itself in fit$call,
    # and gamlss::gen.likelihood() then fails in get() on that literal.
    # Point a local copy's call at the declared analysis data. That get()
    # only searches the search path, so bind the data in the global
    # environment for the duration of the call and restore it on exit;
    # the covariance itself remains the native joint vcov.
    fit$call$data <- quote(.agriGLMflow_anodev_data)
    had_binding <- exists(".agriGLMflow_anodev_data", envir = globalenv(), inherits = FALSE)
    if (had_binding) old_binding <- get(".agriGLMflow_anodev_data", envir = globalenv(), inherits = FALSE)
    assign(".agriGLMflow_anodev_data", object$data, envir = globalenv())
    on.exit(if (had_binding) assign(".agriGLMflow_anodev_data", old_binding, envir = globalenv())
            else rm(".agriGLMflow_anodev_data", envir = globalenv()), add = TRUE)
    native <- stats::vcov(fit, type = "all", robust = FALSE)
    b <- native$coef; V <- native$vcov
    # gamlss documents the parameter order and uses unprefixed names;
    # repeated intercept names are legitimate in this native joint order.
    labs <- unlist(lapply(coefs, names), use.names = FALSE)
    if (!identical(names(b), labs) || !identical(rownames(V), labs) || !identical(colnames(V), labs) ||
        !.anodev_dist_equal(as.numeric(b), expected)) stop("GAMLSS joint covariance order could not be verified.")
  } else {
    b <- stats::vcov(fit, type = "coef", method = "joint", full = FALSE)
    V <- stats::vcov(fit, type = "vcov", method = "joint", full = FALSE)
    labs <- NULL
    for (sep in c(".", ":", "_")) {
      keys <- unlist(Map(function(p, z) paste(p, names(z), sep = sep), names(coefs), coefs), use.names = FALSE)
      if (!anyDuplicated(keys) && !anyDuplicated(names(b)) && setequal(keys, names(b))) { labs <- keys; break }
    }
    if (is.null(labs) || !identical(rownames(V), names(b)) || !identical(colnames(V), names(b))) stop("gamlss2 joint coefficient labels could not be matched.")
    b <- b[labs]; V <- V[labs, labs, drop = FALSE]
    if (!.anodev_dist_equal(as.numeric(b), expected)) stop("gamlss2 joint coefficients do not reproduce the linked predictors.")
  }
  if (length(b) != base$df || !identical(dim(V), c(as.integer(base$df), as.integer(base$df))) ||
      .hessian_status(as.matrix(V)) != "positive_definite") stop("Joint covariance is missing, invalid or ill-conditioned.")
  counts <- vapply(mats, ncol, integer(1)); ends <- cumsum(counts); j <- match(component, names(mats))
  idx <- seq.int(ends[j] - counts[j] + 1L, ends[j])
  .anodev_mixed_wald(list(b = b[idx], V = as.matrix(V[idx, idx, drop = FALSE])), plan, component)
}

.anodev_vgam_wald <- function(object, base, plan) {
  fit <- object$engine_fit; Z <- base$matrices$category
  b <- stats::coef(fit); V <- as.matrix(stats::vcov(fit))
  if (!identical(colnames(Z), names(b)) || anyDuplicated(names(b)) ||
      !identical(rownames(V), names(b)) || !identical(colnames(V), names(b)) ||
      any(!is.finite(b)) || .hessian_status(V) != "positive_definite") stop("VGAM joint coefficient/covariance mapping is not verified.")
  lapply(plan, function(h) {
    if (h$baseline) return(.anodev_row(h$source, "category", "fixed_block", "retained", "Declared fixed block retained."))
    wanted <- do.call(cbind, base$pieces[h$null])
    if (!.anodev_dist_nested(wanted, Z)) return(.anodev_row(h$source, "category", status = "failed", method = "Wald", reason = "Null predictor is not a nested constrained space."))
    C <- qr.coef(qr(Z), wanted)
    q <- qr(C); k <- ncol(Z) - q$rank
    if (k <= 0L) return(.anodev_row(h$source, "category", status = "failed", method = "Wald", reason = "No estimable restriction."))
    L <- t(qr.Q(q, complete = TRUE)[, seq.int(q$rank + 1L, ncol(Z)), drop = FALSE])
    stat <- .fit_probe({ R <- chol(L %*% V %*% t(L)); sum(forwardsolve(t(R), L %*% b)^2) })
    if (is.null(stat) || !is.finite(stat)) return(.anodev_row(h$source, "category", status = "failed", method = "Wald", reason = "Covariance of restrictions is not positive definite."))
    .anodev_row(h$source, "category", status = "computed", method = "Wald", df = k,
      statistic = stat, p = stats::pchisq(stat, k, lower.tail = FALSE), reduced = h$reduced, full = h$alternative)
  })
}
