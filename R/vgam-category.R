# Category/component inference for fixed-design vector GLMs.
# VGAM exports its own predict/fitted generics and does not register S3
# methods for stats::predict/fitted on vglm/vgam objects. Without VGAM
# attached, stats::predict therefore falls through to predict.default and
# returns link-scale values, and stats::fitted errors on the S4 object.
# Call the native VGAM functions directly, and register the missing S3
# methods on load so recorded engine fits also behave natively for users.
# Native VGAM prediction is deterministic but consumes RNG state (one
# uniform draw for multinomial response predictions in VGAM 1.1.14).
# Preserve the caller's RNG state so predictions never perturb user streams
# or seeded bootstrap accounting.
.vgam_preserve_rng <- function(expr) {
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  before <- if (had) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (had) assign(".Random.seed", before, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  force(expr)
}

.vgam_predict_response <- function(fit, newdata = NULL) {
  .require_pkg("VGAM", "VGAM category predictions")
  .vgam_preserve_rng(
    if (inherits(fit, "vgam")) VGAM::predict.vgam(fit, newdata = newdata, type = "response")
    else if (inherits(fit, "vglm")) VGAM::predictvglm(fit, newdata = newdata, type = "response")
    else .agri_abort("VGAM predictions require a vglm or vgam engine fit."))
}

.vgam_fitted <- function(fit) {
  .require_pkg("VGAM", "VGAM fitted values")
  if (!inherits(fit, "vlm")) .agri_abort("VGAM fitted values require a vlm engine fit.")
  .vgam_preserve_rng(VGAM::fittedvlm(fit))
}

predict.vglm <- function(object, ...) {
  .require_pkg("VGAM", "VGAM predictions")
  VGAM::predictvglm(object, ...)
}

predict.vgam <- function(object, ...) {
  .require_pkg("VGAM", "VGAM predictions")
  VGAM::predict.vgam(object, ...)
}

fitted.vglm <- function(object, ...) .vgam_fitted(object)
fitted.vgam <- function(object, ...) .vgam_fitted(object)

residuals.vglm <- function(object, ...) {
  .require_pkg("VGAM", "VGAM residuals")
  VGAM::residuals(object, ...)
}

residuals.vgam <- function(object, ...) {
  .require_pkg("VGAM", "VGAM residuals")
  VGAM::residuals(object, ...)
}

.onLoad <- function(libname, pkgname) {
  registerS3method("predict", "vglm", predict.vglm, envir = asNamespace("stats"))
  registerS3method("predict", "vgam", predict.vgam, envir = asNamespace("stats"))
  registerS3method("fitted", "vglm", fitted.vglm, envir = asNamespace("stats"))
  registerS3method("fitted", "vgam", fitted.vgam, envir = asNamespace("stats"))
  registerS3method("residuals", "vglm", residuals.vglm, envir = asNamespace("stats"))
  registerS3method("residuals", "vgam", residuals.vgam, envir = asNamespace("stats"))
  invisible(NULL)
}

.vgam_category_family <- function(object) {
  identical(object$engine, "VGAM") && object$family %in% c(
    "vgam_multinomial", "vgam_cumulative", "vgam_acat", "vgam_cratio",
    "vgam_sratio", "vgam_dirichlet", "vgam_dirmultinomial")
}

.vgam_category_schema <- function(object) {
  yname <- object$response$name
  y <- if (length(yname) == 1L) object$data[[yname]] else as.matrix(object$data[yname])
  labels <- if (is.factor(y)) levels(y) else if (is.matrix(y)) colnames(y) else NULL
  if (length(labels) < 2L || anyNA(y) || anyDuplicated(labels))
    .agri_abort("VGAM category inference requires complete factor or named matrix responses.")
  if (is.factor(y) && any(table(y) == 0L)) .agri_abort("An observed category is missing; category inference is not estimable.")
  list(y = y, labels = labels, kind = if (object$family == "vgam_dirichlet") "expected_component_share" else
    if (is.matrix(y)) "expected_within_unit_category_share" else "category_probability")
}

.vgam_probability_matrix <- function(p, labels, n, tol = 1e-7) {
  if (!is.matrix(p) || !is.numeric(p) || nrow(p) != n || ncol(p) != length(labels) ||
      any(!is.finite(p)) || any(p < -tol | p > 1 + tol) || any(abs(rowSums(p) - 1) > tol))
    .agri_abort("VGAM predictions are not a complete finite probability/component matrix on the simplex.")
  cn <- colnames(p)
  if (is.null(cn) || anyDuplicated(cn) || !setequal(cn, labels))
    .agri_abort("VGAM prediction category labels cannot be matched to the response; no positional relabelling is allowed.")
  p <- p[, labels, drop = FALSE]
  # Correct only floating-point excursions within the stated tolerance.
  p[p < 0] <- 0; p[p > 1] <- 1
  p / rowSums(p)
}

.vgam_category_grid <- function(object, specs, at) {
  d <- object$data
  if (isTRUE(object$additive)) .agri_abort("Category inference is currently restricted to fixed linear VGAM models.")
  if (length(specs) != 1L || !specs %in% names(d) || !is.factor(d[[specs]]))
    .agri_abort("VGAM category inference requires one observed factor predictor.")
  if (!is.list(at) || (length(at) && (is.null(names(at)) || anyDuplicated(names(at)) ||
      any(!names(at) %in% names(d)) || specs %in% names(at)))) .agri_abort("Invalid VGAM category reference values.")
  terms <- stats::delete.response(stats::terms(object$formula, data = d))
  vars <- all.vars(terms)
  if (!specs %in% vars || any(!names(at) %in% vars)) .agri_abort("Reference predictors must occur in the model formula.")
  if (any(c("weights", "subset", "offset", "na.action") %in% names(object$engine_args)))
    .agri_abort("Category inference with row-dependent backend options requires an explicit validated reference design.")
  if (!all(stats::complete.cases(d[c(vars, object$response$name)]))) .agri_abort("Category inference requires complete model rows.")
  levs <- levels(d[[specs]])
  if (any(table(d[[specs]]) == 0L)) .agri_abort("Empty predictor level; category inference is not estimable.")
  mm <- stats::model.matrix(terms, d)
  if (any(!is.finite(mm)) || qr(mm)$rank < ncol(mm)) .agri_abort("Rank-deficient category reference model; estimability is not established.")
  # Conservatively reject unobserved combinations in modeled factor interactions.
  incidence <- attr(terms, "factors")
  interactions <- lapply(seq_len(ncol(incidence)), function(i) {
    z <- rownames(incidence)[incidence[, i] > 0]
    intersect(z, names(d)[vapply(d, is.factor, logical(1))])
  })
  interactions <- Filter(function(z) length(z) > 1L, interactions)
  grids <- lapply(levs, function(v) {
    nd <- d
    values <- c(stats::setNames(list(v), specs), at)
    for (nm in names(values)) {
      x <- values[[nm]]
      if (length(x) != 1L || is.na(x)) .agri_abort("Each reference value must be a nonmissing scalar.")
      if (is.factor(d[[nm]])) {
        if (!as.character(x) %in% levels(d[[nm]])) .agri_abort("Unknown factor reference level.")
        nd[[nm]] <- factor(rep(as.character(x), nrow(d)), levels = levels(d[[nm]]), ordered = is.ordered(d[[nm]]))
      } else if (is.numeric(d[[nm]]) && is.numeric(x) && is.finite(x) && x >= min(d[[nm]]) && x <= max(d[[nm]])) nd[[nm]] <- rep(x, nrow(d))
      else .agri_abort("Unsupported or extrapolated reference value.")
    }
    for (z in interactions) {
      key <- function(dd) do.call(paste, c(lapply(dd[z], as.character), sep = "\r"))
      if (any(!key(nd) %in% key(d))) .agri_abort("Empty interaction cell; category inference is not estimable on this reference grid.")
    }
    nd
  })
  list(levels = levs, grids = grids)
}

.vgam_category_estimates <- function(object, grid, labels) {
  out <- do.call(rbind, lapply(grid$grids, function(nd) {
    colMeans(.vgam_probability_matrix(.vgam_predict_response(object$engine_fit, newdata = nd), labels, nrow(nd)))
  }))
  colnames(out) <- labels
  out
}

.vgam_category_predictions <- function(object, specs, at = list(), level = 0.95, bootstrap = 0L, seed = 123) {
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1 ||
      length(bootstrap) != 1L || !is.finite(bootstrap) || bootstrap < 0 || bootstrap != floor(bootstrap) || bootstrap == 1)
    .agri_abort("Use 0 or at least 2 integer bootstrap replicates and a confidence level strictly between 0 and 1.")
  schema <- .vgam_category_schema(object)
  grid <- .vgam_category_grid(object, specs, at)
  mat <- .vgam_category_estimates(object, grid, schema$labels)
  tab <- data.frame(level = rep(grid$levels, each = ncol(mat)), outcome = rep(schema$labels, times = nrow(mat)),
                    estimate = as.vector(t(mat)), stringsAsFactors = FALSE)
  names(tab)[1L] <- specs
  attr(tab, "levels") <- grid$levels; attr(tab, "outcomes") <- schema$labels
  attr(tab, "category_estimand") <- schema$kind
  attr(tab, "category_reference") <- "equal weight per original design row; fixed reference population"
  if (bootstrap == 0L) return(tab)
  if (!is.factor(schema$y) || !is.symbol(object$formula[[2L]]) ||
      as.character(object$formula[[2L]]) != object$response$name[1L])
    .agri_abort("Parametric category bootstrap currently requires one factor response; grouped counts and compositions return point estimates only.")
  if (.design_has_random(object$design) || .check_random_syntax(object$formula) ||
      (!is.null(object$design) && length(object$design$experimental_units)))
    .agri_abort("Category bootstrap requires independent rows conditional on fixed effects; repeated experimental units are unsupported.")
  if (bootstrap < 199L) .agri_warn("Fewer than 199 parametric replicates: intervals and tests are exploratory.")
  p <- .vgam_probability_matrix(.vgam_fitted(object$engine_fit), schema$labels, nrow(object$data))
  B <- array(NA_real_, c(bootstrap, nrow(mat), ncol(mat)))
  failures <- rep(NA_character_, bootstrap)
  .with_seed(seed, {
    for (b in seq_len(bootstrap)) {
      bd <- object$data
      yi <- vapply(seq_len(nrow(p)), function(i) sample.int(ncol(p), 1L, prob = p[i, ]), integer(1))
      bd[[object$response$name[1L]]] <- factor(schema$labels[yi], levels = schema$labels, ordered = is.ordered(schema$y))
      z <- tryCatch({
        if (any(table(bd[[object$response$name[1L]]]) == 0L)) stop("simulated category absent")
        bm <- agri_refit(object, data = bd)
        if (!.model_admissible(bm)) stop("inadmissible refit")
        .vgam_category_estimates(bm, grid, schema$labels)
      }, error = function(e) e)
      if (inherits(z, "error")) failures[b] <- conditionMessage(z) else B[b, , ] <- z
    }
  })
  good <- is.na(failures)
  attr(tab, "category_bootstrap") <- list(method = "fixed-design parametric", requested = bootstrap,
    successful = sum(good), failed = sum(!good), failure_reasons = table(failures[!good]), seed = seed,
    inference_available = sum(good) >= 2L && mean(good) >= 0.95)
  if (!attr(tab, "category_bootstrap")$inference_available) {
    .agri_warn("Category bootstrap failed the 95% complete-replicate gate; returning estimates without inference.")
    return(tab)
  }
  B <- B[good, , , drop = FALSE]
  a <- (1-level)/2
  tab$lower.CL <- as.vector(t(apply(B, c(2,3), stats::quantile, probs = a, names = FALSE)))
  tab$upper.CL <- as.vector(t(apply(B, c(2,3), stats::quantile, probs = 1-a, names = FALSE)))
  attr(tab, "bootstrap_draws") <- B
  tab
}

.vgam_category_contrasts <- function(tab, specs, adjust, method = "pairwise", control = NULL, level = 0.95) {
  key <- tolower(adjust)
  if (length(key) != 1L || is.na(key) || !key %in% c("none", "holm", "bonferroni", "bh", "by", "fdr", "tukey", "dunnett", "dunnettx", "max-t"))
    .agri_abort("Supported category adjustments: none, Holm, Bonferroni, BH, BY, or bootstrap max-t (legacy Tukey/Dunnett labels).")
  is_control <- tolower(method) %in% c("dunnett", "trt.vs.ctrl")
  if (is_control && is.null(control)) .agri_abort("Category treatment-versus-control inference requires an explicit control.")
  if ((is_control && key == "tukey") || (!is_control && key %in% c("dunnett", "dunnettx"))) .agri_abort("Adjustment does not match the contrast family.")
  B <- attr(tab, "bootstrap_draws")
  bare <- tab; attr(bare, "bootstrap_draws") <- NULL
  out <- .standardized_pairwise(bare, specs, adjust = "none", method = method, control = control)
  attr(out, "category_bootstrap") <- attr(tab, "category_bootstrap")
  attr(out, "category_estimand") <- attr(tab, "category_estimand")
  attr(out, "category_reference") <- attr(tab, "category_reference")
  attr(out, "adjustment_applied") <- "not_applied"
  attr(out, "interval_adjustment") <- "not_applied"
  if (is.null(B) || !nrow(out)) return(out)
  if (any(!is.finite(B)) || any(!is.finite(out$estimate))) {
    attr(out, "adjustment_note") <- "No tests: incomplete or nonfinite category draws."
    return(out)
  }
  lev <- attr(tab, "levels"); outcomes <- attr(tab, "outcomes")
  pairs <- if (is_control) {
    ci <- match(attr(out, "control"), lev); cbind(setdiff(seq_along(lev), ci), ci)
  } else t(utils::combn(seq_along(lev), 2L))
  D <- do.call(cbind, lapply(seq_along(outcomes), function(k) do.call(cbind,
    lapply(seq_len(nrow(pairs)), function(i) B[, pairs[i,1], k] - B[, pairs[i,2], k]))))
  se <- apply(D, 2L, stats::sd)
  if (any(!is.finite(se) | se <= sqrt(.Machine$double.eps))) {
    .agri_warn("A category contrast has degenerate bootstrap uncertainty; no tests are returned for this family.")
    attr(out, "adjustment_note") <- "No tests: degenerate bootstrap uncertainty."
    return(out)
  }
  Z <- sweep(sweep(D, 2L, out$estimate, "-"), 2L, se, "/")
  obs <- abs(out$estimate / se)
  out$SE <- se
  out$p.value <- vapply(seq_along(obs), function(j) (1 + sum(abs(Z[,j]) >= obs[j]))/(nrow(Z)+1), numeric(1))
  a <- (1-level)/2
  out$lower.CL <- apply(D, 2L, stats::quantile, probs = a, names = FALSE)
  out$upper.CL <- apply(D, 2L, stats::quantile, probs = 1-a, names = FALSE)
  if (key %in% c("tukey", "dunnett", "dunnettx", "max-t")) {
    mz <- apply(abs(Z), 1L, max)
    crit <- stats::quantile(mz, level, names = FALSE)
    out$p.value.adj <- vapply(obs, function(z) (1 + sum(mz >= z))/(length(mz)+1), numeric(1))
    out$lower.CL <- pmax(-1, out$estimate - crit*se); out$upper.CL <- pmin(1, out$estimate + crit*se)
    attr(out, "adjustment_applied") <- "bootstrap_max_abs_t"
    attr(out, "interval_adjustment") <- "bootstrap_max_abs_t"
    attr(out, "adjustment_note") <- "Bootstrap simultaneous max-|t| approximation across all categories and contrasts; not exact Tukey or Dunnett."
  } else {
    canon <- if (key %in% c("bh", "by")) toupper(key) else key
    out$p.value.adj <- stats::p.adjust(out$p.value, method = canon)
    attr(out, "adjustment_applied") <- if (canon == "fdr") "BH" else canon
    attr(out, "interval_adjustment") <- "none"
    attr(out, "adjustment_note") <- paste("Centered parametric bootstrap tests;", canon, "across all categories and contrasts; percentile intervals are pointwise, not adjusted.")
  }
  out
}

.vgam_category_diagnostic <- function(object, seed = 123) {
  s <- .vgam_category_schema(object)
  p <- .vgam_probability_matrix(.vgam_fitted(object$engine_fit), s$labels, nrow(object$data))
  obs <- if (is.factor(s$y)) outer(as.character(s$y), s$labels, "==") * 1 else s$y / rowSums(s$y)
  tab <- data.frame(outcome = s$labels, observed = colMeans(obs), fitted = colMeans(p),
                    mean_error = colMeans(obs-p), mean_squared_error = colMeans((obs-p)^2))
  pit <- NULL
  if (is.ordered(s$y)) {
    cp <- t(apply(p, 1L, cumsum)); j <- as.integer(s$y)
    hi <- cp[cbind(seq_len(nrow(p)), j)]; lo <- hi - p[cbind(seq_len(nrow(p)), j)]
    pit <- .with_seed(seed, stats::runif(length(j), lo, hi))
  }
  list(status = "available", estimand = s$kind, calibration = tab, ordinal_pit = pit,
       note = "In-sample descriptive calibration; equal weight per row. Ordinal PIT is randomized, not a nominal-category ordering.")
}

.vgam_category_dharma <- function(object, nsim, seed) {
  if (!requireNamespace("DHARMa", quietly = TRUE))
    return(list(status = "missing_package", note = "Install DHARMa for category simulation diagnostics."))
  s <- .vgam_category_schema(object)
  if (!is.factor(s$y)) return(list(status = "unsupported", note = "Joint compositional simulation is not implemented."))
  if (any(c("weights", "offset", "subset", "na.action") %in% names(object$engine_args)))
    return(list(status = "unsupported", note = "Row-dependent backend options require an explicit simulation design."))
  if (!.model_admissible(object)) return(list(status = "unsupported", note = "Model failed admissibility screening."))
  if (length(nsim) != 1L || !is.finite(nsim) || nsim < 2L || nsim != floor(nsim)) .agri_abort("nsim must be an integer of at least two.")
  p <- .vgam_probability_matrix(.vgam_fitted(object$engine_fit), s$labels, nrow(object$data))
  sims <- .with_seed(seed, matrix(vapply(seq_len(nsim), function(b) vapply(seq_len(nrow(p)),
    function(i) sample.int(ncol(p), 1L, prob = p[i, ]), integer(1)), integer(nrow(p))), nrow = nrow(p)))
  # Ordinal PIT uses the natural order; nominal outcomes use binary indicators
  # from the same joint categorical draws, never arbitrary numeric labels.
  groups <- if (is.ordered(s$y)) "ordinal" else s$labels
  res <- lapply(seq_along(groups), function(k) {
    yy <- if (is.ordered(s$y)) as.integer(s$y) else as.integer(as.integer(s$y) == k)
    ss <- if (is.ordered(s$y)) sims else (sims == k) * 1L
    fv <- if (is.ordered(s$y)) as.numeric(p %*% seq_len(ncol(p))) else p[, k]
    tryCatch(.with_seed(seed, DHARMa::createDHARMa(simulatedResponse = ss, observedResponse = yy,
      fittedPredictedResponse = fv, integerResponse = TRUE, seed = seed)), error = function(e) e)
  })
  names(res) <- groups
  tests <- do.call(rbind, lapply(seq_along(res), function(k) {
    z <- res[[k]]
    if (inherits(z, "error")) return(data.frame(outcome = groups[k], p.value = NA_real_, status = "failed", note = conditionMessage(z)))
    q <- tryCatch(.with_seed(seed, DHARMa::testUniformity(z, plot = FALSE)), error = function(e) e)
    if (inherits(q, "error")) return(data.frame(outcome = groups[k], p.value = NA_real_, status = "failed", note = conditionMessage(q)))
    data.frame(outcome = groups[k], p.value = q$p.value, status = "available", note = "Exploratory uniformity")
  }))
  tests$p.value.holm <- if (all(is.finite(tests$p.value))) stats::p.adjust(tests$p.value, "holm") else NA_real_
  list(status = if (all(tests$status == "available")) "available" else "review", residuals = res,
       tests = tests, nsim = nsim, seed = seed, version = as.character(utils::packageVersion("DHARMa")),
       note = "Fixed-model conditional joint categorical draws; nominal diagnostics are one-versus-rest, not independent. No automatic selection.")
}
