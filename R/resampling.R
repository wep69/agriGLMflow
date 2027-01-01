.agri_coef_table <- function(model) {
  if (!inherits(model, "agri_model") || !.model_admissible(model)) return(NULL)
  fit <- model$engine_fit
  if (model$engine == "glmmTMB") {
    sm <- try(summary(fit)$coefficients$cond, silent = TRUE)
    if (!inherits(sm, "try-error")) return(sm)
  }
  if (model$engine == "lme4") {
    sm <- try(as.matrix(summary(fit)$coefficients), silent = TRUE)
    if (!inherits(sm, "try-error")) {
      if (!any(grepl("Pr\\(", colnames(sm))) && ncol(sm) >= 3L) {
        stat <- sm[, ncol(sm)]
        sm <- cbind(sm, `Pr(>|z|)` = 2 * stats::pnorm(abs(stat), lower.tail = FALSE))
        attr(sm, "p_value_note") <- "Asymptotic normal approximation added by agriGLMflow because lme4 does not provide denominator-df p-values for lmer models."
      }
      return(sm)
    }
  }
  if (model$engine == "GLMMadaptive") {
    est <- try(stats::coef(fit), silent = TRUE)
    V <- try(stats::vcov(fit), silent = TRUE)
    if (!inherits(est, "try-error") && !inherits(V, "try-error")) {
      est <- as.numeric(est); names(est) <- names(stats::coef(fit))
      se <- sqrt(pmax(0, diag(as.matrix(V))[seq_along(est)]))
      z <- est / se
      out <- cbind(Estimate = est, Std.Err = se, z.value = z, `Pr(>|z|)` = 2 * stats::pnorm(abs(z), lower.tail = FALSE))
      rownames(out) <- names(stats::coef(fit))
      return(out)
    }
  }
  if (model$engine %in% c("stats", "brglm2", "betareg")) {
    sm <- try(stats::coef(summary(fit)), silent = TRUE)
    if (!inherits(sm, "try-error") && is.matrix(sm)) return(sm)
  }
  sm <- try(stats::coef(summary(fit)), silent = TRUE)
  if (!inherits(sm, "try-error") && is.matrix(sm)) return(sm)
  NULL
}

#' Simulate responses from a fitted model
#' @export
agri_simulate <- function(object, nsim = 1L, seed = NULL, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  # The seed must not leak into the caller's session: without restoring
  # .Random.seed, every later draw depends on the package seed.
  out <- .with_seed(seed, try(stats::simulate(object$engine_fit, nsim = nsim, ...), silent = TRUE))
  if (inherits(out, "try-error")) {
    .agri_abort(sprintf("Simulation is not implemented for engine '%s' / family '%s' in the installed backend version.", object$engine, object$family))
  }
  out
}

.bootstrap_unit <- function(object, unit = NULL) {
  if (!is.null(unit)) return(as.character(unit)[1L])
  d <- object$design
  if (is.null(d)) return(NULL)
  if (length(d$experimental_units)) return(tail(d$experimental_units, 1L))
  if (length(d$blocking)) return(tail(d$blocking, 1L))
  NULL
}

#' Bootstrap an agriGLMflow model while respecting experimental units
#' @param object A fitted agri_model.
#' @param R Number of requested replicates.
#' @param unit Optional declared highest independent block for cluster sampling.
#' @param type Cluster, parametric or wild cluster bootstrap. Wild cluster
#'   reweights residuals at the highest independent unit (Webb six-point
#'   weights by default, preferred with few clusters) and is implemented
#'   for stats GLMs only.
#' @param weights Wild cluster weight distribution: Webb or Rademacher.
#' @param seed Integer seed, or NULL for the caller's RNG stream.
#' @param statistic Fixed coefficients or scalar predictions.
#' @param newdata Fixed prediction reference; defaults to original model data.
#' @param ... Reserved; unsupported options are rejected explicitly.
#' @param workers Number of PSOCK workers; one runs serially.
#' @return An agri_bootstrap object including target, successful draws and failure ledger.
#' @export
agri_bootstrap <- function(object, R = 500L, unit = NULL,
                           type = c("cluster", "parametric", "wild_cluster"), seed = 123,
                           statistic = c("coef", "prediction"), newdata = NULL, ...,
                           workers = 1L, weights = c("webb", "rademacher")) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  .require_admissible(object, "agri_bootstrap")
  type <- match.arg(type)
  statistic <- match.arg(statistic)
  if (length(list(...))) .agri_abort("Unsupported bootstrap options; no arguments are silently ignored.")
  whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x <= .Machine$integer.max && x == floor(x)
  if (!whole(R) || !whole(workers) || workers > R) .agri_abort("R and workers must be positive integers, with workers <= R.")
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      abs(seed) > .Machine$integer.max || seed != floor(seed))) .agri_abort("seed must be an integer or NULL.")
  if (!is.null(newdata) && statistic == "coef") .agri_abort("newdata is only applicable to prediction bootstrap.")
  if (type != "wild_cluster" && !missing(weights))
    .agri_abort("weights is only applicable to wild cluster bootstrap.")
  weights <- match.arg(weights)
  plan <- if (type == "wild_cluster") .wild_cluster_plan(object, unit, weights) else
    .bootstrap_plan(object, type, unit)
  reference <- if (statistic == "prediction") newdata %||% object$data else NULL
  if (statistic == "prediction" && (!is.data.frame(reference) || !nrow(reference)))
    .agri_abort("Prediction reference must be a nonempty data frame.")
  prediction_type <- if (type == "wild_cluster") "response" else
    if (.check_random_syntax(object$formula)) "marginal" else "response"
  target <- .bootstrap_stat(object, statistic, reference, prediction_type)
  .with_seed(seed, .agri_bootstrap_impl(object, as.integer(R), plan, type, seed,
                                      statistic, reference, prediction_type, target, as.integer(workers)))
}

.agri_bootstrap_impl <- function(object, R, plan, type, seed, statistic, reference,
                                 prediction_type, target, workers) {
  seeds <- sample.int(.Machine$integer.max, R, replace = FALSE)
  ids <- seq_len(R)
  args <- list(object = object, plan = plan, statistic = statistic,
               reference = reference, prediction_type = prediction_type,
               target = target, seeds = seeds)
  # Process bounded batches while preserving the preassigned replicate seeds.
  # Keep the legacy values list and final matrix, but discard intermediate
  # result wrappers and failed replicate payloads as soon as each batch ends.
  cl <- NULL
  if (workers > 1L) {
    cl <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, function(paths, kind, emm, contrasts, version) {
      .libPaths(paths); loadNamespace("agriGLMflow")
      if (!identical(as.character(utils::packageVersion("agriGLMflow")), version))
        stop("PSOCK worker package version differs from the caller.")
      do.call(RNGkind, as.list(kind))
      options(emmeans = emm, contrasts = contrasts); NULL
    }, .libPaths(), RNGkind(), getOption("emmeans"), getOption("contrasts"),
      as.character(utils::packageVersion("agriGLMflow")))
  }
  batch_size <- max(64L, workers)
  ledger <- data.frame(replicate = ids, seed = seeds, status = rep("not_run", R),
    reason = rep("", R), warnings = rep("", R), stringsAsFactors = FALSE)
  vals <- vector("list", R)
  for (start in seq.int(1L, R, by = batch_size)) {
    batch <- seq.int(start, min(as.double(R), as.double(start) + batch_size - 1))
    results <- if (is.null(cl)) do.call(lapply, c(list(X = batch, FUN = .bootstrap_one), args)) else
      do.call(parallel::parLapply, c(list(cl = cl, X = batch, fun = .bootstrap_one), args))
    ledger$status[batch] <- vapply(results, function(x) x$status, character(1))
    ledger$reason[batch] <- vapply(results, function(x) x$reason, character(1))
    ledger$warnings[batch] <- vapply(results, function(x) x$warnings, character(1))
    vals[batch] <- lapply(results, function(x) if (identical(x$status, "ok")) x$value else NULL)
    rm(results)
  }
  valid <- ledger$status == "ok"
  vals <- vals[valid]
  mat <- matrix(NA_real_, nrow = sum(valid), ncol = length(target),
                dimnames = list(as.character(ids[valid]), names(target)))
  if (length(vals)) for (j in seq_along(vals)) mat[j, ] <- as.numeric(vals[[j]])
  if (statistic == "prediction") colnames(mat) <- rownames(reference)
  rate <- mean(valid)
  if (rate < 0.95) .agri_warn("More than 5% of requested bootstrap replicates failed; do not use these draws for confirmatory intervals.")
  if (R < 1000L) .agri_warn("Fewer than 1000 replicates requested; results are preliminary for interval estimation.")
  structure(list(type = type, R = R, successful = sum(valid), failed = sum(!valid),
                 success_rate = rate, unit = plan$unit, sampling = plan$mode,
                 n_units = plan$n_units, statistic = statistic, values = vals,
                 matrix = mat, target = target, reference = reference,
                 prediction_type = if (statistic == "prediction") prediction_type else NULL,
                 prediction_contract = attr(target, "agri_prediction"),
                 ledger = ledger, seed = seed, workers = workers, batch_size = batch_size,
                 interval_status = if (rate < 0.95) "blocked_failures" else if (R < 1000L) "preliminary" else "pending_calibration",
                 model = object), class = "agri_bootstrap")
}

# Fixed-effect coefficients for one bootstrap replicate, uniform across engines.
.bootstrap_coef <- function(object) {
  cf <- try(.reg_coef(object$engine_fit), silent = TRUE)
  if (inherits(cf, "try-error") || is.null(cf)) return(NULL)
  cf
}

# Grouped-binomial representation, in either of the two spellings the
# package accepts: response + denominator with formula
# cbind(s, n - s) ~ ..., or the explicit success/failure pair
# cbind(s, f) ~ ... (stored as a two-column categorical-count response).
# Returns the success column plus the failure or denominator column, or
# NULL for every other model (Bernoulli included: one 0/1 column, no
# denominator). Resampling code must go through this spec so counts are
# never compared with probabilities or fed back into a refit as a matrix.
.grouped_binomial_spec <- function(object) {
  resp <- object$response
  if (is.null(resp) ||
      !object$family %in% c("binomial", "quasibinomial", "betabinomial"))
    return(NULL)
  if (length(resp$name) == 1L && length(resp$denominator) == 1L)
    return(list(success = resp$name, failure = NULL,
                denominator = resp$denominator))
  if (length(resp$name) == 2L &&
      identical(.simple_cbind_response_names(object$formula), resp$name))
    return(list(success = resp$name[1L], failure = resp$name[2L],
                denominator = NULL))
  NULL
}

.grouped_binomial_trials <- function(data, spec) {
  if (!is.null(spec$denominator)) return(as.numeric(data[[spec$denominator]]))
  as.numeric(data[[spec$success]]) + as.numeric(data[[spec$failure]])
}

.cv_observed <- function(data, response) {
  nm <- response$name
  if (length(nm) > 1L) return(as.matrix(data[nm]))
  data[[nm]]
}

# CV metrics. With `trials` supplied this is a grouped-binomial fold:
# `y` is the observed proportion s/n and `pred` a probability, so every
# metric lives on the probability/proportion scale (RMSE/MAE/Brier
# against s/n, never against the success count). log_loss is the
# trial-weighted Bernoulli log-loss, -sum(s log p + f log(1 - p)) /
# sum(n), matching the count-matrix branch below; Brier is the
# proportion-scale mean((s/n - p)^2); accuracy is majority-class,
# observed proportion >= 0.5 against predicted p >= 0.5. The caller
# declares these definitions in the agri_cv result.
.cv_metric <- function(y, pred, family = NULL, trials = NULL) {
  eps <- 1e-12
  if (!is.null(trials)) {
    na_metrics <- c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_,
                    Brier = NA_real_, accuracy = NA_real_)
    y_num <- suppressWarnings(as.numeric(y))
    pred_num <- suppressWarnings(as.numeric(pred))
    trials <- suppressWarnings(as.numeric(trials))
    if (length(y_num) != length(pred_num) ||
        length(trials) != length(y_num) || !length(y_num))
      return(na_metrics)
    ok <- is.finite(y_num) & is.finite(pred_num) & is.finite(trials) &
      trials > 0 & y_num >= 0 & y_num <= 1
    if (!any(ok)) return(na_metrics)
    y_num <- y_num[ok]; pred_num <- pred_num[ok]; trials <- trials[ok]
    pp <- pmin(1 - eps, pmax(eps, pred_num))
    successes <- y_num * trials
    return(c(
      RMSE = sqrt(mean((y_num - pred_num)^2)),
      MAE = mean(abs(y_num - pred_num)),
      log_loss = -sum(successes * log(pp) +
                      (trials - successes) * log(1 - pp)) / sum(trials),
      Brier = mean((y_num - pp)^2),
      accuracy = mean((pp >= 0.5) == (y_num >= 0.5))
    ))
  }
  # Probability matrices: multinomial/ordinal, compositions, or multivariate counts.
  if (is.matrix(pred) || is.data.frame(pred)) {
    P <- as.matrix(pred)
    storage.mode(P) <- "double"
    if (!nrow(P)) return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
    P[!is.finite(P)] <- NA_real_
    rs <- rowSums(P, na.rm = TRUE)
    good_rs <- is.finite(rs) & rs > 0
    if (any(good_rs)) P[good_rs, ] <- P[good_rs, , drop = FALSE] / rs[good_rs]
    P <- pmin(P, 1 - eps)
    P <- pmax(P, eps)

    if (is.factor(y) || is.ordered(y) || is.character(y) || is.logical(y)) {
      yy <- as.character(y)
      levs <- colnames(P)
      if (is.null(levs)) levs <- if (is.factor(y) || is.ordered(y)) levels(y) else sort(unique(yy))
      if (ncol(P) != length(levs)) return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
      colnames(P) <- levs
      idx <- match(yy, levs)
      ok <- is.finite(idx) & seq_along(idx) <= nrow(P) & stats::complete.cases(P)
      if (!any(ok)) return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
      Y <- matrix(0, nrow(P), ncol(P), dimnames = list(NULL, levs))
      Y[cbind(seq_len(nrow(P))[ok], idx[ok])] <- 1
      err <- P[ok, , drop = FALSE] - Y[ok, , drop = FALSE]
      ptrue <- P[cbind(seq_len(nrow(P))[ok], idx[ok])]
      cls <- levs[max.col(P[ok, , drop = FALSE], ties.method = "first")]
      return(c(
        RMSE = sqrt(mean(err^2, na.rm = TRUE)),
        MAE = mean(abs(err), na.rm = TRUE),
        log_loss = -mean(log(ptrue), na.rm = TRUE),
        Brier = mean(rowSums(err^2), na.rm = TRUE),
        accuracy = mean(cls == yy[ok], na.rm = TRUE)
      ))
    }

    if (is.matrix(y) || is.data.frame(y)) {
      Yraw <- as.matrix(y)
      storage.mode(Yraw) <- "double"
      if (nrow(Yraw) != nrow(P) || ncol(Yraw) != ncol(P)) {
        return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
      }
      totals <- rowSums(Yraw, na.rm = TRUE)
      ok <- stats::complete.cases(Yraw, P) & is.finite(totals) & totals > 0
      if (!any(ok)) return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
      Yprop <- Yraw[ok, , drop = FALSE] / totals[ok]
      PP <- P[ok, , drop = FALSE]
      err <- PP - Yprop
      # Weighted multiclass cross-entropy for count matrices; for compositions
      # (row totals = 1), this reduces to ordinary compositional cross-entropy.
      ll_num <- -sum(Yraw[ok, , drop = FALSE] * log(PP), na.rm = TRUE)
      ll_den <- sum(Yraw[ok, , drop = FALSE], na.rm = TRUE)
      return(c(
        RMSE = sqrt(mean(err^2, na.rm = TRUE)),
        MAE = mean(abs(err), na.rm = TRUE),
        log_loss = ll_num / ll_den,
        Brier = mean(rowSums(err^2), na.rm = TRUE),
        accuracy = NA_real_
      ))
    }
  }

  y_num <- suppressWarnings(as.numeric(y))
  pred_num <- suppressWarnings(as.numeric(pred))
  ok <- is.finite(y_num) & is.finite(pred_num)
  y_num <- y_num[ok]; pred_num <- pred_num[ok]
  if (!length(y_num)) return(c(RMSE = NA_real_, MAE = NA_real_, log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_))
  out <- c(RMSE = sqrt(mean((y_num - pred_num)^2)), MAE = mean(abs(y_num - pred_num)),
           log_loss = NA_real_, Brier = NA_real_, accuracy = NA_real_)
  if (all(y_num %in% c(0, 1))) {
    pp <- pmin(1 - eps, pmax(eps, pred_num))
    out["log_loss"] <- -mean(y_num * log(pp) + (1 - y_num) * log(1 - pp))
    out["Brier"] <- mean((y_num - pp)^2)
    out["accuracy"] <- mean((pp >= 0.5) == y_num)
  }
  out
}

#' Design-aware cross-validation
#' @export
agri_cv <- function(object, v = 5L, unit = NULL,
                    scheme = c("grouped_kfold", "leave_one_environment_out"),
                    seed = 123, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  # Fold assignment draws under a private seed; the caller's RNG is restored.
  .with_seed(seed, .agri_cv_impl(object, v = v, unit = unit, scheme = scheme,
                                 seed = seed, ...))
}

.agri_cv_impl <- function(object, v, unit, scheme, seed, ...) {
  scheme <- match.arg(scheme, c("grouped_kfold", "leave_one_environment_out"))
  data <- object$data
  ynames <- object$response$name
  if (!length(ynames) || !all(ynames %in% names(data))) {
    .agri_abort("Cross-validation requires response column(s) recorded in the agri_response object.")
  }
  # Grouped binomial (either spelling): fold predictions are
  # probabilities, so the observed fold value must be the proportion
  # s/n with the fold denominators carried alongside -- comparing the
  # success count with a probability was the scale-mixing defect.
  grouped <- .grouped_binomial_spec(object)
  if (!is.null(grouped))
    .assert_columns(data, c(grouped$success, grouped$failure,
                            grouped$denominator), "cross-validation")

  if (scheme == "leave_one_environment_out") {
    env <- object$design$roles$environment %||% NULL
    if (is.null(env)) .agri_abort("leave_one_environment_out requires a multi-environment design with an environment column.")
    if (identical(object$design$options$environment_effect %||% "fixed", "fixed")) {
      .agri_abort(paste0(
        "leave_one_environment_out cannot extrapolate a fixed environment effect to an unseen environment. ",
        "Declare environment_effect = 'random' when scientific inference targets new environments, or use grouped_kfold within observed environments."
      ))
    }
    groups <- data[[env]]
    folds <- lapply(unique(groups), function(g) which(groups == g))
    names(folds) <- as.character(unique(groups))
  } else {
    unit <- .bootstrap_unit(object, unit)
    if (is.null(unit)) .agri_abort("Grouped k-fold CV requires an explicit unit or a design with an experimental-unit/block identifier.")
    .assert_columns(data, unit, "cross-validation")
    ids <- unique(data[[unit]])
    fold_id <- sample(rep(seq_len(min(v, length(ids))), length.out = length(ids)))
    folds <- lapply(seq_len(max(fold_id)), function(k) which(data[[unit]] %in% ids[fold_id == k]))
  }

  metric_names <- c("RMSE", "MAE", "log_loss", "Brier", "accuracy", "CRPS")
  rows <- vector("list", length(folds))
  preds <- vector("list", length(folds))
  for (k in seq_along(folds)) {
    test_idx <- folds[[k]]
    train <- data[-test_idx, , drop = FALSE]
    test <- data[test_idx, , drop = FALSE]
    fm <- try(agri_refit(object, data = train), silent = TRUE)
    if (inherits(fm, "try-error") || !.model_admissible(fm)) {
      row <- as.list(c(fold = k, n_test = nrow(test), success = FALSE, stats::setNames(rep(NA_real_, length(metric_names)), metric_names)))
      row$crps_note <- "fold fit failed"
      rows[[k]] <- as.data.frame(row, stringsAsFactors = FALSE)
      next
    }
    pred_type <- if (fm$engine %in% c("glmmTMB", "lme4")) "marginal" else if (fm$engine == "GLMMadaptive" && !.glmmadaptive_extra_zero(fm)) "marginal" else "response"
    pr <- if (fm$engine %in% c("glmmTMB", "lme4"))
      try(agri_predict(fm, newdata = test, type = pred_type, allow.new.levels = TRUE), silent = TRUE) else
      try(agri_predict(fm, newdata = test, type = pred_type), silent = TRUE)
    if (inherits(pr, "try-error")) {
      row <- as.list(c(fold = k, n_test = nrow(test), success = FALSE, stats::setNames(rep(NA_real_, length(metric_names)), metric_names)))
      row$crps_note <- "fold prediction failed"
      rows[[k]] <- as.data.frame(row, stringsAsFactors = FALSE)
      next
    }
    if (!is.null(grouped)) {
      trials <- .grouped_binomial_trials(test, grouped)
      yy <- as.numeric(test[[grouped$success]]) / trials
      names(yy) <- rownames(test)
    } else {
      trials <- NULL
      yy <- .cv_observed(test, object$response)
    }
    met <- .cv_metric(yy, pr, object$family, trials = trials)
    cr <- .cv_crps(fm, yy, pr, trials = trials)
    met <- c(met, CRPS = cr$crps)
    attr(met, "crps_note") <- cr$note
    row <- data.frame(fold = k, n_test = nrow(test), success = TRUE, stringsAsFactors = FALSE)
    for (mn in metric_names) row[[mn]] <- unname(met[mn])
    row$crps_note <- attr(met, "crps_note") %||% ""
    rows[[k]] <- row
    preds[[k]] <- if (!is.null(grouped))
      list(index = test_idx, observed = yy, predicted = pr,
           denominator = trials) else
      list(index = test_idx, observed = yy, predicted = pr)
  }
  tab <- do.call(rbind, rows)
  for (mn in metric_names) tab[[mn]] <- as.numeric(tab[[mn]])
  tab$fold <- as.integer(tab$fold); tab$n_test <- as.integer(tab$n_test); tab$success <- as.logical(tab$success)
  metric_note <- if (!is.null(grouped)) paste0(
    "Grouped binomial: observed = successes/trials (proportion s/n) and ",
    "predictions are probabilities; RMSE/MAE/Brier on the proportion ",
    "scale, log_loss trial-weighted per Bernoulli trial, accuracy ",
    "majority-class (observed proportion >= 0.5 vs predicted p >= 0.5); ",
    if (identical(object$family, "binomial"))
      "CRPS is the binomial plug-in predictive on the proportion scale (support k/n, fold denominators)."
    else
      "CRPS is NA with the reason declared per fold (no binomial plug-in substitute for this family).") else ""
  structure(list(table = tab,
                 summary = colMeans(tab[metric_names], na.rm = TRUE),
                 predictions = preds, scheme = scheme, unit = unit, seed = seed,
                 observed_scale = if (!is.null(grouped))
                   "proportion (successes/trials)" else "response",
                 metric_note = metric_note,
                 model = object), class = "agri_cv")
}

#' Simulation-based power for a fitted model term
#' @export
agri_power <- function(object, term, nsim = 500L, alpha = 0.05, seed = 123, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  .require_admissible(object, "agri_power")
  # Simulation runs under a private seed; the caller's RNG state is restored.
  .with_seed(seed, .agri_power_impl(object, term = term, nsim = nsim,
                                    alpha = alpha, seed = seed, ...))
}

# Normalise agri_simulate() output to a list of nsim draws. Scalar
# responses arrive as one vector column per simulation; a grouped
# binomial arrives as one two-column success/failure matrix per
# simulation (printed flattened as sim_i.s / sim_i.V2 or sim_i.f), and
# some backends flatten that to 2 * nsim paired columns
# (sim_1.s, sim_1.V2, sim_2.s, ...). Pairing the flat columns in order
# and keeping matrix columns intact are both handled here; the caller
# validates the success/failure content against the denominators.
.power_sim_draws <- function(sims, nsim) {
  if (is.data.frame(sims)) {
    flat <- ncol(sims) == 2L * nsim &&
      !any(vapply(sims, is.matrix, logical(1))) &&
      all(vapply(sims, is.numeric, logical(1)))
    if (flat)
      return(lapply(seq_len(nsim), function(i)
        as.matrix(sims[, c(2L * i - 1L, 2L * i), drop = FALSE])))
    return(as.list(sims))
  }
  if (is.matrix(sims)) {
    if (ncol(sims) == nsim)
      return(lapply(seq_len(nsim), function(i) sims[, i]))
    if (ncol(sims) == 2L * nsim)
      return(lapply(seq_len(nsim), function(i)
        sims[, c(2L * i - 1L, 2L * i), drop = FALSE]))
    return(list(sims))
  }
  if (is.list(sims)) return(sims)
  list(sims)
}

# Simulated successes for one grouped-binomial draw, or NULL when the
# draw does not carry them unambiguously: a two-column integer
# success/failure matrix whose row sums are the original denominators,
# or a bare integer success vector within [0, trials]. Proportions are
# never guessed to be successes (same contract as the parametric
# bootstrap), so a malformed draw fails that replicate explicitly
# instead of being stuffed into the success column as a matrix.
.grouped_sim_successes <- function(draw, trials) {
  valid_counts <- function(s)
    is.numeric(s) && length(s) == length(trials) && all(is.finite(s)) &&
      all(s >= 0) && all(s == round(s))
  if (is.data.frame(draw)) draw <- as.matrix(draw)
  if (is.matrix(draw)) {
    if (ncol(draw) == 1L) {
      draw <- draw[, 1L]
    } else {
      if (nrow(draw) != length(trials) || ncol(draw) != 2L ||
          !is.numeric(draw)) return(NULL)
      s <- as.numeric(draw[, 1L]); f <- as.numeric(draw[, 2L])
      if (!valid_counts(s) || !valid_counts(f) ||
          any(s + f != trials)) return(NULL)
      return(s)
    }
  }
  if (is.numeric(draw) && is.null(dim(draw)) && valid_counts(draw) &&
      all(draw <= trials))
    return(as.numeric(draw))
  NULL
}

.agri_power_impl <- function(object, term, nsim, alpha, seed, ...) {
  grouped <- .grouped_binomial_spec(object)
  yname <- object$response$name
  if (is.null(grouped) && length(yname) != 1L)
    .agri_abort("Power simulation currently requires a single response column or a grouped-binomial cbind(s, n - s) / cbind(s, f) response.")
  if (!is.null(grouped)) {
    .assert_columns(object$data, c(grouped$success, grouped$failure,
                                   grouped$denominator), "power simulation")
  } else if (!yname %in% names(object$data)) {
    .agri_abort("Power simulation currently requires a single response column.")
  }
  trials <- if (!is.null(grouped))
    .grouped_binomial_trials(object$data, grouped) else NULL
  sims <- .power_sim_draws(agri_simulate(object, nsim = nsim, seed = seed),
                           nsim)
  if (length(sims) != nsim)
    .agri_abort(sprintf("Simulation returned %d replicates for nsim = %d; power is not computed from a mismatched simulation.",
                        length(sims), nsim))
  detected <- rep(NA, nsim)
  estimates <- rep(NA_real_, nsim)
  for (i in seq_len(nsim)) {
    bd <- object$data
    if (!is.null(grouped)) {
      # Consume the simulated successes (and rebuild failures from the
      # fixed denominators) instead of assigning the whole
      # success/failure matrix to the success column, which made every
      # refit fail and power NaN with zero successful replicates.
      s <- .grouped_sim_successes(sims[[i]], trials)
      if (is.null(s)) next
      bd[[grouped$success]] <- s
      if (!is.null(grouped$failure)) bd[[grouped$failure]] <- trials - s
    } else {
      draw <- sims[[i]]
      if (is.matrix(draw) && ncol(draw) == 1L) draw <- draw[, 1L]
      if (!is.numeric(draw) || !is.null(dim(draw)) ||
          length(draw) != nrow(bd)) next
      bd[[yname]] <- draw
    }
    fm <- try(agri_refit(object, data = bd), silent = TRUE)
    if (inherits(fm, "try-error")) next
    cf <- .agri_coef_table(fm)
    if (is.null(cf) || is.null(dim(cf))) next
    rn <- rownames(cf)
    hit <- grep(term, rn, fixed = TRUE)
    if (!length(hit)) next
    h <- hit[1L]
    estimates[i] <- cf[h, 1L]
    pcol <- grep("Pr\\(", colnames(cf), value = FALSE)
    if (length(pcol)) detected[i] <- cf[h, pcol[1L]] < alpha
  }
  structure(list(power = mean(detected, na.rm = TRUE), alpha = alpha,
                 nsim = nsim, successful = sum(!is.na(detected)), term = term,
                 estimates = estimates, seed = seed, model = object),
            class = "agri_power")
}
