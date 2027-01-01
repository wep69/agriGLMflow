# Bootstrap only from a verified sampling plan. CV retains its separate legacy
# grouping helper; a validation fold is not a bootstrap sampling unit.
.bootstrap_plan <- function(object, type, unit = NULL) {
  d <- object$design
  data <- object$data
  if (!object$engine %in% c("stats", "lme4", "glmmTMB"))
    .agri_abort("Bootstrap adapter not yet available for this engine; no fallback is used.")
  if (length(object$response$name) != 1L || !is.numeric(data[[object$response$name]]))
    .agri_abort("This bootstrap adapter requires a scalar numeric response.")
  if (any(c("weights", "offset", "subset", "na.action") %in% names(object$engine_args)))
    .agri_abort("Bootstrap with row-dependent engine arguments or custom missing-data handling is not yet supported.")
  if (length(object$engine_args$start) || length(object$engine_args$map))
    .agri_abort("Bootstrap with custom start or parameter mapping is not yet supported.")
  mf <- stats::model.frame(object$engine_fit)
  if (nrow(mf) != nrow(data) || !identical(rownames(mf), rownames(data)))
    .agri_abort("Bootstrap requires fitted rows aligned with the original design; resolve missing observations explicitly.")
  vars <- unique(c(all.vars(object$formula), all.vars(object$ziformula),
                   all.vars(object$dispformula), d$columns))
  if (!all(vars %in% names(data)) || anyNA(data[vars]))
    .agri_abort("Bootstrap requires complete, explicitly stored model and design variables.")
  if (type == "parametric") {
    if (!is.null(unit)) .agri_abort("unit is only applicable to cluster bootstrap.")
    if (grepl("^quasi", object$family)) .agri_abort("Quasi-families do not specify a parametric sampling distribution.")
    return(list(unit = NULL, mode = "fixed_design_parametric", n_units = NA_integer_, strata = NULL))
  }
  if (is.null(d)) .agri_abort("Cluster bootstrap requires an explicit experimental design.")
  if (!identical(object$formula[[3L]], agri_design_formula(d, object$response$name)[[3L]]) ||
      (!is.null(object$ziformula) && .check_random_syntax(object$ziformula)))
    .agri_abort("Cluster bootstrap requires the declared design formula and no additional random terms in zero inflation.")
  if (!is.null(unit) && (!is.character(unit) || length(unit) != 1L || is.na(unit)))
    .agri_abort("unit must be one declared sampling-unit column.")
  if (d$design %in% c("crd", "factorial") && !length(d$blocking) && !length(d$experimental_units)) {
    if (!is.null(unit)) .agri_abort("Unblocked CRD/factorial bootstrap samples rows within treatment cells; arbitrary unit overrides are not supported.")
    if (!length(d$treatment) || !all(vapply(data[d$treatment], function(x) is.factor(x) || is.character(x), logical(1))))
      .agri_abort("Stratified row bootstrap requires categorical treatment factors.")
    strata <- split(seq_len(nrow(data)), do.call(interaction, c(unname(lapply(data[d$treatment], function(x) as.integer(factor(x)))), list(drop = TRUE))))
    if (any(lengths(strata) < 2L)) .agri_abort("Each treatment cell needs at least two independent units for row bootstrap.")
    if (any(lengths(strata) < 5L)) .agri_warn("Few units in at least one treatment cell; cluster bootstrap uncertainty may be unreliable.")
    return(list(unit = NULL, mode = "stratified_independent_rows", n_units = nrow(data), strata = strata))
  }
  if (d$design %in% c("rcbd", "factorial", "split_plot", "split_split", "strip_plot") &&
      length(d$blocking) == 1L && identical(d$options$block_effect, "random")) {
    top <- d$blocking[[1L]]
  } else {
    .agri_abort("Cluster bootstrap is not enabled for fixed blocks, crossed or repeated structures; consider a compatible parametric bootstrap.")
  }
  if (!is.null(unit) && !identical(unit, top))
    .agri_abort("Resample the highest independent block, not a nested plot or subplot.")
  if (top %in% c(all.vars(object$ziformula), all.vars(object$dispformula)))
    .agri_abort("Cluster relabelling cannot preserve block-specific zero or dispersion predictors.")
  groups <- split(seq_len(nrow(data)), as.character(data[[top]]))
  if (length(groups) < 2L) .agri_abort("At least two independent blocks are required.")
  if (length(groups) < 10L) .agri_warn("Fewer than ten independent blocks; cluster bootstrap may be unreliable. Consider parametric sensitivity analysis.")
  list(unit = top, mode = "whole_random_blocks", n_units = length(groups), strata = groups)
}

.bootstrap_sample <- function(data, plan) {
  if (plan$mode == "stratified_independent_rows") {
    idx <- unlist(lapply(plan$strata, function(i) i[sample.int(length(i), length(i), replace = TRUE)]), use.names = FALSE)
    return(data[idx, , drop = FALSE])
  }
  groups <- plan$strata
  selected <- sample.int(length(groups), length(groups), replace = TRUE)
  chunks <- lapply(seq_along(selected), function(j) {
    z <- data[groups[[selected[j]]], , drop = FALSE]
    z[[plan$unit]] <- rep(paste0(".boot_cluster_", j), nrow(z))
    z
  })
  bd <- do.call(rbind, chunks)
  bd[[plan$unit]] <- factor(bd[[plan$unit]])
  bd
}

.bootstrap_response <- function(object, draw) {
  data <- object$data
  n <- nrow(data)
  denom <- object$response$denominator
  if (length(denom)) {
    trials <- data[[denom]]
    # Matrix output from native grouped-binomial simulation is success/failure.
    # Never guess whether a vector contains successes or proportions.
    if (!is.matrix(draw) || !is.numeric(draw) || !identical(dim(draw), c(n, 2L)) ||
        any(!is.finite(draw)) || any(draw < 0) || any(draw != round(draw)) ||
        any(rowSums(draw) != trials))
      .agri_abort("Grouped-binomial simulation must return integer success/failure pairs with the original denominators.")
    y <- draw[, 1L]
  } else {
    if (!is.numeric(draw) || !is.null(dim(draw)) || length(draw) != n || any(!is.finite(draw)))
      .agri_abort("Simulated response does not match the original scalar response rows.")
    y <- draw
  }
  data[[object$response$name]] <- y
  data
}

.bootstrap_stat <- function(object, statistic, reference, prediction_type) {
  z <- if (statistic == "coef") .bootstrap_coef(object) else
    agri_predict(object, newdata = reference, type = prediction_type)
  if (!is.numeric(z) || !length(z) || any(!is.finite(z)))
    .agri_abort("Bootstrap statistic is missing, nonnumeric or nonfinite.")
  if (statistic == "coef" && (is.null(names(z)) || anyDuplicated(names(z))))
    .agri_abort("Bootstrap coefficients need unique names.")
  if (statistic == "prediction" && (!is.null(dim(z)) || length(z) != nrow(reference)))
    .agri_abort("This bootstrap adapter requires one scalar prediction per fixed reference row.")
  z
}

.bootstrap_one <- function(b, object, plan, statistic, reference, prediction_type, target, seeds) {
  warnings <- character()
  stage <- "resample"
  out <- tryCatch(withCallingHandlers(.with_seed(seeds[b], {
    if (identical(plan$mode, "wild_cluster")) {
      stage <- "statistic"
      z <- .wild_cluster_stat(object, plan, statistic, reference)
      if (!is.numeric(z) || any(!is.finite(z)) ||
          !identical(names(z), names(target)) || length(z) != length(target))
        .agri_abort("Wild replicate statistic does not match the original target identities.")
      return(list(value = z, status = "ok", reason = "", warnings = ""))
    }
    bd <- if (plan$mode == "fixed_design_parametric") {
      if (statistic == "extended") {
        z <- object$data
        z[[object$response$name]] <- .bootstrap_extended_draw(object)
        z
      } else {
      sim <- if (object$engine == "lme4") stats::simulate(object$engine_fit, nsim = 1L, re.form = NA) else
        stats::simulate(object$engine_fit, nsim = 1L)
      .bootstrap_response(object, sim[[1L]])
      }
    } else .bootstrap_sample(object$data, plan)
    stage <- "refit"
    bm <- agri_refit(object, data = bd)
    warnings <- unique(c(warnings, bm$warnings))
    if (statistic == "extended") {
      .bootstrap_extended_rows(bm)
      aligned <- identical(bm$data, bd)
      if (.vgam_category_family(object)) aligned <- aligned && identical(.vgam_category_schema(bm)$labels, .vgam_category_schema(object)$labels)
    } else {
      mf <- stats::model.frame(bm$engine_fit)
      aligned <- nrow(mf) == nrow(bd) && identical(rownames(mf), rownames(bd))
    }
    if (!identical(bm$engine, object$engine) || !identical(bm$family, object$family) || !aligned)
      .agri_abort("Refit changed the engine, family or resampled row alignment.")
    stage <- "admissibility"
    if (!.model_admissible(bm)) .agri_abort("Replicate model is numerically inadmissible.")
    stage <- "statistic"
    z <- if (statistic == "inference") {
      ans <- .bootstrap_inference_stat(bm, prediction_type)
      if (!identical(ans$key, prediction_type$key)) .agri_abort("Replicate inference identities changed.")
      ans$value
    } else if (statistic == "extended") .bootstrap_extended_stat(bm, reference, prediction_type) else .bootstrap_stat(bm, statistic, reference, prediction_type)
    if (!is.numeric(z) || any(!is.finite(z))) .agri_abort("Replicate statistic contains nonfinite or nonnumeric values.")
    if (!identical(names(z), names(target)) || !identical(dim(z), dim(target)) || length(z) != length(target))
      .agri_abort("Replicate statistic does not match the original target identities.")
    list(value = z, status = "ok", reason = "")
  }), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) list(value = NULL, status = stage, reason = conditionMessage(e)))
  out$warnings <- paste(unique(warnings), collapse = " | ")
  out
}
