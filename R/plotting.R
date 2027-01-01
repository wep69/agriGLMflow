.legacy_finish <- function(p, alt, spec, caption = NULL) {
  p <- p + agri_theme()
  if (!is.null(caption)) p <- p + ggplot2::labs(caption = caption)
  .agri_finish_plot(p, alt, spec, "legacy")
}
.gg_required <- function() .require_pkg("ggplot2", "agriGLMflow graphics")

#' Plot raw agricultural data
#' @export
agri_plot_data <- function(data, response, treatment = NULL,
                           type = c("auto", "points", "boxplot", "violin", "count", "time"),
                           time = NULL, group = NULL, palette = "okabe_ito", colour = NULL,
                           language = c("en", "pt"), ...) {
  language <- match.arg(language); pt <- language == "pt"
  .gg_required()
  type <- match.arg(type)
  response <- as.character(response)[1L]
  .assert_columns(data, c(response, treatment, time, group), "plot data")
  y <- data[[response]]
  if (type == "auto") {
    type <- if (.is_count_vector(y)) "count" else if (!is.null(treatment)) "boxplot" else "points"
  }
  if (type == "count") {
    spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
    return(.legacy_finish(ggplot2::ggplot(data, ggplot2::aes(x = .data[[response]])) +
             ggplot2::geom_bar(fill = spec$colours[1L], colour = "grey25") + ggplot2::labs(x = response, y = if (pt) "Frequ\u00eancia" else "Frequency"),
             sprintf("Observed counts of %s (descriptive). Colour: %s.", response, spec$choice), spec,
             if (pt) "Dados observados; descritivo, sem infer\u00eancia." else "Observed data; descriptive, no inference."))
  }
  if (type == "time") {
    if (is.null(time)) .agri_abort("Provide 'time' for type='time'.")
    ng <- if (is.null(group)) 1L else length(unique(data[[group]]))
    spec <- .agri_colour_spec(ng, palette = palette, colour = colour)
    aes <- if (is.null(group)) ggplot2::aes(x = .data[[time]], y = .data[[response]], group = 1)
      else ggplot2::aes(x = .data[[time]], y = .data[[response]], group = .data[[group]],
                        colour = .data[[group]], shape = .data[[group]], linetype = .data[[group]])
    p <- ggplot2::ggplot(data, aes) + ggplot2::geom_line(alpha = 0.7) + ggplot2::geom_point()
    if (is.null(group)) p <- p + ggplot2::geom_point(colour = spec$colours[1L])
    else p <- p + ggplot2::scale_colour_manual(values = spec$colours)
    return(.legacy_finish(p, sprintf("Observed %s over %s%s; series distinguished by colour, shape and linetype. Colour: %s.", response, time,
      if (is.null(group)) "" else paste0(" by ", group), spec$choice), spec,
      if (pt) "Dados observados; descritivo." else "Observed data; descriptive."))

  }
  if (is.null(treatment)) {
    spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
    return(.legacy_finish(ggplot2::ggplot(data, ggplot2::aes(x = seq_along(.data[[response]]), y = .data[[response]])) +
             ggplot2::geom_point(colour = spec$colours[1L]) + ggplot2::labs(x = if (pt) "Observa\u00e7\u00e3o" else "Observation", y = response),
             sprintf("Observed %s by observation order (descriptive). Colour: %s.", response, spec$choice), spec))
  }
  spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[treatment]], y = .data[[response]]))
  if (type == "violin") p <- p + ggplot2::geom_violin(trim = FALSE, fill = spec$colours[1L], alpha = 0.25)
  if (type == "boxplot") p <- p + ggplot2::geom_boxplot(outlier.shape = NA, fill = spec$colours[1L], alpha = 0.25)
  .legacy_finish(p + ggplot2::geom_jitter(width = 0.08, height = 0, alpha = 0.65, colour = "grey35") + ggplot2::labs(x = treatment, y = response),
    sprintf("Observed %s by %s (%s with jittered observations; descriptive, not adjusted means). Colour: %s.", response, treatment, type, spec$choice), spec,
    if (pt) "Observado, n\u00e3o ajustado; descritivo." else "Observed, not adjusted; descriptive.")
}

#' Plot observed versus fitted values
#' @export
agri_plot_fit <- function(object, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  y <- .response_vector(object)
  pr <- agri_predict(object, type = "response")
  if (is.matrix(pr) || is.data.frame(pr)) {
    .agri_abort("Observed-versus-fitted scatter is not a single-scale plot for multivariate/category-probability VGAM models; use type='means' or type='distribution'.")
  }
  d <- data.frame(observed = as.numeric(y), fitted = as.numeric(pr))
  .legacy_finish(ggplot2::ggplot(d, ggplot2::aes(x = fitted, y = observed)) +
    ggplot2::geom_point(colour = spec$colours[1L], alpha = 0.75) + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
    ggplot2::labs(x = if (language == "pt") "Ajustado" else "Fitted", y = if (language == "pt") "Observado" else "Observed"),
    sprintf("Observed against fitted values (%s, %s); dashed line is identity. Colour: %s.", object$engine, object$family, spec$choice), spec,
    if (language == "pt") "Descritivo; n\u00e3o seleciona modelos." else "Descriptive; no model selection.")
}

#' Plot diagnostic panels
#' @export
agri_plot_diagnostics <- function(object, panel = c("residual_fitted", "qq", "rootogram", "zero", "calibration", "dharma_qq", "dharma_fitted", "worm", "distribution_parameter"), ..., language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  panel <- match.arg(panel)
  language <- match.arg(language)
  if (panel %in% c("dharma_qq", "dharma_fitted")) {
    dg <- agri_diagnose(object, simulate = TRUE, ...)
    return(agri_plot_dharma(dg, panel = if (panel == "dharma_qq") "qq" else "fitted", language = language, palette = palette, colour = colour))
  }
  if (panel %in% c("worm", "distribution_parameter")) {
    dg <- agri_diagnose(object, ...)
    g <- dg$GAMLSS
    if (is.null(g$worm) || !identical(g$status, "available"))
      .agri_abort("Finite, supported distributional quantile residuals are required.")
    if (panel == "worm") return(ggplot2::ggplot(g$worm, ggplot2::aes(expected, residual)) +
      ggplot2::geom_point(colour = spec$colours[1L]) + ggplot2::geom_hline(yintercept = 0, linetype = 2) +
      ggplot2::labs(caption = "Exploratory diagnostic; no family selection.", x = if (language == "pt") "Quantil normal te\u00f3rico" else "Theoretical normal quantile", y = if (language == "pt") "Quantil observado menos te\u00f3rico" else "Observed minus theoretical quantile") + agri_theme())
    return(ggplot2::ggplot(g$by_parameter, ggplot2::aes(fitted, residual)) +
      ggplot2::geom_point() + ggplot2::geom_hline(yintercept = 0, linetype = 2) +
      ggplot2::facet_wrap(~parameter, scales = "free_x") +
      ggplot2::labs(x = if (language == "pt") "Par\u00e2metro distribucional ajustado" else "Fitted distribution parameter", y = if (language == "pt") "Res\u00edduo quant\u00edlico normalizado" else "Normalized quantile residual") + agri_theme())
  }
  dg <- agri_diagnose(object)
  r <- dg$residuals$pearson
  if (panel == "residual_fitted") {
    f <- try(as.numeric(agri_predict(object, type = "response")), silent = TRUE)
    if (inherits(f, "try-error") || !length(r) || length(f) != length(r)) .agri_abort("Residual-versus-fitted plot is unavailable for this model.")
    d <- data.frame(fitted = f, residual = r)
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(fitted, residual)) + ggplot2::geom_point(colour = spec$colours[1L], alpha = 0.75) +
             ggplot2::geom_hline(yintercept = 0, linetype = 2) +
             ggplot2::labs(x = "Fitted", y = "Pearson residual"),
             sprintf("Pearson residuals against fitted values (n = %d, %s/%s); exploratory. Colour: %s.", nrow(d), object$engine, object$family, spec$choice), spec,
             "Exploratory diagnostic; no family selection."))
  }
  if (panel == "qq") {
    if (object$engine %in% c("gamlss", "gamlss2")) r <- dg$GAMLSS$randomized_quantile_residuals
    if (!length(r) || any(!is.finite(r))) .agri_abort("Residuals unavailable for QQ plot.")
    d <- data.frame(residual = r)
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(sample = residual)) +
             ggplot2::stat_qq(colour = spec$colours[1L]) + ggplot2::stat_qq_line() + ggplot2::labs(x = "Theoretical quantile", y = "Residual quantile"),
             sprintf("Residual QQ plot (n = %d); exploratory. Colour: %s.", nrow(d), spec$choice), spec,
             "Exploratory diagnostic; no family selection."))
  }
  y <- .response_vector(object)
  if (panel == "zero") {
    if (!is.numeric(y)) .agri_abort("Zero diagnostic plot requires a numeric response.")
    sims <- try(agri_simulate(object, nsim = 250L, seed = 123), silent = TRUE)
    expected_zero <- NA_real_
    if (!inherits(sims, "try-error")) expected_zero <- mean(as.matrix(sims) == 0, na.rm = TRUE)
    if (!is.finite(expected_zero) && object$family == "poisson") expected_zero <- mean(exp(-as.numeric(agri_predict(object))), na.rm = TRUE)
    d <- data.frame(component = c("Observed zeros", "Model-expected zeros"),
                    fraction = c(dg$zeros$observed_fraction, expected_zero))
    d$label <- formatC(d$fraction, digits = 3, format = "f")
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(component, fraction)) + ggplot2::geom_col(fill = spec$colours[1L], alpha = 0.75, colour = "grey25") +
             ggplot2::geom_text(ggplot2::aes(label = label), vjust = -0.4) +
             ggplot2::labs(x = NULL, y = "Zero fraction"),
             sprintf("Observed zero fraction %.3f against model-expected %.3f (250 simulations, seed 123, where simulation was used). Colour: %s.", d$fraction[1L], d$fraction[2L], spec$choice), spec,
             "Zero diagnostic; simulations (where used): 250 replicates, seed 123."))
  }
  if (panel == "rootogram") {
    if (!.is_count_vector(y)) .agri_abort("Rootogram is intended for count responses.")
    sims <- try(agri_simulate(object, nsim = 250L, seed = 123), silent = TRUE)
    ymax <- max(y, na.rm = TRUE)
    if (!inherits(sims, "try-error")) {
      sm <- as.matrix(sims); ymax <- max(ymax, sm, na.rm = TRUE)
      support <- 0:ceiling(ymax)
      expected <- vapply(support, function(k) mean(colSums(sm == k, na.rm = TRUE)), numeric(1))
    } else if (object$family == "poisson") {
      mu <- as.numeric(agri_predict(object, type = "response")); support <- 0:ceiling(ymax)
      expected <- vapply(support, function(k) sum(stats::dpois(k, lambda = mu)), numeric(1))
    } else {
      .agri_abort("A fitted-frequency rootogram requires simulation support for this family/backend.")
    }
    observed <- vapply(support, function(k) sum(y == k, na.rm = TRUE), numeric(1))
    d <- data.frame(count = support, observed = observed, expected = expected,
                    root_difference = sqrt(observed) - sqrt(pmax(expected, 0)))
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(count, root_difference)) + ggplot2::geom_col(fill = spec$colours[1L], alpha = 0.75, colour = "grey25") +
             ggplot2::geom_hline(yintercept = 0, linetype = 2) +
             ggplot2::labs(y = "sqrt(Observed) - sqrt(Expected)", x = "Count"),
             sprintf("Rootogram: square-root observed minus expected frequencies by count (250 simulations, seed 123, where simulation was used). Colour: %s.", spec$choice), spec,
             "Rootogram; simulations (where used): 250 replicates, seed 123. Exploratory."))
  }
  if (panel == "calibration") {
    pr <- agri_predict(object, type = "response")
    if (is.matrix(pr)) {
      cats <- colnames(pr) %||% as.character(seq_len(ncol(pr)))
      predicted <- colMeans(pr, na.rm = TRUE)
      observed <- rep(NA_real_, length(cats))
      if (is.factor(y)) observed <- as.numeric(prop.table(table(factor(y, levels = cats))))
      if (is.matrix(y) && ncol(y) == length(cats)) {
        if (all(abs(rowSums(y, na.rm = TRUE) - 1) < 1e-7, na.rm = TRUE)) observed <- colMeans(y, na.rm = TRUE)
        else observed <- colSums(y, na.rm = TRUE) / sum(y, na.rm = TRUE)
      }
      d <- rbind(data.frame(category = cats, source = "Predicted", probability = predicted),
                 data.frame(category = cats, source = "Observed", probability = observed))
      cspec <- .agri_colour_spec(2L, palette = palette, colour = colour)
      d$label <- formatC(d$probability, digits = 3, format = "f")
      return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(category, probability, fill = source)) +
               ggplot2::geom_col(position = "dodge", colour = "grey25") +
               ggplot2::geom_text(ggplot2::aes(label = label), position = ggplot2::position_dodge(width = 0.9), vjust = -0.4, size = 3) +
               ggplot2::scale_fill_manual(values = cspec$colours) +
               ggplot2::labs(x = "Outcome", y = "Probability", fill = NULL),
               sprintf("Observed against predicted category probabilities; values printed on bars, not colour alone. Colour: %s.", cspec$choice), cspec,
               "Calibration diagnostic; exploratory."))
    }
    d <- data.frame(predicted = as.numeric(pr), observed = as.numeric(y))
    d$bin <- cut(d$predicted, breaks = unique(stats::quantile(d$predicted, probs = seq(0, 1, 0.1), na.rm = TRUE)), include.lowest = TRUE)
    cal <- stats::aggregate(cbind(predicted, observed) ~ bin, d, mean)
    return(.legacy_finish(ggplot2::ggplot(cal, ggplot2::aes(predicted, observed)) + ggplot2::geom_point(colour = spec$colours[1L], size = 2.5) +
             ggplot2::geom_line(colour = spec$colours[1L]) + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
             ggplot2::labs(x = "Predicted (decile mean)", y = "Observed (decile mean)"),
             sprintf("Calibration by predicted-value deciles (%d bins); dashed line is identity. Colour: %s.", nrow(cal), spec$choice), spec,
             "Calibration diagnostic; exploratory."))
  }
}

# Normalize a `specs` argument for plotting to the grouping variable names.
# Both documented forms are accepted: a character vector ("trt" or
# c("A", "B")) and a formula (~ trt, ~ A * B, ~ A | B, pairwise ~ trt).
# The original `specs` is still passed unchanged to agri_means(); this helper
# only identifies which table columns form the plotted grouping, so a formula
# is never interpolated into sprintf()/aes() as a language object. Several
# variables are plotted as their declared interaction (see
# .plot_group_column()); anything else is a clear error, never a silent
# truncation to the first variable (.spec_var() alone would do that).
.plot_specs_vars <- function(specs) {
  if (is.null(specs)) return(NULL)
  if (inherits(specs, "formula")) {
    if (length(specs) == 3L) {
      lhs <- specs[[2L]]
      methods <- c("pairwise", "dunnett", "trt.vs.ctrl", "trt.vs.ctrlk", "eff",
                   "consec", "mean_chg", "poly", "del.eff")
      if (!is.symbol(lhs) || !as.character(lhs) %in% methods)
        .agri_abort("Two-sided 'specs' formulas must name an emmeans method on the left (for example pairwise ~ treatment); use a one-sided formula such as specs = ~ treatment for means.")
    }
    rhs <- specs[[length(specs)]]
    check <- function(e) {
      if (is.symbol(e)) return(invisible(TRUE))
      if (is.call(e) && as.character(e[[1L]]) %in% c("+", "*", ":", "|", "(")) {
        for (a in as.list(e)[-1L]) check(a)
        return(invisible(TRUE))
      }
      .agri_abort("Unsupported 'specs' formula for plotting; supply grouping variables only, for example specs = ~ treatment or specs = ~ A * B.")
    }
    check(rhs)
    vars <- all.vars(rhs)
    if (!length(vars) || anyDuplicated(vars))
      .agri_abort("'specs' must name each grouping variable once, for example specs = ~ treatment.")
    # Single-variable formulas agree with the shared .spec_var() helper.
    if (length(specs) == 2L && length(vars) == 1L && !identical(.spec_var(specs), vars))
      .agri_abort("Could not identify the grouping variable in 'specs'.")
    return(vars)
  }
  if (is.character(specs)) {
    if (!length(specs) || anyNA(specs) || any(!nzchar(specs)) || anyDuplicated(specs))
      .agri_abort("'specs' must name each grouping variable once, for example specs = \"treatment\" or specs = c(\"A\", \"B\").")
    if (any(grepl("[~+*:|()[:space:]]", specs)))
      .agri_abort("Character 'specs' must be plain column names; use specs = c(\"A\", \"B\") or the formula specs = ~ A * B for several variables.")
    return(specs)
  }
  .agri_abort("'specs' must be a character vector of grouping columns or a formula such as specs = ~ treatment.")
}

# Add the plotted x column for one or several grouping variables. Several
# variables become an explicit interaction column whose levels keep the
# means-table order; the axis label declares the interaction ("A:B").
.plot_group_column <- function(d, vars) {
  missing_vars <- setdiff(vars, names(d))
  if (length(missing_vars))
    .agri_abort(sprintf("Grouping variable(s) %s are not columns of the means table (%s); provide 'specs' matching the recorded means.",
                        paste(missing_vars, collapse = ", "), paste(names(d), collapse = ", ")))
  label <- paste(vars, collapse = ":")
  if (length(vars) == 1L) return(list(data = d, x = vars, label = label))
  x <- ".agri_group"
  while (x %in% names(d)) x <- paste0(x, "_")
  vals <- do.call(paste, c(unname(d[vars]), sep = ":"))
  d[[x]] <- factor(vals, levels = unique(vals))
  list(data = d, x = x, label = label)
}

#' Plot estimated means or category probabilities
#'
#' Accepts either an \code{agri_model} (and computes the means) or an
#' \code{agri_posthoc} object returned by \code{agri_means()}, which already
#' carries both the table and the fitted model.
#' @export
agri_plot_means <- function(object, specs = NULL, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  vars <- .plot_specs_vars(specs)
  if (inherits(object, "agri_posthoc")) {
    ph <- object
    model <- ph$object
    if (is.null(model)) .agri_abort("The agri_posthoc object does not carry the fitted model.")
  } else {
    if (is.null(specs)) .agri_abort("Provide 'specs' (for example specs = ~ treatment) or pass an agri_posthoc object.")
    model <- object
    ph <- agri_means(model, specs = specs, ...)
  }
  d <- ph$table
  if (is.null(vars)) {
    # Recorded means: every factor/character column other than the VGAM
    # outcome is a grouping (stratum) column; several form the declared
    # interaction instead of silently plotting only the first.
    vars <- setdiff(names(d)[vapply(d, function(z) is.factor(z) || is.character(z), logical(1))], "outcome")
    if (!length(vars)) .agri_abort("Could not identify the grouping column; provide 'specs'.")
  }
  grp <- .plot_group_column(d, vars)
  d <- grp$data; xvar <- grp$x; xlabel <- grp$label
  interaction_note <- if (length(vars) > 1L)
    sprintf("Grouping is the declared interaction %s (one point per combination).", xlabel) else NULL
  if (model$engine == "VGAM") {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[xvar]], y = estimate)) + ggplot2::geom_point(colour = spec$colours[1L], shape = 18, size = 3)
    if (all(c("lower.CL", "upper.CL") %in% names(d)))
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[["lower.CL"]], ymax = .data[["upper.CL"]]), width = 0.12)
    if ("outcome" %in% names(d)) p <- p + ggplot2::facet_wrap(~ outcome)
    if (.vgam_category_family(model)) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
    return(.legacy_finish(p + ggplot2::labs(x = xlabel, y = if (identical(attr(d, "category_estimand"), "expected_component_share")) "Expected component share" else "Standardized predicted probability/response"),
      sprintf("Standardized category estimates by %s with recorded intervals where available.%s Colour: %s.", xlabel,
              if (is.null(interaction_note)) "" else paste0(" ", interaction_note), spec$choice), spec,
      paste(c(.graphics_caption(ph$inference, language, all(c("lower.CL", "upper.CL") %in% names(d))), interaction_note), collapse = "\n")))
  }
  est <- intersect(c("emmean", "response", "prob", "rate", "estimate"), names(d))[1L]
  lo <- intersect(c("lower.CL", "asymp.LCL", "lower"), names(d))[1L]
  hi <- intersect(c("upper.CL", "asymp.UCL", "upper"), names(d))[1L]
  if (is.na(est) || !length(est)) .agri_abort("Could not identify the estimated-mean column.")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[xvar]], y = .data[[est]]))
  # Observed points must live on the estimated scale. For grouped binomial
  # data (successes + denominator) the estimate is a probability, so the
  # observed value is the proportion s/n -- never the raw success count.
  observed <- NULL
  observed_note <- "observed responses"
  omitted_note <- NULL
  resp_name <- model$response$name
  denom <- model$response$denominator
  if (all(vars %in% names(model$data))) {
    if (length(resp_name) == 1L && length(denom) == 1L &&
        all(c(resp_name, denom) %in% names(model$data))) {
      s <- as.numeric(model$data[[resp_name]])
      n <- as.numeric(model$data[[denom]])
      if (any(!is.finite(s)) || any(!is.finite(n)) || any(n <= 0) || any(s < 0 | s > n))
        .agri_abort("Grouped-binomial observed proportions require finite successes with 0 <= s <= n and positive denominators.")
      observed <- s / n
      observed_note <- sprintf("observed proportions (%s/%s)", resp_name, denom)
    } else if (length(resp_name) == 2L && all(resp_name %in% names(model$data)) &&
               identical(model$family, "binomial")) {
      s <- as.numeric(model$data[[resp_name[1L]]])
      f <- as.numeric(model$data[[resp_name[2L]]])
      if (any(!is.finite(s)) || any(!is.finite(f)) || any(s < 0 | f < 0 | s + f <= 0))
        .agri_abort("Paired binomial observed proportions require finite nonnegative success/failure counts with positive totals.")
      observed <- s / (s + f)
      observed_note <- sprintf("observed proportions (%s/(%s+%s))", resp_name[1L], resp_name[1L], resp_name[2L])
    } else {
      yraw <- .response_vector(model)
      if (is.numeric(yraw) && is.null(dim(yraw))) observed <- as.numeric(yraw)
    }
    # A proportion cannot be overlaid on link-scale estimates.
    if (!is.null(observed) && grepl("^observed proportions", observed_note) &&
        !est %in% c("prob", "response", "estimate")) {
      observed <- NULL
      omitted_note <- "Observed proportions omitted: estimates are not on the probability scale."
    }
  }
  if (!is.null(observed) && length(observed) == nrow(model$data)) {
    if (length(vars) == 1L) {
      raw <- data.frame(group = model$data[[vars]], observed = observed)
      names(raw)[1L] <- xvar
    } else {
      vals <- do.call(paste, c(unname(model$data[vars]), sep = ":"))
      raw <- data.frame(group = factor(vals, levels = union(levels(d[[xvar]]), unique(vals))),
                        observed = observed)
      names(raw)[1L] <- xvar
    }
    p <- p + ggplot2::geom_jitter(data = raw, ggplot2::aes(x = .data[[xvar]], y = observed),
                                  inherit.aes = FALSE, width = 0.07, height = 0, alpha = 0.45, colour = "grey45", shape = 1, size = 1.6)
  }
  p <- p + ggplot2::geom_point(colour = spec$colours[1L], shape = 18, size = 3.2)
  if (!is.na(lo) && !is.na(hi)) p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[[lo]], ymax = .data[[hi]]), width = 0.08, colour = spec$colours[1L])
  .legacy_finish(p + ggplot2::labs(x = xlabel, y = sprintf("Estimated response (%s scale)", sub(";.*$", "", .inference_text(ph$inference$display_scale)))),
    sprintf("Estimated means by %s (filled diamonds) with recorded intervals; open grey circles are %s, not adjusted means.%s%s Display scale: %s. Colour: %s.",
            xlabel, observed_note,
            if (is.null(interaction_note)) "" else paste0(" ", interaction_note),
            if (is.null(omitted_note)) "" else paste0(" ", omitted_note),
            .inference_text(ph$inference$display_scale), spec$choice), spec,
    paste(c(.graphics_caption(ph$inference, language, !is.na(lo) && !is.na(hi)),
            sprintf("Diamonds: adjusted estimates. Open circles: %s.", observed_note),
            interaction_note, omitted_note), collapse = "\n"))
}

#' Plot model contrasts
#'
#' Accepts either an \code{agri_model} (and computes the contrasts) or an
#' \code{agri_posthoc} object returned by \code{agri_contrasts()}.
#' @export
agri_plot_contrasts <- function(object, specs = NULL, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  if (inherits(object, "agri_posthoc")) {
    ct <- object
  } else {
    if (is.null(specs)) .agri_abort("Provide 'specs' (for example specs = ~ treatment) or pass an agri_posthoc object.")
    ct <- agri_contrasts(object, specs = specs, ...)
  }
  d <- ct$table
  est <- intersect(c("estimate", "odds.ratio", "ratio"), names(d))[1L]
  if (is.na(est) || !length(est)) .agri_abort("Could not identify contrast estimate.")
  d$contrast <- factor(d$contrast, levels = rev(unique(d$contrast)))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[est]], y = contrast)) + ggplot2::geom_point(colour = spec$colours[1L], size = 2.5)
  lo <- intersect(c("lower.CL", "asymp.LCL", "lower"), names(d))[1L]
  hi <- intersect(c("upper.CL", "asymp.UCL", "upper"), names(d))[1L]
  if (!is.na(lo) && !is.na(hi)) p <- p + ggplot2::geom_errorbarh(ggplot2::aes(xmin = .data[[lo]], xmax = .data[[hi]]), height = 0.1, colour = spec$colours[1L])
  if ("outcome" %in% names(d)) p <- p + ggplot2::facet_wrap(~ outcome)
  if (est %in% c("ratio", "odds.ratio")) p <- p + ggplot2::scale_x_log10()
  .legacy_finish(p + ggplot2::geom_vline(xintercept = if (est %in% c("ratio", "odds.ratio")) 1 else 0, linetype = 2) +
    ggplot2::labs(x = if (est %in% c("ratio", "odds.ratio")) paste0(est, " (log axis)") else "Contrast estimate (recorded scale)", y = NULL),
    sprintf("Recorded contrasts (%s%s) with intervals as captioned. Colour: %s.", est, if (est %in% c("ratio", "odds.ratio")) ", log axis, null = 1" else ", null = 0", spec$choice), spec,
    .graphics_caption(ct$inference, language, !is.na(lo) && !is.na(hi)))
}

# Reference/held value for one prediction-grid column: first (reference)
# level for categorical variables, median for numeric covariates. The kind is
# returned so the caption/alt text can declare exactly what was held.
.regression_held_value <- function(v) {
  if (is.factor(v)) return(list(value = factor(levels(v)[1L], levels = levels(v)), kind = "reference level"))
  if (is.character(v)) return(list(value = sort(unique(v[!is.na(v)]))[1L], kind = "reference level"))
  if (is.logical(v)) return(list(value = if (any(!v, na.rm = TRUE)) FALSE else TRUE, kind = "reference value"))
  if (is.numeric(v)) return(list(value = stats::median(v, na.rm = TRUE), kind = "median"))
  list(value = v[which(!is.na(v))[1L]], kind = "reference value")
}

#' Plot a quantitative-treatment regression
#' @export
agri_plot_regression <- function(object, n = 200L, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); pt <- language == "pt"
  .gg_required()
  if (!inherits(object, "agri_regression")) .agri_abort("'object' must be an agri_regression.")
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 2 || n != floor(n))
    .agri_abort("'n' must be a single integer of at least 2 prediction points.")
  d <- object$data; x <- object$x; y <- object$response
  if (!all(c(x, y) %in% names(d)) || !is.numeric(d[[x]]))
    .agri_abort("The regression object does not carry a numeric predictor and response in its data.")
  am <- object$agri_model
  if (!is.null(am) && !inherits(am, "agri_model")) am <- NULL
  design <- object$design %||% (if (!is.null(am)) am$design else NULL)
  form <- if (!is.null(am)) am$formula else tryCatch(stats::formula(object$fit), error = function(e) NULL)
  fvars <- if (inherits(form, "formula")) intersect(all.vars(form[[length(form)]]), names(d)) else character()
  # `by` curves are drawn only when `by` is actually in the fitted model;
  # identical replicated curves for an unfitted grouping would be fabricated.
  by <- object$by
  if (!is.null(by) && (!is.character(by) || length(by) != 1L || is.na(by) || !by %in% names(d)))
    .agri_abort("The recorded 'by' variable is not a single column of the regression data.")
  by_in_model <- !is.null(by) && by %in% fvars
  by_grouping <- by_in_model && (is.factor(d[[by]]) || is.character(d[[by]]))
  by_note <- if (!is.null(by) && !by_in_model)
    sprintf("'%s' was recorded as 'by' but is not in the fitted formula, so no per-%s curves are drawn.", by, by) else
    if (!is.null(by) && by_in_model && !by_grouping)
      sprintf("'%s' is numeric, so it is held at its median (declared below) instead of drawn as per-level curves.", by) else NULL
  if (!by_grouping) by <- NULL
  # Every other model variable (fixed/random block, design units, covariates)
  # enters the prediction grid at a declared reference/held value. Omitting
  # e.g. `block` is what made RCBD regressions fail with
  # "object 'block' not found" at predict time.
  held_vars <- setdiff(fvars, c(x, y, by))
  design_vars <- character()
  if (!is.null(design)) {
    design_vars <- intersect(unique(c(design$blocking, design$experimental_units,
                                      unlist(design$roles, use.names = FALSE))), held_vars)
    held_vars <- c(design_vars, setdiff(held_vars, design_vars))
  }
  random_text <- paste(c(if (!is.null(design)) design$random_terms,
                         if (inherits(form, "formula")) paste(deparse(form[[length(form)]]), collapse = " ")),
                       collapse = " ")
  is_random <- vapply(held_vars, function(v) grepl(paste0("\\|[^)]*\\b", v, "\\b"), random_text), logical(1))
  names(is_random) <- held_vars
  # Prediction grid: x sequence, one curve per `by` level, held variables
  # constant at their declared values.
  xseq <- seq(min(d[[x]], na.rm = TRUE), max(d[[x]], na.rm = TRUE), length.out = n)
  by_levels <- NULL
  if (!is.null(by)) {
    by_levels <- if (is.factor(d[[by]])) levels(d[[by]]) else sort(unique(as.character(d[[by]][!is.na(d[[by]])])))
    grid <- data.frame(rep(xseq, times = length(by_levels)), stringsAsFactors = FALSE)
    names(grid) <- x
    grid[[by]] <- factor(rep(by_levels, each = length(xseq)), levels = by_levels)
  } else {
    grid <- data.frame(xseq, stringsAsFactors = FALSE)
    names(grid) <- x
  }
  held_labels <- character()
  for (v in held_vars) {
    hv <- .regression_held_value(d[[v]])
    grid[[v]] <- hv$value
    kind <- hv$kind
    if (isTRUE(is_random[[v]]))
      kind <- paste0(kind, "; random effect set to zero (typical unit)")
    held_labels <- c(held_labels, sprintf("%s = %s (%s)", v, format(hv$value), kind))
  }
  # Design blocking/unit variables absent from the fitted formula cannot be
  # conditioned on; declare that instead of implying a design-adjusted curve.
  unmodelled_design <- character()
  if (!is.null(design))
    unmodelled_design <- setdiff(intersect(unique(c(design$blocking, design$experimental_units)), names(d)),
                                 c(x, y, by, fvars))
  # Prediction: typical/response through agri_predict() whenever an
  # agri_model is present (random effects zero for mixed fits); otherwise the
  # backend predict() on the same completed grid.
  prediction <- NULL
  if (!is.null(am)) {
    pr <- agri_predict(am, newdata = grid, type = "typical")
    if (is.matrix(pr) || is.data.frame(pr)) {
      if (ncol(pr) != 1L)
        .agri_abort("The fitted model predicts several response components; a single regression curve is not defined. Plot the components separately.")
      pr <- pr[, 1L]
    }
    prediction <- as.numeric(pr)
  }
  # A band is drawn only where a valid mean-response interval is available
  # from the fitted object itself (lm confidence interval; glm link-scale
  # Wald interval back-transformed), at the same held/by values, and is
  # declared as such. Mixed/other engines get no band, declared, not hidden.
  has_band <- FALSE
  band_kind <- NULL
  if (inherits(object$fit, "glm")) {
    pp <- stats::predict(object$fit, newdata = grid, type = "link", se.fit = TRUE)
    z <- stats::qnorm(0.975); inv <- object$fit$family$linkinv
    if (is.null(prediction)) prediction <- inv(pp$fit)
    grid$lower <- inv(pp$fit - z * pp$se.fit); grid$upper <- inv(pp$fit + z * pp$se.fit)
    has_band <- TRUE; band_kind <- "glm link-scale Wald"
  } else if (inherits(object$fit, "lm")) {
    pp <- stats::predict(object$fit, newdata = grid, interval = "confidence")
    if (is.null(prediction)) prediction <- pp[, "fit"]
    grid$lower <- pp[, "lwr"]; grid$upper <- pp[, "upr"]
    has_band <- TRUE; band_kind <- "lm confidence"
  } else if (is.null(prediction)) {
    pr <- stats::predict(object$fit, newdata = grid)
    if (is.matrix(pr) || is.data.frame(pr)) {
      if (ncol(pr) != 1L)
        .agri_abort("The fitted model predicts several response components; a single regression curve is not defined.")
      pr <- pr[, 1L]
    }
    prediction <- as.numeric(pr)
  }
  if (length(prediction) != nrow(grid) || any(!is.finite(prediction)) ||
      (has_band && (any(!is.finite(grid$lower)) || any(!is.finite(grid$upper)) || any(grid$lower > grid$upper))))
    .agri_abort("Regression prediction on the declared grid did not return finite values for every grid row.")
  grid$prediction <- prediction
  spec <- .agri_colour_spec(if (is.null(by)) 1L else length(by_levels), palette = palette, colour = colour)
  by_colours <- if (is.null(by)) NULL else stats::setNames(spec$colours, by_levels)
  if (is.null(by)) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
      ggplot2::geom_point(colour = "grey40", alpha = 0.7)
    if (has_band) p <- p + ggplot2::geom_ribbon(data = grid, ggplot2::aes(x = .data[[x]], ymin = lower, ymax = upper),
                                                inherit.aes = FALSE, alpha = 0.18, fill = spec$colours[1L])
    p <- p + ggplot2::geom_line(data = grid, ggplot2::aes(x = .data[[x]], y = prediction),
                                inherit.aes = FALSE, colour = spec$colours[1L], linewidth = 0.9)
  } else {
    d$.agri_by <- factor(as.character(d[[by]]), levels = by_levels)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]],
                                         colour = .data[[".agri_by"]], shape = .data[[".agri_by"]])) +
      ggplot2::geom_point(alpha = 0.7)
    if (has_band) p <- p + ggplot2::geom_ribbon(data = grid,
      ggplot2::aes(x = .data[[x]], ymin = lower, ymax = upper, fill = .data[[by]], group = .data[[by]]),
      inherit.aes = FALSE, alpha = 0.15) + ggplot2::scale_fill_manual(values = by_colours)
    p <- p + ggplot2::geom_line(data = grid,
      ggplot2::aes(x = .data[[x]], y = prediction, colour = .data[[by]],
                   linetype = .data[[by]], group = .data[[by]]),
      inherit.aes = FALSE, linewidth = 0.9) +
      ggplot2::scale_colour_manual(values = by_colours)
  }
  held_text <- if (length(held_labels)) paste(held_labels, collapse = "; ") else NULL
  curve_text <- paste(c(
    if (!is.null(am)) "typical/response prediction via agri_predict(type = \"typical\")" else "backend prediction on the declared grid",
    if (!is.null(by)) sprintf("one curve per %s level (%s)", by, paste(by_levels, collapse = ", ")),
    if (!is.null(held_text)) sprintf("held at %s", held_text)), collapse = "; ")
  band_text <- if (has_band)
    sprintf("Band: 95%% confidence interval for the mean response (%s), at the same held/by values; not a prediction interval.", band_kind) else
    sprintf("No uncertainty band: no valid mean-response interval is available from this engine (%s) for the typical/response curve; curve only, declared not hidden.",
            object$engine %||% class(object$fit)[1L])
  points_text <- if (length(held_vars))
    sprintf("Points: all observed rows (all levels of %s), not only the held reference level.", paste(held_vars, collapse = ", ")) else
    "Points: all observed rows."
  unmodelled_text <- if (length(unmodelled_design))
    sprintf("Design variable(s) %s are not in the fitted formula; the curve does not condition on them.",
            paste(unmodelled_design, collapse = ", ")) else NULL
  caption <- paste(c(
    if (pt) sprintf("Curva: %s.", curve_text) else sprintf("Curve: %s.", curve_text),
    band_text, points_text, unmodelled_text, by_note), collapse = "\n")
  .legacy_finish(p + ggplot2::labs(y = y, x = x, colour = by,
                                   fill = if (has_band && !is.null(by)) by else NULL,
                                   shape = by, linetype = by),
    sprintf("Fitted %s curve for %s against %s (%s)%s; points are observations%s. Colour: %s.",
      object$model, y, x, curve_text,
      if (has_band) " with a 95% confidence band for the mean (not a prediction interval)" else " without an uncertainty band for this engine (declared, not hidden)",
      if (length(held_vars)) sprintf(" across all levels of %s", paste(held_vars, collapse = ", ")) else "",
      spec$choice), spec, caption)
}

#' Plot an interaction using adjusted predictions
#' @export
agri_plot_interaction <- function(object, x, trace, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language)
  .gg_required()
  if (object$engine == "VGAM") {
    .agri_abort("For VGAM multi-outcome models, use agri_plot_means() and facet category probabilities.")
  }
  if (object$engine == "GLMMadaptive") {
    .agri_abort("Interaction plotting for GLMMadaptive is not routed through emmeans. Use agri_means() or agri_contrasts() on scientifically specified strata, then plot their returned tables.")
  }
  .require_pkg("emmeans", "interaction plotting")
  em <- emmeans::emmeans(object$engine_fit, specs = stats::as.formula(paste("~", x, "|", trace)), type = "response", ...)
  d <- as.data.frame(em)
  est <- intersect(c("emmean", "response", "prob", "rate"), names(d))[1L]
  spec <- .agri_colour_spec(length(unique(d[[trace]])), palette = palette, colour = colour)
  .legacy_finish(ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[est]], group = .data[[trace]],
      colour = .data[[trace]], shape = .data[[trace]], linetype = .data[[trace]])) +
    ggplot2::geom_line() + ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_colour_manual(values = spec$colours) +
    ggplot2::facet_wrap(stats::as.formula(paste("~", trace))) +
    ggplot2::labs(y = sprintf("Estimated response (%s)", est)),
    sprintf("Adjusted interaction means: %s by %s, panels by %s; series distinguished by colour, shape and linetype. Colour: %s.", est, x, trace, spec$choice), spec,
    "Response-scale adjusted means (emmeans); compare within panels.")
}

#' Plot observed distribution and model information
#' @export
agri_plot_distribution <- function(object, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  y <- .response_vector(object)
  if (is.null(y)) .agri_abort("Observed response is unavailable.")
  if (is.matrix(y)) {
    d <- data.frame(component = rep(colnames(y) %||% paste0("response", seq_len(ncol(y))), each = nrow(y)),
                    value = as.vector(y), stringsAsFactors = FALSE)
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(component, value)) +
             ggplot2::geom_boxplot(outlier.shape = NA, fill = spec$colours[1L], alpha = 0.25) + ggplot2::geom_jitter(width = 0.08, alpha = 0.4, colour = "grey35") +
             ggplot2::labs(x = "Response component", y = "Observed value"),
             sprintf("Observed response components (boxplots with jittered observations; descriptive). Colour: %s.", spec$choice), spec,
             "Observed distribution; descriptive."))
  }
  if (is.factor(y)) {
    d <- data.frame(y = y)
    return(.legacy_finish(ggplot2::ggplot(d, ggplot2::aes(y)) + ggplot2::geom_bar(fill = spec$colours[1L], colour = "grey25") + ggplot2::labs(x = object$response$name, y = "Frequency"),
             sprintf("Observed frequencies of %s (descriptive). Colour: %s.", object$response$name, spec$choice), spec, "Observed distribution; descriptive."))
  }
  d <- data.frame(y = as.numeric(y))
  if (.is_count_vector(y)) {
    .legacy_finish(ggplot2::ggplot(d, ggplot2::aes(y)) + ggplot2::geom_bar(fill = spec$colours[1L], colour = "grey25") + ggplot2::labs(x = object$response$name, y = "Frequency"),
             sprintf("Observed count distribution of %s (descriptive). Colour: %s.", object$response$name, spec$choice), spec, "Observed distribution; descriptive.")
  } else {
    .legacy_finish(ggplot2::ggplot(d, ggplot2::aes(y)) + ggplot2::geom_histogram(bins = 30, fill = spec$colours[1L], alpha = 0.55, colour = "grey25") +
      ggplot2::geom_density(ggplot2::aes(y = ggplot2::after_stat(count)), alpha = 0.15) +
      ggplot2::labs(x = object$response$name, y = "Frequency"),
             sprintf("Observed distribution of %s: histogram with 30 bins (declared) and density overlay. Colour: %s.", object$response$name, spec$choice), spec,
             "Histogram bins = 30 (declared); observed distribution, descriptive.")
  }
}

#' Plot random effects
#' @export
agri_plot_random <- function(object, palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  rows <- list(); k <- 0L
  if (object$engine == "glmmTMB") {
    re <- glmmTMB::ranef(object$engine_fit)$cond
    for (grp in names(re)) {
      dat <- re[[grp]]
      for (term in names(dat)) { k <- k + 1L; rows[[k]] <- data.frame(group=grp, level=rownames(dat), term=term, estimate=dat[[term]], se=NA_real_) }
    }
  } else if (object$engine == "lme4") {
    re <- lme4::ranef(object$engine_fit)
    for (grp in names(re)) {
      dat <- re[[grp]]
      for (term in names(dat)) { k <- k + 1L; rows[[k]] <- data.frame(group=grp, level=rownames(dat), term=term, estimate=dat[[term]], se=NA_real_) }
    }
  } else if (object$engine == "GLMMadaptive") {
    re <- try(GLMMadaptive::ranef(object$engine_fit), silent = TRUE)
    if (inherits(re, "try-error")) .agri_abort("GLMMadaptive random effects could not be extracted.")
    re <- as.data.frame(re); grp <- object$design$blocking %||% "group"
    for (term in names(re)) { k <- k + 1L; rows[[k]] <- data.frame(group=paste(grp, collapse=":"), level=rownames(re), term=term, estimate=re[[term]], se=NA_real_) }
  } else {
    .agri_abort("Random-effect caterpillar plotting supports glmmTMB, lme4 and GLMMadaptive models.")
  }
  if (!length(rows)) .agri_abort("No random effects were extracted.")
  d <- do.call(rbind, rows)
  # Conditional standard deviations where the engine records them (lme4 condVar).
  if (object$engine == "lme4") {
    cv <- tryCatch(attr(lme4::ranef(object$engine_fit, condVar = TRUE), "postVar"), error = function(e) NULL)
    # postVar is a list per grouping factor of arrays [term, term, level]
    re0 <- lme4::ranef(object$engine_fit)
    for (grp in names(re0)) {
      pv <- tryCatch(attr(re0, "postVar"), error = function(e) NULL)
    }
    rr <- tryCatch(lme4::ranef(object$engine_fit, condVar = TRUE), error = function(e) NULL)
    if (!is.null(rr)) for (grp in names(rr)) {
      pv <- attr(rr[[grp]], "postVar")
      if (!is.null(pv)) for (j in seq_along(names(rr[[grp]]))) {
        sds <- sqrt(pv[j, j, ])
        idx <- which(d$group == grp & d$term == names(rr[[grp]])[j])
        m <- match(d$level[idx], rownames(rr[[grp]]))
        d$se[idx] <- sds[m]
      }
    }
  }
  d$level <- factor(d$level, levels = unique(d$level[order(d$estimate)]))
  has_se <- any(is.finite(d$se))
  p <- ggplot2::ggplot(d, ggplot2::aes(estimate, level)) + ggplot2::geom_point(colour = spec$colours[1L], size = 2.2)
  if (has_se) p <- p + ggplot2::geom_errorbar(ggplot2::aes(xmin = estimate - 1.96 * se, xmax = estimate + 1.96 * se),
                                              orientation = "y", width = 0.15, colour = spec$colours[1L], na.rm = TRUE)
  .legacy_finish(p + ggplot2::facet_wrap(~ group + term, scales = "free_y") + ggplot2::geom_vline(xintercept = 0, linetype = 2) +
    ggplot2::labs(x = "Conditional mode (BLUP)", y = NULL),
    sprintf("Random-effect conditional modes ordered by estimate%s; shrinkage applies, intervals are conditional, not population intervals. Colour: %s.",
      if (has_se) " with 95% conditional intervals (estimate +/- 1.96 conditional SD)" else " without conditional intervals for this engine (declared)", spec$choice), spec,
    if (has_se) "Ordered by estimate. Intervals: estimate +/- 1.96 conditional SD (shrinkage; not population intervals)."
    else "Ordered by estimate. Conditional intervals unavailable for this engine (declared); point estimates only, shrinkage applies.")
}

#' Plot a family-screen comparison
#' @export
agri_plot_family_scan <- function(object, metric = c("AIC", "BIC"), palette = "okabe_ito", colour = NULL, language = c("en", "pt"), ...) {
  language <- match.arg(language); spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  if (!inherits(object, "agri_family_scan")) .agri_abort("'object' must be an agri_family_scan.")
  metric <- match.arg(metric)
  d <- object$table[is.finite(object$table[[metric]]), , drop = FALSE]
  if (!nrow(d)) .agri_abort(sprintf("No finite %s values are available.", metric))
  d$delta <- d[[metric]] - min(d[[metric]])
  d$family <- factor(d$family, levels = rev(d$family[order(d[[metric]])]))
  d$label <- formatC(d$delta, digits = 1, format = "f")
  .legacy_finish(ggplot2::ggplot(d, ggplot2::aes(x = delta, y = family)) +
    ggplot2::geom_col(fill = spec$colours[1L], alpha = 0.75, colour = "grey25") +
    ggplot2::geom_text(ggplot2::aes(label = label), hjust = -0.15, size = 3) +
    ggplot2::labs(y = NULL, x = paste0("Delta ", metric, " (0 = lowest recorded)")),
    sprintf("Family scan by delta %s (0 = lowest recorded); information criteria are descriptive and do not select the model. Colour: %s.", metric, spec$choice), spec,
    "Delta information criterion; descriptive only, does not select a model or certify comparability.")
}

#' Unified plotting dispatcher
#' @export
agri_plot <- function(object,
                      type = c("diagnostics", "fit", "means", "contrasts", "regression",
                               "interaction", "distribution", "random", "family_scan",
                               "rootogram", "zero", "calibration", "factorial", "forest", "probabilities", "distributional", "dharma", "bootstrap", "cld_stability"), ...) {
  type <- match.arg(type)
  if (type == "bootstrap") return(agri_plot_bootstrap(object, ...))
  if (type == "cld_stability") return(agri_plot_cld_stability(object, ...))
  if (type == "forest") return(agri_plot_forest(object, ...))
  if (type == "probabilities") return(agri_plot_probabilities(object, ...))
  if (type == "distributional") return(agri_plot_distributional(object, ...))
  if (type == "dharma") return(agri_plot_dharma(object, ...))
  if (type == "factorial") return(agri_plot_factorial(object, ...))
  if (type == "family_scan") return(agri_plot_family_scan(object, ...))
  if (type == "regression") return(agri_plot_regression(object, ...))
  if (type == "fit") return(agri_plot_fit(object, ...))
  if (type == "means") return(agri_plot_means(object, ...))
  if (type == "contrasts") return(agri_plot_contrasts(object, ...))
  if (type == "interaction") return(agri_plot_interaction(object, ...))
  if (type == "distribution") return(agri_plot_distribution(object, ...))
  if (type == "random") return(agri_plot_random(object, ...))
  if (type == "rootogram") return(agri_plot_diagnostics(object, panel = "rootogram", ...))
  if (type == "zero") return(agri_plot_diagnostics(object, panel = "zero", ...))
  if (type == "calibration") return(agri_plot_diagnostics(object, panel = "calibration", ...))
  agri_plot_diagnostics(object, ...)
}
