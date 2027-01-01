# Plot only quantities that are actually present in the inference table.
.graphics_bounds <- function(tab, n) {
  lo <- intersect(c("lower.CL", "asymp.LCL", "lower"), names(tab))
  hi <- intersect(c("upper.CL", "asymp.UCL", "upper"), names(tab))
  if (!length(lo) && !length(hi)) return(list(lo = rep(NA_real_, n), hi = rep(NA_real_, n)))
  if (length(lo) != 1L || length(hi) != 1L ||
      !is.numeric(tab[[lo]]) || !is.numeric(tab[[hi]])) .agri_abort("Ambiguous interval columns.")
  l <- tab[[lo]]; u <- tab[[hi]]
  if (any(xor(is.na(l), is.na(u))) || any(!is.na(l) & (!is.finite(l) | !is.finite(u) | l > u)))
    .agri_abort("Invalid or incomplete interval bounds.")
  list(lo = l, hi = u)
}

# emmeans labels the adjustment "none" when every family contains a single
# test, even when e.g. Holm was requested and applied (trivially, to one P
# value per family). Report the requested adjustment in that case instead of
# implying no multiplicity control was specified. Any other recorded label,
# including withheld/incomplete adjustments, is reported unchanged.
.graphics_adjustment_label <- function(meta) {
  reported <- meta$adjustment_reported %||% "not recorded"
  requested <- meta$adjustment_requested
  sizes <- meta$family_sizes
  n <- if (is.data.frame(sizes) && "n_pairs" %in% names(sizes)) sizes$n_pairs else
    if (is.data.frame(sizes) && "Freq" %in% names(sizes)) sizes$Freq else NULL
  status <- if (is.data.frame(sizes) && "status" %in% names(sizes)) sizes$status else NULL
  if (identical(tolower(as.character(reported)), "none") &&
      length(requested) == 1L && !is.na(requested) && tolower(requested) != "none" &&
      length(n) && all(is.finite(n)) && all(n == 1) &&
      (is.null(status) || all(status == "computed")))
    return(paste0(requested, " (single-test families; backend label: none)"))
  reported
}

.graphics_caption <- function(meta, language, has_ci, missing_ci = FALSE, interval = NULL) {
  pt <- language == "pt"
  level <- meta$confidence_level
  adj <- .graphics_adjustment_label(meta)
  note <- c(if (has_ci) paste(if (pt) "IC" else "CI", if (length(level) == 1L && is.finite(level)) paste0(100 * level, "%") else "(level not recorded)",
                             "|", if (pt) "ajuste dos IC" else "interval adjustment", .inference_text(interval)) else
             if (pt) "Estimativas pontuais, sem IC." else "Point estimates only; no CIs.",
    if (missing_ci) if (pt) "Alguns intervalos indispon\u00edveis." else "Some intervals unavailable.",
    paste(if (pt) "Ajuste dos testes" else "Test adjustment", .inference_text(adj)),
    paste(if (pt) "Fam\u00edlia de testes" else "Test family", .inference_text(meta$family_scope)),
    if (length(meta$alpha) == 1L && is.finite(meta$alpha)) paste("alpha =", meta$alpha),
    if (has_ci) if (pt) "A exclus\u00e3o do valor nulo pelo IC pode divergir do teste ajustado." else "CI exclusion of the null may differ from adjusted tests.",
    if (!is.null(meta$random_effect_target)) paste(if (pt) "Efeitos aleat\u00f3rios" else "Random effects", meta$random_effect_target))
  paste(unlist(lapply(note, strwrap, width = 85)), collapse = "\n")
}

#' Forest plot of recorded contrasts
#' @param result An agri_posthoc contrast result with inference metadata.
#' @param language Language of display labels.
#' @return A ggplot retaining the original table and inference metadata.
#' @export
agri_plot_forest <- function(result, language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  .gg_required(); language <- match.arg(language); pt <- language == "pt"
  tab <- result$table; meta <- result$inference
  # A sequential/diverging palette colours each contrast (labels remain the
  # primary encoding); a discrete palette or single colour stays one series.
  kind <- if (is.null(colour) && is.character(palette) && length(palette) == 1L &&
              palette %in% names(.agri_palette_kinds)) unname(.agri_palette_kinds[palette]) else "discrete"
  per_row <- kind %in% c("sequential", "diverging") && is.data.frame(tab) && nrow(tab) > 1L
  spec <- .agri_colour_spec(if (per_row) nrow(tab) else 1L, palette = palette,
                            colour = colour, type = if (per_row) kind else "discrete")
  if (!inherits(result, "agri_posthoc") || !is.data.frame(tab) || !nrow(tab) ||
      is.null(meta) || !"contrast" %in% names(tab)) .agri_abort("Provide a recorded agri_posthoc contrast result.")
  if (identical(result$family_status, "blocked_incomplete")) .agri_abort("Incomplete contrast family; forest plot blocked.")
  est <- intersect(c("estimate", "ratio", "odds.ratio"), names(tab))
  if (length(est) != 1L || !is.numeric(tab[[est]])) .agri_abort("Ambiguous contrast estimate.")
  ratio <- est != "estimate"; null <- if (ratio) 1 else 0
  if ("null" %in% names(tab) && (!is.numeric(tab$null) || any(!is.finite(tab$null) | abs(tab$null - null) > 1e-8)))
    .agri_abort("Nonstandard null value; forest plot blocked.")
  if (!is.null(meta$backend_options$null) && !identical(as.numeric(meta$backend_options$null), 0))
    .agri_abort("Nonstandard null value; forest plot blocked.")
  ci <- .graphics_bounds(tab, nrow(tab))
  by <- unique(c(meta$planned_by, meta$family_by, intersect("outcome", names(tab))))
  if (any(!by %in% names(tab)) || anyDuplicated(tab[c(by, "contrast")]) || anyNA(tab[c(by, "contrast")]))
    .agri_abort("Contrast labels and recorded strata must identify unique rows.")
  d <- data.frame(.g_label = factor(as.character(tab$contrast), levels = rev(unique(as.character(tab$contrast)))),
                  .g_y = tab[[est]], .g_lo = ci$lo, .g_hi = ci$hi)
  # Do not confuse numerical failures with point-only predictions.
  valid <- is.finite(d$.g_y)
  if (!any(valid)) .agri_abort("No finite contrast estimates.")
  if (any(!valid & (!is.na(d$.g_lo) | !is.na(d$.g_hi)))) .agri_abort("Interval without a finite estimate.")
  if (ratio && any(c(d$.g_y[valid], d$.g_lo, d$.g_hi) <= 0, na.rm = TRUE)) .agri_abort("Ratio estimates and limits must be positive.")
  if (any(by %in% c(".g_label", ".g_y", ".g_lo", ".g_hi"))) .agri_abort("Reserved graphics column name.")
  for (v in by) d[[v]] <- tab[[v]]
  have <- valid & !is.na(d$.g_lo)
  interval <- if ("interval_adjustment" %in% names(tab)) unique(tab$interval_adjustment[have]) else
    meta$interval_adjustment %||% if (identical(meta$operation, "planned_contrasts")) "none (pointwise)" else
      "not recorded"
  interval <- if (identical(interval, "none")) "none (pointwise)" else if (length(interval) == 1L && interval %in% c("tukey", "dunnettx", "mvt", "bonferroni", "sidak", "bootstrap_max_abs_t")) paste(interval, "(simultaneous within recorded family)") else interval
  if (per_row) {
    row_cols <- spec$colours; names(row_cols) <- rev(unique(as.character(tab$contrast)))
    p <- ggplot2::ggplot(d[valid, , drop = FALSE], ggplot2::aes(x = .data[[".g_y"]], y = .data[[".g_label"]], colour = .data[[".g_label"]])) +
      ggplot2::geom_vline(xintercept = null, linetype = 2, colour = "grey40") +
      ggplot2::geom_point(size = 2.3) +
      ggplot2::scale_colour_manual(values = row_cols, guide = "none")
    if (any(have)) p <- p + ggplot2::geom_errorbar(data = d[have, , drop = FALSE],
      ggplot2::aes(xmin = .data[[".g_lo"]], xmax = .data[[".g_hi"]]), orientation = "y", width = .15)
  } else {
    p <- ggplot2::ggplot(d[valid, , drop = FALSE], ggplot2::aes(x = .data[[".g_y"]], y = .data[[".g_label"]])) +
      ggplot2::geom_vline(xintercept = null, linetype = 2, colour = "grey40") +
      ggplot2::geom_point(colour = spec$colours[1L], size = 2.3)
    if (any(have)) p <- p + ggplot2::geom_errorbar(data = d[have, , drop = FALSE],
      ggplot2::aes(xmin = .data[[".g_lo"]], xmax = .data[[".g_hi"]]), orientation = "y", width = .15, colour = spec$colours[1L])
  }
  if (ratio) p <- p + ggplot2::scale_x_log10()
  if (length(by)) p <- p + ggplot2::facet_wrap(ggplot2::vars(!!!rlang::syms(by)), labeller = ggplot2::label_both)
  ylabel <- if (est == "odds.ratio") if (pt) "Raz\u00e3o de chances (escala log)" else "Odds ratio (log axis)" else
    if (ratio) if (pt) "Raz\u00e3o (escala log)" else "Ratio (log axis)" else
      if (pt) "Contraste na escala registrada" else "Contrast on recorded scale"
  note <- .graphics_caption(meta, language, any(have), any(valid & !have), interval)
  note <- paste(note, if (pt) "Escala de exibi\u00e7\u00e3o" else "Display scale", .inference_text(meta$display_scale),
                "\n", if (pt) "Escala dos testes" else "Test scale", .inference_text(meta$test_scale))
  if (any(!valid)) note <- paste(note, "\n", sum(!valid), if (pt) "estimativas indispon\u00edveis omitidas." else "unavailable estimates omitted.")
  p <- p + ggplot2::labs(x = ylabel, y = NULL, caption = note) + agri_theme()
  attr(p, "agri_graphics_table") <- tab; attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("Forest plot of %d recorded contrasts (%s) with intervals as captioned; display scale %s, test scale %s. Colour: %s.",
    nrow(tab), ylabel, .inference_text(meta$display_scale), .inference_text(meta$test_scale), spec$choice), spec, "forest")
}

#' Plot recorded VGAM category probabilities or component shares
#' @param result A VGAM category result from agri_means().
#' @param specs Treatment column in the recorded table.
#' @param style Faceted point estimates or stacked point estimates.
#' @param language Language of display labels.
#' @return A ggplot retaining its original prediction table.
#' @export
agri_plot_probabilities <- function(result, specs, style = c("facets", "stacked"), language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  .gg_required(); style <- match.arg(style); language <- match.arg(language); pt <- language == "pt"
  tab <- result$table; meta <- result$inference; kind <- attr(tab, "category_estimand")
  if (!inherits(result, "agri_posthoc") || !identical(meta$operation, "means") || !identical(meta$engine, "VGAM") ||
      !length(kind) || !is.data.frame(tab) || !nrow(tab) || !is.character(specs) || length(specs) != 1L ||
      !all(c(specs, "outcome", "estimate") %in% names(tab)) || specs %in% c("outcome", "estimate") ||
      anyNA(tab[c(specs, "outcome")]) || anyDuplicated(tab[c(specs, "outcome")])) .agri_abort("Provide recorded VGAM category means and one treatment column.")
  lev <- attr(tab, "levels"); cat <- attr(tab, "outcomes")
  if (!length(lev) || !length(cat) || !setequal(lev, as.character(tab[[specs]])) || !setequal(cat, as.character(tab$outcome)) ||
      nrow(tab) != length(lev)*length(cat) || !is.numeric(tab$estimate) || any(!is.finite(tab$estimate) | tab$estimate < 0 | tab$estimate > 1) ||
      any(abs(tapply(tab$estimate, as.character(tab[[specs]]), sum) - 1) > 1e-7)) .agri_abort("Category table is not a complete simplex.")
  ci <- .graphics_bounds(tab, nrow(tab))
  if (any(c(ci$lo, ci$hi) < 0 | c(ci$lo, ci$hi) > 1, na.rm = TRUE)) .agri_abort("Category intervals must lie in [0, 1].")
  d <- data.frame(.g_x = factor(tab[[specs]], levels = lev), .g_cat = factor(tab$outcome, levels = cat), .g_y = tab$estimate, .g_lo = ci$lo, .g_hi = ci$hi)
  have <- !is.na(d$.g_lo)
  spec <- .agri_colour_spec(if (style == "stacked") length(cat) else 1L, palette = palette, colour = colour)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[".g_x"]], y = .data[[".g_y"]]))
  if (style == "stacked") {
    # Segments and labels must stack in the SAME order. geom_col() defaults
    # to position_stack(reverse = TRUE) while a bare position_stack() for
    # text defaults to reverse = FALSE, which put each category label inside
    # another category's segment/colour. Declare reverse = TRUE for both
    # (verified by ggplot_build: first category at the bottom), name the
    # fill colours by category so
    # colour identity cannot drift from the legend, and group the text by
    # category so position_stack() stacks labels segment by segment.
    d <- d[order(d$.g_x, d$.g_cat), , drop = FALSE]
    fill_values <- stats::setNames(spec$colours, cat)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[".g_x"]], y = .data[[".g_y"]])) +
      ggplot2::geom_col(ggplot2::aes(fill = .data[[".g_cat"]], group = .data[[".g_cat"]]),
                        position = ggplot2::position_stack(reverse = TRUE),
                        colour = "grey25", width = .7) +
      ggplot2::scale_fill_manual(values = fill_values) +
      ggplot2::geom_text(ggplot2::aes(label = .data[[".g_cat"]], group = .data[[".g_cat"]]),
                         position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
                         size = 3, colour = "black")
  } else {
    p <- p + ggplot2::geom_point(colour = spec$colours[1L], size = 2.3) +
      ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(".g_cat")))
    if (any(have)) p <- p + ggplot2::geom_errorbar(data = d[have, , drop = FALSE], ggplot2::aes(ymin = .data[[".g_lo"]], ymax = .data[[".g_hi"]]), width = .12)
  }
  note <- c(if (style == "stacked") if (pt) "Estimativas empilhadas; IC n\u00e3o exibidos." else "Stacked point estimates; CIs not displayed." else
    if (any(have)) paste(if (pt) "IC bootstrap percentis pontuais" else "Pointwise percentile bootstrap CIs", paste0(100 * meta$confidence_level, "%")) else
      if (pt) "Sem IC dispon\u00edveis." else "No CIs available.",
    if (pt) "Padroniza\u00e7\u00e3o com peso igual por linha de refer\u00eancia; sem letras." else "Equal-weight reference-row standardization; no letters.")
  if (style == "facets" && any(have) && !all(have)) note <- c(note, if (pt) "Alguns IC indispon\u00edveis." else "Some CIs unavailable.")
  ylabel <- if (kind == "category_probability") if (pt) "Probabilidade" else "Probability" else if (pt) "Participa\u00e7\u00e3o esperada" else "Expected share"
  p <- p + ggplot2::coord_cartesian(ylim = c(0,1)) + ggplot2::labs(x = specs, y = ylabel, fill = NULL, caption = paste(note, collapse = "\n")) + agri_theme()
  attr(p, "agri_graphics_table") <- tab; attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("%s by %s for %d categories (%s); categories are labelled directly and by facet/legend, not by colour alone. Colour: %s.",
    ylabel, specs, length(cat), style, spec$choice), spec, "probabilities")
}

#' Plot conditional distribution parameters, centiles or CDF estimates
#' @param result A table returned by agri_distribution_predict().
#' @param x Predictor in its recorded reference grid.
#' @param by Optional grouping predictors in that grid.
#' @param style Points or curves. Curves require a numeric x and unique x per group.
#' @param language Language of display labels.
#' @return A ggplot retaining the original table and its distribution metadata.
#' @export
agri_plot_distributional <- function(result, x, by = NULL, style = c("points", "curves"), language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  .gg_required(); style <- match.arg(style); language <- match.arg(language); pt <- language == "pt"
  meta <- attr(result, "agri_distribution"); grid <- meta$row_reference
  if (!is.data.frame(result) || !nrow(result) || !is.data.frame(grid) || !is.character(x) || length(x) != 1L ||
      !is.character(c(x, by)) || anyNA(c(x, by)) || anyDuplicated(c(x, by)) || !all(c(x, by) %in% names(grid)) ||
      !all(c("row", "estimate") %in% names(result))) .agri_abort("Provide a recorded distribution prediction and reference-grid predictors.")
  if (any(startsWith(c(x, by), ".g_"))) .agri_abort("Reserved graphics predictor name.")
  r <- result$row; k <- if (identical(meta$type, "parameter")) "parameter" else "value"
  if (length(meta$type) != 1L || !meta$type %in% c("parameter", "quantile", "cdf") || !k %in% names(result) ||
      !is.numeric(r) || any(!is.finite(r) | r != floor(r) | r < 1 | r > nrow(grid)) ||
      anyDuplicated(result[c("row", k)]) || anyNA(result[[k]]) || nrow(result) != nrow(grid)*length(unique(result[[k]])) ||
      !is.numeric(result$estimate) || any(!is.finite(result$estimate))) .agri_abort("Invalid distribution prediction rows.")
  # Require all varying reference-grid columns other than the response to be
  # represented explicitly by x/by when curves are requested. A single series
  # must not connect changing covariates silently. Use an explicit newdata grid.
  if (style == "curves") {
    other <- setdiff(names(grid), c(x, by))
    if (length(other) && any(vapply(grid[other], function(v) length(unique(v)) > 1L, logical(1))))
      .agri_abort("Curves require a controlled grid; hold other columns constant or declare them in by.")
  }
  d <- grid[r, c(x, by), drop = FALSE]
  if (anyNA(d) || anyDuplicated(cbind(d, result[k]))) .agri_abort("Prediction coordinates must identify unique rows per displayed series; use a controlled grid.")
  if (is.numeric(d[[x]]) && any(!is.finite(d[[x]]))) .agri_abort("Numeric x values must be finite.")
  if (style == "curves" && (!is.numeric(d[[x]]) || any(!is.finite(d[[x]])))) .agri_abort("Curves require a finite numeric x.")
  ci <- .graphics_bounds(result, nrow(result))
  if (meta$type == "cdf" && any(c(result$estimate, ci$lo, ci$hi) < 0 | c(result$estimate, ci$lo, ci$hi) > 1, na.rm = TRUE)) .agri_abort("CDF estimates and intervals must lie in [0, 1].")
  if (style == "curves" && any(vapply(.simultaneous_groups(grid, by), function(i) length(unique(grid[[x]][i])) < 2L, logical(1))))
    .agri_abort("Curves require at least two x values per group.")
  d$.g_series <- factor(result[[k]], levels = if (k == "value") sort(unique(result[[k]])) else unique(result[[k]]))
  d$.g_y <- result$estimate; d$.g_lo <- ci$lo; d$.g_hi <- ci$hi
  have <- !is.na(d$.g_lo)
  # Parameters have distinct units and meanings, never put them on one axis.
  facets <- c(by, if (k == "parameter" || any(have)) ".g_series")
  coloured <- k == "value" && !any(have) && nlevels(d$.g_series) <= 8L
  if (k == "value" && !coloured && !".g_series" %in% facets) facets <- c(facets, ".g_series")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[".g_y"]], group = .data[[".g_series"]]))
  spec <- .agri_colour_spec(if (coloured) nlevels(d$.g_series) else 1L, palette = palette, colour = colour)
  if (coloured) p <- p + ggplot2::aes(colour = .data[[".g_series"]], shape = .data[[".g_series"]], linetype = .data[[".g_series"]]) + ggplot2::scale_colour_manual(values = spec$colours)
  if (style == "curves") p <- p + ggplot2::geom_line()
  p <- p + ggplot2::geom_point(size = 1.8)
  if (any(have)) p <- p + ggplot2::geom_errorbar(data = d[have, , drop = FALSE], ggplot2::aes(ymin = .data[[".g_lo"]], ymax = .data[[".g_hi"]]), width = 0)
  if (length(facets)) p <- p + ggplot2::facet_wrap(ggplot2::vars(!!!rlang::syms(facets)), scales = if (k == "parameter") "free_y" else "fixed")
  if (meta$type == "cdf") p <- p + ggplot2::coord_cartesian(ylim = c(0,1))
  ylabel <- switch(meta$type, parameter = if (pt) "Par\u00e2metro (escala natural)" else "Parameter (natural scale)", quantile = if (pt) "Centil condicional da resposta" else "Conditional response centile", cdf = "P(Y <= threshold)")
  note <- c(paste(meta$engine, meta$family, sep = " | "),
    if (k == "value" && !coloured) if (meta$type == "quantile") if (pt) "Pain\u00e9is por probabilidade do centil." else "Panels by centile probability." else if (pt) "Pain\u00e9is por limiar." else "Panels by threshold.",
    if (k == "parameter") if (pt) "Mu n\u00e3o representa necessariamente a m\u00e9dia." else "Mu need not equal the response mean.",
    if (meta$type == "quantile") if (pt) "Centis descrevem a distribui\u00e7\u00e3o da resposta, n\u00e3o IC da m\u00e9dia." else "Centiles describe the response distribution, not mean CIs.",
    if (any(have)) paste(if (pt) "IC pontuais da estimativa" else "Pointwise estimation intervals", paste0(100 * meta$level, "%"), "|", meta$draws, "draws") else if (pt) "Estimativas pontuais; sem IC." else "Point estimates only; no CIs.",
    if (any(have) && !all(have)) if (pt) "Alguns IC indispon\u00edveis." else "Some CIs unavailable.")
  p <- p + ggplot2::labs(x = x, y = ylabel, colour = if (meta$type == "quantile") if (pt) "Probabilidade do centil" else "Centile probability" else if (pt) "Limiar" else "Threshold", caption = paste(note, collapse = "\n")) + agri_theme()
  attr(p, "agri_graphics_table") <- result; attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("Distributional %s against %s (%s, %s); series distinguished by colour, shape and linetype where coloured. Colour: %s.",
    meta$type, x, meta$engine, meta$family, spec$choice), spec, "distributional")
}

#' Plot stored DHARMa residuals without rerunning simulations
#' @param result An agri_diagnostics result from agri_diagnose(simulate = TRUE).
#' @param panel Uniform QQ or residuals against the fitted response.
#' @param language Language of display labels.
#' @return A ggplot retaining its plotted diagnostic rows and simulation metadata.
#' @export
agri_plot_dharma <- function(result, panel = c("qq", "fitted"), language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required(); panel <- match.arg(panel); language <- match.arg(language); pt <- language == "pt"
  if (!inherits(result, "agri_diagnostics")) .agri_abort("Provide stored agri_diagnostics from simulate = TRUE.")
  category <- result$VGAM$DHARMa
  scalar <- result$DHARMa
  if (!is.null(scalar)) {
    sims <- list(response = scalar); meta <- result$DHARMa_details
    target <- if (pt) "Resposta ajustada da simula\u00e7\u00e3o" else "Simulation fitted response"
  } else if (length(category$residuals)) {
    sims <- category$residuals; meta <- category[setdiff(names(category), "residuals")]
    target <- if (identical(names(sims), "ordinal") && is.ordered(result$model$data[[result$model$response$name[1L]]])) {
      if (pt) "Escore ordinal esperado" else "Expected ordinal score"
    } else if (pt) "Probabilidade da categoria" else "Category probability"
  } else .agri_abort(paste("DHARMa residuals unavailable.", result$DHARMa_details$message %||% category$note %||% ""))
  rows <- lapply(seq_along(sims), function(i) {
    z <- sims[[i]]
    if (inherits(z, "error") || !is.list(z)) return(NULL)
    r <- z$scaledResiduals; f <- z$fittedPredictedResponse
    if (!is.numeric(r) || !length(r) || any(!is.finite(r) | r < 0 | r > 1)) return(NULL)
    if (panel == "fitted" && (!is.numeric(f) || length(f) != length(r) || any(!is.finite(f)))) return(NULL)
    data.frame(.g_cat = names(sims)[i], .g_x = if (panel == "qq") stats::ppoints(length(r)) else f,
               .g_y = if (panel == "qq") sort(r) else r)
  })
  # Withhold incomplete category panels rather than omit a failed category.
  if (any(vapply(rows, is.null, logical(1)))) .agri_abort("Missing or invalid residuals in at least one diagnostic panel.")
  d <- do.call(rbind, rows)
  d$.g_cat <- factor(d$.g_cat, levels = names(sims))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[".g_x"]], y = .data[[".g_y"]])) + ggplot2::geom_point(colour = spec$colours[1L], alpha = .7)
  if (panel == "qq") p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) + ggplot2::coord_equal(xlim = c(0,1), ylim = c(0,1)) else
    p <- p + ggplot2::geom_hline(yintercept = c(.25,.5,.75), linetype = 2, colour = "grey40") + ggplot2::coord_cartesian(ylim = c(0,1))
  if (is.null(scalar)) p <- p + ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(".g_cat")))
  note <- c(if (pt) "Diagn\u00f3stico explorat\u00f3rio; n\u00e3o seleciona fam\u00edlias." else "Exploratory diagnostics; no family selection.",
    if (is.null(scalar) && length(sims) > 1L) if (pt) "Res\u00edduos nominais por categoria n\u00e3o s\u00e3o independentes." else "Nominal category residuals are not independent.",
    paste("DHARMa", .inference_text(meta$version), "|", .inference_text(meta$mode %||% meta$note), "| nSim =", .inference_text(meta$nsim), "| seed =", .inference_text(meta$seed), "| status =", .inference_text(meta$status)))
  p <- p + ggplot2::labs(x = if (panel == "qq") if (pt) "Quantil uniforme esperado" else "Expected uniform quantile" else target,
    y = if (pt) "Res\u00edduo quant\u00edlico DHARMa" else "DHARMa quantile residual", caption = paste(unlist(lapply(note, strwrap, width = 85)), collapse = "\n")) + agri_theme()
  attr(p, "agri_graphics_table") <- d; attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("DHARMa quantile-residual diagnostic (%s panel, nSim = %s, seed = %s); exploratory, does not select families. Colour: %s.",
    panel, .inference_text(meta$nsim), .inference_text(meta$seed), spec$choice), spec, "dharma")
}
