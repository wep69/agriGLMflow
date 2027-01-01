#' Publication graphics theme
#' @param base_size Base font size in points.
#' @param base_family Font family available on the local device.
#' @return A ggplot2 theme.
#' @export
agri_theme <- function(base_size = 11, base_family = "") {
  .gg_required()
  ggplot2::theme_bw(base_size = base_size, base_family = base_family) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = "grey95"),
      plot.caption = ggplot2::element_text(hjust = 0),
      legend.position = "bottom")
}


.graphics_observed <- function(object, factors) {
  mf <- stats::model.frame(object$engine_fit)
  if (!all(factors %in% names(mf))) .agri_abort("Cannot align observed values to fitted factorial cells.")
  if (!is.null(stats::model.offset(mf)) || !is.null(object$engine_args$offset))
    .agri_abort("Observed overlay is unavailable with offsets; use show_data = FALSE.")
  if (object$engine == "glmmTMB") {
    zi <- stats::formula(object$engine_fit, component = "zi")
    if (!identical(as.character(zi[[2L]]), "0"))
      .agri_abort("Conditional-component means are not comparable to unconditional observations; use show_data = FALSE.")
  }
  y <- stats::model.response(mf)
  if (is.matrix(y) && ncol(y) == 2L && identical(object$response$type, "binomial_count")) {
    n <- rowSums(y)
    if (any(!is.finite(n) | n <= 0)) .agri_abort("Invalid grouped-binomial denominators.")
    y <- y[, 1L] / n
  }
  if (is.factor(y) && nlevels(y) == 2L && identical(object$family, "binomial")) y <- as.integer(y) - 1L
  if (is.logical(y)) y <- as.integer(y)
  if (!is.numeric(y) || !is.null(dim(y)) || length(y) != nrow(mf) || any(!is.finite(y)))
    .agri_abort("A finite scalar observed response on the same scale is required; use show_data = FALSE.")
  raw <- mf[factors]
  raw$.g_y <- y
  raw
}

#' Plot explicit factorial means and compact letters
#' @param object An admissible fitted agri_model.
#' @param factors Ordered vector of one to three declared treatment factors.
#' @param focal Subset of factors whose letters are requested.
#' @param style Display points, bars, boxplots or violins.
#' @param show_data Show observed responses from fitted rows.
#' @param language English or Portuguese labels.
#' @param seed Horizontal jitter seed.
#' @param ... Explicit arguments to agri_factorial_cld; response scale is fixed.
#' @return A ggplot with the original inferential table in attr(p, "agri_graphics_table").
#' @export
agri_plot_factorial <- function(object, factors, focal = factors,
                                style = c("points", "bars", "boxplot", "violin"),
                                show_data = TRUE, language = c("en", "pt"),
                                seed = 123L, palette = "okabe_ito", colour = NULL, ...) {
  .gg_required()
  tab <- agri_factorial_cld(object, factors, focal = focal, scale = "response", language = match.arg(language), ...)
  .graphics_factorial_table(object, tab, factors, focal, style, show_data,
                            language, seed, offset = list(...)$offset,
                            palette = palette, colour = colour)
}

# Render the exact recorded table without a second inferential request.
.graphics_factorial_table <- function(object, tab, factors, focal = factors,
                                      style = c("points", "bars", "boxplot", "violin"),
                                      show_data = TRUE, language = c("en", "pt"),
                                      seed = 123L, offset = NULL, palette = "okabe_ito", colour = NULL) {
  spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required()
  style <- match.arg(style); language <- match.arg(language)
  if (!is.logical(show_data) || length(show_data) != 1L || is.na(show_data))
    .agri_abort("show_data must be TRUE or FALSE.")
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed != floor(seed) || seed < 0 || seed > .Machine$integer.max)
    .agri_abort("Specify a nonnegative integer jitter seed.")
  if (any(startsWith(factors, ".g_"))) .agri_abort("Factor names beginning with .g_ are reserved for graphics.")
  if (style %in% c("boxplot", "violin") && !show_data) .agri_abort("Distribution layers require observed data.")
  meta <- attr(tab, "agri_inference")
  if (!identical(meta$scale_requested, "response")) .agri_abort("Factorial graphics require a recorded response-scale table.")
  est <- intersect(c("response", "prob", "rate", "emmean", "estimate", "mu"), names(tab))
  lo <- intersect(c("lower.CL", "asymp.LCL"), names(tab)); hi <- intersect(c("upper.CL", "asymp.UCL"), names(tab))
  if (length(est) != 1L || length(lo) != 1L || length(hi) != 1L)
    .agri_abort("Cannot identify unambiguous response estimates and confidence limits.")
  d <- tab[factors]
  for (f in factors) d[[f]] <- factor(as.character(d[[f]]), levels = levels(object$data[[f]]))
  d$.g_y <- tab[[est]]; d$.g_lo <- tab[[lo]]; d$.g_hi <- tab[[hi]]
  valid <- tab$.cell_status == "estimable" & is.finite(d$.g_y) & is.finite(d$.g_lo) & is.finite(d$.g_hi) & d$.g_lo <= d$.g_hi
  if (!any(valid)) .agri_abort("No estimable cells with finite confidence intervals to plot.")
  d$.g_y[!valid] <- d$.g_lo[!valid] <- d$.g_hi[!valid] <- NA_real_
  cols <- unname(attr(tab, "agri_cld_alphabets")[focal])
  d$.g_label <- vapply(seq_len(nrow(d)), function(i) {
    z <- unlist(tab[i, cols, drop = FALSE], use.names = FALSE)
    paste(z[!is.na(z) & nzchar(z)], collapse = "\n")
  }, character(1))
  if (show_data && !is.null(offset)) .agri_abort("Reference-grid offsets require show_data = FALSE.")
  raw <- if (show_data) .graphics_observed(object, factors) else NULL
  if (!is.null(raw)) {
    for (f in factors) raw[[f]] <- factor(as.character(raw[[f]]), levels = levels(d[[f]]) %||% unique(as.character(d[[f]])))
    if (anyNA(raw[factors])) .agri_abort("Observed rows and reference-grid levels differ.")
  }
  # A single x position per cell within each panel. Reserve space above both
  # the pointwise interval and the observed data, without moving estimates.
  top <- d$.g_hi
  if (style == "bars") top <- pmax(top, 0)
  if (!is.null(raw)) for (i in which(valid)) {
    same <- Reduce(`&`, lapply(factors, function(f) as.character(raw[[f]]) == as.character(d[[f]][i])))
    if (any(same)) top[i] <- max(top[i], raw$.g_y[same])
    if (style == "violin" && any(same) && length(unique(raw$.g_y[same])) < 2L)
      .agri_abort("Violin layers require at least two distinct observed values in each displayed cell.")
  }
  rng <- range(c(d$.g_lo, d$.g_hi, raw$.g_y, if (style == "bars") 0), finite = TRUE)
  pad <- max(diff(rng) * 0.05, max(abs(rng)) * 0.01, 1e-8)
  d$.g_label_y <- top + pad
  labs <- d[valid & nzchar(d$.g_label), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[factors[1L]]], y = .data[[".g_y"]]))
  if (style == "bars") p <- p + ggplot2::geom_col(fill = spec$colours[1L], alpha = .35, width = .62, na.rm = TRUE)
  if (!is.null(raw)) {
    a <- ggplot2::aes(x = .data[[factors[1L]]], y = .data[[".g_y"]])
    if (style == "boxplot") p <- p + ggplot2::geom_boxplot(data = raw, mapping = a, inherit.aes = FALSE, outlier.shape = NA, width = .55)
    if (style == "violin") p <- p + ggplot2::geom_violin(data = raw, mapping = a, inherit.aes = FALSE, trim = TRUE, width = .7)
    p <- p + ggplot2::geom_point(data = raw, mapping = a, inherit.aes = FALSE,
      position = ggplot2::position_jitter(width = .09, height = 0, seed = as.integer(seed)), colour = "grey40", alpha = .45, size = 1.5)
  }
  p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[[".g_lo"]], ymax = .data[[".g_hi"]]), width = .12, colour = spec$colours[1L], na.rm = TRUE) +
    ggplot2::geom_point(colour = spec$colours[1L], size = 2.5, na.rm = TRUE) +
    ggplot2::geom_text(data = labs, ggplot2::aes(y = .data[[".g_label_y"]], label = .data[[".g_label"]]), vjust = 0, lineheight = .9, size = 3)
  if (length(factors) == 2L) p <- p + ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(factors[2L])), labeller = ggplot2::label_both)
  if (length(factors) == 3L) p <- p + ggplot2::facet_grid(rows = ggplot2::vars(!!rlang::sym(factors[3L])), cols = ggplot2::vars(!!rlang::sym(factors[2L])), labeller = ggplot2::label_both)
  note <- if (language == "pt") c("IC pontuais; letras de testes na escala da liga\u00e7\u00e3o; letras iguais n\u00e3o demonstram equival\u00eancia.",
    "Alfabetos na ordem dos fatores; compara\u00e7\u00f5es apenas dentro de cada fam\u00edlia.",
    if (show_data) "Pontos cinza: respostas observadas (descritivas, n\u00e3o m\u00e9dias ajustadas).") else c(
    "Pointwise CIs; tests on link/reference-grid scale; shared letters do not establish equivalence.",
    "Alphabets follow factor order; compare letters only within each family.",
    if (show_data) "Grey points: observed responses (descriptive, not adjusted means).")
  note <- c(note, if (object$engine == "glmmTMB") if (language == "pt") "Componente condicional; efeitos aleat\u00f3rios iguais a zero na grade, n\u00e3o integrados." else "Conditional component; reference-grid random effects zero, not integrated.",
    paste0("IC/CI = ", 100 * meta$confidence_level, "% | alpha = ", meta$alpha, " | ", .inference_text(meta$adjustment_reported), " | ", meta$adjustment_scope),
    if (any(!valid)) if (language == "pt") "C\u00e9lulas sem IC estim\u00e1vel omitidas." else "Cells without estimable intervals omitted.")
  p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(.05, .20))) +
    ggplot2::labs(x = factors[1L], y = if (language == "pt") "Resposta estimada" else "Estimated response", caption = paste(unlist(lapply(note, strwrap, width = 80)), collapse = "\n")) + agri_theme()
  attr(p, "agri_graphics_table") <- tab
  attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("Factorial estimated means (%s) with pointwise %s%% confidence intervals and compact letters; shared letters do not establish equivalence. Colour: %s.",
    paste(factors, collapse = " x "), 100 * meta$confidence_level, spec$choice), spec, "factorial_means")
}

#' Export a scientific figure
#' @param plot Explicit ggplot object, not the last displayed plot.
#' @param path File path ending in pdf, svg, png, tif or tiff.
#' @param width,height Physical dimensions in centimetres.
#' @param dpi Raster resolution; not applicable to vector devices.
#' @param overwrite Permit replacing an existing file.
#' @return Invisibly, the normalized path of the saved figure.
#' @export
agri_save_plot <- function(plot, path, width = 18, height = 16, dpi = 600, overwrite = FALSE,
                           alt_text = NULL) {
  .gg_required()
  if (!inherits(plot, "ggplot")) .agri_abort("Supply an explicit ggplot object.")
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path) || grepl("%", path, fixed = TRUE) || !dir.exists(dirname(path)))
    .agri_abort("Supply a file path inside an existing directory.")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) .agri_abort("overwrite must be TRUE or FALSE.")
  if (dir.exists(path)) .agri_abort("Output path is a directory.")
  if (file.exists(path) && !overwrite) .agri_abort("Output exists; use overwrite = TRUE explicitly.")
  if (any(!vapply(list(width, height, dpi), function(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v > 0, logical(1))))
    .agri_abort("Dimensions and resolution must be positive finite scalars.")
  ext <- tolower(tools::file_ext(path)); if (ext == "tif") ext <- "tiff"
  if (!ext %in% c("pdf", "svg", "png", "tiff")) .agri_abort("Use PDF, SVG, PNG or TIFF.")
  if (ext %in% c("png", "tiff") && !capabilities(ext)) .agri_abort("Requested raster device is unavailable.")
  if (ext == "svg") .require_pkg("svglite", "SVG export")
  if (ext == "pdf" && !capabilities("cairo")) .agri_abort("Cairo PDF is required for Unicode letter export.")
  device <- if (ext == "pdf") grDevices::cairo_pdf else ext
  tmp <- tempfile(pattern = ".agri-figure-", tmpdir = dirname(path), fileext = paste0(".", ext))
  on.exit(unlink(tmp), add = TRUE)
  ggplot2::ggsave(tmp, plot = plot, device = device, width = width, height = height, units = "cm", dpi = dpi, bg = "white")
  if (!file.exists(tmp) || is.na(file.info(tmp)$size) || file.info(tmp)$size <= 0) .agri_abort("Graphics device did not produce a nonempty file.")
  if (!file.copy(tmp, path, overwrite = overwrite)) .agri_abort("Could not write figure to the requested path.")
  alt <- alt_text %||% attr(plot, "agri_alt_text") %||% plot$labels$alt
  if (!is.null(alt) && length(alt) == 1L && nzchar(alt)) {
    sidecar <- paste0(path, ".alt.txt")
    if (file.exists(sidecar) && !overwrite) .agri_abort("Alt-text sidecar exists; use overwrite = TRUE explicitly.")
    writeLines(alt, sidecar, useBytes = TRUE)
  }
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}
