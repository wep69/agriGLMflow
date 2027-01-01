# Graphics are downstream of inference. No model selection, refitting or
# simulation is performed here. Each requested output has an audit row.
.graphics_workflow_options <- function(args) {
  defaults <- list(language = "en", style = "points", show_data = TRUE, seed = 123L)
  if (length(args)) for (nm in names(args)) {
    if (is.null(args[[nm]])) .agri_abort("Graphics options cannot be NULL.")
    defaults[[nm]] <- args[[nm]]
  }
  defaults$language <- match.arg(defaults$language, c("en", "pt"))
  defaults$style <- match.arg(defaults$style, c("points", "bars", "boxplot", "violin"))
  if (!is.logical(defaults$show_data) || length(defaults$show_data) != 1L || is.na(defaults$show_data)) .agri_abort("show_data must be TRUE or FALSE.")
  z <- defaults$seed
  if (!is.numeric(z) || length(z) != 1L || !is.finite(z) || z < 0 || z != floor(z) || z > .Machine$integer.max) .agri_abort("Invalid graphics seed.")
  defaults
}

.graphics_stored_means <- function(result, specs, language) {
  tab <- result$table; meta <- result$inference
  if (identical(meta$engine, "VGAM") && "outcome" %in% names(tab))
    return(agri_plot_probabilities(result, specs, language = language))
  .gg_required()
  est <- intersect(c("response", "prob", "rate", "emmean", "estimate", "mu"), names(tab))
  if (length(specs) != 1L || !specs %in% names(tab) || length(est) != 1L ||
      !is.numeric(tab[[est]]) || anyNA(tab[[specs]]) || anyDuplicated(tab[[specs]]) ||
      any(!is.finite(tab[[est]]))) .agri_abort("No unique finite recorded scalar means.")
  ci <- .graphics_bounds(tab, nrow(tab))
  d <- data.frame(.g_x = tab[[specs]], .g_y = tab[[est]], .g_lo = ci$lo, .g_hi = ci$hi)
  have <- !is.na(ci$lo)
  pt <- language == "pt"
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[".g_x"]], y = .data[[".g_y"]])) +
    ggplot2::geom_point(colour = .agri_colour_spec(1L)$colours[1L], size = 2.5)
  if (any(have)) p <- p + ggplot2::geom_errorbar(data = d[have, , drop = FALSE],
    ggplot2::aes(ymin = .data[[".g_lo"]], ymax = .data[[".g_hi"]]), width = .12)
  note <- paste(.graphics_caption(meta, language, any(have), any(!have) && any(have), meta$interval_adjustment),
    .inference_text(meta$display_scale), .inference_text(meta$estimand_component), sep = "\n")
  p <- p + agri_theme() + ggplot2::labs(x = specs, y = if (pt) "Estimativa na escala registrada" else "Estimate on recorded scale", caption = note)
  attr(p, "agri_graphics_table") <- tab; attr(p, "agri_graphics_inference") <- meta
  .agri_finish_plot(p, sprintf("Stored estimated means by %s on the recorded scale with captioned intervals. Colour: palette=okabe_ito.", specs), .agri_colour_spec(1L), "stored_means")
}

.graphics_stored_residuals <- function(dg, prediction, language) {
  .gg_required()
  r <- dg$residuals$pearson
  if (!is.numeric(r) || !length(r) || !is.numeric(prediction) || !is.null(dim(prediction)) ||
      length(r) != length(prediction) || any(!is.finite(r)) || any(!is.finite(prediction)))
    .agri_abort("Aligned finite scalar predictions and Pearson residuals are required.")
  d <- data.frame(fitted = prediction, residual = r)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["fitted"]], y = .data[["residual"]])) +
    ggplot2::geom_point(colour = .agri_colour_spec(1L)$colours[1L]) + ggplot2::geom_hline(yintercept = 0, linetype = 2) + agri_theme() +
    ggplot2::labs(x = if (language == "pt") "Valor ajustado" else "Fitted value",
      y = if (language == "pt") "Res\u00edduo de Pearson" else "Pearson residual",
      caption = if (language == "pt") "Diagn\u00f3stico descritivo; valores armazenados." else "Descriptive diagnostic; stored values.")
  .agri_finish_plot(p, "Stored Pearson residuals against fitted values; descriptive diagnostic. Colour: palette=okabe_ito.", .agri_colour_spec(1L), "stored_residuals")
}

.workflow_graphics <- function(model, dg, prediction, means, contrasts, factorial, explicit, args, bootstrap = NULL) {
  opt <- .graphics_workflow_options(args)
  if (inherits(dg, "try-error")) dg <- NULL
  plots <- list(); ledger <- NULL; audit <- NULL
  add <- function(name, source, expr, unavailable = NULL) {
    status <- "created"; reason <- ""; warnings <- character()
    if (!is.null(unavailable)) { status <- "not_run"; reason <- unavailable } else {
      p <- tryCatch(withCallingHandlers(force(expr), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
      }), error = function(e) e)
      if (inherits(p, "error")) { status <- "failed"; reason <- conditionMessage(p) }
      else if (!inherits(p, "ggplot")) { status <- "failed"; reason <- "No ggplot returned." }
      else plots[[name]] <<- p
    }
    ledger <<- rbind(ledger, data.frame(figure = name, source = source, status = status,
      reason = reason, warnings = paste(unique(warnings), collapse = "; "), stringsAsFactors = FALSE))
    audit <<- .audit_add(audit, paste0("workflow/graphics/", name), status,
      paste(source, reason, paste(unique(warnings), collapse = "; ")), if (status == "failed") "error" else if (status != "created" || length(warnings)) "warning" else "info")
  }
  if (is.null(model)) {
    add("workflow", "selected_model", NULL, "No model selected.")
  } else {
    add("distribution", "observed response", agri_plot_distribution(model) + agri_theme())
    add("diagnostics", "stored residuals and predictions", .graphics_stored_residuals(dg, prediction, opt$language),
      if (is.null(dg) || inherits(dg, "try-error") || is.null(prediction)) "Stored diagnostics or predictions unavailable.")
    if (!is.null(means)) add("means", "stored means", .graphics_stored_means(means, model$design$treatment, opt$language))
    if (!is.null(contrasts)) add("contrasts", "stored contrasts", agri_plot_forest(contrasts, language = opt$language))
    if (!is.null(factorial)) {
      req <- factorial$request
      add("factorial", "stored factorial table", {
        p <- .graphics_factorial_table(model, factorial$table, req$factors,
          req$focal %||% req$factors, opt$style, opt$show_data, opt$language, opt$seed, req$offset)
        # The factorial caption prints the backend adjustment label, which is
        # "none" for single-test families even when an adjustment was
        # requested and applied; record that explicitly from stored metadata.
        meta <- attr(p, "agri_graphics_inference")
        label <- .graphics_adjustment_label(meta)
        if (!identical(label, meta$adjustment_reported %||% "not recorded"))
          p <- p + ggplot2::labs(caption = paste(p$labels$caption,
            paste(if (opt$language == "pt") "Ajuste dos testes" else "Test adjustment", label), sep = "\n"))
        p
      }, if (is.null(factorial$table)) factorial$reason)
    }
    if (!is.null(explicit)) add("explicit_contrasts", "stored explicit contrasts", agri_plot_forest(explicit$result, language = opt$language),
      if (!identical(explicit$status, "computed")) explicit$reason)
    if (!is.null(dg$DHARMa) || length(dg$VGAM$DHARMa$residuals)) {
      add("dharma_qq", "stored DHARMa", agri_plot_dharma(dg, "qq", opt$language))
      add("dharma_fitted", "stored DHARMa", agri_plot_dharma(dg, "fitted", opt$language))
    }
  }
  if (!is.null(bootstrap)) for (id in names(bootstrap$jobs)) {
    j <- bootstrap$jobs[[id]]
    op <- j$request$operation
    unavailable <- if (is.null(j$result)) j$status else if (op == "cld" && length(j$result$shared_matrices) > 12L) "Select families explicitly with agri_plot_cld_stability." else
      if (op != "cld" && ncol(j$bootstrap$matrix) > 12L) "Select estimands explicitly with agri_plot_bootstrap." else NULL
    add(paste0("bootstrap_", id), "stored bootstrap", if (op == "cld") agri_plot_cld_stability(j$result, language = opt$language) else
      agri_plot_bootstrap(j$bootstrap, language = opt$language), unavailable)
  }
  list(plots = plots, ledger = ledger, audit = audit)
}

#' Export a named collection of existing scientific plots
#' @param object Named list of ggplots, or an agri_workflow with figures.
#' @param directory Existing output directory.
#' @param formats Unique formats among pdf, svg, png and tiff (tif is an alias).
#' @param width,height Dimensions in centimetres.
#' @param dpi Raster resolution.
#' @param overwrite Permit replacement of existing files explicitly.
#' @return Data frame with one row per attempted file, including status and reason.
#' @export
agri_save_plots <- function(object, directory, formats = c("pdf", "svg", "png", "tiff"),
                            width = 18, height = 16, dpi = 600, overwrite = FALSE) {
  .gg_required()
  plots <- if (inherits(object, "agri_workflow")) object$figures else object
  nm <- names(plots)
  if (!is.list(plots) || !length(plots) || is.null(nm) || anyNA(nm) ||
      any(!grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", nm)) || anyDuplicated(tolower(nm)) ||
      any(grepl("^(CON|PRN|AUX|NUL|COM[0-9]|LPT[0-9])$", nm, ignore.case = TRUE)) ||
      !all(vapply(plots, inherits, logical(1), what = "ggplot"))) .agri_abort("Supply a nonempty list of ggplots with unique portable names.")
  if (!is.character(directory) || length(directory) != 1L || is.na(directory) || !dir.exists(directory) || grepl("%", directory, fixed = TRUE)) .agri_abort("Supply an existing output directory without percent signs.")
  if (!is.character(formats) || !length(formats) || anyNA(formats)) .agri_abort("Supply explicit output formats.")
  formats <- tolower(formats); formats[formats == "tif"] <- "tiff"
  if (anyDuplicated(formats) || any(!formats %in% c("pdf", "svg", "png", "tiff"))) .agri_abort("Use unique PDF, SVG, PNG or TIFF formats.")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) .agri_abort("overwrite must be TRUE or FALSE.")
  if (any(!vapply(list(width, height, dpi), function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0, logical(1)))) .agri_abort("Dimensions and resolution must be positive finite scalars.")
  out <- expand.grid(figure = nm, format = formats, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  out$path <- file.path(normalizePath(directory, winslash = "/", mustWork = TRUE), paste0(out$figure, ".", out$format))
  out$status <- "not_run"; out$reason <- ""; out$warnings <- ""; out$bytes <- NA_real_
  out$width_cm <- width; out$height_cm <- height; out$dpi <- ifelse(out$format %in% c("png", "tiff"), dpi, NA_real_)
  out$alt_text <- vapply(out$figure, function(nm) attr(plots[[nm]], "agri_alt_text") %||% NA_character_, character(1))
  out$colour_choice <- vapply(out$figure, function(nm) { z <- attr(plots[[nm]], "agri_plot_info"); if (is.null(z)) NA_character_ else z$colour_choice }, character(1))
  # Reject collisions before writing any file; never silently skip a target.
  if (any(dir.exists(out$path)) || (!overwrite && any(file.exists(out$path)))) .agri_abort("At least one output exists or is a directory; no batch files written.")
  for (i in seq_len(nrow(out))) {
    warnings <- character()
    z <- tryCatch(withCallingHandlers(agri_save_plot(plots[[out$figure[i]]], out$path[i], width, height, dpi, overwrite),
      warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }), error = function(e) e)
    out$warnings[i] <- paste(unique(warnings), collapse = "; ")
    if (inherits(z, "error")) { out$status[i] <- "failed"; out$reason[i] <- conditionMessage(z) }
    else { out$status[i] <- "saved"; out$path[i] <- z; out$bytes[i] <- file.info(z)$size }
  }
  out
}
