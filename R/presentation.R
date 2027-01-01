# Presentation layer (Fase G): colour safeguards, plot provenance/alt text,
# tidy/glance. Colour is never the sole encoding where categories are mapped:
# producers add shape/linetype/text/facets redundantly.

.agri_named_colours <- c(blue = "#0072B2", red = "#D55E00", vermillion = "#D55E00",
  green = "#009E73", orange = "#E69F00", purple = "#CC79A7", pink = "#CC79A7",
  sky = "#56B4E9", yellow = "#F0E442", black = "#000000", grey = "#666666",
  gray = "#666666", teal = "#009E73", navy = "#08306B", brown = "#8C510A")

.agri_palettes <- list(
  okabe_ito = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000", "#F0E442"),
  dark2 = c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666"),
  set2 = c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"),
  viridis = c("#440154", "#482777", "#3F4788", "#31688E", "#26828E", "#1F9E89", "#35B779", "#FDE725"),
  cividis = c("#00224E", "#123570", "#3B496C", "#575C6D", "#707173", "#8A8678", "#A69D75", "#FDE737"),
  plasma = c("#0D0887", "#41049D", "#6A00A8", "#8F0DA4", "#B12A90", "#CC4778", "#E16462", "#F0F921"),
  blues = c("#F7FBFF", "#DEEBF7", "#C6DBEF", "#9ECAE1", "#6BAED6", "#4292C6", "#2171B5", "#08306B"),
  greens = c("#F7FCF5", "#E5F5E0", "#C7E9C0", "#A1D99B", "#74C476", "#41AB5D", "#238B45", "#00441B"),
  oranges = c("#FFF5EB", "#FEE6CE", "#FDD0A2", "#FDAE6B", "#FD8D3C", "#F16913", "#D94801", "#7F2704"),
  blue_white_vermillion = c("#08306B", "#2171B5", "#6BAED6", "#DEEBF7", "#FFFFFF", "#FEE6CE", "#FDAE6B", "#D55E00", "#7F2704"),
  rdbu = c("#67001F", "#B2182B", "#D6604D", "#F4A582", "#FFFFFF", "#92C5DE", "#4393C3", "#2166AC", "#053061"),
  brbg = c("#543005", "#8C510A", "#BF812D", "#DFC27D", "#FFFFFF", "#80CDC1", "#35978F", "#01665E", "#003C30")
)
.agri_palette_kinds <- c(okabe_ito = "discrete", dark2 = "discrete", set2 = "discrete",
  viridis = "sequential", cividis = "sequential", plasma = "sequential",
  blues = "sequential", greens = "sequential", oranges = "sequential",
  blue_white_vermillion = "diverging", rdbu = "diverging", brbg = "diverging")

.agri_luminance <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  as.numeric(c(0.2126, 0.7152, 0.0722) %*% lin)
}

.agri_resolve_colour <- function(colour) {
  if (!is.character(colour) || length(colour) != 1L || is.na(colour) || !nzchar(colour))
    .agri_abort("colour must be one colour name or hexadecimal code.")
  key <- tolower(colour)
  if (key %in% names(.agri_named_colours)) return(unname(.agri_named_colours[key]))
  ok <- tryCatch({ grDevices::col2rgb(colour); TRUE }, error = function(e) FALSE)
  if (!ok) .agri_abort(sprintf("Unknown colour '%s'; use a name (blue, red, green, orange, purple, grey, black) or a hex code.", colour))
  # Normalise to hex so the recorded choice is unambiguous.
  z <- grDevices::col2rgb(colour)
  sprintf("#%02X%02X%02X", z[1L], z[2L], z[3L])
}

# Resolve a colour specification with safeguards. Returns list with colours,
# palette name/kind and the declared choice for provenance/alt text.
.agri_colour_spec <- function(n, palette = "okabe_ito", colour = NULL,
                              type = c("discrete", "sequential", "diverging")) {
  type <- match.arg(type)
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n != floor(n) || n < 1)
    .agri_abort("Number of colours must be a positive integer.")
  n <- as.integer(n)
  if (!is.null(colour)) {
    if (!identical(palette, "okabe_ito"))
      .agri_abort("Choose either a single colour or a palette, not both.")
    if (n > 1L)
      .agri_abort("A single colour cannot encode multiple categories (no silent recycling); choose a palette with enough colours.")
    hex <- .agri_resolve_colour(colour)
    return(list(colours = hex, palette = "single", kind = type, choice = paste0("colour=", colour, " (", hex, ")")))
  }
  if (is.character(palette) && length(palette) > 1L) {
    cols <- vapply(palette, .agri_resolve_colour, character(1))
    if (length(cols) < n)
      .agri_abort(sprintf("Supplied palette has %d colours for %d categories; colours are never recycled silently.", length(cols), n))
    cols <- cols[seq_len(n)]
    .agri_check_palette_kind(cols, type, "user palette")
    return(list(colours = unname(cols), palette = "user", kind = type,
                choice = paste0("palette=user[", paste(cols, collapse = ","), "]")))
  }
  if (!is.character(palette) || length(palette) != 1L || is.na(palette) ||
      !palette %in% names(.agri_palettes))
    .agri_abort(sprintf("palette must be one of: %s, or a character vector of colours.",
                        paste(names(.agri_palettes), collapse = ", ")))
  kind <- unname(.agri_palette_kinds[palette])
  if (type == "diverging" && kind != "diverging")
    .agri_abort(sprintf("Palette '%s' is %s, not diverging; diverging scales need a near-white centre (blue_white_vermillion, rdbu, brbg).", palette, kind))
  if (type == "sequential" && kind == "diverging")
    .agri_abort(sprintf("Palette '%s' is diverging; sequential scales need monotonic luminance.", palette))
  base <- .agri_palettes[[palette]]
  if (type == "discrete" && kind == "discrete") {
    if (n > length(base))
      .agri_abort(sprintf("Palette '%s' supports at most eight (%d) categories; use facets for additional levels (no silent recycling).", palette, length(base)))
    cols <- base[seq_len(n)]
  } else {
    # Sequential/diverging ramps are interpolated; luminance is checked below.
    cols <- grDevices::colorRampPalette(base)(n)
  }
  .agri_check_palette_kind(cols, type, palette)
  list(colours = cols, palette = palette, kind = type, choice = paste0("palette=", palette))
}

.agri_check_palette_kind <- function(cols, type, label) {
  lum <- .agri_luminance(cols)
  if (type == "sequential" && length(cols) > 1L &&
      !(all(diff(lum) <= 1e-9) || all(diff(lum) >= -1e-9)))
    .agri_abort(sprintf("Sequential palette '%s' does not have monotonic luminance.", label))
  if (type == "diverging") {
    mid <- lum[ceiling(length(lum) / 2)]
    if (length(cols) %% 2L == 0L || mid < 0.85)
      .agri_abort(sprintf("Diverging palette '%s' needs an odd number of colours with a near-white centre.", label))
    # Symmetry: luminance should fall away from the centre on both sides.
    half <- (length(lum) + 1L) / 2
    if (any(diff(lum[seq_len(half)]) < -1e-9) || any(diff(lum[half:length(lum)]) > 1e-9))
      .agri_abort(sprintf("Diverging palette '%s' luminance is not symmetric around its centre.", label))
  }
  invisible(TRUE)
}

#' Accessible colour palettes with safeguards
#'
#' @param n Number of colours.
#' @param palette Named palette (`"okabe_ito"` default, classic
#'   `"dark2"`/`"set2"`, modern sequential `"viridis"`/`"cividis"`/`"plasma"`,
#'   sequential `"blues"`/`"greens"`/`"oranges"`, diverging
#'   `"blue_white_vermillion"`/`"rdbu"`/`"brbg"`), or a character vector of
#'   colours (never recycled silently when too short).
#' @param colour A single colour (name such as `"blue"`/`"red"` or hex code)
#'   for single-series graphics; refused for multiple categories.
#' @param type `"discrete"`, `"sequential"` (monotonic luminance checked) or
#'   `"diverging"` (odd count, near-white centre, symmetric luminance).
#' @return Character vector of hexadecimal colours.
#' @export
agri_palette <- function(n = 8L, palette = "okabe_ito", colour = NULL,
                         type = c("discrete", "sequential", "diverging")) {
  # Preserve the historical contract: default discrete Okabe-Ito, 1-8 colours.
  .agri_colour_spec(n, palette = palette, colour = colour, type = match.arg(type))$colours
}

# Attach provenance + alt text to a finished plot. Alt text describes the
# estimand/scale/uncertainty and the colour choice; it travels in the ggplot
# labels (labs alt), an attribute, and agri_plot_info().
.agri_finish_plot <- function(p, alt, spec = NULL, kind = NA_character_) {
  if (!inherits(p, "ggplot")) return(p)
  info <- list(kind = kind, alt_text = alt,
               palette = if (is.null(spec)) NA_character_ else spec$palette,
               colour_choice = if (is.null(spec)) NA_character_ else spec$choice,
               colours = if (is.null(spec)) character() else spec$colours,
               caption = p$labels$caption %||% NA_character_)
  p <- p + ggplot2::labs(alt = alt)
  attr(p, "agri_plot_info") <- info
  attr(p, "agri_alt_text") <- alt
  p
}

#' Provenance and alternative text recorded for a plot
#' @param plot A ggplot produced by agriGLMflow.
#' @return List with kind, alt_text, palette, colour_choice, colours, caption.
#' @export
agri_plot_info <- function(plot) {
  info <- attr(plot, "agri_plot_info")
  if (is.null(info))
    .agri_abort("No agriGLMflow plot provenance recorded on this object.")
  info
}

#' Tidy a fitted model or recorded result
#' @param x An agri_model or agri_posthoc object.
#' @param conf.level Confidence level for Wald intervals (model coefficients).
#' @param ... Unused.
#' @return Data frame with term/estimate/std.error/statistic/p.value/
#'   conf.low/conf.high and labelled uncertainty (attributes).
#' @export
tidy <- function(x, ...) UseMethod("tidy")

#' One-row model/result summary
#' @param x An agri_model or agri_posthoc object.
#' @param ... Unused.
#' @return One-row data frame.
#' @export
glance <- function(x, ...) UseMethod("glance")

#' @export
tidy.agri_model <- function(x, conf.level = 0.95, ...) {
  if (length(list(...))) .agri_abort("Unused arguments to tidy().")
  if (!is.numeric(conf.level) || length(conf.level) != 1L || !is.finite(conf.level) ||
      conf.level <= 0 || conf.level >= 1) .agri_abort("conf.level must lie in (0, 1).")
  fit <- x$engine_fit
  co <- tryCatch(stats::coef(fit), error = function(e) NULL)
  if (is.null(co) || !length(co))
    .agri_abort("Coefficients are not extractable from this engine fit; use agri_means()/agri_contrasts() for recorded estimands.")
  if (is.matrix(co)) {
    term <- as.vector(outer(rownames(co) %||% seq_len(nrow(co)),
                            colnames(co) %||% seq_len(ncol(co)),
                            function(a, b) paste(a, b, sep = ":")))
    est <- as.numeric(co)
  } else {
    term <- names(co) %||% paste0("coef", seq_along(co))
    est <- as.numeric(co)
  }
  V <- tryCatch(stats::vcov(fit), error = function(e) NULL)
  se <- rep(NA_real_, length(est))
  if (!is.null(V) && is.matrix(V) && nrow(V) == length(est)) {
    d <- diag(V)
    ok <- is.finite(d) & d >= 0
    se[ok] <- sqrt(d[ok])
  }
  stat <- est / se
  df <- tryCatch(stats::df.residual(fit), error = function(e) NA_real_)
  use_t <- length(df) == 1L && is.finite(df) && df > 0 && identical(x$engine, "stats") &&
    inherits(fit, "lm") && !inherits(fit, "glm")
  p <- if (use_t) 2 * stats::pt(-abs(stat), df = df) else 2 * stats::pnorm(-abs(stat))
  crit <- if (use_t) stats::qt(1 - (1 - conf.level) / 2, df = df) else stats::qnorm(1 - (1 - conf.level) / 2)
  out <- data.frame(term = term, estimate = est, std.error = se, statistic = stat,
                    p.value = p, conf.low = est - crit * se, conf.high = est + crit * se,
                    stringsAsFactors = FALSE)
  attr(out, "uncertainty") <- list(
    interval = sprintf("Wald %s interval on the coefficient (link) scale", if (use_t) "t" else "normal"),
    conf.level = conf.level, engine = x$engine, family = x$family,
    note = "Coefficients are link-scale; use agri_means()/agri_contrasts() for response-scale estimands with recorded adjustment.")
  out
}

#' @export
tidy.agri_posthoc <- function(x, ...) {
  if (length(list(...))) .agri_abort("Unused arguments to tidy().")
  tab <- x$table
  if (!is.data.frame(tab) || !nrow(tab)) .agri_abort("No recorded posthoc table.")
  out <- tab
  rename <- c(SE = "std.error", lower.CL = "conf.low", upper.CL = "conf.high",
              asymp.LCL = "conf.low", asymp.UCL = "conf.high")
  for (old in names(rename)) if (old %in% names(out) && !rename[[old]] %in% names(out))
    names(out)[names(out) == old] <- rename[[old]]
  if (!"estimate" %in% names(out)) {
    est <- intersect(c("response", "prob", "rate", "emmean", "mu", "ratio", "odds.ratio"), names(out))
    if (length(est) == 1L) names(out)[names(out) == est] <- "estimate"
  }
  attr(out, "uncertainty") <- list(
    operation = x$inference$operation, adjustment = x$inference$adjustment_reported,
    display_scale = x$inference$display_scale, test_scale = x$inference$test_scale,
    estimand = x$inference$estimand$footnote %||% x$inference$estimand_component,
    note = "Recorded table renamed only; no recalculation.")
  out
}

#' @export
glance.agri_model <- function(x, ...) {
  if (length(list(...))) .agri_abort("Unused arguments to glance().")
  fit <- x$engine_fit
  grab <- function(expr) tryCatch({ z <- expr; if (length(z) == 1L && is.numeric(z)) as.numeric(z) else NA_real_ },
                                  error = function(e) NA_real_)
  ll <- grab(as.numeric(stats::logLik(fit)))
  data.frame(engine = x$engine, family = x$family, link = x$link %||% NA_character_,
             nobs = grab(stats::nobs(fit)), df.residual = grab(stats::df.residual(fit)),
             logLik = ll, AIC = grab(stats::AIC(fit)), BIC = grab(stats::BIC(fit)),
             deviance = grab(stats::deviance(fit)),
             admissible = .model_admissible(x),
             stringsAsFactors = FALSE)
}

#' @export
glance.agri_posthoc <- function(x, ...) {
  if (length(list(...))) .agri_abort("Unused arguments to glance().")
  data.frame(operation = x$inference$operation %||% NA_character_,
             rows = if (is.data.frame(x$table)) nrow(x$table) else NA_integer_,
             adjustment = x$inference$adjustment_reported %||% NA_character_,
             display_scale = .inference_text(x$inference$display_scale),
             test_scale = .inference_text(x$inference$test_scale),
             alpha = x$inference$alpha %||% NA_real_,
             confidence_level = x$inference$confidence_level %||% NA_real_,
             stringsAsFactors = FALSE)
}

print.agri_publication_tables <- function(x, ...) {
  cat("<agri_publication_tables> style:", x$style %||% "full", "| language:", x$language, "\n")
  for (id in names(x$tables)) {
    cat("\n--", id, "(", x$tables[[id]]$kind, ") --\n")
    print(x$tables[[id]]$display, row.names = FALSE)
    if (length(x$tables[[id]]$notes)) cat(paste0(" ", x$tables[[id]]$notes, collapse = "\n"), "\n")
  }
  invisible(x)
}
print.agri_bootstrap <- function(x, ...) {
  cat("<agri_bootstrap> replicates:", x$successful, "/", x$R,
      "| interval status:", x$interval_status %||% "not recorded", "\n")
  invisible(x)
}
print.agri_cv <- function(x, ...) {
  cat("<agri_cv>\n"); if (!is.null(x$table)) print(x$table, row.names = FALSE); invisible(x)
}
print.agri_multiresponse <- function(x, ...) {
  cat("<agri_multiresponse> responses:", paste(x$responses, collapse = ", "), "\n"); invisible(x)
}
