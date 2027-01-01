#' Display stored bootstrap distributions without recomputing inference
#' @param object An agri_bootstrap result, not compact-letter decision draws.
#' @param estimands Optional character vector of target column identifiers.
#'   At most twelve targets per graphic; select explicitly for larger results.
#' @param language Label language.
#' @return A ggplot object showing the empirical distribution and original target.
#' @export
agri_plot_bootstrap <- function(object, estimands = NULL, language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  spec <- .agri_colour_spec(1L, palette = palette, colour = colour)
  .gg_required(); language <- match.arg(language); pt <- language == "pt"
  if (!inherits(object, "agri_bootstrap") || identical(object$estimand_request$operation, "cld"))
    .agri_abort("Supply continuous or numeric bootstrap estimands, not letter decisions.")
  M <- object$matrix
  if (!is.matrix(M) || !nrow(M) || any(!is.finite(M)) || nrow(M) != object$successful ||
      is.null(colnames(M)) || anyDuplicated(colnames(M)) || length(object$target) != ncol(M) ||
      !identical(rownames(M), as.character(object$ledger$replicate[object$ledger$status == "ok"])))
    .agri_abort("Finite aligned stored bootstrap draws required.")
  ids <- estimands %||% colnames(M)
  if (!is.character(ids) || !length(ids) || length(ids) > 12L || anyNA(ids) || anyDuplicated(ids) || !all(ids %in% colnames(M)))
    .agri_abort("Select one to twelve unique stored estimand identifiers.")
  d <- data.frame(estimand = rep(ids, each = nrow(M)), value = as.numeric(M[, ids, drop = FALSE]))
  t <- data.frame(estimand = ids, value = as.numeric(object$target[match(ids, colnames(M))]))
  note <- paste(sprintf(if (pt) "R\u00e9plicas v\u00e1lidas %d/%d. %s." else "Valid replicates %d/%d. %s.",
    object$successful, object$R, object$interval_status),
    if (pt) "Distribui\u00e7\u00e3o emp\u00edrica condicional \u00e0s r\u00e9plicas v\u00e1lidas; linha indica estimativa original. N\u00e3o representa teste ou IC." else
      "Empirical distribution conditional on successful replicates; line marks original estimate. Not a test or confidence interval.")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]])) + ggplot2::stat_ecdf(geom = "step", colour = spec$colours[1L]) +
    ggplot2::geom_vline(data = t, ggplot2::aes(xintercept = .data[["value"]]), linetype = 2) +
    ggplot2::facet_wrap(stats::as.formula("~ estimand"), scales = "free_x") + agri_theme() +
    ggplot2::labs(x = if (pt) "Estimativa" else "Estimate", y = if (pt) "Frequ\u00eancia acumulada" else "Empirical cumulative frequency", caption = note)
  .agri_finish_plot(p, sprintf("Empirical bootstrap distribution for %d estimand(s), %d/%d valid replicates; dashed line marks the original estimate. Not a test or confidence interval. Colour: %s.", length(ids), object$successful, object$R, spec$choice), spec, "bootstrap_ecdf")
}

#' Display stored pairwise compact-letter stability
#' @param object An agri_cld_stability result.
#' @param families Optional character vector of recorded family identifiers.
#'   Select at most twelve families per graphic.
#' @param language Label language.
#' @return A ggplot heatmap; missing values remain missing, not zero.
#' @export
agri_plot_cld_stability <- function(object, families = NULL, language = c("en", "pt"), palette = "blues", colour = NULL) {
  .gg_required(); language <- match.arg(language); pt <- language == "pt"
  if (!inherits(object, "agri_cld_stability")) .agri_abort("Supply a stored agri_cld_stability result.")
  M <- object$shared_matrices; ids <- families %||% names(M)
  if (!is.character(ids) || !length(ids) || length(ids) > 12L || anyNA(ids) || anyDuplicated(ids) || !all(ids %in% names(M)))
    .agri_abort("Select one to twelve unique recorded families.")
  d <- do.call(rbind, lapply(ids, function(id) {
    m <- M[[id]]
    if (!is.matrix(m) || !is.numeric(m) || !identical(rownames(m), colnames(m)) ||
        any(!is.na(m) & (!is.finite(m) | m < 0 | m > 1))) .agri_abort("Invalid stored sharing matrix.")
    z <- expand.grid(level_1 = rownames(m), level_2 = colnames(m), stringsAsFactors = FALSE)
    z$frequency <- as.numeric(m); z$family_id <- id; z
  }))
  b <- object$bootstrap
  note <- paste(sprintf(if (pt) "R\u00e9plicas v\u00e1lidas %d/%d." else "Valid replicates %d/%d.", b$successful, b$R),
    if (pt) "Frequ\u00eancias descritivas de compartilhamento; n\u00e3o s\u00e3o valores de P nem equival\u00eancia. Cinza indica indisponibilidade." else
      "Descriptive sharing frequencies, not P values or equivalence. Grey indicates unavailable results.")
  spec <- .agri_colour_spec(9L, palette = palette, colour = colour, type = "sequential")
  d$.g_label <- ifelse(is.na(d$frequency), "NA", formatC(d$frequency, digits = 2, format = "f"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["level_1"]], y = .data[["level_2"]], fill = .data[["frequency"]])) +
    ggplot2::geom_tile(colour = "white") + ggplot2::geom_text(ggplot2::aes(label = .data[[".g_label"]]), size = 3) + ggplot2::facet_wrap(stats::as.formula("~ family_id"), scales = "free") +
    ggplot2::scale_fill_gradientn(colours = spec$colours, limits = c(0, 1), na.value = "grey70") +
    agri_theme() + ggplot2::labs(x = if (pt) "N\u00edvel" else "Level", y = if (pt) "N\u00edvel" else "Level", fill = if (pt) "Frequ\u00eancia" else "Frequency", caption = note)
  .agri_finish_plot(p, sprintf("Compact-letter sharing frequencies for %d famil%s, printed in each cell (not colour alone); descriptive, not P values or equivalence. Colour: %s (sequential, monotonic luminance).", length(ids), if (length(ids)==1L) "y" else "ies", spec$choice), spec, "cld_stability")
}
