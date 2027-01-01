#' Plot recorded across-response decisions or response-specific contrasts
#' @param object Recorded agri_multiresponse object.
#' @param type Significance map or a list of response-specific forest plots.
#' @param adjustment Recorded response adjustment; defaults to the stored adjustment for the significance map.
#' @param language Display language.
#' @return For significance, a ggplot with one tile per planned hypothesis and
#'   neutral tiles for unavailable decisions. For forest, a named list of plots
#'   and a ledger. Forest axes are separate because effect sizes can have
#'   different units, links or null values.
#' @export
agri_plot_multiresponse <- function(object, type = c("significance", "forest"), adjustment = NULL,
    language = c("en", "pt"), palette = "okabe_ito", colour = NULL) {
  .gg_required(); type <- match.arg(type); language <- match.arg(language); pt <- language == "pt"
  if (!inherits(object, "agri_multiresponse")) .agri_abort("Expected an agri_multiresponse object.")
  if (type == "forest") {
    plots <- list(); rows <- list()
    for (nm in object$responses) {
      w <- object$results[[nm]]
      z <- if (.multiresponse_view_ok(object, nm) && identical(w$explicit_contrasts$status, "computed"))
        tryCatch(agri_plot_forest(w$explicit_contrasts$result, language, palette = palette, colour = colour), error = identity) else NULL
      status <- if (is.null(z)) "unavailable" else if (inherits(z, "error")) "failed" else "created"
      if (status == "created") plots[[nm]] <- z + ggplot2::labs(title = nm)
      rows[[nm]] <- data.frame(response = nm, status = status,
        reason = if (inherits(z, "error")) conditionMessage(z) else if (is.null(z)) "No complete explicit contrasts." else "Original within-response contrasts and intervals.")
    }
    return(list(plots = plots, ledger = do.call(rbind, unname(rows))))
  }
  if (is.null(adjustment)) adjustment <- object[["adjustment", exact = TRUE]]
  .multiresponse_check_adjustment(object, adjustment)
  d <- adjustment$table
  decision <- ifelse(is.na(d$reject_across), "unavailable", ifelse(d$reject_across, "rejected", "not_rejected"))
  d$.map_decision <- factor(decision, levels = c("rejected", "not_rejected", "unavailable"))
  d$.map_hypothesis <- factor(d$hypothesis, levels = rev(d$hypothesis))
  d$.map_response <- factor(d$response, levels = object$responses)
  d$.map_label <- ifelse(is.na(d$p.value.across), if (pt) "ND" else "NA",
    ifelse(d$p.value.across < .0001, "<0.0001", formatC(d$p.value.across, digits = 4, format = "f")))
  labs <- if (pt) c("Rejeitada", "Nao rejeitada", "Indisponivel") else c("Rejected", "Not rejected", "Unavailable")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[".map_response"]], y = .data[[".map_hypothesis"]])) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data[[".map_decision"]]), colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data[[".map_label"]]), colour = "black") +
    ggplot2::scale_fill_manual(values = c(rejected = .agri_colour_spec(3L, palette = palette, colour = colour)$colours[2L], not_rejected = .agri_colour_spec(3L, palette = palette, colour = colour)$colours[1L], unavailable = "#D9D9D9"),
      breaks = levels(d$.map_decision), labels = labs, drop = FALSE) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::labs(x = if (pt) "Resposta" else "Response", y = if (pt) "Hipotese planejada" else "Planned hypothesis", fill = NULL,
      subtitle = paste(adjustment$family_id, adjustment$adjust, "alpha =", adjustment$alpha),
      caption = if (pt) "P ajustado entre respostas. Espacos vazios: pares resposta-hipotese nao planejados. ND: decisao indisponivel. Nao rejeitar nao implica equivalencia." else
        "Across-response adjusted P. Blank cells: unplanned response-hypothesis combinations. NA: unavailable decision. Non-rejection is not equivalence.") + agri_theme()
  attr(p, "agri_graphics_table") <- adjustment$table
  spec <- .agri_colour_spec(3L, palette = palette, colour = colour)
  .agri_finish_plot(p, sprintf("Across-response significance map (%s, alpha = %s); adjusted P printed in each cell, so decisions are not encoded by colour alone. Non-rejection is not equivalence. Colour: %s.", adjustment$adjust, adjustment$alpha, spec$choice), spec, "multiresponse_significance")
}
