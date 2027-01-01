# Publication views never recalculate inference or modify the source table.
.publication_p_columns <- function(nm) {
  intersect(nm, c("p.value", "p.value.adj", "p.value.holm", "p.value.raw",
    "p.value.within", "p.value.across", "p.value.adjusted", "p.value.exploratory", "p_raw", "p_adjusted", "p_value", "p_value_adj", "Pr(>F)", "Pr(>Chi)", "Pr(>|z|)", "Pr(>|t|)"))
}

.publication_format <- function(tab, digits, p_digits, language) {
  statcols <- c("estimate", "response", "emmean", "prob", "rate", "mu", "probability", "SE", "std.error",
    "lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL", "lower", "upper", "ratio", "odds.ratio",
    "deviance", "mean_deviance", "statistic", "percent_deviance", "df", "df_den", "t.ratio", "z.ratio",
    "logLik", "AIC", "BIC", "GAIC", "delta_AIC", "observed", "fitted", "mean_error", "mean_squared_error",
    "bias", "z0", "acceleration", "success_rate", "rejection_frequency", "shared_frequency", "mcse", "rejection_min", "rejection_max", "tail_lower", "tail_upper", "Std. Error", "Estimate", "F value", "Chisq", "Deviance", "Resid. Dev", "Mean Sq", "Sum Sq")
  sep <- if (language == "pt") "," else "."
  num <- function(z, d) formatC(z, digits = d, format = "f", decimal.mark = sep)
  # Adaptive magnitude rounding: keep `digits` significant decimals for
  # ordinary magnitudes, more decimals for tiny values (never 0.000 for a
  # nonzero probability), fewer for very large values.
  adaptive <- function(z, d) {
    vapply(z, function(v) {
      if (!is.finite(v)) return(as.character(v))
      if (v == 0) return(num(0, d))
      a <- abs(v)
      dec <- if (a < 10^(-d)) min(8L, max(d, ceiling(-log10(a)) + 1L))
             else if (a >= 10000) 0L else if (a >= 1000) 1L else d
      formatC(v, digits = dec, format = "f", decimal.mark = sep)
    }, character(1))
  }
  out <- lapply(names(tab), function(nm) {
    x <- tab[[nm]]
    base_nm <- sub("^r[0-9]+__", "", nm)
    if (!is.atomic(x) || !is.null(dim(x))) .agri_abort("Publication tables require scalar columns; inspect the original object for nested data.")
    y <- as.character(x)
    if (is.numeric(x) && base_nm %in% .publication_p_columns(base_nm)) {
      good <- is.finite(x) & x >= 0 & x <= 1
      y[!is.na(x) & !good] <- "INVALID"
      y[good] <- num(x[good], p_digits)
      small <- good & x < 10^(-p_digits)
      y[small] <- paste0("<", num(10^(-p_digits), p_digits))
    } else if (is.numeric(x) && base_nm %in% statcols) {
      good <- is.finite(x)
      y[good] <- adaptive(x[good], digits)
      if (base_nm %in% c("df", "df_den")) {
        whole <- good & x == trunc(x)
        y[whole] <- format(x[whole], trim = TRUE, scientific = FALSE)
      }
    }
    y[is.na(x)] <- if (language == "pt") "ND" else "NA"
    y
  })
  names(out) <- names(tab)
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE, row.names = rownames(tab))
}

.publication_notes <- function(meta, model, language, kind) {
  pt <- language == "pt"
  field <- function(pt_name, en_name, value) {
    if (is.null(value) || !length(value) || all(is.na(value))) return(character())
    paste0(if (pt) pt_name else en_name, ": ", .inference_text(value), ".")
  }
  c(field("Motor", "Engine", meta$engine %||% model$engine),
    field("Fam\u00edlia", "Family", meta$family %||% model$family),
    field("Liga\u00e7\u00e3o registrada", "Recorded link", meta$link %||% meta$link_requested %||% model$link),
    field("Tipo de hip\u00f3tese", "Hypothesis type", if (kind == "anodev") meta$type else NULL),
    field("Teste ou m\u00e9todo registrado", "Recorded test or method", meta$test %||% meta$method),
    field("Componente", "Component", meta$estimand_component %||% meta$component),
    field("Escala de apresenta\u00e7\u00e3o", "Display scale", meta$display_scale),
    field("Escala do teste", "Test scale", meta$test_scale),
    field("Estimando", "Estimand", meta$target %||% meta$random_effect_target),
    field("Defini\u00e7\u00e3o da deviance", "Deviance definition", meta$deviance_definition),
    field("Dispers\u00e3o", "Dispersion", meta$dispersion),
    field("Ajuste registrado de P", "Recorded P adjustment", meta$adjustment_reported),
    field("Escopo", "Scope", meta$family_scope %||% meta$adjustment_scope %||% meta$multiplicity),
    field("Alfa", "Alpha", meta$alpha),
    field("N\u00edvel de confian\u00e7a", "Confidence level", meta$confidence_level %||% meta$level),
    field("Ajuste dos intervalos", "Interval adjustment", meta$interval_adjustment),
    field("Graus de liberdade registrados", "Recorded degrees of freedom", meta$test_df %||% meta$df),
    field("Simula\u00e7\u00f5es", "Simulations", meta$nsim %||% meta$draws),
    field("Semente", "Seed", meta$seed), field("Vers\u00e3o do diagn\u00f3stico", "Diagnostic version", meta$version),
    field("Modo de simula\u00e7\u00e3o", "Simulation mode", meta$mode),
    meta$notes, meta$warnings, meta$note, meta$interpretation, meta$interval_note,
    meta$uncertainty, meta$backend_annotations, meta$message,
    if (is.null(meta$interval_adjustment) && !is.null(meta$confidence_level)) if (pt) "Ajuste dos intervalos n\u00e3o especificado nos metadados; consultar a sa\u00edda original." else "Interval adjustment not specified in metadata; consult the original output.",
    if (kind == "letters") if (pt) "Letras iguais indicam aus\u00eancia de diferen\u00e7a detectada, n\u00e3o equival\u00eancia. N\u00e3o comparar alfabetos ou fam\u00edlias distintas." else "Shared letters indicate no detected difference, not equivalence. Do not compare different alphabets or families.",
    if (kind == "diagnostics") if (pt) "Diagn\u00f3sticos explorat\u00f3rios; n\u00e3o selecionam modelos." else "Exploratory diagnostics; no model selection.",
    if (kind == "comparison") if (pt) "Crit\u00e9rios de informa\u00e7\u00e3o s\u00e3o descritivos; n\u00e3o certificam comparabilidade nem selecionam automaticamente o modelo." else "Information criteria are descriptive; they certify neither comparability nor automatic model selection.",
    if (pt) "ND = indispon\u00edvel ou ausente na sa\u00edda original; n\u00e3o implica aus\u00eancia de efeito. A formata\u00e7\u00e3o n\u00e3o altera os c\u00e1lculos. Notas do motor podem permanecer no idioma original." else "NA = unavailable or missing in the original output; does not imply no effect. Formatting does not change calculations. Backend notes retain their original language.")
}


# Journal view: merge estimate + interval into "Estimate [CI]", drop SE and
# separate limits, keep every other recorded column. Formatting only.
.publication_journal <- function(tab, view, meta, language) {
  est <- intersect(c("estimate", "response", "emmean", "prob", "rate", "mu", "ratio", "odds.ratio", "probability"), names(tab))
  lo <- intersect(c("lower.CL", "asymp.LCL", "lower", "conf.low"), names(tab))
  hi <- intersect(c("upper.CL", "asymp.UCL", "upper", "conf.high"), names(tab))
  if (length(est) != 1L || length(lo) != 1L || length(hi) != 1L) return(NULL)
  level <- meta$confidence_level %||% meta$level
  pct <- if (length(level) == 1L && is.finite(level)) paste0(100 * level, "% ") else ""
  merged <- ifelse(is.na(tab[[est]]) | is.na(tab[[lo]]) | is.na(tab[[hi]]),
                   view[[est]],
                   paste0(view[[est]], " [", view[[lo]], "; ", view[[hi]], "]"))
  drop <- c(lo, hi, intersect(c("SE", "std.error", "Std. Error"), names(tab)))
  keep <- setdiff(names(tab), drop)
  out <- view[keep]
  out[[est]] <- merged
  headers <- stats::setNames(keep, keep)
  headers[[est]] <- if (language == "pt") paste0("Estimativa [IC ", pct, "]") else paste0("Estimate [", pct, "CI]")
  list(display = out, headers = headers, estimate_column = est)
}

#' Prepare publication tables from recorded results
#' @param object An agri_multiresponse, agri_response_adjustment, agri_workflow, agri_posthoc, agri_model_set, agri_family_scan,
#'   agri_diagnostics, or a recorded data frame (Anodev, letters, distributional predictions or GAIC).
#' @param language Language of generated notes and numeric display (en or pt).
#' @param digits Decimal places for recognized numerical statistics.
#' @param p_digits Decimal places for recognized P-value columns.
#' @return Named list of tables. Each has data (original), display (character),
#'   headers (named labels), notes, metadata and kind. Ledger records unavailable outputs.
#' @export
agri_publication_tables <- function(object, language = c("en", "pt"), digits = 3L, p_digits = 4L,
                                   style = c("full", "journal", "compact")) {
  language <- match.arg(language); style <- match.arg(style)
  for (d in list(digits, p_digits)) if (!is.numeric(d) || length(d) != 1L || !is.finite(d) || d != floor(d) || d < 1L || d > 12L)
    .agri_abort("digits and p_digits must be integers from 1 to 12.")
  pt <- language == "pt"
  tables <- list(); ledger <- list()
  add <- function(id, tab, kind, meta = NULL, model = NULL, reason = NULL) {
    if (is.null(tab) || !is.data.frame(tab) || !nrow(tab)) {
      ledger[[id]] <<- data.frame(table = id, status = "unavailable", rows = 0L,
        reason = reason %||% "No recorded tabular result.", stringsAsFactors = FALSE)
      return(invisible(NULL))
    }
    meta <- meta %||% attr(tab, "agri_inference") %||% attr(tab, "agri_anodev") %||%
      attr(tab, "agri_distribution") %||% attr(tab, "agri_gaic") %||% list()
    labels <- stats::setNames(names(tab), names(tab))
    if (!pt) {
      dict <- c(estimate = "Estimate", emmean = "Estimated mean", response = "Estimated response",
        prob = "Probability", rate = "Rate", ratio = "Ratio", odds.ratio = "Odds ratio",
        SE = "SE", std.error = "SE", lower.CL = "Lower limit", upper.CL = "Upper limit",
        asymp.LCL = "Lower limit", asymp.UCL = "Upper limit", p.value = "P",
        p.value.adj = "Adjusted P", p.value.raw = "Raw P", contrast = "Contrast",
        df = "df", df_den = "Denominator df", statistic = "Statistic",
        source = "Source of variation", deviance = "Deviance", outcome = "Category",
        parameter = "Parameter", status = "Status", reason = "Reason")
      j <- intersect(names(dict), names(labels)); labels[j] <- dict[j]
    }
    if (pt) {
      dict <- c(source = "Fonte de varia\u00e7\u00e3o", df = "GL", df_den = "GL denominador", deviance = "Deviance",
        mean_deviance = "Deviance m\u00e9dia", statistic = "Estat\u00edstica", percent_deviance = "Deviance (%)",
        estimate = "Estimativa", emmean = "M\u00e9dia estimada", SE = "Erro padr\u00e3o", lower.CL = "Limite inferior",
        upper.CL = "Limite superior", p.value = "P", p.value.adj = "P ajustado", p.value.raw = "P bruto",
        contrast = "Contraste", parameter = "Par\u00e2metro", outcome = "Categoria", status = "Situa\u00e7\u00e3o", reason = "Motivo")
      j <- intersect(names(dict), names(labels)); labels[j] <- dict[j]
    }
    # Original names and row names remain stable for downstream joins and export.
    prepared <- tryCatch({
      if (!ncol(tab) || anyDuplicated(names(tab)) || anyNA(names(tab)) || any(!nzchar(names(tab))))
        .agri_abort("Publication columns must have unique nonempty identifiers.")
      list(view = .publication_format(tab, digits, p_digits, language),
           notes = .publication_notes(meta, model, language, kind))
    }, error = identity)
    if (inherits(prepared, "error")) {
      ledger[[id]] <<- data.frame(table = id, status = "failed", rows = nrow(tab),
        reason = conditionMessage(prepared), stringsAsFactors = FALSE)
      return(invisible(NULL))
    }
    view <- prepared$view; notes <- prepared$notes
    if (style == "journal") {
      j <- .publication_journal(tab, view, meta, language)
      if (!is.null(j)) {
        # Keep Portuguese labels for retained columns where defined.
        keep_labels <- labels[names(j$display)]
        keep_labels[[j$estimate_column]] <- j$headers[[j$estimate_column]]
        view <- j$display; labels <- keep_labels
        notes <- c(notes, if (pt) "Estilo journal: Estimativa [IC]; erro padr\u00e3o e limites separados omitidos da exibi\u00e7\u00e3o (dados originais intactos)."
                   else "Journal style: Estimate [CI]; standard error and separate limits omitted from display (original data intact).")
      } else {
        notes <- c(notes, if (pt) "Estilo journal solicitado, mas sem coluna estimativa/IC identific\u00e1vel; exibi\u00e7\u00e3o completa mantida."
                   else "Journal style requested but no identifiable estimate/CI columns; full display retained.")
      }
    }
    if (style == "compact") {
      drop <- intersect(c("SE", "std.error", "df", "df_den", "statistic", "t.ratio", "z.ratio"), names(view))
      if (length(drop)) { view <- view[setdiff(names(view), drop)]; labels <- labels[names(view)] }
    }
    tables[[id]] <<- list(data = tab, display = view, headers = labels,
      notes = unique(as.character(notes[!is.na(notes) & nzchar(notes)])), metadata = meta, kind = kind)
    ledger[[id]] <<- data.frame(table = id, status = "recorded", rows = nrow(tab),
      reason = "Formatting only; inferential row status retained.", stringsAsFactors = FALSE)
  }
  add_anova <- function(tab, model = NULL) {
    # Native ANOVA row names are preserved, not inferred or discarded.
    add("anodev", tab, "anodev", model = model)
  }
  add_diagnostics <- function(d) {
    if (is.null(d)) { add("diagnostics", NULL, "diagnostics"); return(invisible(NULL)) }
    m <- d$model
    scalar <- function(x) if (is.numeric(x) && length(x) == 1L) x else NA_real_
    st <- function(x) if (is.character(x) && length(x) == 1L) x else NA_character_
    add("diagnostics", data.frame(diagnostic = c("overall", "convergence", "dispersion", "zeros", "observed_zero_fraction", "expected_zero_fraction"),
      status = c(st(d$overall), st(d$convergence$status), st(d$dispersion$status), st(d$zeros$status), NA_character_, NA_character_),
      estimate = c(NA_real_, NA_real_, scalar(d$dispersion$ratio), NA_real_, scalar(d$zeros$observed_fraction), scalar(d$zeros$expected_fraction))),
      "diagnostics", list(notes = d$messages), m)
    dh <- d$DHARMa_details
    add("dharma", dh$tests, "diagnostics", dh[setdiff(names(dh), "tests")], m, dh$message %||% dh$status)
    v <- d$VGAM$DHARMa
    if (!is.null(v)) add("dharma_category", v$tests, "diagnostics", v[setdiff(names(v), c("tests", "residuals"))], m, v$note %||% v$status)
    if (!is.null(d$VGAM$category)) add("category_calibration", d$VGAM$category$calibration, "diagnostics", list(note = d$VGAM$category$note), m)
    for (k in c("DHARMa_temporal", "DHARMa_spatial")) {
      dep <- d$dependence[[k]]
      if (!is.null(dep) && !identical(dep$status, "not_requested")) {
        add(tolower(k), data.frame(status = st(dep$status), statistic = scalar(dep$statistic), p.value = scalar(dep$p.value)),
          "diagnostics", list(note = dep$note, warnings = dep$warnings, method = dep$method), m)
      }
    }
  }
  add_posthoc <- function(id, x, kind) {
    meta <- x$inference %||% attr(x$table, "agri_inference") %||% list()
    meta$note <- unique(c(meta$note, x$note))
    add(id, x$table, kind, meta, x$object %||% x$result$object, x$reason)
    bl <- attr(x$table, "agri_bootstrap_ledger")
    if (!is.null(bl)) add(paste0(id, "_bootstrap_ledger"), bl, "audit")
  }
  if (inherits(object, "agri_multiresponse"))
    return(agri_multiresponse_tables(object, language = language, digits = digits, p_digits = p_digits, style = style))
  if (inherits(object, "agri_response_adjustment")) {
    add("across_response_tests", object$table, "contrasts", list(notes = object$notes, alpha = object$alpha,
      adjustment_reported = object$adjust, family_scope = object$family_id))
    add("across_response_audit", object$audit, "audit")
  } else if (inherits(object, "agri_workflow")) {
    m <- object$selected_model
    add_anova(object$anova, m)
    add_posthoc("means", object$means, "means")
    add_posthoc("contrasts", object$contrasts, "contrasts")
    add_posthoc("trends", object$trends, "contrasts")
    if (!is.null(object$factorial)) {
      f <- object$factorial
      add("factorial", f$table, "letters", f$inference, m, f$reason)
      add("factorial_families", f$families, "audit", f$inference, m, f$reason)
      add("factorial_pairs", f$pair_ledger, "audit", list(note = f$inference$pair_ledger_note), m, f$reason)
    }
    if (!is.null(object$explicit_contrasts)) add_posthoc("explicit_contrasts", object$explicit_contrasts, "contrasts")
    if (!is.null(object$bootstrap)) {
      add("bootstrap_jobs", object$bootstrap$ledger, "audit")
      for (id in names(object$bootstrap$jobs)) {
        j <- object$bootstrap$jobs[[id]]; key <- paste0("bootstrap_", id)
        add(paste0(key, "_result"), j$table, "recorded", j$inference, m, j$status)
        add(paste0(key, "_replicates"), attr(j$table, "agri_bootstrap_ledger") %||% j$bootstrap$ledger, "audit")
        if (!is.null(j$bootstrap$estimand_map)) add(paste0(key, "_estimands"), j$bootstrap$estimand_map, "audit")
        jk <- attr(j$table, "agri_jackknife_ledger")
        if (!is.null(jk)) add(paste0(key, "_jackknife"), jk, "audit")
      }
    }
    add("family_scan", object$family_scan$table, "comparison")
    add("comparison", object$comparison$table, "comparison", list(note = object$comparison$note))
    add_diagnostics(object$diagnostics)
    if (!is.null(object$inference_failures)) add("inference_failures", object$inference_failures, "audit")
    if (!is.null(object$figure_ledger)) add("figure_ledger", object$figure_ledger, "audit")
  } else if (inherits(object, "agri_cld_stability")) {
    add("cld_stability", object$table, "recorded", object$inference)
    add("original_letters", object$original, "letters", attr(object$original, "agri_inference"))
    add("bootstrap_ledger", object$ledger, "audit")
  } else if (inherits(object, "agri_diagnostics")) {
    add_diagnostics(object)
  } else if (inherits(object, c("agri_model_set", "agri_family_scan"))) {
    add("comparison", object$table, "comparison", list(note = object$note))
  } else if (inherits(object, "agri_posthoc")) {
    add_posthoc("posthoc", object, if (identical(object$inference$operation, "means")) "means" else "contrasts")
  } else if (is.data.frame(object)) {
    kind <- if (!is.null(attr(object, "agri_bootstrap_ledger"))) "bootstrap_intervals" else if (!is.null(attr(object, "agri_anodev"))) "anodev" else if (!is.null(attr(object, "agri_cld_families"))) "letters" else if (!is.null(attr(object, "agri_distribution"))) "distribution" else if (!is.null(attr(object, "agri_gaic"))) "comparison" else "recorded"
    add(kind, object, kind)
    if (kind == "bootstrap_intervals") {
      add("bootstrap_ledger", attr(object, "agri_bootstrap_ledger"), "audit")
      if (!is.null(attr(object, "agri_bootstrap_estimand_map"))) add("bootstrap_estimands", attr(object, "agri_bootstrap_estimand_map"), "audit")
      if (!is.null(attr(object, "agri_jackknife_ledger"))) add("jackknife_ledger", attr(object, "agri_jackknife_ledger"), "audit")
    }
    if (kind == "letters") {
      m <- attr(object, "agri_inference")
      add("factorial_families", attr(object, "agri_cld_families"), "audit", m)
      add("factorial_pairs", attr(object, "agri_cld_pair_ledger"), "audit", list(note = m$pair_ledger_note))
    }
  } else .agri_abort("Supply recorded results, not an unfitted dataset or model requiring new calculations.")
  structure(list(tables = tables, ledger = if (length(ledger)) do.call(rbind, unname(ledger)) else data.frame(),
    language = language, digits = digits, p_digits = p_digits, style = style, schema_version = "1.0"), class = "agri_publication_tables")
}
