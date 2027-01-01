# Inference provenance is attached to the result, not to the fitted model.
# No implicit regridding or change of estimand is performed.
.inference_text <- function(x) {
  if (is.null(x) || !length(x)) return("not recorded")
  paste(if (is.character(x)) x else deparse(x), collapse = "; ")
}

.inference_contract <- function(object, operation, specs = NULL, scale = NULL,
                                adjust = NULL, summary = NULL, grid = NULL,
                                standardized = FALSE, bootstrap = 0L,
                                at = NULL, dots = list(), by = NULL,
                                adjustment_note = NULL, method = NULL, confidence_level = NULL) {
  tab <- if (is.null(summary)) data.frame() else as.data.frame(summary)
  misc <- if (inherits(grid, "emmGrid")) methods::slot(grid, "misc") else list()
  groups <- attr(summary, "by.vars") %||% misc$by.vars %||% by %||% character()
  groups <- intersect(groups, names(tab))
  family_sizes <- if (length(groups) && nrow(tab)) {
    counts <- as.data.frame(table(tab[groups], useNA = "ifany"), stringsAsFactors = FALSE)
    counts[counts$Freq > 0L, , drop = FALSE]
  } else data.frame(Freq = nrow(tab))
  level <- confidence_level %||% attr(summary, "level") %||% misc$level
  actual_adjust <- attr(summary, "adjust")
  if (standardized) {
    actual_adjust <- if ("p.value.adj" %in% names(tab)) {
      if (!is.null(adjustment_note) && grepl("max-|t|", adjustment_note, fixed = TRUE))
        "bootstrap_max_abs_t" else adjust
    } else "not_applied"
    actual_adjust <- attr(summary, "adjustment_applied") %||% actual_adjust
    if (is.null(level)) level <- if ("lower.CL" %in% names(tab)) 0.95 else NA_real_
  }
  component <- if (standardized) {
    if (object$engine == "GLMMadaptive") {
      if (.glmmadaptive_extra_zero(object)) "mean_subject_with_extra_zero_process" else "population_marginal"
    } else attr(summary, "category_estimand") %||% "response_or_category_prediction"
  } else if (object$engine == "gamlss") {
    paste0("distribution_parameter_", dots$what %||% "mu", " (not necessarily response mean)")
  } else if (object$engine == "glmmTMB") {
    paste0("glmmTMB_component_", dots$component %||% "cond")
  } else if (object$engine == "ordinal") {
    paste0("ordinal_mode_", dots$mode %||% "backend_default")
  } else if (object$engine == "betareg") {
    paste0("betareg_mode_", dots$mode %||% "backend_default")
  } else "backend_mean_or_linear_predictor"
  random_target <- if (standardized && object$engine == "GLMMadaptive") component else
    if (.check_random_syntax(object$formula)) "reference_grid; not certified as integrated over random effects" else "no explicit random term"
  tests <- intersect(c("p.value", "p.value.adj"), names(tab))
  display <- if ("odds.ratio" %in% names(tab)) "odds_ratio" else if ("ratio" %in% names(tab)) "ratio" else
    if (standardized) "response" else if (identical(misc$predict.type, "response") || identical(scale, "response")) "response requested; see backend annotations" else "backend scale; see annotations"
  list(schema_version = 1L, operation = operation, engine = object$engine,
       family = object$family, link_requested = object$link,
       specs = .inference_text(specs), method = method,
       contrast_family = attr(summary, "contrast_family"), control = attr(summary, "control"),
       scale_requested = scale, display_scale = display,
       test_scale = if (!length(tests)) "no tests returned" else if (standardized) "response differences" else "backend reference-grid scale; see transformation/regrid annotations",
       estimand_component = component, random_effect_target = random_target,
       averaging = if (standardized) attr(summary, "category_reference") %||% "observed-row standardization" else "backend reference grid; see options",
       reference_at = at, backend_options = dots,
       adjustment_requested = adjust, adjustment_reported = actual_adjust %||% "not reported by backend",
       family_by = groups, family_sizes = family_sizes,
       family_scope = if (standardized && operation == "simple_effects") "within each by level; outcomes pooled within that level" else if (standardized) "all returned contrasts, including outcomes" else "within backend by groups; inspect annotations for cross-adjustment",
       confidence_level = level %||% NA_real_,
       alpha = if (length(level) == 1L && is.finite(level)) 1 - level else NA_real_,
       df = if ("df" %in% names(tab)) unique(tab$df) else numeric(),
       test_columns = tests, bootstrap_requested = bootstrap,
       category_bootstrap = attr(summary, "category_bootstrap"),
       bootstrap_status = if ("status" %in% names(tab)) unique(tab$status) else NULL,
       backend_annotations = unique(c(attr(summary, "mesg"), adjustment_note)),
       interval_adjustment = attr(summary, "interval_adjustment"),
       interval_note = if (standardized && "lower.CL" %in% names(tab)) "Bootstrap intervals; consult adjustment note for simultaneous versus pointwise intervals." else "See backend annotations; P adjustments and interval adjustments can differ.",
       estimand = .estimand_contract(
         object, operation,
         target = .estimand_target_for(object, operation, standardized, dots),
         scale = display,
         averaging = if (standardized) attr(summary, "category_reference") %||% "observed-row standardization" else "backend reference grid; see options",
         comparison_family = attr(summary, "contrast_family") %||% operation))
}

.attach_inference <- function(out, operation, specs = NULL, scale = NULL,
                              adjust = NULL, summary = out$table, grid = NULL,
                              standardized = FALSE, bootstrap = 0L, at = NULL,
                              dots = list(), by = NULL, confidence_level = NULL) {
  contract <- .inference_contract(out$object, operation, specs, scale, adjust,
    summary, grid, standardized, bootstrap, at, dots, by,
    out$adjustment_note %||% attr(out$table, "adjustment_note"), out$method, confidence_level)
  if (!is.null(out$control)) contract$control <- out$control
  out$inference <- contract
  out$audit <- .inference_audit(contract)
  attr(out$table, "agri_inference") <- contract
  out
}

.inference_audit <- function(contract) {
  audit <- NULL
  for (nm in c("engine", "family", "specs", "method", "contrast_family", "control", "scale_requested", "display_scale",
               "test_scale", "estimand_component", "random_effect_target", "averaging",
               "adjustment_requested", "adjustment_reported", "family_by", "family_scope",
               "confidence_level", "alpha", "interval_adjustment", "df", "bootstrap_requested", "category_bootstrap", "bootstrap_status", "backend_annotations",
               "reference_at", "backend_options", "family_sizes")) {
    audit <- .audit_add(audit, paste(contract$operation, nm, sep = "/"), .inference_text(contract[[nm]]))
  }
  if (!is.null(contract$estimand)) {
    e <- contract$estimand
    audit <- .audit_add(audit, paste(contract$operation, "estimand/target", sep = "/"), e$target, e$population)
    audit <- .audit_add(audit, paste(contract$operation, "estimand/experimental_unit", sep = "/"),
                        e$experimental_unit$unit,
                        sprintf("n_units=%s; n_blocks=%s; few_blocks=%s",
                                e$experimental_unit$n_units, e$experimental_unit$n_blocks,
                                e$experimental_unit$few_blocks))
    audit <- .audit_add(audit, paste(contract$operation, "estimand/zero_process", sep = "/"),
                        e$zero_process$mechanism, e$zero_process$unconditional_mean)
    audit <- .audit_add(audit, paste(contract$operation, "estimand/footnote", sep = "/"), e$footnote)
  }
  audit
}

.standardized_spec <- function(specs) {
  if (inherits(specs, "formula") && length(specs) == 2L && is.symbol(specs[[2L]])) specs <- as.character(specs[[2L]])
  if (!is.character(specs) || length(specs) != 1L || is.na(specs) || !nzchar(specs))
    .agri_abort("Standardized inference requires one predictor name or a one-sided formula with a single predictor.")
  specs
}

.standardized_guard <- function(scale, dots = list(), weights = NULL, method = NULL) {
  if (!identical(scale, "response")) .agri_abort("Standardized inference is available only on the response scale.")
  if (length(dots)) .agri_abort("Additional arguments are not implemented for standardized inference; specify supported arguments explicitly.")
  if (!is.null(weights)) .agri_abort("Custom contrast weights are not implemented for standardized inference.")
  if (!is.null(method) && (!is.character(method) || length(method) != 1L || is.na(method) ||
      !tolower(method) %in% c("pairwise", "dunnett", "trt.vs.ctrl")))
    .agri_abort("Only pairwise and explicit treatment-versus-control contrasts are implemented for standardized inference.")
  invisible(TRUE)
}

.prediction_contract <- function(value, object, type, dots) {
  target <- if (identical(type, "population_marginal")) {
    "population_marginal_integrated_over_random_effects"
  } else if (identical(type, "typical")) {
    "typical_block_random_effects_zero; not population integrated"
  } else if (object$engine %in% c("glmmTMB", "lme4")) {
    if (type == "marginal") "typical_block_random_effects_zero; not population integrated" else
      if ("re.form" %in% names(dots)) "backend re.form supplied; inspect setting" else "conditional on fitted random effects"
  } else if (object$engine == "GLMMadaptive") {
    switch(type, marginal = "population_marginal", conditional = "subject_specific", "mean_subject")
  } else if (object$engine == "gamlss2") {
    if (type == "response") "response_mean_conditional_on_fixed_covariates" else paste0("distribution_parameter_", dots$what %||% "mu", "_", type)
  } else if (object$engine == "gamlss") {
    if (type == "parameter") paste0("distribution_parameter_", dots$what %||% "mu", "_natural") else "distribution_parameter_mu"
  } else if (object$engine %in% c("VGAM", "ordinal")) "backend response or category prediction" else "backend fixed-model prediction"
  estimand_target <- if (identical(type, "population_marginal") ||
                         (identical(type, "marginal") && object$engine == "GLMMadaptive")) {
    "population_marginal"
  } else if (type %in% c("typical", "marginal")) {
    "typical_unit"
  } else if (identical(type, "conditional")) {
    "conditional"
  } else if (identical(type, "parameter")) {
    "distribution_parameter"
  } else {
    "reference_grid"
  }
  attr(value, "agri_prediction") <- list(
    engine = object$engine, family = object$family,
    type_requested = type, target = target, backend_options = dots,
    estimand = .estimand_contract(object, "predict", target = estimand_target,
                                  scale = if (identical(type, "link")) "link" else "response",
                                  averaging = "per supplied row (no averaging)"))
  value
}
