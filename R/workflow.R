#' Run the unified agricultural modelling workflow
#' @param factorial_args NULL (default), or a named list for agri_factorial_cld,
#'   requiring explicit factors. Independent of posthoc and Anodev P values.
#' @param contrast_args NULL or a named list for agri_simultaneous_contrasts; requires explicit focal.
#'   Independent of legacy posthoc, factorial requests and omnibus P values.
#' @param figure_args NULL or named graphical options (language, style, show_data, seed).
#'   Used only with make_figures = TRUE; does not request new inference.
#' @param publication_args NULL or a named list of language, digits and p_digits.
#'   Prepare recorded publication views after inference; no files are written.
#' @param bootstrap_args NULL or named independent bootstrap jobs with operation, args and optional interval_args.
#' @param anova_args NULL (native ANOVA), or a named list for agri_anova.
#' @export
agri_workflow <- function(data, response, denominator = NULL, treatment = NULL,
                          design = c("crd", "rcbd", "factorial", "split_plot",
                                     "split_split", "strip_plot", "repeated", "multi_environment"),
                          family = "auto", tier = 1L, deep_scan = FALSE,
                          fit_scan = TRUE, select = TRUE, design_args = list(),
                          model_args = list(), posthoc = TRUE, make_figures = FALSE,
                          report_file = NULL, report_format = "markdown", ...,
                          factorial_args = NULL, anova_args = NULL, contrast_args = NULL, figure_args = NULL,
                          publication_args = NULL, bootstrap_args = NULL) {
  boot_opt <- .workflow_bootstrap_options(bootstrap_args)
  publication_opt <- .workflow_publication_options(publication_args)
  .workflow_inference_args(figure_args, c("language", "style", "show_data", "seed"), "figure_args")
  if (!is.null(figure_args) && !isTRUE(make_figures)) .agri_abort("figure_args requires make_figures = TRUE.")
  if (isTRUE(make_figures)) .graphics_workflow_options(figure_args)
  .workflow_inference_args(contrast_args,
    c("focal", "by", "method", "coefficients", "control", "adjust", "scope",
      "alpha", "level", "intervals", "scale", "seed", "at", "weights", "cov.reduce",
      "offset", "lmer.df", "pbkrtest.limit", "lmerTest.limit"),
    "contrast_args", required = "focal")
  .workflow_inference_args(factorial_args,
    c("factors", "focal", "adjust", "alpha", "scale", "level", "language", "scope",
      "at", "weights", "cov.reduce", "offset", "lmer.df", "pbkrtest.limit", "lmerTest.limit"),
    "factorial_args", required = "factors")
  .workflow_inference_args(anova_args, c("type", "test", "component", "language"), "anova_args")
  design <- match.arg(design)
  response <- as.character(response)
  # `model_args` exists to give control over the fit, and family is the first
  # thing a user wants to control. Passing it there used to reach do.call()
  # twice and abort with a base-R message that never mentioned model_args.
  reserved <- intersect(names(model_args), c("data", "response", "denominator", "design", "formula"))
  if (length(reserved)) {
    .agri_abort(sprintf(
      "model_args must not set %s; the workflow supplies these from its own arguments.",
      paste(sprintf("'%s'", reserved), collapse = ", ")))
  }
  fit_selected <- function(default_family) {
    fam_final <- model_args$family %||% default_family
    ma <- model_args
    ma$family <- NULL
    if (is.null(fam_final) || !length(fam_final)) return(NULL)
    do.call(agri_model, c(list(data = data, response = resp, design = des,
                               formula = wf_formula, family = fam_final), ma))
  }
  if (is.null(design_args$treatment) && !is.null(treatment)) design_args$treatment <- treatment
  des <- do.call(agri_design, c(list(data = data, design = design), design_args))
  resp <- if (is.null(denominator)) agri_response(data, response = response) else agri_response(data, response = response, denominator = denominator)
  lhs <- if (length(resp$name) > 1L) {
    sprintf("cbind(%s)", paste(.bt(resp$name), collapse = ", "))
  } else if (identical(resp$type, "binomial_count") && length(resp$denominator)) {
    sprintf("cbind(%s, %s - %s)", .bt(resp$name), .bt(resp$denominator), .bt(resp$name))
  } else .bt(resp$name)
  wf_formula <- agri_design_formula(des, lhs)

  if (identical(family, "auto")) {
    if (isTRUE(select) && is.null(model_args$family) && length(model_args)) .agri_abort("Specify an explicit family when selecting with custom model_args; the screening fit must not select a model with different settings.")
    scan <- agri_family_scan(data, resp, des, tier = tier, fit = fit_scan,
                             deep = deep_scan, formula = wf_formula)
    if (fit_scan && length(scan$models)) {
      comp <- agri_compare_models(models = scan$models, strategy = "admissibility", diagnostics = deep_scan)
      selected <- NULL
      if (isTRUE(select)) {
        if (!is.null(model_args$family)) {
          selected <- fit_selected(model_args$family)
        } else if (length(scan$recommended) == 1L) {
          selected <- fit_selected(scan$recommended[1L])
        } else {
          .agri_warn("Automatic screening did not identify a unique admissible family. Review the scan and specify a family explicitly.")
        }
      }
    } else {
      comp <- NULL
      selected <- NULL
      if (isTRUE(select) && !is.null(model_args$family)) selected <- fit_selected(model_args$family)
      else if (isTRUE(select)) .agri_warn("Screening without model fits cannot establish admissibility. Specify a family explicitly to fit a model.")
    }
  } else {
    scan <- agri_family_scan(data, resp, des, candidates = family, tier = max(tier, 3L), fit = FALSE,
                             formula = wf_formula)
    comp <- NULL
    selected <- if (isTRUE(select)) fit_selected(family) else NULL
  }

  dg <- if (!is.null(selected)) try(agri_diagnose(selected, simulate = deep_scan), silent = TRUE) else NULL
  av <- mn <- ct <- tr <- pr <- figs <- NULL
  posthoc_note <- NULL
  inference_failures <- NULL
  if (!is.null(selected)) {
    av0 <- try(do.call(agri_anova, c(list(object = selected), anova_args)), silent = TRUE)
    if (!inherits(av0, "try-error")) av <- av0 else
          inference_failures <- .audit_add(inference_failures, "workflow/anova", "failed", as.character(av0), "error")
    pr0 <- try(agri_predict(selected, type = "response"), silent = TRUE)
    if (!inherits(pr0, "try-error")) pr <- pr0 else
          inference_failures <- .audit_add(inference_failures, "workflow/predict", "failed", as.character(pr0), "error")

    trt <- des$treatment
    if (!.model_admissible(selected)) {
      posthoc_note <- "Inferential outputs were blocked by the numerical admissibility screen. The fit is retained for diagnostics."
    } else if (isTRUE(posthoc) && length(trt) == 1L && trt %in% names(data)) {
      if (is.numeric(data[[trt]])) {
        tr0 <- try(agri_trends(selected, variable = trt), silent = TRUE)
        if (!inherits(tr0, "try-error")) tr <- tr0 else
          inference_failures <- .audit_add(inference_failures, "workflow/trends", "failed", as.character(tr0), "error")
        posthoc_note <- "The single treatment is quantitative; trend inference was preferred over automatic factor-level multiple comparisons."
      } else {
        mn0 <- try(agri_means(selected, specs = trt), silent = TRUE)
        if (!inherits(mn0, "try-error")) mn <- mn0 else
          inference_failures <- .audit_add(inference_failures, "workflow/means", "failed", as.character(mn0), "error")
        ct0 <- try(agri_contrasts(selected, specs = trt), silent = TRUE)
        if (!inherits(ct0, "try-error")) ct <- ct0 else
          inference_failures <- .audit_add(inference_failures, "workflow/contrasts", "failed", as.character(ct0), "error")
      }
    } else if (isTRUE(posthoc) && length(trt) > 1L && is.null(factorial_args)) {
      posthoc_note <- "Automatic main-effect decomposition was intentionally skipped because the design contains multiple treatment factors; request scientifically appropriate simple effects/conditional contrasts explicitly."
    }


  }

  factorial <- .workflow_factorial(selected, factorial_args)
  if (!is.null(factorial)) {
    posthoc_note <- paste(c(posthoc_note, "Explicit factorial comparisons are independent of omnibus P values.",
                            factorial$reason), collapse = " ")
    if (identical(factorial$status, "failed"))
      inference_failures <- .audit_add(inference_failures, "workflow/factorial", "failed", factorial$reason, "error")
  }
  explicit_contrasts <- .workflow_contrasts(selected, contrast_args)
  if (identical(explicit_contrasts$status, "failed"))
    inference_failures <- .audit_add(inference_failures, "workflow/explicit_contrasts", "failed", explicit_contrasts$reason, "error")
  boot_results <- .workflow_bootstrap(selected, boot_opt)
  graphics <- if (isTRUE(make_figures)) .workflow_graphics(selected, dg, pr, mn, ct, factorial, explicit_contrasts, figure_args, bootstrap = boot_results) else NULL
  figs <- graphics$plots
  anodev_audit <- .workflow_anodev_audit(av, selected)
  if (!is.null(anova_args)) {
    anodev_audit <- .audit_add(anodev_audit, "workflow/anova_request",
      if (is.null(selected)) "not_run" else if (is.null(av)) "failed" else "returned",
      .inference_text(anova_args), if (is.null(av)) "warning" else "info")
  }
  out <- list(
    data = data, design = des, response = resp, family_scan = scan,
    models = scan$models %||% list(), comparison = comp, selected_model = selected,
    diagnostics = if (inherits(dg, "try-error")) NULL else dg,
    anova = av, means = mn, contrasts = ct, trends = tr,
    predictions = pr, figures = figs, figure_ledger = graphics$ledger,
    figure_audit = graphics$audit, report = NULL,
    posthoc_note = posthoc_note, inference_failures = inference_failures, audit = NULL,
    factorial = factorial, anodev_audit = anodev_audit, explicit_contrasts = explicit_contrasts, bootstrap = boot_results
  )
  class(out) <- "agri_workflow"
  out$audit <- .audit_add(agri_audit(out), "workflow selection",
    if (is.null(selected)) "no model selected" else selected$family,
    if (!isTRUE(select)) "Selection explicitly disabled." else if (is.null(selected))
      "No unique admissible model or no fitted screening evidence." else if (family != "auto" || !is.null(model_args$family))
      "Explicit family supplied by the user." else "Single admissible candidate after screening.")
  out$publication <- .workflow_publication(out, publication_opt)
  if (!is.null(out$publication)) {
    out$audit <- .audit_add(out$audit, "workflow/publication", out$publication$status,
      out$publication$reason, if (out$publication$status == "failed") "error" else
        if (out$publication$status == "partial") "warning" else "info")
  }
  if (!is.null(report_file) && !is.null(selected)) {
    out$report <- agri_report(out, file = report_file, format = report_format)
  }
  out
}

#' Load an agriGLMflow example dataset by name
#' @export
agri_example_data <- function(name = c("agri_insects", "agri_disease", "agri_germination",
                                       "agri_cover", "agri_biomass", "agri_ordinal_data",
                                       "agri_dose", "agri_splitplot", "agri_split_split",
                                       "agri_stripplot", "agri_repeated", "agri_multienv",
                                       "agri_distreg", "agri_multiclass", "agri_multicounts", "agri_composition_data",
                                       "agri_ordstage", "agri_censored_data")) {
  # Exact matching only: match.arg() would partially match the retired
  # dataset names (e.g. "agri_ordinal" -> "agri_ordinal_data"), silently
  # accepting names that Fase C deliberately removed.
  choices <- eval(formals()$name)
  if (missing(name)) {
    name <- choices[[1L]]
  } else if (!is.character(name) || length(name) != 1L ||
             is.na(name) || !(name %in% choices)) {
    stop("'name' must be exactly one of: ",
         paste0('"', choices, '"', collapse = ", "), call. = FALSE)
  }
  env <- new.env(parent = parent.frame())
  utils::data(list = name, package = "agriGLMflow", envir = env)
  env[[name]]
}
