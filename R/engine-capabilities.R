# Capabilities refer to agriGLMflow adapters, not the full backend packages.
.engine_capabilities <- function(engine) {
  implemented <- c("stats", "glmmTMB", "lme4", "GLMMadaptive", "gamlss", "gamlss2", "VGAM", "ordinal", "betareg", "brglm2", "brms")
  frontier <- c("mclogit", "coxme", "drcte", "gllvm")
  data.frame(
    adapter_status = ifelse(engine %in% implemented, "implemented_unvalidated",
      ifelse(engine %in% frontier, "frontier_opt_in_not_implemented", "not_implemented")),
    fixed_effects = engine %in% setdiff(implemented, c("lme4", "GLMMadaptive")),
    random_effects = engine %in% c("glmmTMB", "lme4", "GLMMadaptive", "ordinal", "brms"),
    distributional = engine %in% c("gamlss", "gamlss2", "VGAM", "glmmTMB", "betareg", "brms"),
    category_output = engine %in% c("VGAM", "ordinal"),
    structured_covariance = engine == "glmmTMB",
    stringsAsFactors = FALSE)
}

.require_engine_adapter <- function(engine) {
  if (is.character(engine) && length(engine) == 1L && !is.na(engine) &&
      engine %in% .frontier_engines) {
    .agri_abort(sprintf(paste0("Engine '%s' is a declared frontier engine: registered for opt-in ",
      "implementation one at a time behind its own validation gate, but no adapter is implemented yet. ",
      "Installing the backend does not enable it and no substitute engine was used."), engine))
  }
  if (!is.character(engine) || length(engine) != 1L || is.na(engine) ||
      .engine_capabilities(engine)$adapter_status != "implemented_unvalidated") {
    .agri_abort(sprintf("Engine '%s' has no implemented adapter. Installing a backend does not enable it; choose an explicitly supported engine.", paste(engine, collapse = ", ")))
  }
  invisible(TRUE)
}

# Detect known random-effect constructors that do not use lme4 bar syntax.
# This is a syntactic safeguard, not an evaluator of arbitrary user functions.
.has_unmapped_random <- function(x) {
  if (!is.call(x)) return(FALSE)
  head <- x[[1L]]
  nm <- if (is.symbol(head)) as.character(head) else if (is.call(head) &&
    length(head) == 3L && as.character(head[[1L]]) %in% c("::", ":::")) as.character(head[[3L]]) else ""
  if (nm %in% c("random", "ra", "re")) return(TRUE)
  args <- as.list(x)[-1L]
  if (nm %in% c("s", "te", "ti", "t2") && "bs" %in% names(args)) {
    bs <- args[["bs"]]
    if (is.character(bs) && any(bs %in% c("re", "fs"))) return(TRUE)
    if (is.call(bs) && any(as.character(as.list(bs)[-1L]) %in% c("re", "fs"))) return(TRUE)
  }
  any(vapply(args, .has_unmapped_random, logical(1)))
}

# Only full argument names are accepted for distributional formulas. This
# avoids R partial matching and silent use of formulas for absent parameters.
.check_distribution_formulas <- function(engine, formula, engine_args) {
  if (.has_unmapped_random(formula))
    .agri_abort("Unmapped random-effect constructor: use an explicitly supported experimental-unit representation.")
  if (!engine %in% c("gamlss", "gamlss2")) return(invisible(TRUE))
  nms <- names(engine_args) %||% character()
  allowed <- paste0(c("sigma", "nu", "tau"), ".formula")
  aliases <- nms[grepl("^(mu|sigma|nu|tau)[.]f", nms) &
                 !nms %in% c(allowed, paste0(c("mu", "sigma", "nu", "tau"), ".fix"))]
  if (length(aliases)) .agri_abort("Use full sigma.formula, nu.formula or tau.formula names; the mu formula is supplied separately.")
  for (nm in intersect(nms, allowed)) {
    f <- engine_args[[nm]]
    if (!inherits(f, "formula") || length(f) != 2L)
      .agri_abort(sprintf("%s must be a one-sided formula.", nm))
    if (.check_random_syntax(f) || .has_unmapped_random(f))
      .agri_abort(sprintf("%s contains unsupported random effects in the current GAMLSS adapter.", nm))
  }
  invisible(TRUE)
}

.gamlss_parameter_names <- function(fam) {
  pars <- fam$parameters
  if (is.null(names(pars)) || !length(pars))
    .agri_abort("GAMLSS constructor did not identify distribution parameters.")
  active <- names(pars)[vapply(as.list(pars), isTRUE, logical(1))]
  if (!"mu" %in% active || any(!active %in% c("mu", "sigma", "nu", "tau")))
    .agri_abort("Unsupported GAMLSS parameter schema.")
  active
}

.check_gamlss_parameters <- function(fam, engine_args) {
  active <- .gamlss_parameter_names(fam)
  parameter_args <- grep("^(mu|sigma|nu|tau)[.](formula|start|fix)$", names(engine_args), value = TRUE)
  absent <- setdiff(sub("[.].*$", "", parameter_args), active)
  if (length(absent)) .agri_abort(sprintf("GAMLSS family has no requested parameter: %s.", paste(absent, collapse = ", ")))
  active
}

# Feature-level scope, not a claim of backend certification.
.distribution_adapter_scope <- function(engine) {
  data.frame(
    distribution_parameters = ifelse(engine == "gamlss", "registered_fixed_eight; native legacy outside scope",
      ifelse(engine == "gamlss2", "registered_fixed_eight", "not_applicable")),
    centiles_cdf = ifelse(engine %in% c("gamlss", "gamlss2"), "fixed_eight_unvalidated", "not_applicable"),
    joint_intervals = ifelse(engine == "gamlss2", "experimental_centiles_cdf", "not_enabled"),
    category_inference = ifelse(engine == "VGAM", "individual_factor_bootstrap; grouped_composition_point_only", "not_applicable"),
    external_dharma = ifelse(engine %in% c("gamlss", "gamlss2"), "fixed_eight_unvalidated",
      ifelse(engine == "VGAM", "selected_categories_and_count_families_experimental", "not_applicable")),
    explicit_anodev = ifelse(engine %in% c("gamlss", "gamlss2"), "selected_fixed_regular_families_unvalidated",
      ifelse(engine == "VGAM", "individual_categories_unvalidated",
      ifelse(engine == "ordinal", "ordinary_CLM_unvalidated",
      ifelse(engine == "betareg", "ordinary_ML_beta_unvalidated", "see_engine_specific_adapter")))),
    parametric_bootstrap = ifelse(engine %in% c("gamlss", "gamlss2"), "fixed_registered_families_experimental",
      ifelse(engine == "VGAM", "individual_categories_selected_scalar_counts_experimental",
      ifelse(engine == "GLMMadaptive", "single_random_block_log_poisson_experimental", "see_bootstrap_contract"))),
    variance_boundary_test = ifelse(engine == "lme4", "single_random_intercept_poisson_laplace_unvalidated", "not_enabled"),
    distribution_random_units = ifelse(engine %in% c("gamlss", "gamlss2", "VGAM"), "blocked", "not_applicable"),
    stringsAsFactors = FALSE)
}

# Avoid silent deletion of units or changing the sample used for diagnostics.
.check_distribution_rows <- function(engine, data, formula, engine_args) {
  if (!engine %in% c("gamlss", "gamlss2", "VGAM")) return(invisible(TRUE))
  if (any(names(engine_args) %in% c("subset", "na.action")))
    .agri_abort("Distributional adapters do not accept subset or na.action overrides; supply the complete analysis data explicitly and revalidate the design.")
  fs <- c(list(formula), engine_args[intersect(names(engine_args), c("sigma.formula", "nu.formula", "tau.formula"))])
  vars <- unique(unlist(lapply(fs, all.vars), use.names = FALSE))
  # Expand a dot using terms when present, rather than treating it as a column.
  if ("." %in% vars) vars <- unique(unlist(lapply(fs, function(f) all.vars(stats::terms(f, data = data))), use.names = FALSE))
  if (any(!vars %in% names(data))) .agri_abort("All distributional formula variables must be columns of the analysis data.")
  if (length(vars) && !all(stats::complete.cases(data[vars])))
    .agri_abort("Distributional fits require complete model rows; resolve missing values and revalidate experimental units explicitly.")
  if ("weights" %in% names(engine_args)) {
    w <- engine_args$weights
    if (!is.numeric(w) || length(w) != nrow(data) || any(!is.finite(w) | w <= 0))
      .agri_abort("Distributional weights must be a positive finite numeric vector aligned with every analysis row.")
  }
  invisible(TRUE)
}
