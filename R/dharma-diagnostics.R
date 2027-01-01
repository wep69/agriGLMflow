# DHARMa tests are diagnostic signals, not a family-selection rule.
.agri_dharma_diagnostics <- function(object, requested, nsim, seed, mode) {
  out <- list(status = "not_requested", mode = mode, version = NA_character_,
              nsim = nsim, seed = seed, residuals = NULL, tests = data.frame(), message = NULL)
  if (!isTRUE(requested)) return(out)
  if (length(nsim) != 1L || !is.finite(nsim) || nsim < 2 || nsim != as.integer(nsim)) {
    .agri_abort("nsim must be an integer of at least two.")
  }
  external <- object$engine %in% c("gamlss", "gamlss2")
  if (!object$engine %in% c("stats", "glmmTMB", "lme4", "GLMMadaptive", "gamlss", "gamlss2") ||
      object$family %in% c("quasipoisson", "quasibinomial")) {
    out$status <- "unsupported"
    out$message <- "Native DHARMa simulation is not supported by this adapter and family."
    return(out)
  }
  if (!requireNamespace("DHARMa", quietly = TRUE)) {
    out$status <- "package_missing"
    out$message <- "Install optional package 'DHARMa' to request simulation-based residual diagnostics."
    return(out)
  }
  out$version <- as.character(utils::packageVersion("DHARMa"))
  out$simulation_source <- if (external) "fixed_parameter_external_PIT" else "native_simulateResiduals"
  if (external && !object$family %in% .gamlss2_ids()) {
    out$status <- "unsupported"
    out$message <- "External simulations are restricted to the eight harmonized distributional families."
    return(out)
  }
  args <- list(fittedModel = object$engine_fit, n = as.integer(nsim), plot = FALSE, seed = seed)
  mixed <- object$engine %in% c("glmmTMB", "lme4", "GLMMadaptive") &&
    (.design_has_random(object$design) || .check_random_syntax(object$formula))
  if (!mixed) out$mode <- "no_random_effects"
  else if (mode == "backend_default") {
    out$mode <- "backend_default"
    if (utils::packageVersion("DHARMa") >= "0.5.0") args$simulateREs <- "user-specified"
  } else {
    if (utils::packageVersion("DHARMa") < "0.5.0") {
      out$status <- "version_incompatible"
      out$message <- "Explicit random-effect simulation requires DHARMa >= 0.5.0. Upgrade or request backend_default explicitly."
      return(out)
    }
    args$simulateREs <- mode
  }
  warnings <- character()
  sim <- tryCatch(.with_seed(seed, withCallingHandlers(if (external) .distribution_external_dharma(object, nsim, seed) else do.call(DHARMa::simulateResiduals, args),
      warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })),
      error = function(e) e)
  out$warnings <- warnings
  if (inherits(sim, "error")) {
    out$status <- "failed"
    out$message <- paste("DHARMa simulation failed:", conditionMessage(sim))
    return(out)
  }
  if (!is.numeric(sim$scaledResiduals) || !length(sim$scaledResiduals) || any(!is.finite(sim$scaledResiduals))) {
    out$status <- "failed"
    out$message <- "DHARMa returned missing or nonfinite scaled residuals."
    return(out)
  }
  out$residuals <- sim
  out$status <- if (length(warnings)) "review" else "available"
  if (length(warnings)) out$message <- paste("DHARMa warnings:", paste(warnings, collapse = "; "))
  tests <- list(uniformity = DHARMa::testUniformity, dispersion = DHARMa::testDispersion,
                outliers = DHARMa::testOutliers, quantiles = DHARMa::testQuantiles)
  if (grepl("count", object$family_info$domain[1L]) || identical(object$family, "gamlss_BEINF")) tests$zeros <- DHARMa::testZeroInflation
  if (identical(object$family, "gamlss_BEINF")) tests$ones <- function(sim, plot) DHARMa::testGeneric(sim, summary = function(x) sum(x == 1), plot = plot)
  out$tests <- do.call(rbind, lapply(names(tests), function(nm) {
    ws <- character()
    z <- tryCatch(.with_seed(seed, withCallingHandlers(tests[[nm]](sim, plot = FALSE),
      warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })), error = function(e) e)
    if (inherits(z, "error")) return(data.frame(test = nm, statistic = NA_real_, p.value = NA_real_, status = "failed", note = conditionMessage(z)))
    pv <- if (length(z$p.value) == 1L) as.numeric(z$p.value) else NA_real_
    st <- if (length(z$statistic) == 1L) as.numeric(z$statistic) else NA_real_
    data.frame(test = nm, statistic = st, p.value = pv, status = if (!is.finite(pv)) "not_available" else if (length(ws)) "review" else "available", note = paste(c(z$method, ws), collapse = "; "))
  }))
  if (any(out$tests$status != "available")) out$status <- "review"
  out$interpretation <- "Diagnostic P values are exploratory. They do not select a family. Conditional simulation is preferred for dispersion in mixed models."
  out
}
