#' Run independent response workflows under a common experimental design
#' @param data Data frame containing the original experimental rows.
#' @param responses Unique names of scalar response columns, in analysis order.
#' @param treatment Common treatment columns.
#' @param design Common experimental design supported by agri_workflow.
#' @param design_args Named common design options.
#' @param response_args Named list indexed by response, with workflow options
#'   such as family, denominator, model_args, anova_args and factorial_args.
#' @param workflow_args Common workflow options, overridden by response_args.
#' @param seed Integer seed for deterministic response-specific streams.
#' @param workers Number of PSOCK workers, one for serial execution.
#' @param adjustment_args Optional named list of hypotheses, adjust, alpha, missing
#'   and family_id for one explicitly prespecified across-response family.
#' @return An agri_multiresponse object with the common design, named workflows,
#'   requests, response ledger, screening tables and consolidated audit.
#' @details Each response is analysed separately, not as a joint multivariate
#'   model. Incomplete analysis rows are blocked rather than silently removed.
#'   No automatic across-response multiplicity adjustment is made; use
#'   adjustment_args or agri_adjust_responses for a prespecified family. Explicit families or
#'   the existing unique-admissible-candidate rule are retained. No files are
#'   written. Parallel workers require the same installed package version.
#' @export
agri_multiresponse <- function(data, responses, treatment = NULL,
    design = c("crd", "rcbd", "factorial", "split_plot", "split_split",
               "strip_plot", "repeated", "multi_environment"),
    design_args = list(), response_args = list(), workflow_args = list(),
    seed = 123L, workers = 1L, adjustment_args = NULL) {
  design <- match.arg(design)
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)))
    .agri_abort("data must be a nonempty data frame with unique column names.")
  if (!is.character(responses) || !length(responses) || anyNA(responses) ||
      any(!nzchar(responses)) || anyDuplicated(responses) || !all(responses %in% names(data)))
    .agri_abort("responses must be unique existing scalar column names.")
  if (!is.null(adjustment_args)) {
    .workflow_inference_args(adjustment_args, c("hypotheses", "adjust", "alpha", "missing", "family_id"),
      "adjustment_args", "hypotheses")
    # Use the same defaults and checks as the standalone adjustment.
    plan <- utils::modifyList(list(adjust = "holm", alpha = .05, missing = "block",
      family_id = "across_responses"), adjustment_args, keep.null = TRUE)
    plan$adjust <- match.arg(plan$adjust, c("holm", "bonferroni", "BH", "BY"))
    plan$missing <- match.arg(plan$missing, c("block", "conservative"))
    .multiresponse_validate_plan(responses, plan$hypotheses, plan$adjust, plan$alpha, plan$missing, plan$family_id)
  } else plan <- NULL
  whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) &&
    x == floor(x) && x >= 1 && x <= .Machine$integer.max
  if (!whole(seed) || !whole(workers) || workers > length(responses))
    .agri_abort("seed and workers must be positive integers; workers cannot exceed responses.")
  allowed <- c("denominator", "family", "tier", "deep_scan", "fit_scan", "select",
    "model_args", "posthoc", "make_figures", "factorial_args", "anova_args",
    "contrast_args", "figure_args", "publication_args", "bootstrap_args")
  .workflow_inference_args(workflow_args, setdiff(allowed, "denominator"), "workflow_args")
  .workflow_inference_args(response_args, responses, "response_args")
  .workflow_inference_args(design_args, setdiff(names(formals(agri_design)), c("data", "design", "...")), "design_args")
  if (!is.null(treatment) && !is.null(design_args$treatment) && !identical(treatment, design_args$treatment))
    .agri_abort("Conflicting common treatment specifications.")
  if (!is.null(treatment)) design_args$treatment <- treatment
  common <- do.call(agri_design, c(list(data = data, design = design), design_args))
  rhs <- agri_design_formula(common, ".agri_batch_response")[[3L]]
  design_vars <- unique(c(all.vars(rhs), common$treatment, common$blocking,
                         common$experimental_units, unlist(common$roles, use.names = FALSE)))
  design_vars <- intersect(design_vars, names(data))
  if (any(responses %in% design_vars)) .agri_abort("Response columns cannot also be common design variables.")
  if (length(design_vars) && any(!stats::complete.cases(data[design_vars])))
    .agri_abort("Common design variables contain missing rows; resolve the design before running a batch.")
  requests <- setNames(lapply(responses, function(nm) {
    overrides <- response_args[[nm]] %||% list()
    .workflow_inference_args(overrides, allowed, paste("response_args for", nm))
    opts <- workflow_args %||% list()
    # Replace whole option values, including explicit NULL. Do not recursively
    # merge model settings or contrast coefficients across different responses.
    opts[names(overrides)] <- overrides
    opts
  }), responses)
  # Preassign unique seeds before dispatch so scheduling and worker count cannot change the random stream
  # of any request for a fixed response order.
  seeds <- .with_seed(seed, sample.int(.Machine$integer.max, length(responses), replace = FALSE))
  names(seeds) <- responses
  jobs <- lapply(responses, function(nm) list(response = nm, args = requests[[nm]], seed = seeds[[nm]]))
  args <- list(data = data, design = design, design_args = design_args,
               common = common, design_vars = design_vars, outer_workers = workers)
  if (workers == 1L) {
    runs <- do.call(lapply, c(list(X = jobs, FUN = .multiresponse_one), args))
  } else {
    cl <- parallel::makePSOCKcluster(as.integer(workers))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, function(paths, kind, emm, contrasts, version) {
      .libPaths(paths)
      loadNamespace("agriGLMflow")
      if (!identical(as.character(utils::packageVersion("agriGLMflow")), version))
        stop("PSOCK worker package version differs from the caller.")
      do.call(RNGkind, as.list(kind))
      options(emmeans = emm, contrasts = contrasts)
      NULL
    }, .libPaths(), RNGkind(), getOption("emmeans"), getOption("contrasts"),
       as.character(utils::packageVersion("agriGLMflow")))
    runs <- do.call(parallel::parLapply, c(list(cl = cl, X = jobs, fun = .multiresponse_one), args))
  }
  names(runs) <- responses
  ledger <- do.call(rbind, lapply(runs, function(z) z$ledger))
  rownames(ledger) <- NULL
  audit <- do.call(rbind, lapply(runs, function(z) z$audit))
  rownames(audit) <- NULL
  out <- structure(list(design = common, responses = responses, requests = requests,
    results = lapply(runs, function(z) z$workflow), ledger = ledger,
    screening = lapply(runs, function(z) z$screening), audit = audit,
    seed = seed, seeds = seeds, workers = workers,
    multiplicity = "within_response_only", adjustment_request = plan,
    adjustment = NULL), class = "agri_multiresponse")
  if (!is.null(plan)) {
    out$adjustment <- do.call(agri_adjust_responses, c(list(object = out), plan))
    out$multiplicity <- "separate_prespecified_across_response_family"
    au <- .audit_add(NULL, "multiresponse/plan", "prespecified", .inference_text(plan))
    au <- rbind(au, out$adjustment$audit)
    au$response <- NA_character_
    out$audit <- rbind(out$audit, au)
    rownames(out$audit) <- NULL
  }
  out
}

.multiresponse_one <- function(job, data, design, design_args, common, design_vars, outer_workers) {
  nm <- job$response; opts <- job$args; warns <- character(); resp <- NULL
  wf <- NULL; screen <- NULL; model <- NULL; status <- "failed"; reason <- ""
  n_used <- NA_integer_; row_mapping <- "not_assessed"; phase <- "preflight"
  ans <- tryCatch(withCallingHandlers(.with_seed(job$seed, {
    den <- opts$denominator
    if (!is.null(den) && (!is.character(den) || length(den) != 1L || is.na(den) ||
        !den %in% names(data) || identical(den, nm)))
      .agri_abort("Specify an existing distinct denominator column for this response.")
    if (is.matrix(data[[nm]]) || is.list(data[[nm]])) .agri_abort("Only scalar response columns are supported in a batch.")
    if (any(!stats::complete.cases(data[unique(c(nm, den, design_vars))])))
      .agri_abort("Missing response or denominator rows; no automatic row deletion is allowed.")
    for (flag in c("deep_scan", "fit_scan", "select", "posthoc", "make_figures")) {
      v <- opts[[flag]]
      if (!is.null(v) && (!is.logical(v) || length(v) != 1L || is.na(v))) .agri_abort(paste(flag, "must be TRUE or FALSE."))
    }
    if (!is.null(opts$family) && (!is.character(opts$family) || length(opts$family) != 1L || is.na(opts$family) || !nzchar(opts$family)))
      .agri_abort("family must be a single registered family identifier or auto.")
    ma <- opts$model_args %||% list()
    .workflow_inference_args(ma, setdiff(names(formals(agri_model)), c("data", "response", "denominator", "design", "formula", "...")), "model_args")
    if (!is.null(ma$family)) .agri_abort("Set family directly in the response request, not in model_args.")
    ea <- ma$engine_args %||% list()
    if (!is.list(ea) || (length(ea) && (is.null(names(ea)) || anyNA(names(ea)) || any(!nzchar(names(ea))) || anyDuplicated(names(ea)))))
      .agri_abort("engine_args must be a named list.")
    if (any(names(ea) %in% c("subset", "na.action"))) .agri_abort("Batch models do not permit subset or na.action overrides.")
    boot_jobs <- .workflow_bootstrap_options(opts$bootstrap_args)
    if (outer_workers > 1L && length(boot_jobs)) {
      for (b in boot_jobs) {
        w <- b$args$workers %||% b$args$bootstrap_workers %||% 1L
        if (!identical(as.numeric(w), 1)) .agri_abort("Nested bootstrap workers are blocked; use one worker per inner job.")
      }
    }
    extra <- unique(c(all.vars(ma$ziformula), all.vars(ma$dispformula),
      unlist(lapply(ea[intersect(names(ea), c("sigma.formula", "nu.formula", "tau.formula", "sigma", "nu", "tau"))], all.vars), use.names = FALSE)))
    extra <- intersect(extra, names(data))
    if (nm %in% extra || length(extra) && any(!stats::complete.cases(data[extra])))
      .agri_abort("Response-dependent or incomplete auxiliary model predictors are not supported.")
    for (key in intersect(names(ea), c("weights", "offset"))) {
      val <- ea[[key]]
      if (!is.numeric(val) || length(val) != nrow(data) || any(!is.finite(val)))
        .agri_abort("Batch weights and offsets must be finite numeric vectors aligned with original rows.")
      if (key == "weights" && any(val <= 0)) .agri_abort("Batch weights must be positive.")
    }
    resp <- agri_response(data, response = nm, denominator = den)
    phase <- "workflow"
    # NULL optional values with non-NULL workflow defaults should not override
    # those defaults (e.g. family = NULL); explicit NULL for optional jobs is fine.
    opts <- Filter(Negate(is.null), opts)
    wf <- do.call(agri_workflow, c(list(data = data, response = nm, design = design,
      design_args = design_args), opts))
    screen <- wf$family_scan$table
    model <- wf$selected_model
    if (!is.null(model)) {
      phase <- "row_contract"
      if (!identical(model$data, data) || !identical(model$design$fixed_terms, common$fixed_terms) ||
          !identical(model$design$random_terms, common$random_terms) ||
          !identical(model$design$experimental_units, common$experimental_units))
        .agri_abort("Fitted workflow changed original data or common design terms.")
      n_used <- tryCatch(as.integer(stats::nobs(model$engine_fit)), error = function(e) NA_integer_)
      if (length(n_used) != 1L) n_used <- NA_integer_
      if (!is.na(n_used) && n_used != nrow(data)) .agri_abort("Engine observation count differs from original rows.")
      if (model$engine %in% c("stats", "brglm2", "lme4", "glmmTMB")) {
        mf <- tryCatch(stats::model.frame(model$engine_fit), error = function(e) NULL)
        if (is.data.frame(mf)) {
          if (!identical(rownames(mf), rownames(data))) {
            row_mapping <- "mismatch"
            .agri_abort("Engine model frame row identities differ from original rows.")
          }
          row_mapping <- "verified_model_frame"
        }
      }
    }
    TRUE
  }), warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }), error = identity)
  if (inherits(ans, "error")) {
    reason <- conditionMessage(ans)
    status <- if (phase %in% c("preflight", "row_contract")) "blocked" else "failed"
    # Preserve screening metadata if a fitting error aborted the single workflow.
    # This recovery does not fit another model or change the original status.
    if (is.null(screen) && !is.null(resp)) {
      screen <- tryCatch({
        fam <- opts$family %||% "auto"
        agri_family_scan(data, resp, common, candidates = fam,
          tier = if (fam == "auto") opts$tier %||% 1L else max(opts$tier %||% 1L, 3L),
          fit = FALSE)$table
      }, error = function(e) NULL)
    }
  } else if (is.null(model)) {
    status <- if (identical(opts$select, FALSE)) "screen_only" else "no_selection"
    reason <- if (status == "screen_only") "Selection explicitly disabled." else "No unique admissible model or no fitted screening evidence."
  } else if (!.model_admissible(model)) {
    status <- "inadmissible"; reason <- "Selected fit did not pass numerical admissibility; inspect diagnostics."
  } else if (is.na(n_used)) {
    status <- "row_count_unverified"; reason <- "Engine nobs unavailable; review original row mapping locally."
  } else if (!identical(row_mapping, "verified_model_frame")) {
    status <- "row_mapping_unverified"
    reason <- "Observation count alone cannot establish engine row identity; inspect the retained fit locally."
  } else {
    partial <- (is.data.frame(wf$inference_failures) && nrow(wf$inference_failures) > 0L) ||
      is.null(wf$diagnostics) ||
      any(wf$bootstrap$ledger$status %in% c("failed", "blocked", "partial", "not_run")) ||
      any(wf$figure_ledger$status %in% c("failed", "blocked", "partial", "not_run")) || any(vapply(list(wf$factorial, wf$explicit_contrasts, wf$publication),
        function(x) !is.null(x$status) && x$status %in% c("failed", "blocked", "partial", "not_run"), logical(1)))
    status <- if (partial) "partial" else "returned"
    reason <- "Workflow returned; inspect individual diagnostics, inference and calibration status."
  }
  # A row-contract failure cannot be reused as a valid workflow result.
  if (status == "blocked") wf <- NULL
  au <- if (is.null(wf)) NULL else agri_audit(wf)
  if (is.null(au) && !is.null(resp)) au <- resp$audit
  au <- .audit_add(au, "multiresponse/request", "explicit", .inference_text(job$args))
  au <- .audit_add(au, "multiresponse/result", status, reason,
    if (status == "failed") "error" else if (status == "returned") "info" else "warning")
  warns <- unique(c(warns, model$warnings))
  if (length(warns)) au <- .audit_add(au, "multiresponse/warnings", "captured", paste(unique(warns), collapse = " | "), "warning")
  au$response <- nm
  scalar <- function(x, default) {
    if (is.null(x)) return(default)
    if (is.character(x) && length(x) == 1L && !is.na(x)) return(x)
    "invalid_request"
  }
  ledger <- data.frame(response = nm, denominator = scalar(opts$denominator, NA_character_),
    response_type = resp$type %||% NA_character_, requested_family = scalar(opts$family, "auto"),
    selected_family = model$family %||% NA_character_, engine = model$engine %||% NA_character_,
    n_input = nrow(data), n_observed = resp$n %||% NA_integer_, n_engine = n_used, row_mapping = row_mapping,
    status = status, reason = reason, seed = job$seed, warnings = paste(unique(warns), collapse = " | "),
    stringsAsFactors = FALSE)
  list(workflow = wf, screening = screen, ledger = ledger, audit = au)
}
