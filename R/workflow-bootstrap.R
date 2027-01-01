# Explicit independent bootstrap jobs; no omnibus test triggers resampling.
.workflow_bootstrap_options <- function(jobs) {
  if (is.null(jobs)) return(NULL)
  if (!is.list(jobs) || !length(jobs) || is.null(names(jobs)) || anyNA(names(jobs)) ||
      anyDuplicated(tolower(names(jobs))) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", names(jobs))))
    .agri_abort("bootstrap_args requires a named list of jobs with unique safe identifiers.")
  allowed <- list(resample = c("R", "unit", "type", "seed", "statistic", "newdata", "workers"),
    distribution = c("newdata", "type", "probs", "threshold", "R", "seed", "workers"),
    means = c("specs", "scale", "at", "level", "bootstrap", "bootstrap_seed", "bootstrap_workers"),
    contrasts = c("specs", "scale", "method", "control", "bootstrap", "bootstrap_seed", "bootstrap_workers"),
    cld = c("factors", "focal", "adjust", "scope", "alpha", "R", "seed", "workers", "language"))
  for (job in jobs) {
    .workflow_inference_args(job, c("operation", "args", "interval_args"), "bootstrap job", c("operation", "args"))
    op <- job$operation
    if (!is.character(op) || length(op) != 1L || is.na(op) || !op %in% names(allowed)) .agri_abort("Unknown bootstrap operation.")
    req <- switch(op, resample = c("R", "type", "statistic"), distribution = c("R", "type"),
      means = c("specs", "bootstrap"), contrasts = c("specs", "bootstrap"), cld = c("factors", "R"))
    .workflow_inference_args(job$args, allowed[[op]], "bootstrap job args", req)
    n <- if (op %in% c("means", "contrasts")) job$args$bootstrap else job$args$R
    if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1 || n > .Machine$integer.max || n != floor(n))
      .agri_abort("Specify a positive integer replicate count for every bootstrap job.")
    if (!is.null(job$interval_args)) {
      if (!op %in% c("resample", "distribution")) .agri_abort("interval_args applies only to resample and distribution jobs.")
      .workflow_inference_args(job$interval_args, c("method", "level", "means", "contrasts", "ratios", "odds_ratios"), "interval_args")
    }
  }
  jobs
}

.workflow_bootstrap <- function(model, jobs) {
  if (is.null(jobs)) return(NULL)
  results <- list(); audit <- NULL; ledger <- NULL
  for (id in names(jobs)) {
    j <- jobs[[id]]; op <- j$operation; warns <- character(); status <- "not_run"
    reason <- "No model selected."; b <- tab <- meta <- NULL
    if (!is.null(model)) {
      ans <- tryCatch(withCallingHandlers({
        fun <- switch(op, resample = agri_bootstrap, distribution = agri_distribution_bootstrap,
          means = agri_means, contrasts = agri_contrasts, cld = agri_bootstrap_cld)
        args <- j$args
        if (op %in% c("means", "contrasts")) {
          if (!model$engine %in% c("stats", "lme4", "glmmTMB")) .agri_abort("Workflow means/contrasts bootstrap requires a supported emmeans engine; use distribution for other adapters.")
          args$adjust <- "none"
        }
        z <- do.call(fun, c(list(object = model), args))
        b <- if (inherits(z, "agri_bootstrap")) z else z$bootstrap
        if (!inherits(b, "agri_bootstrap")) .agri_abort("No bootstrap evidence returned.")
        tab <- if (inherits(z, "agri_bootstrap")) do.call(agri_bootstrap_intervals, c(list(object = z), j$interval_args)) else z$table
        meta <- attr(tab, "agri_inference") %||% z$inference
        z
      }, warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }), error = identity)
      if (inherits(ans, "error")) { status <- "failed"; reason <- conditionMessage(ans) } else {
        usable <- if (op == "cld") is.finite(tab$shared_frequency) else is.finite(tab$lower.CL) & is.finite(tab$upper.CL)
        status <- if (!any(usable)) "blocked" else if (!all(usable)) "partial" else if (b$R < 1000L) "preliminary" else "pending_calibration"
        reason <- sprintf("%d/%d raw replicates successful; %d/%d estimands with available results. No automatic decisions.", b$successful, b$R, sum(usable), length(usable))
        results[[id]] <- list(result = ans, bootstrap = b, table = tab, inference = meta)
      }
    }
    if (is.null(results[[id]])) results[[id]] <- list(bootstrap = b, table = tab, inference = meta)
    results[[id]]$request <- j
    results[[id]]$status <- status
    ledger <- rbind(ledger, data.frame(job = id, operation = op, status = status, reason = reason,
      requested = if (is.null(b)) NA_integer_ else b$R, successful = if (is.null(b)) NA_integer_ else b$successful,
      warnings = paste(unique(warns), collapse = " | "), stringsAsFactors = FALSE))
    audit <- .audit_add(audit, paste0("workflow/bootstrap/", id), status, paste(reason, .inference_text(j)),
      if (status == "failed") "error" else if (status %in% c("blocked", "not_run", "partial", "preliminary")) "warning" else "info")
  }
  list(jobs = results, ledger = ledger, audit = audit)
}
