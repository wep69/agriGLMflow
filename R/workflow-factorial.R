# Named opt-in requests only. Do not pass the workflow's fitted object twice.
.workflow_inference_args <- function(x, allowed, label, required = character()) {
  if (is.null(x)) return(invisible(NULL))
  if (!is.list(x) || (length(x) && (is.null(names(x)) || anyNA(names(x)) ||
      any(!nzchar(names(x))) || anyDuplicated(names(x)) || !all(names(x) %in% allowed))))
    .agri_abort(sprintf("%s must be a named list of supported arguments.", label))
  if (!all(required %in% names(x)) || any(vapply(x[required], is.null, logical(1))))
    .agri_abort(sprintf("%s requires explicit %s.", label, paste(required, collapse = ", ")))
  invisible(NULL)
}

.workflow_factorial <- function(model, args) {
  if (is.null(args)) return(NULL)
  out <- list(status = "not_run", reason = "", request = args, table = NULL,
              families = NULL, pair_ledger = NULL, tests = NULL,
              membership = NULL, alphabets = NULL, inference = NULL, audit = NULL)
  out$audit <- .audit_add(NULL, "workflow/factorial_request", "explicit",
                         .inference_text(args))
  if (is.null(model)) {
    out$reason <- "No model selected; the explicit factorial request was not executed."
  } else {
    tab <- tryCatch(do.call(agri_factorial_cld, c(list(object = model), args)),
                    error = function(e) e)
    if (inherits(tab, "error")) {
      out$status <- "failed"
      out$reason <- conditionMessage(tab)
    } else {
      out$table <- tab
      out$families <- attr(tab, "agri_cld_families")
      out$pair_ledger <- attr(tab, "agri_cld_pair_ledger")
      out$tests <- attr(tab, "agri_cld_tests")
      out$membership <- attr(tab, "agri_cld_membership")
      out$alphabets <- attr(tab, "agri_cld_alphabets")
      out$inference <- attr(tab, "agri_inference")
      computed <- out$families$status == "computed"
      out$status <- if (all(computed)) "computed" else if (any(computed)) "partial" else "blocked"
      out$reason <- sprintf("%d of %d planned families computed; no omnibus P used.",
                            sum(computed), length(computed))
      out$audit <- rbind(out$audit, attr(tab, "agri_audit"))
    }
  }
  out$audit <- .audit_add(out$audit, "workflow/factorial", out$status, out$reason,
                         if (out$status == "computed") "info" else if (out$status == "failed") "error" else "warning")
  out
}

.workflow_anodev_audit <- function(tab, model) {
  audit <- attr(tab, "audit", exact = TRUE)
  if (is.null(audit)) return(NULL)
  # Explicit Anodev includes the fitted model's audit as a prefix. Keep only
  # new rows when the prefix is identical; otherwise retain the full evidence.
  base <- model$audit
  n <- NROW(base)
  if (n > 0L && nrow(audit) >= n && identical(audit[seq_len(n), , drop = FALSE], base))
    audit <- audit[-seq_len(n), , drop = FALSE]
  audit
}
