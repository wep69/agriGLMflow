# Explicit scalar contrast request; separate from legacy posthoc and Anodev.
.workflow_contrasts <- function(model, args) {
  if (is.null(args)) return(NULL)
  out <- list(status = "not_run", reason = "No model selected.", request = args,
              table = NULL, result = NULL, inference = NULL, audit = NULL)
  out$audit <- .audit_add(NULL, "workflow/contrast_request", "explicit", .inference_text(args))
  if (!is.null(model)) {
    x <- tryCatch(do.call(agri_simultaneous_contrasts, c(list(object = model), args)),
                  error = function(e) e)
    if (inherits(x, "error")) {
      out$status <- "failed"; out$reason <- conditionMessage(x)
    } else {
      out$result <- x; out$table <- x$table; out$inference <- x$inference
      out$status <- if (identical(x$family_status, "computed")) "computed" else "blocked"
      out$reason <- paste("Explicit contrast family", x$family_status, "; no omnibus P used.")
      out$audit <- rbind(out$audit, x$audit)
    }
  }
  out$audit <- .audit_add(out$audit, "workflow/explicit_contrasts", out$status, out$reason,
    if (out$status == "computed") "info" else if (out$status == "failed") "error" else "warning")
  out
}
