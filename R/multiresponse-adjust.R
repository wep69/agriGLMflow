#' Adjust a prespecified family of hypotheses across responses
#' @param object Result of agri_multiresponse.
#' @param hypotheses Named list of planned hypotheses. Each entry contains
#'   response, source (anova or contrast), and keys, a named character vector.
#'   For anova use source and component; for contrast use contrast and all
#'   declared by variables. Names identify hypotheses, not row positions.
#' @param adjust Across-response adjustment method.
#' @param alpha Decision threshold.
#' @param missing Policy for unavailable tests. Block the whole family, or
#'   use one solely for adjustment while keeping the unavailable results NA.
#'   Conservative substitution is not enabled with BH.
#' @param family_id User-defined identifier of the prespecified family.
#' @return List with hypothesis ledger, original plan, notes and audit.
#' @details Uses unadjusted P values from explicit Anodev or explicit contrast
#'   requests only. Does not change the within-response adjustment or letters.
#'   Define hypotheses before inspecting results. Holm and Bonferroni control
#'   FWER and BY controls FDR under arbitrary dependence given valid marginal
#'   tests. BH requires independence or suitable positive dependence. No
#'   simultaneous interval claim is made. See stats::p.adjust.
#' @export
agri_adjust_responses <- function(object, hypotheses, adjust = c("holm", "bonferroni", "BH", "BY"),
    alpha = 0.05, missing = c("block", "conservative"), family_id = "across_responses") {
  if (!inherits(object, "agri_multiresponse")) .agri_abort("Expected an agri_multiresponse object.")
  adjust <- match.arg(adjust); missing <- match.arg(missing)
  .multiresponse_validate_plan(object$responses, hypotheses, adjust, alpha, missing, family_id)
  if (adjust == "BH") .agri_warn("BH needs independence or suitable positive dependence of valid P values; use BY if this cannot be justified.")
  ledger <- do.call(rbind, lapply(seq_along(hypotheses), function(i) {
    h <- hypotheses[[i]]
    z <- .response_hypothesis(object, h)
    data.frame(hypothesis = names(hypotheses)[i], response = h$response, source = h$source,
      keys = paste(paste(names(h$keys), h$keys, sep = "="), collapse = " | "),
      engine = object$ledger$engine[match(h$response, object$ledger$response)],
      model_family = object$ledger$selected_family[match(h$response, object$ledger$response)],
      test = z$test, within_adjustment = z$adjust,
      p.value.raw = z$raw, p.value.within = z$within, status = z$status, reason = z$reason,
      stringsAsFactors = FALSE)
  }))
  rownames(ledger) <- NULL
  valid <- ledger$status == "computed"
  ledger$p.value.across <- NA_real_
  applied <- all(valid) || (any(valid) && missing == "conservative")
  if (applied) {
    p <- ledger$p.value.raw; p[!valid] <- 1
    adj <- stats::p.adjust(p, method = adjust)
    ledger$p.value.across[valid] <- adj[valid]
  }
  ledger$reject_across <- ifelse(is.na(ledger$p.value.across), NA, ledger$p.value.across < alpha)
  ledger$family_id <- family_id; ledger$family_size <- nrow(ledger)
  ledger$adjustment_across <- adjust; ledger$alpha_across <- alpha
  status <- if (all(valid)) "computed" else if (applied) "partial_conservative" else "blocked_incomplete"
  notes <- c("The across-response adjustment uses original marginal P values, not within-response adjusted P values.",
    "Only this prespecified family is covered. Do not select hypotheses by observed significance or combine decisions from several families as a single controlled procedure.",
    "Existing confidence intervals and compact letters are unchanged; no simultaneous coverage across responses is asserted.",
    if (adjust == "BH") "BH requires independence or suitable positive dependence; positive response correlation alone is insufficient." else "Control requires valid marginal P values, including any model-selection effects.",
    if (missing == "conservative") "Unavailable tests contribute one internally and retain NA for reported P and decisions; the planned family size is unchanged." else "Any unavailable planned test blocks all across-response adjusted decisions.")
  audit <- .audit_add(NULL, "multiresponse/adjustment", status,
    paste(family_id, adjust, "alpha", alpha, "planned", nrow(ledger), "valid", sum(valid), "missing", missing),
    if (status == "computed") "info" else "warning")
  for (i in seq_len(nrow(ledger))) audit <- .audit_add(audit, "multiresponse/hypothesis", ledger$status[i],
    paste(ledger$hypothesis[i], ledger$response[i], ledger$keys[i], ledger$reason[i]), if (valid[i]) "info" else "warning")
  structure(list(table = ledger, hypotheses = hypotheses, family_id = family_id, adjust = adjust,
    alpha = alpha, missing = missing, status = status, notes = notes, audit = audit), class = "agri_response_adjustment")
}

.response_hypothesis <- function(object, h) {
  unavailable <- function(reason) list(raw = NA_real_, within = NA_real_, test = NA_character_,
    adjust = NA_character_, status = "unavailable", reason = reason)
  run <- object$results[[h$response]]
  st <- object$ledger$status[match(h$response, object$ledger$response)]
  if (length(st) != 1L || !.multiresponse_view_ok(object, h$response))
    return(unavailable("No admissible response workflow with verified row identity."))
  if (h$source == "anova") {
    tab <- run$anova; meta <- attr(tab, "agri_anodev", exact = TRUE)
    if (is.null(meta) || !is.data.frame(tab)) return(unavailable("Explicit Anodev not available."))
    req <- c("source", "component", "scope", "status", "p.value", "test")
    if (!all(req %in% names(tab))) return(unavailable("Explicit Anodev schema not available."))
  } else {
    res <- run$explicit_contrasts; tab <- res$table
    if (is.null(res) || !identical(res$status, "computed") || !is.data.frame(tab))
      return(unavailable("Complete explicit contrast request not available."))
    expected <- c("contrast", res$inference$planned_by)
    if (!setequal(names(h$keys), expected)) return(unavailable("Contrast selector must specify all and only the declared by variables."))
    if (!all(c(expected, "p.value.raw", "p.value.adj", "adjustment", "family_status") %in% names(tab)))
      return(unavailable("Raw contrast probabilities not identifiable."))
  }
  idx <- rep(TRUE, nrow(tab))
  for (k in names(h$keys)) idx <- idx & !is.na(tab[[k]]) & as.character(tab[[k]]) == h$keys[[k]]
  i <- which(idx %in% TRUE)
  if (length(i) != 1L) return(unavailable("Selector must identify exactly one stored hypothesis."))
  if (h$source == "anova") {
    if (!identical(tab$status[i], "computed") || !identical(tab$scope[i], "fixed"))
      return(unavailable("Not a computed fixed-effect Anodev hypothesis."))
    raw <- tab$p.value[i]; within <- raw; adj <- "none"; test <- paste(meta$type, tab$test[i])
  } else {
    if (!identical(tab$family_status[i], "computed")) return(unavailable("Incomplete contrast family."))
    raw <- tab$p.value.raw[i]; within <- tab$p.value.adj[i]; adj <- tab$adjustment[i]
    test <- paste(res$result$method, "two-sided")
  }
  if (!is.numeric(raw) || !is.finite(raw) || raw < 0 || raw > 1 ||
      !is.numeric(within) || !is.finite(within) || within < 0 || within > 1)
    return(unavailable("Invalid raw or within-response P value."))
  list(raw = raw, within = within, test = test, adjust = adj, status = "computed", reason = "Stored planned hypothesis; no refit.")
}

# Validate the complete planned family before any fit when called from the batch.
.multiresponse_validate_plan <- function(responses, hypotheses, adjust, alpha, missing, family_id) {
  scalar <- function(v) is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    .agri_abort("alpha must lie strictly between zero and one.")
  if (!scalar(family_id) || !is.list(hypotheses) || length(hypotheses) < 2L ||
      is.null(names(hypotheses)) || anyNA(names(hypotheses)) || any(!nzchar(names(hypotheses))) || anyDuplicated(names(hypotheses)))
    .agri_abort("Provide a family identifier and at least two uniquely named planned hypotheses.")
  for (h in hypotheses) {
    if (!is.list(h) || length(h) != 3L || !setequal(names(h), c("response", "source", "keys")) ||
        !scalar(h$response) || !h$response %in% responses || !scalar(h$source) ||
        !h$source %in% c("anova", "contrast") || !is.character(h$keys) || !length(h$keys) ||
        is.null(names(h$keys)) || anyNA(h$keys) || anyNA(names(h$keys)) ||
        any(!nzchar(names(h$keys))) || any(!nzchar(h$keys)) || anyDuplicated(names(h$keys)))
      .agri_abort("Each hypothesis needs an existing response, source and unique named character keys.")
    if (h$source == "anova" && !setequal(names(h$keys), c("source", "component")))
      .agri_abort("Anodev keys must specify source and component.")
    if (h$source == "contrast" && !"contrast" %in% names(h$keys))
      .agri_abort("Contrast keys must specify contrast and all by variables.")
  }
  canonical <- lapply(hypotheses, function(h) list(response = h$response, source = h$source,
    keys = h$keys[sort(names(h$keys))]))
  if (anyDuplicated(canonical)) .agri_abort("Duplicate planned hypothesis selectors.")
  if (length(unique(vapply(hypotheses, function(h) h$response, character(1)))) < 2L)
    .agri_abort("An across-response family must contain at least two responses.")
  if (adjust == "BH" && missing == "conservative")
    .agri_abort("BH with conservative missing-test substitution is not enabled; use block or BY.")
  invisible(TRUE)
}
