# Check association by reconstructing the deterministic adjustment only.
.multiresponse_check_adjustment <- function(object, adjustment) {
  if (!inherits(adjustment, "agri_response_adjustment")) .agri_abort("Expected a recorded response adjustment.")
  check <- suppressWarnings(agri_adjust_responses(object, adjustment$hypotheses, adjustment$adjust,
    adjustment$alpha, adjustment$missing, adjustment$family_id))
  if (!identical(check$table, adjustment$table) || !identical(check$status, adjustment$status))
    .agri_abort("Adjustment does not match the recorded batch hypotheses and P values.")
  invisible(TRUE)
}

# Consolidation only. All numeric results retain the original estimand and scale.
.multiresponse_view_ok <- function(object, nm) {
  i <- match(nm, object$ledger$response)
  !is.na(i) && object$ledger$status[i] %in% c("returned", "partial") &&
    identical(object$ledger$row_mapping[i], "verified_model_frame") &&
    !is.null(object$results[[nm]]$selected_model) && .model_admissible(object$results[[nm]]$selected_model)
}

.multiresponse_key_match <- function(grid, tab, keys) {
  # Match by tuples, not concatenated labels (which may contain separators).
  vapply(seq_len(nrow(grid)), function(i) {
    same <- rep(TRUE, nrow(tab))
    for (k in keys) same <- same & as.character(tab[[k]]) == as.character(grid[[k]][i])
    j <- which(same %in% TRUE)
    if (length(j) == 1L) j else NA_integer_
  }, integer(1))
}

#' Prepare consolidated publication tables for multiple responses
#' @param object Recorded agri_multiresponse object.
#' @param adjustment Optional recorded agri_response_adjustment from this batch; defaults to the stored adjustment.
#' @param factors Optional ordered common cell keys; defaults to declared treatment columns.
#' @param language Language of presentation.
#' @param digits,p_digits Decimal places for display only.
#' @return An agri_publication_tables object with response index, per-response tables,
#'   consolidated Anodev, cell estimates, availability and optional across-response decisions.
#' @details Only explicit scalar factorial tables with matching ordered factors (or scalar
#'   single-factor means) enter the wide view. No new inference is performed. Inadmissible
#'   responses retain their availability and screening records but not inferential tables.
#'   Column prefixes identify response-specific estimates, not a common measurement scale.
#' @export
agri_multiresponse_tables <- function(object, adjustment = NULL, factors = NULL,
    language = c("en", "pt"), digits = 3L, p_digits = 4L, style = c("full", "journal", "compact")) {
  style <- match.arg(style)
  if (!inherits(object, "agri_multiresponse")) .agri_abort("Expected an agri_multiresponse object.")
  language <- match.arg(language); pt <- language == "pt"
  for (d in list(digits, p_digits)) if (!is.numeric(d) || length(d) != 1L || !is.finite(d) || d != floor(d) || d < 1L || d > 12L)
    .agri_abort("digits and p_digits must be integers from 1 to 12.")
  responses <- object$responses
  if (!length(responses) || anyDuplicated(responses) || !identical(as.character(object$ledger$response), responses))
    .agri_abort("Invalid response ledger.")
  ids <- sprintf("r%03d", seq_along(responses)); names(ids) <- responses
  factors <- factors %||% object$design$treatment %||% character()
  if (!is.character(factors) || anyNA(factors) || anyDuplicated(factors) ||
      !all(factors %in% object$design$treatment)) .agri_abort("Choose unique declared treatment factors for the cell view.")
  if (is.null(adjustment)) adjustment <- object[["adjustment", exact = TRUE]]
  if (!is.null(adjustment)) .multiresponse_check_adjustment(object, adjustment)
  entries <- list(); ledger <- list(); amap <- list(); cells <- list(); cell_status <- list()
  put <- function(id, tab = NULL, notes = character(), reason = "No recorded result.", kind = "recorded") {
    if (is.null(tab) || !is.data.frame(tab) || !nrow(tab)) {
      ledger[[id]] <<- data.frame(table = id, status = "unavailable", rows = 0L, reason = reason)
      return(invisible(NULL))
    }
    p <- agri_publication_tables(tab, language, digits, p_digits, style = style)
    if (!length(p$tables)) {
      ledger[[id]] <<- data.frame(table = id, status = "failed", rows = nrow(tab), reason = p$ledger$reason[1L])
      return(invisible(NULL))
    }
    e <- p$tables[[1L]]; e$notes <- unique(c(notes, e$notes)); e$kind <- kind
    entries[[id]] <<- e
    ledger[[id]] <<- data.frame(table = id, status = "recorded", rows = nrow(tab), reason = "Recorded results only.")
  }
  index <- data.frame(response_id = unname(ids), response = responses, stringsAsFactors = FALSE)
  put("response_index", index)
  put("batch_status", object$ledger)
  put("batch_audit", object$audit)
  for (nm in responses) {
    id <- ids[[nm]]; w <- object$results[[nm]]; valid <- .multiresponse_view_ok(object, nm)
    note <- paste(if (pt) "Resposta" else "Response", nm, "|", id)
    put(paste0(id, "_status"), object$ledger[object$ledger$response == nm, , drop = FALSE], note)
    put(paste0(id, "_screening"), object$screening[[nm]], note)
    put(paste0(id, "_audit"), object$audit[object$audit$response %in% nm, , drop = FALSE], note)
    if (valid) {
      p <- tryCatch(agri_publication_tables(w, language, digits, p_digits, style = style), error = identity)
      if (inherits(p, "error")) put(paste0(id, "_workflow"), reason = conditionMessage(p)) else {
        for (j in seq_len(nrow(p$ledger))) {
          k <- as.character(p$ledger$table[j]); key <- paste0(id, "_", k)
          # Keep export identifiers portable even for user-defined bootstrap jobs.
          if (!grepl("^[a-z][a-z0-9_]*$", key) || key %in% names(ledger)) {
            key <- paste0(id, "_item_", j)
            while (key %in% names(ledger)) key <- paste0(key, "_x")
          }
          row <- p$ledger[j, , drop = FALSE]; row$table <- key; ledger[[key]] <- row
          if (k %in% names(p$tables)) {
            e <- p$tables[[k]]; e$notes <- unique(c(note, paste("Original table", k), e$notes)); entries[[key]] <- e
          }
        }
      }
      t <- w$anova
      req <- c("source", "component", "scope", "df", "statistic", "p.value", "test", "status")
      if (is.data.frame(t) && nrow(t) && all(req %in% names(t)) && !is.null(attr(t, "agri_anodev"))) {
        extra <- intersect(c("df_den", "deviance", "mean_deviance", "percent_deviance", "reason"), names(t))
        a <- t[c(req, extra)]
        a$anova_type <- attr(t, "agri_anodev")$type %||% NA_character_
        a$response_id <- id; a$response_name <- nm
        a$model_family <- object$ledger$selected_family[match(nm, responses)]
        a$engine <- object$ledger$engine[match(nm, responses)]
        amap[[nm]] <- a
      }
    } else put(paste0(id, "_inference"), reason = "Batch fit unavailable or inadmissible; inference excluded from consolidated views.")
    tab <- if (valid) w$factorial$table else NULL
    meta <- if (valid) w$factorial$inference else NULL
    reason <- "No compatible recorded scalar factorial or mean table."
    source <- "factorial"
    if (is.null(tab) && valid && length(factors) == 1L) {
      tab <- w$means$table; meta <- w$means$inference; source <- "means"
    }
    est <- intersect(c("response", "prob", "rate", "emmean", "estimate", "mu"), names(tab))
    compatible <- length(factors) > 0L && is.data.frame(tab) && nrow(tab) > 0L &&
      all(factors %in% names(tab)) && !anyNA(tab[factors]) && !anyDuplicated(tab[factors]) &&
      !"outcome" %in% names(tab) && length(est) == 1L && !est %in% factors && is.numeric(tab[[est]]) &&
      (source != "factorial" || identical(names(w$factorial$alphabets), factors))
    if (compatible) {
      keep <- unique(c(factors, est, intersect(c("SE", "df", "lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL",
        ".cld", ".cld_lower", ".cld_upper", ".cld_greek", ".cell_status"), names(tab))))
      z <- tab[keep]
      for (k in factors) z[[k]] <- as.character(z[[k]])
      cells[[nm]] <- z
      reason <- "Cell keys verified; estimands retained on their original scales."
    }
    cell_status[[nm]] <- data.frame(response_id = id, response_name = nm, status = if (compatible) "recorded" else "unavailable",
      source = if (compatible) source else NA_character_, estimate_column = if (compatible) est else NA_character_,
      display_scale = if (compatible) .inference_text(meta$display_scale) else NA_character_,
      estimand = if (compatible) .inference_text(meta$estimand_component) else NA_character_,
      reason = reason, stringsAsFactors = FALSE)
  }
  put("cell_availability", do.call(rbind, unname(cell_status)))
  if (length(amap)) {
    cols <- unique(unlist(lapply(amap, names), use.names = FALSE))
    a <- do.call(rbind, lapply(amap, function(z) { for (k in setdiff(cols, names(z))) z[[k]] <- NA; z[cols] }))
    rownames(a) <- NULL
    put("anodev_combined", a, if (pt) "Testes originais por resposta; nenhum ajuste conjunto implicito." else "Original response-specific tests; no implicit joint adjustment.", kind = "anodev")
  } else put("anodev_combined", reason = "No explicit standardized Anodev table available.")
  if (length(cells)) {
    grid <- unique(do.call(rbind, lapply(cells, function(z) z[factors]))); rownames(grid) <- NULL
    wide <- grid
    for (nm in responses) {
      id <- ids[[nm]]; z <- cells[[nm]]
      if (is.null(z)) {
        key <- paste0(id, "__status")
        if (key %in% names(wide)) .agri_abort("Cell key collides with response status.")
        wide[[key]] <- "unavailable"; next
      }
      ix <- .multiresponse_key_match(grid, z, factors)
      for (k in setdiff(names(z), factors)) {
        key <- paste0(id, "__", k)
        if (key %in% names(wide)) .agri_abort("Cell key collides with a response-specific column.")
        wide[[key]] <- z[[k]][ix]
      }
      key <- paste0(id, "__status")
      if (key %in% names(wide)) .agri_abort("Cell key collides with response status.")
      wide[[key]] <- ifelse(is.na(ix), "unavailable", if (".cell_status" %in% names(z)) z$.cell_status[ix] else "recorded")
    }
    put("means_side_by_side", wide, c(if (pt) "Colunas por resposta, sem escala comum. Letras comparam tratamentos somente dentro da familia original; nao comparar respostas." else "Response-specific columns, no common scale. Letters compare treatments within their original family only; do not compare responses.",
      if (pt) "Consulte cell_availability, response_index e as tabelas individuais para escalas, ajustes e alfabetos." else "See cell_availability, response_index and individual tables for scales, adjustments and alphabets."), kind = "letters")
  } else put("means_side_by_side", reason = "No compatible cell-keyed estimates; no implicit refit or averaging.")
  if (!is.null(adjustment)) {
    put("across_response_tests", adjustment$table, adjustment$notes, kind = "contrasts")
    put("across_response_audit", adjustment$audit)
    for (nm in responses) put(paste0(ids[[nm]], "_across_tests"),
      adjustment$table[adjustment$table$response == nm, , drop = FALSE],
      c(adjustment$notes, "Subset for this response; adjustment refers to the full planned family, not this subset."), kind = "contrasts")
  } else put("across_response_tests", reason = "No explicit across-response adjustment supplied.")
  out <- do.call(rbind, unname(ledger)); rownames(out) <- NULL
  structure(list(tables = entries, ledger = out, language = language, digits = digits, p_digits = p_digits,
    schema_version = "1.0", style = style, response_index = index, adjustment = adjustment), class = "agri_publication_tables")
}

#' Export one workbook per recorded response
#' @param object An agri_multiresponse object or consolidated publication snapshot.
#' @param directory Existing directory.
#' @param language,digits,p_digits Formatting options when preparing a new snapshot.
#' @param overwrite Allow replacement of existing files.
#' @return Manifest of workbook paths, response identifiers and export status.
#' @export
agri_export_responses <- function(object, directory, language = NULL, digits = 3L, p_digits = 4L, overwrite = FALSE) {
  if (!is.character(directory) || length(directory) != 1L || is.na(directory) || !dir.exists(directory)) .agri_abort("Supply an existing directory.")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) .agri_abort("overwrite must be logical.")
  p <- if (inherits(object, "agri_publication_tables")) object else agri_multiresponse_tables(object, language = language %||% "en", digits = digits, p_digits = p_digits)
  if (!is.null(language) && !identical(language, p$language)) .agri_abort("Prepare a new snapshot to change language.")
  ix <- p$response_index
  if (!is.data.frame(ix) || !nrow(ix) || !all(c("response_id", "response") %in% names(ix)) || anyNA(ix$response_id) || anyDuplicated(ix$response_id) || any(!grepl("^r[0-9]+$", ix$response_id))) .agri_abort("Supply a consolidated multiresponse snapshot.")
  out <- lapply(seq_len(nrow(ix)), function(i) {
    id <- ix$response_id[i]; keys <- p$ledger$table[startsWith(p$ledger$table, paste0(id, "_"))]
    path <- file.path(directory, paste0(id, ".xlsx"))
    z <- tryCatch(agri_export_tables(p, path, format = "xlsx", tables = c("response_index", keys),
      title = paste(ix$response[i], "(", id, ")"), overwrite = overwrite), error = identity)
    if (inherits(z, "error")) z <- data.frame(table = "combined", format = "xlsx", path = path,
      status = "failed", bytes = NA_real_, warnings = "", message = conditionMessage(z), stringsAsFactors = FALSE)
    attr(z, "availability") <- NULL
    z$response_id <- id; z$response <- ix$response[i]; z
  })
  ans <- do.call(rbind, out); rownames(ans) <- NULL; ans
}
