#' Export a single publication snapshot in multiple formats
#' @param object Recorded results or an agri_publication_tables object.
#' @param directory Existing output directory.
#' @param formats Unique character vector of docx, html, xlsx and/or tex.
#' @param stem Portable base name, without extension.
#' @param tables Optional table identifiers.
#' @param language,digits,p_digits Formatting options for a new snapshot.
#' @param title Optional document title.
#' @param overwrite,landscape Passed to agri_export_tables.
#' @return One manifest row per format, with the availability ledger attached.
#' @export
agri_export_table_batch <- function(object, directory, formats = c("docx", "html", "xlsx", "tex"),
                                    stem = "tables", tables = NULL, language = NULL,
                                    digits = 3L, p_digits = 4L, title = NULL,
                                    overwrite = FALSE, landscape = TRUE) {
  if (!is.character(directory) || length(directory) != 1L || is.na(directory) || !dir.exists(directory))
    .agri_abort("Supply an existing output directory.")
  if (!is.character(formats) || !length(formats) || anyNA(formats) || anyDuplicated(formats) ||
      !all(formats %in% c("docx", "html", "xlsx", "tex"))) .agri_abort("Choose unique supported formats.")
  if (!is.character(stem) || length(stem) != 1L || is.na(stem) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9_-]{0,79}$", stem) ||
      grepl("^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])$", toupper(stem))) .agri_abort("Supply a portable file stem.")
  for (flag in list(overwrite, landscape)) if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
    .agri_abort("overwrite and landscape must be scalar logical values.")
  if (!is.null(language)) language <- match.arg(language, c("en", "pt"))
  pub <- if (inherits(object, "agri_publication_tables")) object else
    agri_publication_tables(object, language = language %||% "en", digits = digits, p_digits = p_digits)
  if (!is.null(language) && !identical(language, pub$language)) .agri_abort("Prepare a new publication view to change its language.")
  ids <- tables %||% as.character(pub$ledger$table)
  if (!is.character(ids) || !length(ids) || anyNA(ids) || anyDuplicated(ids) ||
      !all(ids %in% pub$ledger$table)) .agri_abort("Unknown or duplicate publication table identifiers.")
  directory <- normalizePath(directory, mustWork = TRUE)
  result <- lapply(formats, function(fmt) {
    dest <- file.path(directory, paste0(stem, ".", fmt)); warnings <- character()
    ans <- tryCatch(withCallingHandlers(agri_export_tables(pub, dest, format = fmt, tables = ids,
      title = title, overwrite = overwrite, landscape = landscape), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
      }), error = identity)
    if (inherits(ans, "error")) return(data.frame(table = "combined", format = fmt, path = dest,
      status = "failed", bytes = NA_real_, warnings = paste(unique(warnings), collapse = " | "),
      message = conditionMessage(ans), stringsAsFactors = FALSE))
    ans$warnings <- paste(unique(c(warnings, ans$warnings)[nzchar(c(warnings, ans$warnings))]), collapse = " | ")
    attr(ans, "availability") <- NULL
    ans
  })
  out <- do.call(rbind, result); rownames(out) <- NULL
  attr(out, "availability") <- pub$ledger[match(ids, pub$ledger$table), , drop = FALSE]
  out
}

# Publication is an optional downstream view, not an inferential request.
.workflow_publication_options <- function(args) {
  .workflow_inference_args(args, c("language", "digits", "p_digits"), "publication_args")
  if (is.null(args)) return(NULL)
  opt <- utils::modifyList(list(language = "en", digits = 3L, p_digits = 4L), args, keep.null = TRUE)
  if (!is.character(opt$language) || length(opt$language) != 1L || is.na(opt$language) ||
      !opt$language %in% c("en", "pt")) .agri_abort("publication_args language must be en or pt.")
  for (d in list(opt$digits, opt$p_digits)) if (!is.numeric(d) || length(d) != 1L || !is.finite(d) ||
      d != floor(d) || d < 1L || d > 12L) .agri_abort("publication_args digits must be integers from 1 to 12.")
  opt
}

.workflow_publication <- function(object, opt) {
  if (is.null(opt)) return(NULL)
  ans <- tryCatch(do.call(agri_publication_tables, c(list(object = object), opt)), error = identity)
  if (inherits(ans, "error")) return(list(status = "failed", reason = conditionMessage(ans), tables = NULL))
  failed <- sum(ans$ledger$status == "failed")
  recorded <- sum(ans$ledger$status == "recorded")
  list(status = if (failed && recorded) "partial" else if (failed) "failed" else if (recorded) "prepared" else "unavailable",
    reason = sprintf("%d recorded tables; %d formatting failures; see availability ledger.", recorded, failed), tables = ans)
}
