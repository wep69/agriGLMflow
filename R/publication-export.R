# Export recorded views only. Row identities remain visible even when stored as row names.
.publication_export_view <- function(entry, language) {
  d <- entry$display
  raw <- entry$data
  if (!is.data.frame(d) || !nrow(d) || !ncol(d) || anyDuplicated(names(d)) ||
      !identical(dim(d), dim(entry$data)) || !identical(names(d), names(entry$data)) ||
      !identical(rownames(d), rownames(entry$data))) .agri_abort("Invalid recorded publication view.")
  if (!all(names(d) %in% names(entry$headers))) .agri_abort("Missing publication header labels.")
  labels <- unname(entry$headers[names(d)])
  if (anyNA(labels)) .agri_abort("Missing publication header labels.")
  numeric <- vapply(entry$data, is.numeric, logical(1))
  if (!identical(rownames(d), as.character(seq_len(nrow(d))))) {
    id <- make.unique(c(names(d), ".row_id"))[ncol(d) + 1L]
    d[[id]] <- rownames(d)
    raw[[id]] <- rownames(raw)
    d <- d[c(id, setdiff(names(d), id))]
    raw <- raw[names(d)]
    labels <- c(if (language == "pt") "Identificador" else "Row identifier", labels)
    numeric <- c(FALSE, numeric)
  }
  list(data = d, raw = raw, labels = stats::setNames(labels, names(d)), numeric = unname(numeric), notes = entry$notes)
}

.publication_html_escape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}

.publication_export_title <- function(id, language) {
  en <- c(anodev = "Analysis of deviance", means = "Estimated means", contrasts = "Contrasts",
    factorial = "Factorial comparisons", factorial_families = "Comparison families", factorial_pairs = "Planned pairs",
    explicit_contrasts = "Explicit contrasts", trends = "Trends", comparison = "Model comparison", family_scan = "Family screening",
    diagnostics = "Diagnostics", dharma = "DHARMa diagnostics", dharma_category = "Category diagnostics",
    inference_failures = "Inference failures", figure_ledger = "Figure availability",
    distribution = "Distributional predictions", ledger = "Availability ledger", letters = "Letters", posthoc = "Post-hoc inference")
  pt <- c(anodev = "An\u00e1lise de deviance", means = "M\u00e9dias estimadas", contrasts = "Contrastes",
    factorial = "Desdobramentos fatoriais", factorial_families = "Fam\u00edlias de compara\u00e7\u00f5es", factorial_pairs = "Pares planejados",
    explicit_contrasts = "Contrastes expl\u00edcitos", trends = "Tend\u00eancias", comparison = "Compara\u00e7\u00e3o de modelos", family_scan = "Triagem de fam\u00edlias",
    diagnostics = "Diagn\u00f3sticos", dharma = "Diagn\u00f3sticos DHARMa", dharma_category = "Diagn\u00f3sticos por categoria",
    inference_failures = "Falhas de infer\u00eancia", figure_ledger = "Disponibilidade das figuras",
    distribution = "Predi\u00e7\u00f5es distribucionais", ledger = "Registro de disponibilidade", letters = "Letras", posthoc = "Infer\u00eancia p\u00f3s-teste")
  labels <- if (language == "pt") pt else en
  if (id %in% names(labels)) unname(labels[id]) else id
}

.publication_write_html <- function(views, path, language, title) {
  esc <- .publication_html_escape
  lines <- c("<!doctype html>", paste0('<html lang="', language, '"><head><meta charset="utf-8">'),
    '<meta name="viewport" content="width=device-width, initial-scale=1">', paste0("<title>", esc(title), "</title>"),
    "<style>body{font:16px/1.5 Arial,sans-serif;color:#202020;margin:2rem auto;padding:0 1rem;max-width:100rem}h1{font-size:1.6rem}h2{font-size:1.2rem;margin-top:2rem}.scroll{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:.9rem}caption{text-align:left;font-weight:bold;padding:.5rem 0}th,td{padding:.45rem .6rem;text-align:left;vertical-align:top;overflow-wrap:anywhere}thead{border-top:2px solid #222;border-bottom:1px solid #222}tbody{border-bottom:2px solid #222}.num{text-align:right;font-variant-numeric:tabular-nums}.notes{font-size:.83rem;margin:.5rem 0;overflow-wrap:anywhere}@media print{body{margin:0}thead{display:table-header-group}tr{break-inside:avoid}.scroll{overflow:visible}}</style>",
    "</head><body>", paste0("<h1>", esc(title), "</h1>"))
  for (id in names(views)) {
    v <- views[[id]]
    cells <- ifelse(v$numeric, '<td class="num">', '<td>')
    rows <- vapply(seq_len(nrow(v$data)), function(i) paste0("<tr>", paste0(cells,
      esc(vapply(v$data, function(z) as.character(z[i]), character(1))), "</td>", collapse = ""), "</tr>"), character(1))
    lines <- c(lines, '<section><div class="scroll"><table>', paste0("<caption>", esc(.publication_export_title(id, language)), "</caption>"),
      paste0('<thead><tr>', paste0('<th scope="col">', esc(v$labels), '</th>', collapse = ""), '</tr></thead><tbody>'),
      rows, "</tbody></table></div>", if (length(v$notes)) paste0('<p class="notes">', esc(v$notes), '</p>'), "</section>")
  }
  writeLines(enc2utf8(c(lines, "</body></html>")), path, useBytes = TRUE)
}

.publication_write_word <- function(views, path, language, title, landscape) {
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(
    page_size = officer::page_size(orient = if (landscape) "landscape" else "portrait"),
    page_margins = officer::page_mar(top = .75, bottom = .75, left = .75, right = .75)))
  doc <- officer::body_add_par(doc, title, style = "heading 1")
  for (id in names(views)) {
    v <- views[[id]]
    heading <- .publication_export_title(id, language)
    doc <- officer::body_add_par(doc, heading, style = "heading 2")
    ft <- flextable::flextable(v$data)
    ft <- flextable::set_header_labels(ft, values = as.list(v$labels))
    ft <- flextable::theme_booktabs(ft)
    ft <- flextable::font(ft, fontname = "Arial", part = "all")
    ft <- flextable::fontsize(ft, size = 10, part = "all")
    if (any(v$numeric)) ft <- flextable::align(ft, j = which(v$numeric), align = "right", part = "all")
    if (any(!v$numeric)) ft <- flextable::align(ft, j = which(!v$numeric), align = "left", part = "all")
    ft <- flextable::set_table_properties(ft, layout = "autofit", width = 1,
      opts_word = list(split = TRUE, repeat_headers = TRUE), word_title = heading)
    doc <- flextable::body_add_flextable(doc, ft)
    # Notes in editable paragraphs below the table, rather than repeating a long footer on each page.
    for (note in v$notes) doc <- officer::body_add_par(doc, note, style = "Normal")
  }
  print(doc, target = path)
  invisible(NULL)
}

#' Export recorded publication tables to Word, HTML, Excel or LaTeX
#' @param object Recorded results or an agri_publication_tables object.
#' @param path File path for a combined document, or existing directory for separate files.
#' @param format Output format. Explicitly choose docx, html, xlsx or tex.
#' @param tables Character vector of table identifiers, or NULL for all recorded identifiers.
#' @param separate Write one document per table and a separate availability ledger.
#' @param language Language when preparing a new publication view. NULL preserves an existing view or uses English.
#' @param digits,p_digits Formatting precision when preparing a new view.
#' @param title Document title, or NULL for the localized default.
#' @param overwrite Permit replacement of existing files. Defaults to FALSE.
#' @param landscape Use landscape A4 in Word and LaTeX. Defaults to TRUE for wide tables.
#' @return Data frame with one row per intended file, status, warnings, message and bytes.
#'   Availability ledger is attached as an attribute. No inference is recomputed.
#' @export
agri_export_tables <- function(object, path, format = c("docx", "html", "xlsx", "tex"), tables = NULL,
                               separate = FALSE, language = NULL, digits = 3L, p_digits = 4L,
                               title = NULL, overwrite = FALSE, landscape = TRUE) {
  format <- match.arg(format)
  for (flag in list(separate, overwrite, landscape)) if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
    .agri_abort("separate, overwrite and landscape must be scalar logical values.")
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) .agri_abort("Supply one output path.")
  if (!is.null(language)) language <- match.arg(language, c("en", "pt"))
  pub <- if (inherits(object, "agri_publication_tables")) object else
    agri_publication_tables(object, language = language %||% "en", digits = digits, p_digits = p_digits)
  if (!is.null(language) && !identical(language, pub$language)) .agri_abort("Prepare a new publication view to change its language.")
  language <- pub$language
  if (!language %in% c("en", "pt")) .agri_abort("Invalid publication language.")
  title <- title %||% if (language == "pt") "Tabelas cient\u00edficas" else "Scientific tables"
  if (!is.character(title) || length(title) != 1L || is.na(title) || !nzchar(title)) .agri_abort("Supply one document title.")
  if (format == "docx") {
    .require_pkg("flextable", "Word table export")
    .require_pkg("officer", "Word table export")
  }
  if (format == "xlsx") .require_pkg("openxlsx", "Excel table export")
  ledger <- pub$ledger
  if (!is.data.frame(ledger) || !all(c("table", "status", "rows", "reason") %in% names(ledger)) || anyNA(ledger$table) || anyDuplicated(ledger$table))
    .agri_abort("Invalid publication availability ledger.")
  ids <- tables %||% as.character(ledger$table)
  if (!is.character(ids) || anyNA(ids) || anyDuplicated(ids) || any(!ids %in% ledger$table) ||
      any(!grepl("^[a-z][a-z0-9_]*$", ids)) || "ledger" %in% ids) .agri_abort("Unknown, duplicate or invalid publication table identifiers.")
  ledger <- ledger[match(ids, ledger$table), , drop = FALSE]
  rownames(ledger) <- NULL
  available <- ids[ids %in% names(pub$tables)]
  if (any((ledger$status == "recorded") != (ledger$table %in% available))) .agri_abort("Publication ledger and recorded tables disagree.")
  views <- lapply(pub$tables[available], .publication_export_view, language = language)
  ledger_labels <- if (language == "pt") c(table = "Tabela", status = "Situa\u00e7\u00e3o", rows = "Linhas", reason = "Motivo") else
    c(table = "Table", status = "Status", rows = "Rows", reason = "Reason")
  ledger_view <- list(data = ledger, raw = ledger, labels = ledger_labels[names(ledger)], numeric = names(ledger) == "rows", notes = character())
  # An empty selection is not a publication; a nonempty unavailable selection is documented by its ledger.
  if (!length(ids)) .agri_abort("No tables requested.")
  views$ledger <- ledger_view
  if (separate) {
    if (!dir.exists(path)) .agri_abort("Create the output directory before exporting separate tables.")
    jobs <- lapply(names(views), function(id) views[id]); names(jobs) <- names(views)
    targets <- file.path(path, paste0(names(jobs), ".", format))
  } else {
    if (!dir.exists(dirname(path)) || tolower(tools::file_ext(path)) != format) .agri_abort("Output directory must exist and file extension must match format.")
    jobs <- list(combined = views); targets <- path
  }
  targets <- file.path(normalizePath(dirname(targets), mustWork = TRUE), basename(targets))
  if (anyDuplicated(tolower(targets))) .agri_abort("Output file names collide.")
  manifest <- lapply(seq_along(jobs), function(i) {
    dest <- targets[i]; notes <- character(); status <- "written"; msg <- ""
    tmp <- tempfile("agri-table-", tmpdir = dirname(dest), fileext = paste0(".", format))
    on.exit(unlink(tmp), add = TRUE)
    if (dir.exists(dest) || (file.exists(dest) && !overwrite)) {
      status <- "blocked"; msg <- "Target exists; no file written."
    } else {
      err <- tryCatch(withCallingHandlers({
        switch(format,
          html = .publication_write_html(jobs[[i]], tmp, language, title),
          docx = .publication_write_word(jobs[[i]], tmp, language, title, landscape),
          xlsx = .publication_write_xlsx(jobs[[i]], tmp, language, title),
          tex = .publication_write_latex(jobs[[i]], tmp, language, title, landscape))
        if (!file.exists(tmp) || is.na(file.info(tmp)$size) || file.info(tmp)$size <= 0) .agri_abort("Writer produced no nonempty file.")
        if (format == "docx" && !"word/document.xml" %in% utils::unzip(tmp, list = TRUE)$Name) .agri_abort("Invalid Word archive.")
        if (format == "xlsx" && !all(c("xl/workbook.xml", "[Content_Types].xml") %in% utils::unzip(tmp, list = TRUE)$Name)) .agri_abort("Invalid Excel archive.")
        if (!file.copy(tmp, dest, overwrite = overwrite)) .agri_abort("Unable to copy generated file to destination.")
        NULL
      }, warning = function(w) { notes <<- c(notes, conditionMessage(w)); invokeRestart("muffleWarning") }), error = identity)
      if (inherits(err, "error")) { status <- "failed"; msg <- conditionMessage(err) }
    }
    data.frame(table = names(jobs)[i], format = format, path = dest, status = status,
      bytes = if (status == "written") file.info(dest)$size else NA_real_,
      warnings = paste(unique(notes), collapse = " | "), message = msg, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, manifest); rownames(out) <- NULL
  attr(out, "availability") <- ledger
  out
}
