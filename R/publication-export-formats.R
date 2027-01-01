# Additional publication writers. All values come from recorded views.
.publication_excel_text <- function(x) {
  x <- enc2utf8(as.character(x))
  present <- !is.na(x)
  if (any(nchar(x[present], type = "chars") > 32767L) ||
      any(grepl("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", x[present], perl = TRUE)))
    .agri_abort("Excel cell text exceeds its limit or contains invalid XML controls.")
  x
}

.publication_excel_name <- function(id, prefix, used) {
  base <- substr(paste0(prefix, id), 1L, 31L)
  nm <- base; k <- 1L
  while (tolower(nm) %in% tolower(used)) {
    suffix <- paste0("_", k)
    nm <- paste0(substr(base, 1L, 31L - nchar(suffix)), suffix)
    k <- k + 1L
  }
  nm
}

.publication_write_xlsx <- function(views, path, language, title) {
  wb <- openxlsx::createWorkbook()
  pt <- language == "pt"
  header <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#E9EEF2", border = "Bottom", wrapText = TRUE)
  wrapped <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  used <- "notes"
  notes <- list()
  write_sheet <- function(nm, d, labels, raw = FALSE) {
    if (nrow(d) > 1048575L || ncol(d) > 16384L) .agri_abort("Table exceeds Excel worksheet dimensions.")
    names(d) <- .publication_excel_text(labels)
    nonfinite <- list()
    for (j in seq_along(d)) {
      z <- d[[j]]
      if (raw && (is.double(z) || is.integer(z)) && !is.object(z)) {
        ix <- which(is.infinite(z) | is.nan(z))
        if (length(ix)) {
          nonfinite[[as.character(j)]] <- list(row = ix, text = as.character(z[ix]))
          z[ix] <- NA
        }
        d[[j]] <- z
      } else if (raw && is.logical(z) && !is.object(z)) {
        d[[j]] <- z
      } else {
        # Strip formula, hyperlink and other special Excel classes. Character data are literal text.
        d[[j]] <- .publication_excel_text(z)
      }
    }
    openxlsx::addWorksheet(wb, nm, gridLines = FALSE)
    openxlsx::writeData(wb, nm, d, headerStyle = header, keepNA = FALSE, na.string = NULL)
    for (j in names(nonfinite)) {
      v <- nonfinite[[j]]
      for (i in seq_along(v$row)) openxlsx::writeData(wb, nm, v$text[i], startCol = as.integer(j),
        startRow = v$row[i] + 1L, colNames = FALSE, rowNames = FALSE)
    }
    openxlsx::freezePane(wb, nm, firstRow = TRUE)
    widths <- vapply(seq_along(d), function(j) {
      z <- as.character(utils::head(d[[j]], 200L))
      max(12, min(45, max(nchar(c(names(d)[j], z), type = "width"), na.rm = TRUE) + 2))
    }, numeric(1))
    openxlsx::setColWidths(wb, nm, cols = seq_along(d), widths = widths)
  }
  for (id in names(views)) {
    v <- views[[id]]
    raw <- .publication_excel_name(id, "raw_", used); used <- c(used, raw)
    fmt <- .publication_excel_name(id, "view_", used); used <- c(used, fmt)
    d_raw <- v$raw
    # Keep even completely missing rows identifiable in Excel.
    row_id <- make.unique(c(names(d_raw), ".excel_row"))[ncol(d_raw) + 1L]
    d_raw[[row_id]] <- seq_len(nrow(d_raw))
    d_raw <- d_raw[c(row_id, setdiff(names(d_raw), row_id))]
    write_sheet(raw, d_raw, names(d_raw), raw = TRUE)
    write_sheet(fmt, v$data, unname(v$labels), raw = FALSE)
    n <- c(.publication_export_title(id, language), v$notes)
    notes[[id]] <- data.frame(table = id, raw_sheet = raw, display_sheet = fmt, note = n,
      stringsAsFactors = FALSE)
  }
  n <- do.call(rbind, unname(notes))
  general <- if (pt) c(title, "Abas raw: primeira coluna identifica a posi\u00e7\u00e3o da linha; valores num\u00e9ricos sem arredondamento deliberado; Excel tem precis\u00e3o de cerca de 15 algarismos significativos.",
    "NA num\u00e9rico: c\u00e9lula vazia. Inf, -Inf e NaN: texto. Classes especiais s\u00e3o representadas como texto.",
    "Abas view: texto formatado para publica\u00e7\u00e3o, n\u00e3o para c\u00e1lculos. A fonte R permanece a refer\u00eancia integral.") else
    c(title, "Raw sheets: first column records row position; numeric values without deliberate rounding; Excel has about 15 significant digits of precision.",
      "Numeric NA: blank cell. Inf, -Inf and NaN: text. Special classes are represented as text.",
      "View sheets: formatted publication text, not for calculations. The R source remains authoritative.")
  n <- rbind(data.frame(table = "", raw_sheet = "", display_sheet = "", note = general), n)
  write_sheet("notes", n, if (pt) c("Tabela", "Aba num\u00e9rica", "Aba formatada", "Nota") else names(n))
  openxlsx::setColWidths(wb, "notes", cols = 4L, widths = 85)
  openxlsx::addStyle(wb, "notes", wrapped, rows = seq_len(nrow(n)) + 1L, cols = 4L, gridExpand = TRUE, stack = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(NULL)
}

.publication_latex_escape <- function(x) {
  # Single-pass replacement avoids escaping the commands introduced by this function.
  map <- stats::setNames(c("\\textbackslash{}", "\\{", "\\}", "\\$", "\\&", "\\#", "\\%", "\\_",
    "\\textasciitilde{}", "\\textasciicircum{}", "\\textless{}", "\\textgreater{}", " ", " ", " "),
    c("\\", "{", "}", "$", "&", "#", "%", "_", "~", "^", "<", ">", "\n", "\r", "\t"))
  x <- enc2utf8(as.character(x)); x[is.na(x)] <- "NA"
  vapply(x, function(s) {
    ch <- strsplit(s, "", fixed = TRUE)[[1L]]
    i <- match(ch, names(map)); hit <- !is.na(i)
    ch[hit] <- unname(map[i[hit]])
    paste0(ch, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

.publication_write_latex <- function(views, path, language, title, landscape) {
  esc <- .publication_latex_escape
  lines <- c("% Compile with LuaLaTeX or XeLaTeX; a Unicode font is required.",
    "\\documentclass[10pt,a4paper]{article}",
    paste0("\\usepackage[margin=1.7cm", if (landscape) ",landscape" else "", "]{geometry}"),
    "\\usepackage{fontspec}", "\\setmainfont{Latin Modern Roman}",
    "\\IfFontExistsTF{DejaVu Serif}{\\setmainfont{DejaVu Serif}}{}",
    "\\usepackage{booktabs,longtable,array}", "\\setlength{\\tabcolsep}{2pt}",
    "\\begin{document}", paste0("\\section*{", esc(title), "}"))
  for (id in names(views)) {
    v <- views[[id]]; k <- ncol(v$data)
    # Reserve space for intercolumn padding; wide tables still require local inspection.
    if (k > 12L) warning("Wide LaTeX table requires local layout review: ", id, call. = FALSE)
    frac <- formatC(0.84 / k, digits = 6L, format = "f", decimal.mark = ".")
    colspec <- paste0(ifelse(v$numeric, ">{\\raggedleft\\arraybackslash}p{", ">{\\raggedright\\arraybackslash}p{"),
      frac, "\\linewidth}", collapse = "")
    hdr <- paste0(paste0("\\textbf{", esc(v$labels), "}", collapse = " & "), " \\\\")
    rows <- vapply(seq_len(nrow(v$data)), function(i) paste0(paste(esc(vapply(v$data,
      function(z) as.character(z[i]), character(1))), collapse = " & "), " \\\\"), character(1))
    lines <- c(lines, paste0("\\subsection*{", esc(.publication_export_title(id, language)), "}"),
      paste0("\\begin{longtable}{@{}", colspec, "@{}}"), "\\toprule", hdr, "\\midrule", "\\endfirsthead",
      "\\toprule", hdr, "\\midrule", "\\endhead", "\\midrule", "\\endfoot", "\\bottomrule", "\\endlastfoot",
      rows, "\\end{longtable}", if (length(v$notes)) paste0("{\\footnotesize ", esc(v$notes), "\\par}"))
  }
  writeLines(enc2utf8(c(lines, "\\end{document}")), path, useBytes = TRUE)
  invisible(NULL)
}
