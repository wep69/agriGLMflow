test_that("Excel retains numeric cells, formatted views, row names and notes", {
  skip_if_not_installed("openxlsx")
  x <- data.frame(estimate = c(1.23456789123, 2.34567891234), p.value = c(1e-8, .125),
    df = c(Inf, 12), .group = c("\u03b1", "\u03b2"), text = c("=1+1", "A & B"), row.names = c("A", "B"))
  attr(x, "agri_anodev") <- list(notes = "Recorded test note", family = "poisson")
  pub <- agri_publication_tables(x, "pt")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  m <- agri_export_tables(pub, f, "xlsx")
  expect_identical(m$status, "written", info = m$message)
  expect_true(all(c("raw_anodev", "view_anodev", "raw_ledger", "view_ledger", "notes") %in% openxlsx::getSheetNames(f)))
  raw <- openxlsx::read.xlsx(f, sheet = "raw_anodev", check.names = FALSE)
  expect_equal(raw$estimate, x$estimate, tolerance = 1e-12)
  expect_equal(raw$p.value, x$p.value, tolerance = 1e-12)
  expect_true(is.numeric(raw$p.value))
  expect_equal(raw$.excel_row, seq_len(nrow(x)))
  expect_identical(raw$.row_id, rownames(x))
  expect_identical(raw$.group, x$.group)
  expect_identical(raw$text, x$text)
  view <- openxlsx::read.xlsx(f, sheet = "view_anodev", check.names = FALSE)
  expect_true(any(vapply(view, function(z) any(z == "<0,0001", na.rm = TRUE), logical(1))))
  nt <- openxlsx::read.xlsx(f, sheet = "notes", check.names = FALSE)
  expect_true(any(grepl("Recorded test note", nt[[4]], fixed = TRUE), na.rm = TRUE))
  expect_identical(pub$tables$anodev$data, x)
  # Formula-looking labels must be stored as text, never active cells.
  ex <- tempfile(); dir.create(ex); on.exit(unlink(ex, recursive = TRUE), add = TRUE)
  members <- utils::unzip(f, list = TRUE)$Name
  xml <- grep("^xl/worksheets/sheet[0-9]+[.]xml$", members, value = TRUE)
  utils::unzip(f, files = xml, exdir = ex)
  for (member in xml) expect_false(any(grepl("<f[ >]", readLines(file.path(ex, member), warn = FALSE))))
})

test_that("LaTeX is standalone and escapes reserved characters once", {
  x <- data.frame(estimate = 1.23, p.value = 1e-6, .group = "\u03b1", label = "A & B_#%$~^{}<>\\input{bad}")
  attr(x, "agri_anodev") <- list(notes = "Check 95% & alpha")
  f <- tempfile(fileext = ".tex"); on.exit(unlink(f))
  m <- agri_export_tables(x, f, "tex", language = "pt")
  expect_identical(m$status, "written", info = m$message)
  s <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  for (txt in c("\\documentclass", "\\usepackage{booktabs,longtable,array}", "\\begin{longtable}",
    "\\toprule", "\\endfirsthead", "\\bottomrule", "\\end{document}", "\u03b1", "\\textless{}0,0001",
    "A \\& B\\_\\#\\%\\$", "\\textbackslash{}input\\{bad\\}", "Check 95\\% \\& alpha"))
    expect_true(grepl(txt, s, fixed = TRUE), info = txt)
  expect_false(grepl("\\input{bad}", s, fixed = TRUE))
})

test_that("Excel sheet names are unique within the workbook limit", {
  a <- agriGLMflow:::.publication_excel_name(paste(rep("a", 40), collapse = ""), "raw_", "notes")
  b <- agriGLMflow:::.publication_excel_name(paste(rep("a", 40), collapse = ""), "raw_", c("notes", a))
  expect_lte(nchar(a), 31L); expect_lte(nchar(b), 31L)
  expect_false(tolower(a) == tolower(b))
})

test_that("new exports respect availability and never overwrite by default", {
  x <- structure(list(overall = "review", DHARMa_details = list(status = "package_missing", message = "Install DHARMa")), class = "agri_diagnostics")
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  f <- file.path(d, "diagnostics.tex"); writeLines("existing", f)
  m <- agri_export_tables(x, d, "tex", separate = TRUE)
  expect_identical(m$status[m$table == "diagnostics"], "blocked")
  expect_identical(readLines(f), "existing")
  expect_identical(m$status[m$table == "ledger"], "written")
  expect_true("dharma" %in% attr(m, "availability")$table)
  expect_false(file.exists(file.path(d, "dharma.tex")))
  expect_error(agri_export_tables(x, file.path(d, "wrong.html"), "tex"), "extension")
})

test_that("Excel text safeguards reject invalid cell content", {
  expect_error(agriGLMflow:::.publication_excel_text(strrep("a", 32768L)), "limit")
  expect_error(agriGLMflow:::.publication_excel_text("a\u0001b"), "controls")
  expect_identical(agriGLMflow:::.publication_excel_text("=SUM(A1:A2)"), "=SUM(A1:A2)")
})
