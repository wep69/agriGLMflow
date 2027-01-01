test_that("a batch uses a common snapshot and isolates blocked destinations", {
  x <- data.frame(estimate = 1.23456789, p.value = 1e-8, .group = "\u03b1")
  p <- agri_publication_tables(x, "pt")
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  writeLines("keep", file.path(d, "tables.html"))
  m <- agri_export_table_batch(p, d, formats = c("html", "tex"))
  expect_identical(m$status, c("blocked", "written"))
  expect_identical(readLines(file.path(d, "tables.html")), "keep")
  expect_identical(attr(m, "availability"), p$ledger)
  expect_true(any(grepl("\\textless{}0,0001", readLines(file.path(d, "tables.tex"), encoding = "UTF-8"), fixed = TRUE)))
  expect_identical(p$tables$recorded$data, x)
  expect_error(agri_export_table_batch(p, d, formats = c("html", "html")), "unique")
  expect_error(agri_export_table_batch(p, d, stem = "../tables"), "portable")
  expect_error(agri_export_table_batch(p, d, language = "en"), "new publication")
})

test_that("failed tables leave other recorded outputs intact", {
  w <- structure(list(anova = data.frame(p.value = c(.05, Inf)),
    means = list(table = data.frame(estimate = I(list(c(1, 2))))),
    contrasts = list(table = data.frame(estimate = 2))), class = "agri_workflow")
  p <- agri_publication_tables(w)
  expect_identical(p$ledger$status[p$ledger$table == "means"], "failed")
  expect_identical(p$tables$anodev$display$p.value[2], "INVALID")
  expect_identical(p$tables$contrasts$data, w$contrasts$table)
  expect_identical(w$means$table$estimate[[1]], c(1, 2))
})

test_that("publication preparation is explicit and audited without a model", {
  d <- data.frame(a = factor(rep(c("A", "B"), each = 4)), y = c(1, 2, 3, 2, 4, 5, 3, 4))
  w <- agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE)
  expect_null(w$publication)
  w <- agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE,
    publication_args = list(language = "pt"))
  expect_null(w$selected_model)
  expect_true(w$publication$status %in% c("prepared", "unavailable"))
  expect_identical(w$publication$tables$language, "pt")
  expect_true(any(agri_audit(w)$step == "workflow/publication"))
  expect_error(agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE,
    publication_args = list(digits = 0)), "integers")
})

test_that("all formats are attempted even when optional writers fail", {
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  x <- data.frame(estimate = 1, p.value = .12)
  m <- agri_export_table_batch(x, d)
  expect_identical(m$format, c("docx", "html", "xlsx", "tex"))
  expect_identical(m$status[m$format %in% c("html", "tex")], rep("written", 2))
  if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("flextable", quietly = TRUE))
    expect_identical(m$status[m$format == "docx"], "failed")
  if (!requireNamespace("openxlsx", quietly = TRUE))
    expect_identical(m$status[m$format == "xlsx"], "failed")
})
