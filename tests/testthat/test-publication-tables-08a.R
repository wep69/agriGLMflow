test_that("publication formatting preserves original values, labels and missingness", {
  x <- data.frame(treatment = c("A", "B", "C"), estimate = c(1.234567, NA, Inf),
    p.value = c(0.00001, NA, 0.314159), .group = c("a", NA, "b"))
  z <- agri_publication_tables(x, "pt")$tables$recorded
  expect_identical(z$data, x)
  expect_identical(z$display$p.value, c("<0,0001", "ND", "0,3142"))
  expect_identical(z$display$estimate[1], "1,235")
  expect_identical(z$display$.group, c("a", "ND", "b"))
  expect_identical(names(z$display), names(x))
  expect_error(agri_publication_tables(x, digits = -1), "integers")
})

test_that("native row labels and recorded hypothesis metadata survive", {
  x <- data.frame(df = c(1, 4), p.value = c(.04, NA), status = c("computed", "retained"), row.names = c("treatment", "block"))
  attr(x, "agri_anodev") <- list(type = "II", engine = "stats", family = "poisson", link = "log", test = "LR", notes = "Original note")
  z <- agri_publication_tables(x)$tables$anodev
  expect_identical(z$data, x)
  expect_identical(rownames(z$display), rownames(x))
  expect_true(any(grepl("Original note", z$notes, fixed = TRUE)))
  expect_true(any(grepl("Recorded link: log", z$notes, fixed = TRUE)))
})

test_that("test and interval adjustments remain distinct", {
  tab <- data.frame(contrast = "A - B", estimate = 1, p.value = .01, lower.CL = -.2, upper.CL = 2.2)
  x <- structure(list(table = tab, inference = list(operation = "contrasts", adjustment_reported = "BH", interval_adjustment = "none", alpha = .05, confidence_level = .95)), class = "agri_posthoc")
  z <- agri_publication_tables(x)$tables$posthoc
  expect_identical(z$data, tab)
  expect_true(any(grepl("Recorded P adjustment: BH", z$notes, fixed = TRUE)))
  expect_true(any(grepl("Interval adjustment: none", z$notes, fixed = TRUE)))
})

test_that("missing workflow outputs and stored diagnostics are recorded without new fits", {
  d <- structure(list(overall = "review", convergence = list(status = "acceptable"),
    dispersion = list(status = "review", ratio = 1.2), zeros = list(status = "available", observed_fraction = .1),
    DHARMa_details = list(status = "package_missing", message = "Install DHARMa", tests = data.frame())), class = "agri_diagnostics")
  w <- structure(list(diagnostics = d), class = "agri_workflow")
  z <- agri_publication_tables(w)
  expect_true("diagnostics" %in% names(z$tables))
  expect_equal(z$ledger$status[z$ledger$table == "dharma"], "unavailable")
  expect_equal(z$ledger$reason[z$ledger$table == "dharma"], "Install DHARMa")
  expect_equal(z$ledger$status[z$ledger$table == "anodev"], "unavailable")
})

test_that("distributional metadata does not turn centiles into confidence intervals", {
  x <- data.frame(row = 1, value = .95, estimate = 20)
  attr(x, "agri_distribution") <- list(type = "quantile", target = "Conditional response distribution centile", uncertainty = "Plug-in point estimates only")
  z <- agri_publication_tables(x)$tables$distribution
  expect_identical(z$data, x)
  expect_true(any(grepl("Plug-in point estimates only", z$notes, fixed = TRUE)))
  expect_false("lower.CL" %in% names(z$display))
})
