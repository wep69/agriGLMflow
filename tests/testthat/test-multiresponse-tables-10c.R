.multi_table_fixture <- function(missing = FALSE) {
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
    y = c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8,9,10,8,11,12,9,10,8),
    z = c(3,5,4,6,5,4,3,6,7,8,6,7,8,9,5,7,7,8,9,8,7,9,6,8), n = 12L)
  if (missing) d$z[1] <- NA
  agri_multiresponse(d, c("y", "z"), treatment = "trt",
    response_args = list(y = list(family = "poisson"), z = list(family = "binomial", denominator = "n")),
    workflow_args = list(posthoc = FALSE, anova_args = list(type = "I", test = "LR"),
      factorial_args = list(factors = "trt", adjust = "holm"),
      contrast_args = list(focal = "trt", method = "pairwise", adjust = "holm")))
}
.multi_table_plan <- function() setNames(lapply(c("y", "z"), function(nm)
  list(response = nm, source = "anova", keys = c(source = "trt", component = "conditional"))), c("H1", "H2"))

test_that("wide scalar results match cell keys rather than row position", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  w <- .multi_table_fixture(); old <- w
  expect_true(all(w$ledger$status %in% c("returned", "partial")))
  z <- w$results$z$factorial$table
  w$results$z$factorial$table <- z[rev(seq_len(nrow(z))), , drop = FALSE]
  p <- agri_multiresponse_tables(w, language = "pt")
  wide <- p$tables$means_side_by_side$data
  expect_equal(wide$r002__.cld_lower, z$.cld_lower[match(wide$trt, z$trt)])
  est <- p$tables$cell_availability$data$estimate_column[2L]
  expect_equal(wide[[paste0("r002__", est)]], z[[est]][match(wide$trt, z$trt)])
  expect_identical(p$tables$r001_factorial$data, old$results$y$factorial$table)
  expect_equal(nrow(p$tables$anodev_combined$data), sum(vapply(w$results, function(x) nrow(x$anova), integer(1))))
  expect_s3_class(agri_publication_tables(w), "agri_publication_tables")
})

test_that("unavailable response and unavailable planned tests are not non-rejection", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  w <- .multi_table_fixture(TRUE); a <- agri_adjust_responses(w, .multi_table_plan())
  p <- agri_multiresponse_tables(w, adjustment = a)
  expect_true(all(is.na(p$tables$across_response_tests$data$p.value.across)))
  expect_false("r002_factorial" %in% names(p$tables))
  expect_true(all(p$tables$means_side_by_side$data$r002__status == "unavailable"))
  expect_identical(p$tables$across_response_tests$data, a$table)
  bad <- a; bad$table$p.value.across[1L] <- .01
  expect_error(agri_multiresponse_tables(w, bad), "does not match")
  expect_s3_class(agri_publication_tables(a), "agri_publication_tables")
  skip_if_not_installed("ggplot2")
  g <- agri_plot_multiresponse(w, adjustment = a)
  expect_true(all(as.character(g$data$.map_decision) == "unavailable"))
  expect_identical(attr(g, "agri_graphics_table"), a$table)
})

test_that("individual workbook exports retain response mapping and isolation", {
  skip_if_not_installed("openxlsx"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  w <- .multi_table_fixture(TRUE); p <- agri_multiresponse_tables(w)
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file.create(file.path(dir, "r001.xlsx"))
  m <- agri_export_responses(p, dir)
  expect_equal(m$status, c("blocked", "written"))
  expect_equal(m$response, c("y", "z"))
  expect_true("raw_r002_status" %in% openxlsx::getSheetNames(m$path[2]))
  h <- agri_export_table_batch(p, dir, formats = "html", stem = "combined")
  expect_equal(h$status, "written")
})

test_that("forest plots retain separate response scales and no new adjustment", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  w <- .multi_table_fixture(); p <- agri_plot_multiresponse(w, type = "forest")
  expect_equal(p$ledger$status, rep("created", 2L))
  expect_equal(names(p$plots), c("y", "z"))
  for (nm in names(p$plots)) expect_equal(p$plots[[nm]]$data$.g_y,
    w$results[[nm]]$explicit_contrasts$table[[intersect(c("estimate", "ratio", "odds.ratio"), names(w$results[[nm]]$explicit_contrasts$table))]])
})

test_that("factor tuples and across-response P formatting are unambiguous", {
  z <- data.frame(a = c("A|B", "A"), b = c("C", "B|C"))
  expect_equal(agriGLMflow:::.multiresponse_key_match(z[2:1, ], z, c("a", "b")), c(2L, 1L))
  x <- data.frame(p.value.across = 0.000001, r001__estimate = 1.234567)
  p <- agri_publication_tables(x, language = "en")$tables$recorded
  expect_identical(p$data, x)
  expect_equal(p$display$p.value.across, "<0.0001")
  expect_equal(p$display$r001__estimate, "1.235")
})
