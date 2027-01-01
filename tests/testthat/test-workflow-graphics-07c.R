test_that("graphics options are explicit and no selected model is recorded", {
  d <- data.frame(a = factor(rep(letters[1:3], each = 6)), y = rep(3:8, 3))
  w <- agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE)
  expect_null(w$figures); expect_null(w$figure_ledger)
  expect_error(agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE,
    figure_args = list(language = "pt")), "requires make_figures")
  w <- agri_workflow(d, "y", treatment = "a", family = "poisson", select = FALSE, make_figures = TRUE)
  expect_identical(w$figure_ledger$status, "not_run")
  expect_true(any(agri_audit(w)$step == "workflow/graphics/workflow"))
})

test_that("workflow graphics reuse factorial and contrast tables", {
  for (pkg in c("ggplot2", "emmeans", "multcompView")) skip_if_not_installed(pkg)
  d <- expand.grid(A = factor(1:2), B = factor(1:2), C = factor(1:2), rep = 1:10)
  d$y <- 5L + as.integer(d$A) + 2L * as.integer(d$B) + as.integer(d$C) + d$rep %% 4L
  d$n <- 30L + d$rep
  for (fam in c("poisson", "binomial")) {
    w <- agri_workflow(d, "y", denominator = if (fam == "binomial") "n" else NULL,
      treatment = c("A", "B", "C"), design = "factorial", family = fam,
      model_args = list(engine = "stats"), posthoc = FALSE, make_figures = TRUE,
      factorial_args = list(factors = c("A", "B", "C"), adjust = "holm"),
      contrast_args = list(focal = "A", by = c("B", "C"), adjust = "holm"),
      figure_args = list(language = "pt", show_data = FALSE))
    expect_identical(attr(w$figures$factorial, "agri_graphics_table"), w$factorial$table)
    expect_identical(attr(w$figures$explicit_contrasts, "agri_graphics_table"), w$explicit_contrasts$table)
    expect_true(all(c("factorial", "explicit_contrasts") %in% w$figure_ledger$figure[w$figure_ledger$status == "created"]))
    expect_match(w$figures$factorial$labels$caption, "holm")
  }
})

test_that("stored scalar diagnostic rejects misaligned or nonscalar values", {
  skip_if_not_installed("ggplot2")
  dg <- list(residuals = list(pearson = c(.1, -.2, .3)))
  p <- agriGLMflow:::.graphics_stored_residuals(dg, 1:3, "pt")
  expect_equal(p$data$residual, dg$residuals$pearson)
  expect_error(agriGLMflow:::.graphics_stored_residuals(dg, 1:2, "en"), "Aligned")
  expect_error(agriGLMflow:::.graphics_stored_residuals(dg, matrix(1:3), "en"), "Aligned")
})

test_that("batch export validates names and targets before device use", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point()
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_error(agri_save_plots(list(A = p, a = p), d, "png"), "portable")
  expect_error(agri_save_plots(list(CON = p), d, "png"), "portable")
  expect_error(agri_save_plots(list(A = p), d, c("tif", "tiff")), "unique")
  writeLines("existing", file.path(d, "B.png"))
  expect_error(agri_save_plots(list(A = p, B = p), d, "png"), "no batch files written")
  expect_false(file.exists(file.path(d, "A.png")))
  expect_identical(readLines(file.path(d, "B.png")), "existing")
  skip_if_not(capabilities("png"))
  z <- agri_save_plots(list(A = p, B = p), d, "png", width = 5, height = 5, dpi = 96, overwrite = TRUE)
  expect_equal(z$status, rep("saved", 2)); expect_true(all(z$bytes > 0)); expect_equal(z$dpi, c(96,96))
})

test_that("batch records device errors without falsely marking success", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point()
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  z <- agri_save_plots(list(A = p), d, c("pdf", "png"), width = 200, height = 200)
  expect_equal(z$status, c("failed", "failed")); expect_true(all(nzchar(z$reason)))
  expect_false(any(file.exists(z$path)))
})
