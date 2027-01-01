.graphics_fixture_07a <- function() {
  d <- expand.grid(A = factor(1:2), B = factor(1:2), C = factor(1:2), rep = 1:10)
  d$y <- 5L + as.integer(d$A) + 2L * as.integer(d$B) + as.integer(d$C) + d$rep %% 4L
  d$n <- 30L + d$rep
  d
}

test_that("factorial plots preserve table and annotation positions", {
  for (pkg in c("ggplot2", "emmeans", "multcompView")) skip_if_not_installed(pkg)
  d <- .graphics_fixture_07a()
  m <- agri_model(d, formula = y ~ A * B * C, family = "poisson", engine = "stats")
  p <- agri_plot_factorial(m, c("A", "B", "C"), adjust = "holm")
  expect_s3_class(p, "ggplot")
  tab <- attr(p, "agri_graphics_table")
  expect_equal(nrow(tab), 8L)
  expect_equal(tab$.cld, agri_factorial_cld(m, c("A", "B", "C"), adjust = "holm")$.cld)
  expect_true(all(p$data$.g_label_y > p$data$.g_hi))
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 4L)
  for (style in c("bars", "boxplot", "violin"))
    expect_s3_class(agri_plot_factorial(m, c("A", "B", "C"), style = style), "ggplot")
  expect_error(agri_plot_factorial(m, "A", style = "boxplot", show_data = FALSE), "require observed")
})

test_that("grouped binomial observed points use fitted-row proportions", {
  for (pkg in c("ggplot2", "emmeans", "multcompView")) skip_if_not_installed(pkg)
  d <- .graphics_fixture_07a()
  m <- agri_model(d, formula = cbind(y, n-y) ~ A * B * C, family = "binomial", engine = "stats")
  raw <- agriGLMflow:::.graphics_observed(m, c("A", "B", "C"))
  expect_equal(raw$.g_y, d$y / d$n)
  p <- agri_plot(m, type = "factorial", factors = c("A", "B", "C"), language = "pt")
  expect_true(all(p$data$.g_y >= 0 & p$data$.g_y <= 1))
  expect_match(p$labels$y, "Resposta")
})

test_that("export is explicit and protects existing files", {
  skip_if_not_installed("ggplot2")
  expect_length(unique(agri_palette(8)), 8L)
  expect_error(agri_palette(9), "eight")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point() + agri_theme()
  out <- tempfile(fileext = ".png"); on.exit(unlink(out), add = TRUE)
  skip_if_not(capabilities("png"))
  saved <- agri_save_plot(p, out, width = 5, height = 5, dpi = 96)
  expect_equal(saved, normalizePath(out, winslash = "/"))
  expect_gt(file.info(out)$size, 0)
  expect_error(agri_save_plot(p, out), "exists")
  expect_error(agri_save_plot(p, tempfile(fileext = ".jpg")), "PDF")
})

test_that("factorial graphic snapshots are reviewed locally", {
  for (pkg in c("ggplot2", "emmeans", "multcompView", "vdiffr")) skip_if_not_installed(pkg)
  skip_on_cran()
  d <- .graphics_fixture_07a()
  m <- agri_model(d, formula = y ~ A * B * C, family = "poisson", engine = "stats")
  vdiffr::expect_doppelganger("factorial-poisson-07a", agri_plot_factorial(m, c("A", "B", "C"), seed = 9L))
  b <- agri_model(d, formula = cbind(y, n-y) ~ A * B * C, family = "binomial", engine = "stats")
  vdiffr::expect_doppelganger("factorial-binomial-07a", agri_plot_factorial(b, c("A", "B", "C"), seed = 9L))
})
