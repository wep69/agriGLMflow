test_that("forest preserves recorded contrasts and distinguishes ratio and difference nulls", {
  for (pkg in c("ggplot2", "emmeans")) skip_if_not_installed(pkg)
  d <- expand.grid(A = factor(letters[1:3]), B = factor(1:2), rep = 1:8)
  d$y <- 3L + as.integer(d$A) + as.integer(d$B) + d$rep %% 3L
  m <- agri_model(d, formula = y ~ A * B, family = "poisson", engine = "stats")
  a <- agri_simultaneous_contrasts(m, "A", by = "B", adjust = "holm", scale = "link")
  p <- agri_plot_forest(a)
  expect_identical(attr(p, "agri_graphics_table"), a$table)
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 2L)
  expect_equal(unique(ggplot2::ggplot_build(p)$data[[1L]]$xintercept), 0)
  b <- agri_simultaneous_contrasts(m, "A", by = "B", adjust = "bonferroni", scale = "response")
  q <- agri_plot(b, type = "forest", language = "pt")
  expect_equal(q$data$.g_y, b$table$ratio)
  expect_equal(unique(q$layers[[1L]]$data$xintercept), 1) # raw null before log transform
  expect_match(q$labels$caption, "bonferroni")
  b$family_status <- "blocked_incomplete"
  expect_error(agri_plot_forest(b), "Incomplete")
})

test_that("VGAM category panels and stacks preserve probabilities and no letters", {
  for (pkg in c("ggplot2", "VGAM")) skip_if_not_installed(pkg)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 90)),
    y = factor(c(rep(c("x", "y", "z"), c(40,30,20)), rep(c("x", "y", "z"), c(20,35,35)))))
  a <- agri_means(agri_multinomial(d, y ~ trt), "trt")
  p <- agri_plot_probabilities(a, "trt")
  expect_identical(attr(p, "agri_graphics_table"), a$table)
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 3L)
  q <- agri_plot_probabilities(a, "trt", "stacked")
  expect_equal(as.numeric(tapply(q$data$.g_y, q$data$.g_x, sum)), c(1,1))
  expect_length(q$layers, 2L) # stacked bars + direct category labels (not colour alone)
  a$table$estimate[1] <- 2
  expect_error(agri_plot_probabilities(a, "trt"), "simplex")
})

.graphics_dist_fixture_07b <- function() {
  grid <- data.frame(dose = c(1,2,3), block = factor(rep("B1",3)))
  a <- data.frame(row = rep(1:3, 3), value = rep(c(.1,.5,.9), each = 3), estimate = c(1:3, 3:5, 5:7))
  attr(a, "agri_distribution") <- list(type = "quantile", engine = "gamlss2", family = "gamlss_GA", row_reference = grid, draws = 0L, level = NA_real_)
  a
}

test_that("distribution curves use controlled grids and distinguish centiles from IC", {
  skip_if_not_installed("ggplot2")
  a <- .graphics_dist_fixture_07b()
  p <- agri_plot_distributional(a, "dose", style = "curves")
  expect_identical(attr(p, "agri_graphics_table"), a)
  expect_equal(p$data$.g_y, a$estimate)
  expect_match(p$labels$caption, "not mean CIs")
  a$lower <- a$estimate - .1; a$upper <- a$estimate + .1
  attr(a, "agri_distribution")$draws <- 300L; attr(a, "agri_distribution")$level <- .95
  q <- agri_plot_distributional(a, "dose", style = "curves")
  expect_equal(nrow(ggplot2::ggplot_build(q)$layout$layout), 3L)
  expect_match(q$labels$caption, "Pointwise estimation intervals")
  attr(a, "agri_distribution")$row_reference$block <- factor(c("B1","B2","B1"))
  expect_error(agri_plot_distributional(a, "dose", style = "curves"), "controlled grid")
  a$lower[1] <- NA_real_
  expect_error(agri_plot_distributional(a, "dose"), "interval bounds")
})

test_that("distribution parameter panels keep separate scales", {
  skip_if_not_installed("ggplot2")
  a <- .graphics_dist_fixture_07b(); a$parameter <- rep(c("mu", "sigma", "nu"), each = 3); a$value <- NULL
  attr(a,"agri_distribution")$type <- "parameter"
  p <- agri_plot_distributional(a, "dose")
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 3L)
  expect_match(p$labels$caption, "Mu need not equal")
})

test_that("stored DHARMa residuals are not resimulated and invalid panels are blocked", {
  skip_if_not_installed("ggplot2")
  sim <- list(scaledResiduals = c(.2,.6,.4,.9), fittedPredictedResponse = 1:4)
  dg <- structure(list(DHARMa = sim, DHARMa_details = list(mode = "conditional", nsim = 250L, seed = 123L, status = "available")), class = "agri_diagnostics")
  p <- agri_plot_dharma(dg, "qq")
  expect_equal(p$data$.g_y, sort(sim$scaledResiduals))
  expect_equal(agri_plot_dharma(dg, "fitted")$data$.g_x, sim$fittedPredictedResponse)
  dg$DHARMa$scaledResiduals[1] <- NA_real_
  expect_error(agri_plot_dharma(dg), "invalid residuals")
})

test_that("recorded inferential plots have local visual review fixtures", {
  for (pkg in c("ggplot2", "vdiffr", "emmeans")) skip_if_not_installed(pkg)
  skip_on_cran()
  d <- data.frame(trt = factor(rep(letters[1:3], each = 6)), y = c(2,3,4,3,2,4,4,5,6,4,5,6,6,7,8,7,8,6))
  m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
  vdiffr::expect_doppelganger("contrast-forest-07b", agri_plot_forest(agri_simultaneous_contrasts(m, "trt", adjust = "bonferroni")))
  vdiffr::expect_doppelganger("centile-curves-07b", agri_plot_distributional(.graphics_dist_fixture_07b(), "dose", style = "curves"))
})

test_that("native grouped-binomial odds ratios retain the recorded scale", {
  for (pkg in c("ggplot2", "emmeans")) skip_if_not_installed(pkg)
  d <- expand.grid(A = factor(letters[1:3]), B = factor(1:2), rep = 1:8)
  d$n <- 30L; d$s <- 4L + as.integer(d$A) + as.integer(d$B) + d$rep %% 3L
  m <- agri_model(d, formula = cbind(s, n-s) ~ A * B, family = "binomial", engine = "stats")
  a <- agri_simultaneous_contrasts(m, "A", by = "B", adjust = "bonferroni", scale = "response")
  p <- agri_plot_forest(a)
  expect_equal(p$data$.g_y, a$table$odds.ratio)
  expect_match(p$labels$x, "Odds ratio")
})

test_that("native distribution estimates and stored simulation diagnostics are plottable", {
  for (pkg in c("ggplot2", "gamlss", "gamlss.dist", "DHARMa")) skip_if_not_installed(pkg)
  d <- data.frame(dose = rep(1:3, each = 50))
  d$y <- agriGLMflow:::.with_seed(7072L, stats::rgamma(nrow(d), shape = 8, scale = d$dose/8))
  m <- agri_gamlss(data = d, formula = y ~ dose, engine = "gamlss")
  tab <- agri_distribution_predict(m, newdata = data.frame(dose = 1:3), type = "quantile", probs = c(.1,.5,.9))
  p <- agri_plot_distributional(tab, "dose", style = "curves")
  expect_equal(p$data$.g_y, tab$estimate)
  dg <- agri_diagnose(m, simulate = TRUE, nsim = 250L, seed = 7072L)
  expect_equal(agri_plot_dharma(dg)$data$.g_y, sort(dg$DHARMa$scaledResiduals))
})
