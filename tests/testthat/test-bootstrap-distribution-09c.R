test_that("extended bootstrap rejects unsupported sampling and design before drawing", {
  expect_error(agriGLMflow:::.bootstrap_extended_plan(list(engine = "gamlss"), "cluster", NULL), "only fixed-design")
  expect_error(agriGLMflow:::.bootstrap_extended_plan(list(engine = "VGAM"), "parametric", NULL), "explicit linear")
})

for (eng in c("gamlss", "gamlss2")) local({
  e <- eng
  test_that(paste("fixed Gamma bootstrap records named centile targets for", e), {
    skip_if_not_installed(e); skip_if_not_installed("gamlss.dist")
    set.seed(431)
    d <- data.frame(trt = factor(rep(c("A", "B"), each = 80)))
    d$y <- gamlss.dist::rGA(nrow(d), mu = ifelse(d$trt == "A", 2, 3), sigma = .25)
    des <- agri_design(d, "crd", treatment = "trt")
    m <- agri_gamlss(data = d, design = des, response = "y", family = "gamlss_GA", engine = e)
    nd <- d[c(1,81), , drop = FALSE]
    b <- suppressWarnings(agri_distribution_bootstrap(m, nd, type = "quantile", probs = c(.25,.75), R = 5L, seed = 12L))
    expect_equal(unname(b$target), agri_distribution_predict(m, nd, type = "quantile", probs = c(.25,.75))$estimate)
    expect_identical(b$reference, nd)
    expect_equal(nrow(b$ledger), 5L)
    expect_gt(b$successful, 0L)
    expect_equal(colnames(b$matrix), names(b$target))
    expect_error(agri_bootstrap_intervals(b, method = "bca"), "parametric")
  })
})

test_that("VGAM scalar bootstrap preserves count reference and rejects adjusted tests", {
  skip_if_not_installed("VGAM")
  set.seed(42)
  d <- data.frame(trt = factor(rep(c("A","B"), each = 150)))
  # VGAM 1.1.14 exports no rpospois; zero-truncated Poisson by rejection.
  lam <- ifelse(d$trt == "A", 3, 5); d$y <- rpois(nrow(d), lam)
  while (any(d$y == 0L)) { z <- d$y == 0L; d$y[z] <- rpois(sum(z), lam[z]) }
  m <- agri_model(d, response = "y", design = agri_design(d, "crd", treatment = "trt"), family = "vgam_pospoisson", engine = "VGAM")
  expect_error(agri_contrasts(m, "trt", bootstrap = 10L), "pointwise intervals only")
  b <- suppressWarnings(agri_distribution_bootstrap(m, d[c(1,151),], type = "response", R = 5L))
  expect_equal(nrow(b$ledger), 5L)
  expect_gt(b$successful, 0L)
  expect_equal(length(b$target), 2L)
})

test_that("GLMMadaptive parametric adapter retains random block and marginal targets", {
  skip_if_not_installed("GLMMadaptive")
  set.seed(908)
  d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(20)))
  d$y <- rpois(nrow(d), exp(2 + .4*(d$trt == "B") + rep(rnorm(20,0,.5), each=2)))
  des <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "random")
  m <- agri_model(d, response = "y", design = des, family = "poisson", engine = "GLMMadaptive")
  nd <- d[c(1,2), ,drop=FALSE]
  b <- suppressWarnings(agri_distribution_bootstrap(m, nd, type = "response", R = 5L))
  expect_equal(unname(b$target), as.numeric(agri_predict(m, nd, type = "marginal")))
  expect_equal(b$n_units, 20L)
  expect_equal(nrow(b$ledger), 5L)
  expect_gt(b$successful, 0L)
})

test_that("individual VGAM category bootstrap identifies all category reference targets", {
  skip_if_not_installed("VGAM")
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 90)),
    y = factor(c(rep(c("low", "mid", "high"), c(40,30,20)), rep(c("low", "mid", "high"), c(20,30,40)))))
  m <- agri_model(d, response = "y", design = agri_design(d, "crd", treatment = "trt"), family = "vgam_multinomial", engine = "VGAM")
  nd <- d[c(1,91), ,drop=FALSE]
  b <- suppressWarnings(agri_distribution_bootstrap(m, nd, type = "category", R = 5L))
  expect_identical(b$category_labels, levels(d$y))
  expect_equal(rowSums(matrix(b$target, nrow=2)), rep(1,2), tolerance=1e-7)
  expect_equal(nrow(b$ledger), 5L)
  expect_gt(b$successful, 0L)
})
