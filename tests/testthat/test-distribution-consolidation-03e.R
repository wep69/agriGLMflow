test_that("distribution feature scope distinguishes adapters and blocked units", {
  e <- agri_engines()
  expect_identical(names(e), names(agri_dependencies()))
  expect_true(all(e$distribution_random_units[e$engine %in% c("gamlss", "gamlss2", "VGAM")] == "blocked"))
  expect_identical(e$joint_intervals[e$engine == "gamlss2"], "experimental_centiles_cdf")
  expect_identical(e$joint_intervals[e$engine == "gamlss"], "not_enabled")
})

test_that("distribution row overrides and incomplete secondary predictors are blocked", {
  d <- data.frame(y = c(1.2, 2.3, 3.4, 4.5), trt = factor(rep(letters[1:2], 2)), z = c(1, 2, NA, 4))
  for (e in c("gamlss", "gamlss2", "VGAM")) {
    expect_error(agriGLMflow:::.check_distribution_rows(e, d, y ~ trt, list(subset = 1:2)), "subset or na.action")
    expect_error(agriGLMflow:::.check_distribution_rows(e, d, y ~ z, list()), "complete model rows")
    expect_error(agriGLMflow:::.check_distribution_rows(e, d, y ~ trt, list(weights = c(1, 0, 1, 1))), "positive finite")
    expect_error(agriGLMflow:::.check_distribution_rows(e, d, y ~ missing, list()), "columns")
    expect_true(agriGLMflow:::.check_distribution_rows(e, d, y ~ trt, list()))
  }
  expect_error(agriGLMflow:::.check_distribution_rows("gamlss", d, y ~ trt, list(sigma.formula = ~z)), "complete model rows")
  expect_error(agri_gamlss(data = d, formula = y ~ trt, family = "gamlss_GA", engine_args = list(subset = 1:2)), "subset or na.action")
})

test_that("distribution parameter schema and natural support are checked before evaluation", {
  check <- agriGLMflow:::.validate_distribution_parameters
  expect_true(check("gamlss_LOGNO", data.frame(mu = -1, sigma = .3)))
  expect_error(check("gamlss_GA", data.frame(mu = -1, sigma = .3)), "mu must be strictly positive")
  expect_error(check("gamlss_BE", data.frame(mu = .4, sigma = 1)), "between zero and one")
  expect_error(check("gamlss_BEINF", data.frame(mu = .5, sigma = .3, nu = 0, tau = .2)), "boundary odds")
  expect_error(check("gamlss_BCPE", data.frame(mu = 1, sigma = .3, nu = -1, tau = 0)), "tau")
  expect_true(check("gamlss_BCPE", data.frame(mu = 1, sigma = .3, nu = -1, tau = 2)))
  expect_error(check("gamlss_GA", data.frame(sigma = .3, mu = 1)), "schema")
  expect_error(check("gamlss_GA", data.frame(mu = 1, sigma = Inf)), "nonfinite")
  expect_error(agriGLMflow:::.distribution_eval("gamlss_GA", data.frame(mu = 1, sigma = 0), "cdf", -1), "sigma")
})

test_that("noncategorical VGAM row bootstrap fails before prediction or refitting", {
  o <- list(engine = "VGAM", family = "vgam_zipoisson")
  expect_error(agriGLMflow:::.vgam_standardized_predictions(o, "trt", bootstrap = 200), "temporarily disabled")
})

# Fixed synthetic reference samples. Compare each wrapper with its own native
# engine first, then the two engines only where their likelihoods agree.
# These are numerical regression tests, not sampling-performance studies.
.family_reference_03e <- list(
  NO = list(mu = 2, sigma = .8), GA = list(mu = 2, sigma = .35),
  LOGNO = list(mu = .5, sigma = .4), NBI = list(mu = 5, sigma = .35),
  NBII = list(mu = 5, sigma = .8), BE = list(mu = .45, sigma = .3),
  BEINF = list(mu = .45, sigma = .3, nu = .2, tau = .25),
  BCPE = list(mu = 3, sigma = .25, nu = .8, tau = 1.6))
for (id in names(.family_reference_03e)) local({
  nm <- id
  test_that(paste("native fixed distribution predictions agree for", nm), {
    skip_if_not_installed("gamlss.dist")
    skip_if_not_installed("gamlss")
    skip_if_not_installed("gamlss2")
    seed <- 30350L + match(nm, names(.family_reference_03e))
    d <- expand.grid(trt = factor(c("A", "B")), block = factor(1:6), rep = seq_len(80))
    p <- .family_reference_03e[[nm]]
    # The two treatments have different location, while scale and shape are
    # common. Blocks are fixed categorical nuisance terms in both engines.
    p$mu <- if (nm == "LOGNO") p$mu + .15 * (d$trt == "B") else if (nm %in% c("BE", "BEINF")) p$mu + .07 * (d$trt == "B") else p$mu * (1 + .15 * (d$trt == "B"))
    r <- getExportedValue("gamlss.dist", paste0("r", nm))
    set.seed(seed)
    d$y <- do.call(r, c(list(n = nrow(d)), p))
    # Explicit process: the count families are counts even in samples with
    # few distinct values; proportions distinguish continuous from grouped.
    process <- if (nm %in% c("NBI", "NBII")) "count" else if (nm == "BE") "proportion_open" else if (nm == "BEINF") "proportion_closed" else if (nm == "NO") "continuous" else "continuous_positive"
    resp <- agri_response(d, response = "y", process = process)
    # Replicated treatment/block cells are independent units in this fixed
    # reference sample; use formula-only fitting to avoid treating them as a
    # classic one-unit-per-cell RCBD if its validator disallows replicates.
    a <- agri_gamlss(data = d, response = resp, formula = y ~ trt + block, family = paste0("gamlss_", nm), engine = "gamlss")
    b <- agri_gamlss(data = d, response = resp, formula = y ~ trt + block, family = paste0("gamlss_", nm), engine = "gamlss2")
    expect_true(a$convergence$ok)
    expect_true(b$convergence$ok)
    expect_identical(a$family, b$family)
    pars <- names(.family_reference_03e[[nm]])
    for (m in list(a, b)) {
      pp <- agri_distribution_predict(m)
      expect_identical(unique(pp$parameter), pars)
      native <- lapply(pars, function(k) if (m$engine == "gamlss") stats::fitted(m$engine_fit, what = k) else stats::predict(m$engine_fit, type = "parameter", parameter = k, drop = TRUE))
      names(native) <- pars
      for (k in pars) expect_equal(pp$estimate[pp$parameter == k], as.numeric(native[[k]]), tolerance = 1e-7)
      q <- getExportedValue("gamlss.dist", paste0("q", nm))
      ref <- as.numeric(do.call(q, c(list(p = rep(.5, nrow(d))), native)))
      expect_equal(agri_distribution_predict(m, type = "quantile", probs = .5)$estimate, ref, tolerance = 1e-7)
      expect_length(agriGLMflow:::.distribution_diagnostic_data(m)$y, nrow(d))
    }
    # Allow modest optimizer tolerance; no claim of equivalence from this
    # threshold. More complex four-parameter models are reported separately.
    if (!nm %in% c("BEINF", "BCPE")) {
      la <- as.numeric(stats::logLik(a$engine_fit)); lb <- as.numeric(stats::logLik(b$engine_fit))
      expect_true(abs(la - lb) / nrow(d) < .005)
    }
  })
})

test_that("VGAM category probabilities match independently fitted native multinomial and ordinal models", {
  skip_if_not_installed("VGAM")
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 90)),
                  y = factor(c(rep(c("x", "y", "z"), c(40, 30, 20)), rep(c("x", "y", "z"), c(20, 35, 35)))))
  for (ordinal in c(FALSE, TRUE)) {
    if (ordinal) d$y <- ordered(d$y)
    m <- if (ordinal) agri_ordinal(d, y ~ trt, model = "cumulative", parallel = TRUE) else agri_multinomial(d, y ~ trt)
    ref <- VGAM::vglm(y ~ trt, data = d, family = if (ordinal) VGAM::cumulative(parallel = TRUE) else VGAM::multinomial(parallel = FALSE))
    nd <- data.frame(trt = factor(c("A", "B"), levels = levels(d$trt)))
    a <- stats::predict(m$engine_fit, newdata = nd, type = "response")
    b <- stats::predict(ref, newdata = nd, type = "response")
    expect_equal(a[, levels(d$y), drop = FALSE], b[, levels(d$y), drop = FALSE], tolerance = 1e-7)
    expect_equal(as.numeric(stats::logLik(m$engine_fit)), as.numeric(stats::logLik(ref)), tolerance = 1e-7)
    expect_equal(unname(rowSums(a)), rep(1, nrow(nd)))
  }
})
