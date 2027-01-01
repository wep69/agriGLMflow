# Regression tests for three defects found in the Fase H 1.0.0 copy:
# (1) agri_censored() poisson errored ('argument is of length zero') and
#     normal silently ignored the left_censored indicator;
# (2) agri_variance_test() errored instead of returning a row for a weak /
#     boundary variance with an unscaled dose covariate;
# (3) a spurious grepl(ignore.case = TRUE, fixed = TRUE) warning.

test_that("censored Poisson right-censoring at upper = 12 matches VGAM directly", {
  skip_if_not_installed("VGAM")
  set.seed(11)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 60)))
  y_true <- rpois(120, rep(c(8, 11), each = 60))
  d$y <- pmin(12, y_true)
  expect_true(any(y_true >= 12))

  m <- agri_censored(d, y ~ trt, family = "poisson", upper = 12)
  expect_identical(m$censoring$family, "poisson")
  expect_equal(m$censoring$counts[["right"]], sum(d$y >= 12))
  expect_equal(m$censoring$counts[["exact"]], sum(d$y < 12))
  expect_true(any(m$audit$step == "censoring"))

  d$.status <- ifelse(y_true >= 12, 0L, 1L)
  direct <- VGAM::vglm(VGAM::SurvS4(y, y, .status, type = "interval") ~ trt,
                       VGAM::cens.poisson(), data = d)
  expect_equal(unname(coef(m$engine_fit)), unname(coef(direct)),
               tolerance = 1e-6)
  expect_equal(as.numeric(logLik(m$engine_fit)),
               as.numeric(logLik(direct)), tolerance = 1e-6)

  # The same declaration migrated through family_args gives the same fit.
  m2 <- agri_censored(d, y ~ trt, family = "poisson",
                      family_args = list(upper = 12))
  expect_equal(unname(coef(m2$engine_fit)), unname(coef(direct)),
               tolerance = 1e-6)
  expect_true(any(grepl("family_args", m2$censoring$declaration)))
})

test_that("censored normal left indicator matches VGAM extra directly", {
  skip_if_not_installed("VGAM")
  m <- agri_censored(agri_censored_data, concentration ~ treatment,
                     left = "left_censored")
  expect_equal(m$censoring$counts[["left"]],
               sum(agri_censored_data$left_censored))
  expect_equal(m$censoring$counts[["right"]], 0)
  expect_true(any(m$audit$step == "censoring"))

  direct <- VGAM::vglm(
    concentration ~ treatment, VGAM::cens.normal(),
    data = agri_censored_data,
    extra = list(leftcensored = agri_censored_data$left_censored,
                 rightcensored = rep(FALSE, nrow(agri_censored_data))))
  expect_equal(unname(coef(m$engine_fit)), unname(coef(direct)),
               tolerance = 1e-6)

  # A lower threshold alone derives the indicator from the capped response.
  m2 <- agri_censored(agri_censored_data, concentration ~ treatment,
                      lower = 0.15)
  expect_equal(m2$censoring$counts[["left"]],
               sum(agri_censored_data$concentration <= 0.15))
})

test_that("censored fitting without a declaration is refused clearly", {
  skip_if_not_installed("VGAM")
  expect_error(agri_censored(agri_censored_data, concentration ~ treatment),
               "explicit censoring declaration")
  set.seed(11)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 60)),
                  y = pmin(12, rpois(120, rep(c(8, 11), each = 60))))
  expect_error(agri_censored(d, y ~ trt, family = "poisson"),
               "explicit censoring declaration")
  expect_error(agri_model(d, formula = y ~ trt, family = "vgam_cens_poisson",
                          engine = "VGAM"),
               "explicit censoring declaration")
})

test_that("variance test returns a row for weak variance with dose 0-90", {
  skip_if_not_installed("lme4")
  set.seed(2)
  d <- expand.grid(dose = c(0, 30, 60, 90), block = factor(1:12), rep = 1:2)
  d$y <- rpois(nrow(d), exp(1.2 + 0.004 * d$dose))
  m <- suppressMessages(suppressWarnings(
    agri_model(d, formula = y ~ dose + (1 | block),
               family = "poisson", engine = "lme4")))
  # The unscaled original fit carries lme4's rescaling screen message.
  expect_true(any(grepl("nearly unidentifiable|max\\|grad\\|",
                        m$engine_fit@optinfo$conv$lme4$messages)))

  t <- agri_variance_test(m, method = "mixture")
  expect_equal(nrow(t), 1L)
  expect_true(is.finite(t$statistic) && is.finite(t$p.value))
  meta <- attr(t, "variance_test")
  expect_true(isTRUE(meta$rescaling$applied_observed))
  expect_true(meta$rescaling$scales[["dose"]] > 10)
  expect_identical(meta$rescaling$original_screen, "failed")
  expect_true(any(attr(t, "audit")$step == "variance_test/rescaling"))

  # Same likelihood as a manually rescaled native fit: rescaling is only a
  # reparameterization of the alternative model.
  alt <- suppressMessages(suppressWarnings(
    lme4::glmer(y ~ I(dose / 90) + (1 | block), data = d,
                family = poisson())))
  null <- glm(y ~ dose, data = d, family = poisson())
  expect_equal(t$statistic,
               max(0, 2 * as.numeric(logLik(alt) - logLik(null))),
               tolerance = 1e-4)

  # Bootstrap replicates use (and declare) the rescaled refit too.
  tb <- agri_variance_test(m, B = 99, seed = 4405)
  expect_equal(nrow(tb), 1L)
  metab <- attr(tb, "variance_test")
  expect_equal(nrow(metab$replicates), 99L)
  expect_true("rescaled" %in% names(metab$replicates))
  expect_equal(sum(metab$replicates$rescaled, na.rm = TRUE),
               metab$rescaling$bootstrap_rescaled_replicates)
  expect_true(metab$rescaling$bootstrap_rescaled_replicates > 0)
})

test_that("convergence screen emits no spurious grepl warning", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- expand.grid(dose = c(0, 30, 60, 90), block = factor(1:12), rep = 1:2)
  d$y <- rpois(nrow(d), exp(1.2 + 0.004 * d$dose))
  fit <- suppressMessages(suppressWarnings(
    lme4::glmer(y ~ dose + (1 | block), data = d, family = poisson())))
  expect_no_warning(
    agriGLMflow:::.check_convergence_internal(fit, "lme4", character()))
})
