test_that("Hessian screening distinguishes missing, indefinite and ill-conditioned", {
  expect_identical(.hessian_status(NULL), "not_assessed")
  expect_identical(.hessian_status(diag(2)), "positive_definite")
  expect_identical(.hessian_status(diag(c(1, -1))), "non_positive_definite")
  expect_identical(.hessian_status(diag(c(1, 1e-12))), "ill_conditioned")
})

test_that("an aliased GLM is retained for diagnosis but cannot generate inference", {
  d <- data.frame(y = c(2, 4, 1, 5, 3, 6), x = rep(c(0, 1), 3))
  d$z <- d$x
  m <- agri_model(d, formula = y ~ x + z, family = "poisson", engine = "stats")
  expect_identical(m$convergence$optimizer, "converged")
  expect_identical(m$convergence$estimability, "nonfinite_or_aliased")
  expect_false(m$convergence$admissible)
  expect_identical(agri_check_convergence(m)$status, "problem")
  expect_error(agri_means(m, "x"), "not admissible")
  expect_error(agri_anova(m), "not admissible")
  expect_error(agri_cld(m, "x"), "not admissible")
  expect_error(agri_bootstrap(m, R = 2), "not admissible")
})

test_that("ordinary overlapping binomial data retain the original estimator", {
  d <- data.frame(y = c(0,1,0,1,1,0,1,0), x = rep(c(0,1), each = 4))
  m <- agri_model(d, formula = y ~ x, family = "binomial", engine = "stats")
  expect_true(m$convergence$admissible)
  expect_equal(coef(m$engine_fit), coef(glm(y ~ x, data = d, family = binomial())))
  expect_true("separation" %in% m$audit$step)
})

test_that("formal separation detection blocks ordinary ML but does not switch engines", {
  skip_if_not_installed("detectseparation")
  d <- data.frame(y = rep(0:1, each = 6), x = rep(0:1, each = 6))
  m <- agri_model(d, formula = y ~ x, family = "binomial", engine = "stats")
  expect_identical(m$engine, "stats")
  expect_identical(m$convergence$separation$status, "detected")
  expect_false(m$convergence$admissible)
  # Quasi-complete separation: x = 0 contains both responses, x = 1 only successes.
  d$y <- c(0, 1, 0, 1, 0, 1, rep(1, 6))
  q <- agri_model(d, formula = y ~ x, family = "binomial", engine = "stats")
  expect_identical(q$convergence$separation$status, "detected")
  expect_false(q$convergence$admissible)
})

test_that("grouped binomial separation check preserves trial counts", {
  skip_if_not_installed("detectseparation")
  d <- data.frame(y = c(0, 0, 10, 10), n = rep(10, 4), x = rep(0:1, each = 2))
  m <- agri_model(d, formula = cbind(y, n - y) ~ x, family = "binomial", engine = "stats")
  expect_identical(m$convergence$separation$status, "detected")
  expect_false(m$convergence$admissible)
})

test_that("failure condition contains original error and warning trail", {
  err <- tryCatch(.fit_with_audit({warning("test warning"); stop("test error")},
                                 NULL, "stats", "poisson"), error = identity)
  expect_s3_class(err, "agri_fit_error")
  expect_s3_class(err$parent, "error")
  expect_identical(err$warnings, "test warning")
  expect_true(all(c("fit", "backend warning") %in% err$audit$step))
})

test_that("GLMMadaptive convergence flag is not inferred from finite coefficients", {
  c <- .check_convergence_internal(list(converged = FALSE, D = matrix(1)), "GLMMadaptive")
  expect_identical(c$optimizer, "failed")
  expect_false(c$ok)
})

test_that("zero covariances are not zero variances", {
  s <- .random_covariance_screen(list(D = diag(2)), "GLMMadaptive")
  expect_identical(s$status, "no_rank_warning_detected")
  expect_false(s$near_zero)
  expect_identical(.random_covariance_screen(list(D = matrix(1, 2, 2)), "GLMMadaptive")$status,
                   "boundary_or_rank_warning")
})

test_that("unknown optimizer flags never pass silently", {
  s <- .check_convergence_internal(list(), "stats")
  expect_identical(s$optimizer, "unknown")
  expect_false(s$admissible)
})
