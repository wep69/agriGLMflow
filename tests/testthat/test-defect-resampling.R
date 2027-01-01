# Defect regressions: grouped-binomial power/CV scale handling and the
# transformed bootstrap interval domain for positive means above one.

.defect_grouped_data <- function() {
  d <- data.frame(
    trt = factor(rep(c("A", "B"), each = 10)),
    block = factor(rep(1:10, 2)),
    n = 50L,
    s = c(28, 31, 30, 32, 29, 33, 27, 31, 30, 29,
          38, 36, 39, 37, 40, 35, 38, 39, 36, 37))
  d$f <- d$n - d$s
  d
}

test_that("agri_power consumes simulated successes for cbind(s, n - s) and cbind(s, f)", {
  d <- .defect_grouped_data()
  m_sn <- agri_model(d, response = "s", denominator = "n",
                     formula = cbind(s, n - s) ~ trt,
                     family = "binomial", engine = "stats")
  m_sf <- agri_model(d, formula = cbind(s, f) ~ trt,
                     family = "binomial", engine = "stats")
  # agri_simulate() returns one success/failure matrix per simulation
  # (printed as sim_i.s / sim_i.V2 or sim_i.f); power must refit on the
  # successes, not assign the matrix to the success column.
  p_sn <- agri_power(m_sn, term = "trtB", nsim = 20, seed = 1)
  p_sf <- agri_power(m_sf, term = "trtB", nsim = 20, seed = 1)
  for (p in list(p_sn, p_sf)) {
    expect_equal(p$successful, 20L)
    expect_true(is.finite(p$power) && p$power >= 0 && p$power <= 1)
    expect_true(all(is.finite(p$estimates)))
  }
  # Same data, same seed: both spellings consume the same successes.
  expect_equal(p_sf$estimates, p_sn$estimates)
  expect_equal(p_sf$power, p_sn$power)
  # Flat paired simulation columns (sim_1.s, sim_1.V2, ...) and a bare
  # success vector are consumed; proportions are never guessed.
  flat <- data.frame(sim_1.s = c(30, 40), sim_1.V2 = c(20, 10),
                     sim_2.s = c(25, 35), sim_2.V2 = c(25, 15))
  draws <- agriGLMflow:::.power_sim_draws(flat, 2L)
  expect_equal(agriGLMflow:::.grouped_sim_successes(draws[[1]], c(50, 50)),
               c(30, 40))
  expect_equal(agriGLMflow:::.grouped_sim_successes(c(30, 40), c(50, 50)),
               c(30, 40))
  expect_null(agriGLMflow:::.grouped_sim_successes(c(0.6, 0.8), c(50, 50)))
  expect_null(agriGLMflow:::.grouped_sim_successes(
    matrix(c(30, 40, 10, 10), ncol = 2), c(50, 50)))
})

test_that("agri_cv grouped binomial scores proportions against probabilities", {
  d <- .defect_grouped_data()
  models <- list(
    agri_model(d, response = "s", denominator = "n",
               formula = cbind(s, n - s) ~ trt,
               family = "binomial", engine = "stats"),
    agri_model(d, formula = cbind(s, f) ~ trt,
               family = "binomial", engine = "stats"))
  for (m in models) {
    cv <- agri_cv(m, v = 5, unit = "block", seed = 1)
    tab <- cv$table
    expect_true(all(tab$success))
    # Probability/proportion scale throughout: no count-scale RMSE ~ 32.
    expect_true(all(tab$RMSE < 0.2))
    expect_true(all(tab$MAE < 0.2))
    expect_true(all(is.finite(tab$log_loss)))
    expect_true(all(is.finite(tab$Brier) & tab$Brier < 0.05))
    expect_true(all(is.finite(tab$accuracy)))
    expect_true(all(is.finite(tab$CRPS) & tab$CRPS > 0 & tab$CRPS < 0.2))
    expect_true(all(grepl("proportion scale", tab$crps_note)))
    expect_true(all(grepl("k/n", tab$crps_note, fixed = TRUE)))
    expect_true(all(grepl("fold denominators", tab$crps_note)))
    expect_match(cv$metric_note, "proportion s/n")
    expect_true(all(is.finite(cv$summary)))
    # Observed fold values are proportions s/n, denominators recorded.
    for (fold in cv$predictions) {
      expect_true(all(fold$observed >= 0 & fold$observed <= 1))
      expect_equal(unname(fold$observed),
                   d$s[fold$index] / d$n[fold$index])
      expect_equal(fold$denominator, rep(50, length(fold$index)))
    }
    # First fold recomputed from the declared definitions.
    fold <- cv$predictions[[1]]
    y <- unname(fold$observed); p <- as.numeric(fold$predicted)
    trials <- fold$denominator; s <- y * trials
    expect_equal(tab$RMSE[1], sqrt(mean((y - p)^2)))
    expect_equal(tab$log_loss[1],
                 -sum(s * log(p) + (trials - s) * log(1 - p)) / sum(trials))
    expect_equal(tab$Brier[1], mean((y - p)^2))
    expect_equal(tab$accuracy[1], mean((p >= 0.5) == (y >= 0.5)))
    # CRPS by brute force over the k/n support (ensemble definition).
    crps_row <- function(s_i, n_i, p_i) {
      k <- 0:n_i; pr <- stats::dbinom(k, n_i, p_i)
      sum(pr * abs(k / n_i - s_i / n_i)) -
        0.5 * sum(outer(pr, pr) * abs(outer(k, k, "-")) / n_i)
    }
    expect_equal(tab$CRPS[1],
                 mean(mapply(crps_row, s, trials, p)),
                 tolerance = 1e-10)
  }
})

test_that("agri_cv and agri_power keep Bernoulli behaviour", {
  set.seed(1)
  d <- data.frame(y = stats::rbinom(40, 1, rep(c(0.3, 0.6), each = 20)),
                  trt = factor(rep(c("A", "B"), each = 20)),
                  block = factor(rep(1:10, 4)))
  m <- agri_model(d, formula = y ~ trt, family = "binomial",
                  engine = "stats")
  cv <- agri_cv(m, v = 5, unit = "block", seed = 1)
  expect_true(all(cv$table$success))
  expect_equal(cv$table$CRPS, cv$table$Brier)
  expect_true(all(grepl("Bernoulli", cv$table$crps_note)))
  expect_true(all(is.finite(cv$table$log_loss)))
  p <- agri_power(m, term = "trtB", nsim = 10, seed = 1)
  expect_equal(p$successful, 10L)
  expect_true(is.finite(p$power))
})

test_that("transformed bootstrap intervals respect the estimand domain", {
  wald <- agriGLMflow:::.bootstrap_interval_limits_wald
  # Positive reference mean above one: log scale, finite interval, and
  # no NaN warning from qlogis() outside (0, 1).
  set.seed(7)
  draws <- stats::rnorm(500, mean = 45, sd = 3)
  z <- NULL
  expect_no_warning(
    z <- wald(draws, 45, 0.95, "transformed", kind = "reference_mean"))
  expect_identical(z$transform, "log")
  expect_true(all(is.finite(z$ci)) && z$ci[1] > 0 &&
              z$ci[1] < 45 && z$ci[2] > 45)
  expect_identical(z$reason, "")
  # Probability in (0, 1): logit, interval stays inside (0, 1).
  set.seed(7)
  p <- stats::rbeta(500, 20, 30)
  zp <- wald(p, 0.4, 0.95, "transformed", kind = "reference_mean")
  expect_identical(zp$transform, "logit")
  expect_true(zp$ci[1] > 0 && zp$ci[2] < 1)
  # Draws escaping (0, 1) disqualify the logit even below one on target.
  set.seed(7)
  esc <- exp(stats::rnorm(500, log(0.8), 0.4))
  expect_true(any(esc >= 1))
  ze <- NULL
  expect_no_warning(
    ze <- wald(esc, 0.8, 0.95, "transformed", kind = "reference_mean"))
  expect_identical(ze$transform, "log")
  expect_true(all(is.finite(ze$ci)))
  # Ratio below one: log. Difference above one: identity.
  set.seed(7)
  ratio <- exp(stats::rnorm(500, log(0.5), 0.1))
  zr <- wald(ratio, 0.5, 0.95, "transformed", kind = "ratio")
  expect_identical(zr$transform, "log")
  expect_true(all(is.finite(zr$ci)) && zr$ci[1] > 0)
  set.seed(7)
  dif <- stats::rnorm(500, mean = 5, sd = 1)
  zd <- wald(dif, 5, 0.95, "transformed", kind = "difference")
  expect_match(zd$transform, "^identity")
  expect_equal(zd$ci, 5 + c(-1, 1) * stats::qnorm(0.975) * stats::sd(dif))
})

test_that("agri_bootstrap_intervals transformed works for means above one", {
  set.seed(11)
  mat <- cbind(a = stats::rnorm(1000, 40, 2), b = stats::rnorm(1000, 50, 2))
  rownames(mat) <- as.character(seq_len(1000))
  x <- structure(
    list(matrix = mat, target = c(a = 40, b = 50), successful = 1000L,
         R = 1000L,
         ledger = data.frame(replicate = seq_len(1000), status = "ok",
                             reason = "", stringsAsFactors = FALSE),
         statistic = "prediction", type = "parametric",
         sampling = "fixed_design_parametric", seed = 1,
         model = list(family = "poisson", link = "log", engine = "stats",
                      response = list(type = "count"))),
    class = "agri_bootstrap")
  W <- rbind(A = c(a = 1, b = 0), B = c(a = 0, b = 1))
  z <- NULL
  expect_no_warning(z <- agri_bootstrap_intervals(
    x, method = "transformed", means = W,
    contrasts = rbind(B_A = c(A = -1, B = 1)),
    ratios = rbind(RR = c("B", "A"))))
  expect_true(all(is.finite(z$lower.CL)) && all(is.finite(z$upper.CL)))
  expect_true(all(z$lower.CL < z$estimate & z$estimate < z$upper.CL))
  expect_true(all(z$lower.CL[z$kind %in% c("reference_mean", "ratio")] > 0))
  expect_true(all(z$status == "pending_calibration"))
})
