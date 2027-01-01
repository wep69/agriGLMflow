# Separate prospective calibration; does not alter the frozen A-L battery.
# Run after installing the candidate. Keep the requested denominator in all rates.
run_bootstrap_coverage_09b <- function(nsim = 2000L, B = 2000L, seed = 902L, blocks = c(3L, 4L, 6L, 10L, 20L)) {
  stopifnot(nsim >= 1, B >= 1, all(blocks >= 3), !anyDuplicated(blocks))
  grid <- expand.grid(family = c("poisson", "binomial"), blocks = blocks, stringsAsFactors = FALSE)
  set.seed(seed)
  seeds <- sample.int(.Machine$integer.max, nrow(grid) * nsim, replace = FALSE)
  result <- vector("list", length(seeds))
  j <- 0L
  for (i in seq_len(nrow(grid))) for (r in seq_len(nsim)) {
    j <- j + 1L; set.seed(seeds[j])
    fam <- grid$family[i]; k <- grid$blocks[i]
    d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(k)))
    d$n <- 40L
    # Known constant block effects: the fixed-block fit still estimates nuisance parameters.
    mu <- if (fam == "poisson") c(A = 5, B = 8) else c(A = .30, B = .50)
    d$y <- if (fam == "poisson") rpois(nrow(d), mu[as.character(d$trt)]) else rbinom(nrow(d), d$n, mu[as.character(d$trt)])
    W <- rbind(A = as.numeric(d$trt == "A") / k, B = as.numeric(d$trt == "B") / k)
    colnames(W) <- rownames(d)
    truth <- c(A = unname(mu[1]), B = unname(mu[2]), B_A = unname(mu[2] - mu[1]), RR = unname(mu[2] / mu[1]))
    if (fam == "binomial") truth <- c(truth, OR = unname((mu[2] / (1 - mu[2])) / (mu[1] / (1 - mu[1]))))
    out <- tryCatch({
      des <- agriGLMflow::agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
      m <- agriGLMflow::agri_model(d, response = "y", denominator = if (fam == "binomial") "n" else NULL,
        design = des, family = fam, engine = "stats")
      b <- suppressWarnings(agriGLMflow::agri_bootstrap(m, R = B, type = "parametric", statistic = "prediction", seed = seeds[j]))
      z <- agriGLMflow::agri_bootstrap_intervals(b, means = W, contrasts = rbind(B_A = c(A = -1, B = 1)),
        ratios = rbind(RR = c("B", "A")), odds_ratios = if (fam == "binomial") rbind(OR = c("B", "A")) else NULL)
      stopifnot(identical(z$estimand, names(truth)))
      data.frame(estimand = z$estimand, truth = unname(truth), estimate = z$estimate,
        lower = z$lower.CL, upper = z$upper.CL, status = z$status, reason = z$reason, bootstrap_success_rate = z$success_rate)
    }, error = function(e) data.frame(estimand = names(truth), truth = unname(truth), estimate = NA_real_,
      lower = NA_real_, upper = NA_real_, status = "error", reason = conditionMessage(e), bootstrap_success_rate = NA_real_))
    out$covered <- ifelse(is.finite(out$lower) & is.finite(out$upper), out$lower <= out$truth & out$upper >= out$truth, NA)
    result[[j]] <- cbind(family = fam, blocks = k, replicate = r, seed = seeds[j], out)
  }
  ledger <- do.call(rbind, result)
  group <- split(ledger, list(ledger$family, ledger$blocks, ledger$estimand), drop = TRUE)
  summary <- do.call(rbind, lapply(group, function(x) {
    n <- nrow(x); valid <- sum(!is.na(x$covered)); hit <- sum(x$covered, na.rm = TRUE)
    # Bounds count unavailable intervals first as misses and then as hits.
    lo <- stats::binom.test(hit, n)$conf.int[1L]
    hi <- stats::binom.test(hit + n - valid, n)$conf.int[2L]
    data.frame(family = x$family[1], blocks = x$blocks[1], estimand = x$estimand[1], requested = n,
      valid = valid, failure_rate = 1 - valid / n, coverage_conditional = if (valid) hit / valid else NA_real_,
      coverage_lower = hit / n, coverage_upper = (hit + n - valid) / n, mc_lower = lo, mc_upper = hi,
      status = if (nsim < 2000 || B < 1000) "preliminary" else if (1 - valid / n > .05 || hi < .925) "fail" else if (lo >= .925) "pass" else "inconclusive")
  }))
  list(grid = grid, ledger = ledger, summary = summary, seed = seed, B = B, session = utils::sessionInfo())
}
