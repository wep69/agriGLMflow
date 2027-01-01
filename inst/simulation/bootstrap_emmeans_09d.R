# Complementary coverage of the actual emmeans contrast estimand.
# The existing 05C executor evaluates FWER and FDR against known nulls;
# fitted-model decision stability must not be used for that purpose.
run_bootstrap_emmeans_09d <- function(nsim = 2000L, B = 2000L, seed = 904L, blocks = c(3L,4L,6L,10L,20L)) {
  stopifnot(nsim >= 1L, B >= 1L, all(blocks >= 3L), !anyDuplicated(blocks))
  grid <- expand.grid(family = c("poisson", "binomial"), blocks = blocks, stringsAsFactors = FALSE)
  set.seed(seed)
  seeds <- sample.int(.Machine$integer.max, 2L*nrow(grid)*nsim, replace = FALSE)
  rows <- vector("list", nrow(grid)*nsim); j <- 0L
  for (i in seq_len(nrow(grid))) for (r in seq_len(nsim)) {
    j <- j+1L; set.seed(seeds[2L*j-1L]); k <- grid$blocks[i]; f <- grid$family[i]
    d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(k)))
    d$n <- 40L; mu <- if (f == "poisson") c(5,8) else c(.30,.50)
    d$y <- if (f == "poisson") rpois(nrow(d), mu[d$trt]) else rbinom(nrow(d), d$n, mu[d$trt])
    truth_link <- if (f == "poisson") log(mu[1]/mu[2]) else qlogis(mu[1])-qlogis(mu[2])
    truth <- exp(truth_link)
    z <- tryCatch({
      m <- agriGLMflow::agri_model(d, response = "y", denominator = if (f == "binomial") "n" else NULL,
        design = agriGLMflow::agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed"), family = f, engine = "stats")
      x <- suppressWarnings(agriGLMflow::agri_contrasts(m, "trt", adjust = "none", scale = "response",
        bootstrap = B, bootstrap_seed = seeds[2L*j]))$table
      stopifnot(nrow(x) == 1L, x$contrast == "A - B", x$estimate_column %in% c("ratio", "odds.ratio"))
      data.frame(estimate = x$estimate, lower = x$lower.CL, upper = x$upper.CL,
        status = x$status, reason = x$reason, bootstrap_success_rate = x$success_rate)
    }, error = function(e) data.frame(estimate = NA_real_, lower = NA_real_, upper = NA_real_, status = "error", reason = conditionMessage(e), bootstrap_success_rate = NA_real_))
    z$covered <- if (is.finite(z$lower) && is.finite(z$upper)) z$lower <= truth && z$upper >= truth else NA
    rows[[j]] <- cbind(family = f, blocks = k, replicate = r, seed = seeds[2L*j-1L], bootstrap_seed = seeds[2L*j], truth = truth, z)
  }
  ledger <- do.call(rbind, rows)
  summary <- do.call(rbind, lapply(split(ledger, list(ledger$family, ledger$blocks)), function(x) {
    n <- nrow(x); valid <- sum(!is.na(x$covered)); hit <- sum(x$covered, na.rm = TRUE)
    lo <- stats::binom.test(hit,n)$conf.int[1L]; hi <- stats::binom.test(hit+n-valid,n)$conf.int[2L]
    data.frame(family=x$family[1], blocks=x$blocks[1], requested=n, valid=valid, failure_rate=1-valid/n,
      coverage_conditional=if(valid) hit/valid else NA_real_, coverage_min=hit/n, coverage_max=(hit+n-valid)/n,
      mc_lower=lo, mc_upper=hi, status=if(nsim<2000L || B<1000L) "preliminary" else if(1-valid/n>.05 || hi<.925) "fail" else if(lo>=.925) "pass" else "inconclusive")
  }))
  list(grid=grid, ledger=ledger, summary=summary, seed=seed, B=B, session=utils::sessionInfo())
}
