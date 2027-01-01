# Prospective Gamma centile calibration. Missing engines and failed intervals
# remain in the denominator; do not combine with the frozen A-L battery.
run_distribution_coverage_09c <- function(nsim = 2000L, B = 2000L, seed = 903L) {
  stopifnot(nsim >= 1L, B >= 1L)
  if (!requireNamespace("gamlss.dist", quietly = TRUE)) stop("The simulation generator requires gamlss.dist.")
  grid <- expand.grid(engine = c("gamlss", "gamlss2"), n_per_level = c(20L, 80L), stringsAsFactors = FALSE)
  set.seed(seed); seeds <- sample.int(.Machine$integer.max, nrow(grid)*nsim)
  rows <- vector("list", length(seeds)); j <- 0L
  for (i in seq_len(nrow(grid))) for (r in seq_len(nsim)) {
    j <- j + 1L; set.seed(seeds[j]); n <- grid$n_per_level[i]; e <- grid$engine[i]
    truth <- gamlss.dist::qGA(.5, mu = 2, sigma = .25)
    z <- tryCatch({
      d <- data.frame(trt = factor(rep(c("A", "B"), each = n)))
      d$y <- gamlss.dist::rGA(nrow(d), mu = ifelse(d$trt == "A", 2, 3), sigma = .25)
      des <- agriGLMflow::agri_design(d, "crd", treatment = "trt")
      m <- agriGLMflow::agri_gamlss(data = d, design = des, response = "y", family = "gamlss_GA", engine = e)
      b <- suppressWarnings(agriGLMflow::agri_distribution_bootstrap(m, d[1,,drop=FALSE], type = "quantile", probs = .5, R = B, seed = seeds[j]))
      a <- agriGLMflow::agri_bootstrap_intervals(b)
      data.frame(estimate = a$estimate, lower = a$lower.CL, upper = a$upper.CL, status = a$status, reason = a$reason, success_rate = a$success_rate)
    }, error = function(err) data.frame(estimate=NA_real_, lower=NA_real_, upper=NA_real_, status="error", reason=conditionMessage(err), success_rate=NA_real_))
    z$covered <- if (is.finite(z$lower) && is.finite(z$upper)) z$lower <= truth && z$upper >= truth else NA
    rows[[j]] <- cbind(engine=e,n_per_level=n,replicate=r,seed=seeds[j],truth=truth,z)
  }
  ledger <- do.call(rbind, rows)
  summary <- do.call(rbind, lapply(split(ledger,list(ledger$engine,ledger$n_per_level),drop=TRUE),function(d) {
    n <- nrow(d); valid <- sum(!is.na(d$covered)); hit <- sum(d$covered,na.rm=TRUE)
    lo <- stats::binom.test(hit,n)$conf.int[1]; hi <- stats::binom.test(hit+n-valid,n)$conf.int[2]
    data.frame(engine=d$engine[1],n_per_level=d$n_per_level[1],requested=n,valid=valid,coverage_lower=hit/n,coverage_upper=(hit+n-valid)/n,mc_lower=lo,mc_upper=hi,
      status=if(nsim<2000 || B<1000) "preliminary" else if(1-valid/n>.05 || hi<.925) "fail" else if(lo>=.925) "pass" else "inconclusive")
  }))
  list(grid=grid,ledger=ledger,summary=summary,seed=seed,B=B,session=utils::sessionInfo())
}
