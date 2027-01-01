# Known nulls, correlated responses using a Gaussian copula with independent rows.
# Marginal models are Poisson and grouped binomial, fixed-block RCBD.
run_multiresponse_fdr_10b <- function(nsim = 2000L, seed = 1002L,
    blocks = c(3L, 4L, 6L, 10L, 20L), rho = c(0, .5, .8), alpha = .05) {
  stopifnot(length(nsim) == 1L, is.finite(nsim), nsim >= 1L, nsim == floor(nsim),
    all(blocks >= 3L), all(blocks == floor(blocks)), !anyDuplicated(blocks),
    all(rho >= 0 & rho < 1), !anyDuplicated(rho), alpha > 0, alpha < 1)
  grid <- expand.grid(blocks = blocks, rho = rho, truth = c("global_null", "partial_null"), stringsAsFactors = FALSE)
  methods <- c("holm", "bonferroni", "BH", "BY")
  responses <- c("y1", "y2", "y3", "y4")
  plan <- setNames(lapply(responses, function(nm) list(response = nm, source = "anova",
    keys = c(source = "trt", component = "conditional"))), responses)
  set.seed(seed); seeds <- sample.int(.Machine$integer.max, nrow(grid)*nsim, replace = FALSE)
  rows <- vector("list", length(seeds)*length(methods)); j <- 0L; k <- 0L
  for (i in seq_len(nrow(grid))) for (r in seq_len(nsim)) {
    k <- k+1L; set.seed(seeds[k]); g <- grid[i, ]; b <- g$blocks
    d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(b)))
    n <- nrow(d); d$total <- 40L
    effect <- if (g$truth == "global_null") rep(0,4) else c(0,.6,0,.8)
    null <- effect == 0
    # Same per-row latent factor induces correlation between responses, not between units.
    common <- stats::rnorm(n)
    for (v in seq_along(responses)) {
      u <- stats::pnorm(sqrt(g$rho)*common + sqrt(1-g$rho)*stats::rnorm(n))
      eta <- effect[v]*(d$trt == "B") + .15*sin(as.integer(d$block))
      d[[responses[v]]] <- if (v <= 2L) stats::qpois(u, exp(1.6+eta)) else stats::qbinom(u, d$total, stats::plogis(-.3+eta))
    }
    fit <- tryCatch(suppressWarnings(agriGLMflow::agri_multiresponse(d, responses,
      treatment = "trt", design = "rcbd", design_args = list(block = "block", block_effect = "fixed"),
      response_args = list(y1 = list(family = "poisson"), y2 = list(family = "poisson"),
        y3 = list(family = "binomial", denominator = "total"), y4 = list(family = "binomial", denominator = "total")),
      workflow_args = list(posthoc = FALSE, anova_args = list(type = "I", test = "LR")))), error = identity)
    for (m in methods) {
      j <- j+1L
      a <- if (inherits(fit, "error")) fit else tryCatch(suppressWarnings(agriGLMflow::agri_adjust_responses(fit, plan, adjust = m, alpha = alpha)), error = identity)
      ok <- !inherits(a, "error") && identical(a$status, "computed") && !anyNA(a$table$reject_across)
      reject <- if (ok) a$table$reject_across else rep(NA, 4L)
      V <- if (ok) sum(reject & null) else NA_integer_; R <- if (ok) sum(reject) else NA_integer_
      rows[[j]] <- data.frame(scenario = i, blocks = b, rho = g$rho, truth = g$truth,
        replicate = r, seed = seeds[k], method = m, valid = ok, R = R, V = V,
        FDP = if (ok) V/max(1,R) else NA_real_, FWER_event = if(ok) V>0 else NA,
        reason = if (inherits(a,"error")) conditionMessage(a) else a$status)
    }
  }
  ledger <- do.call(rbind, rows)
  summary <- do.call(rbind, lapply(split(ledger, list(ledger$scenario, ledger$method), drop = TRUE), function(x) {
    n <- nrow(x); valid <- sum(x$valid); failed <- n-valid
    # Bounds include all failed runs; empirical Monte Carlo SE conditional on valid runs.
    fdp <- sum(x$FDP, na.rm = TRUE); fw <- sum(x$FWER_event, na.rm = TRUE)
    data.frame(scenario = x$scenario[1], method = x$method[1], blocks = x$blocks[1], rho = x$rho[1], truth = x$truth[1],
      requested = n, valid = valid, failure_rate = failed/n,
      FDR_conditional = if(valid) fdp/valid else NA_real_, FDR_min = fdp/n, FDR_max = (fdp+failed)/n,
      FDR_mcse_conditional = if(valid>1) stats::sd(x$FDP,na.rm=TRUE)/sqrt(valid) else NA_real_,
      FWER_conditional = if(valid) fw/valid else NA_real_, FWER_min = fw/n, FWER_max = (fw+failed)/n,
      FWER_mc_lower = stats::binom.test(fw,n)$conf.int[1L], FWER_mc_upper = stats::binom.test(fw+failed,n)$conf.int[2L],
      status = if(nsim < 2000L) "preliminary" else "review_required")
  }))
  list(grid = grid, ledger = ledger, summary = summary, seed = seed, alpha = alpha, session = utils::sessionInfo())
}
