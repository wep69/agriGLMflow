# Optional local calibration; source this file, then call run_variance_boundary_04d().
# Separate from the frozen A-L and supplementary scenario grids.
run_variance_boundary_04d <- function(nsim = 2000L, B = 999L, seed = 440400L,
                                      blocks = c(3L, 4L, 6L, 10L, 20L),
                                      sd_block = c(0, .5), out_dir = "variance_04d") {
  stopifnot(requireNamespace("agriGLMflow", quietly = TRUE), requireNamespace("lme4", quietly = TRUE),
            length(nsim) == 1L, nsim >= 1L, nsim == floor(nsim),
            length(B) == 1L, B >= 99L, B == floor(B),
            all(blocks >= 3L & blocks == floor(blocks)), all(is.finite(sd_block) & sd_block >= 0))
  grid <- expand.grid(blocks = blocks, sd_block = sd_block, rep = seq_len(nsim))
  stopifnot(nrow(grid) <= floor((.Machine$integer.max - seed)/2), seed >= 0)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  rows <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]; sim_seed <- as.integer(seed + 2 * i - 1); boot_seed <- sim_seed + 1L
    set.seed(sim_seed)
    d <- expand.grid(a = factor(1:3), block = factor(seq_len(g$blocks)), rep = 1:2)
    d$y <- stats::rpois(nrow(d), exp(2 + .2 * as.integer(d$a) + stats::rnorm(g$blocks, sd = g$sd_block)[d$block]))
    fit <- tryCatch(agriGLMflow::agri_model(d, formula = y ~ a + (1|block), family = "poisson", engine = "lme4"), error = identity)
    for (method in if (g$blocks >= 10L) c("bootstrap", "mixture") else "bootstrap") {
      ans <- if (inherits(fit, "error")) fit else tryCatch(agriGLMflow::agri_variance_test(fit, method = method, B = B, seed = boot_seed), error = identity)
      bad <- inherits(ans, "error")
      meta <- if (!bad) attr(ans, "variance_test") else NULL
      row <- data.frame(g, method = method, sim_seed = sim_seed, boot_seed = boot_seed,
        statistic = if (bad) NA_real_ else ans$statistic, p = if (bad) NA_real_ else ans$p.value,
        bootstrap_failed = if (is.null(meta$bootstrap)) NA_integer_ else meta$bootstrap$failed,
        reason = if (bad) conditionMessage(ans) else ans$reason, stringsAsFactors = FALSE)
      path <- file.path(out_dir, "replicates.csv")
      # First iteration creates a fresh file, subsequent records append.
      fresh <- i == 1L && method == "bootstrap"
      utils::write.table(row, path, sep = ",", row.names = FALSE, col.names = fresh, append = !fresh, qmethod = "double")
      rows[[i]] <- rbind(rows[[i]], row)
    }
  }
  raw <- do.call(rbind, rows)
  groups <- split(raw, interaction(raw$blocks, raw$sd_block, raw$method, drop = TRUE))
  summary <- do.call(rbind, lapply(groups, function(x) {
    n <- nrow(x); fail <- sum(!is.finite(x$p)); k <- sum(x$p <= .05, na.rm = TRUE)
    data.frame(blocks = x$blocks[1], sd_block = x$sd_block[1], method = x$method[1],
      estimand = if (x$sd_block[1] == 0) "type_I_error" else "power", attempted = n, failed = fail,
      reject_lower = k/n, reject_upper = (k+fail)/n,
      mc_lower = stats::binom.test(k,n)$conf.int[1], mc_upper = stats::binom.test(k+fail,n)$conf.int[2])
  }))
  utils::write.csv(summary, file.path(out_dir, "summary.csv"), row.names = FALSE)
  writeLines(capture.output(utils::sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
  invisible(summary)
}
