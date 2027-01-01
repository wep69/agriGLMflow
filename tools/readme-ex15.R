# Example 15 -- Predictive validation with CRPS: grouped (block) cross-validation
# ---------------------------------------------------------------------------
# Question: which count distribution predicts counts in NEW blocks best --
# Poisson, negative binomial (NB2) or zero-inflated Poisson (ZIP)? In-sample
# criteria reward fit to the observed blocks; the experimental unit here is
# the block, so agri_cv(unit = "block") holds out whole blocks (never single
# plots from a block that also appears in training, which would leak the
# block effect). RMSE/MAE score only the predicted mean; CRPS scores the
# whole plug-in predictive distribution (lower is better for all three), so
# it penalises a Poisson predictive that is far too narrow for overdispersed,
# zero-heavy counts even when its mean prediction is competitive.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex15.R
library(agriGLMflow)

## ---- Simulated RCBD: 30 blocks x 4 treatments, zero-inflated NB truth ----
set.seed(20270101)
n_block <- 30L
trt_levels <- c("Control", "BioA", "BioB", "Standard")
dat <- expand.grid(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor(seq_len(n_block)))
dat <- dat[order(dat$block, dat$treatment), ]
block_sd <- 0.45
block_eff <- rnorm(n_block, mean = 0, sd = block_sd)
true_log_eff <- c(Control = 0, BioA = -0.55, BioB = -0.95, Standard = -0.35)
mu <- exp(1.9 + true_log_eff[dat$treatment] + block_eff[dat$block])
structural_zero <- rbinom(nrow(dat), size = 1, prob = 0.22)
dat$insects <- ifelse(structural_zero == 1L, 0L,
                      rnbinom(nrow(dat), size = 2.2, mu = mu))
cat(sprintf("n = %d plots in %d blocks; mean = %.2f, variance = %.2f, zeros = %.1f%%\n",
            nrow(dat), n_block, mean(dat$insects), var(dat$insects),
            100 * mean(dat$insects == 0)))
cat("Generating truth: 22% structural zeros + NB2(size = 2.2) counts,\n",
    "block SD = 0.45 on the log scale -- overdispersed and zero-heavy,\n",
    "so a Poisson predictive distribution should be too narrow.\n", sep = "")

design <- agri_design(dat, design = "rcbd",
                      treatment = "treatment", block = "block")

## ---- Same formula, three families, grouped 5-fold CV by block ------------
# The same seed for every model gives identical fold assignments (paired
# folds: 6 whole blocks, 24 plots, held out per fold), so differences are
# attributable to the family, not to different splits. Fold predictions are
# typical-unit predictions (random effect = 0): the held-out blocks are new.
families <- c(poisson = "Poisson", nbinom2 = "NB2", zip = "ZIP")
cv_list <- list()
for (fam in names(families)) {
  fit <- agri_model(data = dat, design = design,
                    formula = insects ~ treatment + (1 | block),
                    family = fam, engine = "glmmTMB")
  cv_list[[fam]] <- agri_cv(fit, v = 5L, unit = "block", seed = 42L)
}
stopifnot(all(vapply(cv_list, function(x) all(x$table$success), logical(1))))

fold_tab <- do.call(rbind, lapply(names(cv_list), function(fam) {
  t <- cv_list[[fam]]$table
  data.frame(model = families[[fam]], fold = t$fold, n_test = t$n_test,
             RMSE = t$RMSE, MAE = t$MAE, CRPS = t$CRPS,
             crps_note = t$crps_note, row.names = NULL)
}))
cat("\nTable 1. Per-fold predictive scores (whole blocks held out; lower = better)\n")
print(transform(fold_tab[, c("model", "fold", "n_test", "RMSE", "MAE", "CRPS")],
                RMSE = round(RMSE, 3), MAE = round(MAE, 3),
                CRPS = round(CRPS, 3)), row.names = FALSE)
cat("CRPS notes declared by agri_cv(), one per model:\n")
for (fam in names(families))
  cat(sprintf("  %-8s %s\n", families[[fam]],
              unique(cv_list[[fam]]$table$crps_note)))

summ_tab <- do.call(rbind, lapply(names(cv_list), function(fam) {
  t <- cv_list[[fam]]$table
  data.frame(model = families[[fam]],
             RMSE_mean = mean(t$RMSE), RMSE_sd = sd(t$RMSE),
             MAE_mean = mean(t$MAE), MAE_sd = sd(t$MAE),
             CRPS_mean = if (all(is.na(t$CRPS))) NA_real_ else mean(t$CRPS, na.rm = TRUE),
             CRPS_sd = if (all(is.na(t$CRPS))) NA_real_ else sd(t$CRPS, na.rm = TRUE),
             row.names = NULL)
}))
cat("\nTable 2. Mean (SD across the 5 folds) predictive scores\n")
print(transform(summ_tab, RMSE_mean = round(RMSE_mean, 3),
                RMSE_sd = round(RMSE_sd, 3), MAE_mean = round(MAE_mean, 3),
                MAE_sd = round(MAE_sd, 3), CRPS_mean = round(CRPS_mean, 3),
                CRPS_sd = round(CRPS_sd, 3)), row.names = FALSE)
cat("Plug-in predictive CRPS, declared: Poisson = exact Poisson plug-in at\n",
    "the fold predicted mean; NB2 = ensemble CRPS from 200 NB2 draws at the\n",
    "fold mean and fold dispersion (seed 123 inside agri_cv()). For ZIP no\n",
    "plug-in predictive distribution is declared in this version, so CRPS\n",
    "is NA with the reason recorded per fold -- it is not approximated by a\n",
    "Poisson or NB substitute, and ZIP is compared on RMSE/MAE only.\n",
    sep = "")

## ---- Interpretation (computed from the tables above) ----------------------
best <- function(col) summ_tab$model[which.min(summ_tab[[col]])]
crps_gain <- 100 * (summ_tab$CRPS_mean[summ_tab$model == "Poisson"] -
                    summ_tab$CRPS_mean[summ_tab$model == "NB2"]) /
             summ_tab$CRPS_mean[summ_tab$model == "Poisson"]
cat(sprintf(paste0("\nInterpretation: fold-to-fold variation (SD ~ %.2f RMSE units) ",
                   "dwarfs the between-model RMSE/MAE gaps, and the point-score ",
                   "winners (RMSE: %s; MAE: %s) are effectively tied. CRPS ",
                   "separates the predictive distributions clearly: NB2 scores ",
                   "%.1f%% lower than Poisson, because the Poisson plug-in ",
                   "predictive is too narrow for these overdispersed, ",
                   "zero-heavy counts. ZIP cannot be ranked on CRPS here ",
                   "(NA, declared above) -- a limitation of the current ",
                   "plug-in registry, not evidence about ZIP itself.\n"),
            mean(summ_tab$RMSE_sd), best("RMSE_mean"), best("MAE_mean"),
            crps_gain))
cat("Limits: one 5-fold split of 30 blocks (repeat with other seeds before\n",
    "deciding); plug-in CRPS uses fold point estimates, ignoring parameter\n",
    "uncertainty; typical-unit predictions target new blocks, not the\n",
    "observed ones. Predictive scores complement, and do not replace,\n",
    "diagnostics and the design-based estimand.\n", sep = "")

## ---- Figure: per-fold scores by metric ------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex15-crps-cv.png", width = 2100, height = 800, res = 200)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 3, 1))
cols <- c(Poisson = "#C0392B", NB2 = "#1A6B54", ZIP = "#2E5A88")
pchs <- c(Poisson = 16, NB2 = 17, ZIP = 15)
for (metric in c("RMSE", "MAE", "CRPS")) {
  sub <- fold_tab[is.finite(fold_tab[[metric]]), ]
  plot(NA, xlim = c(0.8, 5.2), ylim = range(sub[[metric]]) * c(0.94, 1.06),
       xaxt = "n", xlab = "Held-out fold (6 whole blocks)",
       ylab = paste(metric, "(lower = better)"),
       main = paste0(metric, " by fold"))
  axis(1, at = 1:5)
  for (m in unique(sub$model)) {
    s <- sub[sub$model == m, ]
    lines(s$fold, s[[metric]], col = cols[[m]], lwd = 1.6)
    points(s$fold, s[[metric]], col = cols[[m]], pch = pchs[[m]], cex = 1.1)
  }
  if (metric == "CRPS")
    text(3, par("usr")[3] + 0.06 * diff(par("usr")[3:4]),
         "ZIP: CRPS = NA (declared,\nno plug-in predictive)", cex = 0.8,
         col = cols[["ZIP"]])
  legend("topright", names(cols), col = cols, pch = pchs, lty = 1,
         bty = "n", cex = 0.85)
}
dev.off()
cat("\nFigure written to figs/ex15-crps-cv.png\n")
cat("PASS example 15\n")
