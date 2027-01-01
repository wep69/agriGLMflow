# Example 13 -- Declared censoring at a detection / counting limit
# ---------------------------------------------------------------------------
# Question: what happens when the instrument, not biology, truncates the
# response -- counts capped at 12 by the counting protocol, and residue
# concentrations below a limit of detection (LOD) recorded at the LOD?
# Treating capped values as exact ("naive") compresses treatment differences
# exactly where censoring is heaviest. agri_censored() requires the censoring
# to be declared explicitly (upper = , left = , ...) and puts the censored
# contribution P(Y >= cap) / P(Y <= LOD) in the likelihood instead.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex13.R
library(agriGLMflow)

## ---- Scenario A: Poisson counts capped at 12 (right-censoring) ----------
set.seed(505)
trt_levels <- c("Control", "Biocontrol", "Chemical")
n_per <- 40L
trt <- factor(rep(trt_levels, each = n_per), levels = trt_levels)
true_lambda <- c(Control = 18, Biocontrol = 11, Chemical = 6)
cap <- 12L
count_true <- rpois(length(trt), lambda = true_lambda[trt])
pests <- data.frame(trt = trt, count = pmin(count_true, cap))  # recorded data

capped_share <- tapply(pests$count >= cap, pests$trt, mean)
cat("Share of records at the cap of", cap, "by treatment:\n")
print(round(capped_share, 3))

# Naive: capped counts analysed as if exact.
m_naive <- agri_model(pests, formula = count ~ trt,
                      family = "poisson", engine = "stats")
# Declared: rows at the cap are right-censored, contributing P(Y >= 12).
m_cens <- agri_censored(pests, count ~ trt, family = "poisson", upper = cap)
cat("\nCensoring declaration recorded by the fit:\n")
print(m_cens$censoring$counts)          # exact / left / right / interval
cat(m_cens$censoring$semantics, "\n")

coef_table <- function(fit, label) {
  b <- coef(fit); se <- sqrt(diag(vcov(fit)))
  data.frame(model = label, term = names(b), estimate = unname(b),
             SE = unname(se), row.names = NULL)
}
cat("\nTable 1. Log-scale coefficients, naive vs declared-censored (Poisson)\n")
tab_coef <- rbind(coef_table(m_naive$engine_fit, "Naive Poisson"),
                  coef_table(m_cens$engine_fit, "Censored Poisson"))
print(transform(tab_coef, estimate = round(estimate, 3), SE = round(SE, 3)),
      row.names = FALSE)

means_naive <- agri_means(m_naive, "trt")$table
means_cens  <- agri_means(m_cens, "trt")$table   # point estimates (see note)
tab_means <- data.frame(
  treatment = trt_levels,
  true_mean = unname(true_lambda),
  capped_share = round(unname(capped_share[trt_levels]), 3),
  naive_mean = means_naive$rate[match(trt_levels, means_naive$trt)],
  naive_LCL  = means_naive$asymp.LCL[match(trt_levels, means_naive$trt)],
  naive_UCL  = means_naive$asymp.UCL[match(trt_levels, means_naive$trt)],
  censored_mean = means_cens$estimate[match(trt_levels, means_cens$trt)])
cat("\nTable 2. Treatment means vs known truth (Poisson, cap = 12)\n")
print(transform(tab_means, naive_mean = round(naive_mean, 2),
                naive_LCL = round(naive_LCL, 2), naive_UCL = round(naive_UCL, 2),
                censored_mean = round(censored_mean, 2)), row.names = FALSE)
cat("Note: agri_means() on the VGAM censored fit returns standardized point\n",
    "estimates without SEs/intervals in this version; uncertainty for the\n",
    "censored model is read from the coefficient table above.\n", sep = "")

## ---- Scenario B: normal concentrations below an LOD (left-censoring) ----
set.seed(506)
dose_levels <- c("Low", "Medium", "High")
dose <- factor(rep(dose_levels, each = n_per), levels = dose_levels)
true_mu <- c(Low = 0.18, Medium = 0.45, High = 0.85); lod <- 0.15
conc_true <- rnorm(length(dose), mean = true_mu[dose], sd = 0.22)
residue <- data.frame(dose = dose,
                      conc = pmax(conc_true, lod),          # recorded at LOD
                      left_censored = conc_true <= lod)     # declared flag
cat("\nShare below the LOD of", lod, "by dose:\n")
print(round(tapply(residue$left_censored, residue$dose, mean), 3))

m_naive_n <- agri_glm(data = residue, formula = conc ~ dose)
m_cens_n  <- agri_censored(residue, conc ~ dose, family = "normal",
                           left = "left_censored")
cat("\nCensoring counts (normal):\n"); print(m_cens_n$censoring$counts)

# The censored-normal fit also estimates log(sigma) as "(Intercept):2".
cat("\nTable 3. Coefficients, naive vs declared-censored (normal, LOD = 0.15)\n")
tab_coef_n <- rbind(coef_table(m_naive_n$engine_fit, "Naive Gaussian"),
                    coef_table(m_cens_n$engine_fit, "Censored normal"))
print(transform(tab_coef_n, estimate = round(estimate, 3), SE = round(SE, 3)),
      row.names = FALSE)

means_naive_n <- agri_means(m_naive_n, "dose")$table
means_cens_n  <- agri_means(m_cens_n, "dose")$table
tab_means_n <- data.frame(
  dose = dose_levels, true_mean = unname(true_mu),
  below_LOD_share = round(unname(tapply(residue$left_censored,
                                        residue$dose, mean)[dose_levels]), 3),
  naive_mean = means_naive_n$emmean[match(dose_levels, means_naive_n$dose)],
  censored_mean = means_cens_n$estimate[match(dose_levels, means_cens_n$dose)])
cat("\nTable 4. Dose means vs known truth (normal, LOD = 0.15)\n")
print(transform(tab_means_n, naive_mean = round(naive_mean, 3),
                censored_mean = round(censored_mean, 3)), row.names = FALSE)

## ---- Figure --------------------------------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex13-censoring.png", width = 1800, height = 850, res = 200)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 3, 1))
plot_panel <- function(tab, group, naive, cens, truth, share, ylab, main) {
  x <- seq_len(nrow(tab)); w <- 0.18
  plot(x, tab[[truth]], ylim = range(c(tab[[naive]], tab[[cens]],
                                       tab[[truth]])) * c(0.92, 1.08),
       xaxt = "n", xlim = c(0.55, 3.45), xlab = "", ylab = ylab, main = main, pch = 4, cex = 1.4,
       lwd = 2, col = "grey30")
  axis(1, at = x, labels = tab[[group]])
  points(x - w, tab[[naive]], pch = 16, col = "#C0392B", cex = 1.2)
  points(x + w, tab[[cens]],  pch = 17, col = "#1A6B54", cex = 1.2)
  text(x, par("usr")[3] + 0.04 * diff(par("usr")[3:4]),
       sprintf("%.0f%% censored", 100 * tab[[share]]), cex = 0.75,
       col = "grey30")
  legend("topright", c("Known truth", "Naive (capped = exact)",
                      "Declared censored"),
         pch = c(4, 16, 17), col = c("grey30", "#C0392B", "#1A6B54"),
         bty = "n", cex = 0.8)
}
plot_panel(tab_means, "treatment", "naive_mean", "censored_mean", "true_mean",
           "capped_share", "Mean pests per plant",
           "A. Poisson counts capped at 12")
abline(h = cap, lty = 3, col = "grey50")
plot_panel(tab_means_n, "dose", "naive_mean", "censored_mean", "true_mean",
           "below_LOD_share", "Mean concentration (mg/kg)",
           "B. Normal residue, LOD = 0.15")
abline(h = lod, lty = 3, col = "grey50")
dev.off()
cat("\nFigure written to figs/ex13-censoring.png\n")
cat("PASS example 13\n")
