# Example 1 -- Count response in a randomized complete block design (RCBD):
# design first, family screening, explicit negative-binomial model,
# diagnostics, adjusted means with compact letters, and a figure.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270101)
data(agri_insects)  # simulated package data: 4 treatments x 6 blocks

# 1. Declare the experimental design before choosing a distribution.
des <- agri_design(agri_insects, design = "rcbd",
                   treatment = "treatment", block = "block")
agri_design_formula(des, "insects")  # insects ~ treatment + (1 | block)

# 2. Screen admissible count families. AIC is descriptive only:
#    the scan does not select a family for you.
scan <- agri_family_scan(data = agri_insects, response = "insects",
                         design = des,
                         candidates = c("poisson", "nbinom2", "zinb2"),
                         fit = TRUE)
print(scan$table[, c("family", "engine", "status", "AIC", "delta_AIC")],
      row.names = FALSE)

# 3. Fit the explicitly chosen model. The zero-inflated fit adds a
#    parameter without improving the log-likelihood here, so the plain
#    negative-binomial (NB2) model is retained on parsimony grounds.
fit <- agri_model(data = agri_insects, response = "insects",
                  design = des, family = "nbinom2")
print(fit)
cat("AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# 4. Diagnostics, including simulation-based checks (seeded).
dg <- agri_diagnose(fit, simulate = TRUE, nsim = 250, seed = 123)
print(dg)
cat("Observed zero fraction =", round(dg$zeros$observed_fraction, 3),
    " expected under the model =", round(dg$zeros$expected_fraction, 3), "\n")

# 5. Treatment test (type-II likelihood-ratio; random block retained)
#    and adjusted means with Tukey compact letters on the response scale.
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)
cld <- agri_cld(fit, specs = "treatment", adjust = "tukey")
tab <- as.data.frame(cld)
print(tab[, c("treatment", "response", "SE", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# 6. Figure: adjusted means with pointwise 95% intervals and letters.
#    Letters are placed from the computed table, never typed by hand.
p <- agri_plot_means(agri_means(fit, specs = "treatment")) +
  ggplot2::geom_text(data = tab,
                     ggplot2::aes(x = treatment, y = asymp.UCL * 1.12,
                                  label = .cld),
                     inherit.aes = FALSE, size = 4) +
  ggplot2::labs(
    title = "Adjusted insect counts by treatment (NB2 GLMM, RCBD)",
    caption = paste(strwrap(paste("Points: adjusted means on the response (count) scale;",
                    "bars: pointwise 95% intervals back-transformed from",
                    "the log scale. Means sharing a letter were not detected",
                    "as different (Tukey, alpha = 0.05); that is not proof",
                    "of equivalence."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex01-count-rcbd.png", p, width = 7, height = 4.5,
                dpi = 300)
