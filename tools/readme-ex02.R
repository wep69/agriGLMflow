# Example 2 -- Binomial germination: successes out of a known denominator,
# probabilities with confidence intervals, and odds-ratio contrasts.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270102)
data(agri_germination)  # simulated: germinated out of total = 50 seeds,
                        # 4 treatments x 5 blocks

des <- agri_design(agri_germination, design = "rcbd",
                   treatment = "treatment", block = "block")

# The denominator is declared explicitly; modelling the raw percentage
# as Gaussian would discard the binomial sampling variance.
fit <- agri_model(data = agri_germination, response = "germinated",
                  denominator = "total", design = des, family = "binomial")
print(fit)

print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)

# Adjusted probabilities (response scale) with Tukey letters.
# Tests are performed on the logit scale; intervals are back-transformed.
cld <- agri_cld(fit, specs = "treatment", adjust = "tukey")
tab <- as.data.frame(cld)
tab$percent <- 100 * tab$prob
print(tab[, c("treatment", "prob", "percent", "asymp.LCL", "asymp.UCL",
              ".cld")], row.names = FALSE)

# Pairwise contrasts on the response scale are odds ratios here.
ct <- agri_contrasts(fit, specs = "treatment", adjust = "tukey")$table
ct <- as.data.frame(ct)
print(ct[, intersect(c("contrast", "odds.ratio", "ratio", "asymp.LCL",
                       "asymp.UCL", "p.value"), names(ct))],
      row.names = FALSE)

# Figure built from the computed table: adjusted probabilities, pointwise
# intervals, letters, and observed plot proportions (germinated / total).
obs <- agri_germination
obs$proportion <- obs$germinated / obs$total
p <- ggplot2::ggplot(tab, ggplot2::aes(x = treatment, y = prob)) +
  ggplot2::geom_jitter(data = obs,
                       ggplot2::aes(x = treatment, y = proportion),
                       inherit.aes = FALSE, width = 0.08, height = 0,
                       shape = 1, colour = "grey55") +
  ggplot2::geom_pointrange(ggplot2::aes(ymin = asymp.LCL, ymax = asymp.UCL),
                           colour = agri_palette(1), linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(y = asymp.UCL + 0.03, label = .cld),
                     size = 4) +
  ggplot2::ylim(0.45, 0.92) +
  agri_theme() +
  ggplot2::labs(
    title = "Adjusted germination probability by treatment (binomial GLMM)",
    x = "Treatment", y = "Germination probability",
    caption = paste(strwrap(paste("Points: adjusted probabilities; bars: pointwise 95%",
                    "intervals back-transformed from the logit scale.",
                    "Means sharing a letter were not detected as different",
                    "(Tukey, alpha = 0.05)."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex02-germination-binomial.png", p, width = 7,
                height = 4.5, dpi = 300)
