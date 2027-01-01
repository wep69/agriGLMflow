# Example 12 -- Beta regression for disease severity as a
# proportion in (0, 1): cultivar x management factorial in blocks.
# Self-contained; simulated data with a declared generating mechanism.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270114)

# 1. Declared simulation. Severity = proportion of leaf area affected,
#    3 cultivars x 3 managements x 8 blocks. The mean follows a logit
#    model with a cultivar x management interaction (C1 responds
#    extra strongly to Organic management); observations are beta
#    with precision phi = 25, so variance is mu(1-mu)/(1+phi) and
#    shrinks near the boundaries -- the behaviour a Gaussian model on
#    raw percentages cannot represent. Block effects act on the logit
#    scale with SD 0.20.
d <- expand.grid(block = factor(1:8),
                 cultivar = factor(c("C1", "C2", "C3")),
                 management = factor(c("Conventional", "Integrated",
                                       "Organic"),
                                     levels = c("Conventional",
                                                "Integrated", "Organic")))
eta <- -0.60 +
  c(C1 = 0.35, C2 = 0, C3 = -0.30)[as.character(d$cultivar)] +
  c(Conventional = 0.45, Integrated = 0,
    Organic = -0.35)[as.character(d$management)] +
  ifelse(d$cultivar == "C1" & d$management == "Organic", -0.50, 0) +
  rnorm(8, 0, 0.20)[d$block]
mu <- plogis(eta)
phi <- 25
d$severity <- rbeta(nrow(d), mu * phi, (1 - mu) * phi)
# Beta support is the OPEN interval (0, 1): exact zeros or ones (no
# disease at all, or a fully destroyed leaf) are not beta data and
# would need a zero/one-inflated extension, never a silent nudge.
stopifnot(all(d$severity > 0 & d$severity < 1))
cat("Severity range:", round(range(d$severity), 3), "\n")

# 2. Factorial design in blocks, explicit beta family (logit link).
des <- agri_design(d, design = "factorial",
                   treatment = c("cultivar", "management"),
                   block = "block")
agri_design_formula(des, "severity")
# severity ~ cultivar * management + (1 | block)
fit <- agri_model(data = d, response = "severity", design = des,
                  family = "beta")
print(fit)
cat("AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# 3. Type-II likelihood-ratio tests (random block retained, not
#    tested by this table). With an interaction present, management
#    effects are read within cultivars below, not from main-effect
#    letters alone.
anov <- agri_anova(fit, type = "II", test = "LR")
print(anov[, c("source", "df", "statistic", "p.value", "status")],
      row.names = FALSE, digits = 3)

# 4. Adjusted cell means on the proportion scale (tests and intervals
#    are computed on the logit scale and back-transformed, so the
#    intervals stay inside (0, 1) and are asymmetric).
means <- agri_means(fit, specs = c("cultivar", "management"))
tab <- means$table
tab <- tab[order(tab$cultivar, tab$management), ]
out <- data.frame(cultivar = tab$cultivar, management = tab$management,
                  mean_proportion = tab$response,
                  mean_percent = 100 * tab$response,
                  SE = tab$SE,
                  lower = tab$asymp.LCL, upper = tab$asymp.UCL)
print(out, row.names = FALSE, digits = 3)

# 5. Contrasts as simple effects: management odds ratios within each
#    cultivar (Tukey-adjusted within each cultivar family). An odds
#    ratio above 1 means higher severity odds for the first
#    management; read it together with the proportion differences in
#    the table above, since odds ratios exaggerate differences when
#    proportions are not small.
se <- agri_simple_effects(fit, focal = "management", by = "cultivar",
                          adjust = "tukey")
print(se$table[, c("cultivar", "contrast", "odds.ratio", "asymp.LCL",
                   "asymp.UCL", "p.value")],
      row.names = FALSE, digits = 3)

# 6. Figure: observed plot severities with adjusted cell means and
#    pointwise 95% intervals, by management within cultivar.
plot_tab <- out
p <- ggplot2::ggplot() +
  ggplot2::geom_jitter(data = d,
                       ggplot2::aes(x = management, y = severity),
                       width = 0.12, height = 0, size = 1.6,
                       alpha = 0.55, colour = "grey40") +
  ggplot2::geom_errorbar(
    data = plot_tab,
    ggplot2::aes(x = management, ymin = lower, ymax = upper),
    width = 0.12, colour = "#2166AC", linewidth = 0.7) +
  ggplot2::geom_point(
    data = plot_tab,
    ggplot2::aes(x = management, y = mean_proportion),
    size = 3, colour = "#2166AC") +
  ggplot2::facet_wrap(~ cultivar) +
  ggplot2::scale_y_continuous(limits = c(0, 0.75),
                              labels = function(z) paste0(100 * z, "%")) +
  ggplot2::labs(
    x = NULL, y = "Disease severity (proportion of leaf area)",
    title = "Beta model: severity by cultivar x management (factorial, blocks)",
    caption = paste(strwrap(paste(
      "Simulated data. Grey points: observed plot severities;",
      "blue points: adjusted cell means on the proportion scale;",
      "bars: pointwise 95% intervals back-transformed from the",
      "logit scale."), width = 92), collapse = "\n")) +
  ggplot2::theme_bw() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20,
                                                     hjust = 1))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex12-beta-severity.png", p, width = 7.5, height = 4.8,
                dpi = 300)
stopifnot(file.exists("figs/ex12-beta-severity.png"))
cat("PASS example 12\n")
