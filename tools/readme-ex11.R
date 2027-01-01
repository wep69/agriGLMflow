# Example 11 -- Estimands with many zeros: conditional mean versus
# unconditional mean in a zero-inflated Poisson (ZIP) model, RCBD.
# Self-contained; simulated data with a declared generating mechanism.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270120)

# 1. Declared simulation. Pest counts per plot, 4 control treatments x
#    12 blocks. Each treatment acts on BOTH parts of the ZIP process:
#    pi = probability of a structural zero (plot free of the pest) and
#    mu = Poisson mean when the pest is present. The chemical treatment
#    keeps most plots pest-free (pi = 0.70) but, where the pest does
#    occur, its conditional mean (11) is almost as high as the
#    untreated one (12). That contrast is what makes the estimand
#    choice matter. Block effects act on log(mu) with SD 0.35.
trt <- factor(c("Untreated", "BioA", "BioB", "Chemical"),
              levels = c("Untreated", "BioA", "BioB", "Chemical"))
d <- expand.grid(block = factor(1:12), treatment = trt)
pi_true <- c(Untreated = 0.05, BioA = 0.40, BioB = 0.55, Chemical = 0.70)
mu_true <- c(Untreated = 12, BioA = 9, BioB = 8, Chemical = 11)
pi_i <- pi_true[as.character(d$treatment)]
mu_i <- mu_true[as.character(d$treatment)] *
  exp(rnorm(12, 0, 0.35)[d$block])
d$pests <- ifelse(runif(nrow(d)) < pi_i, 0L, rpois(nrow(d), mu_i))

obs <- do.call(rbind, lapply(split(d, d$treatment), function(x)
  data.frame(treatment = x$treatment[1L], n = nrow(x),
             observed_mean = mean(x$pests),
             zero_fraction = mean(x$pests == 0))))
print(obs, row.names = FALSE, digits = 3)

# 2. Design first, then the explicit ZIP model. The zero process gets
#    its own treatment formula: pi is allowed to differ by treatment.
des <- agri_design(d, design = "rcbd",
                   treatment = "treatment", block = "block")
agri_design_formula(des, "pests")  # pests ~ treatment + (1 | block)
fit <- agri_model(data = d, response = "pests", design = des,
                  family = "zip", ziformula = ~ treatment)
print(fit)
cat("ZIP AIC =", round(fit$model_metrics$AIC, 2),
    " logLik =", round(fit$model_metrics$logLik, 2), "\n")

# A hurdle-Poisson fit is a sensitivity check, not a competitor chosen
# by AIC: the two mechanisms (structural zeros plus Poisson zeros,
# versus a single zero/non-zero hurdle with a truncated count part)
# are scientific assumptions, and here their AICs are practically
# identical, so the data alone cannot choose between them.
fit_h <- agri_model(data = d, response = "pests", design = des,
                    family = "hurdle_poisson", ziformula = ~ treatment)
cat("Hurdle-Poisson AIC =", round(fit_h$model_metrics$AIC, 2),
    " (descriptive only; the ZIP generating mechanism is retained)\n")

# 3. Conditional means. agri_means() on a zero-inflated fit summarizes
#    the conditional (count) component only and says so in a warning:
#    these are expected counts where the pest process is active, with
#    the structural-zero process excluded. They are NOT the expected
#    pest load per plot.
cond <- withCallingHandlers(
  agri_means(fit, specs = "treatment"),
  warning = function(w) {
    cat("Package warning (expected):", conditionMessage(w), "\n")
    invokeRestart("muffleWarning")
  })
cond_tab <- cond$table
print(cond_tab[, c("treatment", "rate", "SE", "asymp.LCL", "asymp.UCL")],
      row.names = FALSE, digits = 3)

# 4. Unconditional means: (1 - pi) * mu, zero process included.
#    type = "typical" is a typical block (random effect = 0);
#    type = "population_marginal" integrates over the fitted block
#    distribution, i.e. a new block drawn from that population. With a
#    log link the population mean exceeds the typical-block mean
#    (Jensen); the two are different estimands, not approximations of
#    each other.
grid <- data.frame(treatment = trt,
                   block = factor(1, levels = levels(d$block)))
typical <- as.numeric(agri_predict(fit, newdata = grid, type = "typical"))
popul <- as.numeric(agri_predict(fit, newdata = grid,
                                 type = "population_marginal"))

estimands <- data.frame(
  treatment = trt,
  observed_mean = obs$observed_mean[match(trt, obs$treatment)],
  conditional_mean = cond_tab$rate[match(trt, cond_tab$treatment)],
  unconditional_typical = typical,
  unconditional_population = popul)
# Implied structural-zero probability at a typical block.
estimands$pi_typical <- 1 - estimands$unconditional_typical /
  estimands$conditional_mean
print(estimands, row.names = FALSE, digits = 3)
stopifnot(all(estimands$unconditional_population >
              estimands$unconditional_typical),
          all(estimands$conditional_mean >
              estimands$unconditional_typical))

# 5. Average marginal effects (AMEs) on the unconditional mean:
#    every observed row is set counterfactually to each treatment and
#    predictions are averaged (standardization). The target declares
#    the estimand: "typical" (block effect zero) or "population"
#    (integrated over blocks). No multiplicity adjustment is applied.
for (tg in c("typical", "population")) {
  eff <- agri_effects(fit, variables = "treatment",
                      type = "difference", target = tg)
  cat("\nAME differences, unconditional mean, target =", tg, "\n")
  print(eff$table[, c("contrast", "estimate", "SE", "lower.CL",
                      "upper.CL", "p.value")],
        row.names = FALSE, digits = 3)
}

# 6. Figure: the same treatments under three estimands. Ranking by
#    the conditional mean alone would put Chemical second-worst;
#    on the unconditional scale it is clearly better than Untreated
#    because most of its plots are pest-free.
long <- rbind(
  data.frame(treatment = estimands$treatment,
             estimand = "Conditional mean\n(count part only)",
             value = estimands$conditional_mean),
  data.frame(treatment = estimands$treatment,
             estimand = "Unconditional, typical block",
             value = estimands$unconditional_typical),
  data.frame(treatment = estimands$treatment,
             estimand = "Unconditional, population of blocks",
             value = estimands$unconditional_population))
long$estimand <- factor(long$estimand, levels = unique(long$estimand))
p <- ggplot2::ggplot(long, ggplot2::aes(x = treatment, y = value,
                                        fill = estimand)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8),
                    width = 0.72) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", value)),
                     position = ggplot2::position_dodge(width = 0.8),
                     vjust = -0.4, size = 3.2) +
  ggplot2::scale_fill_manual(values = c("#B2182B", "#2166AC", "#67A9CF")) +
  ggplot2::labs(
    x = NULL, y = "Expected pests per plot", fill = "Estimand",
    title = "Conditional versus unconditional means (ZIP, RCBD)",
    caption = paste(strwrap(paste(
      "Simulated data. Conditional bars exclude the structural-zero",
      "process and are not expected pest loads; unconditional bars",
      "include it, for a typical block (random effect zero) or",
      "integrated over the fitted block distribution."), width = 92),
      collapse = "\n")) +
  ggplot2::theme_bw() +
  ggplot2::theme(legend.position = "bottom")
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex11-estimands-ame.png", p, width = 7.5, height = 4.8,
                dpi = 300)
stopifnot(file.exists("figs/ex11-estimands-ame.png"))
cat("PASS example 11\n")
