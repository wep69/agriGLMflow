# Example 4 -- Distributional regression (GAMLSS): model the location (mu)
# and the scale (sigma) of biomass as functions of dose, instead of
# assuming constant variance. Run from the README directory.
library(agriGLMflow)
set.seed(20270104)
data(agri_distreg)  # simulated: biomass at 20 doses x 4 treatments;
                    # spread increases with dose by construction

# Gamma family (positive response). Two nested scale models are compared
# descriptively by GAIC; no model is selected automatically.
constant <- agri_gamlss(data = agri_distreg, formula = biomass ~ dose + treatment,
                        family = "gamlss_GA")
varying  <- agri_gamlss(data = agri_distreg, formula = biomass ~ dose + treatment,
                        sigma = ~ dose, family = "gamlss_GA")
print(agri_gaic(constant_sigma = constant, dose_sigma = varying),
      row.names = FALSE)

# Explicit tests per distributional parameter. The sigma test asks
# whether variability changes with dose -- a question a plain GLM
# cannot even state.
print(agri_anova(varying, type = "II", test = "LR", component = "mu")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)
print(agri_anova(varying, type = "II", test = "LR", component = "sigma")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# Natural-scale parameters and conditional centiles for the Control
# treatment. The 10th/90th centiles describe plant-to-plant variability
# of the fitted distribution; they are not confidence limits.
nd <- data.frame(dose = c(0, 100, 200),
                 treatment = factor("Control",
                                    levels = levels(agri_distreg$treatment)))
print(agri_distribution_predict(varying, newdata = nd, type = "parameter"),
      row.names = FALSE)
print(agri_distribution_predict(varying, newdata = nd, type = "quantile",
                                probs = c(0.1, 0.5, 0.9)), row.names = FALSE)

grid <- expand.grid(dose = seq(0, 200, by = 5),
                    treatment = factor(levels(agri_distreg$treatment),
                                       levels = levels(agri_distreg$treatment)))
centiles <- agri_distribution_predict(varying, newdata = grid,
                                      type = "quantile",
                                      probs = c(0.1, 0.5, 0.9))
p <- agri_plot_distributional(centiles, x = "dose", by = "treatment",
                              style = "curves") +
  ggplot2::guides(shape = "none", linetype = "none") +
  ggplot2::labs(
    title = "Conditional biomass centiles by dose and treatment (GAMLSS-GA)",
    caption = paste(strwrap(paste("Curves: fitted 10th, 50th and 90th centiles of the",
                    "conditional distribution (response scale). The widening",
                    "band reflects sigma increasing with dose; centiles are",
                    "not confidence intervals for the mean."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex04-gamlss-distributional.png", p, width = 7,
                height = 4.5, dpi = 300)
