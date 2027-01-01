# Example 8 -- Capstone: three responses under one design (multiresponse),
# a prespecified across-response adjustment, a journal-style table, and
# typical-block versus population-marginal prediction.
# Simulated data; run from the README directory.
library(agriGLMflow)
set.seed(20270108)

d <- expand.grid(block = factor(1:6),
                 treatment = factor(c("Control", "Bio", "Standard"),
                                    levels = c("Control", "Bio", "Standard")))
d$insects <- rnbinom(nrow(d),
                     mu = c(Control = 12, Bio = 7, Standard = 5)[
                            as.character(d$treatment)] *
                       exp(rnorm(6, 0, 0.15)[d$block]), size = 4)
d$total <- 50L
d$germinated <- rbinom(nrow(d), d$total,
                       c(Control = 0.64, Bio = 0.76, Standard = 0.82)[
                         as.character(d$treatment)])
d$biomass <- rnorm(nrow(d),
                   c(Control = 42, Bio = 51, Standard = 56)[
                     as.character(d$treatment)] + rnorm(6, 0, 2)[d$block], 4)

# One declared design, three response-specific families. This is not
# joint multivariate inference and no across-response adjustment is
# applied automatically.
w <- agri_multiresponse(
  d, c("insects", "germinated", "biomass"), treatment = "treatment",
  design = "rcbd", design_args = list(block = "block"),
  response_args = list(
    insects    = list(family = "nbinom2",
                      anova_args = list(type = "II", test = "LR")),
    germinated = list(family = "binomial", denominator = "total",
                      anova_args = list(type = "II", test = "LR")),
    biomass    = list(family = "gaussian",
                      anova_args = list(type = "II", test = "LR"))),
  workflow_args = list(posthoc = TRUE), seed = 123)
print(w$ledger[, c("response", "selected_family", "engine", "status")],
      row.names = FALSE)
for (nm in names(w$results)) {
  cat("\n--", nm, "\n")
  print(w$results[[nm]]$anova[, c("source", "df", "statistic", "p.value",
                                  "status")], row.names = FALSE)
  print(as.data.frame(w$results[[nm]]$means$table), row.names = FALSE)
}

# Prespecified family of three treatment hypotheses, Holm-adjusted
# across responses. Letters and intervals do not inherit this adjustment.
hyp <- list(
  insects    = list(response = "insects", source = "anova",
                    keys = c(source = "treatment", component = "conditional")),
  germinated = list(response = "germinated", source = "anova",
                    keys = c(source = "treatment", component = "conditional")),
  biomass    = list(response = "biomass", source = "anova",
                    keys = c(source = "treatment", component = "conditional")))
adj <- agri_adjust_responses(w, hyp, adjust = "holm")
print(adj$table[, c("hypothesis", "p.value.raw", "p.value.across",
                    "reject_across")], row.names = FALSE)

# Journal-style consolidated tables (formatting only; no refitting).
tabs <- agri_multiresponse_tables(w, adjustment = adj, style = "journal")
print(tabs$tables$means_side_by_side$display, row.names = FALSE)

# Typical block (random effect = 0) versus population-marginal
# (integrated over the block distribution) prediction for insect counts.
# These are different estimands; the legacy type = "marginal" is the
# typical-block quantity for glmmTMB and must not be read as population.
fit <- w$results$insects$selected_model
nd <- data.frame(treatment = factor(levels(d$treatment),
                                    levels = levels(d$treatment)),
                 block = factor(1, levels = levels(d$block)))
pred <- data.frame(
  treatment = nd$treatment,
  typical = as.numeric(agri_predict(fit, newdata = nd, type = "typical")),
  population_marginal = as.numeric(
    agri_predict(fit, newdata = nd, type = "population_marginal")))
pred$ratio_population_typical <- pred$population_marginal / pred$typical
print(pred, row.names = FALSE)

p <- agri_plot_multiresponse(w, adjustment = adj) +
  ggplot2::labs(
    title = "Treatment tests across three responses (Holm-adjusted)",
    caption = paste(strwrap(paste("One prespecified hypothesis per response; raw and",
                    "across-response Holm-adjusted P values. Adjustment",
                    "covers only this family of three tests."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex08-multiresponse.png", p, width = 7, height = 4.5,
                dpi = 300)
