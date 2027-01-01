library(agriGLMflow)
set.seed(123)
d <- expand.grid(adubo = factor(c("A", "B")), agua = factor(c("Seco", "Irrigado")),
  cultivar = factor(c("C1", "C2")), bloco = factor(seq_len(10)))
d$insetos <- rpois(nrow(d), exp(1.6 + 0.3 * (d$adubo == "B")))
d$total <- sample(15:25, nrow(d), replace = TRUE)
d$germinadas <- rbinom(nrow(d), d$total, plogis(0.3 + 0.5 * (d$agua == "Irrigado")))
d$biomassa <- rnorm(nrow(d), 10, 1.2)
w <- agri_multiresponse(d, c("insetos", "germinadas", "biomassa"),
  treatment = c("adubo", "agua", "cultivar"), design = "factorial",
  design_args = list(block = "bloco", block_effect = "fixed"),
  response_args = list(insetos = list(family = "poisson"),
    germinadas = list(family = "binomial", denominator = "total"),
    biomassa = list(family = "gaussian")),
  workflow_args = list(posthoc = FALSE, anova_args = list(type = "I")), workers = 1L)
w$ledger
w$screening
agri_audit(w)
# Use workers = 2L after installing the exact package version in Windows.
# No adjustment across response variables has been made.
