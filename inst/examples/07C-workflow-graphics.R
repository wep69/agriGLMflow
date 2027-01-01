# Run locally after installation. No files are created unless the export is run.
library(agriGLMflow)
set.seed(123)
d <- expand.grid(adubo = factor(1:2), agua = factor(1:2), cultivar = factor(1:2), rep = 1:12)
d$contagem <- rpois(nrow(d), exp(1.5 + .3 * as.integer(d$adubo) + .2 * as.integer(d$agua)))
d$n <- 40L
d$sucessos <- rbinom(nrow(d), d$n, plogis(-1 + .4 * as.integer(d$adubo)))
results <- lapply(c("contagem", "sucessos"), function(y) {
  grouped <- y == "sucessos"
  agri_workflow(d, y, denominator = if (grouped) "n" else NULL,
    treatment = c("adubo", "agua", "cultivar"), design = "factorial",
    family = if (grouped) "binomial" else "poisson", model_args = list(engine = "stats"),
    posthoc = FALSE, make_figures = TRUE,
    factorial_args = list(factors = c("adubo", "agua", "cultivar"), adjust = "holm"),
    contrast_args = list(focal = "adubo", by = c("agua", "cultivar"), adjust = "holm"),
    figure_args = list(language = "pt", show_data = TRUE))
})
lapply(results, function(x) x$figure_ledger)
# Explicit local export in a directory selected by the user:
# ledger <- agri_save_plots(results[[1]], directory = "figuras", width = 18, height = 16, dpi = 600)
# write.csv(ledger, "figuras/manifesto.csv", row.names = FALSE)
