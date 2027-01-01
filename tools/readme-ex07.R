# Example 7 -- Few blocks (4) and bootstrap calibration: wild cluster
# bootstrap by whole block, with percentile, transformed and t intervals
# compared side by side. Simulated data; run from the README directory.
library(agriGLMflow)
set.seed(20270107)

# Seedling survival (0/1) for 20 plants per plot, 3 treatments, 4 blocks.
d <- expand.grid(plant = 1:20,
                 treatment = factor(c("Control", "Bio", "Standard"),
                                    levels = c("Control", "Bio", "Standard")),
                 block = factor(1:4))
eta <- qlogis(c(Control = 0.55, Bio = 0.72, Standard = 0.80)[
                as.character(d$treatment)]) +
  c(-0.50, -0.15, 0.20, 0.45)[d$block]
d$survived <- rbinom(nrow(d), 1, plogis(eta))

des <- agri_design(d, design = "rcbd", treatment = "treatment",
                   block = "block", block_effect = "fixed")
fit <- agri_model(data = d, response = "survived", design = des,
                  family = "binomial", engine = "stats")
print(fit)
cld <- as.data.frame(agri_cld(fit, specs = "treatment"))
print(cld[, c("treatment", "prob", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# Wild cluster bootstrap: the independent unit is the block (4 clusters),
# not the plant. Reference means average response predictions over the
# observed rows of each treatment.
nd <- d
rownames(nd) <- paste0("row", seq_len(nrow(nd)))
boot <- agri_bootstrap(fit, R = 2000, type = "wild_cluster", unit = "block",
                       statistic = "prediction", newdata = nd, seed = 123)
cat("Successful replicates:", boot$successful, "of", boot$R,
    "| independent units (blocks):", boot$n_units, "\n")

W <- t(sapply(levels(d$treatment),
              function(tr) as.numeric(nd$treatment == tr) /
                sum(nd$treatment == tr)))
colnames(W) <- rownames(nd)

tabs <- lapply(c(percentile = "percentile", transformed = "transformed",
                 t = "t"),
               function(m) agri_bootstrap_intervals(
                 boot, method = m, means = W,
                 contrasts = rbind(Bio_minus_Control =
                                     c(Control = -1, Bio = 1, Standard = 0)),
                 odds_ratios = rbind(Bio_vs_Control = c("Bio", "Control"))))
for (nm in names(tabs)) {
  cat("\nMethod:", nm,
      "| few_blocks flag:", attr(tabs[[nm]], "agri_inference")$few_blocks, "\n")
  print(tabs[[nm]][, c("estimand", "kind", "estimate", "lower.CL",
                       "upper.CL", "SE", "status")], row.names = FALSE)
}
cat(attr(tabs$t, "agri_inference")$calibration, "\n")

# Figure: the Bio - Control difference and odds ratio under the three
# interval methods, built from the computed tables.
fig <- do.call(rbind, lapply(names(tabs), function(nm) {
  z <- tabs[[nm]][tabs[[nm]]$estimand %in%
                    c("Bio_minus_Control", "Bio_vs_Control"), ]
  data.frame(method = nm, estimand = z$estimand, estimate = z$estimate,
             lower = z$lower.CL, upper = z$upper.CL)
}))
fig$method <- factor(fig$method, levels = c("percentile", "transformed", "t"))
p <- ggplot2::ggplot(fig, ggplot2::aes(x = estimate, y = method,
                                       colour = method)) +
  ggplot2::geom_vline(data = data.frame(
                        estimand = c("Bio_minus_Control", "Bio_vs_Control"),
                        x = c(0, 1)),
                      ggplot2::aes(xintercept = x), inherit.aes = FALSE,
                      linetype = "dashed", colour = "grey40") +
  ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper)) +
  ggplot2::facet_wrap(~ estimand, scales = "free_x") +
  ggplot2::scale_colour_manual(values = agri_palette(3)) +
  agri_theme() +
  ggplot2::labs(
    title = "Wild cluster bootstrap intervals with only 4 blocks",
    x = "Estimate and pointwise 95% interval", y = NULL, colour = "Method",
    caption = paste(strwrap(paste("Difference is on the probability scale (null 0); odds",
                    "ratio is on the ratio scale (null 1). The t interval uses",
                    "df = blocks - 1 = 3 and is much wider; on the ratio scale",
                    "it can cross below zero, where the transformed (log)",
                    "interval is the coherent choice. All intervals are",
                    "pointwise and carry the few_blocks flag."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex07-bootstrap-few-blocks.png", p, width = 7,
                height = 4.5, dpi = 300)
