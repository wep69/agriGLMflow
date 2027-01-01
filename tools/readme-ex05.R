# Example 5 -- Ordinal phenological stage with a cumulative-link model
# (VGAM): category probabilities instead of treating stages as numbers.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270105)
data(agri_ordstage)  # simulated: vegetative < flowering < fruiting <
                     # maturity; 3 treatments x 70 plants, completely
                     # randomized
print(table(agri_ordstage$treatment, agri_ordstage$stage))

des <- agri_design(agri_ordstage, design = "crd", treatment = "treatment")
fit <- agri_ordinal(agri_ordstage, stage ~ treatment, design = des,
                    model = "cumulative", link = "logit")
print(fit)

# Is the proportional-odds (parallel) assumption tenable? The check
# refits a non-parallel model and compares by likelihood ratio.
chk <- agri_check_parallel(fit)
print(chk$test, row.names = FALSE)
cat(chk$note, "\n")

print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "component", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# Standardized category probabilities per treatment (response scale).
# Compact letters are intentionally not produced for VGAM categorical
# models; the probabilities themselves are the estimand.
probs <- agri_means(fit, specs = "treatment")$table
wide <- reshape(as.data.frame(probs)[, c("treatment", "outcome", "estimate")],
                idvar = "treatment", timevar = "outcome", direction = "wide")
names(wide) <- sub("estimate.", "", names(wide), fixed = TRUE)
print(wide, row.names = FALSE)
cat("Row sums:", round(rowSums(wide[, -1]), 6), "\n")

# Figure built from the computed probability table, stages in their
# natural order from the bottom of each bar.
long <- as.data.frame(probs)[, c("treatment", "outcome", "estimate")]
long$outcome <- factor(long$outcome,
                       levels = c("vegetative", "flowering", "fruiting",
                                  "maturity"))
long <- long[order(long$treatment, long$outcome), ]
long$mid <- ave(long$estimate, long$treatment,
                FUN = function(z) cumsum(z) - z / 2)
p <- ggplot2::ggplot(long, ggplot2::aes(x = treatment, y = estimate,
                                        fill = outcome)) +
  ggplot2::geom_col(width = 0.62, colour = "grey30",
                    position = ggplot2::position_stack(reverse = TRUE)) +
  ggplot2::geom_text(ggplot2::aes(y = mid, label = outcome), size = 3.5) +
  ggplot2::scale_fill_manual(values = agri_palette(4)) +
  agri_theme() +
  ggplot2::labs(
    title = "Predicted phenological-stage probabilities by treatment",
    x = "Treatment", y = "Probability", fill = "Stage",
    caption = paste(strwrap(paste("Stacked standardized probabilities (response scale,",
                    "rows sum to 1) from a cumulative-logit model. No compact",
                    "letters are assigned to VGAM categorical models."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex05-ordinal-vgam.png", p, width = 7, height = 4.5,
                dpi = 300)
