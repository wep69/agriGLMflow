# Example 6 -- Quantitative dose-response: quadratic curve with random
# blocks, estimated optimum dose and plateau response with intervals.
# Run from the README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270106)
data(agri_dose)  # simulated: yield at doses 0-200 in 5 blocks (RCBD)

des <- agri_design(agri_dose, design = "rcbd",
                   treatment = "dose", block = "block")

# The dose stays quantitative; it is never silently converted to a factor.
quad <- agri_regression(agri_dose, response = "yield", x = "dose",
                        model = "quadratic", design = des)
print(quad)
print(quad$targets, row.names = FALSE)

# A plateau model answers a different agronomic question (where does the
# response stop increasing?) and is fitted for comparison of targets,
# not selected by an automatic criterion.
plateau <- agri_regression(agri_dose, response = "yield", x = "dose",
                           model = "linear_plateau")
print(plateau$targets, row.names = FALSE)

# Fitted curve for a typical block (random effect = 0), predicted through
# the underlying agri_model on a dose grid.
grid <- data.frame(dose = seq(0, 200, by = 2),
                   block = factor(1, levels = levels(agri_dose$block)))
grid$yield <- as.numeric(agri_predict(quad$agri_model, newdata = grid,
                                      type = "typical"))
opt <- quad$targets[quad$targets$target == "x_optimum", ]
p <- ggplot2::ggplot(agri_dose, ggplot2::aes(x = dose, y = yield)) +
  ggplot2::geom_point(colour = agri_palette(1), size = 2) +
  ggplot2::geom_line(data = grid, colour = agri_palette(2)[2],
                     linewidth = 1) +
  ggplot2::geom_vline(xintercept = opt$estimate, linetype = "dashed",
                      colour = "grey40") +
  ggplot2::annotate("rect", xmin = opt$lower, xmax = opt$upper,
                    ymin = -Inf, ymax = Inf, alpha = 0.12,
                    fill = agri_palette(2)[2]) +
  agri_theme() +
  ggplot2::labs(
    title = "Yield dose-response: quadratic curve with random blocks",
    x = "Dose", y = "Yield",
    caption = paste(strwrap(paste("Observed plot yields and the fitted quadratic mean curve",
                    "for a typical block (response scale); dashed line and",
                    "shaded band: optimum dose and its pointwise 95% interval",
                    "from the target table. Do not extrapolate the downturn",
                    "beyond the observed dose range without agronomic",
                    "justification."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex06-dose-response.png", p, width = 7, height = 4.5,
                dpi = 300)
