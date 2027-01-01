# Example 3 -- Two-factor factorial (cultivar x nitrogen) with interaction:
# lowercase letters compare cultivars within each nitrogen level and
# UPPERCASE letters compare nitrogen levels within each cultivar.
# Simulated data with a declared generating mechanism; run from the
# README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270103)

d <- expand.grid(block = factor(1:6),
                 cultivar = factor(c("C1", "C2", "C3")),
                 nitrogen = factor(c("N0", "N60", "N120"),
                                   levels = c("N0", "N60", "N120")))
eta <- 2.0 + c(C1 = 0, C2 = 0.25, C3 = 0.10)[as.character(d$cultivar)] +
  c(N0 = 0, N60 = 0.45, N120 = 0.55)[as.character(d$nitrogen)] +
  ifelse(d$cultivar == "C2" & d$nitrogen == "N120", 0.35, 0) +
  ifelse(d$cultivar == "C3" & d$nitrogen == "N60", 0.30, 0) +
  rnorm(6, 0, 0.18)[d$block]
d$pods <- rnbinom(nrow(d), mu = exp(eta), size = 6)

des <- agri_design(d, design = "factorial",
                   treatment = c("cultivar", "nitrogen"), block = "block")
agri_design_formula(des, "pods")  # pods ~ cultivar * nitrogen + (1 | block)

fit <- agri_model(data = d, response = "pods", design = des,
                  family = "nbinom2")
print(fit)
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")], row.names = FALSE)

# Factorial compact letters. The first factor uses lowercase letters,
# the second UPPERCASE; letters from different families (rows/columns
# of the display) are not comparable with each other.
fcld <- agri_factorial_cld(fit, c("cultivar", "nitrogen"), adjust = "tukey")
tab <- as.data.frame(fcld)
tab <- tab[order(tab$nitrogen, tab$cultivar), ]
print(tab[, c("cultivar", "nitrogen", "response", "asymp.LCL", "asymp.UCL",
              ".cld_lower", ".cld_upper", ".cld")], row.names = FALSE)

# Simple effects behind the lowercase letters: cultivar ratios within
# each nitrogen level (Tukey-adjusted within each family).
se <- agri_simple_effects(fit, focal = "cultivar", by = "nitrogen")
print(se$table)

p <- agri_plot_factorial(fit, c("cultivar", "nitrogen"), style = "points") +
  ggplot2::labs(
    title = "Pods per plant: cultivar x nitrogen interaction (NB2 GLMM)",
    caption = paste(strwrap(paste("Adjusted cell means on the response (count) scale with",
                    "pointwise 95% intervals; observed plot values are shown",
                    "as smaller points. See the table for the lowercase /",
                    "UPPERCASE compact letters."), width = 92),
                      collapse = "\n"))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex03-factorial-cld.png", p, width = 7, height = 4.5,
                dpi = 300)
