# Local example, no figure. Run after installing the candidate package.
library(agriGLMflow)
set.seed(6201)
d <- expand.grid(trt = factor(c("Control", "Low", "High")), block = factor(seq_len(12)))
d$y <- stats::rpois(nrow(d), exp(1.5 + c(0, 0.2, 0.5)[as.integer(d$trt)] + 0.03 * as.integer(d$block)))
des <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
m <- agri_model(d, design = des, response = "y", family = "poisson", engine = "stats")
C <- list(low_control = c(Control = -1, Low = 1, High = 0),
          high_control = c(Control = -1, Low = 0, High = 1))
for (a in c("holm", "bonferroni", "BH", "BY", "none")) {
  x <- agri_planned_contrasts(m, ~ trt, C, adjust = a, scale = "response")
  print(x$table)
  print(x$orthogonality)
}
O <- list(control_vs_active = c(Control = -2, Low = 1, High = 1),
          low_vs_high = c(Control = 0, Low = -1, High = 1))
x <- agri_planned_contrasts(m, "trt", O)
print(x$coefficients)
print(agri_audit(x))
# Proportions with a known denominator, native binomial model via response object.
d$trials <- 30L
d$success <- stats::rbinom(nrow(d), d$trials, stats::plogis(-0.8 + c(0, .3, .7)[as.integer(d$trt)]))
desb <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
mb <- agri_model(d, design = desb, response = "success", denominator = "trials",
                 family = "binomial", engine = "stats")
print(agri_planned_contrasts(mb, "trt", C, adjust = "holm", scale = "response")$table)
