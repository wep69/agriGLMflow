# Run on the local PC after installing agriGLMflow and optional engines.
# Each simulated row represents a distinct randomized experimental unit.
library(agriGLMflow)
set.seed(1303)
d <- expand.grid(block = factor(1:12), trt = factor(letters[1:3]), replicate = 1:3)
d$y <- rgamma(nrow(d), shape = 8, scale = exp(0.8 + 0.2 * as.integer(d$trt) + 0.02 * as.integer(d$block))/8)
des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
m <- agri_gamlss(design = des, response = "y", family = "gamlss_GA", sigma = ~trt, engine = "gamlss2")
print(agri_check_convergence(m))
print(head(data.frame(mu = agri_predict(m, type = "parameter", what = "mu"), sigma = agri_predict(m, type = "parameter", what = "sigma"))))
print(m$audit)
print(agri_diagnose(m, seed = 1303)$GAMLSS$status)
