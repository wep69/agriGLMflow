# Reproducible fixed distributional and categorical hypotheses.
# Run after installing the development package and optional backends.
library(agriGLMflow)
set.seed(4304)
d <- expand.grid(a = factor(1:3), b = factor(1:2), c = factor(1:2), block = factor(1:6), rep = 1:3)
mu <- exp(1 + .2 * as.integer(d$a) + .1 * as.integer(d$c))
shape <- ifelse(d$b == 1, 6, 3)
d$positive <- rgamma(nrow(d), shape = shape, scale = mu/shape)
d$count <- rnbinom(nrow(d), mu = mu, size = shape)
d$prop <- rbeta(nrow(d), 3 + as.integer(d$a), 6)
d$ord <- cut(log(mu) + rlogis(nrow(d)), c(-Inf, 0, 2, Inf), labels = c("low", "medium", "high"), ordered_result = TRUE)
if (requireNamespace("gamlss", quietly = TRUE) && requireNamespace("gamlss.dist", quietly = TRUE)) {
  m <- agri_gamlss(data = d, formula = count ~ block + a*b*c, sigma = ~b, family = "gamlss_NBI")
  print(agri_anova(m, type = "II", component = "mu", language = "pt"))
  print(agri_anova(m, type = "III", component = "sigma", language = "pt"))
}
if (requireNamespace("gamlss2", quietly = TRUE) && requireNamespace("gamlss.dist", quietly = TRUE)) {
  m <- agri_gamlss(data = d, formula = positive ~ block + a+b+c, sigma = ~b, family = "gamlss_GA", engine = "gamlss2")
  print(agri_anova(m, type = "II", component = "sigma", language = "pt"))
}
if (requireNamespace("VGAM", quietly = TRUE)) {
  m <- agri_model(d, formula = ord ~ block + a+b+c, family = "vgam_cumulative", engine = "VGAM", family_args = list(parallel = TRUE))
  print(agri_anova(m, type = "II", component = "category", language = "pt"))
}
if (requireNamespace("betareg", quietly = TRUE)) {
  m <- agri_model(d, formula = prop ~ block + a*b*c, family = "beta", engine = "betareg")
  print(agri_anova(m, type = "II", language = "pt"))
}
