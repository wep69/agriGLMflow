# Local example; computational validation is pending.
library(agriGLMflow)
if (requireNamespace("lme4", quietly = TRUE)) {
  set.seed(4404)
  d <- expand.grid(a = factor(1:2), b = factor(1:2), c = factor(1:2), block = factor(1:20))
  d$y <- rpois(nrow(d), exp(2 + .2 * as.integer(d$a) + .3 * as.integer(d$b) + rnorm(20, sd=.6)[d$block]))
  m <- agri_model(d, formula = y ~ a*b*c + (1|block), family = "poisson", engine = "lme4",
    engine_args = list(contrasts = list(a = "contr.sum", b = "contr.sum", c = "contr.sum")))
  fixed <- agri_anova(m, type = "III", test = "Wald", language = "pt")
  random <- agri_variance_test(m, method = "bootstrap", B = 999, seed = 4405, language = "pt")
  print(fixed)
  print(random)
  print(attr(random, "variance_test")$bootstrap)
  print(agri_variance_test(m, method = "mixture", language = "pt"))
  # Keep the fitted block structure regardless of the result.
}
