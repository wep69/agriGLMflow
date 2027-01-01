# Run locally after installing the development candidate.
library(agriGLMflow)
set.seed(3032)
d <- expand.grid(block = factor(1:8), trt = factor(letters[1:3]), rep = 1:6)
d$y <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt)/8)
nd <- expand.grid(block = levels(d$block)[1], trt = levels(d$trt))
for (engine in c("gamlss", "gamlss2")) {
  if (!requireNamespace(engine, quietly = TRUE) || !requireNamespace("gamlss.dist", quietly = TRUE)) {
    message("Missing backend: ", engine); next
  }
  a <- agri_gamlss(data = d, formula = y ~ trt + block, engine = engine)
  b <- agri_gamlss(data = d, formula = y ~ trt + block, sigma = ~trt, engine = engine)
  print(agri_distribution_predict(b, nd, type = "parameter"))
  print(agri_distribution_predict(b, nd, type = "quantile", probs = c(.1, .5, .9)))
  print(agri_distribution_predict(b, nd, type = "cdf", threshold = 2))
  print(agri_gaic(constant = a, varying = b, k = 2))
  if (engine == "gamlss2" && requireNamespace("distributions3", quietly = TRUE)) {
    print(agri_distribution_predict(b, nd, type = "quantile", probs = .5, draws = 500, seed = 3032))
  }
}
