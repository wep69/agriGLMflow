library(agriGLMflow)
set.seed(3034)
d <- data.frame(trt = factor(rep(letters[1:3], each = 80)), day = 1:240,
                east = rep(1:20, 12), north = rep(1:12, each = 20))
d$y <- rgamma(nrow(d), shape = 8, scale = as.integer(d$trt)/8)
for (engine in c("gamlss", "gamlss2")) {
  if (!requireNamespace(engine, quietly = TRUE) || !requireNamespace("gamlss.dist", quietly = TRUE) ||
      !requireNamespace("DHARMa", quietly = TRUE)) { message("Missing optional backend: ", engine); next }
  m <- agri_gamlss(data = d, formula = y ~ trt, sigma = ~trt, engine = engine)
  dg <- agri_diagnose(m, simulate = TRUE, nsim = 1000L, seed = 3034L,
                       time = "day", spatial = c("east", "north"))
  print(dg$DHARMa_details$tests)
  print(dg$dependence$DHARMa_temporal)
  print(dg$dependence$DHARMa_spatial)
  print(head(dg$GAMLSS$worm))
  print(head(dg$GAMLSS$by_parameter))
}
