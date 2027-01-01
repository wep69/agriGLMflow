# Run locally after installing the development candidate. No files are written.
library(agriGLMflow)
set.seed(7072)
if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("emmeans", quietly = TRUE)) {
  d <- expand.grid(A = factor(letters[1:3]), B = factor(1:2), C = factor(1:2), rep = 1:12)
  d$y <- rpois(nrow(d), lambda = 5 + as.integer(d$A) + as.integer(d$B))
  d$n <- 30L; d$s <- rbinom(nrow(d), d$n, plogis(-1 + .25 * as.integer(d$A)))
  a <- agri_model(d, formula = y ~ A * B * C, family = "poisson", engine = "stats")
  b <- agri_model(d, formula = cbind(s, n-s) ~ A * B * C, family = "binomial", engine = "stats")
  for (m in list(a,b)) {
    ct <- agri_simultaneous_contrasts(m, "A", by = c("B", "C"), adjust = "bonferroni", scope = "global")
    p <- agri_plot_forest(ct, language = "pt")
    print(p); print(attr(p, "agri_graphics_table"))
  }
}
if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("VGAM", quietly = TRUE)) {
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 90)),
    y = factor(c(rep(c("x", "y", "z"), c(40,30,20)), rep(c("x", "y", "z"), c(20,35,35)))))
  m <- agri_multinomial(d, y ~ trt)
  a <- agri_means(m, "trt")
  print(agri_plot_probabilities(a, "trt", "stacked", language = "pt"))
  print(agri_plot_probabilities(a, "trt", "facets", language = "pt"))
  print(agri_plot_forest(agri_contrasts(m, "trt", adjust = "holm", bootstrap = 999L), language = "pt"))
  if (requireNamespace("DHARMa", quietly = TRUE))
    print(agri_plot_dharma(agri_diagnose(m, simulate = TRUE, seed = 7072L), language = "pt"))
}
if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("gamlss.dist", quietly = TRUE)) {
  d <- data.frame(dose = rep(1:5, each = 60)); d$y <- rgamma(nrow(d), shape = 8, scale = d$dose/8)
  nd <- data.frame(dose = seq(1, 5, length.out = 40))
  for (engine in c("gamlss", "gamlss2")) {
    if (!requireNamespace(engine, quietly = TRUE)) { message("Missing optional backend: ", engine); next }
    m <- agri_gamlss(data = d, formula = y ~ dose, engine = engine)
    for (type in c("parameter", "quantile", "cdf")) {
      tab <- agri_distribution_predict(m, newdata = nd, type = type, probs = c(.1,.5,.9), threshold = 2)
      print(agri_plot_distributional(tab, "dose", style = "curves", language = "pt"))
    }
    if (requireNamespace("DHARMa", quietly = TRUE)) {
      dg <- agri_diagnose(m, simulate = TRUE, nsim = 1000L, seed = 7072L)
      print(agri_plot_dharma(dg, "qq", language = "pt")); print(agri_plot_dharma(dg, "fitted", language = "pt"))
    }
  }
}
