library(agriGLMflow)
set.seed(931)
d <- data.frame(trt = factor(rep(c("A", "B"), each = 80)))
d$y <- gamlss.dist::rGA(nrow(d), mu = ifelse(d$trt == "A", 2, 3), sigma = .25)
des <- agri_design(d, "crd", treatment = "trt")
m <- agri_gamlss(data = d, design = des, response = "y", family = "gamlss_GA", engine = "gamlss")
nd <- d[c(1,81), , drop = FALSE]
b <- agri_distribution_bootstrap(m, nd, type = "quantile", probs = c(.05,.5,.95), R = 2000L, workers = 2L)
ic <- agri_bootstrap_intervals(b)
print(ic)
print(agri_publication_tables(ic, language = "pt"))
# For natural parameters use type = "parameter"; for CDF use type = "cdf", threshold = 2.
# For eligible VGAM category models use type = "category" and inspect b$category_labels.
