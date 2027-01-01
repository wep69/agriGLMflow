library(agriGLMflow)
set.seed(20260902)
for (fam in c("poisson", "binomial")) {
  d <- expand.grid(trt = factor(c("A", "B")), block = factor(seq_len(10)))
  d$n <- 30L
  d$y <- if (fam == "poisson") rpois(nrow(d), ifelse(d$trt == "A", 5, 8)) else
    rbinom(nrow(d), d$n, ifelse(d$trt == "A", .3, .5))
  des <- agri_design(d, "rcbd", treatment = "trt", block = "block", block_effect = "fixed")
  m <- agri_model(d, response = "y", denominator = if (fam == "binomial") "n" else NULL,
    design = des, family = fam, engine = "stats")
  nd <- d
  W <- rbind(A = as.numeric(nd$trt == "A") / sum(nd$trt == "A"),
    B = as.numeric(nd$trt == "B") / sum(nd$trt == "B"))
  colnames(W) <- rownames(nd)
  b <- agri_bootstrap(m, R = 2000, type = "parametric", statistic = "prediction", newdata = nd, seed = 123)
  tab <- agri_bootstrap_intervals(b, means = W, contrasts = rbind(B_A = c(A = -1, B = 1)),
    ratios = rbind(RR = c("B", "A")), odds_ratios = if (fam == "binomial") rbind(OR = c("B", "A")) else NULL)
  print(tab)
  print(agri_publication_tables(tab, language = "pt")$ledger)
}
