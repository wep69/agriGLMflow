# Local executable example; no results certified until run in R.
library(agriGLMflow)
d <- expand.grid(adubo = factor(letters[1:3]), agua = factor(1:2), cultivar = factor(1:2), bloco = factor(1:12))
d$y <- 5L + as.integer(d$adubo) + as.integer(d$agua) + as.integer(d$bloco) %% 5L
d$n <- 35L
req <- list(focal = "adubo", by = c("agua", "cultivar"), method = "planned",
  coefficients = list(C1 = c(a=-1,b=1,c=0), C2 = c(a=-1,b=0,c=1)), adjust = "holm", scope = "global", intervals = "bonferroni")
for (fam in c("poisson", "binomial")) {
  w <- agri_workflow(d, "y", denominator = if (fam == "binomial") "n" else NULL,
    treatment = c("adubo", "agua", "cultivar"), design = "factorial", family = fam,
    design_args = list(block = "bloco", block_effect = "fixed"), model_args = list(engine = "stats"),
    posthoc = FALSE, anova_args = list(type = "II"), contrast_args = req)
  print(w$explicit_contrasts$table)
  print(w$explicit_contrasts$inference)
  print(agri_audit(w))
}
