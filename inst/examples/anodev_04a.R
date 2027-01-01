# Run in local R after installing the candidate package.
library(agriGLMflow)
set.seed(20261212)
d <- expand.grid(A = factor(1:2), B = factor(1:3), C = factor(1:2), block = factor(1:8))
d$y <- rpois(nrow(d), exp(1 + .2 * as.integer(d$A) + .1 * as.integer(d$B) + .1 * as.integer(d$C)))
d$n <- 20L
d$s <- rbinom(nrow(d), d$n, plogis(-.7 + .3 * as.integer(d$A) + .2 * as.integer(d$C)))
# Explicit fixed block design. No automatic change in family or hypothesis.
des <- agri_design(d, "rcbd", treatment = c("A", "B", "C"), block = "block", block_effect = "fixed")
ctrl <- list(contrasts = list(A = "contr.sum", B = "contr.sum", C = "contr.sum"))
m1 <- agri_model(d, design = des, response = "y", family = "poisson", engine_args = ctrl)
m2 <- agri_model(d, design = des, response = "s", denominator = "n", family = "binomial", engine_args = ctrl)
tab_count <- agri_anova(m1, type = "II", test = "LR", language = "pt")
tab_prop <- agri_anova(m2, type = "III", test = "Wald", language = "pt")
print(tab_count)
print(tab_prop)
print(attr(tab_prop, "agri_anodev")$notes)
