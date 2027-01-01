# Execute after installing the candidate on the local PC.
library(agriGLMflow)
d <- expand.grid(block = factor(1:6), treatment = factor(c("A", "B")))
d$n <- 30L
set.seed(2026)
d$y <- rbinom(nrow(d), d$n, ifelse(d$treatment == "A", .3, .55))
des <- agri_design(d, "rcbd", treatment = "treatment", block = "block", block_effect = "fixed")
m <- agri_model(d, response = "y", denominator = "n", design = des, family = "binomial", engine = "stats")
b <- agri_bootstrap(m, R = 1000L, type = "parametric", statistic = "prediction", seed = 123)
print(table(b$ledger$status))
print(b$interval_status)
# Optional PSOCK comparison, installed package required.
# b2 <- agri_bootstrap(m, R = 1000L, type = "parametric", statistic = "prediction", seed = 123, workers = 2L)
# stopifnot(isTRUE(all.equal(b$matrix, b2$matrix)))
