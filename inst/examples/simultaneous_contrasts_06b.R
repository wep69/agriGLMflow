library(agriGLMflow)
# Three-factor count model, one pooled family of planned hypotheses.
d <- expand.grid(A = factor(letters[1:3]), B = factor(c("dry", "wet")), C = factor(c("v1", "v2")), rep = 1:8)
d$y <- 3 + as.integer(d$A) + as.integer(d$B) + d$rep %% 3
m <- agri_model(d, formula = y ~ A * B * C, family = "poisson", engine = "stats")
C <- list(b_a = c(a = -1, b = 1, c = 0), c_a = c(a = -1, b = 0, c = 1))
x <- agri_simultaneous_contrasts(m, "A", by = c("B", "C"), method = "planned", coefficients = C, scope = "global", adjust = "holm", intervals = "bonferroni")
print(x$table)
print(agri_audit(x))
# Three-factor grouped binomial, denominator retained in the model.
d$n <- 25L
d$s <- 4L + as.integer(d$A) + as.integer(d$B) + as.integer(d$C) + d$rep %% 3
m2 <- agri_model(d, formula = cbind(s, n - s) ~ A * B * C, family = "binomial", engine = "stats")
y <- agri_simultaneous_contrasts(m2, "A", by = c("B", "C"), method = "dunnett", control = "a", adjust = "bonferroni", scope = "global")
print(y$table)
