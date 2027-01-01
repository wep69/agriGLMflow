# Three-factor count and grouped binomial examples; run on the local R installation.
library(agriGLMflow)
if (requireNamespace("glmmTMB", quietly = TRUE)) {
  set.seed(42042)
  d <- expand.grid(a=factor(1:2), b=factor(1:2), c=factor(1:2), block=factor(1:20))
  u <- rnorm(20, sd=.55)
  eta <- .2*as.integer(d$a) + .3*as.integer(d$b) + .15*as.integer(d$c) + u[d$block]
  d$y <- rpois(nrow(d), exp(2+eta))
  d$n <- 30L
  d$s <- rbinom(nrow(d), d$n, plogis(-1+eta))
  cc <- list(contrasts=list(a="contr.sum", b="contr.sum", c="contr.sum"))
  count <- agri_model(d, formula=y~a*b*c+(1|block), family="poisson", engine="glmmTMB", engine_args=cc)
  prop <- agri_model(d, formula=cbind(s,n-s)~a*b*c+(1|block), family="binomial", engine="glmmTMB", engine_args=cc)
  for (m in list(count, prop)) {
    print(agri_anova(m,type="III",test="Wald",language="pt"))
    print(agri_anova(m,type="II",test="LR",language="pt"))
  }
}
