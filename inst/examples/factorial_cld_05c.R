# Local example with one missing factorial cell and an additive count model.
library(agriGLMflow)
if (requireNamespace("emmeans",quietly=TRUE) && requireNamespace("multcompView",quietly=TRUE)) {
  d <- expand.grid(a=factor(1:3),b=factor(1:2),c=factor(1:2),rep=1:8)
  d$y <- 5L+as.integer(d$a)+as.integer(d$b)+as.integer(d$c)+d$rep%%4L
  d <- d[!(d$a==1 & d$b==1 & d$c==1),]
  m <- agri_model(d,formula=y~a+b+c,family="poisson",engine="stats")
  z <- agri_factorial_cld(m,c("a","b","c"),focal="a",adjust="holm",language="pt")
  print(z); print(attr(z,"agri_cld_pair_ledger")); print(attr(z,"agri_cld_membership"))
}
