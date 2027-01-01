# Run locally after installing agriGLMflow, emmeans and multcompView.
library(agriGLMflow)
if (requireNamespace("emmeans", quietly=TRUE) && requireNamespace("multcompView", quietly=TRUE)) {
  set.seed(50501)
  d <- expand.grid(adubo=factor(c("A1","A2","A3")), agua=factor(c("W1","W2")),
                   cultivar=factor(c("C1","C2")), bloco=factor(1:12))
  eta <- .2*as.integer(d$adubo) + .1*as.integer(d$agua) +
    .15*as.integer(d$cultivar)*as.integer(d$agua) + .04*as.integer(d$bloco)
  d$contagem <- rpois(nrow(d),exp(1.5+eta))
  d$total <- 40L
  d$sucesso <- rbinom(nrow(d),d$total,plogis(-2+eta))
  # The block is explicitly fixed here. No random effect is removed.
  count <- agri_model(d,formula=contagem~bloco+adubo*agua*cultivar,
                      family="poisson",engine="stats")
  prop <- agri_model(d,formula=cbind(sucesso,total-sucesso)~bloco+adubo*agua*cultivar,
                     family="binomial",engine="stats")
  for (m in list(count,prop)) {
    print(agri_anova(m,type="II",test="LR",language="pt"))
    # The explicit decomposition does not depend on the omnibus P values.
    tab <- agri_factorial_cld(m,c("adubo","agua","cultivar"),adjust="tukey",language="pt")
    print(tab)
    print(attr(tab,"agri_cld_families"))
    print(attr(tab,"agri_cld_tests"))
    print(attr(tab,"agri_inference")$notes)
    print(agri_audit(tab))
  }
}
