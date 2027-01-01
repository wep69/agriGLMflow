# Run on local R after installation. No automatic decomposition from Anodev P.
library(agriGLMflow)
if (all(vapply(c("glmmTMB","emmeans","multcompView"),requireNamespace,logical(1),quietly=TRUE))) {
  set.seed(50502)
  d <- expand.grid(adubo=factor(1:2),agua=factor(1:2),cultivar=factor(1:2),bloco=factor(1:24))
  d$parcela <- d$adubo; d$subparcela <- d$agua
  eta <- .2*as.integer(d$adubo)+.15*as.integer(d$agua)+.25*as.integer(d$cultivar)+
    rnorm(24,sd=.45)[d$bloco]+rnorm(48,sd=.55)[interaction(d$bloco,d$parcela)]+
    rnorm(96,sd=.45)[interaction(d$bloco,d$parcela,d$subparcela)]
  d$contagem <- rpois(nrow(d),exp(2.6+eta))
  d$total <- 80L; d$sucesso <- rbinom(nrow(d),d$total,plogis(-1+eta))
  des <- agri_design(d,"split_split",block="bloco",whole_plot_factor="adubo",
    subplot_factor="agua",subsubplot_factor="cultivar",whole_plot_id="parcela",subplot_id="subparcela")
  count <- agri_model(design=des,response="contagem",family="poisson",engine="glmmTMB")
  prop <- agri_model(design=des,response="sucesso",denominator="total",family="binomial",engine="glmmTMB")
  for (m in list(count,prop)) {
    print(agri_anova(m,type="II",test="LR",language="pt"))
    tab <- agri_factorial_cld(m,c("adubo","agua","cultivar"),adjust="holm",scope="global",language="pt")
    print(tab); print(attr(tab,"agri_cld_families")); print(attr(tab,"agri_cld_tests"))
    print(agri_audit(tab))
  }
}
